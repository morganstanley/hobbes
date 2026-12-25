
#include <cerrno>
#include <csignal>
#include <cstring>
#include <fcntl.h>
#include <hobbes/hobbes.H>
#include <hobbes/ipc/prepl.H>
#include <ctime>
#include <hobbes/util/codec.H>
#include <hobbes/util/os.H>
#include <hobbes/util/time.H>
#include <algorithm>
#include <limits>
#include <poll.h>
#include <sstream>
#include <string>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

namespace {
bool doesDirExist(const std::string &name) {
  struct stat sb {};
  return stat(name.c_str(), &sb) == 0;
}

// a wait of some microseconds, as poll takes it: in milliseconds, rounded up
// (so that a wait is never cut short, and a short one is not no wait at all),
// and no longer than an int of them holds (callers that wait until a time of
// their own go round again)
static int pollTimeoutMS(uint64_t us) {
  const uint64_t ms = us / 1000 + ((us % 1000) != 0 ? 1 : 0);
  return static_cast<int>(std::min<uint64_t>(ms, static_cast<uint64_t>(std::numeric_limits<int>::max())));
}

// if "HOBBES_LOADING_TIMEOUT" is undefined or without a valid timeout value
// def will be returned
// "HOBBES_LOADING_TIMEOUT" is in seconds
int getLoadingTimeoutInSecs(int def) {
  const auto ts = hobbes::str::env("HOBBES_LOADING_TIMEOUT_IN_SECS");
  if (ts.empty()) {
    return def;
  }
  try {
    std::size_t pos{};
    const auto t = std::stoi(ts, &pos);
    return (pos != ts.size() || t <= 0) ? def : t;
  } catch (const std::exception &) {
    return def;
  }
}

struct TermResult {
  std::string reason{};
  bool ok = false;

  static const TermResult OK;
};

const TermResult TermResult::OK = {.ok = true};

TermResult killAndWait(pid_t cpid) {
  const auto killFn = [cpid]() -> TermResult {
    if (kill(cpid, SIGTERM) != 0) {
      const auto e = errno;
      return {.reason = "killing process failed with an error " +
                        std::string(std::strerror(e))};
    }
    return TermResult::OK;
  };

  const auto waitFn = [cpid]() -> bool {
    return cpid == waitpid(cpid, nullptr, WNOHANG);
  };

  const auto hasProcessExited = [cpid]() -> bool {
    return !doesDirExist("/proc/" + std::to_string(cpid));
  };

  TermResult r = killFn();
  if (!r.ok) {
    return hasProcessExited() ? TermResult::OK : r;
  }

  // wait and retry, 10 secs
  for (int i = 0; i < 10; ++i) {
    waitFn();
    if (hasProcessExited()) {
      return TermResult::OK;
    }
    sleep(1);
  }

  if (hasProcessExited()) {
    return TermResult::OK;
  }
  return {.reason = "process " + std::to_string(cpid) + " is still alive"};
}
} // namespace

namespace hobbes {

void execProcess(const std::string& cmd) {
  str::seq args = str::trim(str::csplit(cmd, " "));
  std::vector<const char*> argv;
  for (const auto &arg : args) {
    if (!arg.empty()) {
      argv.push_back(arg.c_str());
    }
  }
  if (args.empty()) return;

  argv.push_back(nullptr);
  execv(args[0].c_str(), const_cast<char* const*>(&argv[0]));
}

void spawn(const std::string& cmd, proc* p, const FailToKillCallback& fn) {
  // launch the process -- set up pipes for communication
  int p2c[2] = {0, 0};
  int c2p[2] = {0, 0};

  try {
    if (pipe(p2c) < 0) {
      throw std::runtime_error("Unable to launch process: " + cmd + " (parent->child pipe creation failed)");
    }
    if (pipe(c2p) < 0) {
      throw std::runtime_error("Unable to launch process: " + cmd + " (child->parent pipe creation failed)");
    }
    
    pid_t cpid = fork();
    
    if (cpid == -1) {
      throw std::runtime_error("Unable to launch process: " + cmd + " (fork failed)");
    } else if (cpid == 0) {
      // we're in the child process, so we should just redirect pipes and then execute the requested program
      close(p2c[1]);
      dup2(p2c[0], STDIN_FILENO);
      close(p2c[0]);
  
      close(c2p[0]);
      dup2(c2p[1], STDOUT_FILENO);
      // stderr is diagnostic output, not machine-REPL protocol.  Merging it
      // into c2p let any child or library warning become raw bytes that the
      // parent parsed as result codes, lengths, and encoded types.  Inherit
      // the supervisor's stderr and reserve c2p exclusively for RPC bytes.
      close(c2p[1]);
  
      execProcess(cmd);

      // exec failed, so tell the parent and go away
      //
      // everything from here to _exit must be async-signal-safe, for the
      // same reason a signal handler must be: fork() in a process with more
      // than one thread gives a child holding every lock that was held by
      // any other thread at the moment of the fork, and those locks are
      // never released because their owners do not exist here. exit() runs
      // static destructors and std::cout takes a lock, so either can block
      // this child forever -- and while it is blocked it holds the write end
      // of the pipe the parent is reading, so the parent's wait for EOF
      // never ends either. A hobbes process with a running event loop (or
      // any embedding application with a background thread) is enough for
      // this, and it cost a CI run six hours before it was killed.
      int fail = 0;
      ssize_t rc = write(STDOUT_FILENO, &fail, sizeof(fail));
      static const char msg[] = "Terminating process after exec failure.\n";
      rc = write(STDOUT_FILENO, msg, sizeof(msg) - 1);
      static_cast<void>(rc); // nothing useful to do if even this fails
      _exit(1);
    } else {
      // parent process
      close(p2c[0]); p2c[0] = 0;
      close(c2p[1]); c2p[1] = 0;
 
      // establish that this is a hobbes process
      // (waits here are with poll, not select: a pipe numbered FD_SETSIZE or
      // more does not fit an fd_set, and FD_SET of one writes outside it)
      const time_t initSecs  = getLoadingTimeoutInSecs(1800);
      const time_t initUntil = ::time(nullptr) + initSecs;

      pollfd initfd = {c2p[0], POLLIN, 0};
      const int initReady = poll(&initfd, 1, pollTimeoutMS(static_cast<uint64_t>(initSecs) * 1000 * 1000));

      // (on to the read unless the wait timed out: also when it was
      // interrupted, where the read says what there is)
      if (initReady != 0) {
        // the init signal is one whole int with the value 1, and nothing less will do:
        // a child that exits (or just closes its output) without sending it gives an end of file here,
        // and that is not a process that can be used
        int    success = 0;
        size_t got     = 0;
        bool   readErr = false;

        while (got < sizeof(success)) {
          if (got > 0) {
            // the rest of a partial signal is waited for only as long as the signal itself
            const time_t now = ::time(nullptr);
            if (now >= initUntil) {
              break;
            }
            pollfd ifd = {c2p[0], POLLIN, 0};
            if (poll(&ifd, 1, pollTimeoutMS(static_cast<uint64_t>(initUntil - now) * 1000 * 1000)) <= 0) {
              continue;
            }
          }

          auto rc = read(c2p[0], reinterpret_cast<char*>(&success) + got, sizeof(success) - got);
          if (rc < 0 && errno == EINTR) {
            continue;
          }
          if (rc <= 0) {
            readErr = rc < 0;
            break;
          }
          got += static_cast<size_t>(rc);
        }

        if (got != sizeof(success) || success != 1) {
          std::ostringstream ss;
          ss << std::string(reinterpret_cast<const char*>(&success), got);

          // drain whatever the child has to say about its failure, but do not
          // wait indefinitely for the end of it: EOF arrives only once every
          // copy of the write end is closed, and a child that is wedged (or a
          // grandchild that inherited the descriptor) holds one open for as
          // long as it lives
          const time_t drainUntil = ::time(nullptr) + 5;
          while (got > 0 && ::time(nullptr) < drainUntil) {
            pollfd dfd = {c2p[0], POLLIN, 0};
            if (poll(&dfd, 1, 1000) <= 0) {
              continue;
            }

            char buf[4096];
            ssize_t rc = read(c2p[0], buf, sizeof(buf));
            if (rc <= 0) {
              break;
            }
            ss << std::string(buf, rc);
          }

          // reap this child specifically: waiting on -1 blocks on whatever
          // child happens to be slowest, and can reap one that belongs to
          // somebody else in the process
          //
          // most likely it has exited, but it may also be running still (with
          // its output closed, or waiting on its input after a wrong answer),
          // so it is given a moment to go and is then stopped rather than
          // waited for without end
          std::string how = "could not be waited for";
          int   s = 0;
          pid_t w = 0;
          for (int i = 0; i < 100 && w == 0; ++i) {
            w = waitpid(cpid, &s, WNOHANG);
            if (w == 0) {
              usleep(10000);
            }
          }
          if (w == cpid && WIFEXITED(s)) {
            how = "exited with status " + std::to_string(WEXITSTATUS(s));
          } else if (w == cpid && WIFSIGNALED(s)) {
            how = "was killed by signal " + std::to_string(WTERMSIG(s));
          } else if (w == 0) {
            how = "did not exit and was stopped";
            const TermResult r = killAndWait(cpid);
            if (!r.ok && fn) {
              fn(cpid, r.reason);
            }
          }

          if (got == 0) {
            // the child said nothing at all
            throw std::runtime_error(
              "Unable to launch process: " + cmd + " (" + (readErr ? "failed to read its init signal" : "no init signal") + ", the process " + how + ")"
            );
          }
          throw std::runtime_error("Unable to launch process: " + cmd + " (invalid init response), with output:\n" + ss.str());
        }
      } else {
        const TermResult r = killAndWait(cpid);
        if (!r.ok && fn) {
          fn(cpid, r.reason);
        }
        throw std::runtime_error("Unable to launch process: " + cmd + " (timed out waiting for init signal)");
      }

      // this process is good to use
      p->cmd      = cmd;
      p->pid      = cpid;
      p->write_fd = p2c[1];
      p->read_fd  = c2p[0];
    }
  } catch (...) {
    if (p2c[0] != 0) close(p2c[0]);
    if (p2c[1] != 0) close(p2c[1]);
    if (c2p[0] != 0) close(c2p[0]);
    if (c2p[1] != 0) close(c2p[1]);
    throw;
  }
}

long ProcManager::spawnedPid(const std::string& cmd) {
  auto ce = this->procs.find(cmd);

  if (ce != this->procs.end()) {
    return ce->second.pid;
  } else {
    proc p;
    spawn(cmd, &p);
    this->procs[cmd] = p;
    return p.pid;
  }
}

using ThunkF = void (*)();
using ThunkFs = std::vector<ThunkF>;

static int machineREPLLogFD = -1;

// Best-effort write to the diagnostic log: losing a log line must not take the
// process down, and the two callers below cannot report a failure anyway -- one
// is the logger itself, the other a signal handler. Loops so that a short write
// still delivers the whole line, retries an interrupted call, and gives up on
// any other error. Touches nothing but write(), so it stays usable from the
// signal handler.
//
// The previous 'auto rc = write(...); assert(rc > 0);' at each of these sites
// checked nothing in a release build, where NDEBUG removes the assert and
// leaves rc unused -- and even in a debug build it accepted a short write as
// success.
static void logWrite(int fd, const char* p, size_t n) {
  while (n > 0) {
    ssize_t c = write(fd, p, n);
    if (c > 0) {
      p += c;
      n -= static_cast<size_t>(c);
    } else if (c < 0 && errno == EINTR) {
      continue;
    } else {
      return;
    }
  }
}

void dbglog(const std::string& msg) {
  if (machineREPLLogFD > 0) {
    char buf[256];
    time_t t = ::time(nullptr);
    tm lt;
    if (!hobbes::localTime(t, &lt) || strftime(buf, sizeof(buf), "%H:%M:%S", &lt) == 0) {
      buf[0] = '\0';
    }

    std::string logmsg = std::string(buf) + ": " + msg + "\n";
    logWrite(machineREPLLogFD, logmsg.c_str(), logmsg.size());
  }
}

void printAnnotatedText(cc*, std::ostream& out, const hobbes::LexicalAnnotation& la) {
  static const size_t diffLine = 4;
  static const size_t termWidth = 80;
  static const size_t maxLine = std::numeric_limits<size_t>::max();

  size_t l0 = la.p0.first <= diffLine ? 0 : (la.p0.first - diffLine);
  size_t l1 = la.p1.first > maxLine - diffLine ? maxLine : (la.p1.first + diffLine);

  // number the lines that the source has, not the lines the range asks for:
  // the range can end past the last line (and a range made from a bad
  // position can end anywhere at all). The numbers stay as wide as the last
  // one asked for, which is how wide they were when every one was made.
  str::seq lines = la.lines(l0, l1);
  const size_t linenoWidth = l0 < l1 ? str::from(l1).size() : 0;

  str::seq linenos;
  linenos.reserve(lines.size());
  for (size_t r = 0; r < lines.size(); ++r) {
    linenos.push_back(str::rightAlign(linenoWidth, str::from(l0+r+1)));
  }
  size_t mlinelen = std::max<size_t>(str::maxStrLen(lines), termWidth);

  for (size_t r = 0; r < lines.size(); ++r) {
    out << linenos[r] << " ";

    size_t lineno = r+l0+1;
    std::string lineText = lines[r] + std::string(mlinelen - lines[r].size(), ' ');

    if (lineno == la.p0.first && lineno == la.p1.first) {
      out << lineText.substr(0, la.p0.second-1)
          << lineText.substr(la.p0.second-1, la.p1.second-la.p0.second+1)
          << lineText.substr(la.p1.second);
    } else if (lineno == la.p0.first) {
      out << lineText.substr(0, la.p0.second-1) << lineText.substr(la.p0.second-1);
    } else if (lineno > la.p0.first && lineno < la.p1.first) {
      out << lineText;
    } else if (lineno == la.p1.first) {
      out << lineText.substr(0, la.p1.second) << lineText.substr(la.p1.second);
    } else {
      out << lineText;
    }
    out << "\n";
  }
}

bool satisfied(cc* eval, const hobbes::ConstraintPtr& c) {
  hobbes::Definitions ds;
  bool result = false;
  try {
    result = hobbes::satisfied(eval->typeEnv(), c, &ds);
  } catch (std::exception&) {
  }
  eval->drainUnqualifyDefs(ds);
  return result;
}

void printAnnotatedError(cc* eval, std::ostream& out, const hobbes::annotated_error& ae, const hobbes::Constraints& cs) {
  dbglog("** " + std::string(ae.what()));

  for (const auto& m : ae.messages()) {
    out << m.second.lineDesc() << ": " << m.first << "\n";
    for (const auto& c : cs) {
      if ((eval != nullptr) && !satisfied(eval, c)) {
        out << "  " << hobbes::show(c) << std::endl;
      }
    }
    printAnnotatedText(eval, out, m.second);
  }
}

void printError(cc*, std::ostream& out, const std::exception& ex) {
  std::string m(ex.what());
  dbglog("** " + m);
  out << "** " << m;
}


#define CMD_REFINE_VNAME    static_cast<int>(0)
#define CMD_PRECOMPILE_EXPR static_cast<int>(1)
#define CMD_REPL_EVAL       static_cast<int>(2)
#define CMD_REPL_TYPEOF     static_cast<int>(3)
#define CMD_REPL_TENV       static_cast<int>(4)
#define CMD_REPL_DEFINE     static_cast<int>(5)
#define CMD_REPL_SEARCH     static_cast<int>(6)
#define CMD_COUNT           static_cast<int>(7) /* must be the last value to accurately count how many 'commands' there are */

void runMachineREPLStep(cc* c) {
  // our local state
  // - a set of simple functions requested by the user
  // - a corresponding set of function names and types
  // (with space taken in the initial entries to stand in for the "meta functions" of our little type-check/compile protocol)
  static ThunkFs thunkFs(CMD_COUNT);

  // run a step of the basic machine-readable REPL
  try {
    int cmd = 0;
    fdread(STDIN_FILENO, &cmd);

    // the meta commands below decode types and expressions sent by the peer,
    // and every type that builds is interned in the process-wide type memo,
    // which holds on to it until asked not to. Ask once this step is over,
    // however it ends: what the command needed is held by the compiler and
    // stays, what it only passed through -- including everything a rejected
    // input interned before it was rejected -- goes. Invoking a compiled
    // function (the default case) decodes nothing and is the hot path, so it
    // is left alone.
    CompactMTypeMemoryAtExit compactAfter(cmd < CMD_COUNT);

    switch (cmd) {
    case CMD_REFINE_VNAME: {
      // legacy method to refine the type of a variable given an initial type "guess"
      std::string fname;
      fdread(STDIN_FILENO, &fname);
  
      std::vector<unsigned char> ty;
      fdread(STDIN_FILENO, &ty);
      MonoTypePtr fty = decode(ty);
      ExprPtr fexp = c->unsweetenExpression(assume(var(fname, LexicalAnnotation::null()), fty, LexicalAnnotation::null()));
  
      ty.clear();
      encode(fexp->type()->monoType(), &ty);
      fdwrite(STDOUT_FILENO, static_cast<int>(1));
      fdwrite(STDOUT_FILENO, ty);
      break;
    }
    case CMD_PRECOMPILE_EXPR: {
      // can we compile 'writeTo(stdout, E)'?
      std::vector<uint8_t> eb;
      fdread(STDIN_FILENO, &eb);
      ExprPtr e;
      decode(eb, &e);

      thunkFs.push_back(
        c->compileFn<void()>(fncall(var("writeTo", e->la()), list(var("stdout", e->la()), e), e->la()))
      );

      // yes we can, so in the future to invoke this expr, just pass its ID
      std::vector<uint8_t> etyd;
      encode(requireMonotype(c->unsweetenExpression(e)->type()), &etyd);

      fdwrite(STDOUT_FILENO, static_cast<int>(1));
      fdwrite(STDOUT_FILENO, static_cast<int>(thunkFs.size() - 1));
      fdwrite(STDOUT_FILENO, etyd);
      break;
    }
    case CMD_REPL_EVAL: {
      // can we evaluate and print this expression?
      std::string expr;
      fdread(STDIN_FILENO, &expr);

      dbglog("eval '" + expr + "'");

      // buffer the result to remove any accidental internal terminators
      std::ostringstream ss;
      auto *stdoutbuffer = std::cout.rdbuf(ss.rdbuf());
      try {
        c->compileFn<void()>("print(" + expr + ")")();
        resetMemoryPool();
      } catch (hobbes::unsolved_constraints& cs) {
        printAnnotatedError(c, std::cout, cs, cs.constraints());
      } catch (hobbes::annotated_error& ae) {
        printAnnotatedError(c, std::cout, ae, hobbes::Constraints());
      } catch (std::exception& ex) {
        printError(c, std::cout, ex);
      }
      std::cout.rdbuf(stdoutbuffer);

      // write buffered output to stdout without internal terminators
      for (char c : ss.str()) {
        std::cout << (c==0?'?':c);
      }
      std::cout << std::flush;

      // now we can send the result terminator
      fdwrite(STDOUT_FILENO, static_cast<char>(0));
      break;
    }
    case CMD_REPL_TYPEOF: {
      // can we determine the type of this expression?
      std::string expr;
      fdread(STDIN_FILENO, &expr);

      dbglog("typeof '" + expr + "'");

      // buffer the result to remove any accidental internal terminators
      std::ostringstream ss;
      auto *stdoutbuffer = std::cout.rdbuf(ss.rdbuf());

      try {
        std::cout << show(simplifyVarNames(c->unsweetenExpression(c->readExpr(expr))->type()));
      } catch (hobbes::unsolved_constraints& cs) {
        printAnnotatedError(c, std::cout, cs, cs.constraints());
      } catch (hobbes::annotated_error& ae) {
        printAnnotatedError(c, std::cout, ae, hobbes::Constraints());
      } catch (std::exception& ex) {
        std::ostringstream ss;
        printError(c, ss, ex);
        std::string msg = ss.str();
        fdwrite(STDOUT_FILENO, msg.data(), msg.size());
      }
      std::cout.rdbuf(stdoutbuffer);

      // write buffered output to stdout without internal terminators
      for (char c : ss.str()) {
        std::cout << (c==0?'?':c);
      }
      std::cout << std::flush;
      fdwrite(STDOUT_FILENO, static_cast<char>(0));
      break;
    }
    case CMD_REPL_TENV: {
      // can we print out the local type environment?
      str::seq vns, vtys;
      c->dumpTypeEnv(&vns, &vtys);

      for (size_t i = 0; i < std::min(vns.size(), vtys.size()); ++i) {
        std::cout << vns[i] << "::" << vtys[i] << "\n";
      }
      std::cout << std::flush;
      fdwrite(STDOUT_FILENO, static_cast<char>(0));
      break;
    }
    case CMD_REPL_DEFINE: {
      // can we define this variable?
      std::string vname;
      fdread(STDIN_FILENO, &vname);

      std::string expr;
      fdread(STDIN_FILENO, &expr);

      dbglog("define " + vname + " = " + expr);

      // buffer the result to remove any accidental internal terminators
      std::ostringstream ss;
      auto *stdoutbuffer = std::cout.rdbuf(ss.rdbuf());

      try {
        c->define(vname, expr);
        std::cout << vname << " :: " << show(simplifyVarNames(c->unsweetenExpression(c->readExpr(expr))->type()));
      } catch (hobbes::unsolved_constraints& cs) {
        printAnnotatedError(c, std::cout, cs, cs.constraints());
      } catch (hobbes::annotated_error& ae) {
        printAnnotatedError(c, std::cout, ae, hobbes::Constraints());
      } catch (std::exception& ex) {
        printError(c, std::cout, ex);
      }
      std::cout.rdbuf(stdoutbuffer);

      // write buffered output to stdout without internal terminators
      for (char c : ss.str()) {
        std::cout << (c==0?'?':c);
      }
      std::cout << std::flush;

      fdwrite(STDOUT_FILENO, static_cast<char>(0));
      break;
    }
    case CMD_REPL_SEARCH: {
      // search for paths from a source expression to a destination type
      std::string expr, ty;
      fdread(STDIN_FILENO, &expr);
      fdread(STDIN_FILENO, &ty);

      dbglog("search '" + expr + "' ? " + ty);

      std::string msg;
      try {
        std::ostringstream ss;
        auto ses = c->search(expr, ty);
        if (!ses.empty()) {
          std::map<std::string, std::string> stbl;
          for (const auto& se : ses) {
            stbl[se.sym] = show(se.ty);
          }

          str::seqs cols;
          cols.push_back(str::seq());
          cols.push_back(str::seq());
          cols.push_back(str::seq());
          for (const auto& sse : stbl) {
            cols[0].push_back(sse.first);
            cols[1].push_back("::");
            cols[2].push_back(sse.second);
          }
          str::printHeadlessLeftAlignedTable(ss, cols);
        }
        msg = ss.str();
      } catch (std::exception& ex) {
        msg = "*** " + std::string(ex.what());
        dbglog(msg);
      }
      fdwrite(STDOUT_FILENO, msg.data(), msg.size());
      fdwrite(STDOUT_FILENO, static_cast<char>(0));
      break;
    }
    default:
      // any other command is interpreted as a previously-compiled function to execute
      thunkFs[cmd]();
      resetMemoryPool();
      break;
    }
  } catch (std::exception& ex) {
    std::string exn = ex.what();
    dbglog("*** " + exn);
    fdwrite(STDOUT_FILENO, static_cast<int>(0));
    fdwrite(STDOUT_FILENO, exn);
  }
}

using Signames = std::map<int, const char *>;
static Signames rsignames;
static void deadlySignal [[noreturn]] (int sig, siginfo_t*, void*) {
  if (machineREPLLogFD > 0) {
    // a signal handler: nothing here may throw, allocate or lock, so these
    // writes stay best-effort by necessity as well as by choice
    static const char* msg = "RECEIVED DEADLY SIGNAL: ";
    logWrite(machineREPLLogFD, msg, strlen(msg));

    auto s = rsignames.find(sig);
    if (s != rsignames.end()) {
      logWrite(machineREPLLogFD, s->second, strlen(s->second));
    } else {
      static const char* unk = "UNKNOWN SIGNAL";
      logWrite(machineREPLLogFD, unk, strlen(unk));
    }

    static const char* eol = "\n";
    logWrite(machineREPLLogFD, eol, strlen(eol));
  }
  exit(-1);
}

void runMachineREPL(cc* c) {
  // Send the startup message. Unlike the log writes above this one is part of
  // the protocol: the peer waits for this word before sending anything, so a
  // failed or short write leaves it waiting on a REPL that believes it has
  // handshaked. fdwrite is what the rest of this file already uses for the
  // replies -- it writes the whole value or throws.
  int success = 1;
  fdwrite(STDOUT_FILENO, success);
  
  // for now, create a log for all processes run in machine mode
  // this will help us to diagnose errors that cause the process to die
  machineREPLLogFD = open(("./.hproc." + str::from(getpid()) + ".log").c_str(), O_RDWR | O_CREAT, S_IRUSR | S_IWUSR | S_IRGRP | S_IWGRP | S_IROTH | S_IWOTH);
  dbglog("Started machine-controlled process");

#ifdef BUILD_LINUX
  // log deadly signals
  struct sigaction act;
  memset(&act, 0, sizeof(act));
  act.sa_sigaction = deadlySignal;
  act.sa_flags     = SA_SIGINFO;
# define WSIG(s) rsignames[s] = #s; sigaction(s, &act, 0)
  WSIG(SIGSEGV);
  WSIG(SIGBUS);
  WSIG(SIGINT);
  WSIG(SIGPIPE);
  WSIG(SIGABRT);
#endif

  try {
    // dispatch stdin events to our line handler
    hobbes::registerEventHandler(STDIN_FILENO, [](int, void* uc){runMachineREPLStep(reinterpret_cast<cc*>(uc));}, reinterpret_cast<void*>(c));

    // poll for events and dispatch them
    hobbes::runEventLoop();
  } catch (std::exception& ex) {
    dbglog("**** " + std::string(ex.what()));
  }
  dbglog("ending machine REPL");
}

void procSearch(proc* p, const std::string& expr, const std::string& ty) {
  fdwrite(p->write_fd, CMD_REPL_SEARCH);
  fdwrite(p->write_fd, expr);
  fdwrite(p->write_fd, ty);
}

void procDefine(proc* p, const std::string& vname, const std::string& x) {
  fdwrite(p->write_fd, CMD_REPL_DEFINE);
  fdwrite(p->write_fd, vname);
  fdwrite(p->write_fd, x);
}

void procEval(proc* p, const std::string& x) {
  fdwrite(p->write_fd, CMD_REPL_EVAL);
  fdwrite(p->write_fd, x);
}

void procTypeof(proc* p, const std::string& x) {
  fdwrite(p->write_fd, CMD_REPL_TYPEOF);
  fdwrite(p->write_fd, x);
}

void procTypeEnv(proc* p) {
  fdwrite(p->write_fd, CMD_REPL_TENV);
}

void procRead(proc* p, std::ostream* o, uint64_t waitUS) {
  int status = 0;
  if (waitpid(p->pid, &status, WNOHANG) == p->pid) {
    if (!WIFCONTINUED(status)) {
      throw std::runtime_error("Child process terminated");
    }
  }

  while (true) {
    // (poll, not select: see spawn)
    pollfd fd = {p->read_fd, POLLIN, 0};

    int rv = poll(&fd, 1, (waitUS > 0) ? pollTimeoutMS(waitUS) : -1);

    if (rv < 0) {
      if (errno != EINTR) {
        throw std::runtime_error("Wait failed for process data: " + std::string(strerror(errno)));
      }
    } else if (rv == 0) {
      throw std::runtime_error("Timeout reached while waiting for process response");
    } else if (rv > 0) {
      char buf[4096];
      ssize_t rc = read(p->read_fd, buf, sizeof(buf));
      if (rc < 0) {
        throw std::runtime_error("Read error: " + std::string(strerror(errno)));
      } else if (rc == 0) {
        throw std::runtime_error("Read error, pipe stream ended");
      } else {
        // exit when we find the terminating byte
        for (size_t i = 0; i < size_t(rc); ++i) {
          if (buf[i] == 0) {
            o->write(buf, i);
            return;
          }
        }
        o->write(buf, rc);
      }
    }
  }
}

MonoTypePtr refinedType(const proc& p, const std::string& fname, const MonoTypePtr& hasty) {
  fdwrite(p.write_fd, static_cast<int>(0));
  fdwrite(p.write_fd, fname);
  
  std::vector<unsigned char> ty;
  encode(hasty, &ty);
  fdwrite(p.write_fd, ty);
  
  int result = 0;
  fdread(p.read_fd, &result);
  if (result == 0) {
    std::string e;
    fdread(p.read_fd, &e);
    throw std::runtime_error("From pid #" + str::from(p.pid) + ": " + e);
  } else if (result != 1) {
    throw std::runtime_error("Received invalid response #" + str::from(result) + " from remote process " + str::from(p.pid) + " during type refinement.");
  }
  
  ty.clear();
  fdread(p.read_fd, &ty);
  return decode(ty);
}

// compile an expression in a sub-process, return an ID and result type
// to invoke this expression, its ID just has to be sent (plus whatever data it wants to decode)
// to read its result, just read on the process read FD
PrepProcExpr procPrepareExpr(const proc& p, const ExprPtr& e) {
  std::vector<uint8_t> eb;
  encode(e, &eb);

  fdwrite(p.write_fd, static_cast<int>(1));
  fdwrite(p.write_fd, eb);

  int result = 0;
  fdread(p.read_fd, &result);
  if (result == 1) {
    int eid = 0;
    fdread(p.read_fd, &eid);

    std::vector<uint8_t> tb;
    fdread(p.read_fd, &tb);

    return PrepProcExpr(eid, decode(tb));
  } else if (result == 0) {
    std::string msg;
    fdread(p.read_fd, &msg);
    throw std::runtime_error("Error from sub-process: " + msg);
  } else {
    throw std::runtime_error("Invalid reply from sub-process (" + str::from(result) + ")");
  }
}

// an older way of compiling sub-process expressions for remote invocation
int invocationID(const proc& p, const std::string& fname, const MonoTypePtr& hasty) {
  auto la = LexicalAnnotation::null();
  return procPrepareExpr(p, let(".in", fncall(var("readFrom", la), list(var("stdin", la)), la), fncall(assume(var(fname, la), hasty, la), list(var(".in", la)), la), la)).first;
}

}

