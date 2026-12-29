// Resolving a (Process "cmd" p) constraint spawns a process as a side effect
// of type-checking; these cover the opt-in that gates it.

#include <hobbes/hobbes.H>
#include "test.H"

#include <csignal>
#include <dirent.h>
#include <fstream>
#include <set>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

using namespace hobbes;

// STRFR-433927: resolving a (Process "cmd" p) constraint used to fork+execv
// "cmd" as a side effect of type unification -- merely type-checking an
// expression (compileFn here stands in for hi's ':t', a net REPL prepare(),
// or a web GET /?<expr>) ran the command whether or not the expression was
// ever going to be evaluated. Spawning is now denied unless the embedding
// cc explicitly opts in via enableProcessSpawning with an exact-match
// allowlist.
// spawn()'s result is an opaque 'process' primitive type (procman.C's
// mkPidTy), not a C++-liftable long -- discard it with 'let _ = ... in ()'
// so these tests only need compileFn<void()> to type-check, independent of
// that representation, and can focus on whether resolving the constraint
// throws or not.
static std::string processCmdExpr(const std::string& cmd) {
  return "let x = (spawn() :: (Process \"" + cmd + "\" q) => q) in ()";
}

// a command that exists wherever these tests run and speaks the init protocol
// a spawned hobbes sub-process must speak
//
// this used to be "/usr/bin/true", which is neither: it is absent from a
// sandboxed build (the Nix builds CI runs have no /usr/bin at all), and it
// exits without answering. mock-proc is built beside the test binary for
// exactly this purpose, and Spawn's tests find it the same way.
static std::string spawnableCmd() {
  std::string cmd;
  execPath([&](const std::string& ep) {
    struct stat sb {};
    cmd = ep + "/mock-proc";
    if (stat(cmd.c_str(), &sb) != 0) {
      cmd = ep + "/mock-proc-g";
    }
  });
  // mock-proc takes the seconds it should live for, and requires it to be
  // positive; Spawn's tests pass 2 for the same reason
  return cmd + " 2";
}

TEST(Process, processConstraintSpawningDeniedByDefault) {
  hobbes::cc compiler;
  bool threw = false;
  try {
    compiler.compileFn<void()>(processCmdExpr("/usr/bin/true"));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("Process constraint rejected") != std::string::npos);
  }
  EXPECT_TRUE(threw);
}

TEST(Process, processConstraintSpawningOptInAllowsExactCommand) {
  const std::string cmd = spawnableCmd();
  hobbes::cc compiler;
  compiler.enableProcessSpawning({cmd});
  // must not throw: the exact allowlisted command is permitted to spawn
  compiler.compileFn<void()>(processCmdExpr(cmd))();
}

TEST(Process, processConstraintOptInDoesNotAllowOtherCommands) {
  // negative control: opting in for one command must not open the gate for
  // every command
  hobbes::cc compiler;
  compiler.enableProcessSpawning({spawnableCmd()});
  bool threw = false;
  try {
    compiler.compileFn<void()>(processCmdExpr("/usr/bin/false"));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("Process constraint rejected") != std::string::npos);
  }
  EXPECT_TRUE(threw);
}

#if defined(__linux__)
namespace {
// the processes whose parent is this one
std::set<pid_t> childProcesses() {
  std::set<pid_t> r;
  DIR* d = opendir("/proc");
  if (d == nullptr) return r;
  while (const dirent* e = readdir(d)) {
    const pid_t pid = static_cast<pid_t>(atol(e->d_name));
    if (pid <= 0) continue;
    std::ifstream st("/proc/" + std::string(e->d_name) + "/stat");
    std::string line;
    std::getline(st, line);
    // "pid (comm) state ppid ...", and comm may itself hold spaces and ')'
    const size_t close = line.rfind(')');
    if (close == std::string::npos) continue;
    std::istringstream rest(line.substr(close + 1));
    char state = 0;
    long ppid = 0;
    if ((rest >> state >> ppid) && ppid == static_cast<long>(getpid())) {
      r.insert(pid);
    }
  }
  closedir(d);
  return r;
}

std::string hiSubProcessCmd() {
  std::string cmd;
  execPath([&](const std::string& ep) {
    struct stat sb {};
    cmd = ep + "/hi";
    if (stat(cmd.c_str(), &sb) != 0) {
      cmd = ep + "/hi-g";
    }
  });
  return cmd + " -z";
}
}

// A call to a spawned process whose process has gone fails. It used to return
// a value: the bytes of the reply that never came were read as zeros.
//
// Linux only: the failure is an exception thrown through compiled code (which
// ends the process on macOS, see Codec.C), and the child is found in /proc.
TEST(Process, ACallToASubProcessThatHasGoneFails) {
  const std::string cmd = hiSubProcessCmd();
  const std::set<pid_t> before = childProcesses();

  hobbes::cc compiler;
  compiler.enableProcessSpawning({cmd});
  auto f = compiler.compileFn<long(long)>(
    "x", "(spawn() :: (Process \"" + cmd + "\" q) => q).id(x)");

  // while the sub-process is there, it answers
  EXPECT_EQ(f(42L), 42L);

  // the write to a pipe nobody reads must be an error here, not a signal
  struct sigaction ignore {};
  struct sigaction saved {};
  ignore.sa_handler = SIG_IGN;
  sigaction(SIGPIPE, &ignore, &saved);

  size_t ended = 0;
  for (pid_t pid : childProcesses()) {
    if (before.count(pid) == 0) {
      kill(pid, SIGKILL);
      waitpid(pid, nullptr, 0);
      ++ended;
    }
  }
  EXPECT_EQ(ended, size_t(1));

  bool failed = false;
  long r = -1;
  try {
    r = f(42L);
  } catch (const std::exception&) {
    failed = true;
  }
  sigaction(SIGPIPE, &saved, nullptr);
  EXPECT_TRUE(failed);
  EXPECT_EQ(r, -1L);
}
#endif
