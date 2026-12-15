
#include <hobbes/hobbes.H>
#include <hobbes/ipc/prepl.H>
#include "test.H"

#include <csignal>
#include <fcntl.h>
#include <iostream>
#include <sys/resource.h>
#include <sys/select.h>
#include <sys/wait.h>
#include <unistd.h>

using namespace hobbes;

static proc* hiSession() {
  static proc p;
  static bool init = false;
  if (!init) {
    execPath([&](std::string const& ep) -> void {
      try {
        spawn(ep + "/hi -z", &p);
      } catch (std::exception&) {
        spawn(ep + "/hi-g -z", &p);
      }
    });
    // one session for the whole group: without this every call launched
    // another hi and left it running until the test process exited
    init = true;
  }
  return &p;
}

static std::string exprEval(const std::string& x) {
  proc* p = hiSession();
  procEval(p, x);
  std::ostringstream ss;
  procRead(p, &ss);
  return ss.str();
}

std::string exprTypeof(const std::string& x) {
  proc* p = hiSession();
  procTypeof(p, x);
  std::ostringstream ss;
  procRead(p, &ss);
  return ss.str();
}

std::string exprTEnv() {
  proc* p = hiSession();
  procTypeEnv(p);
  std::ostringstream ss;
  procRead(p, &ss);
  return ss.str();
}

TEST(PREPL, EvalBasicExprs) {
  EXPECT_EQ(exprEval("1+1"), "2");
  EXPECT_TRUE(exprEval("undefinedVariableNameForTest").find("undefinedVariableNameForTest") != std::string::npos);
}

TEST(PREPL, Typeof) {
  EXPECT_EQ(exprTypeof("1+1"), "int");
  EXPECT_EQ(exprTypeof("[x|x<-[0..10],x%2==0]"), "[int]");
  EXPECT_EQ(exprTypeof("[i|i<-just(3)|z<-just(\"chicken\")]"), "(() + int)");
  EXPECT_EQ(exprTypeof("[z|i<-just(3)|z<-just(\"chicken\")]"), "(() + [char])");
  EXPECT_EQ(exprTypeof("fmap(size,[z|i<-just(3)|z<-just(\"chicken\")])"), "(() + long)");
}

TEST(PREPL, TEnvWithoutHiddenTCs) {
  EXPECT_TRUE(exprTEnv().find(".genc.") == std::string::npos);
}


// The waits on a child's pipe are with poll. They were with select, whose
// fd_set holds descriptors below FD_SETSIZE (1024): FD_SET of a larger one
// writes outside the set, on the stack of spawn and procRead.
namespace {
// holds descriptors open so that the next one opened is numbered 'atLeast' or
// more, for as long as this lives; 'ok' is false where the process may not
// have that many
struct HighDescriptors {
  std::vector<int> held;
  struct rlimit    before;
  bool             raised = false;
  bool             ok     = false;

  explicit HighDescriptors(int atLeast) {
    if (::getrlimit(RLIMIT_NOFILE, &this->before) != 0) { return; }
    const rlim_t need = static_cast<rlim_t>(atLeast) + 64;
    if (this->before.rlim_cur != RLIM_INFINITY && this->before.rlim_cur < need) {
      if (this->before.rlim_max != RLIM_INFINITY && this->before.rlim_max < need) { return; }
      struct rlimit more = this->before;
      more.rlim_cur = need;
      if (::setrlimit(RLIMIT_NOFILE, &more) != 0) { return; }
      this->raised = true;
    }
    // (close-on-exec: a child has no use for them)
    for (;;) {
      int fd = ::open("/dev/null", O_RDONLY | O_CLOEXEC);
      if (fd < 0) { return; }
      this->held.push_back(fd);
      if (fd >= atLeast) { break; }
    }
    this->ok = true;
  }
  ~HighDescriptors() {
    for (int fd : this->held) { ::close(fd); }
    if (this->raised) { ::setrlimit(RLIMIT_NOFILE, &this->before); }
  }
};

// a spawned process, ended and reaped when this goes
struct Child {
  proc p;
  bool spawned = false;
  Child() { this->p.pid = -1; this->p.read_fd = -1; this->p.write_fd = -1; }
  ~Child() {
    if (this->spawned) {
      ::close(this->p.write_fd);
      ::close(this->p.read_fd);
      ::kill(this->p.pid, SIGTERM);
      int status = 0;
      ::waitpid(this->p.pid, &status, 0);
    }
  }
};
}

TEST(PREPL, AChildIsReadOnADescriptorPastFDSETSIZE) {
  HighDescriptors high(FD_SETSIZE + 8);
  if (!high.ok) {
    std::cout << "    (skipped: this process may not have " << (FD_SETSIZE + 8) << " descriptors)" << std::endl;
    return;
  }

  Child child;
  execPath([&](std::string const& ep) -> void {
    try {
      spawn(ep + "/hi -z", &child.p);
    } catch (std::exception&) {
      spawn(ep + "/hi-g -z", &child.p);
    }
    child.spawned = true;
  });
  EXPECT_TRUE(child.spawned);
  EXPECT_TRUE(child.p.read_fd > FD_SETSIZE);

  procEval(&child.p, "20+22");
  std::ostringstream ss;
  procRead(&child.p, &ss, 60 * 1000 * 1000);
  EXPECT_EQ(ss.str(), "42");
}
