#include "test.H"
#include <hobbes/hobbes.H>
#include <hobbes/lang/typepreds.H>
#include <hobbes/reflect.H>
#include <hobbes/util/str.H>
#include <hobbes/util/stream.H>
#include <cerrno>
#include <chrono>
#include <csignal>
#include <fstream>
#include <iostream>
#include <limits>
#include <memory>
#include <sstream>
#include <string>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

using namespace hobbes;

TEST(Str, LexicalAnnotationOutOfRangeLineDoesNotLoop) {
  auto la = LexicalAnnotation::null();
  const size_t invalidLine = std::numeric_limits<size_t>::max();
  EXPECT_TRUE(la.lines(invalidLine, invalidLine).empty());
}

// Run 'body' in a forked child and wait a bounded time for its exit status.
//
// The tests below ask for source lines up to line 2^64. Done right that reads
// three lines; done wrong it is a loop of 2^64 steps, which would hang the
// test run rather than fail it, so the question is asked in a child that can
// be killed. The deadline is far longer than the child needs (it is there
// for the loop that never ends, not to time anything) and is measured on the
// monotonic clock.
//
// The child reports through its exit status alone and leaves by _exit, so it
// neither throws into the test runner nor flushes the runner's output twice.
namespace {
const int childTimedOut = -1;
const int childFailed   = -2; // couldn't be started, or didn't exit normally

template <typename F>
int runInChildWithDeadline(std::chrono::seconds limit, F body) {
  std::cout.flush();
  pid_t pid = fork();
  if (pid < 0) {
    return childFailed;
  } else if (pid == 0) {
    int status = 125;
    try {
      status = body();
    } catch (...) {
    }
    _exit(status);
  }

  const auto deadline = std::chrono::steady_clock::now() + limit;
  while (true) {
    int ws = 0;
    pid_t r = waitpid(pid, &ws, WNOHANG);
    if (r == pid) {
      return WIFEXITED(ws) ? WEXITSTATUS(ws) : childFailed;
    } else if (r < 0 && errno != EINTR) {
      return childFailed;
    } else if (std::chrono::steady_clock::now() >= deadline) {
      kill(pid, SIGKILL);
      while (waitpid(pid, &ws, 0) < 0 && errno == EINTR) { }
      return childTimedOut;
    }
    usleep(2000);
  }
}
}

TEST(Str, LexicalAnnotationLinesPastEndOfBufferStop) {
  // a range that runs past the end of the source returns the lines that
  // exist and stops at the end of the stream rather than iterating up to
  // the (possibly huge) end of the range
  LexicalAnnotation la;
  la.bfptr = std::make_shared<BuffOrFilename>(false, "a\nb\nc");

  // ranges that are small whatever happens can be asked for here
  EXPECT_EQ(la.lines(0, 2).size(), size_t(2));
  EXPECT_EQ(la.lines(0, 100).size(), size_t(3));
  EXPECT_TRUE(la.lines(3, 100).empty());

  // ranges that are not go to a child: 0 if every answer was right, else the
  // number of the first that was wrong
  int status = runInChildWithDeadline(std::chrono::seconds(10), [&la]() {
    const size_t end = std::numeric_limits<size_t>::max();

    str::seq tail = la.lines(1, end);
    if (tail.size() != 2 || tail[0] != "b" || tail[1] != "c") return 1;
    if (la.lines(0, end).size() != 3)                         return 2;
    if (!la.lines(3, end).empty())                            return 3;
    if (!la.lines(end - 1, end).empty())                      return 4;
    return 0;
  });
  EXPECT_TRUE(status != childTimedOut);
  EXPECT_EQ(status, 0);
}

// how the machine REPL (hi -z) shows the source around an error, which hi
// does the same way for itself
namespace hobbes { void printAnnotatedText(cc*, std::ostream&, const LexicalAnnotation&); }

TEST(Str, AnnotatedTextNumbersOnlyTheLinesRead) {
  auto shown = [](const std::string& src, const Pos& p0, const Pos& p1) {
    LexicalAnnotation la;
    la.bfptr = std::make_shared<BuffOrFilename>(false, src);
    la.p0    = p0;
    la.p1    = p1;

    std::ostringstream out;
    hobbes::printAnnotatedText(nullptr, out, la);
    return out.str();
  };
  auto row = [](const std::string& lineno, const std::string& text) {
    return lineno + " " + text + std::string(80 - text.size(), ' ') + "\n";
  };

  // four lines either side of the error, as many as there are. The numbers
  // are as wide as the last line asked for (11 here) though the source ends
  // at line 8, and the last line needs no newline to be shown.
  const std::string eight = "l1\nl2\nl3\nl4\nl5\nl6\nl7\nl8";
  EXPECT_EQ(shown(eight, Pos(7, 1), Pos(7, 2)), row(" 4", "l4") + row(" 5", "l5") + row(" 6", "l6") + row(" 7", "l7") + row(" 8", "l8"));
  EXPECT_EQ(shown(eight, Pos(1, 1), Pos(1, 2)), row("1", "l1") + row("2", "l2") + row("3", "l3") + row("4", "l4") + row("5", "l5"));
  EXPECT_EQ(shown(eight + "\n", Pos(8, 1), Pos(8, 2)), row(" 5", "l5") + row(" 6", "l6") + row(" 7", "l7") + row(" 8", "l8"));
  EXPECT_EQ(shown(eight, Pos(20, 1), Pos(20, 2)), std::string());

  // a range that ends at a line number no source has: the lines that exist
  // are shown, each with its number, and no more numbers than that are made
  // (there used to be one made for every line asked for, and the end of the
  // range was found with an addition that could wrap)
  int status = runInChildWithDeadline(std::chrono::seconds(10), [&]() {
    const size_t end = std::numeric_limits<size_t>::max();
    const std::string pad(19, ' ');
    const std::string want = row(pad + "1", "a") + row(pad + "2", "b") + row(pad + "3", "c");

    if (shown("a\nb\nc", Pos(1, 1), Pos(end, 1))     != want) return 1;
    if (shown("a\nb\nc", Pos(1, 1), Pos(end - 1, 1)) != want) return 2;
    if (shown("a\nb\nc", Pos(1, 1), Pos(end - 4, 1)) != want) return 3;
    if (shown("a\nb\nc", Pos(1, 1), Pos(end - 5, 1)) != want) return 4;
    return 0;
  });
  EXPECT_TRUE(status != childTimedOut);
  EXPECT_EQ(status, 0);
}

TEST(Str, UnescapeTruncatedHexEscape) {
  // unescape runs on string and char literals taken from source text, which
  // the parser reads before anything is compiled, so it has to be safe on
  // arbitrary input. A truncated "\x" escape used to step its iterator past
  // the end of the string and read the byte beyond it.
  // missing digits are treated as zero, so "\x" yields exactly one NUL byte
  std::string none = str::unescape("\\x");
  EXPECT_EQ(none.size(), size_t(1));
  EXPECT_EQ(int(static_cast<unsigned char>(none[0])), 0);

  // a hex escape with only one digit, at the very end: the present digit is
  // the high nibble and the missing one is zero
  std::string one = str::unescape("\\xA");
  EXPECT_EQ(one.size(), size_t(1));
  EXPECT_EQ(int(static_cast<unsigned char>(one[0])), 0xA0);

  // the same cases with leading text, so the escape is not also the first char
  std::string pre = str::unescape("ab\\x");
  EXPECT_EQ(pre.size(), size_t(3));
  EXPECT_EQ(int(static_cast<unsigned char>(pre[2])), 0);

  std::string preOne = str::unescape("ab\\xA");
  EXPECT_EQ(preOne.size(), size_t(3));
  EXPECT_EQ(int(static_cast<unsigned char>(preOne[2])), 0xA0);

  // well-formed escapes are unaffected
  EXPECT_TRUE(str::unescape("\\x41") == "A");
  EXPECT_TRUE(str::unescape("a\\x41b") == "aAb");
  EXPECT_TRUE(str::unescape("\\n").size() == 1 && str::unescape("\\n")[0] == '\n');
  EXPECT_TRUE(str::unescape("\\t").size() == 1 && str::unescape("\\t")[0] == '\t');
  EXPECT_TRUE(str::unescape("plain") == "plain");

  // a trailing lone backslash must also be handled without overrunning: it
  // opens an escape that never completes, so it contributes nothing
  EXPECT_TRUE(str::unescape("abc\\") == "abc");
}

TEST(Str, HobbesStringLiteral) {
  cc compiler;
  auto quote = compiler.compileFn<const array<char>*(const array<char>*)>(
      "value", "hobbesStringLiteral(value)");
  EXPECT_EQ(makeStdString(quote(makeString(""))), "\"\"");
  EXPECT_EQ(makeStdString(quote(makeString("say \"hi\"\\\n\r\t"))),
            "\"say \\\"hi\\\"\\\\\\n\\r\\t\"");

  std::string bytes;
  for (int byte = 0; byte < 256; ++byte) {
    bytes += static_cast<char>(byte);
  }
  const auto* value = makeString(bytes);
  const auto literal = makeStdString(quote(value));
  EXPECT_TRUE(literal.find("\\x00") != std::string::npos);
  EXPECT_TRUE(literal.find("\\x7f\\x80") != std::string::npos);
  EXPECT_EQ(makeStdString(compiler.compileFn<const array<char>*()>(literal)()), bytes);

  auto matches = compiler.compileFn<bool(const array<char>*)>(
      "value", "match value with | " + literal + " -> true | _ -> false");
  EXPECT_TRUE(matches(value));
  bytes[0] = 'x';
  EXPECT_TRUE(!matches(makeString(bytes)));
}

// lean/HobbesCore/StringLiteral.lean proves that reading back what
// hobbesStringLiteral writes gives the string that was written. The proof is
// about a transcription of hobbesStringLiteral, str::trimq and str::unescape
// into Lean, so these cases run the C++ on the inputs the proof turns on.

// the body of a literal up to its first quote outside an escape, where a
// backslash escapes the one character after it (splitBody in the Lean file);
// false if no such quote comes
static bool splitLiteralBody(const std::string& s, std::string* body, std::string* rest) {
  for (size_t i = 0; i < s.size(); ++i) {
    if (s[i] == '"') {
      *body = s.substr(0, i);
      *rest = s.substr(i + 1);
      return true;
    } else if (s[i] == '\\') {
      ++i;
    }
  }
  return false;
}

TEST(Str, HobbesStringLiteralRoundTrip) {
  cc compiler;
  auto quote = compiler.compileFn<const array<char>*(const array<char>*)>(
      "value", "hobbesStringLiteral(value)");

  // writes s as a literal, and reads the literal back three ways: as the
  // parser's action does, as the proof's second theorem does, and by
  // compiling it
  auto roundTrips = [&](const std::string& s, bool compile) {
    const std::string literal = makeStdString(quote(makeString(s)));
    if (str::unescape(str::trimq(literal)) != s) {
      return false;
    }
    std::string body, rest;
    if (literal.size() < 2 || literal[0] != '"' ||
        !splitLiteralBody(literal.substr(1) + "\" tail", &body, &rest) ||
        body != literal.substr(1, literal.size() - 2) || rest != "\" tail") {
      return false;
    }
    return !compile || makeStdString(compiler.compileFn<const array<char>*()>(literal)()) == s;
  };

  // an escape is always two hex digits, so hex digits after one stay text
  EXPECT_EQ(makeStdString(quote(makeString(std::string("\x01" "ab")))), "\"\\x01ab\"");
  EXPECT_EQ(makeStdString(quote(makeString(std::string("\0" "0", 2)))), "\"\\x000\"");

  const std::string cases[] = {
    std::string("\x01" "ab"),   // an escaped byte, then hex digits
    std::string("\x0f" "f"),
    std::string("\0" "0", 2),   // NUL is written \x00, never \0
    std::string("\0", 1),
    "\xff" "ff",
    "\\x41",                    // a backslash then text that reads as an escape
    "\\x4",
    "\\x",
    "\\n",
    "\\t",
    "\\r",
    "\\0",
    "\\\"",
    "\\",                       // ends in a backslash
    "abc\\",
    "\\\\",
    "abc\\\\",
    "a\"b",                     // a quote in the middle, at each end, alone
    "\"a",
    "a\"",
    "\"",
    "\"\"",
    "\\\"\\",
    "'",
    "a\nb\rc\td",
  };
  for (const auto& s : cases) {
    EXPECT_TRUE(roundTrips(s, true));
  }

  // every string of one byte
  for (int b = 0; b < 256; ++b) {
    EXPECT_TRUE(roundTrips(std::string(1, static_cast<char>(b)), true));
  }

  // every string of two bytes, read back by the functions the proof is about
  size_t failed = 0;
  for (int b1 = 0; b1 < 256; ++b1) {
    for (int b2 = 0; b2 < 256; ++b2) {
      const char s[] = {static_cast<char>(b1), static_cast<char>(b2)};
      if (!roundTrips(std::string(s, 2), false)) {
        ++failed;
      }
    }
  }
  EXPECT_EQ(failed, size_t(0));

  // every pair of bytes through the compiler. Compiling 65536 literals takes
  // minutes, so each first byte gets one string that holds it before and
  // after every second byte, which puts each ordered pair next to each other
  // in a literal the lexer and parser read.
  for (int b1 = 0; b1 < 256; ++b1) {
    std::string s;
    for (int b2 = 0; b2 < 256; ++b2) {
      s += static_cast<char>(b1);
      s += static_cast<char>(b2);
    }
    s += static_cast<char>(b1);
    EXPECT_TRUE(roundTrips(s, true));
  }
}

// STRFR-433916: expandPath reaches wordexp() with type-checker-controlled
// text (LoadFile constraints, lib/hobbes/db/bindings.C), so a $(...)/`...`
// command substitution embedded in the path used to run an arbitrary shell
// command before any decision to evaluate the expression. WRDE_NOCMD makes
// wordexp() fail instead of executing it; expandPath falls back to
// returning the input unchanged on any wordexp failure, same as it always
// did for other malformed input.
TEST(Str, ExpandPathDoesNotExecuteCommandSubstitution) {
  std::string marker = "/tmp/hobbes-test-433916-" + str::from(static_cast<long>(getpid()));
  ::unlink(marker.c_str());

  std::string cmdSub = "$(touch " + marker + ")x";
  EXPECT_TRUE(str::expandPath(cmdSub) == cmdSub);
  EXPECT_TRUE(access(marker.c_str(), F_OK) != 0); // command must not have run

  std::string backtick = "`touch " + marker + "`x";
  EXPECT_TRUE(str::expandPath(backtick) == backtick);
  EXPECT_TRUE(access(marker.c_str(), F_OK) != 0);
}

TEST(Str, ExpandPathHandlesZeroWordExpansionWithoutCrashing) {
  // an empty string expands to zero words (verified against libc directly);
  // indexing we_wordv[0] in that case is undefined behavior, previously the
  // ticket's second finding (a trivial DoS on empty/unset-var paths)
  EXPECT_TRUE(str::expandPath("") == "");
}

TEST(Str, ExpandPathStillExpandsHomeDirectory) {
  // negative control: the fix must not break expandPath's actual purpose
  std::string home = str::env("HOME");
  EXPECT_TRUE(!home.empty());
  EXPECT_TRUE(str::expandPath("~") == home);
}

TEST(Str, ExpandPathExpandsVariablesAndUserHome) {
  std::string home = str::env("HOME");
  EXPECT_TRUE(str::expandPath("~/a/b") == home + "/a/b");
  EXPECT_TRUE(str::expandPath("a/~/b") == "a/~/b");

  str::env("HOBBES_TEST_EXPAND_PATH", "xyz");
  EXPECT_TRUE(str::expandPath("/p/$HOBBES_TEST_EXPAND_PATH/q") == "/p/xyz/q");
  EXPECT_TRUE(str::expandPath("/p/${HOBBES_TEST_EXPAND_PATH}.q") == "/p/xyz.q");
  EXPECT_TRUE(str::expandPath("/p/$HOBBES_TEST_EXPAND_PATH_UNSET/q") == "/p//q");

  // no word splitting: a path with a space is one path
  EXPECT_TRUE(str::expandPath("/a b/c") == "/a b/c");

  // a '$' that does not start a variable reference is kept as written
  EXPECT_TRUE(str::expandPath("a$") == "a$");
  EXPECT_TRUE(str::expandPath("$((1+2))") == "$((1+2))");
  EXPECT_TRUE(str::expandPath("${unterminated") == "${unterminated");
}

// OSS-Fuzz 566427894: expandPath used wordexp(), which expands pathname
// patterns with glob(), and glibc's glob() recurses once per directory level
// of the pattern. A LoadFile path with a '*' and thousands of '/'s, written
// in source text, overflowed the stack while it was type checked. A pattern
// is not expanded now at all, so it names the file literally.
TEST(Str, ExpandPathDoesNotGlob) {
  EXPECT_TRUE(str::expandPath("/tmp/*") == "/tmp/*");
  EXPECT_TRUE(str::expandPath("/t?p/[a-z]") == "/t?p/[a-z]");

  std::string deep = "*" + std::string(20000, '/') + "x";
  EXPECT_TRUE(str::expandPath(deep) == deep);

  // and through the type checker, the way the fuzzer reached it: the file
  // does not exist, so this is a type error, not a crash
  cc c;
  EXPECT_EXCEPTION(c.define("f", "inputFile :: (LoadFile \"" + deep + "\" w) => w"));
}

TEST(Str, relativePathInRoot) {
  std::string p;

  // an ordinary path comes back relative, with no leading '/'
  EXPECT_TRUE(str::relativePathInRoot("/index.html", &p) && p == "index.html");
  EXPECT_TRUE(str::relativePathInRoot("/a/b/c.txt", &p) && p == "a/b/c.txt");
  EXPECT_TRUE(str::relativePathInRoot("init.hob", &p) && p == "init.hob");

  // '.' and empty segments drop out
  EXPECT_TRUE(str::relativePathInRoot("/./a//b/./c", &p) && p == "a/b/c");
  EXPECT_TRUE(str::relativePathInRoot("///", &p) && p.empty());

  // '..' pops the segment before it, and is fine while it stays in the root
  EXPECT_TRUE(str::relativePathInRoot("/a/../b", &p) && p == "b");
  EXPECT_TRUE(str::relativePathInRoot("/a/b/../../a/c", &p) && p == "a/c");

  // a '..' with nothing left to pop names a file outside the root: refused,
  // not clamped to the root, so a request for it resolves to nothing at all
  EXPECT_FALSE(str::relativePathInRoot("/../etc/hosts", &p));
  EXPECT_FALSE(str::relativePathInRoot("/../../../../../../etc/hosts", &p));
  EXPECT_FALSE(str::relativePathInRoot("/a/../../etc/hosts", &p));
  EXPECT_FALSE(str::relativePathInRoot("..", &p));

  // an empty path names nothing
  EXPECT_FALSE(str::relativePathInRoot("", &p));

  // a segment that merely starts with dots is an ordinary name
  EXPECT_TRUE(str::relativePathInRoot("/..a/b", &p) && p == "..a/b");
  EXPECT_TRUE(str::relativePathInRoot("/.hidden", &p) && p == ".hidden");
}

// Resolving an (Ls "pattern" x) constraint globs the filesystem and puts the
// matching names *into the type*, as a side effect of type-constraint
// resolution rather than evaluation. The names come back out of a plain
// type-check -- the error below reports them -- so a net REPL prepare(), a
// web GET /?<expr> or a ':t' on pasted text can enumerate the filesystem of
// the host running the compiler without evaluating anything.
static std::string lsExpr(const std::string& pattern) {
  return "let f = ((\\x.x) :: (Ls \"" + pattern + "\" ps) => (ps -> ps)) in ()";
}

// a directory of our own, so the test does not depend on what is in /tmp
struct LsDir {
  std::string dir;
  LsDir() {
    this->dir = "/tmp/hobbes-ls-unittest." + str::from(getpid());
    if (::mkdir(this->dir.c_str(), 0700) != 0 && errno != EEXIST) {
      throw std::runtime_error("cannot make a test directory to list: " + this->dir);
    }
    for (const char* n : {"a.txt", "b.txt"}) {
      std::string f = this->dir + "/" + n;
      std::ofstream o(f.c_str());
      o << "x";
      o.close();
      if (!o) {
        throw std::runtime_error("cannot make a file to list: " + f);
      }
    }
    // the tests below are only meaningful if there is something to match
    if (str::paths(this->glob()).size() != 2) {
      throw std::runtime_error("test directory did not glob to its two files: " + this->glob());
    }
  }
  ~LsDir() {
    for (const char* n : {"a.txt", "b.txt"}) {
      ::unlink((this->dir + "/" + n).c_str());
    }
    ::rmdir(this->dir.c_str());
  }
  std::string glob() const { return this->dir + "/*.txt"; }
};

TEST(Str, LsConstraintGlobbingDeniedByDefault) {
  LsDir d;
  hobbes::cc client;
  bool threw = false;
  try {
    client.compileFn<void()>(lsExpr(d.glob()));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("Ls constraint rejected") != std::string::npos);
    // and the names it refused to expand are not in the message
    EXPECT_TRUE(std::string(ex.what()).find("a.txt") == std::string::npos);
  }
  EXPECT_TRUE(threw);
}

// the type the glob expanded into, as the compiler shows it
static std::string lsInferredType(hobbes::cc& c, const std::string& pattern) {
  return show(c.unsweetenExpression(c.readExpr(
    "((\\x.x) :: (Ls \"" + pattern + "\" ps) => (ps -> ps))"))->type());
}

TEST(Str, LsConstraintGlobbingAllowedWithExactAllowlist) {
  LsDir d;
  hobbes::cc client;
  client.enableFilesystemGlobs({d.glob()});
  // must not throw: the exact allowlisted pattern is permitted to expand
  client.compileFn<void()>(lsExpr(d.glob()))();

  // ... and the names it matched really did reach the type, so the denial
  // tests above are withholding something rather than nothing
  std::string t = lsInferredType(client, d.glob());
  EXPECT_TRUE(t.find("a.txt") != std::string::npos);
  EXPECT_TRUE(t.find("b.txt") != std::string::npos);
}

TEST(Str, LsConstraintAllowlistIsPatternSpecific) {
  // negative control: opting in for one pattern must not open the gate for
  // every pattern
  LsDir d;
  hobbes::cc client;
  client.enableFilesystemGlobs({d.dir + "/*.other"});
  bool threw = false;
  try {
    client.compileFn<void()>(lsExpr(d.glob()));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("Ls constraint rejected") != std::string::npos);
  }
  EXPECT_TRUE(threw);
}

TEST(Str, LsConstraintGlobbingAllowedForAnyPattern) {
  LsDir d;
  hobbes::cc client;
  client.enableFilesystemGlobs();
  client.compileFn<void()>(lsExpr(d.glob()))();

  std::string t = lsInferredType(client, d.glob());
  EXPECT_TRUE(t.find("a.txt") != std::string::npos);
}

// Where a string taken from an untrusted source is about to be treated as
// code, it has to be held to what a legitimate producer emits rather than to
// whatever happens to parse. hog's log statement names are the case this
// exists for (STRFR-434035): a name off an unauthenticated batchrecv
// connection is bound as a symbol and spliced into hobbes source text that
// the daemon then compiles, so a name carrying hobbes syntax rewrote the
// compiled expression.
TEST(Str, isIdentifier) {
  // what producers actually emit -- HSTORE(group, name, ...) names a C++ token
  EXPECT_TRUE(str::isIdentifier("coordinate"));
  EXPECT_TRUE(str::isIdentifier("seq"));
  EXPECT_TRUE(str::isIdentifier("_private"));
  EXPECT_TRUE(str::isIdentifier("write_2_x"));
  EXPECT_TRUE(str::isIdentifier("A1"));

  // the injection shape from the finding: a name that closes the template and
  // continues with an expression of its own
  EXPECT_FALSE(str::isIdentifier("z, (), \\_.let _ = (unsafeCast(0x414141414141L)::{x:long}).x <- 1L in ()"));

  // and the pieces that make it work
  EXPECT_FALSE(str::isIdentifier(""));
  EXPECT_FALSE(str::isIdentifier("1leading"));
  EXPECT_FALSE(str::isIdentifier("has space"));
  EXPECT_FALSE(str::isIdentifier("has,comma"));
  EXPECT_FALSE(str::isIdentifier("paren()"));
  EXPECT_FALSE(str::isIdentifier("back\\slash"));
  EXPECT_FALSE(str::isIdentifier("dot.dot"));
  EXPECT_FALSE(str::isIdentifier(std::string("nul\0byte", 8)));
  EXPECT_FALSE(str::isIdentifier("\xff\xfe"));
}

// Where a length arrives as untrusted text -- an HTTP Content-Length is the
// case this exists for (STRFR-433996) -- it must not be parsed with
// ">> size_t", which turns "-1" into SIZE_MAX and lets the reader buffer
// without limit. parseNonNegative accepts only decimal digits, refuses a sign,
// overflow, or a value past the caller's bound.
TEST(Str, parseNonNegative) {
  size_t v = 123;

  // ordinary values, within the bound
  EXPECT_TRUE(str::parseNonNegative("0", 1000, &v) && v == 0);
  EXPECT_TRUE(str::parseNonNegative("42", 1000, &v) && v == 42);
  EXPECT_TRUE(str::parseNonNegative("1000", 1000, &v) && v == 1000);

  // an untrusted "-1": a sign is not a digit, so it is refused rather than
  // wrapping to SIZE_MAX as ">> size_t" would
  EXPECT_FALSE(str::parseNonNegative("-1", std::numeric_limits<size_t>::max(), &v));
  EXPECT_FALSE(str::parseNonNegative("+5", 1000, &v));

  // junk, whitespace, empty
  EXPECT_FALSE(str::parseNonNegative("", 1000, &v));
  EXPECT_FALSE(str::parseNonNegative("12x", 1000, &v));
  EXPECT_FALSE(str::parseNonNegative(" 12", 1000, &v));
  EXPECT_FALSE(str::parseNonNegative("0x10", 1000, &v));

  // past the caller's bound
  EXPECT_FALSE(str::parseNonNegative("1001", 1000, &v));

  // an overflowing decimal is refused, not wrapped
  EXPECT_FALSE(str::parseNonNegative("99999999999999999999999999", std::numeric_limits<size_t>::max(), &v));
}

TEST(Str, SplittingOnAnEmptyStringSplitsNothing) {
  using Strs = std::vector<std::string>;
  for (const std::string& s : {std::string(""), std::string("a"), std::string("a,b")}) {
    EXPECT_TRUE(hobbes::str::csplit(s, "") == Strs({s}));
    EXPECT_TRUE(hobbes::string::csplit(s, "") == Strs({s}));
  }
  // (what it does otherwise is as before)
  for (const auto& split : {&hobbes::str::csplit, &hobbes::string::csplit}) {
    EXPECT_TRUE(split("", ",") == Strs({""}));
    EXPECT_TRUE(split("a,b,", ",") == Strs({"a", "b", ""}));
    EXPECT_TRUE(split("a--b", "--") == Strs({"a", "b"}));
  }
}

TEST(Str, SplitConstraintAgreesBothWaysOnAnEmptyDelimiter) {
  hobbes::cc c;
  const TEnvPtr tenv = c.typeEnv();
  const auto str = [](const std::string& s) { return MonoTypePtr(TString::make(s)); };
  const auto strs = [&](const std::vector<std::string>& ss) {
    Record::Members ms;
    for (size_t i = 0; i < ss.size(); ++i) {
      ms.push_back(Record::Member(".f" + std::to_string(i), str(ss[i])));
    }
    return MonoTypePtr(Record::make(ms));
  };
  const auto split = [](const MonoTypePtr& s, const MonoTypePtr& d, const MonoTypePtr& r) {
    return std::make_shared<Constraint>("Split", MonoTypes({s, d, r}));
  };
  const MonoTypePtr x = TVar::make("x");
  // what x is found to be (itself, if nothing is)
  const auto solve = [&](const ConstraintPtr& cst) {
    MonoTypeUnifier u(tenv);
    Definitions ds;
    refine(tenv, cst, &u, &ds);
    return u.substitute(x);
  };
  const auto satisfiedBy = [&](const ConstraintPtr& cst) { Definitions ds; return satisfied(tenv, cst, &ds); };
  const auto satisfiableBy = [&](const ConstraintPtr& cst) { Definitions ds; return satisfiable(tenv, cst, &ds); };

  EXPECT_TRUE(*solve(split(str("a,b"), str(""), x)) == *strs({"a,b"}));
  EXPECT_TRUE(*solve(split(x, str(""), strs({"a,b"}))) == *str("a,b"));
  EXPECT_TRUE(satisfiedBy(split(str("a,b"), str(""), strs({"a,b"}))));

  // no string splits into two on an empty delimiter
  EXPECT_TRUE(*solve(split(x, str(""), strs({"a", "b"}))) == *x);
  EXPECT_FALSE(satisfiableBy(split(x, str(""), strs({"a", "b"}))));
  EXPECT_FALSE(satisfiedBy(split(str("ab"), str(""), strs({"a", "b"}))));

  EXPECT_TRUE(*solve(split(str("a,b"), str(","), x)) == *strs({"a", "b"}));
  EXPECT_TRUE(*solve(split(x, str(","), strs({"a", "b"}))) == *str("a,b"));
}

TEST(Str, ReadInt128RefusesWhatIsOutOfRange) {
  const auto shown = [](const std::string& s) {
    __int128 x = 42;
    if (!readInt128(s, &x)) {
      return std::string("refused");
    }
    std::ostringstream ss;
    printInt128(ss, x);
    return ss.str();
  };
  const std::string max = "170141183460469231731687303715884105727";
  const std::string min = "-170141183460469231731687303715884105728";

  EXPECT_EQ(shown(max), max);
  EXPECT_EQ(shown(min), min);
  EXPECT_EQ(shown("170141183460469231731687303715884105728"), std::string("refused"));
  EXPECT_EQ(shown("-170141183460469231731687303715884105729"), std::string("refused"));

  // values that come back into range modulo 2^128, or whose place values do
  EXPECT_EQ(shown("340282366920938463463374607431768211456"), std::string("refused")); // 2^128
  EXPECT_EQ(shown("340282366920938463463374607431768211457"), std::string("refused"));
  EXPECT_EQ(shown("9000000000000000000000000000000000000000"), std::string("refused"));
  EXPECT_EQ(shown("-9000000000000000000000000000000000000000"), std::string("refused"));
  for (size_t n = 40; n < 200; ++n) {
    EXPECT_EQ(shown("1" + std::string(n - 1, '0')), std::string("refused"));
    EXPECT_EQ(shown("-" + std::string(n, '9')), std::string("refused"));
  }

  EXPECT_EQ(shown("0"), std::string("0"));
  EXPECT_EQ(shown("-0"), std::string("0"));
  EXPECT_EQ(shown(std::string(500, '0')), std::string("0"));
  EXPECT_EQ(shown(std::string(500, '0') + max), max);
  EXPECT_EQ(shown("-" + std::string(500, '0') + min.substr(1)), min);

  for (const std::string& s : {std::string(""), std::string("-"), std::string("--1"), std::string("+1"), std::string("12x"), std::string("x12"), std::string(" 1"), std::string("1-")}) {
    EXPECT_EQ(shown(s), std::string("refused"));
  }
}
