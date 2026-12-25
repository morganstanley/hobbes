#include "test.H"
#include <hobbes/hobbes.H>
#include <hobbes/parse/lalr.H>
#include <fstream>
#include <map>
#include <random>
#include <string>
#include <sys/stat.h>
#include <unistd.h>

using namespace hobbes;

static cc& c() { static __thread cc* x = nullptr; if (x == nullptr) { x = new cc(); } return *x; }

// an expression whose operators associate to the left nests one level per term,
// while the parser's own stack stays flat -- so the tree it builds is as deep as
// the input describes
static std::string leftNestedSum(size_t terms) {
  std::string r = "x";
  for (size_t i = 0; i < terms; ++i) {
    r += "+x";
  }
  return r;
}

TEST(Parse, DeeplyNestedExpressionsAreRejected) {
  // reading source text is on the near side of the trust boundary (see
  // SECURITY.md), and every walk over a parsed expression recurs through its
  // nesting -- the expression's own destructor first among them. Deep enough
  // input used to run the stack out rather than being rejected; the depth here
  // is well past what a stack can hold, so an unfixed build crashes on it
  // rather than failing this test
  EXPECT_EXCEPTION(c().readExpr(leftNestedSum(150000)));

  // the same is true of a chain of applications
  std::string apps = "f";
  for (size_t i = 0; i < 150000; ++i) {
    apps += "(1)";
  }
  EXPECT_EXCEPTION(c().readExpr(apps));

  // and the process is still usable afterwards -- the rejected expression was
  // released a level at a time rather than through the recursive destructor
  // chain that dropping it would otherwise run
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
}

TEST(Parse, FailedParsesReleaseDeepExpressionsIteratively) {
  // the nesting bound guards what the parser returns, but a parse that fails
  // can strand a deep tree where the bound cannot reach it: an operator chain
  // inside a call that is never closed fails at end of file ("expecting ) or
  // ','"), and by then the chain -- one level of nesting per term -- is
  // referenced from the parser's book-keeping rather than from any expression
  // the nesting check will see. Releasing it ran the recursive destructor
  // cascade, one stack frame per level, that OSS-Fuzz 554085275 reports as a
  // stack overflow in App::~App under fuzz-parse-expr (116KB of `N<N<N<...`
  // with one unclosed paren). Expression teardown is now iterative at the
  // source (see expr.C), so the failed parse throws its syntax error and the
  // stranded tree is drained a node at a time; an unfixed build crashes here
  // -- measured at 300,000 terms even without sanitizer-sized frames --
  // rather than failing the test.
  std::string chain = "N(";
  for (size_t i = 0; i < 300000; ++i) {
    chain += "N<";
  }
  chain += "N"; // and the '(' is never closed
  EXPECT_EXCEPTION(c().readExpr(chain));

  // and the process is still usable afterwards
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
}

// whether reading the source fails for nesting past the limit, as opposed to
// any other reason (a syntax error would also throw, and would prove nothing)
static bool rejectedForNesting(const std::string& src) {
  try {
    c().readExpr(src);
    return false;
  } catch (const std::exception& ex) {
    return std::string(ex.what()).find("past the limit") != std::string::npos;
  }
}

TEST(Parse, DeepExpressionsCompiledMidParseAreRejected) {
  // the nesting bound is checked on what the parser returns, but some grammar
  // actions compile a sub-expression while the parse is still under way -- a
  // pattern function's body, a match row's result, the body under a `let` with
  // a pattern, a comprehension's body, a parse rule's reduction -- and
  // compiling walks it, one stack frame per level: the match compiler renames
  // pattern variables by substitution, for one. OSS-Fuzz 556791547 is a `\x.`
  // whose body is a chain of 11,000 `<` comparisons; the parser never got to
  // bound it, because substVarF overflowed the stack first. Those compilers
  // now bound what they are handed, so each shape below is rejected for its
  // depth (checked by message, since a syntax error would also throw); an
  // unfixed build crashes here rather than failing the test.
  std::string chain = "N";
  for (size_t i = 0; i < 300000; ++i) {
    chain += "<N";
  }

  // each shape reads as the construct it is meant to be when it is shallow
  EXPECT_TRUE(c().readExpr("\\x.y<-N<N")                     != nullptr);
  EXPECT_TRUE(c().readExpr("match 1 with | _ -> N<N")         != nullptr);
  EXPECT_TRUE(c().readExpr("let (a, b) = p in N<N")           != nullptr);
  EXPECT_TRUE(c().readExpr("[N<N | x <- xs]")                 != nullptr);
  EXPECT_TRUE(c().readExpr("parse { S := x:\"a\" { N<N } }") != nullptr);

  // and is rejected for its depth when it is not
  EXPECT_TRUE(rejectedForNesting("\\x.y<-" + chain));                     // the reported shape
  EXPECT_TRUE(rejectedForNesting("match 1 with | _ -> " + chain));
  EXPECT_TRUE(rejectedForNesting("let (a, b) = p in " + chain));
  EXPECT_TRUE(rejectedForNesting("[" + chain + " | x <- xs]"));
  EXPECT_TRUE(rejectedForNesting("[1 | x <- " + chain + "]"));        // the source is copied mid-parse too
  EXPECT_TRUE(rejectedForNesting("parse { S := x:\"a\" { " + chain + " } }"));

  // the action for a parenthesised expression copies it, which also recurs
  // once per level before the parser's bound sees the tree
  EXPECT_TRUE(c().readExpr("(N<N)") != nullptr);
  EXPECT_TRUE(rejectedForNesting("(" + chain + ")"));

  // and the process is still usable afterwards
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
  EXPECT_EQ(c().compileFn<int()>("(\\x.x+1)(1)")(), 2);
}

TEST(Parse, PatternsBindingTooManyNamesAreRejected) {
  // the match compiler's result nests one 'let' per name a pattern binds, so
  // a shallow pattern can compile to a deep expression: a tuple pattern of
  // 80,000 variables is 80,000 nested lets, and the grammar action copied
  // that (one frame per level) before the parser's nesting bound saw it --
  // a stack overflow. The result is now bounded as it leaves the match
  // compiler; an unfixed build crashes here rather than failing the test.
  auto tuplePattern = [](size_t n) {
    std::string vals, vars;
    for (size_t i = 0; i < n; ++i) {
      vals += (i == 0 ? "" : ",") + std::string("1");
      vars += (i == 0 ? "x" : ",x") + str::from(i);
    }
    return std::make_pair(vals, vars);
  };

  // a pattern binding a few hundred names still compiles and runs
  auto small = tuplePattern(300);
  EXPECT_EQ(c().compileFn<int()>("match (" + small.first + ") with | (" + small.second + ") -> x299")(), 1);

  auto wide = tuplePattern(80000);
  EXPECT_TRUE(rejectedForNesting("match (" + wide.first + ") with | (" + wide.second + ") -> 1"));
  EXPECT_TRUE(rejectedForNesting("\\(" + wide.second + ").1")); // not copied mid-parse, so this one was already rejected
  EXPECT_TRUE(rejectedForNesting("let (" + wide.second + ") = p in 1"));

  // and the process is still usable afterwards
  EXPECT_EQ(c().compileFn<int()>("(\\x.x+1)(1)")(), 2);
}

TEST(Parse, DeepQuotedExpressionsAreRejected) {
  // a quoted expression is folded into a type as it is parsed, and making
  // that type walks the expression (TExpr::make interns it by its structure,
  // and used to by printing it) -- one stack frame per level, before the
  // parse has returned anything the nesting bound could be checked on. That
  // holds wherever a quote may appear: as an expression, and as a type in a
  // module's type definition. The quote's expression is now bounded before
  // the type is made; an unfixed build crashes in that walk here rather than
  // failing the test.
  std::string chain = "N";
  for (size_t i = 0; i < 150000; ++i) {
    chain += "<N";
  }

  EXPECT_TRUE(c().readExpr("`N<N`") != nullptr);
  EXPECT_TRUE(rejectedForNesting("`" + chain + "`"));

  EXPECT_TRUE(c().readModule("type Q = `N<N`") != nullptr);
  try {
    c().readModule("type Q = `" + chain + "`");
    EXPECT_TRUE(false);
  } catch (const std::exception& ex) {
    EXPECT_TRUE(std::string(ex.what()).find("past the limit") != std::string::npos);
  }

  // and the process is still usable afterwards
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
}

TEST(Parse, ExpressionsWithinTheNestingLimitStillParse) {
  // ordinary expressions are nowhere near the limit, and expressions that are
  // deeply nested but still within it read as they always have
  EXPECT_TRUE(c().readExpr(leftNestedSum(500)) != nullptr);

  std::string hundred = "0";
  for (size_t i = 0; i < 100; ++i) {
    hundred += "+1";
  }
  EXPECT_EQ(c().compileFn<int()>(hundred)(), 100);
}

TEST(Parse, NestingDepthAndRelease) {
  // nesting depth counts levels of expression, so a variable is one level and
  // each operator applied to it adds another
  EXPECT_EQ(nestingDepth(c().readExpr("x")), size_t(1));
  EXPECT_EQ(nestingDepth(c().readExpr("x+1")), size_t(2));
  EXPECT_EQ(nestingDepth(c().readExpr("(x+1)*2")), size_t(3));

  // and both it and the level-at-a-time release run without recursing, so they
  // hold up on a tree too deep to walk recursively
  ExprPtr e = c().readExpr(leftNestedSum(500));
  EXPECT_EQ(nestingDepth(e), size_t(501));
  releaseNesting(e);
  EXPECT_TRUE(e == nullptr);
}

// The scanner used to carry a backtracking state stack -- one entry per
// character scanned while matching a token -- in a buffer allocated once at
// (YY_BUF_SIZE + 2) states and never grown, so a token longer than 16,386
// characters wrote four bytes past the end of it for every further character
// (OSS-Fuzz testcase 6480698828193792, which ASan reports as a
// heap-buffer-overflow WRITE in yylex). The buffer existed only to support one
// rule's trailing context; nothing bounded a token against it.
static const size_t pastTheOldStateBuffer = 20000;

TEST(Parse, TokensLongerThanTheScanBufferAreSafe) {
  // an identifier is the plainest way to ask for one long token
  const std::string longIdent(pastTheOldStateBuffer, 'a');
  ExprPtr e = c().readExpr(longIdent);
  EXPECT_TRUE(e != nullptr);
  EXPECT_EQ(show(e), longIdent);

  // as is a string literal, which reads as one token of its own
  EXPECT_TRUE(c().readExpr("\"" + longIdent + "\"") != nullptr);

  // a regex literal that long is one token too, and is rejected for its term
  // count -- the point here is that it is rejected rather than overrunning the
  // scanner on the way
  EXPECT_EXCEPTION(c().readExpr("'" + longIdent + "'"));

  // and the compiler still works afterwards
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
}

TEST(Parse, IndentedDefinitionsStillRead) {
  // the rule that reads indentation needs a character or two of lookahead to
  // tell an indented definition from a comment, and it asks for that by
  // matching and giving back rather than by trailing context. This is the
  // behaviour that depends on it: members of a class or instance are found by
  // their indentation, and an indented comment is not one of them.
  // (test/Objects.C covers this too, but only on a non-clang build.)
  cc lc;
  compile(&lc, lc.readModule(
    "class Sizeable a where\n"
    "  sizeOfIt :: a -> int\n"
    "instance Sizeable int where\n"
    "  sizeOfIt _ = 4\n"
    "instance Sizeable [char] where\n"
    "  // an indented comment is not a member\n"
    "  sizeOfIt _ = 7\n"
  ));
  EXPECT_EQ(lc.compileFn<int()>("sizeOfIt(1) + sizeOfIt(\"ab\")")(), 11);
}

// The lexer keeps state between tokens -- which start condition it is in, and
// the off-side-rule bookkeeping (whether an indent is significant, and a stack
// of that for each bracket opened) -- and a parse that fails leaves that state
// wherever the failure found it. It used to stay there for the next parse, of
// any text, in the same process: an unterminated block comment left every
// later input read as comment, and a class body cut short left later inputs
// with an indent token where none belongs. Each parse now begins and ends with
// the lexer's state as a fresh process would have it.
TEST(Parse, AFailedParseLeavesNoLexerStateBehind) {
  // an unterminated block comment: the scanner is left inside it
  EXPECT_EXCEPTION(c().readExpr("1 + /* never closed"));
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");

  // a class body cut short: 'class' made indentation significant, and nothing
  // made it insignificant again
  cc lc;
  EXPECT_EXCEPTION(lc.readModule("class Foo a where\n  f :: int ->"));
  EXPECT_EQ(lc.compileFn<int()>("1 +\n  2")(), 3);

  // a bracket left open inside that class body: the indent flag was saved on
  // the bracket stack and never popped
  EXPECT_EXCEPTION(lc.readModule("class Bar a where\n  g :: (int,"));
  EXPECT_EQ(lc.compileFn<int()>("(1 +\n  2) +\n  3")(), 6);

  // and a parse that ends by throwing from inside a reduction (here a regex
  // literal over its term limit) is finished the same as one that returns:
  // the buffer it ran on is closed and nothing of it is left open
  EXPECT_EXCEPTION(c().readExpr("'" + std::string(2000, 'a') + "'"));
  EXPECT_EQ(openParseCount(), size_t(0));
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
}

// a parser generated from a `parse { ... }` grammar first works out which of
// its rules can derive the empty string. That pass walked a set while erasing
// from it -- erasing the element its iterator named, then stepping the dead
// iterator -- which is undefined behaviour reached by any grammar with a rule
// that can be empty (a debug libstdc++ reports "attempt to increment a
// singular iterator"; an ordinary build reads freed memory and may crash or
// mis-classify a rule). Nullable rules are common (an optional prefix, an
// empty list), so the parser they produce should just work.
TEST(Parse, GrammarsWithNullableRulesAreGenerated) {
  // O is nullable directly, P only through O: both must be seen as such for
  // "a" to be accepted at all
  cc lc;
  lc.define("np", "parse { S := p:P \"a\" { p }   P := o:O { o }   O := \"b\" { 1 } | { 0 } }");

  EXPECT_EQ(lc.compileFn<int()>("match np(\"a\")  with | |1=x| -> x | _ -> -1")(), 0);
  EXPECT_EQ(lc.compileFn<int()>("match np(\"ba\") with | |1=x| -> x | _ -> -1")(), 1);
  EXPECT_EQ(lc.compileFn<int()>("match np(\"bb\") with | |1=x| -> x | _ -> -1")(), -1);
  EXPECT_EQ(lc.compileFn<int()>("match np(\"\")   with | |1=x| -> x | _ -> -1")(), -1);
}

// A parse that fails has to free what it made, in each of the ways it can
// fail, and in three of them it didn't:
//
//  * The parser reduces an expression all the way to its start rule, handing
//    the tree over, before it reads a token that can't follow the expression,
//    and the error thrown for that token went past what would have taken the
//    tree. A string literal of 1MB followed by a digit left 145MB behind each
//    time it was read (OSS-Fuzz 587020633).
//  * An exception from the lexer (a numeric literal out of range) unwound
//    through the parser, whose stack of values is only freed on its own ways
//    out.
//  * So did an exception from a grammar action (a match that doesn't compile).
//
// The variables of an expression are made through a hook, so they can be
// counted here as they are made and destroyed.
namespace {
size_t liveCountedVars = 0;

struct CountedVar : public Var {
  CountedVar(const std::string& vn, const LexicalAnnotation& la) : Var(vn, la) { ++liveCountedVars; }
  ~CountedVar() override { --liveCountedVars; }
};

Expr* makeCountedVar(const std::string& vn, const LexicalAnnotation& la) { return new CountedVar(vn, la); }
Expr* makePlainVar(const std::string& vn, const LexicalAnnotation& la) { return new Var(vn, la); }

// counts variables for as long as it lives
struct CountingVars {
  CountingVars() { overrideVarCtor(&makeCountedVar); }
  ~CountingVars() { overrideVarCtor(&makePlainVar); }
};

// how many more variables are alive after a read than before it, and what the read said if it failed
template <typename Read>
size_t varsLeftBy(const Read& read, std::string* error) {
  const size_t before = liveCountedVars;
  error->clear();
  try {
    read();
  } catch (std::exception& ex) {
    *error = ex.what();
  }
  return liveCountedVars - before;
}
}

TEST(Parse, AFailedParseFreesWhatItMade) {
  CountingVars counting;
  std::string error;

  // an expression that is complete, and then a token that can't follow it
  for (const char* src : { "f(x, y) 2", "[a, b, c] \"s\"", "f(x, y) $" }) {
    const std::string text = src;
    EXPECT_EQ(varsLeftBy([&]() { c().readExpr(text); }, &error), size_t(0));
    EXPECT_TRUE(error.find("expecting end of file") != std::string::npos);
  }
  EXPECT_EQ(varsLeftBy([&]() { c().readExprDefn("x = f(y) 2"); }, &error), size_t(0));
  EXPECT_TRUE(error.find("expecting end of file") != std::string::npos);

  // an expression on the parser's stack when the lexer throws, at the start of an operand and at the end of one
  for (const char* src : { "f(x, y) + 99999999999999999999999999S", "f(x, y) 99999999999999999999999999S" }) {
    const std::string text = src;
    EXPECT_EQ(varsLeftBy([&]() { c().readExpr(text); }, &error), size_t(0));
    EXPECT_TRUE(error.find("literal 99999999999999999999999999 is not supported") != std::string::npos);
  }

  // and when a grammar action does: the match is compiled as it is reduced, and its rows don't fit its arguments
  for (const char* src : { "f(x, y) + (match 1 2 with | 1 -> 1)", "if a then g(b, c) else (match 1 2 with | 1 -> d)" }) {
    const std::string text = src;
    EXPECT_EQ(varsLeftBy([&]() { c().readExpr(text); }, &error), size_t(0));
    EXPECT_TRUE(error.find("Invalid pattern match sequence") != std::string::npos);
  }

  // the same for a module, read from text and from a file
  const std::string module = "x = f(y)\ny = g(x, z) )";
  EXPECT_EQ(varsLeftBy([&]() { c().readModule(module); }, &error), size_t(0));
  EXPECT_TRUE(error.find("expecting end of file") != std::string::npos);

  EXPECT_EQ(varsLeftBy([&]() { c().readModule("x = f(y)\ny = g(x, z) + 99999999999999999999999999S"); }, &error), size_t(0));
  EXPECT_TRUE(error.find("is not supported") != std::string::npos);
  EXPECT_EQ(varsLeftBy([&]() { c().readModule("x = f(y)\ny = g(x, z) + (match 1 2 with | 1 -> 1)"); }, &error), size_t(0));
  EXPECT_TRUE(error.find("Invalid pattern match sequence") != std::string::npos);
  EXPECT_EQ(varsLeftBy([&]() { c().readExprDefn("x = f(y) + (match 1 2 with | 1 -> 1)"); }, &error), size_t(0));
  EXPECT_TRUE(error.find("Invalid pattern match sequence") != std::string::npos);

  // and when the action that throws is the last one of the module: an option that isn't supported is refused
  // once everything after it has been read, with the whole module in that action's hands
  EXPECT_EQ(varsLeftBy([&]() { c().readModule("option nosuch\nx = f(y)\ny = g(x, z)"); }, &error), size_t(0));
  EXPECT_TRUE(error.find("Unsupported language option: nosuch") != std::string::npos);
  EXPECT_EQ(varsLeftBy([&]() { c().readModule("option Safe\noption nosuch\nx = f(y)"); }, &error), size_t(0));
  EXPECT_TRUE(error.find("Unsupported language option: nosuch") != std::string::npos);

  const std::string path = "./.hobbes-test-late-syntax-error-" + str::from(static_cast<long>(getpid())) + ".hob";
  {
    std::ofstream f(path.c_str());
    f << module;
  }
  EXPECT_EQ(varsLeftBy([&]() { c().readModuleFile(path); }, &error), size_t(0));
  unlink(path.c_str());
  EXPECT_TRUE(error.find("expecting end of file") != std::string::npos);

  // one that parses still hands over its tree, and frees it when it is let go
  ExprPtr e;
  EXPECT_EQ(varsLeftBy([&]() { e = c().readExpr("f(x, y)"); }, &error), size_t(3));
  EXPECT_TRUE(error.empty());
  EXPECT_EQ(varsLeftBy([&]() { e = ExprPtr(); }, &error), static_cast<size_t>(-3));
}

static std::string firstImportPath(const ModulePtr& module) {
  for (const auto& definition : module->definitions()) {
    if (const auto* import = is<MImport>(definition)) {
      return import->path();
    }
  }
  return "<no import>";
}

TEST(Parse, failedModuleFileDoesNotPoisonTheNextImportPath) {
  const std::string dir =
    "./.hobbes-test-module-path-" + str::from(static_cast<long>(getpid()));
  const std::string good = dir + "/good.hob";
  const std::string bad  = dir + "/bad.hob";
  EXPECT_EQ(mkdir(dir.c_str(), 0700), 0);
  {
    std::ofstream goodFile(good.c_str());
    goodFile << "import beside\nx = 1\n";
    std::ofstream badFile(bad.c_str());
    badFile << "import beside\nx = (1\n";
  }

  std::string filePath;
  std::string memoryPath;
  bool rejected = false;
  try {
    filePath = firstImportPath(c().readModuleFile(good));
    try {
      c().readModuleFile(bad);
    } catch (const std::exception&) {
      rejected = true;
    }
    memoryPath = firstImportPath(c().readModule("import elsewhere\ny = 2\n"));
  } catch (...) {
    unlink(good.c_str());
    unlink(bad.c_str());
    rmdir(dir.c_str());
    throw;
  }

  unlink(good.c_str());
  unlink(bad.c_str());
  rmdir(dir.c_str());

  EXPECT_EQ(filePath, dir);
  EXPECT_TRUE(rejected);
  EXPECT_EQ(memoryPath, "");
}

// the code generated for a `parse { ... }` grammar is quadratic in the length
// of a rule (each character of a literal is a terminal, and each state takes
// the stack below it as arguments), and readExpr generates it: a rule with a
// literal of a few thousand characters took some 3GB to read (OSS-Fuzz
// 566458274). A grammar past cc::parserMaxStackDepthSum is refused up front.
static std::string literalGrammar(size_t n) {
  return "parse { S := \"" + std::string(n, 'a') + "\" { 1 } }";
}

TEST(Parse, OversizedGrammarsAreRejected) {
  cc lc;

  // a rule of n characters has states of depth 1..n: 3000 sums to ~4.5M
  try {
    lc.readExpr(literalGrammar(3000));
    EXPECT_TRUE(false && "an oversized grammar was accepted");
  } catch (std::exception& ex) {
    EXPECT_TRUE(std::string(ex.what()).find("grammar is too large") != std::string::npos);
  }

  // the limit is the cc's to set, either way
  lc.parserMaxStackDepthSum(1000);
  EXPECT_EXCEPTION(lc.readExpr(literalGrammar(100)));  // ~5k
  lc.parserMaxStackDepthSum(10000);
  EXPECT_TRUE(lc.readExpr(literalGrammar(100)) != nullptr);

  // and a grammar within the default reads, and parses, as it always has
  cc dc;
  dc.define("p", literalGrammar(200));  // ~20k
  EXPECT_EQ(dc.compileFn<int()>(("match p(\"" + std::string(200, 'a') + "\") with | |1=x| -> x | _ -> -1").c_str())(), 1);
  EXPECT_EQ(dc.compileFn<int()>("match p(\"aa\") with | |1=x| -> x | _ -> -1")(), -1);
}

// the stack depth sum doesn't bound the LR(0) parser itself: a state holds an
// item for each rule of each nonterminal it can expect next. Here each of m
// rules S -> "i" A has a state of its own holding all n rules of A, for m*n
// items in all, while the stack depths sum to only about 3m+n. At 2000x2000
// that took 6s and 1.5GB to build, and 3000x3000 took 15s and 3.3GB. Its
// items are bounded too, and it is refused as soon as it passes the bound.
static std::string closureGrammar(size_t m, size_t n) {
  std::string r = "parse { S := ";
  for (size_t i = 0; i < m; ++i) {
    r += (i == 0 ? "" : " | ") + std::string("\"") + std::to_string(i) + "\" a:A { 1 }";
  }
  r += " A := ";
  for (size_t j = 0; j < n; ++j) {
    r += (j == 0 ? "" : " | ") + std::string("\"x") + std::to_string(j) + "\" { 1 }";
  }
  return r + " }";
}

TEST(Parse, GrammarsWithLargeParserStatesAreRejected) {
  cc lc;
  EXPECT_EXCEPTION_MSG(lc.readExpr(closureGrammar(2000, 2000)), std::exception, "cc::parserMaxItems");

  // the limit is the cc's to set, either way
  lc.parserMaxItems(1000);
  EXPECT_EXCEPTION_MSG(lc.readExpr(closureGrammar(40, 40)), std::exception, "cc::parserMaxItems");  // ~1.7k
  lc.parserMaxItems(10000);
  EXPECT_TRUE(lc.readExpr(closureGrammar(40, 40)) != nullptr);
}

// and neither bound limits the lookahead, a set of terminals for each
// transition and completed item: with m rules S -> b_j X Y, k rules
// X -> B_i -> c_i and t rules Y -> u_l, there are m*k transitions to look
// ahead from, each to all t terminals. At 400x400x200 that took 1.7GB with
// 400k items, within the item bound. The steps taken to find the lookahead
// (terminals copied and merged, rule walks, edges) are bounded too, which
// bounds its time as well as its size.
static grammar lookaheadGrammar(size_t m, size_t k, size_t t, terminal** s) {
  static std::map<std::string, terminal*> syms;
  auto sym = [&](const std::string& n) { auto& x = syms[n]; if (x == nullptr) { x = new symbol(n); } return x; };

  grammar g;
  *s = sym("S");
  for (size_t j = 0; j < m; ++j) {
    g[*s].push_back(rule{sym("b" + std::to_string(j)), sym("X"), sym("Y")});
  }
  for (size_t i = 0; i < k; ++i) {
    terminal* b = sym("B" + std::to_string(i));
    g[sym("X")].push_back(rule{b});
    g[b].push_back(rule{sym("c" + std::to_string(i))});
  }
  for (size_t l = 0; l < t; ++l) {
    g[sym("Y")].push_back(rule{sym("u" + std::to_string(l))});
  }
  return g;
}

TEST(Parse, GrammarsWithLargeLookaheadAreRejected) {
  terminal* s = nullptr;
  grammar   g = lookaheadGrammar(40, 40, 20, &s);

  parserlimits limits;
  limits.maxLookahead = 10000;
  parserdef p = lr0parser(g, s, limits);
  EXPECT_EXCEPTION(lalr1lookahead(&p, limits));

  limits.maxLookahead = 1000000;
  parserdef q = lr0parser(g, s, limits);
  lalr1lookahead(&q, limits);
  EXPECT_EQ(lalrTable(q).size(), q.states.size());

  // and through readExpr, where the limit is the cc's to set
  cc lc;
  lc.parserMaxLookahead(1);
  EXPECT_EXCEPTION_MSG(lc.readExpr(literalGrammar(10)), std::exception, "cc::parserMaxLookahead");
  lc.parserMaxLookahead(1000);
  EXPECT_TRUE(lc.readExpr(literalGrammar(10)) != nullptr);
}

// the tests below lower the shared compiler's parser limits, and put them back
// (a compiler of their own would cost each of them more time than the test takes)
namespace {
struct RestoreParserLimits {
  size_t depthSum, items, lookahead, exprSize;
  RestoreParserLimits() :
    depthSum(c().parserMaxStackDepthSum()), items(c().parserMaxItems()), lookahead(c().parserMaxLookahead()), exprSize(c().parserMaxExprSize()) {
  }
  ~RestoreParserLimits() {
    c().parserMaxStackDepthSum(this->depthSum);
    c().parserMaxItems(this->items);
    c().parserMaxLookahead(this->lookahead);
    c().parserMaxExprSize(this->exprSize);
  }
};
}

// what reading an expression is refused with ("" if it is read)
static std::string readError(const std::string& src) {
  try {
    c().readExpr(src);
    return "";
  } catch (std::exception& ex) {
    return ex.what();
  }
}
static bool contains(const std::string& s, const std::string& x) {
  return s.find(x) != std::string::npos;
}

// the stack depth sum counts a state's stack once, but the code for a state
// passes it once for each way on from the state: k symbols X in a row, where
// X is one of t characters, have states of depths 0..k with t shifts and a
// goto each, every one passing the state's stack. At 440 x 90, 1.5KB of
// source within every other bound, that was 8.7 million stack values and
// gigabytes to read. The expression a table will make is measured first
// (cc::parserMaxExprSize), with each entry's stack values in it.
static std::string wideGrammar(size_t k, size_t t) {
  std::string r = "parse { S :=";
  for (size_t i = 0; i < k; ++i) {
    r += " X";
  }
  r += " { 1 } X := ";
  for (size_t j = 0; j < t; ++j) {
    r += (j == 0 ? "" : " | ") + std::string("\"") + static_cast<char>('a' + j) + "\" { 1 }";
  }
  return r + " }";
}

TEST(Parse, GrammarsWithLargeTablesAreRejected) {
  RestoreParserLimits restore;

  // 100 x 2 has a stack depth sum of ~5,200, a twentieth of its bound, and
  // makes ~31,000 nodes, ~20,000 of them the stack values its entries pass
  // (so the measure has to count those to refuse it here)
  c().parserMaxExprSize(25000);
  std::string err = readError(wideGrammar(100, 2));
  EXPECT_TRUE(contains(err, "grammar is too large"));
  EXPECT_TRUE(contains(err, "cc::parserMaxExprSize"));
  EXPECT_FALSE(contains(err, "read before it"));

  // the limit is the cc's to set, either way
  c().parserMaxExprSize(40000);
  EXPECT_EQ(readError(wideGrammar(100, 2)), "");

  // the default refuses a table that is wide and deep (this one would make ~11 million nodes)
  c().parserMaxExprSize(restore.exprSize);
  EXPECT_TRUE(contains(readError(wideGrammar(440, 60)), "cc::parserMaxExprSize"));
  EXPECT_EQ(readError(wideGrammar(4, 3)), "");
}

// a rule's reduce expression is held by every table entry that reduces by the
// rule -- one for each terminal it can be reduced before, in each state where
// it can be -- and the reader copies the parser it is given, so the expression
// is copied that many times. When it is a `parse {}` block in turn, each level
// multiplies the one inside it: this grammar's empty rule is reduced before 8
// characters, and nested in itself 6 deep (560 bytes) it took more than 6GB to
// read. The measure of the generated expression counts a reduce expression's
// nodes for each entry that holds it.
static std::string nestedGrammar(size_t levels) {
  std::string e = "1";
  for (size_t i = 0; i < levels; ++i) {
    e = "parse { S := e:E Z {e} E := {" + e + "} Z := \"a\"{1}|\"b\"{1}|\"c\"{1}|\"d\"{1}|\"e\"{1}|\"f\"{1}|\"g\"{1}|\"h\"{1} }";
  }
  return e;
}
static std::string largeReductionGrammar(size_t n) {
  std::string e = "1";
  for (size_t i = 1; i < n; ++i) {
    e += ",1";
  }
  return "parse { S := e:E Z {e} E := {[" + e + "]} Z := \"a\"{1}|\"b\"{1}|\"c\"{1}|\"d\"{1}|\"e\"{1}|\"f\"{1}|\"g\"{1}|\"h\"{1} }";
}

TEST(Parse, GrammarsWithLargeRepeatedReductionsAreRejected) {
  RestoreParserLimits restore;

  // one level makes ~720 nodes, two ~6,500 and three ~52,500: eightfold a level
  c().parserMaxExprSize(20000);
  EXPECT_EQ(readError(nestedGrammar(1)), "");
  EXPECT_EQ(readError(nestedGrammar(2)), "");
  EXPECT_TRUE(contains(readError(nestedGrammar(3)), "cc::parserMaxExprSize"));

  // nesting isn't needed: an array of 500 elements, reduced before 8 characters
  c().parserMaxExprSize(2000);
  EXPECT_EQ(readError(largeReductionGrammar(10)), "");
  EXPECT_TRUE(contains(readError(largeReductionGrammar(500)), "cc::parserMaxExprSize"));

  // while the default has room for three levels
  c().parserMaxExprSize(restore.exprSize);
  EXPECT_EQ(readError(nestedGrammar(3)), "");
}

// each of the bounds on a grammar started again for the next `parse {}` block,
// so a read of many grammars that each pass cost all of them together: 60
// copies of a literal just inside the stack depth bound, 28KB in one array,
// took 2GB and 13 seconds to read. The items, the lookahead steps and the
// generated expression's size are counted over one read -- and only one, so a
// compiler isn't refused for the grammars it has read before.
TEST(Parse, GrammarSizeLimitsAreOnTheWholeRead) {
  RestoreParserLimits restore;

  // the generated expression: one literal of 100 makes ~9,600 nodes
  const std::string lit = literalGrammar(100);
  c().parserMaxExprSize(15000);
  EXPECT_EQ(readError(lit), "");
  std::string err = readError("[" + lit + ", " + lit + "]");
  EXPECT_TRUE(contains(err, "with the grammars read before it"));
  EXPECT_TRUE(contains(err, "cc::parserMaxExprSize"));
  EXPECT_EXCEPTION_MSG(c().readModule("a = " + lit + "\nb = " + lit + "\n"), std::exception, "cc::parserMaxExprSize");

  // a read doesn't count against the next one
  for (size_t i = 0; i < 3; ++i) {
    EXPECT_EQ(readError(lit), "");
  }
  c().parserMaxExprSize(restore.exprSize);
  EXPECT_EQ(readError("[" + lit + ", " + lit + "]"), "");

  // the items of its LR(0) states: ~1,900 for this one
  const std::string cg = closureGrammar(40, 40);
  c().parserMaxItems(3000);
  EXPECT_EQ(readError(cg), "");
  err = readError("(" + cg + ", " + cg + ")");
  EXPECT_TRUE(contains(err, "with the grammars read before it"));
  EXPECT_TRUE(contains(err, "cc::parserMaxItems"));
  EXPECT_EQ(readError(cg), "");
  c().parserMaxItems(restore.items);

  // and the steps to find its lookahead: ~14,000 for the same one
  c().parserMaxLookahead(20000);
  EXPECT_EQ(readError(cg), "");
  err = readError("(" + cg + ", " + cg + ")");
  EXPECT_TRUE(contains(err, "with the grammars read before it"));
  EXPECT_TRUE(contains(err, "cc::parserMaxLookahead"));
  EXPECT_EQ(readError(cg), "");
  c().parserMaxLookahead(restore.lookahead);
  EXPECT_EQ(readError("(" + cg + ", " + cg + ")"), "");

  // which lalr1lookahead reports, so that they can be added up
  terminal* s = nullptr;
  grammar   g = lookaheadGrammar(10, 10, 5, &s);
  parserlimits limits;
  parserdef p = lr0parser(g, s, limits);
  size_t steps = 0;
  lalr1lookahead(&p, limits, &steps);
  EXPECT_TRUE(steps > 0);

  limits.maxLookahead = steps;
  parserdef q = lr0parser(g, s, limits);
  lalr1lookahead(&q, limits);
  limits.maxLookahead = steps - 1;
  parserdef r = lr0parser(g, s, limits);
  EXPECT_EXCEPTION(lalr1lookahead(&r, limits));
}

// a grammar with a conflict is refused with a description of the state the
// conflict was found in: each item that mentions the terminal in conflict,
// with its rule and its lookahead set. The grammar chooses how many items
// that is, how long their rules and lookahead sets are and how long a name
// is, and the description was the product of them (500MB, for 198KB of
// source). It is cut to a fixed size, saying what was left out.
TEST(Parse, GrammarConflictsAreDescribedBriefly) {
  // an ordinary conflict is described in full, as it always was (this is the README's)
  std::string err = readError("parse { S := \"a\" { 1 } | z:Z { z } Z := \"a\" { 2 } }");
  EXPECT_TRUE(contains(err, "Conflict between r0 and r0 on $\n"));
  EXPECT_TRUE(contains(err, "\nS -> 'a'# [\x1b[41m\x1b[37m$\x1b[0m]\n"));
  EXPECT_TRUE(contains(err, "\nZ -> 'a'# [\x1b[41m\x1b[37m$\x1b[0m]\n"));
  EXPECT_FALSE(contains(err, "more"));

  // 300 empty rules that can all be reduced before a terminal with a name of
  // 3,000 characters: 300 items, each with the name in its lookahead set
  const std::string name(3000, 'u');
  std::string g = "parse { S := T " + name + " {1} T := ";
  for (size_t i = 0; i < 300; ++i) {
    g += (i == 0 ? "" : "|") + std::string("a") + std::to_string(i) + "{1}";
  }
  for (size_t i = 0; i < 300; ++i) {
    g += " a" + std::to_string(i) + " := {1}";
  }
  g += " }";
  err = readError(g);
  EXPECT_TRUE(contains(err, "Conflict between"));
  EXPECT_TRUE(contains(err, " more items)"));
  EXPECT_TRUE(contains(err, std::string(64, 'u') + "...(2936 more)"));
  EXPECT_TRUE(err.size() < g.size() + 10000); // the name is given once in full, where the conflict is stated

  // a lookahead set of 61 terminals is cut, but the one in conflict is still shown (highlighted)
  g = "parse { S := a:A Z {1} | b:B Z {2} A := \"q\" {1} B := \"q\" {2} Z := ";
  const std::string zs = "0123456789abcdefghijklmnoprstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ";
  for (size_t i = 0; i < zs.size(); ++i) {
    g += (i == 0 ? "" : "|") + std::string("\"") + zs[i] + "\"{1}";
  }
  g += " }";
  err = readError(g);
  EXPECT_TRUE(contains(err, "A -> 'q'# ["));
  EXPECT_TRUE(contains(err, "B -> 'q'# ["));
  EXPECT_TRUE(contains(err, " more)]"));
  EXPECT_TRUE(err.size() < 2000);
  const size_t on = err.find(" on '");
  EXPECT_TRUE(on != std::string::npos);
  if (on != std::string::npos) {
    const std::string t = err.substr(on + 4, 3);
    EXPECT_EQ(err.find("\x1b[41m\x1b[37m" + t + "\x1b[0m"), err.find("\x1b[41m"));
    EXPECT_TRUE(contains(err, "\x1b[41m\x1b[37m" + t + "\x1b[0m"));
  }

  // and a long rule is shown around its read position
  const std::string lit(200, 'a');
  err = readError("parse { S := \"" + lit + "\" {1} | \"" + lit + "\" {2} }");
  EXPECT_TRUE(contains(err, "S -> ... (168 more) 'a' 'a'"));
  EXPECT_TRUE(contains(err, "'a'# ["));
  EXPECT_TRUE(err.size() < 1000);
}

// many transitions can lead to one state, which can have many transitions
// out of it: m rules S -> b_j A, each through A -> X Z, all lead on X to one
// state with n nullable transitions Z -> N_i -> eps, or n terminals Y -> u_l.
// What a transition reads depends only on the state it leads to, but it was
// found again for each transition: m*n edges (105s and 1.3GB at 10k x 30k,
// within every bound) or m*n terminals before any of them were counted.
// And merging sets along m*n includes edges, each of T terminals, took time
// cubic within every bound (2.6s at 300 x 300 x 600) until every merge was
// counted against the lookahead bound. (So are the walks along each rule
// of a nonterminal from each transition on it, which find the relations'
// edges: S -> b_j V, V -> B U, B -> N^300 M_i took 18s within every bound.)
static grammar sharedTargetGrammar(size_t m, size_t n, bool nullable, terminal** s) {
  static std::map<std::string, terminal*> syms;
  auto sym = [&](const std::string& x) { auto& t = syms[x]; if (t == nullptr) { t = new symbol(x); } return t; };

  grammar g;
  *s = sym("S");
  for (size_t j = 0; j < m; ++j) {
    g[*s].push_back(rule{sym("b" + std::to_string(j)), sym("A")});
  }
  g[sym("A")].push_back(rule{sym("X"), sym("Z")});
  g[sym("X")].push_back(rule{sym("x")});
  for (size_t i = 0; i < n; ++i) {
    if (nullable) {
      terminal* ni = sym("N" + std::to_string(i));
      g[sym("Z")].push_back(rule{ni});
      g[ni].push_back(rule{});
    } else {
      g[sym("Z")].push_back(rule{sym("u" + std::to_string(i))});
    }
  }
  return g;
}

TEST(Parse, ManyTransitionsToOneStateAreCheap) {
  parserlimits limits;
  limits.maxStackDepthSum = 100000;
  limits.maxItems         = 500000;
  limits.maxLookahead     = 5000000;

  // reads: m*n edges, now n (the grammar is ambiguous, all N_i being empty,
  // so it has no table, but its lookahead is found)
  terminal* s = nullptr;
  grammar   g = sharedTargetGrammar(3000, 3000, true, &s);
  parserdef p = lr0parser(g, s, limits);
  lalr1lookahead(&p, limits);
  EXPECT_EQ(p.states.size(), size_t(9005));

  // direct reads: m*n terminals, now counted (and refused) as they are made
  grammar   h = sharedTargetGrammar(3000, 3000, false, &s);
  parserdef q = lr0parser(h, s, limits);
  EXPECT_EXCEPTION(lalr1lookahead(&q, limits));

  // includes: S -> b_j D, D -> B C, B -> c A_i, A_i -> a_i, C -> u_l makes every
  // (s, A_i) include every (s', B), each reading all of the u_l: m*n merges of T
  // terminals, which add nothing after the first but are counted (and refused)
  static std::map<std::string, terminal*> syms;
  auto sym = [&](const std::string& x) { auto& t = syms[x]; if (t == nullptr) { t = new symbol(x); } return t; };
  grammar k;
  for (size_t j = 0; j < 300; ++j) {
    k[sym("S")].push_back(rule{sym("b" + std::to_string(j)), sym("D")});
  }
  k[sym("D")].push_back(rule{sym("B"), sym("C")});
  for (size_t i = 0; i < 300; ++i) {
    terminal* a = sym("A" + std::to_string(i));
    k[sym("B")].push_back(rule{sym("c"), a});
    k[a].push_back(rule{sym("a" + std::to_string(i))});
  }
  for (size_t l = 0; l < 600; ++l) {
    k[sym("C")].push_back(rule{sym("u" + std::to_string(l))});
  }
  parserdef r = lr0parser(k, sym("S"), limits);
  EXPECT_EXCEPTION(lalr1lookahead(&r, limits));

  // rule walks: S -> b_j V, V -> B U, U -> x, B -> N^k M_i, N -> z, M_i -> q_i walks
  // each of B's n rules, k long, from each of the m transitions on B: m*n*k steps
  // (here 400*20*100) that every LR(0) state shares, now counted (and refused)
  grammar w;
  rule    nk(100, sym("N"));
  for (size_t j = 0; j < 400; ++j) {
    w[sym("S")].push_back(rule{sym("b" + std::to_string(j)), sym("V")});
  }
  w[sym("V")].push_back(rule{sym("B"), sym("U")});
  w[sym("U")].push_back(rule{sym("x")});
  w[sym("N")].push_back(rule{sym("z")});
  for (size_t i = 0; i < 20; ++i) {
    terminal* mi = sym("M" + std::to_string(i));
    rule      bw = nk;
    bw.push_back(mi);
    w[sym("B")].push_back(bw);
    w[mi].push_back(rule{sym("q" + std::to_string(i))});
  }
  parserlimits small = limits;
  small.maxLookahead = 100000;
  parserdef t = lr0parser(w, sym("S"), small);
  EXPECT_EXCEPTION(lalr1lookahead(&t, small));
}

// which symbols derive the empty string used to be found by passing over
// all of them until none changed, but a chain A_i -> A_i+1 x? can learn just
// one more symbol on each pass: quadratic, before any bound is checked (3.6s
// for 8,000 symbols that the parser needn't even reach). It is linear now.
TEST(Parse, NullableSymbolsAreFoundInLinearTime) {
  static std::map<std::string, terminal*> syms;
  auto sym = [&](const std::string& x) { auto& t = syms[x]; if (t == nullptr) { t = new symbol(x); } return t; };

  // A_0 -> E A_1, ..., A_n -> eps, with E -> eps; read from the start of the chain
  const size_t n = 50000;
  grammar g;
  g[sym("E")].push_back(rule{});
  for (size_t i = 0; i < n; ++i) {
    g[sym("A" + std::to_string(i))].push_back(rule{sym("E"), sym("A" + std::to_string(i + 1))});
  }
  g[sym("A" + std::to_string(n))].push_back(rule{});

  // and a few that don't derive null: one through a terminal, one only through itself
  g[sym("T")].push_back(rule{sym("A0"), sym("t")});
  g[sym("C")].push_back(rule{sym("C")});
  g[sym("C")].push_back(rule{sym("E"), sym("C"), sym("E")});
  // and one that does, only through two others
  g[sym("P")].push_back(rule{sym("T")});
  g[sym("P")].push_back(rule{sym("A7"), sym("A" + std::to_string(n)), sym("E")});

  terminalset nulls = symbolsDerivingNull(g);
  EXPECT_EQ(nulls.size(), n + 3); // E, A_0..A_n, P
  EXPECT_TRUE(nulls.count(sym("A0")) == 1 && nulls.count(sym("P")) == 1);
  EXPECT_TRUE(nulls.count(sym("T")) == 0 && nulls.count(sym("C")) == 0 && nulls.count(sym("t")) == 0);
}

// LALR(1) lookahead used to be found by deciding its relations (reads,
// includes, lookback) one pair of transitions at a time, which took hours for
// a `parse {}` grammar of a few thousand states (OSS-Fuzz 571908642). It is
// now built forward from each transition. The pairwise construction is kept
// here as the reference: the two must give every item the same lookahead.
static void pairwiseLookahead(parserdef* p) {
  transitionset ts = transitions(*p);
  auto un = [](const terminalset& a, const terminalset& b) { return setUnion(a, b); };

  auto dr = [&](const transition& x) { return directReads(*p, x); };
  auto rd = [&](const transition& x, const transition& y) { return reads(*p, x, y); };
  transition_lookahead rs = digraphF<transition, terminalset, decltype(dr), decltype(un), decltype(rd)>::map(ts, dr, un, rd);

  auto rl = [&](const transition& x) { return rs[x]; };
  auto in = [&](const transition& x, const transition& y) { return includes(*p, x, y); };
  transition_lookahead fs = digraphF<transition, terminalset, decltype(rl), decltype(un), decltype(in)>::map(ts, rl, un, in);

  for (auto& s : p->states) {
    for (const auto& i : s.first) {
      const rule& w = p->g[i.agg][i.r];
      if (i.p == w.size()) {
        for (const auto& f : fs) {
          if (lookback(*p, s.second, i.agg, w, f.first)) {
            const_cast<item*>(&i)->la.insert(f.second.begin(), f.second.end());
          }
        }
      }
    }
  }
}

static bool sameLookahead(const grammar& g, terminal* s) {
  parserdef ref = lr0parser(g, s);
  pairwiseLookahead(&ref);
  parserdef p = lr0parser(g, s);
  lalr1lookahead(&p);

  if (ref.states.size() != p.states.size()) {
    return false;
  }
  for (auto rs = ref.states.begin(), ps = p.states.begin(); rs != ref.states.end(); ++rs, ++ps) {
    if (rs->second != ps->second || rs->first.size() != ps->first.size()) {
      return false;
    }
    for (auto ri = rs->first.begin(), pi = ps->first.begin(); ri != rs->first.end(); ++ri, ++pi) {
      if (!(*ri == *pi) || ri->la != pi->la) {
        return false;
      }
    }
  }
  return true;
}

TEST(Parse, LalrLookaheadMatchesThePairwiseConstruction) {
  // terminals are interned and live as long as the process, as the grammar reader makes them
  static std::map<std::string, terminal*> syms;
  auto sym = [&](const std::string& n) { auto& t = syms[n]; if (t == nullptr) { t = new symbol(n); } return t; };

  // LALR(1) but not SLR(1): S -> L = R | R, L -> * R | id, R -> L
  {
    terminal *S = sym("S"), *L = sym("L"), *R = sym("R"), *eq = sym("="), *st = sym("*"), *id = sym("id");
    grammar g;
    g[S] = rules{ rule{L, eq, R}, rule{R} };
    g[L] = rules{ rule{st, R}, rule{id} };
    g[R] = rules{ rule{L} };
    EXPECT_TRUE(sameLookahead(g, S));
  }

  // random grammars, with nullable rules, left and right recursion, and cycles of includes
  std::mt19937 rng(571908642);
  for (size_t n = 0; n < 300; ++n) {
    std::vector<terminal*> nts, ts;
    for (size_t i = 0, k = 1 + rng() % 6; i < k; ++i) { nts.push_back(sym("N" + std::to_string(i))); }
    for (size_t i = 0, k = 1 + rng() % 4; i < k; ++i) { ts.push_back(sym("t" + std::to_string(i))); }

    grammar g;
    for (auto* nt : nts) {
      for (size_t r = 0, k = 1 + rng() % 3; r < k; ++r) {
        rule w;
        for (size_t i = 0, len = rng() % 5; i < len; ++i) {
          w.push_back((rng() % 2 == 0) ? nts[rng() % nts.size()] : ts[rng() % ts.size()]);
        }
        g[nt].push_back(w);
      }
    }
    EXPECT_TRUE(sameLookahead(g, nts[0]));
  }
}

// the grammar from OSS-Fuzz 571908642 had thousands of states, rules and
// transitions. Building its parser took time quadratic in those (in the LR(0)
// states' closures and transitions, and pairwise in the lookahead relations):
// some 25s for this grammar of 10,000 alternatives of up to four characters,
// far more under a sanitizer. It is linear now, and takes a fraction of a second.
TEST(Parse, WideGrammarsAreBuiltInLinearTime) {
  static std::map<std::string, terminal*> syms;
  auto sym = [&](const std::string& n) { auto& t = syms[n]; if (t == nullptr) { t = new symbol(n); } return t; };

  // S -> X0 | X1 | ..., Xi -> the digits of i
  terminal* s = sym("S");
  grammar g;
  for (size_t i = 0; i < 10000; ++i) {
    terminal* x = sym("X" + std::to_string(i));
    g[s].push_back(rule{x});
    rule w;
    for (char d : std::to_string(i)) {
      w.push_back(sym(std::string(1, d)));
    }
    g[x].push_back(w);
  }

  parserdef p = lalr1parser(g, s);
  EXPECT_EQ(p.states.size(), size_t(20002));
  EXPECT_EQ(lalrTable(p).size(), size_t(20002));
}

// an error thrown from a lexer or grammar action (an unsupported literal here)
// goes past yyerror, which is what records where a syntax error was found. The
// position reported for such an error used to be whatever the last syntax
// error in the process had left there -- a location in some earlier input --
// and 0,0 in a process that had seen none. It is now the token the parser was
// on when the error was thrown.
TEST(Parse, ActionErrorsAreReportedAtTheirOwnPosition) {
  cc lc;
  static const char* hugeLit = "9999999999999999999999999999";

  // a fresh process: the literal's own position, not 0,0
  EXPECT_EXCEPTION_MSG(lc.readExpr(hugeLit), std::exception, "1,1-28");

  // after a syntax error at another position in another input
  EXPECT_EXCEPTION_MSG(lc.readExpr("let x = in x"), std::exception, "1,9-10");
  EXPECT_EXCEPTION_MSG(lc.readExpr(hugeLit), std::exception, "1,1-28");

  // and further into the input, where the two positions differ
  EXPECT_EXCEPTION_MSG(lc.readExpr(std::string("1 + ") + hugeLit), std::exception, "1,5-32");

  // a syntax error still reports where the parser found it
  EXPECT_EXCEPTION_MSG(lc.readExpr("let x = in x"), std::exception, "1,9-10");

  // an empty input has no token for the lexer to place, so its end-of-file
  // error was reported wherever the previous parse's last token was -- deep
  // in the boot module for a fresh compiler, or here at line 5 -- instead of
  // at the start of the (empty) input
  EXPECT_TRUE(lc.readExpr("1+\n2+\n3+\n4+\n5+      6") != nullptr);
  EXPECT_EXCEPTION_MSG(lc.readExpr(""), std::exception, "1,1-1");
  EXPECT_EXCEPTION_MSG(lc.readExpr("   "), std::exception, "1,3-3"); // end of file sits on the last thing lexed
}

// the nesting bound on a parsed expression was checked on what readExpr and
// readExprDefn return, but not on the expressions inside a module, so a
// script definition past it (`hi -x`) was compiled, and the compiler's walks
// over it ran the stack out
static bool moduleRejectedForNesting(const std::string& src) {
  try {
    c().readModule(src);
    return false;
  } catch (const std::exception& ex) {
    return std::string(ex.what()).find("past the limit") != std::string::npos;
  }
}

TEST(Parse, DeeplyNestedModuleDefinitionsAreRejected) {
  // the 15,000-term definition that used to crash `hi -x`
  EXPECT_TRUE(moduleRejectedForNesting("x = " + leftNestedSum(15000)));

  // an instance member's body is an expression of the module too
  EXPECT_TRUE(moduleRejectedForNesting(
    "class Deep a where\n"
    "  deep :: a -> a\n"
    "instance Deep int where\n"
    "  deep x = " + leftNestedSum(15000) + "\n"
  ));

  // and a module-level expression evaluated for its effect
  EXPECT_TRUE(moduleRejectedForNesting("print(" + leftNestedSum(15000) + ")"));

  // while a module within the limit reads as it always has
  EXPECT_TRUE(c().readModule("x = " + leftNestedSum(500)) != nullptr);
  EXPECT_TRUE(c().readModule(
    "class Shallow a where\n"
    "  shallow :: a -> a\n"
    "instance Shallow int where\n"
    "  shallow x = " + leftNestedSum(500) + "\n"
  ) != nullptr);
}

// 'T@?' is left-recursive, so 'int@?@?...' nests one level of type per '@?'
// while the parser's own stack stays flat
static std::string times(size_t n, const std::string& s) {
  std::string r;
  for (size_t i = 0; i < n; ++i) {
    r += s;
  }
  return r;
}

static std::string fileRefs(size_t n) {
  return "int" + times(n, "@?");
}

TEST(Parse, DeeplyNestedTypesAreRejected) {
  // nothing bounded how deeply a type nests, and the parser walks a type by
  // recursion while it is still reading: to replace aliases in a
  // parenthesised type, to lay out a record, to print a quoted expression.
  // A type written as 'int@?@?...' was as deep as its text was long, and
  // tens of thousands of levels ran the stack out in each of those. A type
  // has the limit that an expression has now, applied as it is made deeper;
  // the depths here are just past it, so an unfixed build reads these rather
  // than crashing on them.
  //
  // 'int' under n '@?' nests n+3 levels: 'T@?' is 'fileref' applied to T, and
  // 'fileref' is itself the name of a type function two levels deep (what a
  // named type stands for counts under it). So 'top' of them reach the limit.
  const size_t top = maxExprNestingDepth - 3;

  // a type counts its own levels, and the levels of the expression it is ascribed to count it
  EXPECT_EQ(nestingDepth(fileRefTy(primty("int"))), size_t(4));
  EXPECT_EQ(nestingDepth(c().readExpr("x :: int@?@?")), size_t(6));
  EXPECT_EQ(nestingDepth(c().readExpr("x :: " + fileRefs(900))), size_t(904));

  // at the limit a type is read, wherever it is written
  EXPECT_TRUE(c().readModule("type Q = " + fileRefs(top)) != nullptr);
  EXPECT_TRUE(c().readModule("type Q = (maybe int)" + times(top, "@?")) != nullptr);

  // and past it, it is refused: as written ...
  EXPECT_TRUE(moduleRejectedForNesting("type Q = " + fileRefs(top + 1)));
  EXPECT_TRUE(rejectedForNesting("x :: " + fileRefs(top + 1)));
  // ... behind a parenthesised type application, which the grammar reads by another rule ...
  EXPECT_TRUE(moduleRejectedForNesting("type Q = (maybe int)" + times(top + 1, "@?")));
  EXPECT_TRUE(rejectedForNesting("x :: (maybe int)" + times(top + 1, "@?")));
  // ... and inside each form that walked it mid-parse
  EXPECT_TRUE(rejectedForNesting("x :: (" + fileRefs(top + 1) + ")"));
  EXPECT_TRUE(rejectedForNesting("x :: [" + fileRefs(top + 1) + "]"));
  EXPECT_TRUE(rejectedForNesting("x :: {a:" + fileRefs(top + 1) + "}"));
  EXPECT_TRUE(rejectedForNesting("x :: " + fileRefs(top + 1) + " -> int"));
  EXPECT_TRUE(rejectedForNesting("`x :: " + fileRefs(top + 1) + "`"));
  EXPECT_TRUE(moduleRejectedForNesting("f :: " + fileRefs(top + 1) + "\nf = 1"));
  EXPECT_TRUE(moduleRejectedForNesting("class C a where\n  cf :: a -> " + fileRefs(top + 1)));
  EXPECT_TRUE(moduleRejectedForNesting("instance Show (" + fileRefs(top + 1) + ") where\n  show _ = \"\""));

  // it is refused as it is made, not when the parse is over and what it
  // returned is measured -- by then the type has been walked. So it is the
  // error reported for text that would not have parsed anyway (a stray ')')
  EXPECT_TRUE(c().readExpr("x :: " + fileRefs(top - 1)) != nullptr);
  EXPECT_TRUE(rejectedForNesting("x :: " + fileRefs(top + 1) + " )"));
  EXPECT_TRUE(rejectedForNesting("x :: (maybe int)" + times(top + 1, "@?") + " )"));
  EXPECT_TRUE(moduleRejectedForNesting("type Q = " + fileRefs(top + 1) + " )"));

  // one chain is not counted against the next, and two that are each within
  // the limit read side by side
  EXPECT_TRUE(c().readExpr("x :: (" + fileRefs(600) + ") * (" + fileRefs(600) + ")") != nullptr);

  // a chain is counted on top of what it starts from, though: parentheses do
  // not start the count again, and nor does a quoted expression
  EXPECT_TRUE(c().readExpr("x :: ((" + fileRefs(400) + ")@?)@?") != nullptr);
  EXPECT_TRUE(rejectedForNesting("x :: (" + fileRefs(600) + ")" + times(400, "@?")));
  EXPECT_TRUE(rejectedForNesting("x :: `y :: " + fileRefs(600) + "`" + times(400, "@?")));

  // a type outside of any expression is bounded where the module is returned,
  // if it got past the limit some other way than by '@?' (here one level of
  // function and one of array around a chain that is within it)
  EXPECT_TRUE(c().readModule("f :: int -> [" + fileRefs(top - 2) + "]\nf = 1") != nullptr);
  EXPECT_TRUE(moduleRejectedForNesting("f :: int -> [" + fileRefs(top - 1) + "]\nf = 1"));
  EXPECT_TRUE(moduleRejectedForNesting("class C a where\n  cf :: a -> [" + fileRefs(top - 1) + "]"));
  EXPECT_TRUE(moduleRejectedForNesting("instance Show [[" + fileRefs(top - 1) + "]] where\n  show _ = \"\""));
  EXPECT_TRUE(moduleRejectedForNesting("type Q = [[" + fileRefs(top - 1) + "]]"));

  // and the process is still usable afterwards
  EXPECT_EQ(show(c().readExpr("(1 :: int) + 2")), "+(1::int, 2)");
}

TEST(Parse, SharedTermsAreMeasuredAtTheirFullDepth) {
  // equal types are one type, so the same type is commonly reached by more
  // than one path, at different depths. The walk that measures nesting took
  // a sub-term it had already queued for one parent to be done when it met
  // it under another, and so measured that parent as if the sub-term were
  // not there: with T three levels deep, '(T * [[[T]]])' came out as shallow
  // as '(T * int)' while '([[[T]]] * T)' was measured in full -- and a type
  // past the limit was read if it was written in the first order.
  const std::string t = fileRefs(3);
  const size_t      d = nestingDepth(c().readExpr("x :: " + t));
  EXPECT_EQ(nestingDepth(c().readExpr("x :: ([[[" + t + "]]] * " + t + ")")), d + 4);
  EXPECT_EQ(nestingDepth(c().readExpr("x :: (" + t + " * [[[" + t + "]]])")), d + 4);
  EXPECT_EQ(nestingDepth(c().readExpr("x :: (" + t + " * [[[" + t + "]]] * " + t + ")")), d + 4);

  // each order is refused where either is
  const std::string deep = fileRefs(maxExprNestingDepth - 13); // ten levels short of the limit
  const std::string arrs = times(20, "[") + deep + times(20, "]");
  EXPECT_TRUE(c().readExpr("x :: (" + deep + " * [[[" + deep + "]]])") != nullptr);
  EXPECT_TRUE(rejectedForNesting("x :: (" + arrs + " * " + deep + ")"));
  EXPECT_TRUE(rejectedForNesting("x :: (" + deep + " * " + arrs + ")"));

  // and the same goes for an expression that shares a sub-expression
  LexicalAnnotation la;
  ExprPtr shared = fncall(var("f", la), list(var("x", la)), la);
  ExprPtr under  = fncall(var("g", la), list(fncall(var("g", la), list(shared), la)), la);
  EXPECT_EQ(nestingDepth(fncall(var("h", la), list(under, shared), la)), size_t(5));
  EXPECT_EQ(nestingDepth(fncall(var("h", la), list(shared, under), la)), size_t(5));
}

// whether reading and compiling a module fails for nesting past the limit
// (an alias that the compiler knows already is refused as the module is read,
// one that the module defines itself when it is compiled)
static bool compileRejectedForNesting(cc* lc, const std::string& src) {
  try {
    compile(lc, lc->readModule(src));
    return false;
  } catch (const std::exception& ex) {
    return std::string(ex.what()).find("past the limit") != std::string::npos;
  }
}

// read and compile a module that should be accepted (an error fails the test)
static bool compiles(cc* lc, const std::string& src) {
  compile(lc, lc->readModule(src));
  return true;
}

TEST(Parse, TypeAliasesAreBoundedWhereTheyAreExpanded) {
  // a type alias stands for a type of any depth within the limit, and one
  // with a parameter multiplies: applied to itself four times, an alias for
  // 300 levels is 1,200. The limit was applied to what was written, which is
  // shallow, and the type it expands to was then walked by recursion -- by
  // the parser, for an alias the compiler already knew, and by everything
  // after it otherwise. Expansion is bounded now: what an alias is applied
  // to before it is expanded, and what it expands to before it is handed on.
  //
  // (Each piece here is within the limit and the sums just past it, so an
  // unfixed build reads and compiles these. Nothing deeper than about 450
  // levels is compiled: what is past the limit is refused before anything
  // walks it, and what is near the limit is only read.)
  cc* lc = &c();
  auto w300 = [](const std::string& n) { return "type " + n + " a = a" + times(300, "@?") + "\n"; };
  auto x4   = [](const std::string& n) { return "(" + n + " (" + n + " (" + n + " (" + n + " int))))"; };

  // an alias defined and used in one module is expanded when it is compiled
  EXPECT_TRUE(compiles(lc, w300("NestWa") + "type NestDa = (NestWa int)"));
  EXPECT_TRUE(compileRejectedForNesting(lc, w300("NestWb") + "type NestDb = " + x4("NestWb")));
  EXPECT_TRUE(compileRejectedForNesting(lc, w300("NestWc") + "nestfc :: int -> " + x4("NestWc")));
  EXPECT_TRUE(compileRejectedForNesting(lc, w300("NestWd") + "nestvd = newPrim() :: [" + x4("NestWd") + "]"));

  // as is an alias written in terms of another
  EXPECT_TRUE(compiles(lc, "type NestA0 = int" + times(450, "@?")));
  EXPECT_TRUE(compileRejectedForNesting(lc, "type NestB0 = int" + times(450, "@?") + "\ntype NestB1 = [NestB0" + times(600, "@?") + "]"));

  // and a named type written in terms of another, since what one stands for
  // counts under it
  EXPECT_TRUE(compiles(lc, "data NestD0 = int" + times(300, "@?") + "\ndata NestD1 = NestD0" + times(100, "@?")));
  EXPECT_TRUE(compileRejectedForNesting(lc, "data NestE0 = int" + times(400, "@?") + "\ndata NestE1 = NestE0" + times(650, "@?")));

  // an alias the compiler already knows is expanded as it is read, at each
  // parenthesis. It is refused there, not when the parse is over: so that is
  // the error for text that would not have parsed anyway (see
  // DeeplyNestedTypesAreRejected)
  EXPECT_TRUE(lc->readExpr("x :: (NestWa (NestWa (NestWa int)))") != nullptr);
  EXPECT_TRUE(rejectedForNesting("x :: " + x4("NestWa")));
  EXPECT_TRUE(rejectedForNesting("x :: " + x4("NestWa") + " )"));
  EXPECT_TRUE(rejectedForNesting("x :: [NestWa (NestWa (NestWa (NestWa int)))] )"));
  EXPECT_TRUE(rejectedForNesting("x :: " + x4("NestWa") + " -> int )"));
  // (an alias without parameters, under more than is left of the limit)
  EXPECT_TRUE(lc->readExpr("x :: [NestA0]") != nullptr);
  EXPECT_TRUE(lc->readExpr("x :: (NestWa NestA0)") != nullptr);
  EXPECT_TRUE(rejectedForNesting("x :: (NestA0" + times(600, "@?") + ") )"));
  EXPECT_TRUE(rejectedForNesting("x :: (NestWa (NestWa NestA0)) )"));

  // and the compiler is still usable afterwards
  EXPECT_EQ(lc->compileFn<int()>("1+2")(), 3);
}

// an alias is replaced by its definition where it is read, and each distinct
// type is made once and shared. So an alias that uses its parameter twice
// doubles the term that its argument stands for and adds one node to the type:
// 'csmodel k' (boot/zstorage.hob) is a record with two arrays of length k
static std::string nestedAliasType(const std::string& alias, size_t levels) {
  return times(levels, "(" + alias + " ") + "a" + times(levels, ")");
}

static bool readsAsExpr(const std::string& src) {
  try {
    c().readExpr(src);
    return true;
  } catch (const std::exception&) {
    return false;
  }
}

TEST(Parse, NestedTypeAliasesAreReplacedInBoundedTime) {
  const char* tooLarge = "a type of more than";

  // Replacing the aliases of a type walked its term and not the type, once for
  // each pair of parentheses around it, so each level of csmodel doubled the
  // time to read it: 24 levels took ten seconds, and these 64 (645 bytes)
  // would not finish (an unfixed build hangs here). A type is walked as it is
  // shared now, and the application whose expansion is more than what follows
  // could walk is refused.
  EXPECT_EXCEPTION_MSG(c().readExpr("()::" + nestedAliasType("csmodel", 64)), std::exception, tooLarge);
  EXPECT_EXCEPTION_MSG(c().readModule("x :: " + nestedAliasType("csmodel", 64)), std::exception, tooLarge);

  // wherever the bound falls, the application that crosses it is refused in
  // each place the grammar makes one: in parentheses, in an array type, and at
  // the head of a signature (where it is first read as a constraint)
  size_t levels = 1;
  while (levels < 64 && readsAsExpr("()::" + nestedAliasType("csmodel", levels + 1))) {
    ++levels;
  }
  EXPECT_TRUE(levels >= 8 && levels < 32);

  const std::string largest = nestedAliasType("csmodel", levels);
  EXPECT_EXCEPTION_MSG(c().readExpr("()::(csmodel " + largest + ")"), std::exception, tooLarge);
  EXPECT_EXCEPTION_MSG(c().readExpr("()::[csmodel " + largest + "]"), std::exception, tooLarge);
  EXPECT_EXCEPTION_MSG(c().readModule("x :: (csmodel " + largest + ") -> int"), std::exception, tooLarge);

  // while a type within it reads, however it is wrapped
  EXPECT_TRUE(c().readExpr("()::((((" + largest + "))))") != nullptr);
  EXPECT_TRUE(c().readExpr("()::[" + largest + "]") != nullptr);
  EXPECT_TRUE(c().readModule("x :: " + largest + " -> int") != nullptr);

  // an alias that uses its parameter once adds a few nodes to the term at
  // each level, and nests as deep as it is written
  EXPECT_TRUE(c().readExpr("()::" + nestedAliasType("stream", 64)) != nullptr);

  // and ordinary uses read as they did
  EXPECT_TRUE(c().readExpr("()::(csmodel 256)") != nullptr);
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
}

TEST(Parse, TypeAliasDefinitionsAreBoundedInSize) {
  // aliases without parameters double a term as well, where each is a pair of
  // the one before it: 40 of these lines are a term of 2^40 nodes, in 40 types.
  // The definition whose term is past the bound is refused (and so are the
  // ones after it, for the name that then stands for nothing)
  cc lc;
  size_t defined = 0;
  try {
    compile(&lc, lc.readModule("type SzA0 = int"));
    for (size_t i = 1; i <= 40; ++i) {
      compile(&lc, lc.readModule("type SzA" + str::from(i) + " = {x:SzA" + str::from(i - 1) + ", y:SzA" + str::from(i - 1) + "}"));
      defined = i;
    }
    EXPECT_TRUE(false);
  } catch (const std::exception& ex) {
    EXPECT_TRUE(std::string(ex.what()).find("is defined as a type of more than") != std::string::npos);
  }
  EXPECT_TRUE(defined >= 8 && defined < 32);
  EXPECT_TRUE(lc.isTypeAliasName("SzA" + str::from(defined)));
  EXPECT_FALSE(lc.isTypeAliasName("SzA" + str::from(defined + 1)));

  // an alias with a parameter is measured as it is defined too, and what an
  // application of one expands to wherever it is made
  EXPECT_TRUE(compiles(&lc, "type SzPair a = {x:a, y:a}\nszok :: (SzPair SzA" + str::from(defined - 1) + ") -> int\nszok _ = 1"));
  EXPECT_EXCEPTION_MSG(compile(&lc, lc.readModule("sztoobig :: (SzPair SzA" + str::from(defined) + ") -> int\nsztoobig _ = 1")), std::exception, "expands here to a type of more than");
  MonoTypePtr last = lc.replaceTypeAliases(Prim::make("SzA" + str::from(defined)));
  EXPECT_EXCEPTION_MSG(lc.defineTypeAlias("SzB", str::seq(), tuplety(list(last, last))), std::exception, "is defined as a type of more than");

  // and the compiler is still usable afterwards
  EXPECT_EQ(lc.compileFn<int()>("1+2")(), 3);
}

TEST(Parse, KnownTypesAreMeasuredOnceForARead) {
  // what a named type stands for counts toward nesting, and so does what an
  // alias expands to; and nesting is checked on every definition a module
  // holds, and on expressions handed to the match compiler while the parse
  // is under way. So a large type that the compiler knows was walked through
  // again for each definition or binding that mentioned it: a module of N
  // signatures over a type of N fields took N*N steps to read. Depths are
  // remembered for the length of a read now (NestingDepthScope), which is
  // checked here by counting the terms walked rather than by the clock: what
  // 50 more mentions of the type cost does not depend on its size.
  const size_t fields = 200;
  std::string  rec;
  for (size_t i = 0; i < fields; ++i) {
    rec += (i == 0 ? "f" : ", f") + str::from(i) + ":int";
  }
  EXPECT_TRUE(compiles(&c(), "data NestBigT = {" + rec + "}\ntype NestBigA = {" + rec + ", g:int}"));

  auto walkedReading = [](const std::string& src, bool module) {
    const size_t w0 = nestingTermsMeasured();
    if (module) {
      c().readModule(src);
    } else {
      c().readExpr(src);
    }
    return nestingTermsMeasured() - w0;
  };
  const size_t perMention = 40; // a few terms, against the hundreds in the type

  for (const std::string& ty : {std::string("NestBigT"), std::string("NestBigA")}) {
    // signatures
    auto sigs = [&](size_t n) {
      std::string r;
      for (size_t i = 0; i < n; ++i) {
        r += "nestBigF" + str::from(i) + " :: " + ty + " -> " + ty + "\n";
      }
      return r;
    };
    const size_t s50  = walkedReading(sigs(50), true);
    const size_t s100 = walkedReading(sigs(100), true);
    EXPECT_TRUE(s50 >= fields);
    EXPECT_TRUE(s100 - s50 < 50 * perMention);

    // bindings, which are checked mid-parse as well as at the end
    auto lets = [&](size_t n) {
      std::string r = "let a0 = (v :: " + ty + ")";
      for (size_t i = 1; i < n; ++i) {
        r += "; a" + str::from(i) + " = (v :: " + ty + ")";
      }
      return r + " in a0";
    };
    const size_t l20 = walkedReading(lets(20), false);
    const size_t l40 = walkedReading(lets(40), false);
    EXPECT_TRUE(l20 >= fields);
    EXPECT_TRUE(l40 - l20 < 20 * perMention);
  }

  // nothing is remembered from one read to the next, or outside of one
  MonoTypePtr  big = Prim::make("NestBigT", c().namedTypeRepresentation("NestBigT"));
  const size_t w0  = nestingTermsMeasured();
  nestingDepth(big);
  const size_t w1 = nestingTermsMeasured();
  nestingDepth(big);
  const size_t w2 = nestingTermsMeasured();
  EXPECT_TRUE(w1 - w0 >= fields);
  EXPECT_EQ(w2 - w1, w1 - w0);
  {
    NestingDepthScope known;
    const size_t d = nestingDepth(big);
    const size_t w3 = nestingTermsMeasured();
    EXPECT_EQ(nestingDepth(big), d);
    EXPECT_EQ(nestingTermsMeasured(), w3);

    // a type that quotes an expression is not remembered (nor is a type
    // over one): it is walked again each time it is measured. (The expression
    // in it is the type's own copy, which is not const and which TypeOf
    // annotates with types, so a depth is not kept for it. Changing the
    // expression that the type was made from changes nothing about the type.)
    LexicalAnnotation la;
    App*        ap = new App(var("nestKnownQuotedF", la), list(var("nestKnownQuotedX", la)), la);
    ExprPtr     q(ap);
    MonoTypePtr qt = arrayty(texpr(q));
    const size_t q0 = nestingTermsMeasured();
    const size_t qd = nestingDepth(qt);
    const size_t q1 = nestingTermsMeasured();
    ap->fn(fncall(var("nestKnownQuotedG", la), list(var("nestKnownQuotedH", la)), la));
    EXPECT_EQ(nestingDepth(qt), qd);
    const size_t q2 = nestingTermsMeasured();
    EXPECT_TRUE(q1 - q0 > 0);
    EXPECT_EQ(q2 - q1, q1 - q0);
  }
}

TEST(Parse, TypesAndQuotesCountTowardExpressionNesting) {
  // the nesting bound on an expression did not look into the type it was
  // ascribed, and a quoted expression is held in a type: '`e`' reads as a
  // unit value ascribed the type 'quote e'. So a quote of any depth counted
  // for three levels, and quotes opened inside one another -- each within the
  // limit -- added up to a tree far past it, which printing then recurred
  // through (the parser admits about 190 open quotes). Levels of expression
  // and of type are one depth now. Each piece below is within the limit and
  // the sums are just past it, so an unfixed build reads them.
  const std::string lt400  = times(400, "<1");
  const std::string sum400 = "y" + lt400;

  // an expression over an ascribed type
  EXPECT_TRUE(c().readExpr("(x :: " + fileRefs(400) + ")" + lt400) != nullptr);
  EXPECT_TRUE(c().readExpr("x :: " + fileRefs(700)) != nullptr);
  EXPECT_TRUE(rejectedForNesting("(x :: " + fileRefs(700) + ")" + lt400));

  // a type in a constraint is a type the expression is ascribed, too
  EXPECT_TRUE(rejectedForNesting("(x :: (Show " + fileRefs(700) + ") => int)" + lt400));

  // quotes inside one another
  EXPECT_EQ(nestingDepth(c().readExpr("`y`")), size_t(4));
  EXPECT_TRUE(c().readExpr("`" + sum400 + "`") != nullptr);
  EXPECT_TRUE(c().readExpr("``" + sum400 + "`" + lt400 + "`") != nullptr);
  EXPECT_TRUE(rejectedForNesting("```" + sum400 + "`" + lt400 + "`" + lt400 + "`"));

  // and the same quotes side by side are no deeper than one of them
  EXPECT_TRUE(c().readExpr("[`" + sum400 + "`, `" + sum400 + "`, `" + sum400 + "`]") != nullptr);

  // a quote in a module's type, around an expression that ascribes a type
  EXPECT_TRUE(c().readModule("type Q = `x :: " + fileRefs(400) + "`") != nullptr);
  EXPECT_TRUE(moduleRejectedForNesting("type Q = `(x :: " + fileRefs(700) + ")" + lt400 + "`"));

  // and the process is still usable afterwards
  EXPECT_EQ(show(c().readExpr("1+2")), "+(1, 2)");
}

// whether an expression holds this very node, rather than a copy of it
static bool holdsNode(const ExprPtr& root, const Expr* node) {
  Exprs pending = list(root);
  while (!pending.empty()) {
    const ExprPtr e = pending.back();
    pending.pop_back();
    if (e.get() == node) {
      return true;
    }
    for (const auto& se : subExprs(e)) {
      if (se) {
        pending.push_back(se);
      }
    }
  }
  return false;
}

TEST(Parse, LetBindingsAreCompiledTogether) {
  // the bindings of a 'let' (and of a 'do') were compiled one at a time from
  // the last to the first, each with everything compiled so far as the result
  // of a one-row match -- which the match compiler measures and rebuilds, to
  // rename the variable just bound. So what follows a binding was walked and
  // copied once for every binding before it: 950 bindings 'a=1' over a
  // 250,000-character string took 88 seconds to read, and 0.6 with the string
  // beside the 'let' rather than under it.
  //
  // Each expression is now renamed once, by all of the bindings before it
  // together, and what follows a binding is put into its compiled match
  // rather than compiled through it. That is checked here by identity rather
  // than by the clock: a body that mentions none of the names bound comes out
  // as the very node that went in, under any number of bindings, where
  // compiling it through each binding handed back a copy (of a copy, ...).
  LexicalAnnotation la;
  std::vector<std::pair<PatternPtr, ExprPtr>> bs;
  for (size_t i = 0; i < 50; ++i) {
    bs.push_back(std::make_pair(PatternPtr(new MatchAny((i % 2) == 0 ? "a" : "b", la)), constant(static_cast<int>(i), la)));
  }
  ExprPtr body = fncall(var("f", la), list(var("x", la), var("y", la)), la);
  ExprPtr r    = compileLetMatch(&c(), bs, body, la);
  EXPECT_TRUE(holdsNode(r, body.get()));
  EXPECT_EQ(nestingDepth(r), size_t(50) + nestingDepth(body));

  // (a body that does mention them is rewritten, once)
  ExprPtr uses = fncall(var("f", la), list(var("a", la), var("y", la)), la);
  EXPECT_TRUE(!holdsNode(compileLetMatch(&c(), bs, uses, la), uses.get()));

  // what a 'let' means is as it was: a binding is in scope for the bindings
  // after it and for the body, the nearest one before a use is the one meant ...
  EXPECT_EQ(c().compileFn<int()>("let a = 1; b = a + 1; a = b * 10 in a + b")(), 22);
  EXPECT_EQ(c().compileFn<int()>("let a = 1; a = a + 1; a = a * 10 in a")(), 20);
  // ... patterns bind as before ...
  EXPECT_EQ(c().compileFn<int()>("let (a, b) = (1, 2); {x=y} = {x=a+b}; a = y + a in a*100 + b*10 + y")(), 423);
  EXPECT_EQ(c().compileFn<int()>("let p = (1, (2, 3)); (a, (b, c)) = p; (c, a) = (a, c) in a*100 + b*10 + c")(), 321);
  // ... a name bound again inside an expression is that expression's own, and
  // only there ...
  EXPECT_EQ(c().compileFn<int()>("let x = 1; f = (\\x.x+1); y = f(x) + x in y")(), 3);
  EXPECT_EQ(c().compileFn<int()>("let x = 1; y = (\\x.x)(5) + x; z = (let x = y in x + 1) + x in z*10 + x")(), 81);
  EXPECT_EQ(c().compileFn<int()>("let a = 1; b = (match 2 with | a -> a + 1) + a in b")(), 4);
  // ... a local name is preferred to a global one ...
  EXPECT_EQ(c().compileFn<int()>("let length = (\\x.7) in length([1,2,3])")(), 7);
  EXPECT_EQ(c().compileFn<long()>("let size = size(\"abc\") in size")(), 3L);
  // ... and 'do' is the same sequence
  EXPECT_EQ(c().compileFn<int()>("do { x = 1; x + 5; y = x + 1; x = y * 10; return x + y }")(), 22);

  // a sequence is as deep as it is long, and is refused where it was
  auto lets = [](size_t n) {
    return "let a=1" + times(n - 1, ";a=1") + " in a";
  };
  EXPECT_TRUE(c().readExpr(lets(maxExprNestingDepth - 1)) != nullptr);
  EXPECT_TRUE(rejectedForNesting(lets(maxExprNestingDepth)));
  EXPECT_TRUE(rejectedForNesting(lets(20000)));
}

TEST(Parse, ComprehensionSelectionsAreCompiledTogether) {
  // the selections of a comprehension were compiled the way the bindings of a
  // 'let' were, each around everything compiled for the ones after it, with
  // the same cost: 240 selections over a 240,000-character string took 19
  // seconds to read against a quarter of a second for one.
  //
  // Compiling a selection around the rest renamed the variables it bound
  // throughout the rest, the functions the desugaring itself calls there
  // included. That those are now left alone (where the selection's pattern
  // is not folded into functions: see the test after this one) shows the rest
  // is no longer rewritten by each selection before it: a selection that
  // binds 'fmap' used to break the 'fmap' the next selection is mapped with.
  EXPECT_EQ(c().compileFn<int()>("sum([x | fmap <- [1] | x <- [1,2]])")(), 3);
  EXPECT_EQ(c().compileFn<int()>("sum([x + y + mflatten | mflatten <- [10] | y <- [100] | x <- [1,2], x > 1])")(), 112);

  // what a comprehension means is as it was: a selection is in scope for the
  // sources and conditions of the selections after it and for the result ...
  EXPECT_EQ(c().compileFn<int()>("sum([x+y | x <- [1,2] | x <- [x*10, x*100] | y <- [x]])")(), 660);
  EXPECT_EQ(c().compileFn<int()>("sum([x*y | x <- [1,2,3], x > 1 | y <- [x, x*10], y != 3])")(), 2*2 + 2*20 + 3*30);
  // ... its conditions are in its own scope, not in that of a selection
  // before it that bound the same name ...
  EXPECT_EQ(c().compileFn<int()>("sum([x+y | x <- [1,5] | (x, z) <- [(x+1,2),(0,1)], x > 2, z < 3 | y <- [x+z]])")(), 14);
  // ... a pattern that may not match selects what does match ...
  EXPECT_EQ(c().compileFn<int()>("sum([x+y | (1,x) <- [(1,2),(2,3),(1,4)] | (y,2) <- [(x,x)]])")(), 4);
  EXPECT_EQ(c().compileFn<int()>("sum([x | (x, y) <- [(1,2),(3,4)], x < y | (3, z) <- [(x, y)]])")(), 3);
  // ... a name captured by a regex hides an earlier binding of it, for its
  // own condition and for what follows ...
  EXPECT_EQ(c().compileFn<long()>(
    "sum([length(y) | x <- [1] | '(?<x>a+)b' <- [\"aab\",\"cb\",\"ab\"], x == \"a\" | y <- [x++\"!!\"]])"
  )(), 3L);
  // ... and a name bound inside an expression is that expression's own
  EXPECT_EQ(c().compileFn<int()>("sum([x + y + z | x <- [1,2] | y <- [(\\x.x+1)(x*10)] | z <- [(\\y.y*2)(y) + x]])")(), 102);

  // a comprehension is as deep as its selections make it, and is refused where it was
  auto selections = [](size_t n) {
    return "[1" + times(n, " | x<-y") + "]";
  };
  EXPECT_TRUE(c().readExpr(selections(250)) != nullptr);
  EXPECT_TRUE(rejectedForNesting(selections(251)));
  EXPECT_TRUE(rejectedForNesting(selections(5000)));
}

TEST(Parse, SequencePatternsFoldedIntoFunctionsCompileAsBefore) {
  // a selection (or binding) is compiled over a placeholder for what follows
  // it, and what follows is then put in the placeholder's place. That is not
  // possible where the match compiler has folded the state holding the row's
  // result into a function of its own -- the placeholder is then an argument
  // of that function -- and such a match is compiled around what follows it,
  // as every one used to be. A match is folded past 100 states in a row
  // (dfaInlineThreshold in dfa.C), and 101 variant fields are that many.
  const size_t fields = 101;

  // that this is such a match shows in what follows it being rewritten:
  // where it is put in a placeholder's place it is the node that went in
  // (see LetBindingsAreCompiledTogether)
  LexicalAnnotation la;
  MatchRecord::Fields fs;
  for (size_t i = 0; i < fields; ++i) {
    fs.push_back(MatchRecord::Field(".f" + str::from(i), PatternPtr(new MatchVariant(".f1", PatternPtr(new MatchAny("v" + str::from(i), la)), la))));
  }
  std::vector<std::pair<PatternPtr, ExprPtr>> bs;
  bs.push_back(std::make_pair(PatternPtr(new MatchAny("q", la)), constant(1, la)));
  bs.push_back(std::make_pair(PatternPtr(new MatchRecord(fs, la)), var("p", la)));
  ExprPtr body = fncall(var("f", la), list(var("x", la), var("y", la)), la);
  EXPECT_TRUE(!holdsNode(compileLetMatch(&c(), bs, body, la), body.get()));

  // and it means what it did
  std::string vpat, vval;
  for (size_t i = 0; i < fields; ++i) {
    vpat += "|1=v" + str::from(i) + "|, ";
    vval += "(|1=" + str::from(i) + "| :: (() + int)), ";
  }
  EXPECT_EQ(c().compileFn<int()>(
    "sum([x + y + v7 | (" + vpat + "x) <- [(" + vval + "9)] | y <- [x + v100] | x <- [y + x]])"
  )(), 234);
}

// In a string literal a backslash takes the character after it. The lexer's
// rule also let a backslash stand as a plain character, so "a\\" could be
// read as an 'a', a plain backslash and an escaped quote, and the longest
// match ran on to the next double quote in the source: a literal ending in a
// backslash swallowed what followed it.
TEST(Parse, AStringEndingInABackslashEndsAtItsQuote) {
  EXPECT_EQ(c().compileFn<long()>("size(\"a\\\\\")")(), 2L);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("\"a\\\\\" ++ \"b\"")()), "a\\b");
  EXPECT_EQ(c().compileFn<long()>("size([\"a\\\\\", \"b\"])")(), 2L);
  EXPECT_EQ(c().compileFn<long()>("size(\"\\\\\" ++ \"\\\\\\\\\" ++ \"c\")")(), 4L);
  EXPECT_EQ(c().compileFn<int()>("match \"a\\\\\" with | \"a\\\\\" -> 1 | \"b\" -> 2 | _ -> 3")(), 1);
  // what was read as before still is: an escaped quote, and a backslash before a line break
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("\"a\\\"b\" ++ \"c\"")()), "a\"bc");
  EXPECT_EQ(c().compileFn<long()>("size(\"a\\\nb\")")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("size(\"a\nb\")")(), 3L);
  // what hobbesStringLiteral writes can be put before another literal
  EXPECT_TRUE(c().compileFn<bool()>("hobbesStringLiteral(\"a\\\\\") == \"\\\"a\\\\\\\\\\\"\"")());
}

// A char literal read only the character after a backslash, so '\x41' was
// the char 'x' and its digits were dropped. It is now read as the same text
// in a string literal is.
TEST(Parse, ACharLiteralReadsAHexEscape) {
  EXPECT_TRUE(c().compileFn<bool()>("'\\x41' == 'A'")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\x09' == '\\t'")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\x00' == '\\0'")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\xc8' == \"\\xc8\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\xff' == \"\\xff\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\xc8' > 'a'")());
  EXPECT_EQ(c().compileFn<int()>("match \"A\"[0] with | '\\x42' -> 1 | '\\x41' -> 2 | _ -> 3")(), 2);
  EXPECT_EQ(c().compileFn<int(char)>("x", "match x with | '\\x09' -> 1 | _ -> 2")('\t'), 1);

  // what was read as before still is
  EXPECT_TRUE(c().compileFn<bool()>("'\\n' == \"\\n\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\r' == \"\\r\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\\\' == \"\\\\\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'\\'' == \"'\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'\"' == \"\\\"\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'x' == \"x\"[0]")());

  EXPECT_EQ(hobbes::str::readCharDef("'\\x41'"), 'A');
  EXPECT_EQ(hobbes::str::readCharDef("'\\xc8'"), static_cast<char>(0xc8));
  EXPECT_EQ(hobbes::str::readCharDef("'\\q'"), 'q');
  EXPECT_EQ(hobbes::str::readCharDef("'a'"), 'a');
  EXPECT_EQ(hobbes::str::readCharDef("'\\''"), '\'');
  EXPECT_EQ(hobbes::str::readCharDef("'\\'"), '\'');
  EXPECT_EQ(hobbes::str::readCharDef("a"), 'a');
  EXPECT_EQ(hobbes::str::readCharDef(""), '\0');
}

// A source file is read whole and scanned from memory, where the scanner used
// to read it 8KB at a time. These check that tokens longer than that are read
// as they should be; they do not measure the time it takes.
namespace {

class SourceFiles {
public:
  SourceFiles() {
    char name[] = "/tmp/hobbes-test-parse-XXXXXX";
    if (mkdtemp(name) == nullptr) {
      throw std::runtime_error("failed to create test directory");
    }
    this->dir = name;
  }

  ~SourceFiles() {
    for (const auto& path : this->paths) {
      unlink(path.c_str());
    }
    rmdir(this->dir.c_str());
  }

  SourceFiles(const SourceFiles&) = delete;
  SourceFiles& operator=(const SourceFiles&) = delete;

  std::string write(const std::string& name, const std::string& text) {
    const std::string path = this->dir + "/" + name;
    this->paths.push_back(path);
    std::ofstream out(path.c_str(), std::ios::binary);
    out.write(text.data(), static_cast<std::streamsize>(text.size()));
    out.close();
    if (!out) {
      throw std::runtime_error("failed to write test file");
    }
    return path;
  }

  const std::string& path() const { return this->dir; }

private:
  std::string              dir;
  std::vector<std::string> paths;
};

}

TEST(Parse, LongTokensInAFileAreRead) {
  SourceFiles files;

  // one comment line many times the size of what was a scanner refill
  const std::string comment = "// " + std::string(size_t(1) << 20, 'c') + "\n";
  ModulePtr m = c().readModuleFile(files.write("comment.hob", "x = 1\n" + comment + "y = 2\n"));
  EXPECT_EQ(m->definitions().size(), size_t(2));

  // the same where the file ends in it
  m = c().readModuleFile(files.write("lastcomment.hob", "x = 1\n" + comment));
  EXPECT_EQ(m->definitions().size(), size_t(1));

  // a string literal, an identifier and the blanks that indent a line
  const std::string longText(size_t(1) << 17, 'a');
  m = c().readModuleFile(files.write("string.hob", "x = \"" + longText + "\"\ny = 2\n"));
  EXPECT_EQ(m->definitions().size(), size_t(2));

  m = c().readModuleFile(files.write("ident.hob", longText + " = 1\ny = 2\n"));
  EXPECT_EQ(m->definitions().size(), size_t(2));

  m = c().readModuleFile(files.write("blanks.hob", "x =\n" + std::string(size_t(1) << 20, ' ') + "1\ny = 2\n"));
  EXPECT_EQ(m->definitions().size(), size_t(2));

  // and a file with nothing in it
  m = c().readModuleFile(files.write("empty.hob", ""));
  EXPECT_EQ(m->definitions().size(), size_t(0));
}

TEST(Parse, ANulByteInAFileIsRefused) {
  SourceFiles files;

  // in a comment on the second line, at its sixth column
  const std::string inComment = files.write("comment.hob", std::string("x = 1\n// ab\0cd\ny = 2\n", 21));
  EXPECT_EXCEPTION_MSG(c().readModuleFile(inComment), annotated_error, "NUL byte in source file");
  EXPECT_EXCEPTION_MSG(c().readModuleFile(inComment), annotated_error, inComment + ":2,6");

  // as the first byte, and past the first block read from the file
  const std::string first = files.write("first.hob", std::string("\0x = 1\n", 7));
  EXPECT_EXCEPTION_MSG(c().readModuleFile(first), annotated_error, first + ":1,1");

  const std::string late = files.write("late.hob", "x = 1\n// " + std::string(size_t(1) << 17, 'c') + "\ny = \"" + std::string(1, '\0') + "\"\n");
  EXPECT_EXCEPTION_MSG(c().readModuleFile(late), annotated_error, late + ":3,6");

  // and the next read is not affected
  EXPECT_EQ(c().readModuleFile(files.write("good.hob", "x = 1\n"))->definitions().size(), size_t(1));
}

TEST(Parse, ErrorsInAFileKeepTheirPosition) {
  SourceFiles files;

  const std::string text = "x = 1\ny = (1\nz = 3\n";
  const std::string bad  = files.write("bad.hob", text);
  EXPECT_EXCEPTION_MSG(c().readModuleFile(bad), annotated_error, bad + ":3,1-1");

  // the position is the one the same text gets when it is read from memory
  LexRange fromFile(Pos(0, 0), Pos(0, 0));
  LexRange fromMemory(Pos(0, 0), Pos(0, 0));
  try { c().readModuleFile(bad); } catch (const annotated_error& ex) { const LexicalAnnotation& la = ex.messages().front().second; fromFile   = LexRange(la.p0, la.p1); }
  try { c().readModule(text);    } catch (const annotated_error& ex) { const LexicalAnnotation& la = ex.messages().front().second; fromMemory = LexRange(la.p0, la.p1); }
  EXPECT_TRUE(fromFile.first.first != 0);
  EXPECT_TRUE(fromFile == fromMemory);

  // past a long comment line, where the scanner used to refill
  const std::string far = files.write("far.hob", "x = 1\n// " + std::string(size_t(1) << 17, 'c') + "\ny = (1\nz = 3\n");
  EXPECT_EXCEPTION_MSG(c().readModuleFile(far), annotated_error, far + ":4,1-1");
}

TEST(Parse, UnreadableFilesAreErrors) {
  SourceFiles files;

  // a directory opens, and fails when it is read
  EXPECT_EXCEPTION_MSG(c().readModuleFile(files.path()), std::runtime_error, "Failed to read file, '" + files.path() + "'");
  EXPECT_EXCEPTION_MSG(c().readModuleFile(files.path() + "/missing.hob"), std::runtime_error, "Failed to open file for reading, '" + files.path() + "/missing.hob'");

  // and the next read is not affected
  EXPECT_EQ(c().readModuleFile(files.write("good.hob", "x = 1\n"))->definitions().size(), size_t(1));
}
