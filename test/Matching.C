
#include "hobbes/lang/pat/pattern.H"
#include "hobbes/lang/pat/dfa.H"
#include "test.H"
#include <cctype>
#include <chrono>
#include <ctime>
#include <future>
#include <initializer_list>
#include <hobbes/hobbes.H>
#include <hobbes/lang/pat/regex.H>
#include <hobbes/util/perf.H>
#include <hobbes/util/rmap.H>
#include <limits>
#include <pthread.h>
#include <set>
#include <thread>
#include <vector>

// compile-time bounds are skipped in sanitized builds, where instrumentation
// overhead swamps what those bounds measure
#ifndef HOBBES_TEST_SKIP_TIMING_BOUNDS
#  if defined(__SANITIZE_ADDRESS__) || defined(__SANITIZE_THREAD__)
#    define HOBBES_TEST_SKIP_TIMING_BOUNDS 1
#  elif defined(__has_feature)
#    if __has_feature(address_sanitizer) || __has_feature(thread_sanitizer)
#      define HOBBES_TEST_SKIP_TIMING_BOUNDS 1
#    endif
#  endif
#endif
#ifndef HOBBES_TEST_SKIP_TIMING_BOUNDS
#  define HOBBES_TEST_SKIP_TIMING_BOUNDS 0
#endif

using namespace hobbes;
static cc &c() {
  static cc x;
  return x;
}

TEST(Matching, Basic) {
  EXPECT_EQ(
      c().compileFn<int()>("match 1 2 with | 1 2 -> 1 | _ 2 -> 2 | _ _ -> 3")(),
      1);
  EXPECT_EQ(
      c().compileFn<int()>("match 2 2 with | 1 2 -> 1 | _ 2 -> 2 | _ _ -> 3")(),
      2);
  EXPECT_EQ(
      c().compileFn<int()>("match 2 3 with | 1 2 -> 1 | _ 2 -> 2 | _ _ -> 3")(),
      3);
  EXPECT_EQ(
      c().compileFn<int()>("match 2 9 with | 1 2 -> 1 | 2 x -> x | _ _ -> 3")(),
      9);

  EXPECT_EQ(c().compileFn<int()>("match (+) 1 2 with | f x y -> f(x,y)")(), 3);
  EXPECT_EQ(c().compileFn<int()>("let (x, y) = (1, 2) in x + y")(), 3);
}

TEST(Matching, Strings) {
  EXPECT_EQ(c().compileFn<int()>(
                "match \"foo\" with | \"fox\" -> 1 | \"for\" -> 2 | _ -> 3")(),
            3);

  // verify matching in std::string values (array matching should be overloaded)
  static std::string stdpatstr = "hello";
  c().bind("stdpatstr", &stdpatstr);
  EXPECT_EQ(
      c().compileFn<int()>("match stdpatstr with | \"hello\" -> 0 | _ -> 9")(),
      0);
  EXPECT_EQ(
      c().compileFn<int()>("match stdpatstr with | \"hell\" -> 0 | _ -> 9")(),
      9);

  EXPECT_EQ(c().compileFn<int()>("match \"abc\" 2 with | _ 2 -> 1 | \"abc\" _ "
                                 "-> 2 | _ 3 -> 3 | _ _ -> 4")(),
            1);
  EXPECT_EQ(c().compileFn<int()>("match \"abc\" 3 with | _ 2 -> 1 | \"abc\" _ "
                                 "-> 2 | _ 3 -> 3 | _ _ -> 4")(),
            2);
  EXPECT_EQ(c().compileFn<int()>("match \"abd\" 3 with | _ 2 -> 1 | \"abc\" _ "
                                 "-> 2 | _ 3 -> 3 | _ _ -> 4")(),
            3);
  EXPECT_EQ(c().compileFn<int()>("match \"abd\" 4 with | _ 2 -> 1 | \"abc\" _ "
                                 "-> 2 | _ 3 -> 3 | _ _ -> 4")(),
            4);

  EXPECT_EQ(
      c().compileFn<int()>("match \"abc\" \"three\" with | _ \"two\" -> 1 | "
                           "\"abc\" _ -> 2 | _ \"three\" -> 3 | _ _ -> 4")(),
      2);

  EXPECT_TRUE(c().compileFn<bool()>(
      "let f = (\\x y z.match x y z with | \"aaa\" \"bbb\" _ -> 0 | \"aaa\" "
      "\"bbc\" \"ccc\" -> 1 | _ _ _ -> 2) :: ([char],[char],[char])->int in "
      "(f(\"aaa\",\"bbb\",\"ccc\") == 0 and f(\"aaa\",\"bbc\",\"ccc\") == 1 "
      "and f(\"aaa\",\"bbc\",\"ccd\") == 2 and f(\"aba\",\"bbb\",\"ccdaa\") == "
      "2)")());

  EXPECT_EQ(c().compileFn<int()>(
                "((\\a b c.match a b c with | \"aaa\" \"bbb\" \"ccc\" -> 0 | "
                "\"aaa\" _ \"ccc\" -> 1 | _ _ _ -> -1) :: "
                "([char],[char],[char]) -> int)(\"aaa\", \"ddd\", \"ccc\")")(),
            1);
}

TEST(Matching, Arrays) {
  EXPECT_EQ(c().compileFn<int()>(
                "match [1,2,3] with | [1,2,_] -> 1 | [1,2] -> 2 | _ -> 3")(),
            1);
  EXPECT_EQ(
      c().compileFn<int()>(
          "match [[1],[2]] with | [_,[2]] -> 0 | [[1],_] -> 1 | _ -> 2")(),
      0);
  EXPECT_EQ(
      c().compileFn<int()>(
          "match [[1],[3]] with | [_,[2]] -> 0 | [[1],_] -> 1 | _ -> 2")(),
      1);
  EXPECT_EQ(
      c().compileFn<int()>(
          "match [[3],[3]] with | [_,[2]] -> 0 | [[1],_] -> 1 | _ -> 2")(),
      2);
}

TEST(Matching, Struct) {
  EXPECT_EQ(c().compileFn<int()>(
                "match (2,2) with | (1,2) -> 1 | (_,2) -> 2 | _ -> 3")(),
            2);
  EXPECT_EQ(c().compileFn<int()>(
                "match ([1,2],\"foo\") 2 with | _ 1 -> 1 | ([3,4],_) _ -> 2 | "
                "([_,2],\"foo\") 2 -> 3 | _ _ -> 4")(),
            3);

  EXPECT_EQ(c().compileFn<int()>("match (\"abc\", 2) with | (_, 2) -> 1 | "
                                 "(\"abc\", _) -> 2 | (_, 3) -> 3 | _ -> 4")(),
            1);
  EXPECT_EQ(c().compileFn<int()>("match (\"abc\", 3) with | (_, 2) -> 1 | "
                                 "(\"abc\", _) -> 2 | (_, 3) -> 3 | _ -> 4")(),
            2);
  EXPECT_EQ(c().compileFn<int()>("match (\"abd\", 3) with | (_, 2) -> 1 | "
                                 "(\"abc\", _) -> 2 | (_, 3) -> 3 | _ -> 4")(),
            3);
  EXPECT_EQ(c().compileFn<int()>("match (\"abd\", 4) with | (_, 2) -> 1 | "
                                 "(\"abc\", _) -> 2 | (_, 3) -> 3 | _ -> 4")(),
            4);
}

TEST(Matching, Variant) {
  EXPECT_EQ(c().compileFn<int()>("match (|0=(1,2,3)| :: (int*int*int)+int) "
                                 "with | |0=(x,y,z)| -> x+y+z | |1=y| -> y")(),
            6);
  EXPECT_EQ(c().compileFn<int()>("match (|bob=3|::|bob:int,frank:[char]|) with "
                                 "| |frank=_| -> 9 | _ -> 2")(),
            2);
  EXPECT_EQ(c().compileFn<int()>("match (|bob=3|::|bob:int,frank:[char]|) with "
                                 "| |bob=_| -> 9 | _ -> 2")(),
            9);

  EXPECT_EQ(c().compileFn<int()>(
                "match |foo=(\"abc\", 2)| with | |foo=(_, 2)| -> 1 | "
                "|foo=(\"abc\", _)| -> 2 | |foo=(_, 3)| -> 3 | |foo=_| -> 4")(),
            1);
  EXPECT_EQ(c().compileFn<int()>(
                "match |foo=(\"abc\", 3)| with | |foo=(_, 2)| -> 1 | "
                "|foo=(\"abc\", _)| -> 2 | |foo=(_, 3)| -> 3 | |foo=_| -> 4")(),
            2);
  EXPECT_EQ(c().compileFn<int()>(
                "match |foo=(\"abd\", 3)| with | |foo=(_, 2)| -> 1 | "
                "|foo=(\"abc\", _)| -> 2 | |foo=(_, 3)| -> 3 | |foo=_| -> 4")(),
            3);
  EXPECT_EQ(c().compileFn<int()>(
                "match |foo=(\"abd\", 4)| with | |foo=(_, 2)| -> 1 | "
                "|foo=(\"abc\", _)| -> 2 | |foo=(_, 3)| -> 3 | |foo=_| -> 4")(),
            4);

  // ensure match preserves variant constructor order
  // and that unit matches drive type inference
  EXPECT_EQ(
      c().compileFn<int()>("(\\v.match v with | |S|->0 | |F=x|->x)(|F=42|)")(),
      42);
}

TEST(Matching, Efficiency) {
  // make sure that we don't produce insane code for reasonable pattern-match
  // expressions
  EXPECT_TRUE(
      c().machineCodeForExpr("(\\xs.match xs with | [1,2,3] -> 1 | [1,2,y] -> "
                             "y | [] -> 9 | _ -> 10) :: [int] -> int")
          .size() < 150);
}

TEST(Matching, Guards) {
  EXPECT_EQ(c().compileFn<int()>("match 1 2 3 with | 1 2 3 -> 0 | 1 2 y where "
                                 "y < 5 -> 1 | _ _ _ -> 2")(),
            0);
  EXPECT_EQ(c().compileFn<int()>("match 1 2 4 with | 1 2 3 -> 0 | 1 2 y where "
                                 "y < 5 -> 1 | _ _ _ -> 2")(),
            1);
  EXPECT_EQ(c().compileFn<int()>("match 1 2 5 with | 1 2 3 -> 0 | 1 2 y where "
                                 "y < 5 -> 1 | _ _ _ -> 2")(),
            2);

  EXPECT_EQ(c().compileFn<int()>("match 1 2 5 with | 1 2 3 -> 0 | 1 x y where "
                                 "(x + y) == 7 -> 1 | _ _ _ -> 2")(),
            1);
}

TEST(Matching, Regex) {
  // verify basic regex patterns
  EXPECT_EQ(
      c().compileFn<int()>("match \"foo\"  with | 'fo*'   -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(
      c().compileFn<int()>("match \"foo\"  with | '(fo)*' -> 0 | _ -> 1")(), 1);
  EXPECT_EQ(
      c().compileFn<int()>("match \"fofo\" with | '(fo)*' -> 0 | _ -> 1")(), 0);

  // verify regex patterns within structures
  EXPECT_EQ((c().compileFn<int()>("match (\"jimmy\", \"chicken\") with | "
                                  "('jimmy*', 'ab*') -> 0 | _ -> 1")()),
            1);
  EXPECT_EQ((c().compileFn<int()>(
                "match (\"jimmy\", \"chicken\") with | ('jimmy*', 'ab*') -> 0 "
                "| ('j*i*m*y*', 'chicken*') -> 42 | _ -> 1")()),
            42);

  // verify various features of regex syntax
  EXPECT_EQ(c().compileFn<int()>("match \"aa\" with | 'a?a?' -> 0 | _ -> 1")(),
            0);
  EXPECT_EQ(
      c().compileFn<int()>("match \"aa\" with | 'a?\\\\' -> 0 | _ -> 1")(), 1);
  EXPECT_EQ(
      c().compileFn<int()>("match \"a\\\\\" with | 'a?\\\\' -> 0 | _ -> 1")(),
      0);
  EXPECT_EQ(
      c().compileFn<int()>("match \"a\\n\" with | 'a?\\\\' -> 0 | _ -> 1")(),
      1);
  EXPECT_EQ(
      c().compileFn<int()>("match \"a\\n\" with | 'a?\\n' -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(
      c().compileFn<int()>("match \"a\\n\" with | '[a-z]\\n' -> 0 | _ -> 1")(),
      0);
  EXPECT_EQ(
      c().compileFn<int()>("match \"a\\n\" with | '[^a-z]\\n' -> 0 | _ -> 1")(),
      1);
  EXPECT_EQ(
      c().compileFn<int()>("match \"0\\n\" with | '[^a-z]\\n' -> 0 | _ -> 1")(),
      0);
  EXPECT_EQ(
      c().compileFn<int()>("match \"8675309\" with | '[0-9]+' -> 0 | _ -> 1")(),
      0);
  EXPECT_TRUE(c().compileFn<bool()>("\"b\" matches 'a(z)|b'")());

  // verify correct match/fallback logic with regexes and multiple columns
  EXPECT_EQ(c().compileFn<int()>("match \"ab\" 1 with | 'a(b|c)' 1 -> 1 | 'ab' "
                                 "2 -> 2 | 'ac' 3 -> 3 | _ _ -> 4")(),
            1);
  EXPECT_EQ(c().compileFn<int()>("match \"ab\" 2 with | 'a(b|c)' 1 -> 1 | 'ab' "
                                 "2 -> 2 | 'ac' 3 -> 3 | _ _ -> 4")(),
            2);
  EXPECT_EQ(c().compileFn<int()>("match \"ac\" 3 with | 'a(b|c)' 1 -> 1 | 'ab' "
                                 "2 -> 2 | 'ac' 3 -> 3 | _ _ -> 4")(),
            3);
  EXPECT_EQ(c().compileFn<int()>("match \"ab\" 3 with | 'a(b|c)' 1 -> 1 | 'ab' "
                                 "2 -> 2 | 'ac' 3 -> 3 | _ _ -> 4")(),
            4);
  EXPECT_EQ(c().compileFn<int()>("match \"foo\" 42 with | 'a(b|c)' 1 -> 1 | "
                                 "'ab' 2 -> 2 | 'ac' 3 -> 3 | _ _ -> 4")(),
            4);

  // verify unreachable row determination
  const char* dupMatcher =
      "match \"foo123ooo\" with | '123|foo.*' -> 0 | 'foo.*' -> 1 | _ -> -1";
  const char* dupRow = "/`foo.*/ -> 1";
  // default behavior is throwing exception, and no collected info
  bool unreachableExn = false;
  try {
    c().compileFn<int()>(dupMatcher);
  } catch (std::exception&) {
    unreachableExn = true;
  }
  EXPECT_TRUE(unreachableExn &&
              "failed to determine expected unreachable regex row");

  // Two APIs are kept due to backward-compatibility reason

  // if requireMatchReachability is false, then unreachableMatchRowsPtr
  // stores unreachable rows
  const bool orgRequireMatchReachability = c().requireMatchReachability();
  c().requireMatchReachability(false);
  c().unreachableMatchRowsPtr =
      std::make_shared<hobbes::UnreachableMatchRowsPtr::element_type>();
  EXPECT_EQ(c().compileFn<int()>(dupMatcher)(), 0);
  c().requireMatchReachability(orgRequireMatchReachability);
  EXPECT_EQ(c().unreachableMatchRowsPtr->size(), 1ULL);
  EXPECT_EQ((*c().unreachableMatchRowsPtr)[0].first, 1ULL);
  EXPECT_EQ(hobbes::show((*c().unreachableMatchRowsPtr)[0].second), dupRow);

  // verify unreachable rows should not cause error with
  // IgnoreUnreachableMatches option on, both unreachableMatchRowsPtr
  // and getherUnreachableMatches() can be used to retrieve
  // unmatched rows
  c().ignoreUnreachableMatches(true);
  c().unreachableMatchRowsPtr =
      std::make_shared<std::vector<std::pair<size_t, hobbes::PatternRow>>>();
  static thread_local auto unreachableMatches = std::vector<std::string>{};
  c().setGatherUnreachableMatchesFn(
      [](const hobbes::cc::UnreachableMatches& u) {
        unreachableMatches.push_back(u.lines);
      });
  EXPECT_EQ(c().compileFn<int()>(dupMatcher)(), 0);
  EXPECT_EQ(unreachableMatches.size(), 1UL);
  EXPECT_EQ(c().unreachableMatchRowsPtr->size(), 1UL);
  EXPECT_EQ((*c().unreachableMatchRowsPtr)[0].first, 1UL);
  EXPECT_EQ(hobbes::show((*c().unreachableMatchRowsPtr)[0].second), dupRow);
  c().ignoreUnreachableMatches(false);

  // if unreachableMatchRowsPtr is empty, then only getherUnreachableMatches()
  // can be used
  c().ignoreUnreachableMatches(true);
  c().unreachableMatchRowsPtr.reset();
  unreachableMatches.clear();
  c().setGatherUnreachableMatchesFn(
      [](const hobbes::cc::UnreachableMatches& u) {
        unreachableMatches.push_back(u.lines);
      });
  EXPECT_EQ(c().compileFn<int()>(dupMatcher)(), 0);
  EXPECT_EQ(unreachableMatches.size(), 1UL);
  EXPECT_TRUE((!c().unreachableMatchRowsPtr));
  c().ignoreUnreachableMatches(false);

  // verify binding in regex matches
  EXPECT_EQ(
      makeStdString(c().compileFn<const array<char> *()>(
          "match \"foobar\" with | 'f(?<os>o*)bar' -> os | _ -> \"???\"")()),
      "oo");

  // verify misc expressions
  EXPECT_EQ(c().compileFn<int()>(
                "match \"Roba\" with | 'Ka|Roba|Raa' -> 1 | _ -> 0")(),
            1);

  // verify regex-as-fn translation
  EXPECT_TRUE(c().compileFn<bool()>("'fo*bar'(\"foobar\")")());
  EXPECT_TRUE(!c().compileFn<bool()>("'fo*bar'(\"foobaz\")")());
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "either('f(?<os>o*)bar'(\"foobar\"),\"\",.os)")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "either('f(?<os>o*)bar'(\"foobaz\"),\"\",.os)")()),
            "");

  // a capture group named like the field accessor 'fieldValue' binds a local variable that hides
  // the accessor, and the field access rewrite must not take it for the accessor (OSS-Fuzz 597426287)
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "either('f(?<fieldValue>o*)bar'(\"foobar\"),\"\",.fieldValue)")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"foobar\" with | 'f(?<fieldValue>o*)bar' -> fieldValue | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(c().compileFn<long()>(
                "either('(?<fieldValue>a+)b'(\"aab\"),0L,\\r.length(r.fieldValue))")(),
            2L);
  // ... and the accessor itself is still rewritten beside such a local, in the same expression
  EXPECT_EQ(c().compileFn<long()>(
                "(match \"foobar\" with | 'f(?<fieldValue>o*)bar' -> length(fieldValue) | _ -> 0L) + "
                "(fieldValue :: ({x:long}/\"x\"::long) => {x:long}->long)({x=4L})")(),
            6L);

  // a capture group named like an overloaded function binds a local variable that hides it, and
  // overload resolution must not take it for the function (the capture is bound with 'slice' itself)
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"foobar\" with | 'f(?<slice>o*)bar' -> slice | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "either('f(?<slice>o*)bar'(\"foobar\"),\"\",.slice)")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"foobar\" with | 'f(?<size>o*)(?<slice>b)ar' -> size ++ slice | _ -> \"???\"")()),
            "oob");
  // ... and the overloaded function itself is still resolved beside such a local
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "(match \"foobar\" with | 'f(?<slice>o*)bar' -> slice | _ -> \"???\") ++ slice(\"xyz\", 1L, 3L)")()),
            "ooyz");

  // a capture group is bound to a variable of the match's own, and not to the name it's written
  // with, so the code that the match compiler writes after the group is bound still reaches the
  // functions it refers to by name: 'slice' for the next group, 'size' for the next regex column,
  // 'element' / 'packCArrLong' for an array or a string tested later
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"foobar\" with | 'f(?<slice>o*)(?<x>b)ar' -> slice ++ x | _ -> \"???\"")()),
            "oob");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"foobar\" with | 'f(?<slice>o*)(?<x>b)ar' where slice == \"oo\" -> slice ++ x | _ -> \"???\"")()),
            "oob");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", \"bar\") with | ('f(?<slice>o*)', 'b(?<y>a)r') -> slice ++ y | _ -> \"???\"")()),
            "ooa");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", \"bar\") with | ('f(?<size>o*)', 'b(?<slice>a)(?<element>r)') -> size ++ slice ++ element | _ -> \"???\"")()),
            "ooar");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", \"bar\") with | ('f(?<openArrayView>o*)', 'b.r') -> openArrayView | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", (|1=[1,2]|::()+[int])) with | ('f(?<element>o*)', |1=[a,b]|) -> element | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", (|1=[1,2]|::()+[int])) with | ('f(?<size>o*)', |1=[a,b]|) -> size | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", (|1=\"ab\"|::()+[char])) with | ('f(?<packCArrLong>o*)', |1=\"ab\"|) -> packCArrLong | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match [(\"foo\", \"bar\")] with | [('f(?<slice>o*)', 'b(?<x>a)r')] -> slice ++ x | _ -> \"???\"")()),
            "ooa");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"foobar\" with | 'f(?<slice>o*)(?<x>b)ar' -> (match x with | \"b\" -> slice | _ -> \"in\") | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"foobar\" with | 'f(?<convert>o*)bar' -> [convert][0] | _ -> \"???\"")()),
            "oo");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "either('f(?<slice>o*)(?<x>b)ar'(\"foobar\"),\"\",\\r.r.slice ++ r.x)")()),
            "oob");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "concat([slice ++ x | 'f(?<slice>o*)(?<x>b)ar' <- [\"foobar\", \"nope\", \"fbar\"]])")()),
            "oobb");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "concat([slice ++ size | 'f(?<slice>o*)(?<y>b)ar' <- [\"foobar\", \"nope\", \"fbar\"], slice != \"\" | 'o(?<size>.*)' <- [slice], size != \"zz\"])")()),
            "ooo");

  // rows that capture the same name with different regexes each read their own capture, in the
  // result and in the guard, where a string matches both regexes
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"ab\", 1) with | ('(?<x>a)b', 1) -> x | ('(?<x>ab)', _) -> x ++ \"!\" | _ -> \"???\"")()),
            "a");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"ab\", 2) with | ('(?<x>a)b', 1) -> x | ('(?<x>ab)', _) -> x ++ \"!\" | _ -> \"???\"")()),
            "ab!");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"ab\", 1) with | ('(?<slice>a)b', 1) -> slice | ('(?<slice>ab)', _) -> slice ++ \"!\" | _ -> \"???\"")()),
            "a");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"ab\" with | '(?<x>a)b' where x == \"a\" -> \"g:\" ++ x | '(?<x>ab)' -> x | _ -> \"???\"")()),
            "g:a");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match \"ab\" with | '(?<x>a)b' where x == \"ab\" -> \"g:\" ++ x | '(?<x>ab)' -> x | _ -> \"???\"")()),
            "ab");
  // ... and rows that write the same regex still share what it captures
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"ab\", 2) with | ('(?<x>a)b', 1) -> x | ('(?<x>a)b', _) -> x ++ \"!\" | _ -> \"???\"")()),
            "a!");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", \"bar\") with | ('f(?<v>o*)', 'b(?<v>a)r') -> v | _ -> \"???\"")()),
            "a");
  // ... and a capture is in scope only in the rows of its own regex
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "let x = \"outer\" in match (\"fo\", 2) with | ('f(?<x>o*)', 1) -> x | _ -> x")()),
            "outer");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "let x = \"outer\" in match (\"fo\", 1) with | ('f(?<x>o*)', 1) -> x | _ -> x")()),
            "o");

  // where a variable and a capture group of one pattern have the same name, the name is the
  // variable's: in the row of a match, and in a comprehension (its result, its condition, and
  // the selections after it)
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"p\", \"a\") with | (x, '(?<x>a)') -> x | _ -> \"???\"")()),
            "p");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"a\", \"p\") with | ('(?<x>a)', x) where x == \"p\" -> x | _ -> \"???\"")()),
            "p");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "concat([x | (x, '(?<x>a)') <- [(\"p\",\"a\")]])")()),
            "p");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "concat([x | ('(?<x>a)', x) <- [(\"a\",\"p\")]])")()),
            "p");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "concat([x | (x, '(?<x>a)') <- [(\"p\",\"a\")], x == \"p\"])")()),
            "p");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "concat([y | (x, '(?<x>a)') <- [(\"p\",\"a\")] | y <- [x], x == \"p\"])")()),
            "p");
  {
    // ... and where the selection's pattern is large enough to be compiled a second time, over
    // what follows it (more than a hundred states in a row)
    std::string fields, values;
    for (size_t i = 0; i < 101; ++i) {
      fields += "|1=v" + std::to_string(i) + "|, ";
      values += "(|1=" + std::to_string(i) + "|::()+int), ";
    }
    EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                  "concat([x ++ y | (" + fields + "x, '(?<x>a)') <- [(" + values + "\"p\", \"a\")] | y <- [x], x == \"p\"])")()),
              "pp");
    EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                  "concat([slice ++ size | (" + fields + "'f(?<slice>o*)(?<size>b)ar') <- [(" + values + "\"foobar\")]])")()),
              "oob");
  }

  // a name that two capture groups of one row bind is the group of the later pattern, in the
  // order of the row's patterns (fields of a record in the order of their names) -- as it is for
  // a variable that two patterns of a row bind, and whichever column happens to be tested first
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"p\", \"q\") with | (x, x) -> x")()),
            "q");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match {b=\"p\", a=\"q\"} with | {b=x, a=x} -> x")()),
            "p");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", \"bar\") with | ('f(?<v>o*)', 'b(?<v>a)r') -> v | _ -> \"?\"")()),
            "a");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match (\"foo\", \"bar\", 1) with | ('f(?<v>o*)', 'b(?<v>a)r', 1) -> v | ('f(?<w>o*)', _, 2) -> w | _ -> \"?\"")()),
            "a");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                "match {b=\"foo\", a=\"bar\"} with | {b='f(?<v>o*)', a='b(?<v>a)r'} -> v | _ -> \"?\"")()),
            "oo");

  // a capture group named like a function reaches a state that is folded into a function of its
  // own, and a guard or result large enough to be shared, as a group of any other name does
  {
    std::string rows;
    for (size_t i = 0; i < 150; ++i) {
      const std::string n = std::to_string(i);
      rows += "| ('k" + n + ":(?<size>a*)', " + n + ") -> size ++ \"r" + n + "\" ";
    }
    EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                  "concat([(match s with " + rows + "| _ -> \"none\") ++ \";\" | s <- [(\"k3:aa\", 3), (\"k149:a\", 149), (\"k5:\", 6), (\"k77:aaa\", 77)]])")()),
              "aar3;ar149;none;aaar77;");

    std::string guard = "size != \"zz\"", result = "size";
    for (size_t i = 0; i < 70; ++i) {
      guard  += " and size != \"zz\"";
      result += " ++ size";
    }
    EXPECT_EQ(makeStdString(c().compileFn<const array<char> *()>(
                  "match (\"ab\", 1) with | ('(?<size>a)b', 1) where " + guard + " -> size | ('(?<size>a)b', _) where " + guard + " -> size ++ \"2\" | ('(?<size>ab)', _) where " + guard + " -> size ++ \"3\" | _ -> \"none\"")()),
              "a");
    EXPECT_EQ(c().compileFn<long()>(
                  "length(match (\"ab\", 2, 3) with | ('(?<size>a)b', 1, _) -> " + result + " | ('(?<size>a)b', _, 3) -> \"2\" ++ " + result + " | (_, 2, _) -> \"x\" | _ -> \"none\")")(),
              72L);
  }
}

TEST(Matching, Support) {
  // we now have some support functions that could be used when compiling
  // pattern match expressions and we need to make sure they're correct
  EXPECT_EQ(c().compileFn<long()>("bsearch([1,3],id,2)")(), 2);
  EXPECT_EQ(c().compileFn<long()>("bsearch([9,10],id,2)")(), 2);
  EXPECT_EQ(c().compileFn<long()>("bsearch([1,2,3,4],id,3)")(), 2);
}

TEST(Matching, Tests) {
  EXPECT_TRUE(c().compileFn<bool()>("\"8675309\" matches '[0-9]+'")());
  EXPECT_TRUE(c().compileFn<bool()>("(1,2) matches (1,2)")());

  // make sure that tests with inaccessible names are rejected
  EXPECT_EXCEPTION(c().compileFn<bool()>("\"JIMMY\" matches JIMMY")());
  EXPECT_EXCEPTION(
      c().compileFn<bool()>("[{x=just(\"JIMMY\")}] matches [{x=|1=JIMMY|}]")());

  // make sure that tests with inaccessible _ names are allowed
  EXPECT_TRUE(c().compileFn<bool()>("\"JIMMY\" matches _")());
  EXPECT_TRUE(
      c().compileFn<bool()>("[{x=just(\"JIMMY\")}] matches [{x=|1=_|}]")());
}

TEST(Matching, Functions) {
  // support irrefutable pattern matches in function heads
  EXPECT_EQ(c().compileFn<int()>("(\\(a,b) (c,d).a+b+c+d)((1, 2), (3, 4))")(),
            10);
  EXPECT_EQ(c().compileFn<int()>(
                "(\\{bob=a, frank=b} {chicken=c, jimmy=d}.a+b+c+d)({frank=1, "
                "bob=2}, {jimmy=3, chicken=4})")(),
            10);

  // support refutable pattern matches in function heads
  EXPECT_TRUE(c().compileFn<bool()>("(\\[1,2,x].x+7)([1,2,3]) === |1=10|")());
  EXPECT_TRUE(c().compileFn<bool()>("(\\|1=x|.x+7)(just(3)) === |1=10|")());
}

TEST(Matching, Monadic) {
  // support irrefutable matching in monadic 'do' sequences
  EXPECT_EQ(
      c().compileFn<int()>("do { {x=x, y=y} = {x=1+2, y=3+4}; return x+y }")(),
      10);
}

TEST(Matching, matchFromStringToBoolIsBool) {
  EXPECT_TRUE(c().compileFn<bool()>("match \"1\" \"2\" \"3\" \"4\" with\n"
                                    "| \"1\" \"2\" \"3\" \"4\" -> true\n"
                                    "| \"1\" \"2\" \"3\" _     -> true\n"
                                    "| \"1\" \"2\" _ _         -> true\n"
                                    "| \"1\" _ _ _             -> true\n"
                                    "| _ _ _ _                 -> false"));
}

TEST(Matching, matchFromIntToBoolIsBool) {
  EXPECT_TRUE(c().compileFn<bool()>("match 1 2 3 4 with\n"
                                    "| 1 2 3 4 -> true\n"
                                    "| 1 2 3 _ -> true\n"
                                    "| 1 2 _ _ -> true\n"
                                    "| 1 _ _ _ -> true\n"
                                    "| _ _ _ _ -> false"));
}

TEST(Matching, matchFromStringToIntIsCorrect) {
  int r = c().compileFn<int()>("match \"1\" \"2\" \"3\" \"4\" with\n"
                               "| \"1\" \"2\" \"3\" \"4\" -> 86\n"
                               "| \"1\" \"2\" \"3\" _     -> 75\n"
                               "| \"1\" \"2\" _ _         -> 30\n"
                               "| \"1\" _ _ _             -> 9\n"
                               "| _ _ _ _                 -> 0")();
  EXPECT_EQ(uint32_t(86), *reinterpret_cast<uint32_t *>(&r));
  EXPECT_TRUE(r);
}

TEST(Matching, largeRegexDFAFinishesReasonablyQuickly) {
  auto t0 = tick();
  c().compileFn<void()>("match \"a\" with\n"
                        "| '.*MOGUSJGTCA' where false -> ()\n"
                        "| '.+' where false -> ()\n"
                        "| '..........' where false -> ()\n"
                        "| '..AP.+' where false -> ()\n"
                        "| '..GU.+' where false -> ()\n"
                        "| '.?%.+' where false -> ()\n"
                        "| '.?%..AP.+' where false -> ()\n"
                        "| '.?%..GU.+' where false -> ()\n"
                        "| '.?%ME.+' where false -> ()\n"
                        "| '.?&.+' where false -> ()\n"
                        "| '.?&..AP.+' where false -> ()\n"
                        "| '.?&..GU.+' where false -> ()\n"
                        "| '.?&ME.+' where false -> ()\n"
                        "| '.?[%&].+' where false -> ()\n"
                        "| '.?[%&].+1==.?[%&].+' where false -> ()\n"
                        "| '05DVAAAB9' where false -> ()\n"
                        "| 'IMEAT_AXXBCD_ZM_ABCDEF' where false -> ()\n"
                        "| 'IMEAT_AXX_UVW_ABCDEF' where false -> ()\n"
                        "| 'IMEAT_AXXDCB_DE_ABCDEF' where false -> ()\n"
                        "| 'IMEAT_JWEWQP_DE_ABCDEF' where false -> ()\n"
                        "| _ -> ()\n")();

  EXPECT_TRUE(size_t(tick() - t0) < 1UL * 60 * 60 * 1000 * 1000 * 1000);
}

// a regex literal is parsed, translated to an NFA, and walked for its capture
// names by recursive functions, so each term in it is a stack frame several
// times over. these two shapes each ran the stack out where the regex is read
// (OSS-Fuzz 549863810 reported the first as a stack overflow in seqR).
static std::string matchRegex(const std::string &regex) {
  return "match \"x\" with | '" + regex + "' -> 1 | _ -> 0";
}

static std::string repeated(const std::string &unit, size_t n) {
  std::string r;
  r.reserve(unit.size() * n);
  for (size_t i = 0; i < n; ++i) {
    r += unit;
  }
  return r;
}

TEST(Matching, longRegexIsRejected) {
  // recursion in the parser itself: one term deeper for every character read
  EXPECT_EXCEPTION_MSG(c().readExpr(matchRegex(repeated("a", 5000))),
                       std::exception, "regex is too complex to compile");
}

TEST(Matching, determinizationStepsAreBounded) {
  // OSS-Fuzz 554287846: 143 bytes that hold the subset construction's
  // per-state factors (NFA states per set, char ranges, eps-closed successors)
  // high enough that the walk grinds for over a minute before any earlier
  // bound speaks -- the state cap does reject it in the end, but the fuzzer's
  // sixty seconds are long gone by then, and the message is the same. So this
  // test pins when the rejection lands, not just that it lands: the step
  // budget answers in seconds (measured ~2.5s under ASan), and a build
  // without it fails the deadline at ~1.3 minutes.
  const auto t0 = std::chrono::steady_clock::now();
  static const unsigned char repro[] = {
    0x5b, 0x27, 0x2e, 0x29, 0x2b, 0xff, 0x29, 0x03, 0x60, 0x29, 0x2b, 0x29,
    0x35, 0x29, 0x29, 0x03, 0x7e, 0x2b, 0xff, 0x29, 0x03, 0x29, 0x2b, 0xd0,
    0xf6, 0x29, 0x29, 0x64, 0x61, 0x74, 0x61, 0x22, 0x6c, 0x73, 0x65, 0x34,
    0x2e, 0x66, 0x36, 0x34, 0x33, 0x31, 0x2e, 0x37, 0x02, 0xff, 0xff, 0xff,
    0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x29, 0x2b, 0xff, 0x29, 0x03, 0x03,
    0x60, 0x29, 0x2b, 0x29, 0x29, 0x29, 0x03, 0x21, 0x7e, 0x2b, 0xff, 0x29,
    0x03, 0x29, 0x2b, 0x29, 0x29, 0x29, 0x69, 0x64, 0x61, 0x74, 0x61, 0x22,
    0x6c, 0x73, 0x65, 0x34, 0x2e, 0x66, 0x36, 0x34, 0x33, 0x31, 0x2e, 0x37,
    0x02, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x29, 0x2b,
    0xff, 0x29, 0x03, 0x03, 0x60, 0x29, 0x2b, 0x29, 0x29, 0x29, 0x03, 0x21,
    0x7e, 0x2b, 0xff, 0x29, 0x03, 0x29, 0x2b, 0x29, 0x29, 0x29, 0x69, 0x64,
    0x61, 0x74, 0x61, 0x66, 0x5b, 0x6e, 0x29, 0x2b, 0x36, 0xff, 0x27
  };
  EXPECT_EXCEPTION_MSG(c().readExpr(std::string(reinterpret_cast<const char*>(repro), sizeof(repro))),
                       std::exception, "regex is too complex to compile");
  const auto elapsed = std::chrono::duration_cast<std::chrono::seconds>(std::chrono::steady_clock::now() - t0);
  EXPECT_TRUE(elapsed.count() < 20);
}

// The step budget is held to each time a step is charged, not only between
// DFA states. This regex makes just two DFA states, and each of them costs
// about 2.7M steps: 863 NFA states, the 26 char ranges that the single letters
// split [a-z] into, and a successor closure of about 860 states for each of
// the 260 optional terms that can take the next character. The first state
// leaves the count under the budget of 4M and the second takes it to about
// 5.4M. A check made only before each state never saw that total, so the
// regex was accepted; now it is rejected partway through the second state.
// No clock is needed to tell the two apart, and either outcome takes well
// under a second.
TEST(Matching, determinizationStepsAreBoundedWithinOneState) {
  const std::string rx = "((a|b|c|d|e|f|g|h|i|j|k|l|m|n|o|p|q|r|s|t|u|v|w|x|y|z)?" + repeated("[a-z]?", 260) + ")*";
  EXPECT_EXCEPTION_MSG(c().readExpr(matchRegex(rx)),
                       std::exception, "determinization steps");
}

// eps* is kept as a set per NFA state, so a regex whose eps edges chain gives
// every state a closure of the whole chain below it and the closures together
// cost the square of the NFA's size. '+' expands the group it quantifies, so
// five nested ones take 300 of `a?` -- 640 bytes of regex -- to 28,867 NFA
// states closing over 83M states between them, ~4.9GB resident; OSS-Fuzz
// 557561539 reported the shape one '+' shallower as an out-of-memory against
// a 2560MB limit. Nothing else bounds this: the term and expanded-size caps
// bound the regex, not its closures, and the DFA state cap and the
// determinization step budget bound the walk that runs after eps* is built.
//
// The budget on what the closures hold rejects it instead, and both of what
// that costs is pinned here -- the message, and that it arrives before the
// process has grown out of a fuzzer's limit. Rejected, the whole read stays
// within ~120MB of a bare compiler's footprint and answers in a second or
// two; unbudgeted it is gigabytes and most of a minute.
TEST(Matching, epsilonClosureIsBounded) {
  std::string rx = repeated("a?", 300);
  for (size_t i = 0; i < 5; ++i) {
    rx = "(" + rx + ")+";
  }

  // the specific bound, not just "too complex to compile": every other
  // complexity bound on a regex reports with that same phrase, so matching it
  // alone would leave this passing if the closures stopped being what
  // rejected this input -- which is the whole of what it is here to pin
  const auto t0 = std::chrono::steady_clock::now();
  EXPECT_EXCEPTION_MSG(c().readExpr(matchRegex(rx)),
                       std::exception, "epsilon-closure states");
  [[maybe_unused]] const auto elapsed = std::chrono::duration_cast<std::chrono::seconds>(std::chrono::steady_clock::now() - t0);
#if !HOBBES_TEST_SKIP_TIMING_BOUNDS
  EXPECT_TRUE(elapsed.count() < 20);
#endif
}

TEST(Matching, deeplyNestedRegexIsRejected) {
  // the parser returns to its caller at every ')' and so stays shallow here,
  // but the regex it builds nests one level deeper for every 'a' -- the stack
  // runs out later, translating that regex to an NFA
  EXPECT_EXCEPTION_MSG(c().readExpr(matchRegex(repeated("a)", 2500))),
                       std::exception, "regex is too complex to compile");
}

// A capturing group name runs to a closing '>' or '\''. The scan for it used
// to stop just as happily at the end of the regex, and reading resumed one
// character past where that delimiter would have been -- out of the string.
// Nothing downstream rechecks the read position, so the walk did not stop
// there: it ran further out for as many terms as the budget allowed, ~1,000
// bytes past a 3-byte buffer (OSS-Fuzz 4831270021693440, reported by ASan as a
// stack-buffer-overflow in diffRegex, from a 5-byte input).
TEST(Matching, unterminatedCaptureGroupNameIsRejected) {
  EXPECT_EXCEPTION_MSG(c().readExpr("'(?<'"), std::exception,
                       "capturing group name");
  EXPECT_EXCEPTION_MSG(c().readExpr("'(?P<abc'"), std::exception,
                       "capturing group name");
  EXPECT_EXCEPTION_MSG(c().readExpr("'(?'"), std::exception,
                       "capturing group name");

  // the rest are reached through parseRegex rather than through a regex
  // literal: it is public API, and the lexer will not hand it either a body
  // whose group name is quote-delimited (a bare ' closes the literal) or one
  // ending in a lone backslash
  EXPECT_EXCEPTION_MSG(parseRegex("(?'abc"), std::exception,
                       "capturing group name");

  // a trailing escape inside a character class stepped past the end the same
  // way, one function over in readCharset
  EXPECT_EXCEPTION_MSG(parseRegex("[\\"), std::exception,
                       "expecting escape code");

  // named groups and character classes that are properly closed still read
  EXPECT_TRUE(parseRegex("(?<n>a)") != nullptr);
  EXPECT_TRUE(parseRegex("(?'n'a)") != nullptr);
  EXPECT_TRUE(parseRegex("(?P<n>a)") != nullptr);
  EXPECT_TRUE(parseRegex("[a-c\\]]") != nullptr);
}

TEST(Matching, capturedGroupsStillBind) {
  // the delimiter scan is what capture binding runs on, so check it still
  // binds what it captures
  auto f = c().compileFn<long(const std::string &)>(
      "x", "match x with | '(?<pre>a+)b' -> length(pre) | _ -> 0L");
  EXPECT_EQ(f("aaab"), 3L);
  EXPECT_EQ(f("zzz"), 0L);
}

TEST(Matching, regexesUnderTheTermLimitStillCompile) {
  const size_t n = 500;
  auto f = c().compileFn<bool(const std::string &)>(
      "x", "match x with | '" + repeated("a", n) + "' -> true | _ -> false");
  EXPECT_TRUE(f(repeated("a", n)));
  EXPECT_FALSE(f(repeated("a", n - 1)));
}

// The regex a match row is written with is determinized where it is read, and
// determinizing is exponential in the worst case. It doesn't take an exotic
// regex to get there: the 57 characters below determinize to over 50,000 DFA
// states. Reading them is capped rather than attempted (OSS-Fuzz 549752449,
// where this ran past the fuzzer's 60s budget on a 78 byte input).
static const char pathologicalRegex[] =
    "' *...........,.............................../:&l->:d50xd'";

TEST(Matching, pathologicalRegexIsRejected) {
  auto t0 = std::clock();
  EXPECT_EXCEPTION_MSG(c().readExpr(pathologicalRegex), std::exception,
                       "regex is too complex to compile");
  [[maybe_unused]] auto dt = std::clock() - t0;

  // rejection happens on the way to the cap, so this is the cost of building
  // 10,000 DFA states and no more: milliseconds here, seconds if instrumented
#if !HOBBES_TEST_SKIP_TIMING_BOUNDS
  EXPECT_TRUE(dt < 30L * CLOCKS_PER_SEC);
#endif
}

// The cap bounds how many DFA states are built, not how deep the walk that
// builds them goes: a chain of transitions with no repeats is one state per
// step, and the construction used to recurse once per step, so a regex within
// the cap could still be up to 10,000 frames deep. Each frame carried the sets
// of NFA states being visited, and once instrumentation made them larger that
// was more stack than a thread has. This regex is from a local fuzz run of an
// unoptimized UBSan build, where it overflowed the stack in dfaState before
// reaching the cap; the construction is now a worklist, so the depth of the
// walk is heap and the only bound that matters is the cap.
static const char deepChainRegex[] =
    "match \"a \" with | ' *......++...,..............................@./' -> 1 | _ -> 0";

TEST(Matching, deepDFAChainIsRejectedNotOverflowed) {
  EXPECT_EXCEPTION_MSG(c().readExpr(deepChainRegex), std::exception,
                       "regex is too complex to compile");
}

// 'E+' desugars to 'E E*', and the two E's are one shared sub-tree, not two
// copies. So a group quantified and nested k deep parses to a term count linear
// in k, but the tree those terms stand for -- what every pass that walks it
// sees -- has 2^k nodes. The term budget stays well under its limit while
// finding the capture names, the matcher cache key, and the NFA each take
// time exponential in k. OSS-Fuzz 552139281 timed out past the fuzzer's 60s on
// a 970-byte literal of this shape; the fix rejects it on the size of the
// unshared tree, which is the quantity those passes cost.
//
// An unfixed build does not throw on this shape, it disappears into one of the
// exponential walks -- so the test has to hold a deadline over the first of
// them rather than call into the compiler and hang. It cannot hold that
// deadline over readExpr itself: compilation runs under a process-wide lock
// (hlock in cc.C), and a thread abandoned inside it keeps that lock, which
// deadlocks the rest of the suite at its next compile. bindingNames is that
// same first walk without the lock -- it is public, pure, and what the
// original profile showed all the time going to -- so the deadline goes over
// it, a thread abandoned there holds nothing, and the readExpr rejection is
// only attempted once the probe has shown the walk terminates.
static std::string nestedQuantifiedGroups(size_t depth) {
  return std::string(depth, '(') + "a" + repeated(")+", depth);
}

TEST(Matching, nestedQuantifiedGroupsAreRejected) {
  // the walk over the shared tree must be linear in its distinct nodes: on an
  // unfixed build this takes 2^40 visits and the deadline expires
  std::promise<bool> prom;
  auto walked = prom.get_future();
  std::thread th([prom = std::move(prom)]() mutable {
    bindingNames(parseRegex(nestedQuantifiedGroups(40)));
    prom.set_value(true);
  });

  if (walked.wait_for(std::chrono::seconds(30)) != std::future_status::ready) {
    th.detach();
    EXPECT_TRUE(false); // still walking after 30s: shared sub-trees are being re-walked per path
    return;             // and readExpr would hang the same way, so don't try it
  }
  th.join();

  // the walks terminate; the compile itself must reject the regex on the size
  // of its unshared tree, before the capture names, cache key, or NFA is built
  EXPECT_EXCEPTION_MSG(c().readExpr(matchRegex(nestedQuantifiedGroups(40))),
                       std::exception, "regex is too complex to compile");
}

// The bound is on the unshared tree size, not on how many groups are quantified
// or how long the regex is: a flat run of quantified groups shares nothing
// between them, so its tree grows linearly and it compiles as it always has.
// This is what tells the two apart -- the same 40 '+'s that are rejected when
// nested are accepted when they are laid side by side.
TEST(Matching, flatQuantifiedGroupsStillCompile) {
  std::string regex;
  for (size_t i = 0; i < 40; ++i) {
    regex += "(a)+";
  }
  auto f = c().compileFn<bool(const std::string&)>(
      "x", "match x with | '" + regex + "' -> true | _ -> false");
  EXPECT_TRUE(f(repeated("a", 40)));
  EXPECT_FALSE(f(""));
}

TEST(Matching, dfaConstructionDoesNotDependOnStackSize) {
  // the same read on a thread with a 1MB stack: room for the parse and the
  // rejection, not for ten thousand recursive frames. An unfixed build
  // overflows here rather than failing the test.
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr, 1024 * 1024);

  std::string outcome;
  auto body = [](void* p) -> void* {
    std::string* out = static_cast<std::string*>(p);
    try {
      c().readExpr(deepChainRegex);
      *out = "parsed";
    } catch (const std::exception& ex) {
      *out = ex.what();
    }
    return nullptr;
  };
  pthread_t t;
  EXPECT_EQ(pthread_create(&t, &attr, body, &outcome), 0);
  pthread_join(t, nullptr);
  pthread_attr_destroy(&attr);

  EXPECT_TRUE(outcome.find("regex is too complex to compile") != std::string::npos);
}

// The cap is what keeps that regex out, but the DFA behind it also has to be
// cheap to build for anyone who raises the cap to let it through. Merging
// equivalent DFA states used to compare every pair of states against every
// other, which is where all ~20 seconds of the original report went.
TEST(Matching, hugeRegexDFACompilesWithoutQuadraticBlowup) {
  cc lc;
  lc.regexMaxDFAStates(1000000);

  auto t0 = std::clock();
  lc.readExpr(pathologicalRegex);
  [[maybe_unused]] auto dt = std::clock() - t0;

  // ~0.4s unoptimized, ~20s before state merging stopped being quadratic
#if !HOBBES_TEST_SKIP_TIMING_BOUNDS
  EXPECT_TRUE(dt < 10L * CLOCKS_PER_SEC);
#endif
}

// A DFA is turned into a matching function one of two ways: spelled out as an
// expression -- a switch case per state, a range test per transition -- that
// the compiler types and compiles like any other code, or handed to an
// interpreter as a table. The expression form costs compile time in
// proportion to its size, so a regex without capture groups goes to the
// interpreter past regexMaxExprDFASize states, and now also past
// regexMaxExprDFATransitions transitions, since a DFA can be wide as easily
// as it can be long. A regex with capture groups used to have no interpreter
// to fall back on (the function recorded the captures as it went, which a
// table could not), so past either budget it was rejected: OSS-Fuzz 557846266
// is a 709 byte captured regex whose 4,906 states and 38,354 transitions took
// 4-6s to type in an optimized build. Its groups are now found apart from the
// function that matches it (see CaptureProgram in regex.C), so it is
// interpreted like any other, and binds what it captures.
//
// '.*a' followed by n '.'s is the textbook DFA blowup: 2^(n+1) states, each
// with about three byte ranges. A class of every other letter in place of the
// 'a' makes each of those states wide instead: ~63 ranges each.
static std::string dotStarThen(const std::string &cls, size_t dots) {
  return ".*" + cls + repeated(".", dots);
}

static std::string matchCapturedRegexLength(const std::string &regex) {
  return "match x with | '(?<v>" + regex + ")' -> length(v) | _ -> 0L";
}

TEST(Matching, capturedRegexPastTheExpressionStateCapIsInterpreted) {
  // 1,025 states: past regexMaxExprDFASize, well under regexMaxDFAStates.
  // It is interpreted, with a capture as without one.
  const std::string tall = dotStarThen("a", 9);
  auto f = c().compileFn<bool(const std::string &)>(
      "x", "match x with | '" + tall + "' -> true | _ -> false");
  EXPECT_TRUE(f("zzza123456789"));
  EXPECT_FALSE(f("zzzb123456789"));
  EXPECT_FALSE(f("a"));

  auto g = c().compileFn<long(const std::string &)>("x", matchCapturedRegexLength(tall));
  EXPECT_EQ(g("zzza123456789"), 13L);
  EXPECT_EQ(g("zzzb123456789"), 0L);

  // and a group inside it is found where it is
  auto h = c().compileFn<long(const std::string &)>(
      "x", "match x with | '(?<p>.*)a(?<q>" + repeated(".", 9) + ")' -> 100L * length(p) + length(q) | _ -> -1L");
  EXPECT_EQ(h("zzza123456789"), 309L);
  EXPECT_EQ(h("aaaa123456789"), 309L);
  EXPECT_EQ(h("zzzb123456789"), -1L);
}

TEST(Matching, wideDFAIsNotCompiledAsAnExpression) {
  // 257 states -- a quarter of the state cap -- but 63 ranges in each, 16,191
  // transitions in all: past regexMaxExprDFATransitions. It is interpreted,
  // and the interpreter has to get the ranges right, as what finds a capture
  // in it does.
  const std::string wide = dotStarThen("[acegikmoqsuwyACEGIKMOQSUWY13579]", 7);
  auto f = c().compileFn<bool(const std::string &)>(
      "x", "match x with | '" + wide + "' -> true | _ -> false");
  EXPECT_TRUE(f("zzzzzzzzzza1234567"));
  EXPECT_TRUE(f("Q1234567"));
  EXPECT_FALSE(f("zzzzzzzzzzb1234567")); // 'b' is not in the class
  EXPECT_FALSE(f("a123456"));            // one short

  auto g = c().compileFn<long(const std::string &)>(
      "x", "match x with | '.*(?<k>[acegikmoqsuwyACEGIKMOQSUWY13579])(?<q>" + repeated(".", 7) + ")' -> 100L * length(k) + length(q) | _ -> -1L");
  EXPECT_EQ(g("zzzzzzzzzza1234567"), 107L);
  EXPECT_EQ(g("zzzzzzzzzzb1234567"), -1L);
}

TEST(Matching, capturedRegexUnderTheExpressionBudgetsStillBinds) {
  // 129 states and 387 transitions: under both budgets, so it compiles as it
  // always has, capture and all
  auto f = c().compileFn<long(const std::string &)>(
      "x", matchCapturedRegexLength(dotStarThen("a", 6)));
  EXPECT_EQ(f("zza123456"), 9L);
  EXPECT_EQ(f("zzb123456"), 0L);
}

TEST(Matching, expressionBudgetsAreSettings) {
  // both budgets are cc settings, so a caller can move them: lowered under a
  // 129-state, 387-transition regex, each one sends it to the interpreter in
  // turn, where it binds what it binds as an expression. (The regexes differ
  // from one another and from the one the test above compiled because a
  // matcher, once compiled, is reused by regex, ahead of any budget.)
  struct BudgetGuard {
    size_t states      = c().regexMaxExprDFASize();
    size_t transitions = c().regexMaxExprDFATransitions();
    ~BudgetGuard() {
      c().regexMaxExprDFASize(states);
      c().regexMaxExprDFATransitions(transitions);
    }
  } guard;

  c().regexMaxExprDFASize(100);
  auto f = c().compileFn<long(const std::string &)>("x", matchCapturedRegexLength(dotStarThen("b", 6)));
  c().regexMaxExprDFASize(guard.states);

  c().regexMaxExprDFATransitions(300);
  auto g = c().compileFn<long(const std::string &)>("x", matchCapturedRegexLength(dotStarThen("c", 6)));
  c().regexMaxExprDFATransitions(guard.transitions);

  auto h = c().compileFn<long(const std::string &)>("x", matchCapturedRegexLength(dotStarThen("d", 6)));

  EXPECT_EQ(f("zzb123456"), 9L);
  EXPECT_EQ(f("zzc123456"), 0L);
  EXPECT_EQ(g("zzc123456"), 9L);
  EXPECT_EQ(g("zzd123456"), 0L);
  EXPECT_EQ(h("zzd123456"), 9L);
  EXPECT_EQ(h("zzb123456"), 0L);
}

// The function a column's regexes are matched by used to hold an assignment
// for every capture group that begins or ends in a state of its DFA, each a
// 'let' around the rest of the state: 300 empty groups were 4 states, 3
// transitions and 600 nested lets, and forty rows of them 24,000
// (ANT-2026-SEQXAB8P: minutes to type, and then the stack). It holds none
// now -- groups are found by a walk of the regex, from a table -- so these
// shapes cost what their states and transitions do, and bind.
namespace {
// n groups that capture nothing, all at one position: (?<p0>)(?<p1>)...
std::string emptyGroups(const std::string& prefix, size_t n) {
  std::string r;
  for (size_t i = 0; i < n; ++i) {
    r += "(?<" + prefix + str::from(i) + ">)";
  }
  return r;
}

// n groups of one character each, one after another: (?<p0>x)(?<p1>x)...
std::string groupsInARow(const std::string& prefix, size_t n) {
  std::string r;
  for (size_t i = 0; i < n; ++i) {
    r += "(?<" + prefix + str::from(i) + ">x)";
  }
  return r;
}
}

TEST(Matching, manyCaptureGroupsAtOnePositionBind) {
  // 250 empty groups in front of a literal: every one of them begins and
  // ends at 0
  auto f = c().compileFn<long(const std::string &)>(
      "x", "match x with | '" + emptyGroups("pe", 250) + "q2' -> 7L + length(pe0) + length(pe249) | _ -> 0L");
  EXPECT_EQ(f("q2"), 7L);
  EXPECT_EQ(f("q3"), 0L);

  // 90 groups in a row: each is the one character at its own position
  auto g = c().compileFn<bool(const std::string &)>(
      "x", "match x with | '" + groupsInARow("pd", 90) + "' -> pd0 == \"x\" and pd41 == \"x\" and pd89 == \"x\" | _ -> false");
  EXPECT_TRUE(g(repeated("x", 90)));
  EXPECT_FALSE(g(repeated("x", 89)));

  // four rows of 300 empty groups, which share one function
  std::string rows;
  for (size_t r = 0; r < 4; ++r) {
    rows += " | '" + emptyGroups("n" + str::from(r) + "_", 300) + str::from(r) + "' -> " + str::from(r) + "L + length(n" + str::from(r) + "_299)";
  }
  auto h = c().compileFn<long(const std::string &)>("x", "match x with" + rows + " | _ -> 9L");
  EXPECT_EQ(h("0"), 0L);
  EXPECT_EQ(h("3"), 3L);
  EXPECT_EQ(h("4"), 9L);
}

// A capture group's name is copied wherever the group is: into the encoding
// a regex is found by, once for each path to the group. No limit counted the
// name, so under 13 nested '+' 98KB of it was an 811MB key
// (ANT-2026-4B3H57QG). A name counts toward what its regex expands to, a term
// for each 8 characters. (It used to be copied onto every state of the DFA
// that the group could begin or end in as well; the DFA no longer knows of
// groups.)
TEST(Matching, captureGroupNamesAreCounted) {
  const size_t plain = expandedRegexSize(parseRegex("(?<n>a)"));
  EXPECT_EQ(expandedRegexSize(parseRegex("(?<nnnnnnn>a)")), plain);
  EXPECT_EQ(expandedRegexSize(parseRegex("(?<" + repeated("n", 800) + ">a)")), plain + 100);

  // ... once for each path to the group: 8 nested '+' are 256 paths, and 500
  // terms of name on each is more than one regex may expand to
  EXPECT_EXCEPTION_MSG(
      c().readExpr(matchRegex(repeated("(", 8) + "(?<" + repeated("n", 4000) + ">a)" + repeated(")+", 8))),
      std::exception, "expands to more than");

  // '.*(?<m>a)............' is a DFA of 8,193 states, which is interpreted;
  // the group is found from the regex reversed, which is a DFA of 15, and
  // its name is in neither, whatever its length
  const std::string longM = repeated("m", 2000);
  auto g = c().compileFn<long(const std::string &)>(
      "x", "match x with | '.*(?<" + longM + ">a)" + repeated(".", 12) + "' -> 1L + length(" + longM + ") | _ -> 0L");
  EXPECT_EQ(g("zzza123456789012"), 2L);
  EXPECT_EQ(g("zzzb123456789012"), 0L);

  // and so are 24 groups that open together there
  std::string open;
  for (size_t i = 0; i < 24; ++i) {
    open += "(?<o" + str::from(i) + ">";
  }
  auto o = c().compileFn<long(const std::string &)>(
      "x", "match x with | '.*" + open + "a" + repeated(")", 24) + repeated(".", 12) + "' -> length(o0) + length(o23) | _ -> 0L");
  EXPECT_EQ(o("zzza123456789012"), 2L);
  EXPECT_EQ(o("zzzb123456789012"), 0L);

  // a long name where it is not multiplied still binds
  const std::string longName = repeated("v", 300);
  auto f = c().compileFn<long(const std::string &)>(
      "x", "match x with | 'k(?<" + longName + ">b+)' -> length(" + longName + ") | _ -> 0L");
  EXPECT_EQ(f("kbbb"), 3L);
  EXPECT_EQ(f("kc"), 0L);
}

// Where a group begins and ends is a property of the path the match took
// through its regex. The function that matches a column's regexes used to
// record it as it went, in every state of its DFA that a group could begin or
// end in, whichever path the string turned out to be on: 'f(?<os>o*)obar'
// bound "oo" from "foobar", and '(?<p>.*)_(?<m>CDF|SWP)_PS_.*' bound "_SP_"
// from a string with neither in it (#367, #141). A group now binds what it
// would for a matcher that backtracks: each loop takes as much as it can and
// still leave a match, the earlier ones first.
TEST(Matching, captureGroupsBindWhatTheMatchWentThrough) {
  auto cap = [](const std::string& regex, const std::string& groups) {
    return c().compileFn<const array<char>*(const std::string &)>(
        "x", "match x with | '" + regex + "' -> " + groups + " | _ -> \"<none>\"");
  };

  // #367
  EXPECT_EQ(makeStdString(cap("f(?<os>o*)obar", "os")("foobar")), "o");
  EXPECT_EQ(makeStdString(cap("f(?<os>.*)bar", "os")("foobar")), "oo");
  EXPECT_EQ(makeStdString(cap("f(?<os>o*)obar", "os")("fobar")), "");
  EXPECT_EQ(makeStdString(cap("f(?<os>o*)obar", "os")("fbar")), "<none>");

  // #141
  auto m = cap("(?<p>.*)_(?<m>CDF|SWP)_PS_.*", "p ++ \"|\" ++ m");
  EXPECT_EQ(makeStdString(m("foo-_CDF_PS_-bar")), "foo-|CDF");
  EXPECT_EQ(makeStdString(m("a_SWP_PS_b_CDF_PS_c")), "a_SWP_PS_b|CDF");
  EXPECT_EQ(makeStdString(m("_SWP_PS_")), "|SWP");
  EXPECT_EQ(makeStdString(m("foo-_XYZ_PS_-bar")), "<none>");

  // each loop takes all it can and still leave a match, the earlier first
  auto ab = cap("(?<a>x*)(?<b>x*)", "a ++ \"|\" ++ b");
  EXPECT_EQ(makeStdString(ab("xxx")), "xxx|");
  auto abc = cap("(?<a>x*)(?<b>x+)(?<c>x?)", "a ++ \"|\" ++ b ++ \"|\" ++ c");
  EXPECT_EQ(makeStdString(abc("xxx")), "xx|x|");
  EXPECT_EQ(makeStdString(abc("x")), "|x|");

  // the left of an alternative before the right, and a group that the match
  // did not go through is empty
  auto alt = cap("(?<l>ab|a)(?<r>b?c)", "l ++ \"|\" ++ r");
  EXPECT_EQ(makeStdString(alt("abc")), "ab|c");
  auto either = cap("(?<l>x)|(?<r>.*)", "l ++ \"|\" ++ r");
  EXPECT_EQ(makeStdString(either("x")), "x|");
  EXPECT_EQ(makeStdString(either("xyz")), "|xyz");

  // a group in a loop is where the last turn of the loop left it
  auto last = cap("((?<k>[a-z])[0-9]*,)*", "k");
  EXPECT_EQ(makeStdString(last("a1,b22,c,")), "c");
  EXPECT_EQ(makeStdString(last("")), "");

  // groups inside groups
  auto nested = cap("(?<kv>(?<k>[a-z]+)=(?<v>[^;]*));.*", "kv ++ \"|\" ++ k ++ \"|\" ++ v");
  EXPECT_EQ(makeStdString(nested("key=some=value;rest;")), "key=some=value|key|some=value");

  // bytes past 127 are characters like any other
  auto high = cap("(?<h>[^a-z]+)(?<l>.*)", "h ++ \"|\" ++ l");
  EXPECT_EQ(makeStdString(high("\xc3\xa9t\xc3\xa9")), "\xc3\xa9|t\xc3\xa9");

  // a loop that can match nothing does not go around on nothing
  auto empty = cap("(?<e>(a?)*)b", "e");
  EXPECT_EQ(makeStdString(empty("aab")), "aa");
  EXPECT_EQ(makeStdString(empty("b")), "");

  // '?' takes what it can, like the loops
  auto sign = cap("(?<s>-?)(?<d>.*)", "s ++ \"|\" ++ d");
  EXPECT_EQ(makeStdString(sign("-5")), "-|5");
  EXPECT_EQ(makeStdString(sign("5")), "|5");
  auto opt = cap("(?<x>a?)(?<y>a?b)", "x ++ \"|\" ++ y");
  EXPECT_EQ(makeStdString(opt("ab")), "a|b");
  EXPECT_EQ(makeStdString(opt("b")), "|b");
  EXPECT_EQ(makeStdString(cap("(?<x>(|a))(?<y>.*)", "x ++ \"|\" ++ y")("ab")), "|ab");

  // a quantifier written after a named group is part of what the group binds
  EXPECT_EQ(makeStdString(cap("(?<i>a)*b", "i")("aaab")), "aaa");
  EXPECT_EQ(makeStdString(cap("((?<i>a))*b", "i")("aaab")), "a");
}

// The table a regex's groups are found with holds a DFA of the regex
// reversed, which can be large where the regex's own is small: a field of a
// fixed width before a delimiter is a state for each character read forward,
// and read backward a state for each set of places the delimiter might have
// been. Such a regex is not refused for it: past the states and steps a
// column's regexes may spend on those DFAs, a regex's groups are found
// without one, and bind the same.
TEST(Matching, captureGroupsOfARegexWhoseReverseIsLarge) {
  // 2^14 states backward: more than regexMaxDFAStates
  auto f = c().compileFn<const array<char>*(const std::string &)>(
      "x", "match x with | '(?<a>" + repeated(".", 13) + "),(?<b>.*)' -> a ++ \"|\" ++ b | _ -> \"<none>\"");
  EXPECT_EQ(makeStdString(f("0123456789abc,rest,of,it")), "0123456789abc|rest,of,it");
  EXPECT_EQ(makeStdString(f(",,,,,,,,,,,,,,")), ",,,,,,,,,,,,,|");
  EXPECT_EQ(makeStdString(f("0123456789abc,")), "0123456789abc|");
  EXPECT_EQ(makeStdString(f("0123456789ab,rest")), "<none>");

  // 40 character tests are two ints of bits to a set
  const std::string wide = "(?<h>[a-c]*)" + repeated("[0-9]?", 36) + "(?<t>[a-c]+)(?<u>.*)";
  auto w = c().compileFn<const array<char>*(const std::string &)>(
      "x", "match x with | '(?<p>" + repeated(".", 13) + ");" + wide + "' -> p ++ \"|\" ++ h ++ \"|\" ++ t ++ \"|\" ++ u | _ -> \"<none>\"");
  EXPECT_EQ(makeStdString(w("0123456789abc;abc123cab;x")), "0123456789abc|abc|cab|;x");
  EXPECT_EQ(makeStdString(w("0123456789abc;ab")), "0123456789abc|a|b|");
  EXPECT_EQ(makeStdString(w("0123456789abc;123")), "<none>");

  // loops, alternatives, groups in groups and a loop that can match nothing
  auto g = c().compileFn<const array<char>*(const std::string &)>(
      "x", "match x with | '" + repeated(".", 13) + ":(?<kv>(?<k>[a-z]+)=(?<v>(ab|a)?(?<e>(b?)*)));.*' -> kv ++ \"|\" ++ k ++ \"|\" ++ v ++ \"|\" ++ e | _ -> \"<none>\"");
  EXPECT_EQ(makeStdString(g("0123456789abc:key=abb;z")), "key=abb|key|abb|b");
  EXPECT_EQ(makeStdString(g("0123456789abc:key=;")), "key=|key||");
  EXPECT_EQ(makeStdString(g("")), "<none>");
}

// The characters such a regex's groups are found in are copied to an array
// made with newArray, which does not fill it with zeros first: the loop that
// copies them (regexCaptureChars) writes every element before the array is
// returned (lean/HobbesCore/FillCaptureChars.lean). The first expression is
// the one the proof's term is pinned to (lean/DiffTest.lean).
TEST(Matching, captureCharsWriteEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("let cs = \"abc\" in size(regexCaptureChars(cs, 0L, size(cs), newArray(size(cs))))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("let cs = \"abc\" in regexCaptureChars(cs, 0L, size(cs), newArray(size(cs))) == \"abc\"")());
  EXPECT_EQ(c().compileFn<long()>("let cs = \"\" in size(regexCaptureChars(cs, 0L, size(cs), newArray(size(cs))))")(), 0L);

  // and as the compiler writes the call, for a string that is an array
  auto f = c().compileFn<const array<char>*(const array<char>*)>(
      "x", "match x with | '(?<a>" + repeated(".", 13) + "),(?<b>.*)' -> a ++ \"|\" ++ b | _ -> \"<none>\"");
  EXPECT_EQ(makeStdString(f(makeString("0123456789abc,rest,of,it"))), "0123456789abc|rest,of,it");
  EXPECT_EQ(makeStdString(f(makeString("0123456789ab,rest"))), "<none>");
}

// Each row's regex binds its own groups, whichever rows of the column a
// string matches, and for any kind of string.
TEST(Matching, captureGroupsOfEachRowOfAColumn) {
  auto f = c().compileFn<const array<char>*(const array<char>*)>(
      "x",
      "match x with\n"
      "| 'get (?<path>[^ ]+)( .*)?'            -> \"G:\" ++ path\n"
      "| '(?<verb>[a-z]+) (?<path>.*) v(?<n>[0-9]+)' -> verb ++ \":\" ++ path ++ \":\" ++ n\n"
      "| '(?<all>.*)'                           -> \"?:\" ++ all\n"
      "| _                                      -> \"-\"");
  EXPECT_EQ(makeStdString(f(makeString("get /a/b v1"))), "G:/a/b");
  EXPECT_EQ(makeStdString(f(makeString("put /a b v12"))), "put:/a b:12");
  EXPECT_EQ(makeStdString(f(makeString("nothing"))), "?:nothing");
  EXPECT_EQ(makeStdString(f(makeString(""))), "?:");

  // a second column decides between rows that the first both matched
  auto g = c().compileFn<const array<char>*(const array<char>*, int)>(
      "x", "n",
      "match x n with\n"
      "| '(?<a>[a-z]*)(?<d>[0-9]*)' 0 -> a\n"
      "| '(?<a>[a-z0-9]*)(?<z>z*)'  1 -> a ++ \"/\" ++ z\n"
      "| _ _ -> \"-\"");
  EXPECT_EQ(makeStdString(g(makeString("abc12"), 0)), "abc");
  EXPECT_EQ(makeStdString(g(makeString("abc12"), 1)), "abc12/");
  EXPECT_EQ(makeStdString(g(makeString("abc12"), 2)), "-");
}

// The regexes of a column are matched by one function, but each state that
// tested the column used to encode its rows' regexes again to find them, and
// ask for the function again with every regex of the column encoded once
// more -- (states) x (what the column's regexes expand to), which was 68
// seconds for 4KB of text (ANT-2026-G97OGA1H). A regex is encoded once and
// found by address after that, a string that the column matches as a regex
// is translated once, and the function is made once for the match.
TEST(Matching, regexColumnIsEncodedAndCompiledOnceForAMatch) {
  LexicalAnnotation la = LexicalAnnotation::null();
  const auto any = [&la]() { return PatternPtr(new MatchAny("_", la)); };
  const auto lit = [&la](int i) { return PatternPtr(new MatchLiteral(PrimitivePtr(new Int(i, la)), la)); };
  const auto rgx = [&la](const std::string& x) { return PatternPtr(new MatchRegex(x, la)); };

  // | 0 /e(?<u>a+)/ -> 0 | 0 "str" -> 1 | 1 /f(?<v>b+)/ -> 2 | 1 "str" -> 3 | 2 /e(?<u>a+)/ -> 4 | _ _ -> 5
  PatternRows rows;
  rows.push_back(PatternRow(list(lit(0), rgx("e(?<u>a+)")), constant(0, la)));
  rows.push_back(PatternRow(list(lit(0), PatternPtr(mkpatarray("str", la))), constant(1, la)));
  rows.push_back(PatternRow(list(lit(1), rgx("f(?<v>b+)")), constant(2, la)));
  rows.push_back(PatternRow(list(lit(1), PatternPtr(mkpatarray("str", la))), constant(3, la)));
  rows.push_back(PatternRow(list(lit(2), rgx("e(?<u>a+)")), constant(4, la)));
  rows.push_back(PatternRow(list(any(), any()), constant(5, la)));

  // (the names that compileMatch would have given the columns)
  for (auto& row : rows) {
    row.patterns[0]->name("x0");
    row.patterns[1]->name("x1");
  }

  MDFA dfa;
  dfa.c         = &c();
  dfa.inPrimSel = false;
  makeDFA(&dfa, rows, la);

  // three regexes in the column (the last row's is the first row's written
  // again, and the two strings are one), each of the five patterns placed
  // once however many states test it, and each string translated once
  const ColumnRegexes& column = dfa.columnRegexes["x1"];
  EXPECT_EQ(column.regexes.size(), size_t(3));
  EXPECT_EQ(column.held.size(), size_t(5));
  EXPECT_EQ(dfa.arrayRegexes.size(), size_t(2));
  EXPECT_TRUE(column.fn != nullptr);

  // the column is tested in a state for each value of the first column, and
  // all of them hold what the one call for the column's function returned
  size_t tests = 0;
  std::set<std::string> matchers;
  for (const auto& state : dfa.states) {
    if (state->case_id() == LoadVars::type_case_id) {
      for (const auto& d : static_cast<const LoadVars*>(state.get())->defs()) {
        if (d.first == "x1.rgxcheck") {
          ++tests;
          if (const App* call = is<App>(d.second)) {
            if (const Var* fn = is<Var>(call->fn())) {
              matchers.insert(fn->value());
            }
          }
        }
      }
    }
  }
  EXPECT_EQ(tests, size_t(3));
  EXPECT_EQ(matchers.size(), size_t(1));
  EXPECT_TRUE(column.fn != nullptr && matchers.count(column.fn->fn.fname) == 1);

  // and each state still selects its own rows and binds its own captures,
  // the string among them
  auto f = c().compileFn<long(int, const std::string &)>(
      "n", "s",
      "match n s with\n"
      "| 0 'e(?<u>a+)' -> length(u)\n"
      "| 0 \"str\"       -> 5L\n"
      "| 1 'f(?<v>b+)' -> 10L + length(v)\n"
      "| 1 \"str\"       -> 15L\n"
      "| 2 'e(?<u>a+)' -> 20L + length(u)\n"
      "| _ _           -> -1L");
  EXPECT_EQ(f(0, "eaa"), 2L);
  EXPECT_EQ(f(0, "str"), 5L);
  EXPECT_EQ(f(1, "fbbb"), 13L);
  EXPECT_EQ(f(1, "str"), 15L);
  EXPECT_EQ(f(2, "ea"), 21L);
  EXPECT_EQ(f(0, "fbbb"), -1L);
  EXPECT_EQ(f(1, "eaa"), -1L);
  EXPECT_EQ(f(2, "str"), -1L);
  EXPECT_EQ(f(0, "st"), -1L);
  EXPECT_EQ(f(3, "str"), -1L);
}

// A regex literal is compiled into a matching function where it is read, and
// a match on the same regexes now reuses the function compiled for them the
// first time rather than defining another. Reuse has to be by the regex
// itself, not by how it prints: 'a|b' (either) and 'a\|b' (three literals)
// print alike but match differently, and must not share a matcher.
// a compiled matcher is a function defined in the compiler under a ".regex."
// name, so counting those in its type environment counts the matchers it holds
// (dumpTypeEnv hides dot-prefixed names, so go to the environment directly)
static size_t regexMatchersDefinedIn(cc &x) {
  size_t n = 0;
  for (const auto &s : x.typeEnv()->boundVariables()) {
    if (s.rfind(".regex.", 0) == 0) {
      ++n;
    }
  }
  return n;
}

TEST(Matching, regexMatchersAreReusedButOnlyForTheSameRegex) {
  // a fresh compiler, so that the count of matchers is this test's to reason about
  cc lc;
  const size_t before = regexMatchersDefinedIn(lc);

  auto either1 = lc.compileFn<int(const std::string &)>(
      "s", "match s with | 'a|b' -> 1 | _ -> 0");
  EXPECT_EQ(regexMatchersDefinedIn(lc), before + 1);

  // the same regex again: no new matcher
  auto either2 = lc.compileFn<int(const std::string &)>(
      "s", "match s with | 'a|b' -> 2 | _ -> 0");
  EXPECT_EQ(regexMatchersDefinedIn(lc), before + 1);

  // a regex that merely prints the same: a new one
  auto literal = lc.compileFn<int(const std::string &)>(
      "s", "match s with | 'a\\|b' -> 3 | _ -> 0");
  EXPECT_EQ(regexMatchersDefinedIn(lc), before + 2);

  EXPECT_EQ(either1("a"), 1);
  EXPECT_EQ(either1("b"), 1);
  EXPECT_EQ(either1("a|b"), 0);
  EXPECT_EQ(either2("a"), 2);
  EXPECT_EQ(either2("a|b"), 0);
  EXPECT_EQ(literal("a|b"), 3);
  EXPECT_EQ(literal("a"), 0);

  // and captured groups still bind in a reused matcher
  auto cap1 = c().compileFn<long(const std::string &)>(
      "x", "match x with | '(?<pre>a+)b' -> length(pre) | _ -> 0L");
  auto cap2 = c().compileFn<long(const std::string &)>(
      "x", "match x with | '(?<pre>a+)b' -> length(pre) * 10L | _ -> 0L");
  EXPECT_EQ(cap1("aaab"), 3L);
  EXPECT_EQ(cap2("aaab"), 30L);
}

// A regex column is matched by one function for the whole column, whatever
// subset of its regexes the DFA state that tests it holds. Splitting on the
// first column here leaves three states that test the second, each with a
// different subset of its regexes (the last of them tests one alone), and a
// naive translation compiles a matcher for each. The rows with the same regex
// in the second column count once, and each state must still select only
// its own rows and bind only its own captures.
TEST(Matching, regexColumnSharesOneMatcher) {
  cc lc;
  const size_t before = regexMatchersDefinedIn(lc);

  auto f = lc.compileFn<long(int, const std::string &)>(
      "n", "s",
      "match n s with\n"
      "| 1 '(?<x>a+)b'   -> length(x)\n"
      "| 1 'c(?<y>d*)'   -> 10L + length(y)\n"
      "| 2 '(?<x>a+)b'   -> 100L + length(x)\n"
      "| 2 'e(?<z>f+)'   -> 1000L + length(z)\n"
      "| _ 'e(?<z>f+)'   -> 10000L + length(z)\n"
      "| _ _             -> -1L");
  EXPECT_EQ(regexMatchersDefinedIn(lc), before + 1);

  EXPECT_EQ(f(1, "aaab"), 3L);
  EXPECT_EQ(f(1, "cdd"), 12L);
  EXPECT_EQ(f(1, "eff"), 10002L); // row 5, not row 4: n is 1
  EXPECT_EQ(f(2, "aab"), 102L);
  EXPECT_EQ(f(2, "ef"), 1001L);
  EXPECT_EQ(f(2, "cdd"), -1L);    // row 2 is not among the rows n=2 selects
  EXPECT_EQ(f(3, "efff"), 10003L);
  EXPECT_EQ(f(3, "aaab"), -1L);
  EXPECT_EQ(f(1, "zz"), -1L);
}

TEST(Matching, noRaceInterpMatch) {
  c().alwaysLowerPrimMatchTables(true);
  c().buildInterpretedMatches(true);
  auto f = c().compileFn<int(const std::string &)>("x", "match x with\n"
                                                        "| \"foo\" -> 0\n"
                                                        "| \"bar\" -> 1\n"
                                                        "| _       -> 2");
  std::atomic_size_t wrongMatches{0U};
  std::vector<std::thread> ps;
  for (size_t p = 0; p < 10; ++p) {
    ps.emplace_back([&]() {
      auto t0 = tick();
      while (wrongMatches == 0 &&
             size_t(tick() - t0) < 1UL * 1000 * 1000 * 1000) {
        if (f("foo") != 0) {
          ++wrongMatches;
        }
        if (f("bar") != 1) {
          ++wrongMatches;
        }
        hobbes::resetMemoryPool();
      }
    });
  }
  for (auto &p : ps) {
    p.join();
  }
  EXPECT_EQ(wrongMatches.load(), size_t(0));
  c().buildInterpretedMatches(false);
  c().alwaysLowerPrimMatchTables(false);
}

TEST(Matching, interpMatchMultiState) {
  // a multi-column primitive match produces an interpreted DFA with several
  // switch states; the state array used to be under-allocated for more than
  // one state, corrupting the heap while copying state definitions
  struct FlagGuard {
    ~FlagGuard() {
      c().alwaysLowerPrimMatchTables(false);
      c().buildInterpretedMatches(false);
    }
  } flagGuard;
  c().alwaysLowerPrimMatchTables(true);
  c().buildInterpretedMatches(true);
  auto f = c().compileFn<int(long, long)>("x", "y",
                                          "match x y with\n"
                                          "| 1L 10L -> 1\n"
                                          "| 2L 20L -> 2\n"
                                          "| 3L 30L -> 3\n"
                                          "| 4L 40L -> 4\n"
                                          "| _  _   -> 0");
  EXPECT_EQ(f(1, 10), 1);
  EXPECT_EQ(f(2, 20), 2);
  EXPECT_EQ(f(3, 30), 3);
  EXPECT_EQ(f(4, 40), 4);
  EXPECT_EQ(f(1, 20), 0);
  EXPECT_EQ(f(9, 99), 0);
}

TEST(Matching, isPrimSelectionWithVariant) {
  std::ostringstream rows;
  rows << "(\\a b.match a b with\n";
  rows << "| |Close| _ -> 1\n";
  for (size_t i = 0; i < 499; ++i) {
    rows << "| _ " << i << " -> " << i+2 << "\n";
  }
  rows << "| _ _ -> -1\n";
  rows << ")(|Open|::|Open, Close|, 9)";
  auto f = c().compileFn<int()>(rows.str());
  EXPECT_EQ(f(), 11);
}


// Splitting a match table on a column hands every match-any row to every
// branch that did not name it, so a table can come out of a split barely
// smaller than it went in -- and each state that results holds a copy of its
// table, memoised under the whole table as its key. Where the rows leave
// nothing to share, the construction is a chain: one state and one nearly
// full table per row. OSS-Fuzz 557561539 is 90KB of one row shape repeated
// ~7,500 times, and it reached 4,000 states and 75M table cells on the way to
// running the process out of memory at 2560MB.
//
// The table here is the same shape at a size that fits a test: wildcards
// scattered across three columns so that splitting any one of them keeps
// almost every row. Both the cell budget and the depth budget stop the
// reported input -- whichever is reached first -- so this pins the rejection
// rather than which bound reports it, and pins that the memory it takes to
// get there stays bounded: ~350MB over a bare compiler here, against the
// gigabytes an unbudgeted build spends before it is stopped by anything.
TEST(Matching, matchTableSizeIsBounded) {
  const size_t nrows = 800;

  std::ostringstream m;
  m << "(\\x0 x1 x2.match x0 x1 x2 with";
  for (size_t r = 0; r < nrows; ++r) {
    m << " |";
    for (size_t c = 0; c < 3; ++c) {
      m << " " << (c == (r % 3) ? str::from(r + 1) : std::string("_"));
    }
    m << " -> " << r;
  }
  m << " | _ _ _ -> 0)";

  EXPECT_EXCEPTION_MSG(c().readExpr(m.str()),
                       std::exception, "match expression is too complex to compile");
}

// Guards against compile-time blowup on large match tables (many rows, a
// dozen or more columns, wildcards scattered throughout, regex patterns in
// the string columns). Before class constraints were eliminated in batches
// (one expression rewrite per batch instead of one per constraint), this
// table took ~2.6 minutes to compile on Apple M-series hardware, then ~20
// seconds; compiling one regex function per column rather than per DFA state,
// and bounding inlined states per function rather than per match, then cut
// it by a further 3x (49s to 16s on a release build of an x86 Linux box). The
// regex columns disqualify the table from the isPrimSelection fast path, so
// alwaysLowerPrimMatchTables does not affect this test. The table is
// generated from a fixed-seed LCG so it is deterministic across runs and
// platforms.
TEST(Matching, largeMatchTableCompileTime) {
  const size_t nrows = 70;
  const size_t ncols = 12;

  // fixed-seed LCG; draw from the high bits since the low bits of an LCG are
  // periodic, which would place wildcards in a regular (cheap to compile)
  // pattern rather than scattering them like a production rule table
  uint32_t seed = 42;
  auto rnd = [&seed]() {
    seed = static_cast<uint32_t>((1103515245ULL * seed + 12345) & 0x7fffffffULL);
    return seed >> 16;
  };

  std::ostringstream m;
  m << "(\\";
  for (size_t c = 0; c < ncols; ++c) {
    m << (c ? " " : "") << "x" << c;
  }
  m << ".match";
  for (size_t c = 0; c < ncols; ++c) {
    m << " x" << c;
  }
  m << " with\n";

  // even columns are ints matched by literals, odd columns are strings
  // matched by regexes; the scrutinees (99 and "zz") can't match any
  // generated literal or regex, so a row can only match if every one of
  // its cells is a wildcard
  int expected = -1;
  for (size_t r = 0; r < nrows; ++r) {
    m << "|";
    bool allWild = true;
    for (size_t c = 0; c < ncols; ++c) {
      if (rnd() % 10 < 3) {
        m << " _";
      } else if (c % 2 == 0) {
        m << " " << (rnd() % 50);
        allWild = false;
      } else {
        m << " 's" << (rnd() % 50) << ".*'";
        allWild = false;
      }
    }
    m << " -> " << r << "\n";
    if (allWild && expected == -1) {
      expected = static_cast<int>(r);
    }
  }
  m << "|";
  for (size_t c = 0; c < ncols; ++c) {
    m << " _";
  }
  m << " -> -1\n)(";
  for (size_t c = 0; c < ncols; ++c) {
    m << (c ? ", " : "") << (c % 2 == 0 ? "99" : "\"zz\"");
  }
  m << ")";

  // measure process CPU time (std::clock) rather than wall clock so that
  // contended or throttled CI hosts don't turn scheduler delays into
  // spurious failures
  auto t0 = std::clock();
  auto f = c().compileFn<int()>(m.str());
  [[maybe_unused]] auto dt = std::clock() - t0;

  EXPECT_EQ(f(), expected);

  // ~16s of CPU on a release build, ~40s on an ASan/UBSan build (from ~49s
  // and ~1.8 minutes before regex columns shared one function); the
  // regression this guards (one full expression rewrite per class constraint)
  // is a ~7x slowdown on top of that, so a 10 minute bound separates cleanly
  // on both
#if !HOBBES_TEST_SKIP_TIMING_BOUNDS
  EXPECT_TRUE(dt < 10L * 60 * CLOCKS_PER_SEC);
#endif
}

// A postfix quantifier after a group applies to the whole group. The parser
// used to attach it only to the last alternative inside the parentheses, so
// '(a|b)*' meant 'a|b*' and rejected "ab".
TEST(Matching, quantifiersApplyToTheWholeGroup) {
  EXPECT_EQ(c().compileFn<int()>("match \"ab\"   with | '(a|b)*'   -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"baba\" with | '(a|b)*'   -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"abab\" with | '(ab|cd)+' -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"abcd\" with | '(ab|cd)+' -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"abc\"  with | '(ab|cd)+' -> 0 | _ -> 1")(), 1);
  EXPECT_EQ(c().compileFn<int()>("match \"aaab\" with | '(a|b)*ab' -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"\"     with | '(a|b)?'   -> 0 | _ -> 1")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"ba\"   with | '(a|b)?'   -> 0 | _ -> 1")(), 1);

  // a named group still binds, quantified or not
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("match \"abcd\" with | '(?<x>ab|cd)+' -> x | _ -> \"no\"")()), "abcd");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("match \"cd\" with | '(?<x>ab|cd)' -> x | _ -> \"no\"")()), "cd");
}

// A string literal in a column that also holds regexes is matched as a
// literal, not reinterpreted as a regex.
TEST(Matching, literalsStayLiteralBesideRegexes) {
  auto g = c().compileFn<int(const std::string&)>("s", "match s with | \"a*\" -> 1 | '(b+)' -> 2 | _ -> 0");
  EXPECT_EQ(g("a*"), 1);
  EXPECT_EQ(g("aaa"), 0);
  EXPECT_EQ(g(""), 0);
  EXPECT_EQ(g("bbb"), 2);

  auto h = c().compileFn<int(const std::string&)>("s", "match s with | \".\" -> 1 | \"a|b\" -> 2 | \"(x)\" -> 3 | \"\\\\d\" -> 4 | 'z+' -> 5 | _ -> 0");
  EXPECT_EQ(h("."), 1);
  EXPECT_EQ(h("q"), 0);
  EXPECT_EQ(h("a|b"), 2);
  EXPECT_EQ(h("a"), 0);
  EXPECT_EQ(h("(x)"), 3);
  EXPECT_EQ(h("x"), 0);
  EXPECT_EQ(h("\\d"), 4);
  EXPECT_EQ(h("7"), 0);
  EXPECT_EQ(h("zzz"), 5);
}

// A variant pattern only names one constructor of its type, so its inferred
// type alone let a column mix variants with anything else, and left the
// payloads under one constructor unchecked against each other. Where that
// also kept partial record patterns from being padded, rows of different
// widths were deconstructed together and read out of bounds while the match
// was being read (before anything was compiled or run).
TEST(Matching, variantPatternsAreTypeChecked) {
  // a literal, regex or record beside a variant pattern
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v n.match v n with | 5 1 -> 0 | |A={x=1,y=2}| 2 -> 1 | |A={x=1}| 2 -> 2 | _ _ -> 3"),
                       std::exception, "Cannot match a variant pattern against the type int");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v u.match v u with | 'a.*' 1 -> 1 | |A={a=_,b=1}| 2 -> 2 | |A={a=_}| 2 -> 3 | _ _ -> 4"),
                       std::exception, "Cannot match a variant pattern against the type [char]");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | [9,|A={a=_,b=1}|] -> 1 | [9,|A={a=_}|] -> 2 | _ -> 3"),
                       std::exception, "Cannot match a variant pattern against the type int");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | {a=1} -> 0 | |A=1| -> 1 | _ -> 2"),
                       std::exception, "Cannot match a variant pattern against the type");

  // payloads of one constructor that disagree
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v n.match v n with | |A=5| 1 -> 0 | |A={x=1,y=2}| 2 -> 1 | |A={x=1}| 2 -> 2 | _ _ -> 3"),
                       std::exception, "Cannot unify types");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | |A=1| -> 0 | |A='c'| -> 1 | _ -> 2"),
                       std::exception, "Cannot unify types");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | |A=1| -> 0 | |A=1L| -> 1 | _ -> 2"),
                       std::exception, "Cannot unify types");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | |A={a=1,a=2}| -> 1 | |A={a=3}| -> 2 | _ -> 3"),
                       std::exception, "duplicate field name");

  // the same, where the constructor is itself inside a constructor
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | |A=|B=1|| -> 0 | |A=|B='c'|| -> 1 | _ -> 2"),
                       std::exception, "Cannot unify types");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | [|A=|B=1||, _] -> 0 | [_, |A=|B='c'||] -> 1 | _ -> 2"),
                       std::exception, "Cannot unify types");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | |A=|B=|C={x=1,y=2}||| -> 0 | |A=|B=|C=7||| -> 1 | |A=|B=|C={x=1}||| -> 2 | _ -> 3"),
                       std::exception, "Cannot unify types");
  EXPECT_EXCEPTION_MSG(c().readExpr("\\v.match v with | |A=|A=1|| -> 0 | |A=1| -> 1 | _ -> 2"),
                       std::exception, "Cannot match a variant pattern against the type int");

  // constructors of different types, or of the same type at different
  // positions, still don't have to agree
  EXPECT_EQ(c().compileFn<int()>(
              "(\\v w.match v w with | |A={x=5}| _ -> 0 | |A={x=1,y=2}| |A='d'| -> 1 | |A={x=1}| |A='c'| -> 2 | |B=3| |B=4| -> 3 | _ _ -> 4)"
              "(|A={x=1,y=2}|::|A:{x:int,y:int},B:int|, |A='c'|::|A:char,B:int|)")(),
            2);
  EXPECT_EQ(c().compileFn<int()>(
              "(\\v.match v with | |A=|A=2|| -> 0 | |A=|B|| -> 1 | |A=|A=1|| -> 2 | _ -> 3)"
              "(|A=(|A=1|::|A:int,B:()|)|::|A:|A:int,B:()|,B:()|)")(),
            2);
}

// Partial record patterns are padded to the same fields wherever they share a
// position, also where the first pattern in that position is a wildcard or a
// variable: under a variant constructor that used to leave rows of different
// widths (read out of bounds) or of the same width with the fields of one row
// tested against the patterns of another, and anywhere else the match was
// refused as ill-typed.
TEST(Matching, partialRecordsArePaddedAfterWildcards) {
  auto f = c().compileFn<int(int)>("n",
    "match (|A={x=1,y=3}| :: |A:{x:int,y:int},B:int|) n with "
    "| |A=_| 1 -> 10 | |A={x=1,y=2}| 2 -> 11 | |A={x=1}| 2 -> 12 | _ _ -> 13");
  EXPECT_EQ(f(1), 10);
  EXPECT_EQ(f(2), 12);
  EXPECT_EQ(f(3), 13);

  // the same number of fields, but not the same ones
  auto g = c().compileFn<int(int,int)>("a", "b",
    "match (|A={a=a,b=b}| :: |A:{a:int,b:int},B:int|) with "
    "| |A=v| where (v.a == 99) -> 0 | |A={a=1}| -> 1 | |A={b=2}| -> 2 | _ -> 3");
  EXPECT_EQ(g(99, 0), 0);
  EXPECT_EQ(g(1, 7), 1);
  EXPECT_EQ(g(5, 2), 2);
  EXPECT_EQ(g(2, 7), 3);

  // tuple patterns are records, and a short one is padded like any other
  auto h = c().compileFn<int(int)>("n",
    "match (|A=(1,2,n)| :: |A:(int*int*int),B:int|) with "
    "| |A=v| where (v.0 == 9) -> 0 | |A=(1,2,3)| -> 1 | |A=(1,2)| -> 2 | _ -> 3");
  EXPECT_EQ(h(3), 1);
  EXPECT_EQ(h(4), 2);

  EXPECT_EQ(c().compileFn<int()>("match {p={x=1,y=3}} 2 with | {p=_} 1 -> 10 | {p={x=1,y=2}} 2 -> 11 | {p={x=1}} 2 -> 12 | _ _ -> 13")(), 12);
  EXPECT_EQ(
    c().compileFn<int()>(
      "let v = (|A={x=1,y=2}| :: |A:{x:int,y:int},B:int|) in "
      "match [v,v] with | [_, |A={y=3}|] -> 1 | [|A={x=1}|, _] -> 2 | _ -> 3"
    )(),
    2
  );
}

// Patterns handed to compileMatch through the C++ API are not bounded by the
// parser (whose own stack gives out at ~190 levels of nesting), and the match
// compiler walks them by recursion. Nested arrays cost ~1.7KB of stack a
// level on a release build, so ~4,900 of them overflowed an 8MB stack (~311 a
// 512KB one) before anything checked how deep they went: the DFA depth bound
// counted states, and every level was a state the walk had not yet finished
// making. These build such patterns directly.
namespace {
// Pattern's destructor is the default one, so dropping the last reference to
// the outside of a deep pattern destroys the rest by recursion, a frame or
// three per level -- which is the very overflow these tests are here to rule
// out of the walks, come back at scope exit. So every level made below is
// also held here, and let go from the outside in: each is then destroyed
// while its child still has this second reference, and no destructor recurs.
// (Leaving that to ~vector will not do, the order it destroys in is its own
// business.) Nothing else may hold a level for longer than this does.
struct Nesting {
  Patterns levels; // of each pattern made, from the inside out

  Nesting() = default;
  Nesting(const Nesting&) = delete;
  Nesting& operator=(const Nesting&) = delete;
  ~Nesting() {
    while (!this->levels.empty()) {
      this->levels.pop_back();
    }
  }

  PatternPtr hold(const PatternPtr& p) {
    this->levels.push_back(p);
    return p;
  }

  PatternPtr literal() {
    const LexicalAnnotation la = LexicalAnnotation::null();
    return hold(PatternPtr(new MatchLiteral(PrimitivePtr(new Int(1, la)), la)));
  }
  PatternPtr array(const Patterns& ps) {
    return hold(PatternPtr(new MatchArray(ps, LexicalAnnotation::null())));
  }
  PatternPtr record(const Patterns& ps) {
    MatchRecord::Fields fs;
    for (size_t i = 0; i < ps.size(); ++i) {
      fs.push_back(MatchRecord::Field(".f" + str::from(i), ps[i]));
    }
    return hold(PatternPtr(new MatchRecord(fs, LexicalAnnotation::null())));
  }
  PatternPtr variant(const PatternPtr& p) {
    return hold(PatternPtr(new MatchVariant("A", p, LexicalAnnotation::null())));
  }

  // a literal inside depth-1 arrays, records or variants
  PatternPtr nested(char kind, size_t depth) {
    PatternPtr p = literal();
    for (size_t i = 1; i < depth; ++i) {
      if (kind == 'r') {
        p = record(list(p));
      } else if (kind == 'v') {
        p = variant(p);
      } else {
        p = array(list(p));
      }
    }
    return p;
  }
};

// a two-row match over one column per pattern: the patterns, then a fall-through
ExprPtr compileNestedMatch(const Patterns& ps) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  Exprs es;
  Patterns any;
  for (size_t i = 0; i < ps.size(); ++i) {
    es.push_back(var("x" + str::from(i), la));
    any.push_back(PatternPtr(new MatchAny("_", la)));
  }
  return compileMatch(&c(), es, list(PatternRow(ps, constant(1, la)), PatternRow(any, constant(0, la))), la);
}
}

TEST(Matching, patternNestingIsBounded) {
  {
    Nesting n;
    EXPECT_EQ(patternNestingDepth(n.nested('a', 1)), size_t(1));
  }

  for (char kind : {'a', 'r', 'v'}) {
    Nesting n;

    // as deep as the bound allows still compiles
    EXPECT_EQ(patternNestingDepth(n.nested(kind, maxPatternNestingDepth)), maxPatternNestingDepth);
    EXPECT_TRUE(static_cast<bool>(compileNestedMatch(list(n.nested(kind, maxPatternNestingDepth)))));

    EXPECT_EXCEPTION_MSG(compileNestedMatch(list(n.nested(kind, maxPatternNestingDepth + 1))),
                         std::exception, "match pattern is too complex to compile");
    EXPECT_EXCEPTION_MSG(compileNestedMatch(list(n.nested(kind, 5000))),
                         std::exception, "match pattern is too complex to compile");
  }
}

// A pattern built through the C++ API can use one sub-pattern in several
// places, and its depth is the longest path through that sharing. Measuring
// used to read a shared sub-pattern's depth before it had been worked out
// whenever a second parent came off the stack ahead of it, and came up one
// level short each time -- enough, compounded, to walk a pattern of any depth
// past the bound.
TEST(Matching, sharedPatternNestingIsMeasured) {
  Nesting n;

  // the smallest case: [[1], [[1]]] with both [1]s the same pattern
  const PatternPtr one = n.array(list(n.literal()));
  const PatternPtr two = n.array(list(one));
  EXPECT_EQ(patternNestingDepth(n.array(list(one, two))), size_t(4));
  EXPECT_EQ(patternNestingDepth(n.array(list(two, one))), size_t(4));
  EXPECT_EQ(patternNestingDepth(n.record(list(one, n.variant(one)))), size_t(4));

  // the same again at every level, so each adds two levels where one was
  // counted: this is 401 deep and measured 201, inside the bound
  const size_t steps = 200;
  PatternPtr p = n.literal();
  for (size_t i = 0; i < steps; ++i) {
    p = n.array(list(p, n.array(list(p))));
  }
  EXPECT_TRUE(2 * steps + 1 > maxPatternNestingDepth);
  EXPECT_EQ(patternNestingDepth(p), 2 * steps + 1);
  EXPECT_EXCEPTION_MSG(compileNestedMatch(list(p)),
                       std::exception, "match pattern is too complex to compile");
}

// Depths are still memoized, though: each pattern is expanded once however
// many ways there are to reach it. 40 levels that each use the level below
// twice are 41 patterns and 2^40 paths, so this only returns at all if the
// sharing is seen.
TEST(Matching, sharedPatternNestingIsMeasuredOnce) {
  Nesting n;
  const auto t0 = std::chrono::steady_clock::now();

  PatternPtr p = n.literal();
  for (size_t i = 0; i < 40; ++i) {
    p = n.array(list(p, p));
  }
  EXPECT_EQ(patternNestingDepth(p), size_t(41));

  // through a bystander as well, so the level below is found unfinished,
  // pushed again, and then finished through the other path
  PatternPtr q = n.literal();
  for (size_t i = 0; i < 40; ++i) {
    q = n.record(list(q, n.variant(q), q));
  }
  EXPECT_EQ(patternNestingDepth(q), size_t(81));

  // and wide: 1,000 levels of 1,000 uses each, a million edges
  PatternPtr w = n.literal();
  for (size_t i = 0; i < 1000; ++i) {
    w = n.array(Patterns(1000, w));
  }
  EXPECT_EQ(patternNestingDepth(w), size_t(1001));

  [[maybe_unused]] const auto elapsed = std::chrono::duration_cast<std::chrono::seconds>(std::chrono::steady_clock::now() - t0);
#if !HOBBES_TEST_SKIP_TIMING_BOUNDS
  EXPECT_TRUE(elapsed.count() < 30);
#endif
}

// MatchRecord::fields can hand a record itself for a field, directly or
// through something in between. Such a pattern has no depth to measure and no
// walk of it ends, so it is turned away where depth is checked.
TEST(Matching, selfContainingPatternIsRejected) {
  const LexicalAnnotation la = LexicalAnnotation::null();

  // a pattern that contains itself also owns itself, and is never freed: take
  // the fields back out however the test is left
  struct Emptied {
    MatchRecord* r;
    explicit Emptied(MatchRecord* r) : r(r) { }
    Emptied(const Emptied&) = delete;
    Emptied& operator=(const Emptied&) = delete;
    ~Emptied() { this->r->fields(MatchRecord::Fields()); }
  };

  auto* direct = new MatchRecord(MatchRecord::Fields(), la);
  const PatternPtr dp(direct);
  const Emptied de(direct);
  direct->fields(list(MatchRecord::Field(".f0", PatternPtr(new MatchAny("_", la))), MatchRecord::Field(".f1", dp)));

  EXPECT_EXCEPTION_MSG(patternNestingDepth(dp), std::runtime_error, "match pattern contains itself");
  EXPECT_EXCEPTION_MSG(compileNestedMatch(list(dp)), std::exception, "match pattern contains itself");

  auto* outer = new MatchRecord(MatchRecord::Fields(), la);
  const PatternPtr op(outer);
  const Emptied oe(outer);
  const PatternPtr inner(new MatchArray(list(PatternPtr(new MatchVariant("A", op, la))), la));
  outer->fields(list(MatchRecord::Field(".f0", inner), MatchRecord::Field(".f1", inner)));

  EXPECT_EXCEPTION_MSG(patternNestingDepth(op), std::runtime_error, "match pattern contains itself");
  EXPECT_EXCEPTION_MSG(compileNestedMatch(list(op)), std::exception, "match pattern contains itself");

  // sharing is not containing: the same array twice over, with the way back cut
  outer->fields(list(MatchRecord::Field(".f0", inner)));
  const PatternPtr twice(new MatchArray(list(inner, inner), la));
  outer->fields(MatchRecord::Fields());
  EXPECT_EQ(patternNestingDepth(twice), size_t(4));
}

// A nested pattern costs one DFA state per level and one table cell for each,
// so rows of them reach a depth the cell budget does not stop: 300 columns of
// records nested 5 deep are a chain of ~1,800 states from a few hundred
// thousand cells. A state took ~760 bytes of stack on a release build, so the
// bound of 10,000 states this replaced sat past an 8MB stack (~11,000) and
// well past 4MB (~5,500).
TEST(Matching, matchDFADepthIsBounded) {
  Nesting n;
  Patterns ps;
  for (size_t i = 0; i < 300; ++i) {
    ps.push_back(n.nested('r', 5));
  }
  EXPECT_EXCEPTION_MSG(compileNestedMatch(ps),
                       std::exception, "match expression is too complex to compile (nests more than");
}

// Source text reaches that depth as well, with one row that tests many things:
// this is `match t with | ((1, _), (1, _), ...) -> 1 | _ -> 0`, which is one
// state to open the tuple, two for each pair (open it, compare the literal)
// and one for the row's result. 499 pairs are 1,000 states and 500 are 1,002.
// The comment on maxMatchDFADepth in dfa.C quotes this boundary.
TEST(Matching, matchDFADepthBoundaryFromOneRow) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  const auto tupleOfPairs = [&la](Nesting& n, size_t pairs) {
    Patterns ps;
    for (size_t i = 0; i < pairs; ++i) {
      ps.push_back(n.record(list(n.literal(), PatternPtr(new MatchAny("_", la)))));
    }
    return n.record(ps);
  };

  Nesting n;
  EXPECT_TRUE(static_cast<bool>(compileNestedMatch(list(tupleOfPairs(n, 499)))));
  EXPECT_EXCEPTION_MSG(compileNestedMatch(list(tupleOfPairs(n, 500))),
                       std::exception, "match expression is too complex to compile (nests more than 1000 states deep");
}

// refutable and accessibleBindingNames run from grammar actions before
// compileMatch can bound a pattern, so they walk without recursion; they still
// have to give the answers they did.
TEST(Matching, patternQueriesWalkDeepPatterns) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  const size_t depth = 20000;
  Nesting n; // before anything that holds a level, so it lets go last

  PatternPtr irr = n.hold(PatternPtr(new MatchAny("x", la)));
  for (size_t i = 0; i < depth; ++i) {
    irr = n.record(list(PatternPtr(new MatchAny("_", la)), irr));
  }
  EXPECT_FALSE(refutable(irr));
  EXPECT_TRUE(accessibleBindingNames(irr) == str::set({"x"}));

  EXPECT_TRUE(refutable(n.record(list(irr, n.literal()))));

  PatternPtr arr = n.nested('a', depth);
  EXPECT_TRUE(refutable(arr));
  EXPECT_TRUE(accessibleBindingNames(arr).empty());
}

// What a match costs to compile is charged to one count of pattern table
// cells (MatchCost), and the match is refused when that passes
// maxMatchTableCells; the comment on that in dfa.C says what is charged, what
// is not, and where the numbers come from. The tests below take the charge
// apart. Each builds a small table through the C++ API and holds what it was
// charged to an exact count, so that a charge dropped and a charge made twice
// both show; where a refusal is the point, the table is compiled again with
// the count started just short of the limit, which refuses a small table
// exactly as it would a large one without building the large one. Nothing
// here asserts on time or memory.
namespace {
struct CostedMatch {
  LexicalAnnotation la = LexicalAnnotation::null();
  PatternRows rows;

  PatternPtr any() const { return PatternPtr(new MatchAny("_", la)); }
  PatternPtr lit(int i) const { return PatternPtr(new MatchLiteral(PrimitivePtr(new Int(i, la)), la)); }
  Patterns anys(size_t n) const {
    Patterns ps;
    for (size_t i = 0; i < n; ++i) {
      ps.push_back(any());
    }
    return ps;
  }
  PatternPtr array(const Patterns& ps) const { return PatternPtr(new MatchArray(ps, la)); }
  PatternPtr string(const std::string& x) const { return PatternPtr(mkpatarray(x, la)); }
  PatternPtr regex(const std::string& x) const { return PatternPtr(new MatchRegex(x, la)); }
  PatternPtr tuple(const Patterns& ps) const {
    MatchRecord::Fields fs;
    for (size_t i = 0; i < ps.size(); ++i) {
      fs.push_back(MatchRecord::Field(".f" + str::from(i), ps[i]));
    }
    return PatternPtr(new MatchRecord(fs, la));
  }
  PatternPtr field(const std::string& name, const PatternPtr& p) const {
    return PatternPtr(new MatchRecord(list(MatchRecord::Field(name, p)), la));
  }
  PatternPtr variant(const std::string& ctor, const PatternPtr& p) const {
    return PatternPtr(new MatchVariant(ctor, p, la));
  }

  void row(const Patterns& ps, int result) { rows.push_back(PatternRow(ps, constant(result, la))); }
  void guardedRow(const Patterns& ps, int result) { rows.push_back(PatternRow(ps, var("g", la), constant(result, la))); }

  // compile the rows as a match on x0, x1, ... with the count of cells
  // started at `from`, and say where the count ends: that is what the match
  // was charged (past `from`) if it compiles, and what it had been charged
  // when it was turned away if it does not
  bool        compiled = false;
  std::string refusal;

  size_t cells(size_t from = 0) {
    Exprs es;
    for (size_t i = 0; i < rows[0].patterns.size(); ++i) {
      es.push_back(var("x" + str::from(i), la));
    }
    MatchCost cost;
    cost.tableCells = from;
    this->compiled = true;
    this->refusal.clear();
    try {
      compileMatch(&c(), es, rows, la, &cost);
    } catch (std::exception& ex) {
      this->compiled = false;
      this->refusal  = ex.what();
    }
    return cost.tableCells;
  }
};

bool refusedForCells(const CostedMatch& m) {
  return !m.compiled && m.refusal.find("needs more than " + str::from(maxMatchTableCells) + " pattern table cells") != std::string::npos;
}

// Compiling a match pads and names its patterns in place, so a table can be
// compiled once. To compile the same table again -- with the count started
// somewhere else -- the tests make it again, from a function that returns it.
//
// A table that costs `cells` must compile when exactly that much of the budget
// is left and must be refused, for cells, when one cell less is.
template <typename MakeTable>
  bool budgetIsExact(const MakeTable& make, size_t cells) {
    CostedMatch fits = make();
    if (fits.cells(maxMatchTableCells - cells) != maxMatchTableCells || !fits.compiled) {
      return false;
    }
    CostedMatch over = make();
    over.cells(maxMatchTableCells - cells + 1);
    return refusedForCells(over);
  }

std::string times(const std::string& s, size_t n, const std::string& sep = "") {
  std::string r;
  for (size_t i = 0; i < n; ++i) {
    if (i > 0) { r += sep; }
    r += s;
  }
  return r;
}

// | <p> 0 -> 0 | _ 1 -> 1 | ... | _ n -> 1 | _ _ -> 2
// one pattern, beside n rows that match anything in its place
CostedMatch besideAnyRows(const PatternPtr& p, size_t n) {
  CostedMatch m;
  m.row(list(p, m.lit(0)), 0);
  for (size_t i = 1; i <= n; ++i) {
    m.row(list(m.any(), m.lit(static_cast<int>(i))), 1);
  }
  m.row(m.anys(2), 2);
  return m;
}

// | 0 _ -> 0 | _ <p> -> 0 | 1 _ -> 1 | ... | n _ -> n | _ _ -> 0
// one pattern, reached from a state for each of n+1 values of another column
CostedMatch reachedFromStates(const PatternPtr& p, size_t n) {
  CostedMatch m;
  m.row(list(m.lit(0), m.any()), 0);
  m.row(list(m.any(), p), 0);
  for (size_t i = 1; i <= n; ++i) {
    m.row(list(m.lit(static_cast<int>(i)), m.any()), static_cast<int>(i));
  }
  m.row(m.anys(2), 0);
  return m;
}
}

// A column is taken apart into one table for each value it tests, and a row
// that matches anything there goes into every one of them, widened by a
// wildcard for each element when the column holds arrays and for each field
// when it holds records. Those tables used to be built in full and charged
// only afterwards, on entry to the next state and after the columns no row
// tests had been dropped from them -- that is, never, for the wildcards: an
// array pattern of 16,000 wildcards beside 8,000 rows was 128 million cells
// (2GB) from 119KB of text, and was charged for 8,001.
TEST(Matching, matchTablesAreChargedAsTheyAreBuilt) {
  const CostedMatch pm; // (for its pattern makers)

  // | [_, _, _] 0 -> 0 | _ 1 -> 1 | _ 2 -> 1 | _ _ -> 2
  //   16  the table handed in, 4 rows x 2 columns, and the copy the first state keeps
  //   16  the rows of the 3-element branch, each widened to 3 + 1 columns
  //    3  the rows that match any array, for arrays of another length
  //   24  three elements loaded, 8 cells each
  //    7  what the next two states keep of those: one column of 4 rows and of 3
  //   13  the rest: rows with no column left, in the tables built and kept
  //       for each literal after that -- a cell each as a split puts them in
  //       its branches, four to a cell otherwise
  EXPECT_EQ(besideAnyRows(pm.array(pm.anys(3)), 2).cells(), size_t(79));

  // the same with a tuple: no table for another length, and the 4 x 4 table
  // is charged before a row of it is made
  EXPECT_EQ(besideAnyRows(pm.tuple(pm.anys(3)), 2).cells(), size_t(68));

  // and at 200 elements beside 50 rows, where the widened rows (52 x 201) are
  // nearly all of it. The old count for this table was 259.
  EXPECT_EQ(besideAnyRows(pm.array(pm.anys(200)), 50).cells(), size_t(12667));
  EXPECT_EQ(besideAnyRows(pm.tuple(pm.anys(200)), 50).cells(), size_t(12440));
  EXPECT_TRUE(budgetIsExact([&pm]() { return besideAnyRows(pm.array(pm.anys(200)), 50); }, 12667));
  EXPECT_TRUE(budgetIsExact([&pm]() { return besideAnyRows(pm.tuple(pm.anys(200)), 50); }, 12440));

  // | 0 -> 0 | 1 -> 0 | ... | _ -> 1 | _ -> 1 | ...
  // each of 50 literals gets a table of its row and the 50 wildcard rows, and
  // none of those rows has a column left: 200 cells for the table handed in
  // and kept, 2,550 for the rows put in the literals' tables (a whole cell
  // each: they are all held at once, before anything is kept), and four to a
  // cell for the 50 of the default table and the 2,600 kept. At a quarter
  // cell for all of them, 3,000 literals and 3,000 wildcard rows were nearly
  // 8 million rows before they were refused.
  // (It is "Unreachable rows" in the end. That is found when the DFA is done.)
  const auto literalsThenWildcards = []() {
    CostedMatch m;
    for (int i = 0; i < 50; ++i) { m.row(list(m.lit(i)), 0); }
    for (int i = 0; i < 50; ++i) { m.row(m.anys(1), 1); }
    return m;
  };
  CostedMatch bm = literalsThenWildcards();
  EXPECT_EQ(bm.cells(), size_t(200 + 2550 + 2650 / 4));
  EXPECT_FALSE(refusedForCells(bm));
  CostedMatch bmOver = literalsThenWildcards();
  bmOver.cells(maxMatchTableCells - 3412 + 1);
  EXPECT_TRUE(refusedForCells(bmOver));

  // a string column is packed to the longest string in it, 8 characters to a
  // column, in every row, with a column for its length, and a load is made
  // for each of those columns
  // | "abcdefghijklmnop" -> 0 | "x" -> 1 | _ -> 2
  const auto strings = []() {
    CostedMatch m;
    m.row(list(m.string("abcdefghijklmnop")), 0);
    m.row(list(m.string("x")), 1);
    m.row(m.anys(1), 2);
    return m;
  };
  EXPECT_EQ(strings().cells(), size_t(126));
  EXPECT_TRUE(budgetIsExact(strings, 126));

  // an array pattern reached from many states is loaded in each of them (250
  // states x 900 elements were 225,000 loads, and 580MB, from 12,000 cells):
  // one more element here is one more load and three more cells of rows in
  // each of 5 states, 55 cells, and 10 in the two states before them
  // (7 of the cells are for the one variable, the array, that is passed to
  //  the state the other six lead to when the match is made an expression:
  //  its parameter, and an argument in each of six calls)
  EXPECT_EQ(reachedFromStates(pm.array(pm.anys(20)), 5).cells(), size_t(1381 + 7));
  EXPECT_EQ(reachedFromStates(pm.array(pm.anys(21)), 5).cells(), size_t(1381 + 7 + 65));
}

// Each value a state loads becomes a 'let' around the rest of the match, so
// a pattern of more elements or fields than an expression may nest levels
// makes a match that is refused once it has been built -- which, for one
// array pattern of 120,000 wildcards, is a match of 120,000 lets, and well
// inside the cell budget. It is refused before the loads are made instead.
TEST(Matching, patternsThatLoadPastTheNestingLimitAreRefusedEarly) {
  const CostedMatch pm;
  const std::string early = "elements or fields is loaded as that many nested levels";

  CostedMatch am = besideAnyRows(pm.array(pm.anys(maxExprNestingDepth + 1)), 1);
  am.cells();
  EXPECT_FALSE(am.compiled);
  EXPECT_TRUE(am.refusal.find(early) != std::string::npos);

  CostedMatch tm = besideAnyRows(pm.tuple(pm.anys(maxExprNestingDepth + 1)), 1);
  EXPECT_EQ(tm.cells(), size_t(12)); // the table handed in and kept, and nothing after
  EXPECT_FALSE(tm.compiled);
  EXPECT_TRUE(tm.refusal.find(early) != std::string::npos);

  // (a string is loaded 8 characters at a time)
  CostedMatch sm;
  sm.row(list(sm.string(times("a", 8 * maxExprNestingDepth))), 0);
  sm.row(sm.anys(1), 1);
  EXPECT_EQ(sm.cells(), size_t(4));
  EXPECT_FALSE(sm.compiled);
  EXPECT_TRUE(sm.refusal.find(early) != std::string::npos);

  // nothing that compiles is turned away by this: a pattern at the limit is
  // let through, and is refused for its nesting as it always was
  CostedMatch lm = besideAnyRows(pm.array(pm.anys(maxExprNestingDepth)), 1);
  lm.cells();
  EXPECT_FALSE(lm.compiled);
  EXPECT_TRUE(lm.refusal.find("Expression nests") != std::string::npos);

  EXPECT_TRUE(besideAnyRows(pm.array(pm.anys(900)), 1).cells() > 0);
}

// The bound above is on what one state loads. States load one after another,
// though, and each lifts to its lets around what the next one lifts to: two
// array patterns of 600 wildcards inside a third, or in two columns, are 1,200
// lets in a row from states that each load 600. A state that several others
// lead to is made a function, and making it one walks it for its free
// variables by recursion -- in the grammar action, before the finished match
// is measured -- through 28,055 levels for 60 such patterns of 999 (120KB of
// text, a quarter of the cell budget). Such a state is now measured before
// it is walked. Only the message is new: the match it is part of nests at
// least as deeply, and was refused for that when it was finished.
TEST(Matching, statesThatLoadPastTheNestingLimitTogetherAreRefusedBeforeTheyAreWalked) {
  const CostedMatch pm;
  const std::string early = "one of its states nests";
  const std::string late  = "Expression nests";

  // | 1 1 _.. -> 1 | _ _ <ps> -> 2 | _ _ _.. -> 3
  // (the table of the last two rows is led to both when the first column is
  //  not 1 and when it is and the second is not, so its state is shared)
  const auto shared = [](const Patterns& ps) {
    CostedMatch m;
    Patterns r0 = list(m.lit(1), m.lit(1)), r1 = m.anys(2), r2 = m.anys(2 + ps.size());
    for (const auto& p : ps) {
      r0.push_back(m.any());
      r1.push_back(p);
    }
    m.row(r0, 1);
    m.row(r1, 2);
    m.row(r2, 3);
    return m;
  };
  // (a tuple has to test something, or the row after it cannot be reached)
  const auto tupleOf = [&pm](size_t n) {
    Patterns ps = pm.anys(n - 1);
    ps.push_back(pm.lit(7));
    return pm.tuple(ps);
  };

  const size_t n = 600;
  if (2 * n <= maxExprNestingDepth || n > maxExprNestingDepth) {
    throw std::runtime_error("this test assumes that 600 loads fit in one state and 1,200 do not nest");
  }

  CostedMatch nested = shared(list(pm.array(list(pm.array(pm.anys(n)), pm.array(pm.anys(n))))));
  nested.cells();
  EXPECT_FALSE(nested.compiled);
  EXPECT_TRUE(nested.refusal.find(early) != std::string::npos);

  CostedMatch columns = shared(list(pm.array(pm.anys(n)), pm.array(pm.anys(n))));
  columns.cells();
  EXPECT_FALSE(columns.compiled);
  EXPECT_TRUE(columns.refusal.find(early) != std::string::npos);

  CostedMatch tuples = shared(list(pm.tuple(list(tupleOf(n), tupleOf(n)))));
  tuples.cells();
  EXPECT_FALSE(tuples.compiled);
  EXPECT_TRUE(tuples.refusal.find(early) != std::string::npos);

  CostedMatch mixed = shared(list(pm.array(pm.anys(n)), tupleOf(n)));
  mixed.cells();
  EXPECT_FALSE(mixed.compiled);
  EXPECT_TRUE(mixed.refusal.find(early) != std::string::npos);

  // half as many are let through, shared state and all
  CostedMatch fits = shared(list(pm.array(list(pm.array(pm.anys(n / 2)), pm.array(pm.anys(n / 2))))));
  EXPECT_TRUE(fits.cells() > 0);
  EXPECT_TRUE(fits.compiled);

  // The same patterns in a state that only one other leads to are written in
  // place and not walked here, and are refused as they were, when the match
  // is finished and before the parser copies it. So are matched expressions
  // past the limit, which are a let each around the whole match.
  CostedMatch unshared;
  unshared.row(list(pm.array(list(pm.array(pm.anys(n)), pm.array(pm.anys(n))))), 2);
  unshared.row(pm.anys(1), 3);
  unshared.cells();
  EXPECT_FALSE(unshared.compiled);
  EXPECT_TRUE(unshared.refusal.find(late) != std::string::npos);

  CostedMatch wide;
  wide.row(pm.anys(maxExprNestingDepth + 1), 0);
  wide.cells();
  EXPECT_FALSE(wide.compiled);
  EXPECT_TRUE(wide.refusal.find(late) != std::string::npos);
}

// A row that matches anything and has a guard leaves no column to test, and a
// table of such rows used to cost rows x 0 cells: nothing. Each failed guard
// goes on to a copy of the rows after it, kept as a memo key, so a run of A
// guarded rows is A*A/2 row copies, and a literal column beside them gives
// every literal a run of its own: 1,000 guarded rows and 200 literals were
// 101 million rows (5.8GB) from 14KB of text and 1,202 cells.
//
// Such a row is 56 bytes a copy where a cell stands for ~600, so four of
// them are charged as a cell. That refuses the report's shape many times
// over and leaves alone what a code generator might plausibly emit: L
// literals beside A guarded rows cost about L*A*A/4 cells for the runs of
// guards, and L*A more for the rows the split on the literals makes.
TEST(Matching, guardedWildcardRowsAreCharged) {
  // | _ where g -> 1 | ... | _ -> 0
  const auto guards = [](size_t n) {
    CostedMatch m;
    for (size_t i = 0; i < n; ++i) {
      m.guardedRow(m.anys(1), 1);
    }
    m.row(m.anys(1), 0);
    return m;
  };
  // two rows of one column handed in (2 cells). No row tests that column, so
  // what is kept of them has no columns, and nor has the row after the guard,
  // copied and kept: 4 rows without columns, a cell
  EXPECT_EQ(guards(1).cells(), size_t(2 + 4 / 4));
  // three rows in; 3 kept, then 2 and 1 copied and kept: 9 without columns
  EXPECT_EQ(guards(2).cells(), size_t(3 + 9 / 4));
  // 101 rows in; 101 kept, then 100 + 99 + ... + 1 copied and kept
  // (and 2 cells for g in each function that the 201 states this makes are
  //  written as past the first hundred states: g is the parameter of each and
  //  the argument of the call to each. How many functions that is depends on
  //  the order the states are lifted in, which is the order the compiler
  //  evaluates the arguments of a call in: three with clang, one with gcc)
  const size_t guardTables = 101 + (101 + 100 * 101) / 4;
  const size_t guardCells  = guards(100).cells();
  EXPECT_TRUE(guardTables + 2 <= guardCells && guardCells <= guardTables + 6 && (guardCells - guardTables) % 2 == 0);

  // | 0 -> 0 | _ where g -> 1 (x 30) | 1 -> 2 | ... | 20 -> 2 | _ -> 3
  const size_t A = 30, L = 20;
  const auto guardsBesideLiterals = []() {
    CostedMatch m;
    m.row(list(m.lit(0)), 0);
    for (size_t i = 0; i < A; ++i) {
      m.guardedRow(m.anys(1), 1);
    }
    for (size_t i = 1; i <= L; ++i) {
      m.row(list(m.lit(static_cast<int>(i))), 2);
    }
    m.row(m.anys(1), 3);
    return m;
  };
  CostedMatch gm = guardsBesideLiterals();
  // (6,142 for the tables, and 2 for g each time it is passed to a run of
  //  guards that is written as a function of its own -- 42 with clang; like
  //  the count above, how many runs are depends on the order the compiler
  //  evaluates arguments in: see variablesPassedBetweenFoldedStatesAreCharged)
  const size_t gmCells = gm.cells();
  EXPECT_TRUE(6142 <= gmCells && gmCells <= 6142 + 4 * (L + 1));
  EXPECT_TRUE(gm.compiled);
  EXPECT_TRUE(L * A * (A + 4) / 4 <= 6142 && 6142 <= L * (A + 4) * (A + 8) / 4);
  EXPECT_TRUE(budgetIsExact(guardsBesideLiterals, gmCells));

  // by that count 100 literals beside 150 guarded rows, 500 beside 64 and
  // 5,000 beside 20 come to under 610,000, 620,000 and 840,000 of the
  // 2,000,000 (they are too big to build here), and this smaller one of the
  // same shape, as source text, is ~125,000
  std::ostringstream ss;
  ss << "(\\x g.match x with | 0 -> 0" << times(" | _ where g -> 1", 150);
  for (size_t i = 1; i <= 20; ++i) {
    ss << " | " << i << " -> 2";
  }
  ss << " | _ -> 3)";
  EXPECT_TRUE(static_cast<bool>(c().readExpr(ss.str())));
}

// Record patterns in one column are padded with wildcards until they all
// name the same fields, when the match is validated and before any table is
// made of it. N rows naming N different fields are N*N patterns, and nothing
// counted them: 4,000 such rows were 3.6GB of padding, and under a variant
// constructor (where the columns they become are all wildcards, and dropped
// before the cell count) the budget never saw them at all.
TEST(Matching, recordPatternPaddingIsCharged) {
  const size_t n = 30;

  // | {f0=_} 0 -> 0 | {f1=_} 1 -> 1 | ... | _ _ -> -1
  // or the same under a variant constructor
  const auto fieldPerRow = [](const std::string& prefix, bool inVariant) {
    CostedMatch m;
    for (size_t i = 0; i < n; ++i) {
      const PatternPtr r = m.field(prefix + str::from(i), m.any());
      m.row(list(inVariant ? m.variant("A", r) : r, m.lit(static_cast<int>(i))), static_cast<int>(i));
    }
    m.row(m.anys(2), -1);
    return m;
  };
  const size_t padding = matchPaddingCells * n * (n - 1);

  // 6,960 cells of padding, and 1,431 for the tables: 31 rows x 2 columns in
  // and kept, 31 x 31 once the record is opened, 30 loads, and the rest
  CostedMatch rm = fieldPerRow("f", false);
  EXPECT_EQ(rm.cells(), padding + 1431);
  EXPECT_TRUE(rm.compiled);
  EXPECT_TRUE(budgetIsExact([&fieldPerRow]() { return fieldPerRow("f", false); }, padding + 1431));

  // (the old count for this was 185)
  CostedMatch vm = fieldPerRow("f", true);
  EXPECT_EQ(vm.cells(), padding + 1556);
  EXPECT_TRUE(vm.compiled);

  // the wildcards of a record are charged together and before they are made:
  // with one cell too few for the first record's 29, the match is refused
  // with nothing charged and nothing padded
  CostedMatch refused = fieldPerRow("f", false);
  const size_t from = maxMatchTableCells - matchPaddingCells * (n - 1) + 1;
  EXPECT_EQ(refused.cells(from), from);
  EXPECT_TRUE(refusedForCells(refused));
  EXPECT_EQ(is<MatchRecord>(refused.rows[0].patterns[0])->size(), size_t(1));

  // each wildcard copies the name of the field it stands in for, and so does
  // the state that loads the fields: a cell for every 64 characters, in each
  // of the 870 wildcards and the 30 loads
  EXPECT_EQ(fieldPerRow(times("f", 640), false).cells(), padding + 1431 + 10 * (n * (n - 1) + n));
}

// Source text was copied once for every state that mentions it: the name of
// a record field into the projection that loads it, and the name of a variant
// constructor into the switch on it (and into the stamp that state is indexed
// by). A pattern reached from N states is N copies of each.
TEST(Matching, fieldAndConstructorNamesAreChargedPerState) {
  const CostedMatch pm;
  const size_t n = 10;

  // | 0 _ -> 0 | _ {f=7} -> 0 | 1 _ -> 1 | ... | 10 _ -> 10 | _ _ -> 0
  // the record is opened in a state for each of the 11 values of the first column
  const size_t shortField = reachedFromStates(pm.field("f", pm.lit(7)), n).cells();
  EXPECT_EQ(shortField, size_t(324));
  EXPECT_EQ(reachedFromStates(pm.field(times("f", 63), pm.lit(7)), n).cells(), shortField);
  EXPECT_EQ(reachedFromStates(pm.field(times("f", 64), pm.lit(7)), n).cells(), shortField + (n + 1));
  EXPECT_EQ(reachedFromStates(pm.field(times("f", 640), pm.lit(7)), n).cells(), shortField + 10 * (n + 1));

  // | 0 _ -> 0 | _ |A=7| -> 0 | 1 _ -> 1 | ...
  const size_t shortCtor = reachedFromStates(pm.variant("A", pm.lit(7)), n).cells();
  EXPECT_EQ(shortCtor, size_t(247));
  EXPECT_EQ(reachedFromStates(pm.variant(times("A", 63), pm.lit(7)), n).cells(), shortCtor);
  EXPECT_EQ(reachedFromStates(pm.variant(times("A", 640), pm.lit(7)), n).cells(), shortCtor + 10 * (n + 1));

  EXPECT_TRUE(budgetIsExact([&pm]() { return reachedFromStates(pm.field(times("f", 640), pm.lit(7)), n); }, 324 + 10 * (n + 1)));
  EXPECT_TRUE(budgetIsExact([&pm]() { return reachedFromStates(pm.variant(times("A", 640), pm.lit(7)), n); }, 247 + 10 * (n + 1)));
}

// A regex column is split into a table for each set of rows that a result of
// the column's regex function selects, and one for no match. Those are
// charged like any other state's (before they are made), and so are the
// regexes themselves: two cells for each term a regex pattern expands to,
// when the table's regexes are gathered.
TEST(Matching, regexStateTablesAreCharged) {
  // | /a+/ 0 -> 0 | /b+/ 1 -> 1 | _ 2 -> 2 | _ _ -> 3
  //   16  the table handed in, 4 x 2, and kept
  //   24  the two regexes, 6 terms each ('a+' is `a a*` after nothing)
  //   16  a switch case for each of the two results of the column's function
  //    8  for /a+/ and for /b+/: that row and the two wildcard rows, 3 x 1 built and kept
  //    4  for neither: the two wildcard rows, 2 x 1 built and kept
  //   18  the rest: rows left without columns under each literal after that,
  //       a cell each as a split puts them in its branches, four to a cell
  //       otherwise -- and the two rows the results select, at four to a cell
  const auto regexes = [](const std::string& a) {
    CostedMatch m;
    m.row(list(m.regex(a), m.lit(0)), 0);
    m.row(list(m.regex("b+"), m.lit(1)), 1);
    m.row(list(m.any(), m.lit(2)), 2);
    m.row(m.anys(2), 3);
    return m;
  };
  EXPECT_EQ(expandedRegexSize(parseRegex("a+")), size_t(6));
  CostedMatch m = regexes("a+");
  EXPECT_EQ(m.cells(), size_t(86));
  EXPECT_TRUE(m.compiled);
  EXPECT_TRUE(budgetIsExact([&regexes]() { return regexes("a+"); }, 86));

  // the same table with the first regex written so that it expands to more
  // terms (each '+' around a group doubles it) is the same but for those:
  // it is what a regex expands to that is charged, not what is written
  const size_t nested = expandedRegexSize(parseRegex("(((a+)+)+)+"));
  EXPECT_TRUE(nested > 4 * 6);
  EXPECT_EQ(regexes("(((a+)+)+)+").cells(), 86 + matchRegexTermCells * (nested - 6));

  // and a table is refused for them where its regexes are gathered, when
  // nothing has been made of them yet: this one row expands to 90,108 terms,
  // which is inside what one regex may (11 such rows fit in a match, and 200
  // of them were an NFA of 8 million states, ANT-2026-GXWPF3KL)
  const std::string big = repeated("(", 13) + "042" + repeated(")+", 13);
  EXPECT_EQ(expandedRegexSize(parseRegex(big)), size_t(90108));
  CostedMatch over = regexes(big);
  EXPECT_EQ(over.cells(maxMatchTableCells - matchRegexTermCells * 90108 + 1), maxMatchTableCells - matchRegexTermCells * 90108 + 1);
  EXPECT_TRUE(refusedForCells(over));

  // an array of chars in the column is matched as a regex there, but is not
  // charged as one (it expands to two terms a character, and no further)
  const auto withString = [](const std::string& x) {
    CostedMatch m;
    m.row(list(m.regex("a+")), 0);
    m.row(list(m.string(x)), 1);
    m.row(m.anys(1), 2);
    return m;
  };
  CostedMatch shortString = withString("bc"), longString = withString("bcdefghijklmnopqrstuvwxyz");
  EXPECT_EQ(shortString.cells(), longString.cells());
  EXPECT_TRUE(shortString.compiled && longString.compiled);
}

// What a state that tests a regex column makes besides its tables depends on
// the results of the column's function, and those are of every regex in the
// column: regexes that can match together have a result for each combination
// of them that does. Eleven of the form '.*a.*' have 2,048, of which 1,024
// select a row testing any one of them, so that 1,600 rows each reached in a
// state of its own made 1.6 million switch cases and were charged 6,402 cells
// (ANT-2026-GMV9SUBQ). Each result that selects a row of the state is charged
// for its case, and each row it selects as a row with no columns.
TEST(Matching, regexResultsAreCharged) {
  // | 0 /<r0>/ -> 0 | 1 /<r1>/ -> 1 | 2 /<r2>/ -> 2 | _ _ -> 3
  const auto table = [](const std::string& r0, const std::string& r1, const std::string& r2) {
    CostedMatch m;
    m.row(list(m.lit(0), m.regex(r0)), 0);
    m.row(list(m.lit(1), m.regex(r1)), 1);
    m.row(list(m.lit(2), m.regex(r2)), 2);
    m.row(m.anys(2), 3);
    return m;
  };
  const auto terms = [](const std::string& r0, const std::string& r1, const std::string& r2) {
    return expandedRegexSize(parseRegex(r0)) + expandedRegexSize(parseRegex(r1)) + expandedRegexSize(parseRegex(r2));
  };

  // regexes that exclude each other: three results, and each of the three
  // states that tests the column has a case for one of them
  CostedMatch apart = table("a.*", "b.*", "c.*");
  const size_t apartCells = apart.cells();
  EXPECT_TRUE(apart.compiled);

  // regexes that can all match one string: seven results that say something
  // matched, four of them for each regex, and so four cases in each state
  // where there was one -- nine more cases, and nine more selected rows
  CostedMatch together = table(".*a.*", ".*b.*", ".*c.*");
  const size_t togetherCells = together.cells();
  EXPECT_TRUE(together.compiled);

  const size_t moreTerms = matchRegexTermCells * (terms(".*a.*", ".*b.*", ".*c.*") - terms("a.*", "b.*", "c.*"));
  const size_t moreCases = matchRegexCaseCells * 9;
  EXPECT_TRUE(togetherCells >= apartCells + moreTerms + moreCases + 9 / 4);
  EXPECT_TRUE(togetherCells <= apartCells + moreTerms + moreCases + 9 / 4 + 1);

  EXPECT_TRUE(budgetIsExact([&table]() { return table(".*a.*", ".*b.*", ".*c.*"); }, togetherCells));
}

// Several results of a regex column's function can select the same rows, and
// then they lead to one state. A state that several lead to is written once,
// as a function -- except a table lowered to a primitive match, which is
// written where it is led to from because whatever leads to it was charged
// for a table of its rows. Results past the first were not, so they are.
TEST(Matching, regexResultsThatShareAPrimitiveTableAreCharged) {
  // | 0 /.*a.*/ 0 -> 0 | 0 /.*a.*/ 1 -> 1 | 1 /.*b.*/ 0 -> 2 | _ _ _ -> 3
  // where the first column is 0, two results (a alone, and a with b) select
  // the first two rows, and what is left of them is a table of ints
  const auto table = [](const std::string& a, const std::string& b) {
    CostedMatch m;
    m.row(list(m.lit(0), m.regex(a), m.lit(0)), 0);
    m.row(list(m.lit(0), m.regex(a), m.lit(1)), 1);
    m.row(list(m.lit(1), m.regex(b), m.lit(0)), 2);
    m.row(m.anys(3), 3);
    return m;
  };

  // (set for the count only: the compiler is the one the tests share)
  struct LowerPrimTables {
    bool was;
    LowerPrimTables() : was(c().alwaysLowerPrimMatchTables()) { c().alwaysLowerPrimMatchTables(true); }
    ~LowerPrimTables() { c().alwaysLowerPrimMatchTables(this->was); }
  };
  const auto cells = [&table](const std::string& a, const std::string& b) {
    LowerPrimTables lowered;
    CostedMatch m = table(a, b);
    const size_t r = m.cells();
    EXPECT_TRUE(m.compiled);
    return r;
  };
  const auto terms = [](const std::string& a, const std::string& b) {
    return 2 * expandedRegexSize(parseRegex(a)) + expandedRegexSize(parseRegex(b));
  };

  // Beside the same table with regexes that cannot match together, this one
  // costs the terms it has more, a second case in each of the two states that
  // test the column and the three rows those select (four to a cell) -- and,
  // for each second case, the table of ints it leads to once more as built
  // and once more as kept: three rows of one column where the first column
  // is 0, and two where it is 1.
  const size_t more     = cells(".*a.*", ".*b.*") - cells("a.*", "b.*");
  const size_t expected = matchRegexTermCells * (terms(".*a.*", ".*b.*") - terms("a.*", "b.*")) + matchRegexCaseCells * 2 + (2 * 3 + 2 * 2);
  EXPECT_TRUE(more >= expected);
  EXPECT_TRUE(more <= expected + 1);
}

// The values a regex captures are loaded for the rows a result selects, like
// the elements of an array pattern, and are charged like them: 8 cells for
// each, and a cell for each 64 characters of its name -- and 8 more for a
// regex that has any, for what its groups are found in.
TEST(Matching, regexCaptureLoadsAreCharged) {
  // | /k<x+><y+>/ 0 -> 0 | _ _ -> 1
  const auto table = [](const std::string& x, const std::string& y) {
    CostedMatch m;
    m.row(list(m.regex("k" + x + y), m.lit(0)), 0);
    m.row(m.anys(2), 1);
    return m;
  };
  const auto terms = [](const std::string& x, const std::string& y) { return expandedRegexSize(parseRegex("k" + x + y)); };

  CostedMatch plain = table("(x+)", "(y+)");
  const size_t plainCells = plain.cells();
  EXPECT_TRUE(plain.compiled);

  // two groups named: two terms more, and three loads
  CostedMatch named = table("(?<a>x+)", "(?<b>y+)");
  EXPECT_EQ(terms("(?<a>x+)", "(?<b>y+)"), terms("(x+)", "(y+)") + 2);
  EXPECT_EQ(named.cells(), plainCells + matchRegexTermCells * 2 + 3 * matchLoadCells);
  EXPECT_TRUE(named.compiled);

  // one of them named in 640 characters: 80 terms more, and 10 cells for the
  // name where its load is made
  const std::string longName = repeated("b", 640);
  CostedMatch longNamed = table("(?<a>x+)", "(?<" + longName + ">y+)");
  EXPECT_EQ(longNamed.cells(), plainCells + matchRegexTermCells * (2 + 80) + 3 * matchLoadCells + 10);
  EXPECT_TRUE(longNamed.compiled);

  EXPECT_TRUE(budgetIsExact([&table]() { return table("(?<a>x+)", "(?<b>y+)"); }, plainCells + matchRegexTermCells * 2 + 3 * matchLoadCells));
}

// The count belongs to whoever hands it in: it goes on from where it was,
// and it is left where the match got to.
TEST(Matching, matchCostCarriesAcrossCompilations) {
  const CostedMatch pm;
  const auto table = [&pm]() { return besideAnyRows(pm.array(pm.anys(3)), 2); };

  CostedMatch first = table(), second = table();
  const size_t once = first.cells();
  EXPECT_EQ(once, size_t(79));
  EXPECT_EQ(second.cells(once), 2 * once);
  EXPECT_TRUE(second.compiled);

  // a count already at the limit, or past it, buys nothing and is not changed
  CostedMatch atLimit = table();
  EXPECT_EQ(atLimit.cells(maxMatchTableCells), maxMatchTableCells);
  EXPECT_TRUE(refusedForCells(atLimit));

  CostedMatch pastLimit = table();
  EXPECT_EQ(pastLimit.cells(maxMatchTableCells + 5), maxMatchTableCells + 5);
  EXPECT_TRUE(refusedForCells(pastLimit));

  // and compileMatch without a count starts from nothing each time
  CostedMatch plain = table();
  const LexicalAnnotation la = LexicalAnnotation::null();
  EXPECT_TRUE(static_cast<bool>(compileMatch(&c(), list(var("x0", la), var("x1", la)), plain.rows, la)));
}

// Every sub-pattern is named after the path to the value it matches, and a
// record field's name used to be part of that path whatever its length -- so
// it was copied into the name of everything under the field. A field named
// with 40,000 characters over an array of 20,000 wildcards was 800MB of names
// from 80KB of text.
namespace {
size_t longestPatternName(const PatternPtr& p) {
  size_t n = p->name().size();
  if (const MatchRecord* r = is<MatchRecord>(p)) {
    for (const auto& f : r->fields()) {
      n = std::max(n, longestPatternName(f.second));
    }
  } else if (const MatchArray* a = is<MatchArray>(p)) {
    for (size_t i = 0; i < a->size(); ++i) {
      n = std::max(n, longestPatternName(a->pattern(i)));
    }
  } else if (const MatchVariant* v = is<MatchVariant>(p)) {
    n = std::max(n, longestPatternName(v->value()));
  }
  return n;
}

const std::string& onlyFieldName(const PatternPtr& p) {
  return is<MatchRecord>(p)->pattern(0).second->name();
}
}

TEST(Matching, patternNamesDoNotGrowWithFieldNames) {
  const CostedMatch pm;

  // | {aaaa...={bbbb...=[_, _, ...]}} -> 1 | _ -> 0
  CostedMatch m;
  const PatternPtr p = m.field(times("a", 10000), m.field(times("b", 10000), m.array(m.anys(50))));
  m.row(list(p), 1);
  m.row(m.anys(1), 0);
  m.cells();
  EXPECT_TRUE(m.compiled);

  // compiling a match names its patterns. A name is the matched variable's
  // (a dozen characters), fewer than maxPatternNameFieldText characters with
  // any field names, and a few characters for each step of the path that is
  // not one
  EXPECT_TRUE(longestPatternName(p) > 0);
  EXPECT_TRUE(longestPatternName(p) < maxPatternNameFieldText + 64);

  // a field is spelled out while the name so far and the field's name are
  // fewer than maxPatternNameFieldText characters between them, and numbered
  // by its place in the record from there on
  EXPECT_EQ(maxPatternNameFieldText, size_t(128));
  for (const std::string& root : {std::string("v"), std::string(".t1234.rv0")}) {
    const size_t room = maxPatternNameFieldText - root.size();

    const PatternPtr fits = pm.field(times("f", room - 1), pm.any());
    fits->name(root);
    EXPECT_TRUE(onlyFieldName(fits) == root + "." + times("f", room - 1));
    EXPECT_EQ(onlyFieldName(fits).size(), maxPatternNameFieldText);

    for (size_t over : {room, room + 1, room + 1000}) {
      const PatternPtr numbered = pm.field(times("f", over), pm.any());
      numbered->name(root);
      EXPECT_TRUE(onlyFieldName(numbered) == root + ".#0");
    }
  }

  // the place is the field's place among the record's fields in name order,
  // so fields too long to spell out are still told apart
  const PatternPtr two(new MatchRecord(list(MatchRecord::Field(times("a", 300) + "y", pm.any()), MatchRecord::Field(times("a", 300) + "x", pm.any())), pm.la));
  two->name("v");
  EXPECT_TRUE(is<MatchRecord>(two)->pattern(0).first == times("a", 300) + "x");
  EXPECT_TRUE(is<MatchRecord>(two)->pattern(0).second->name() == "v.#0");
  EXPECT_TRUE(is<MatchRecord>(two)->pattern(1).second->name() == "v.#1");

  // a name that could be mistaken for a place is numbered too, and so is an empty one
  const PatternPtr hash = pm.field("#1", pm.any());
  hash->name("v");
  EXPECT_TRUE(onlyFieldName(hash) == "v.#0");
  const PatternPtr empty = pm.field("", pm.any());
  empty->name("v");
  EXPECT_TRUE(onlyFieldName(empty) == "v.#0");

  // short names add up as well: 25-character fields under "v" are spelled out
  // four deep (1 + 4 * 26 = 105 characters) and numbered from the fifth
  const std::string f25 = times("f", 25);
  const PatternPtr leaf = pm.any();
  PatternPtr nested = leaf;
  for (size_t i = 0; i < 6; ++i) {
    nested = pm.field(f25, nested);
  }
  nested->name("v");
  EXPECT_TRUE(leaf->name() == "v" + times("." + f25, 4) + ".#0.#0");

  // which leaves the names of ordinary matches as they were
  const PatternPtr price = pm.field("price", pm.array(pm.anys(2)));
  price->name(".t1234.rv0");
  EXPECT_TRUE(onlyFieldName(price) == ".t1234.rv0.price");
  EXPECT_TRUE(is<MatchArray>(is<MatchRecord>(price)->pattern(0).second)->pattern(1)->name() == ".t1234.rv0.price.2");
  const PatternPtr tup = pm.tuple(pm.anys(2));
  tup->name(".t1234.rv0");
  EXPECT_TRUE(is<MatchRecord>(tup)->pattern(1).second->name() == ".t1234.rv0..f1");
}

// A numbered field has to mean what the spelled-out one did: these run
// matches whose fields are all too long to spell out.
TEST(Matching, longFieldNamesStillMatch) {
  const std::string fa = times("a", 300) + "x", fb = times("a", 300) + "y";

  // two long fields of one record, written in either order
  EXPECT_EQ(
    c().compileFn<int()>(
      "match {" + fa + "=1, " + fb + "=[2,3]} with | {" + fa + "=5} -> 0 | {" + fb + "=[p,q], " + fa + "=r} -> 100*r + 10*p + q | _ -> -1"
    )(),
    123
  );

  // long fields under different constructors of one variant: the payloads
  // share a name (as tuples' always have), and their first fields are both
  // numbered 0, though they are different fields of different records
  const std::string vty = "|A:{" + fa + ":int," + fb + ":int},B:{" + fb + ":int}|";
  const std::string rows = " with | |A={" + fb + "=q, " + fa + "=p}| -> 10*p + q | |B={" + fb + "=r}| -> r + 1";
  EXPECT_EQ(c().compileFn<int()>("match (|A={" + fa + "=4, " + fb + "=2}| :: " + vty + ")" + rows)(), 42);
  EXPECT_EQ(c().compileFn<int()>("match (|B={" + fb + "=6}| :: " + vty + ")" + rows)(), 7);

  // a partial record pattern over long fields, padded and numbered
  EXPECT_EQ(
    c().compileFn<int()>(
      "match {" + fa + "=1, " + fb + "=2} with | {" + fa + "=2} -> 0 | {" + fb + "=2} -> 1 | _ -> 2"
    )(),
    1
  );
}

// What the budget is for is to leave alone the matches that programs are
// made of. These are well past what the prelude and the rest of this suite
// compile (the largest of those, largeMatchTableCompileTime above, costs
// under a quarter of the budget) and each is an ordinary form of one of the
// shapes charged above.
TEST(Matching, largeReasonableMatchesStillCompile) {
  // "| _ 1 -> 1 | _ 2 -> 1 ..."
  const auto anyRows = [](size_t n) {
    std::ostringstream ss;
    for (size_t i = 1; i <= n; ++i) { ss << " | _ " << i << " -> 1"; }
    return ss.str();
  };

  // an array pattern of 100 elements beside 500 other rows
  EXPECT_TRUE(static_cast<bool>(c().readExpr("(\\x y.match x y with | [" + times("_", 100, ",") + "] 0 -> 0" + anyRows(500) + " | _ _ -> 2)")));

  // 200 literals, then 200 rows that match any of them
  {
    std::ostringstream ss;
    ss << "(\\x y.match x y with";
    for (size_t i = 0; i < 200; ++i) { ss << " | " << i << " 0 -> 0"; }
    ss << anyRows(200) << " | _ _ -> 2)";
    EXPECT_TRUE(static_cast<bool>(c().readExpr(ss.str())));
  }

  // 60 rows that each test a different field of a record
  {
    std::ostringstream ss;
    ss << "(\\x.match x with";
    for (size_t i = 0; i < 60; ++i) { ss << " | {f" << i << "=" << i << "} -> " << i; }
    ss << " | _ -> -1)";
    EXPECT_TRUE(static_cast<bool>(c().readExpr(ss.str())));
  }

  // 500 strings of up to 16 characters
  {
    std::ostringstream ss;
    ss << "(\\x.match x with";
    for (size_t i = 0; i < 500; ++i) { ss << " | \"key" << i << (i % 2 == 0 ? "-padding" : "") << "\" -> " << i; }
    ss << " | _ -> -1)";
    EXPECT_TRUE(static_cast<bool>(c().readExpr(ss.str())));
  }

  // and they still do what they say
  EXPECT_EQ(c().compileFn<int(int)>("x", "match [x, 2, 3] x with | [_, _, _] 0 -> 10 | _ 1 -> 11 | _ 2 -> 12 | _ _ -> 13")(1), 11);
  EXPECT_EQ(c().compileFn<int(int)>("x", "match x with | 0 -> 0 | _ where x > 10 -> 1 | _ where x > 5 -> 2 | 1 -> 3 | _ -> 4")(7), 2);
  EXPECT_EQ(c().compileFn<int(int)>("x", "match {a=x, b=2, c=3} with | {a=1} -> 1 | {b=3} -> 2 | {c=3} -> 3 | _ -> 4")(5), 3);
}

// The passes that turn a finished decision tree into an expression keep it
// from growing by one rule: what several states lead to is written once, as a
// function that they call. The parser clones what a match compiles to, so
// anything written twice is two trees from then on, and a match nested in it
// multiplies at every level of nesting -- while the text is only being read.
// The tests below hold each place that broke the rule to it, by counting how
// often a marker written once in the text occurs in what is read back.
namespace {
size_t occurrences(const std::string& s, const std::string& what) {
  size_t n = 0;
  for (size_t p = s.find(what); p != std::string::npos; p = s.find(what, p + 1)) {
    ++n;
  }
  return n;
}

// how often `marker` occurs in what `level` nested in itself `levels` times
// (around the marker) is read as
template <typename Level>
  size_t copiesWhenNested(const Level& level, size_t levels, const std::string& marker = "rowResult(1)") {
    std::string e = marker;
    for (size_t i = 0; i < levels; ++i) {
      e = level(e);
    }
    return occurrences(show(c().readExpr(e)), marker);
  }

// sets compiler flags for a test and puts back the defaults when it is done
struct MatchFlags {
  MatchFlags(bool alwaysLowerPrim, bool interpreted = false, bool reachability = true) {
    c().alwaysLowerPrimMatchTables(alwaysLowerPrim);
    c().buildInterpretedMatches(interpreted);
    c().requireMatchReachability(reachability);
  }
  ~MatchFlags() {
    c().alwaysLowerPrimMatchTables(false);
    c().buildInterpretedMatches(false);
    c().requireMatchReachability(true);
  }
  MatchFlags(const MatchFlags&) = delete;
  MatchFlags& operator=(const MatchFlags&) = delete;
};
}

// A guarded row that does not test the column the rows around it are split on
// is reached with several different remainders of the table, and its guard is
// tested in a state for each. The guard was written out in every one of them
// -- three times by the table here -- so a match nested in its own guard
// tripled at each level, and 16 levels (1,060 bytes) ran readExpr out of
// memory. A guard of any size (more than 64 terms) that several states test
// is now one function that they call.
TEST(Matching, largeGuardTestedInSeveralStatesIsShared) {
  const auto level = [](const std::string& guard) {
    return "(match x y with | 1 1 -> true | _ _ where " + guard + " -> false | _ 2 -> true | _ _ -> false)";
  };
  // (the innermost guard is three terms and one such match around it is
  //  still under 64, so each is written into the three states that test it:
  //  9 copies at two levels. From there on the guard is past 64 terms, and
  //  the copies stop where they were 27, 729 and 43 million.)
  EXPECT_EQ(copiesWhenNested(level, 1, "g(x)"), size_t(3));
  EXPECT_EQ(copiesWhenNested(level, 2, "g(x)"), size_t(9));
  EXPECT_EQ(copiesWhenNested(level, 3, "g(x)"), size_t(9));
  EXPECT_EQ(copiesWhenNested(level, 6, "g(x)"), size_t(9));
  EXPECT_EQ(copiesWhenNested(level, 16, "g(x)"), size_t(9));

  // a shared guard still sees what its row binds, whichever state tests it
  // (the guard here is over 64 terms: 33 additions of three terms each)
  std::string sum = "x";
  for (size_t i = 0; i < 32; ++i) {
    sum += " + 0";
  }
  const auto guarded = [&sum](const std::string& term) {
    return "match a b with | 0 7 -> 1 | 1 8 -> 2 | x y where (" + sum + " + " + term + ") > g -> 0 | 0 _ -> 5 | 1 _ -> 6 | _ _ -> 9";
  };
  EXPECT_EQ(occurrences(show(c().readExpr(guarded("marker(y)"))), "marker("), size_t(1));
  const std::string table = guarded("y");
  auto f = c().compileFn<int(int, int, int)>("a", "b", "g", table);
  EXPECT_EQ(f(0, 7, 10), 1);
  EXPECT_EQ(f(1, 8, 10), 2);
  EXPECT_EQ(f(0, 20, 10), 0);
  EXPECT_EQ(f(0, 3, 10), 5);
  EXPECT_EQ(f(1, 20, 10), 0);
  EXPECT_EQ(f(1, 3, 10), 6);
  EXPECT_EQ(f(5, 20, 10), 0);
  EXPECT_EQ(f(5, 3, 10), 9);

  // and a match nested in a guard still decides the row it guards
  auto h = c().compileFn<int(int, int)>("x", "y",
      "match x y with | 1 1 -> 10 | _ _ where (match x y with | 1 1 -> true | _ _ where x > y -> false | _ 2 -> true | _ _ -> false) -> 20 | _ 2 -> 30 | _ _ -> 40");
  EXPECT_EQ(h(1, 1), 10);
  EXPECT_EQ(h(1, 2), 20);
  EXPECT_EQ(h(3, 2), 30);
  EXPECT_EQ(h(0, 3), 40);
  EXPECT_EQ(h(4, 3), 40);
}

// A function made for a shared state is not passed a variable whose name is
// also a global's, so a guard that is made into one cannot use a local
// variable that shadows a global (a row's result that several states lead to
// never could). Guards of the size that programs write are therefore left in
// the states that test them: these two, whose guards are each tested in four
// states and use a local named like the globals 'max' and 'size', evaluated
// to 3 before guards were shared and still do.
TEST(Matching, smallGuardsMayUseLocalsThatShadowGlobals) {
  EXPECT_EQ(c().compileFn<int()>("(\\a b max. match a b with | 0 0 -> 1 | _ y where y > max -> 2 | 1 2 -> 3 | 2 _ -> 5 | _ _ -> 4)(1,2,10)")(), 3);
  EXPECT_EQ(c().compileFn<int()>("(\\a b c. let size = c + 1 in match a b with | 0 0 -> 1 | _ y where size > y -> 2 | 1 2 -> 3 | 2 _ -> 5 | _ _ -> 4)(1,2,0)")(), 3);
  EXPECT_EQ(occurrences(show(c().readExpr("\\a b max. match a b with | 0 0 -> 1 | _ y where marker(y) > max -> 2 | 1 2 -> 3 | 2 _ -> 5 | _ _ -> 4")), "marker("), size_t(4));
}

// A test that two paths of a match lead to is one state, lifted once as a
// function that both call, and so is what follows it. A one-case switch in
// front of it used to take it into its own 'if' all the same, which wrote the
// result of the row behind it once per path -- and doubled a match nested in
// that result at each level (22 levels, 1,236 bytes, ran to gigabytes).
TEST(Matching, sharedSwitchIsNotMergedIntoTheIfBeforeIt) {
  auto f = c().compileFn<int(int, int, int)>("a", "b", "c", "match a b c with | 0 2 2 -> 2 | _ 1 1 -> a*10 | _ _ _ -> 3");
  EXPECT_EQ(f(0, 2, 2), 2);
  EXPECT_EQ(f(0, 1, 1), 0);
  EXPECT_EQ(f(0, 1, 2), 3);
  EXPECT_EQ(f(0, 2, 1), 3);
  EXPECT_EQ(f(7, 1, 1), 70);
  EXPECT_EQ(f(7, 1, 2), 3);
  EXPECT_EQ(f(7, 2, 1), 3);

  const auto level = [](const std::string& result) {
    return "match a b c with | 0 2 2 -> 2 | _ 1 1 -> (" + result + ") | _ _ _ -> 3";
  };
  EXPECT_EQ(copiesWhenNested(level, 1), size_t(1));
  EXPECT_EQ(copiesWhenNested(level, 4), size_t(1));
  EXPECT_EQ(copiesWhenNested(level, 22), size_t(1));

  // a switch that only one state leads to is still merged into the 'if'
  // before it: one test of both values, and no function for the second
  const std::string merged = show(c().readExpr("match a b with | 1 1 -> rowResult(1) | _ _ -> 3"));
  EXPECT_EQ(occurrences(merged, "and("), size_t(1));
  EXPECT_EQ(occurrences(merged, ".patfs."), size_t(0));
}

// A table of 500 rows or more over primitive values is lowered to a native
// function from the values to a row, and a switch on the row it returns. The
// first row's result used to be written into that switch twice, as its case
// and as the default, so matches nested in first rows doubled at each level
// (20 levels, 88KB of text, were never read to the end).
TEST(Matching, primitiveMatchResultsAreWrittenOnce) {
  std::string rows;
  for (size_t r = 1; r < 499; ++r) {
    rows += " | " + str::from(r) + " -> " + str::from(r);
  }
  rows += " | _ -> 500";

  auto f = c().compileFn<int(int)>("x", "match x with | 0 -> 1000" + rows);
  EXPECT_EQ(f(0), 1000);
  EXPECT_EQ(f(1), 1);
  EXPECT_EQ(f(498), 498);
  EXPECT_EQ(f(-1), 500);
  EXPECT_EQ(f(499), 500);

  const auto level = [&rows](const std::string& result) {
    return "match x with | 0 -> (" + result + ")" + rows;
  };
  EXPECT_EQ(copiesWhenNested(level, 1), size_t(1));
  EXPECT_EQ(copiesWhenNested(level, 3), size_t(1));

  // the same in the small, and through the interpreter for such tables
  for (bool interpreted : {false, true}) {
    MatchFlags flags(true, interpreted);
    EXPECT_EQ(occurrences(show(c().readExpr("match x with | 0L -> rowResult(1) | 1L -> 1 | _ -> 2")), "rowResult(1)"), size_t(1));
    auto g = c().compileFn<int(long)>("x", "match x with | 0L -> 10 | 1L -> 11 | _ -> 12");
    EXPECT_EQ(g(0), 10);
    EXPECT_EQ(g(1), 11);
    EXPECT_EQ(g(2), 12);
  }
}

// The same for a row's result that more than one primitive match leads to,
// or a primitive match and the ordinary states beside it: it is written once
// and shared between them, as a state with several references is. And a
// primitive match that more than one state leads to is itself lowered once
// (it used to be lowered again, with a native function of its own, for each).
TEST(Matching, primitiveMatchResultsAreShared) {
  // The second row is reached from the table for arrays of one element, from
  // the table for arrays of two (both primitive) and for any other length.
  std::string rows1, rows2;
  for (size_t r = 1; r <= 500; ++r) {
    rows1 += " | [_] " + str::from(r) + " -> " + str::from(r);
    rows2 += " | [_,_] " + str::from(r) + " -> " + str::from(1000 + r);
  }
  const auto twoTables = [&](const std::string& shared) {
    return "match xs a with | [_] 0 -> 0 | _ 0 -> (" + shared + ")" + rows1 + rows2 + " | _ _ -> 0-1";
  };

  auto f = c().compileFn<int(const array<int>*, int, int)>("xs", "a", "n", twoTables("n+7"));
  const array<int>* xs1 = makeArray<int>(1);
  const array<int>* xs2 = makeArray<int>(2);
  const array<int>* xs3 = makeArray<int>(3);
  EXPECT_EQ(f(xs1, 0, 5), 0);
  EXPECT_EQ(f(xs2, 0, 5), 12);
  EXPECT_EQ(f(xs3, 0, 5), 12);
  EXPECT_EQ(f(xs1, 3, 5), 3);
  EXPECT_EQ(f(xs2, 3, 5), 1003);
  EXPECT_EQ(f(xs3, 3, 5), -1);
  EXPECT_EQ(f(xs1, 501, 5), -1);
  // (a result as small as the marker is written into each primitive match
  //  that leads to it, as it was; a match of this size nested in its place
  //  is written once, so the copies do not multiply)
  EXPECT_EQ(copiesWhenNested(twoTables, 1), size_t(2));
  EXPECT_EQ(copiesWhenNested(twoTables, 2), size_t(2));
  EXPECT_EQ(copiesWhenNested(twoTables, 3), size_t(2));

  // The second row is reached from the primitive table for c=1 and from the
  // ordinary states for any other c, by way of a state that the two share.
  std::string rows;
  for (size_t r = 1; r <= 500; ++r) {
    rows += " | 1 " + str::from(r) + " _ -> " + str::from(r);
  }
  const auto sharedState = [&](const std::string& guard, const std::string& shared) {
    return "match c a b with | 1 1 1 where " + guard + " -> 77 | _ 0 0 -> (" + shared + ")" + rows + " | _ _ _ -> 0-1";
  };

  auto g = c().compileFn<int(int, int, int, int)>("c", "a", "b", "n", sharedState("n == 99", "n+7"));
  EXPECT_EQ(g(1, 0, 0, 5), 12);
  EXPECT_EQ(g(2, 0, 0, 5), 12);
  EXPECT_EQ(g(1, 1, 1, 99), 77);
  EXPECT_EQ(g(1, 1, 1, 5), 1);
  EXPECT_EQ(g(1, 3, 9, 5), 3);
  EXPECT_EQ(g(2, 3, 9, 5), -1);
  EXPECT_EQ(g(1, 0, 1, 5), -1);
  const auto sharedStateLevel = [&](const std::string& shared) { return sharedState("g", shared); };
  const size_t sharedStateOnce = copiesWhenNested(sharedStateLevel, 1);
  EXPECT_TRUE(sharedStateOnce > 1);
  EXPECT_EQ(copiesWhenNested(sharedStateLevel, 2), sharedStateOnce);
  EXPECT_EQ(copiesWhenNested(sharedStateLevel, 3), sharedStateOnce);

  // The primitive table for arrays of any length but 2 and 3 is reached from
  // two states, one where the first row's guard has failed and one where it
  // was not tried, and the third row from the tables for those lengths too.
  std::string arows;
  for (size_t r = 2; r < 500; ++r) {
    arows += " | _ " + str::from(r) + " _ -> " + str::from(r);
  }
  const auto twoStates = [&](const std::string& guard, const std::string& shared) {
    return "match xs a ys with | _ _ [_] where " + guard + " -> 0-2 | [_,_] 0 _ -> 0-4 | _ 1 _ -> (" + shared + ")" + arows + " | [_,_,_] _ [_] -> 0-3 | _ _ _ -> 0-1";
  };

  auto h = c().compileFn<int(const array<int>*, int, const array<int>*, int)>("xs", "a", "ys", "n", twoStates("n == 99", "n+7"));
  EXPECT_EQ(h(xs2, 0, xs2, 5), -4);
  EXPECT_EQ(h(xs2, 1, xs2, 5), 12);
  EXPECT_EQ(h(xs1, 1, xs1, 5), 12);
  EXPECT_EQ(h(xs1, 1, xs1, 99), -2);
  EXPECT_EQ(h(xs3, 1, xs1, 5), 12);
  EXPECT_EQ(h(xs1, 3, xs2, 5), 3);
  EXPECT_EQ(h(xs3, 500, xs1, 5), -3);
  EXPECT_EQ(h(xs3, 500, xs2, 5), -1);
  const auto twoStatesLevel = [&](const std::string& shared) { return twoStates("g", shared); };
  const size_t twoStatesOnce = copiesWhenNested(twoStatesLevel, 1);
  EXPECT_TRUE(twoStatesOnce > 1);
  EXPECT_EQ(copiesWhenNested(twoStatesLevel, 2), twoStatesOnce);
  EXPECT_EQ(copiesWhenNested(twoStatesLevel, 3), twoStatesOnce);
}

// A small table lowered the same way (alwaysLowerPrimMatchTables), where a
// primitive match that two states lead to can be seen whole. Its switch is
// written for each of them, as it was, with the small results in place; but
// the native function behind it is made once, and a large result is one
// function that both switches call.
namespace {
// the different native row-finding functions (.pm.gen.N) an expression calls
std::set<std::string> primMatchFnsIn(const std::string& m) {
  std::set<std::string> r;
  const std::string prefix = ".pm.gen.";
  for (size_t p = m.find(prefix); p != std::string::npos; p = m.find(prefix, p + 1)) {
    size_t e = p + prefix.size();
    while (e < m.size() && std::isdigit(static_cast<unsigned char>(m[e])) != 0) {
      ++e;
    }
    r.insert(m.substr(p, e - p));
  }
  return r;
}
}

TEST(Matching, sharedPrimitiveMatchIsLoweredOnce) {
  // the rows on b are reached when the first row's guard fails and when a
  // is not 0, and are the same table (and so the same state) each time
  const auto table = [](const std::string& result) {
    return "match a b with | 0L _ where g -> 0L | _ 1L -> " + result + " | _ 2L -> smallResult(2L) | _ _ -> 3L";
  };
  // (over 64 terms)
  std::string large = "a";
  for (size_t i = 0; i < 33; ++i) {
    large += " + 0L";
  }

  for (bool interpreted : {false, true}) {
    MatchFlags flags(true, interpreted);
    const std::string m = show(c().readExpr(table("rowResult(1) + " + large)));
    EXPECT_EQ(occurrences(m, "switch ("), size_t(2));
    EXPECT_EQ(primMatchFnsIn(m).size(), size_t(1));
    EXPECT_EQ(occurrences(m, "rowResult(1)"), size_t(1));
    EXPECT_EQ(occurrences(m, "smallResult("), size_t(2));

    // with only small results, nothing is made a function for them
    const std::string sm = show(c().readExpr(table("rowResult(1)")));
    EXPECT_EQ(occurrences(sm, "switch ("), size_t(2));
    EXPECT_EQ(primMatchFnsIn(sm).size(), size_t(1));
    EXPECT_EQ(occurrences(sm, "rowResult(1)"), size_t(2));
    EXPECT_EQ(occurrences(sm, ".patfs."), size_t(0));

    for (const std::string& result : {std::string("10L + " + large), std::string("a + 10L")}) {
      auto f = c().compileFn<long(long, long, bool)>("a", "b", "g",
          "match a b with | 0L _ where g -> 0L | _ 1L -> " + result + " | _ 2L -> 2L | _ _ -> 3L");
      EXPECT_EQ(f(0, 1, true), 0L);
      EXPECT_EQ(f(0, 1, false), 10L);
      EXPECT_EQ(f(5, 1, true), 15L);
      EXPECT_EQ(f(5, 2, true), 2L);
      EXPECT_EQ(f(0, 2, false), 2L);
      EXPECT_EQ(f(5, 7, false), 3L);
    }
  }
}

// A row's result that is moved into a function made for a shared state can
// no longer use a local variable that has the name of a global, so sharing
// what a primitive match writes must leave small results where they were.
// Here a table of 500 rows is led to from two states (where the first row's
// guard fails, and where a is not 0), and a small result of one of its rows
// uses a local named like the globals 'max' and 'size': these evaluated to 11
// and 12 before primitive matches shared anything, and still do.
TEST(Matching, smallResultsOfASharedPrimitiveMatchMayUseLocalsThatShadowGlobals) {
  std::string rows;
  for (size_t r = 2; r < 500; ++r) {
    rows += " | _ " + str::from(r) + " -> " + str::from(r);
  }
  rows += " | _ _ -> 3";

  EXPECT_EQ(c().compileFn<int()>("(\\a b max. match a b with | 0 _ where max > 5 -> 0 | _ 1 -> b + max" + rows + ")(1,1,10)")(), 11);
  EXPECT_EQ(c().compileFn<int()>("(\\a b c. let size = c + 1 in match a b with | 0 _ where size > 5 -> 0 | _ 1 -> b + size" + rows + ")(1,1,10)")(), 12);

  // the table is still led to from two states, and its row-finding function
  // made once
  const std::string m = show(c().readExpr("\\a b max. match a b with | 0 _ where max > 5 -> 0 | _ 1 -> marker(b + max)" + rows));
  EXPECT_EQ(occurrences(m, "marker("), size_t(2));
  EXPECT_EQ(primMatchFnsIn(m).size(), size_t(1));
}

// A primitive match can come down to one row, when a table that matches only
// unit has its first row taken whatever the rest say. There is nothing to
// switch on then, but the native function is still applied: the matched
// values get their types from it.
TEST(Matching, primitiveMatchOfOneRow) {
  MatchFlags flags(true, false, false);

  EXPECT_EQ(c().compileFn<int(int)>("x", "match x with | _ -> 7 | 1 -> 8")(1), 7);
  EXPECT_EQ(c().compileFn<int()>("let u = () in match u with | () -> 1 | _ -> 2")(), 1);
  EXPECT_EXCEPTION(c().compileFn<int()>("match 42 with | () -> 1 | _ -> 2"));

  // the third row is reached for arrays of length 3 and for those of any
  // other length but 1 and 2, through a table of its own each time
  const auto oneRow = [](const std::string& shared) {
    return "let u = () in match xs u with | [_] () -> 1 | [_,_] () -> 2 | _ () -> (" + shared + ") | [_,_,_] () -> 4 | _ _ -> 5";
  };

  auto f = c().compileFn<int(const array<int>*, int)>("xs", "n", oneRow("n+7"));
  EXPECT_EQ(f(makeArray<int>(0), 5), 12);
  EXPECT_EQ(f(makeArray<int>(1), 5), 1);
  EXPECT_EQ(f(makeArray<int>(2), 5), 2);
  EXPECT_EQ(f(makeArray<int>(3), 5), 12);
  // (the marker is small, and is written into both tables; a match of this
  //  shape in its place is large, and is written once however deep)
  EXPECT_EQ(copiesWhenNested(oneRow, 1), size_t(2));
  EXPECT_EQ(copiesWhenNested(oneRow, 2), size_t(2));
  EXPECT_EQ(copiesWhenNested(oneRow, 3), size_t(2));
  EXPECT_EQ(copiesWhenNested(oneRow, 6), size_t(2));
}

// A table of primitive tests is searched by a native function, which used to
// be written into the JIT's module where the match was read. Text that is
// read is not always compiled, and need not even parse (the match has been
// lowered by the time a syntax error is found after it), so what was written
// for it was left for the next compilation to pay for, whoever asked for
// that: 7.6KB of refused text stalled it for half a minute. Reading now
// writes no code. The function is written where a call to it is compiled,
// into the module being compiled, and again for a call out of a later module
// (it used to be called there through a pointer into the module it was first
// written to, which had been handed to the JIT by then).
TEST(Matching, readingAPrimitiveMatchWritesNoCode) {
  const std::string m = "match x y with | 1L 10L -> 1 | 2L 20L -> 2 | 3L _ -> 3 | _ 40L -> 4 | _ _ -> 0";

  // (an interpreted match never wrote any: it is here to stay that way)
  for (bool interpreted : {false, true}) {
    MatchFlags flags(true, interpreted);

    const size_t before = c().module()->size();
    EXPECT_EXCEPTION(c().readExpr(m + " )"));
    const ExprPtr e = c().readExpr(m);
    EXPECT_EQ(c().module()->size(), before);

    // something else is compiled first, and the match twice after it (once
    // if it is interpreted: the function that runs the interpreter is a
    // global definition of the match's, and cannot be made twice)
    EXPECT_EQ(c().compileFn<int()>("3+4")(), 7);
    for (size_t i = 0; i < (interpreted ? 1U : 2U); ++i) {
      auto f = c().compileFn<int(long, long)>("x", "y", e);
      EXPECT_EQ(f(1, 10), 1);
      EXPECT_EQ(f(2, 20), 2);
      EXPECT_EQ(f(2, 21), 0);
      EXPECT_EQ(f(3, 40), 3);
      EXPECT_EQ(f(9, 40), 4);
      EXPECT_EQ(f(9, 9), 0);
    }
  }
}

// A table can pass for a primitive one and turn out not to be when its
// function is derived: a column of unit that no row leaves open has nothing
// to switch on. That is still found where the match is read, as it was, but
// the function had been started in the module by then and stayed there half
// written, and the next compilation crashed in LLVM on it.
TEST(Matching, primitiveMatchThatIsNotOneLeavesNoCode) {
  MatchFlags flags(true);

  const size_t before = c().module()->size();
  EXPECT_EXCEPTION_MSG(c().readExpr("\\x u.match x u with | 0 () -> 0 | 1 () -> 1 | _ () -> 9"),
                       std::exception, "not a primitive match table");
  EXPECT_EQ(c().module()->size(), before);
  EXPECT_EQ(c().compileFn<int()>("3+4")(), 7);
}

// The function derived for a primitive match tests each kind of primitive as
// it did when it was written straight from the DFA: a double by its bits,
// the rest as integers of their own width.
TEST(Matching, primitiveMatchTestsEachPrimitiveType) {
  MatchFlags flags(true);

  auto d = c().compileFn<int(double)>("x", "match x with | 1.5 -> 1 | 2.25 -> 2 | 0.0 -> 3 | _ -> 0");
  EXPECT_EQ(d(1.5), 1);
  EXPECT_EQ(d(2.25), 2);
  EXPECT_EQ(d(0.0), 3);
  EXPECT_EQ(d(1.25), 0);

  auto ch = c().compileFn<int(char, bool)>("x", "b", "match x b with | 'a' true -> 1 | 'b' false -> 2 | 'a' _ -> 3 | _ true -> 4 | _ _ -> 0");
  EXPECT_EQ(ch('a', true), 1);
  EXPECT_EQ(ch('b', false), 2);
  EXPECT_EQ(ch('a', false), 3);
  EXPECT_EQ(ch('z', true), 4);
  EXPECT_EQ(ch('z', false), 0);

  auto sh = c().compileFn<int(short, int)>("x", "y", "match x y with | 1S 70000 -> 1 | 2S _ -> 2 | _ 5 -> 3 | _ _ -> 0");
  EXPECT_EQ(sh(1, 70000), 1);
  EXPECT_EQ(sh(2, 9), 2);
  EXPECT_EQ(sh(7, 5), 3);
  EXPECT_EQ(sh(1, 7), 0);

  EXPECT_EQ(c().compileFn<int()>("(\\x.match x with | 1H -> 1 | 170141183460469231731687303715884105727H -> 2 | _ -> 0)(170141183460469231731687303715884105727H)")(), 2);
  EXPECT_EQ(c().compileFn<int()>("(\\x.match x with | 0Xff -> 1 | 0X10 -> 2 | _ -> 0)(0X10)")(), 2);
}

// The rows a primitive match can return are found by walking its states, and
// states are shared: p pairs of columns that are each tested for the same
// three values leave one state per pair and 4^p paths to the last. The walk
// went down every path (14 seconds for 12 pairs in a table of 500 rows, days
// for 20); it visits each state once now.
TEST(Matching, primitiveMatchRowWalkVisitsEachStateOnce) {
  MatchFlags flags(true);
  const LexicalAnnotation la = LexicalAnnotation::null();
  const auto any = [&la]() { return PatternPtr(new MatchAny("_", la)); };
  const auto lit = [&la](int i) { return PatternPtr(new MatchLiteral(PrimitivePtr(new Int(i, la)), la)); };

  // | 0 1 1 _ _ ... -> 0 | 0 2 2 _ _ ... -> 0 | 0 3 3 _ _ ... -> 0
  // | 0 _ _ 1 1 ... -> 0 | ...
  // | _ _ _ _ _ ... -> 2
  const size_t pairs = 10, columns = 1 + 2 * pairs;
  PatternRows rows;
  for (size_t p = 0; p < pairs; ++p) {
    for (int v = 1; v <= 3; ++v) {
      Patterns ps;
      ps.push_back(lit(0));
      for (size_t q = 0; q < pairs; ++q) {
        ps.push_back(q == p ? lit(v) : any());
        ps.push_back(q == p ? lit(v) : any());
      }
      rows.push_back(PatternRow(ps, constant(static_cast<int>(rows.size()), la)));
    }
  }
  Patterns last;
  for (size_t i = 0; i < columns; ++i) {
    last.push_back(any());
  }
  rows.push_back(PatternRow(last, constant(static_cast<int>(rows.size()), la)));

  // (the names that compileMatch would have given the columns)
  for (auto& row : rows) {
    for (size_t i = 0; i < columns; ++i) {
      row.patterns[i]->name("x" + str::from(i));
    }
  }

  MDFA dfa;
  dfa.c         = &c();
  dfa.inPrimSel = false;
  stateidx_t root = makeDFA(&dfa, rows, la);
  EXPECT_TRUE(dfa.states[root]->isPrimMatchRoot);

  size_t visits = 0;
  RowResults results = findRowResults(&dfa, root, &visits);
  EXPECT_EQ(results.size(), rows.size());
  EXPECT_TRUE(visits <= dfa.states.size());

  // and the rows behind shared states are still the ones returned
  auto f = c().compileFn<int(int, int, int, int, int)>("a", "b", "c", "d", "e",
      "match a b c d e with | 0 1 1 _ _ -> 1 | 0 2 2 _ _ -> 2 | 0 _ _ 1 1 -> 3 | 0 _ _ 2 2 -> 4 | _ _ _ _ _ -> 5");
  EXPECT_EQ(f(0, 1, 1, 2, 2), 1);
  EXPECT_EQ(f(0, 2, 2, 1, 1), 2);
  EXPECT_EQ(f(0, 1, 2, 1, 1), 3);
  EXPECT_EQ(f(0, 9, 9, 2, 2), 4);
  EXPECT_EQ(f(0, 2, 1, 1, 2), 5);
  EXPECT_EQ(f(1, 1, 1, 1, 1), 5);
}

// A state folded into a function takes every variable it uses as a
// parameter, and each call to it passes them all, so its callers use them
// too: what folding writes is (folded states and calls to them) x (variables
// in use across them), and neither factor is a pattern table cell. 2,500 rows
// over two columns whose last result named 2,500 variables were 45KB of text
// and 10,000 cells, and took 43 seconds and 4GB to read. Each variable is
// charged to the match now, where it is written as a parameter or argument.
TEST(Matching, variablesPassedBetweenFoldedStatesAreCharged) {
  // | 0 0 where g -> 0 | 1 1 -> 0 | ... | 149 149 -> 0 | _ _ -> [v0, v1, ...]
  // every row falls through to the last, so its result is folded and called
  // from each; the rows past the hundredth are folded as well, and pass on
  // what it takes
  const auto fallThrough = [](size_t names, bool different) {
    CostedMatch m;
    m.guardedRow(list(m.lit(0), m.lit(0)), 0);
    for (int r = 1; r < 150; ++r) {
      m.row(list(m.lit(r), m.lit(r)), 0);
    }
    Exprs vs;
    for (size_t v = 0; v < names; ++v) {
      vs.push_back(var("v" + str::from(different ? v : 0), m.la));
    }
    m.rows.push_back(PatternRow(m.anys(2), ExprPtr(new MkArray(vs, m.la))));
    return m;
  };

  // the cost is linear in the number of different names, and the same number
  // of uses of one name costs what one use does
  const size_t one = fallThrough(1, true).cells();
  const size_t perName = fallThrough(2, true).cells() - one;
  EXPECT_TRUE(perName >= 150 * matchPassedVarCells);
  EXPECT_EQ(fallThrough(21, true).cells(), one + 20 * perName);
  EXPECT_EQ(fallThrough(41, true).cells(), one + 40 * perName);
  EXPECT_EQ(fallThrough(41, false).cells(), one);

  // and it is refused by the count like anything else that is charged
  const size_t cost = one + 40 * perName;
  CostedMatch fits = fallThrough(41, true);
  EXPECT_EQ(fits.cells(maxMatchTableCells - cost), maxMatchTableCells);
  EXPECT_TRUE(fits.compiled);
  CostedMatch over = fallThrough(41, true);
  over.cells(maxMatchTableCells - cost + 1);
  EXPECT_FALSE(over.compiled);
  EXPECT_TRUE(refusedForCells(over));
  EXPECT_TRUE(over.refusal.find("counting the variables that its shared states pass to each other") != std::string::npos);

  // what it compiles to is unchanged: the variables are still passed
  auto f = c().compileFn<int(int, int, int, int)>("y", "z", "p", "q",
      "match y z with | 0 0 where p > q -> 0 | 1 1 -> 1 | 2 2 -> 2 | _ _ -> p + q");
  EXPECT_EQ(f(0, 0, 2, 1), 0);
  EXPECT_EQ(f(0, 0, 1, 2), 3);
  EXPECT_EQ(f(1, 1, 1, 2), 1);
  EXPECT_EQ(f(2, 1, 5, 6), 11);
}

// A row's result and guard are renamed to the names of the places that its
// patterns match by a substitution, which must leave alone whatever a binder
// inside them binds again. It did that by carrying on below each binder with
// a copy of the whole mapping less the binder's names, so every function,
// let, case branch and unpack in a result cost as much as the row binds
// variables: 10,000 variables beside 10,000 small functions, 110KB of text,
// took over a minute to read. There is one mapping now, and a set of the
// names hidden by the binders around the term being rewritten.
namespace {
// a constant that says, when the substitution reaches it (constants are
// cloned), how many owners a mapped expression has: one more than it had
// outside if a copy of the mapping is alive at that point
struct MappingProbe : public Unit {
  const ExprPtr* mapped;
  long*          owners;
  MappingProbe(const ExprPtr* mapped, long* owners) : Unit(LexicalAnnotation::null()), mapped(mapped), owners(owners) { }
  Expr* clone() const override {
    *this->owners = this->mapped->use_count();
    return new Unit(la());
  }
};
}

TEST(Matching, renamingRowVariablesDoesNotCopyTheMappingAtBinders) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  VarMapping vm;
  vm["x"] = var("X", la);
  vm["y"] = var("Y", la);
  const ExprPtr mapped = vm["x"];

  long owners = 0;
  const ExprPtr probe(new MappingProbe(&mapped, &owners));
  const auto ownersBelow = [&](const ExprPtr& e) {
    owners = 0;
    substitute(vm, e);
    return owners;
  };

  // (the mapping's own reference and the one held here)
  const long outside = ownersBelow(probe);
  EXPECT_EQ(outside, 2L);

  // below each kind of binder, whether or not it binds a mapped name
  for (const std::string& bound : {std::string("x"), std::string("z")}) {
    EXPECT_EQ(ownersBelow(fn(bound, probe, la)), outside);
    EXPECT_EQ(ownersBelow(let(bound, var("y", la), probe, la)), outside);
    EXPECT_EQ(ownersBelow(ExprPtr(new Unpack(bound, var("y", la), probe, la))), outside);

    LetRec::Bindings lbs;
    lbs.push_back(LetRec::Binding(bound, probe));
    EXPECT_EQ(ownersBelow(ExprPtr(new LetRec(lbs, var("y", la), la))), outside);
    lbs[0].second = var("y", la);
    EXPECT_EQ(ownersBelow(ExprPtr(new LetRec(lbs, probe, la))), outside);

    Case::Bindings cbs;
    cbs.push_back(Case::Binding("a", bound, probe));
    EXPECT_EQ(ownersBelow(ExprPtr(new Case(var("y", la), cbs, la))), outside);
  }
}

TEST(Matching, rowVariablesReboundInResults) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  VarMapping vm;
  vm["x"] = var("X", la);
  vm["y"] = var("Y", la);
  const auto f = [&la](const std::string& a, const std::string& b) { return fncall(var("f", la), list(var(a, la), var(b, la)), la); };

  // each kind of binder hides what it binds, below it and nowhere else
  EXPECT_EQ(show(substitute(vm, f("x", "y"))), show(f("X", "Y")));
  EXPECT_EQ(show(substitute(vm, fn(str::strings("x", "z"), f("x", "y"), la))), show(fn(str::strings("x", "z"), f("x", "Y"), la)));
  EXPECT_EQ(show(substitute(vm, let("x", f("x", "y"), f("x", "y"), la))), show(let("x", f("X", "Y"), f("x", "Y"), la)));
  EXPECT_EQ(show(substitute(vm, ExprPtr(new Unpack("y", f("x", "y"), f("x", "y"), la)))), show(ExprPtr(new Unpack("y", f("X", "Y"), f("X", "y"), la))));

  // (every binding of a letrec, and its body, is in the scope of all its names)
  LetRec::Bindings lbs, rlbs;
  lbs.push_back(LetRec::Binding("x", f("x", "y")));
  lbs.push_back(LetRec::Binding("g", f("x", "y")));
  rlbs.push_back(LetRec::Binding("x", f("x", "Y")));
  rlbs.push_back(LetRec::Binding("g", f("x", "Y")));
  EXPECT_EQ(show(substitute(vm, ExprPtr(new LetRec(lbs, f("x", "y"), la)))), show(ExprPtr(new LetRec(rlbs, f("x", "Y"), la))));

  // (a case branch binds its name in that branch only: not in the variant
  //  switched on, the other branches or the default)
  Case::Bindings cbs, rcbs;
  cbs.push_back(Case::Binding("a", "x", f("x", "y")));
  cbs.push_back(Case::Binding("b", "y", f("x", "y")));
  rcbs.push_back(Case::Binding("a", "x", f("x", "Y")));
  rcbs.push_back(Case::Binding("b", "y", f("X", "y")));
  EXPECT_EQ(show(substitute(vm, ExprPtr(new Case(var("x", la), cbs, f("x", "y"), la)))), show(ExprPtr(new Case(var("X", la), rcbs, f("X", "Y"), la))));

  // (a switch binds nothing)
  Switch::Bindings sbs, rsbs;
  sbs.push_back(Switch::Binding(PrimitivePtr(new Int(1, la)), f("x", "y")));
  rsbs.push_back(Switch::Binding(PrimitivePtr(new Int(1, la)), f("X", "Y")));
  EXPECT_EQ(show(substitute(vm, ExprPtr(new Switch(var("x", la), sbs, f("x", "y"), la)))), show(ExprPtr(new Switch(var("X", la), rsbs, f("X", "Y"), la))));

  // a name bound again twice: leaving the inner binder does not uncover it
  // in the rest of the outer one, and leaving the outer one does
  EXPECT_EQ(show(substitute(vm, fn("x", let("g", fn("x", f("x", "y"), la), f("x", "y"), la), la))), show(fn("x", let("g", fn("x", f("x", "Y"), la), f("x", "Y"), la), la)));
  EXPECT_EQ(show(substitute(vm, ExprPtr(new MkArray(list(fn(str::strings("x", "x"), fn("x", f("x", "y"), la), la), f("x", "y")), la)))),
            show(ExprPtr(new MkArray(list(fn(str::strings("x", "x"), fn("x", f("x", "Y"), la), la), f("X", "Y")), la))));

  // the flag that says whether anything was replaced is not set by a hidden name
  bool mappedAny = false;
  substitute(vm, fn("x", var("x", la), la), &mappedAny);
  EXPECT_FALSE(mappedAny);
  substitute(vm, fn("x", var("y", la), la), &mappedAny);
  EXPECT_TRUE(mappedAny);

  // and as a match reads them
  EXPECT_EQ(c().compileFn<int()>("match 1 2 with | x y -> apply(\\x.x+y, 10)+x")(), 13);
  EXPECT_EQ(c().compileFn<int()>("match 1 2 with | x y -> (let x = x+10 in x+y)+x")(), 14);
  EXPECT_EQ(c().compileFn<int()>("match 1 2 with | x y -> (case (|a=10|::|a:int,b:int|) of |a:x=x+y,b:x=x|)+x")(), 13);
  EXPECT_EQ(c().compileFn<int()>("match 1 2 with | x y -> (case (|a=10|::|a:int,b:int|) of |a:x=(case (|a=20|::|a:int,b:int|) of |a:x=x,b:x=x|)+x+y,b:x=x|)+x")(), 33);
  EXPECT_EQ(c().compileFn<int()>("match 1 2 with | x y where (\\x.x==10)(10) and x==1 -> y | _ _ -> 0")(), 2);
}

// A state of a match that several others lead to is a function of the variables it uses, made
// as the match is read, when a variable named like a global can't be told from the global: it
// is left out of the function's parameters. Where the name is a local variable, the function
// is given it as a parameter when closures are made, which is where local variables are known.
// (It was made a closure instead, which the match can't call: each of these was a type error
// but the first two, which compiled only for as long as an argument of a compiled function was
// not captured by the functions inside it.)
TEST(Matching, StatesUseLocalVariablesNamedLikeGlobals) {
  cc mc;
  mc.define("price", "3");

  const char* m = "match x size with | 1 1 -> size | 2 1 -> size+2 | _ _ -> size+6";
  auto check = [&](int (*f)(int, int)) {
    EXPECT_EQ(f(1, 1), 1);
    EXPECT_EQ(f(2, 1), 3);
    EXPECT_EQ(f(5, 1), 7);
    EXPECT_EQ(f(1, 2), 8);
  };

  // an argument of a compiled function
  check(mc.compileFn<int(int,int)>("x", "size", m));
  check(mc.compileFn<int(int,int)>("x", "price", "match x price with | 1 1 -> price | 2 1 -> price+2 | _ _ -> price+6"));

  // a variable of a 'let', and an argument of a function
  check(mc.compileFn<int(int,int)>("x", "y", std::string("let size = y in ") + m));
  check(mc.compileFn<int(int,int)>("a", "b", std::string("(\\x size.") + m + ")(a, b)"));

  // a match inside a state names its states as the match around it does
  check(mc.compileFn<int(int,int)>("x", "size",
    "match x size with | 1 1 -> (match size x with | 1 1 -> size | 2 1 -> size+2 | _ _ -> size+6) | 2 1 -> size+2 | _ _ -> size+6"));

  // and where the name is the global, it still is
  EXPECT_EQ(mc.compileFn<int(int,int)>("x", "y", "match x y with | 1 1 -> price | 2 1 -> price+2 | _ _ -> price+6")(2, 1), 5);
  EXPECT_EQ(mc.compileFn<long(int,int)>("x", "y", "match x y with | 1 1 -> size(\"a\") | 2 1 -> size(\"ab\")+2 | _ _ -> size(\"abc\")+6")(2, 1), 4L);
}

// The same, where a table of the match is interpreted: the function made for the table is bound
// with the states, and takes nothing from outside of its parameters
TEST(Matching, InterpretedStatesUseLocalVariablesNamedLikeGlobals) {
  cc mc;
  mc.buildInterpretedMatches(true);
  mc.alwaysLowerPrimMatchTables(true);
  mc.define("price", "3L");

  std::string big = "price";
  for (size_t i = 1; i < 40; ++i) { big += "+price"; }
  auto m = [&](const std::string& v) {
    return "match [x] x " + v + " with | [1L] 1L 1L -> price | [1L] 2L 1L -> " + big + " | [_] 1L 1L -> price+1L | [_] 3L 1L -> " + big + "+1L | _ _ _ -> " + big + "+6L";
  };

  // 'price' is the second argument
  auto check = [&](long (*f)(long, long)) {
    EXPECT_EQ(f(1, 1), 1L);
    EXPECT_EQ(f(3, 1), 41L);
    EXPECT_EQ(f(5, 2), 86L);
  };
  check(mc.compileFn<long(long,long)>("x", "y", "let price = y in " + m("y")));
  check(mc.compileFn<long(long,long)>("x", "price", m("price")));

  // and where the name is the global, it still is
  EXPECT_EQ(mc.compileFn<long(long,long)>("x", "y", m("y"))(3, 1), 121L);
  EXPECT_EQ(mc.compileFn<long(long,long)>("x", "y", m("y"))(5, 2), 126L);
}

// The variables that closure conversion passes to the states of a match are counted against
// what a match may pass between its states, as the ones that the match compiler passes are
// (variablesPassedBetweenFoldedStatesAreCharged). The match compiler doesn't count these: it takes a
// variable named like a global for the global. 1,200 states that each had 900 of them added
// compiled, in 14 seconds and 2.5GB.
TEST(Matching, localVariablesPassedToStatesAreCharged) {
  auto compile = [](cc& mc, size_t rows, size_t vars) {
    std::string params, args, sum = "0";
    for (size_t i = 0; i < vars; ++i) {
      const std::string g = "g" + str::from(i);
      params += " " + g;
      args   += ",y";
      sum    += "," + g;
    }
    std::string m = "(\\x y" + params + ".match x y with | 0 0 where x >= 0 -> 0";
    for (size_t i = 1; i < rows; ++i) {
      m += " | " + str::from(i) + " " + str::from(i) + " -> " + str::from(i);
    }
    m += " | _ _ -> sum([" + sum + "]))(x,y" + args + ")";
    return mc.compileFn<int(int,int)>("x", "y", m);
  };

  // within the budget, with the right answers
  // (in 'shadowed', each variable of the match has the name of a global)
  cc plain, shadowed;
  for (size_t i = 0; i < 900; ++i) {
    shadowed.forwardDeclare("g" + str::from(i), qualtype(primty("int")));
  }
  EXPECT_EQ(compile(shadowed, 40, 20)(7, 7), 7);
  EXPECT_EQ(compile(shadowed, 40, 20)(7, 3), 60);
  EXPECT_EQ(compile(plain, 40, 20)(7, 3), 60);

  // and past it, whoever passes them
  EXPECT_EXCEPTION_MSG(compile(plain, 1200, 900),    std::exception, "counting the variables that its shared states pass to each other");
  EXPECT_EXCEPTION_MSG(compile(shadowed, 1200, 900), std::exception, "counting the local variables that its shared states have to be passed");

  // That one is refused before anything is added, by what must be added at the least (a
  // parameter and one argument for each variable of each state). Fewer states pass that, and
  // are refused by the count of what is written: the calls of a state are more than one.
  EXPECT_EXCEPTION_MSG(compile(shadowed, 800, 900), std::exception, "counting the local variables that its shared states have to be passed");

  // and both compilers still work
  EXPECT_EQ(compile(shadowed, 40, 20)(7, 3), 60);
  EXPECT_EQ(compile(plain, 40, 20)(7, 3), 60);
}

// Which strings a regex matches. Each regex below is compiled once and asked
// about strings it should match and strings it should not; what comes back
// names every string it got wrong, so a failure says which regex and string.
//
// (The strings are taken as a list of literals rather than as a vector of
// std::string: built from a braced list in the caller and destroyed there,
// such a vector has GCC 16 report -Wfree-nonheap-object from inside
// std::vector's destructor once it has inlined both.)
static std::string regexMismatches(const std::string &regex,
                                   std::initializer_list<const char *> matching,
                                   std::initializer_list<const char *> others) {
  auto f = c().compileFn<bool(const std::string &)>(
      "x", "match x with | '" + regex + "' -> true | _ -> false");

  std::string bad;
  for (const char *s : matching) {
    if (!f(s)) {
      bad += "'" + regex + "' should match \"" + std::string(s) + "\"; ";
    }
  }
  for (const char *s : others) {
    if (f(s)) {
      bad += "'" + regex + "' should not match \"" + std::string(s) + "\"; ";
    }
  }
  return bad;
}

// Character sets that partly overlap, reachable from one state: in
// '[bc]*[ab]' a 'b' can be another turn of the loop or the last character.
// Determinizing cuts the ranges of every NFA state in a set where any of them
// has a boundary, and the cut of two partly overlapping ranges left their last
// shared character on the range after it -- b-c against a-b came to a and
// b-c, not a, b and c. b-c is not within a-b, so the transition for it left
// out the state after '[ab]' and nothing ending in 'b' matched. Written as
// alternations of single characters the ranges never partly overlap, which is
// why '(b|c)*(a|b)' always worked.
TEST(Matching, regexCharsetsThatPartlyOverlap) {
  EXPECT_EQ(regexMismatches("[bc]*[ab]", {"a", "b", "bb", "cb", "bca", "ccbb"},
                            {"", "c", "bc", "ab", "aa", "bd"}),
            "");
  EXPECT_EQ(regexMismatches("(b|c)*(a|b)", {"a", "b", "bb", "cb", "bca", "ccbb"},
                            {"", "c", "bc", "ab", "aa", "bd"}),
            "");
  EXPECT_EQ(regexMismatches("[^a]*[ab]", {"a", "b", "bb", "xb", "xya", "bbb"},
                            {"", "x", "ab", "aa", "bx"}),
            "");
  EXPECT_EQ(regexMismatches("[b-z]*[a-b]", {"a", "b", "bb", "zb", "bza", "bbb"},
                            {"", "z", "ab", "aa", "bz"}),
            "");

  // the same overlap with the ranges the other way around, and with the
  // shared part at either end or more than one character wide
  EXPECT_EQ(regexMismatches("[ab]*[bc]", {"b", "c", "bb", "ab", "abc", "bbbb"},
                            {"", "a", "ba", "cb", "cc"}),
            "");
  EXPECT_EQ(regexMismatches("[a-m]*[h-z]", {"h", "m", "z", "mm", "ahm", "hhhz"},
                            {"", "a", "ha", "zm", "zz"}),
            "");
  EXPECT_EQ(regexMismatches("[h-z]*[a-m]", {"a", "h", "m", "mm", "zha", "hhhh"},
                            {"", "z", "az", "aa", "mz"}),
            "");
  EXPECT_EQ(regexMismatches("[a-c]*[b-d]*[c-e]", {"c", "e", "cc", "abcde", "ccc", "ad"},
                            {"", "a", "b", "ba", "ea", "dcb"}),
            "");
  EXPECT_EQ(regexMismatches("[0-5]*[3-9]+x?", {"3", "55", "0123456789", "33x", "5x"},
                            {"", "0", "2", "x", "90", "3xx"}),
            "");

  // sets of several ranges each, overlapping at more than one place
  EXPECT_EQ(regexMismatches("[^b]*[^a]", {"b", "c", "ab", "ac", "aaab", "ccc"},
                            {"", "a", "ba", "bb", "aba"}),
            "");
  EXPECT_EQ(regexMismatches("[a-cx-z]*[b-y]", {"b", "y", "ab", "zy", "axm", "cc", "xx"},
                            {"", "a", "z", "ma", "mm"}),
            "");

  // and across the rows of one match, which determinize together
  auto f = c().compileFn<int(const std::string &)>(
      "x", "match x with | '[bc]+' -> 1 | '[ab]+' -> 2 | '[a-d]+' -> 3 | _ -> 0");
  EXPECT_EQ(f("bcb"), 1);
  EXPECT_EQ(f("bb"), 1);
  EXPECT_EQ(f("ab"), 2);
  EXPECT_EQ(f("abc"), 3);
  EXPECT_EQ(f("d"), 3);
  EXPECT_EQ(f("e"), 0);
  EXPECT_EQ(f(""), 0);
}

// the cut itself: every range that comes back is within or apart from each
// range that went in, and together they cover the same keys
TEST(Matching, regexCharRangesAreCutAtEveryBoundary) {
  struct Ord {
    static bool lt(int a, int b) { return a < b; }
    static int pred(int x) { return x - 1; }
    static int succ(int x) { return x + 1; }
  };
  using RM = range_map<int, int, Ord>;
  using Ranges = RM::ranges;

  auto cut = [](const Ranges &lhs, const Ranges &rhs) {
    RM m;
    for (const auto &r : lhs) {
      m.insert(r, 0);
    }
    return m.disjointRanges(rhs);
  };
  auto R = [](int a, int b) { return RM::range(a, b); };

  // partial overlap, each way around
  EXPECT_TRUE(cut({R(2, 3)}, {R(1, 2)}) == Ranges({R(1, 1), R(2, 2), R(3, 3)}));
  EXPECT_TRUE(cut({R(1, 2)}, {R(2, 3)}) == Ranges({R(1, 1), R(2, 2), R(3, 3)}));
  EXPECT_TRUE(cut({R(1, 5)}, {R(3, 9)}) == Ranges({R(1, 2), R(3, 5), R(6, 9)}));
  EXPECT_TRUE(cut({R(3, 9)}, {R(1, 5)}) == Ranges({R(1, 2), R(3, 5), R(6, 9)}));

  // one range overlapping the ends of two
  EXPECT_TRUE(cut({R(1, 4), R(6, 9)}, {R(3, 7)}) ==
              Ranges({R(1, 2), R(3, 4), R(5, 5), R(6, 7), R(8, 9)}));
  EXPECT_TRUE(cut({R(3, 7)}, {R(1, 4), R(6, 9)}) ==
              Ranges({R(1, 2), R(3, 4), R(5, 5), R(6, 7), R(8, 9)}));

  // the cases that were already right stay so
  EXPECT_TRUE(cut({R(1, 9)}, {R(3, 5)}) == Ranges({R(1, 2), R(3, 5), R(6, 9)}));
  EXPECT_TRUE(cut({R(1, 5)}, {R(1, 9)}) == Ranges({R(1, 5), R(6, 9)}));
  EXPECT_TRUE(cut({R(1, 9)}, {R(5, 9)}) == Ranges({R(1, 4), R(5, 9)}));
  EXPECT_TRUE(cut({R(1, 2)}, {R(4, 5)}) == Ranges({R(1, 2), R(4, 5)}));
  EXPECT_TRUE(cut({R(1, 2)}, {R(1, 2)}) == Ranges({R(1, 2)}));
}

// A ')' with no '(' before it closes a group around everything read so far,
// so 'a)*b)*' is '((a)*b)*': a loop whose body begins with a loop. The two
// loops came back to one state, and from it the inner loop could be taken and
// the outer one left without the 'b' between them, so that "a" matched.
TEST(Matching, regexLoopThatBeginsWithALoop) {
  EXPECT_EQ(regexMismatches("a)*b)*", {"", "b", "ab", "aab", "bab", "abaab"}, {"a", "aa", "ba", "aba", "c"}), "");
  EXPECT_EQ(regexMismatches("((a)*b)*", {"", "b", "ab", "aab", "bab", "abaab"}, {"a", "aa", "ba", "aba", "c"}), "");
  EXPECT_EQ(regexMismatches("a)*b)*c", {"c", "bc", "abc", "aabbc"}, {"", "ac", "aac", "abac"}), "");
  EXPECT_EQ(regexMismatches("a)*b)*c)*", {"", "c", "bc", "abcc", "aabbcabc"}, {"a", "b", "ab", "ac", "abca"}), "");
  EXPECT_EQ(regexMismatches("[ab])*c)+", {"c", "ac", "abc", "cc", "bacc"}, {"", "a", "ab", "ca", "acb"}), "");
}

// A loop whose body can match nothing: the body's last state goes back to the
// loop's by an eps edge and the loop's goes into the body by another, which
// is a cycle of eps edges. The closure of a state on such a cycle used to be
// whatever its successors had been given by the time it was combined, and the
// one that led to it had been given nothing yet. So in '(a*)*' the inner
// loop's state closed over the outer loop's but not over the accept state
// after it, and no string with an 'a' in it matched.
TEST(Matching, regexLoopsOverBodiesThatCanBeEmpty) {
  EXPECT_EQ(regexMismatches("(a*)*", {"", "a", "aaa"}, {"b", "ab", "ba"}), "");
  EXPECT_EQ(regexMismatches("(a*)+", {"", "a", "aaa"}, {"b", "ab", "ba"}), "");
  EXPECT_EQ(regexMismatches("(a?)*", {"", "a", "aaa"}, {"b", "ab", "ba"}), "");
  EXPECT_EQ(regexMismatches("(a*b*)*", {"", "a", "b", "abba", "bbaab"}, {"c", "abc", "cab"}), "");
  EXPECT_EQ(regexMismatches("(a*|b)*c", {"c", "ac", "bc", "abbac"}, {"", "a", "ca", "abd"}), "");
  EXPECT_EQ(regexMismatches("((a*)*)*b", {"b", "ab", "aaab"}, {"", "a", "ba", "bb"}), "");
  EXPECT_EQ(regexMismatches("x(a*)*y", {"xy", "xay", "xaaay"}, {"", "x", "xa", "xby", "xyy"}), "");
  EXPECT_EQ(regexMismatches("(a?b?c?)*", {"", "a", "cba", "abcabc", "ccc"}, {"d", "abd"}), "");
  EXPECT_EQ(regexMismatches("(a*)*(b*)*", {"", "a", "b", "aabb"}, {"ba", "aba", "c"}), "");

  // with captures in the loop
  auto f = c().compileFn<long(const std::string &)>(
      "x", "match x with | '(?<v>(a*)*)b' -> length(v) | _ -> -1L");
  EXPECT_EQ(f("aaab"), 3L);
  EXPECT_EQ(f("b"), 0L);
  EXPECT_EQ(f("aaa"), -1L);

  // a loop over a group that ends in a loop, whose first sets overlap what
  // follows them
  EXPECT_EQ(regexMismatches("([ab][^b][^a]*)+", {"aa", "ba", "aab", "aaba", "axbbbx", "aabab"},
                            {"", "a", "ab", "abb", "caa", "aaa"}),
            "");
}

// A cycle of eps edges can be as long as the regex: every state on it has the
// same closure, the whole cycle and what follows it. They share one set, so a
// long cycle costs its length and not the square of it. A loop over 'a' or
// any of 800 empty alternatives is such a cycle, of about 1,600 states:
// shared, its closure counts under 5,000 of the closure budget's two million,
// and held once for each state on it, it would be 2.5 million and refused.
TEST(Matching, regexLongEpsCycleIsCheap) {
  const std::string loop = "(a" + repeated("|", 800) + ")*";
  EXPECT_EQ(regexMismatches(loop + "b", {"b", "ab", "aaaab"},
                            {"", "a", "ba", "abb"}),
            "");
}

// freeVars made a set of names at every node of an expression and merged the
// sets on the way up, so each name was copied once for every level of nesting
// above it. The match compiler asks for the free variables of every state it
// folds into a function, while the match is being parsed, so a match over
// many names under deep nesting was slow to read. It is one walk now, which
// adds names to one set and counts the binders around the point it is at.
// The set it returns must be the same one for every expression: the way it
// was worked out before is kept here to compare against.
namespace {
struct FreeVarsAsBefore : public switchExprC<VarSet> {
  VarSet of(const ExprPtr& e) const { return switchOf(e, *this); }

  VarSet withConst(const Expr*)        const override { return VarSet(); }
  VarSet with     (const Var* v)       const override { return toSet(list(v->value())); }
  VarSet with     (const Let* v)       const override { return setUnion(list(of(v->varExpr()), setDifference(of(v->bodyExpr()), toSet(list(v->var()))))); }
  VarSet with     (const Fn* v)        const override { return setDifference(of(v->body()), toSet(v->varNames())); }
  VarSet with     (const App* v)       const override { return setUnion(cons(of(v->fn()), switchOf(v->args(), *this))); }
  VarSet with     (const Assign* v)    const override { return setUnion(list(of(v->left()), of(v->right()))); }
  VarSet with     (const MkArray* v)   const override { return setUnion(switchOf(v->values(), *this)); }
  VarSet with     (const MkVariant* v) const override { return of(v->value()); }
  VarSet with     (const MkRecord* v)  const override { return setUnion(switchOf(exprs(v->fields()), *this)); }
  VarSet with     (const AIndex* v)    const override { return setUnion(list(of(v->array()), of(v->index()))); }
  VarSet with     (const Proj* v)      const override { return of(v->record()); }
  VarSet with     (const Assump* v)    const override { return of(v->expr()); }
  VarSet with     (const Pack* v)      const override { return of(v->expr()); }
  VarSet with     (const Unpack* v)    const override { return setUnion(list(of(v->package()), setDifference(of(v->expr()), toSet(list(v->varName()))))); }

  VarSet with(const LetRec* v) const override {
    std::vector<VarSet> fvs;
    str::set            vns = toSet(v->varNames());

    for (const auto& b : v->bindings()) {
      fvs.push_back(setDifference(of(b.second), vns));
    }
    fvs.push_back(setDifference(of(v->bodyExpr()), vns));

    return setUnion(fvs);
  }

  VarSet with(const Case* v) const override {
    std::vector<VarSet> fvs;
    fvs.push_back(of(v->variant()));
    for (const auto& b : v->bindings()) {
      fvs.push_back(setDifference(of(b.exp), toSet(list(b.vname))));
    }
    if (v->defaultExpr().get() != nullptr) {
      fvs.push_back(of(v->defaultExpr()));
    }
    return setUnion(fvs);
  }

  VarSet with(const Switch* v) const override {
    std::vector<VarSet> fvs;
    fvs.push_back(of(v->expr()));
    for (const auto& sb : v->bindings()) {
      fvs.push_back(of(sb.exp));
    }
    if (v->defaultExpr()) {
      fvs.push_back(of(v->defaultExpr()));
    }
    return setUnion(fvs);
  }
};

// the free variables of an expression, written "a b c" (in the set's order),
// or a complaint if they aren't what they were worked out to be before
std::string freeVarsOf(const ExprPtr& e) {
  const VarSet now    = freeVars(e);
  const VarSet before = FreeVarsAsBefore().of(e);
  if (now != before || freeVars(*e) != before) {
    return "differs from before: '" + str::cdelim(str::seq(now.begin(), now.end()), " ") + "' was '" + str::cdelim(str::seq(before.begin(), before.end()), " ") + "'";
  }
  return str::cdelim(str::seq(now.begin(), now.end()), " ");
}

// f(args...)
ExprPtr callOf(const std::string& f, const str::seq& args) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  Exprs as;
  for (const auto& a : args) {
    as.push_back(var(a, la));
  }
  return ExprPtr(new App(var(f, la), as, la));
}
}

TEST(Matching, freeVarsOfEachKindOfExpression) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  const auto ref = [&](const std::string& n) { return var(n, la); };

  // terms that bind nothing
  EXPECT_EQ(freeVarsOf(constant(1, la)), "");
  EXPECT_EQ(freeVarsOf(mktunit(la)), "");
  EXPECT_EQ(freeVarsOf(ref("x")), "x");
  EXPECT_EQ(freeVarsOf(callOf("f", str::strings("b", "a", "b"))), "a b f");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Assign(ref("l"), ref("r"), la))), "l r");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(ref("b"), ref("a"), constant(2, la)), la))), "a b");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkVariant("c", ref("x"), la))), "x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new AIndex(ref("xs"), ref("i"), la))), "i xs");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Proj(ref("r"), "fld", la))), "r");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Assump(ref("x"), qualtype(primty("int")), la))), "x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Pack(ref("x"), la))), "x");

  MkRecord::FieldDefs fds;
  fds.push_back(MkRecord::FieldDef("p", ref("y")));
  fds.push_back(MkRecord::FieldDef("q", ref("x")));
  fds.push_back(MkRecord::FieldDef("y", constant(1, la)));
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkRecord(fds, la))), "x y");

  // a switch binds nothing, in its rows or its default
  Switch::Bindings sbs;
  sbs.push_back(Switch::Binding(PrimitivePtr(new Int(1, la)), ref("a")));
  sbs.push_back(Switch::Binding(PrimitivePtr(new Int(2, la)), ref("b")));
  EXPECT_EQ(freeVarsOf(ExprPtr(new Switch(ref("s"), sbs, ref("d"), la))), "a b d s");

  // (a switch on unit needs no default)
  Switch::Bindings usbs;
  usbs.push_back(Switch::Binding(PrimitivePtr(new Unit(la)), ref("a")));
  EXPECT_EQ(freeVarsOf(ExprPtr(new Switch(ref("s"), usbs, la))), "a s");

  // a function binds its arguments in its body
  EXPECT_EQ(freeVarsOf(fn("x", callOf("f", str::strings("x", "y")), la)), "f y");
  EXPECT_EQ(freeVarsOf(fn(str::strings("x", "y"), callOf("f", str::strings("x", "y")), la)), "f");
  EXPECT_EQ(freeVarsOf(fn(str::strings("x", "x"), callOf("f", str::strings("x")), la)), "f");
  EXPECT_EQ(freeVarsOf(fn(str::seq(), ref("x"), la)), "x");

  // a let binds its name in its body, not in the expression it is bound to
  EXPECT_EQ(freeVarsOf(ExprPtr(new Let("x", ref("y"), callOf("f", str::strings("x")), la))), "f y");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Let("x", ref("x"), ref("x"), la))), "x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Let("x", ref("x"), ref("y"), la))), "x y");

  // an unpack binds its name in its body, not in the package
  EXPECT_EQ(freeVarsOf(ExprPtr(new Unpack("x", ref("p"), callOf("f", str::strings("x")), la))), "f p");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Unpack("x", ref("x"), ref("x"), la))), "x");

  // a letrec binds all of its names in all of its bound expressions and its body
  LetRec::Bindings lbs;
  lbs.push_back(LetRec::Binding("even", fn("n", callOf("odd", str::strings("n", "k")), la)));
  lbs.push_back(LetRec::Binding("odd", fn("n", callOf("even", str::strings("n", "odd")), la)));
  EXPECT_EQ(freeVarsOf(ExprPtr(new LetRec(lbs, callOf("even", str::strings("odd", "z")), la))), "k z");
  lbs.push_back(LetRec::Binding("even", ref("n")));
  EXPECT_EQ(freeVarsOf(ExprPtr(new LetRec(lbs, ref("even"), la))), "k n");
  EXPECT_EQ(freeVarsOf(ExprPtr(new LetRec(LetRec::Bindings(), ref("even"), la))), "even");

  // a case row binds its name in its own result: not in the variant, another row or the default
  Case::Bindings cbs;
  cbs.push_back(Case::Binding("a", "x", callOf("f", str::strings("x", "y"))));
  cbs.push_back(Case::Binding("b", "y", callOf("g", str::strings("x", "y"))));
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("x"), cbs, la))), "f g x y");
  cbs[1].exp = ref("y");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, la))), "f v y");
  cbs[0].exp = ref("x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, la))), "v");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, ref("x"), la))), "v x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, callOf("x", str::strings("y")), la))), "v x y");
}

TEST(Matching, freeVarsWhereNamesAreBoundMoreThanOnce) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  const auto ref = [&](const std::string& n) { return var(n, la); };

  // a name stays bound after a binder for it inside its scope is left:
  //   \x.f((\x.x)(x), x)
  const ExprPtr inner = ExprPtr(new App(fn("x", ref("x"), la), list(ref("x")), la));
  EXPECT_EQ(freeVarsOf(fn("x", ExprPtr(new App(ref("f"), list(inner, ref("x")), la)), la)), "f");

  // and is free again after the outermost binder for it is left:
  //   g(\x.let x = x in x, x)
  const ExprPtr rebound = fn("x", ExprPtr(new Let("x", ref("x"), ref("x"), la)), la);
  EXPECT_EQ(freeVarsOf(ExprPtr(new App(ref("g"), list(rebound, ref("x")), la))), "g x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new App(ref("g"), list(ref("x"), rebound), la))), "g x");

  // bound in one argument and free in the next (in either order)
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(fn("a", ref("a"), la), ref("a")), la))), "a");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(ref("a"), fn("a", ref("a"), la)), la))), "a");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(fn("a", ref("a"), la), fn("a", ref("b"), la)), la))), "b");

  // every kind of binder for one name, each inside the last, around a use of it
  //   \x.let x = x in unpack x = x in letrec x = x in case x of |a=x.x
  Case::Bindings cbs;
  cbs.push_back(Case::Binding("a", "x", ref("x")));
  LetRec::Bindings lbs;
  lbs.push_back(LetRec::Binding("x", ref("x")));
  const ExprPtr nest =
    ExprPtr(new Let("x", ref("x"),
      ExprPtr(new Unpack("x", ref("x"),
        ExprPtr(new LetRec(lbs,
          ExprPtr(new Case(ref("x"), cbs, la)), la)), la)), la));
  EXPECT_EQ(freeVarsOf(nest), "x");
  EXPECT_EQ(freeVarsOf(fn("x", nest, la)), "");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(fn("x", nest, la), nest), la))), "x");

  // a let whose bound expression binds the same name and whose body uses another
  EXPECT_EQ(freeVarsOf(ExprPtr(new Let("x", fn("y", callOf("x", str::strings("y")), la), callOf("x", str::strings("y")), la))), "x y");

  // a chain of lets, each using the one before and a name of its own:
  //   let v0 = f(u0, v0) in let v1 = f(u1, v0) in ... f(u300, v299)
  // (the first refers to its own name, which is free there)
  const size_t levels = 300;
  ExprPtr chain = callOf("f", str::strings("u" + str::from(levels), "v" + str::from(levels - 1)));
  std::string expected = "f";
  for (size_t i = levels; i-- > 0;) {
    chain = ExprPtr(new Let("v" + str::from(i), callOf("f", str::strings("u" + str::from(i), "v" + str::from(i == 0 ? 0 : i - 1))), chain, la));
  }
  VarSet names;
  names.insert("f");
  names.insert("v0");
  for (size_t i = 0; i <= levels; ++i) {
    names.insert("u" + str::from(i));
  }
  EXPECT_EQ(freeVarsOf(chain), str::cdelim(str::seq(names.begin(), names.end()), " "));
}

TEST(Matching, freeVarsWhereABinderRepeatsANameOrNamesNothing) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  const auto ref = [&](const std::string& n) { return var(n, la); };

  // a binder that gives one name twice binds it no longer than its own scope:
  //   [\x x.x, x]
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(fn(str::strings("x", "x"), ref("x"), la), ref("x")), la))), "x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(ref("x"), fn(str::strings("x", "x"), ref("x"), la)), la))), "x");

  //   [letrec x = 1; x = 2 in x, x]
  LetRec::Bindings lbs;
  lbs.push_back(LetRec::Binding("x", constant(1, la)));
  lbs.push_back(LetRec::Binding("x", constant(2, la)));
  const ExprPtr twice(new LetRec(lbs, ref("x"), la));
  EXPECT_EQ(freeVarsOf(twice), "");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(twice, ref("x")), la))), "x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new MkArray(list(ref("x"), twice), la))), "x");

  // the empty name is a name like any other, bound or free
  //   \"".""
  EXPECT_TRUE(freeVars(fn("", ref(""), la)).empty());
  EXPECT_EQ(freeVarsOf(fn("", ref(""), la)), "");

  //   [\"".y, ""]
  const ExprPtr unnamed(new MkArray(list(fn("", ref("y"), la), ref("")), la));
  VarSet both;
  both.insert("");
  both.insert("y");
  EXPECT_TRUE(freeVars(unnamed) == both);
  EXPECT_EQ(freeVarsOf(unnamed), " y");
  EXPECT_TRUE(freeVars(ref("")).count("") == 1);
}

// Text is matched by its length as well as by its characters. The characters
// are compared eight at a time, padded with zeros, up to the longest pattern,
// so without the length "ab" matched any text that went on from "ab" with a
// zero character.
TEST(Matching, TextIsMatchedByItsLengthToo) {
  EXPECT_EQ(c().compileFn<int()>("match \"ab\" with | \"ab\" -> 1 | _ -> 0")(), 1);
  EXPECT_EQ(c().compileFn<int()>("match \"ab\\0\" with | \"ab\" -> 1 | _ -> 0")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"ab\\0\\0\\0\\0\\0\\0zzzz\" with | \"ab\" -> 1 | _ -> 0")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"\\0\" with | \"\" -> 1 | _ -> 0")(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"\" with | \"\" -> 1 | _ -> 0")(), 1);

  // a text and the same with a zero character after it are two patterns
  const std::string m = " with | \"ab\" -> 1 | \"ab\\0\" -> 2 | _ -> 0";
  EXPECT_EQ(c().compileFn<int()>("match \"ab\"" + m)(), 1);
  EXPECT_EQ(c().compileFn<int()>("match \"ab\\0\"" + m)(), 2);
  EXPECT_EQ(c().compileFn<int()>("match \"ab\\0\\0\"" + m)(), 0);

  // as long as the patterns, and longer
  const std::string l = " with | \"abcdefghijklmnop\" -> 1 | \"abcdefghijklmno\" -> 2 | _ -> 0";
  EXPECT_EQ(c().compileFn<int()>("match \"abcdefghijklmnop\"" + l)(), 1);
  EXPECT_EQ(c().compileFn<int()>("match \"abcdefghijklmno\"" + l)(), 2);
  EXPECT_EQ(c().compileFn<int()>("match \"abcdefghijklmnopq\"" + l)(), 0);
  EXPECT_EQ(c().compileFn<int()>("match \"abcdefghijklmno\\0\"" + l)(), 0);
}

// Text matched inside a variant, in a table whose first row for that
// constructor takes any variant: the text is loaded under the name the rows
// that match on it test, not under the variant's.
TEST(Matching, TextInAVariantIsMatchedAfterARowThatTakesAnyVariant) {
  const std::string m =
    "match x v with | _ |c1=_| -> 0 | 2 _ -> 1 | _ |c2=\"b\"| -> 3 | _ |c2=\"abcdefghij\"| -> 4 | _ _ -> 5";
  auto f = [&](const std::string& x, const std::string& v) {
    return c().compileFn<int()>("(\\x v." + m + ")(" + x + ", " + v + " :: |c1:int, c2:[char]|)")();
  };
  EXPECT_EQ(f("0", "|c1=7|"), 0);
  EXPECT_EQ(f("2", "|c2=\"b\"|"), 1);
  EXPECT_EQ(f("1", "|c2=\"b\"|"), 3);
  EXPECT_EQ(f("1", "|c2=\"abcdefghij\"|"), 4);
  EXPECT_EQ(f("1", "|c2=\"abcdefghiz\"|"), 5);
  EXPECT_EQ(f("1", "|c2=\"\"|"), 5);
}

// a use of a bound name is not free wherever it is below the binder: once
// for each kind of term that has terms inside it (a call is used throughout
// the tests above), with a free name beside it
TEST(Matching, freeVarsBelowABinderThroughEachKindOfTerm) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  const auto ref = [&](const std::string& n) { return var(n, la); };
  // \x.e, which should leave just "y" (or nothing) of what e uses
  const auto below = [&](const ExprPtr& e) { return freeVarsOf(fn("x", e, la)); };

  EXPECT_EQ(below(ExprPtr(new Assign(ref("x"), ref("y"), la))), "y");
  EXPECT_EQ(below(ExprPtr(new Assign(ref("y"), ref("x"), la))), "y");
  EXPECT_EQ(below(ExprPtr(new AIndex(ref("x"), ref("y"), la))), "y");
  EXPECT_EQ(below(ExprPtr(new AIndex(ref("y"), ref("x"), la))), "y");
  EXPECT_EQ(below(ExprPtr(new Proj(ref("x"), "fld", la))), "");
  EXPECT_EQ(below(ExprPtr(new MkVariant("c", ref("x"), la))), "");
  EXPECT_EQ(below(ExprPtr(new Assump(ref("x"), qualtype(primty("int")), la))), "");
  EXPECT_EQ(below(ExprPtr(new Pack(ref("x"), la))), "");
  EXPECT_EQ(below(ExprPtr(new MkArray(list(ref("x"), ref("y"), ref("x")), la))), "y");

  MkRecord::FieldDefs fds;
  fds.push_back(MkRecord::FieldDef("p", ref("x")));
  fds.push_back(MkRecord::FieldDef("q", ref("y")));
  fds.push_back(MkRecord::FieldDef("r", ref("x")));
  EXPECT_EQ(below(ExprPtr(new MkRecord(fds, la))), "y");

  // a switch: the value switched on, a row, the default, and with no default
  Switch::Bindings xrow, yrow;
  xrow.push_back(Switch::Binding(PrimitivePtr(new Int(1, la)), ref("x")));
  yrow.push_back(Switch::Binding(PrimitivePtr(new Int(1, la)), ref("y")));
  EXPECT_EQ(below(ExprPtr(new Switch(ref("x"), yrow, ref("y"), la))), "y");
  EXPECT_EQ(below(ExprPtr(new Switch(ref("y"), xrow, ref("y"), la))), "y");
  EXPECT_EQ(below(ExprPtr(new Switch(ref("y"), yrow, ref("x"), la))), "y");
  EXPECT_EQ(below(ExprPtr(new Switch(ref("x"), xrow, ref("x"), la))), "");

  Switch::Bindings uxrow;
  uxrow.push_back(Switch::Binding(PrimitivePtr(new Unit(la)), ref("x")));
  EXPECT_EQ(below(ExprPtr(new Switch(ref("y"), uxrow, la))), "y");
  EXPECT_EQ(below(ExprPtr(new Switch(ref("x"), uxrow, la))), "");

  // and the binders, where the name is not bound again
  EXPECT_EQ(below(ExprPtr(new Let("z", ref("x"), callOf("y", str::strings("x", "z")), la))), "y");
  EXPECT_EQ(below(ExprPtr(new Unpack("z", ref("x"), callOf("y", str::strings("x", "z")), la))), "y");
  EXPECT_EQ(below(fn("z", callOf("y", str::strings("x", "z")), la)), "y");

  LetRec::Bindings lbs;
  lbs.push_back(LetRec::Binding("z", callOf("z", str::strings("x"))));
  EXPECT_EQ(below(ExprPtr(new LetRec(lbs, callOf("y", str::strings("x", "z")), la))), "y");

  Case::Bindings cbs;
  cbs.push_back(Case::Binding("a", "z", callOf("y", str::strings("x", "z"))));
  EXPECT_EQ(below(ExprPtr(new Case(ref("x"), cbs, ref("x"), la))), "y");
}

// a case row binds its name for itself alone: a row that binds x and another
// that uses x (which is not the variant either)
TEST(Matching, freeVarsOfACaseRowAreNotBoundByAnotherRow) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  const auto ref = [&](const std::string& n) { return var(n, la); };

  Case::Bindings cbs;
  cbs.push_back(Case::Binding("a", "x", ref("x")));
  cbs.push_back(Case::Binding("b", "y", ref("y")));
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, la))), "v");

  // (after the row that binds it, and before it)
  cbs[1].exp = ref("x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, la))), "v x");
  std::swap(cbs[0], cbs[1]);
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, la))), "v x");

  // (and where the other row binds the name that this one does and uses x)
  cbs[0].vname = "x";
  cbs[0].exp   = ref("x");
  EXPECT_EQ(freeVarsOf(ExprPtr(new Case(ref("v"), cbs, la))), "v");
}

// the same for what the reader and the compiler make of some source text:
// matches are lowered to lets, cases, switches and state functions as they
// are read, and closures to packages when types are inferred
TEST(Matching, freeVarsOfReadExpressionsAreAsBefore) {
  // (the first three are only read: "z" is not defined, and the array matches
  //  are not given a type as they are written here)
  const char* const sources[] = {
    "\\x y.x + y + z",
    "match (1, [2, 3]) with | (1, [a, b]) -> a + b | (x, _) -> x",
    "match [1, 2, 3] with | [1, x, y] where x < y -> x + y | [n, _, _] -> n | _ -> 0",
    "let x = 1; y = x + 1 in \\z.x + y + z",
    "(\\f xs.[f(x) | x <- xs])(\\x.x * 2, [1, 2, 3])",
    "match 'b' 2 with | 'a' 1 -> 0 | 'b' n -> n | c n -> if c == 'z' then 1 else n",
    "match 1 2 with | 1 1 -> 0 | _ _ -> match 3 4 with | 3 x -> x | y _ -> (match y with | 3 -> 1 | z -> z + y)",
    "(\\v.(case v of |0:x=x + 1, 1:y=if y then 1 else 0|))(|0=3|::int+bool)",
    "let k = 3 in map(\\x.x + 1, [k, 2])",
    "do { x = 1; y = x + 1; return (x, y) }",
    "{a = 1, b = \\x.x + 1}.b(2)",
  };
  const size_t count = sizeof(sources) / sizeof(sources[0]);

  size_t freeSomewhere = 0;
  for (size_t i = 0; i < count; ++i) {
    const ExprPtr read = c().readExpr(sources[i]);
    const std::string names = freeVarsOf(read);
    EXPECT_TRUE(names.find("differs") == std::string::npos);
    freeSomewhere += names.empty() ? 0 : 1;

    if (i >= 3) {
      EXPECT_TRUE(freeVarsOf(c().unsweetenExpression(read)).find("differs") == std::string::npos);
    }
  }
  // (they all use at least an operator)
  EXPECT_EQ(freeSomewhere, count);

  // 10 matches, each inside the last row of the one before, read and compile
  std::string nested = "0";
  for (size_t i = 0; i < 10; ++i) {
    nested = "(match x y with | 1 " + str::from(i) + " -> x | a b -> a + b + " + nested + ")";
  }
  EXPECT_EQ(c().compileFn<int(int, int)>("x", "y", nested)(1, 9), 1);
  EXPECT_EQ(c().compileFn<int(int, int)>("x", "y", nested)(2, 3), 10 * 5);
}

TEST(Matching, RowsThatTestDifferentValuesAreDifferentRows) {
  // with the first row gone (the second value is not 2), what is left of the
  // second row is "the first value is 0, the third is (1, 0)". Once the first
  // value is found to be 0 and the third to start with 1, the table left is
  // "0 -> 1 | _ -> 5" on the last number: the same patterns as the table
  // "0 -> 1 | _ -> 5" on the first value, which is another table
  EXPECT_EQ(c().compileFn<int()>("match (0, 3, (1, 2)) with | (_, 2, (2, 2)) -> 0 | (0, _, (1, 0)) -> 1 | _ -> 5")(), 5);
  EXPECT_EQ(c().compileFn<int()>("match (0, 3, (1, 0)) with | (_, 2, (2, 2)) -> 0 | (0, _, (1, 0)) -> 1 | _ -> 5")(), 1);
  EXPECT_EQ(c().compileFn<int()>("match (7, 3, (1, 0)) with | (_, 2, (2, 2)) -> 0 | (0, _, (1, 0)) -> 1 | _ -> 5")(), 5);
  EXPECT_EQ(c().compileFn<int()>("match (0, 2, (2, 2)) with | (_, 2, (2, 2)) -> 0 | (0, _, (1, 0)) -> 1 | _ -> 5")(), 0);

  // the same through a function, so that nothing is known of the value when the match is compiled
  auto f = c().compileFn<int(int, int, int, int)>("a", "b", "x", "y",
    "match (a, b, (x, y)) with | (_, 2, (2, 2)) -> 0 | (0, _, (1, 0)) -> 1 | _ -> 5");
  for (int a = 0; a < 3; ++a) {
    for (int b = 1; b < 4; ++b) {
      for (int x = 0; x < 3; ++x) {
        for (int y = 0; y < 3; ++y) {
          const int expect = (b == 2 && x == 2 && y == 2) ? 0 : (a == 0 && x == 1 && y == 0) ? 1 : 5;
          EXPECT_EQ(f(a, b, x, y), expect);
        }
      }
    }
  }
}

TEST(Matching, epsClosureOfACycleIsSharedByItsStates) {
  // 0 -> 1 -> 2 -> 1, 2 -> 3, and 4 by itself: the states of the cycle reach
  // each other and what the cycle leads to, whichever of them was reached first
  std::vector<std::set<uint32_t>> eps(5);
  eps[0].insert(1);
  eps[1].insert(2);
  eps[2].insert(1);
  eps[2].insert(3);
  const std::vector<std::set<uint32_t>> c = epsClosureOf(eps);
  EXPECT_EQ(c.size(), size_t(5));
  EXPECT_TRUE(c[0] == std::set<uint32_t>({0, 1, 2, 3}));
  EXPECT_TRUE(c[1] == std::set<uint32_t>({1, 2, 3}));
  EXPECT_TRUE(c[2] == std::set<uint32_t>({1, 2, 3}));
  EXPECT_TRUE(c[3] == std::set<uint32_t>({3}));
  EXPECT_TRUE(c[4] == std::set<uint32_t>({4}));
}
