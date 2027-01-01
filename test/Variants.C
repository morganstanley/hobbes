
#include <hobbes/hobbes.H>
#include <algorithm>
#include <cstring>
#include <hobbes/lang/preds/consvariant.H>
#include "test.H"

using namespace hobbes;

extern const char leftLBL[];
extern const char rightLBL[];
using leftCtor = label<leftLBL, int>;
using rightCtor = label<rightLBL, double>;
const char leftLBL[] = "left";
const char rightLBL[] = "right";

int intCastVariant(const variant<leftCtor, rightCtor>* bv) {
  if (const auto* lv = bv->get<leftCtor>()) {
    return lv->value;
  } else {
    return static_cast<int>(bv->get<rightCtor>()->value);
  }
}

int sumCtorID(const variant<char, unsigned char>* bv) {
  if (bv->get<char>() != nullptr) {
    return 0;
  } else {
    return 1;
  }
}

static cc& c() {
  static cc x;
  static bool i = false;
  if (!i) {
    x.bind("intCastVariant", &intCastVariant);
    x.bind("sumCtorID",      &sumCtorID);

    i = true;
  }
  return x;
}

TEST(Variants, Basic) {
  EXPECT_EQ(c().compileFn<int()>("case |x=1| of |x=x+1,y=y|")(), 2);
  EXPECT_EQ(c().compileFn<int()>("case (\\x.|x=x|)(100) of |x=x|")(), 100);
  EXPECT_EQ(c().compileFn<int()>("case (\\x.|p=(x,x*x)|)(9) of |p=p.1|")(), 81);
  EXPECT_EQ(c().compileFn<int()>("(\\v.(case v of |0:x=x| default 2))(|1='c'|::int+char)")(), 2);
}

TEST(Variants, NoDuplicateConstructorNames) {
  bool introExn = false;
  try {
    c().compileFn<void()>("print(|foo=1|::|foo:int,foo:[char]|)");
  } catch (std::exception&) {
    introExn = true;
  }
  EXPECT_TRUE( introExn && "Expected rejection of variant introduction with duplicate constructor names" );
}

TEST(Variants, Destruct) {
  EXPECT_TRUE(c().compileFn<bool()>("show(|foo=9|::|foo:int,bar:double,baz:short|) == \"|foo=9|\"")());
}

TEST(Variants, Arrays) {
  EXPECT_TRUE(c().compileFn<bool()>("show([|0=(4,5,6)|::(int*int*int)+(int*int), |0=(7,8,9)|, |1=(25,25)|]) == \"[|0=(4, 5, 6)|, |0=(7, 8, 9)|, |1=(25, 25)|]\"")());
  EXPECT_EQ(c().compileFn<int()>("variantSplit([|a|::|a:(),b:int|,|b=99|][0], toClosure(\\x.0), toClosure(\\x.1))")(), 0);
}

TEST(Variants, Binding) {
  EXPECT_EQ(c().compileFn<int()>("intCastVariant(|left=42|)")(), 42);
  EXPECT_EQ(c().compileFn<int()>("intCastVariant(|right=88.8|)")(), 88);
  EXPECT_EQ(c().compileFn<int()>("sumCtorID(|0='c'|)")(), 0);
  EXPECT_EQ(c().compileFn<int()>("sumCtorID(|1=0Xde|)")(), 1);
}

TEST(Variants, MemoryLayout) {
  typedef unsigned char uuid[16];

  using MChar = variant<unit, char>;
  using MUuid = variant<unit, uuid>;

  EXPECT_EQ(sizeof(MChar), sizeOf(lift<const MChar*>::type(nulltdb)));
  EXPECT_EQ(sizeof(MUuid), sizeOf(lift<const MUuid*>::type(nulltdb)));
}

DEFINE_ENUM(Color,
  (Red),
  (Green),
  (Blue)
);

DEFINE_PACKED_ENUM(PColor, uint8_t, (Red), (Green), (Blue));

TEST(Variants, Enums) {
  Color red   = Color::Red();
  Color green = Color::Green();
  Color blue  = Color::Blue();

  EXPECT_EQ((c().compileFn<int(const Color*)>("x", "case x of |Red=0,Green=1,Blue=2|")(&red)),   0);
  EXPECT_EQ((c().compileFn<int(const Color*)>("x", "case x of |Red=0,Green=1,Blue=2|")(&green)), 1);
  EXPECT_EQ((c().compileFn<int(const Color*)>("x", "case x of |Red=0,Green=1,Blue=2|")(&blue)),  2);

  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*(PColor pc)>("x", "show(x)")(PColor::Red()))), "|Red|");
}

DEFINE_VARIANT(Item,
  (vehicle, int),
  (food, float)
);

TEST(Variants, VariantRecord) {
  Item aVehicle = Item::vehicle(123);
  Item aFood = Item::food(321.123);

  EXPECT_EQ((c().compileFn<int(const Item*)>("x", "match x with | |vehicle=v| -> v | |food=_| -> 321")(&aVehicle)), 123);
  EXPECT_EQ((c().compileFn<int(const Item*)>("x", "match x with | |vehicle=v| -> v | |food=_| -> 321")(&aFood)), 321);
}

TEST(Variants, WithFunctions) {
  EXPECT_TRUE(c().compileFn<bool()>("either((\\|1=f|.f(1L,0L))(just(if (0 > 0) then llt else lgt)), false, id)")());
}

using BadT = variant<unit, std::pair<const char *, size_t> *>;
TEST(Variants, DontLiftInlineRefs) {
  EXPECT_NEQ(show(lift<const BadT*>::type(c())), "(() + (<char> * long))");
}

TEST(Variants, Generic) {
  EXPECT_TRUE(c().compileFn<bool()>("variantApp(|car=6L|::|car:long,house:[char],dog:double|,{car=toClosure(\\x.x+x*x),house=toClosure(length),dog=toClosure(\\_.0L)}) == 42")());
}

TEST(Variants, Trunc) {
  EXPECT_TRUE(c().compileFn<bool()>("trunc(|Red=42|::|Blue:[char],Red:int,Green:(double*double)|)===|Red|")());
}

template <typename T, T v0, T v1, T v2> struct PEnumBase {
  static constexpr bool is_hmeta_enum = true;
  using rep_t = T;
  enum class Enum : T { e0 = v0, e1 = v1, e2 = v2 };
  Enum value;
  PEnumBase() : value(Enum::e0) {}
  explicit PEnumBase(Enum e) : value(e) {}
  static std::vector<std::pair<std::string, T>> meta() {
    return {std::make_pair("e0", v0), std::make_pair("e1", v1),
            std::make_pair("e2", v2)};
  }
};

struct PECharNContinous : PEnumBase<char, '0', '1', '2'> {};
static_assert(sizeof(PECharNContinous::rep_t) == sizeof(PECharNContinous), "");
DEFINE_PACKED_ENUM(PECharContinous, char, (e0), (e1), (e2));
DEFINE_STRUCT(SP_C_Char, (PECharContinous, pe), (PECharNContinous, pen),
              (int, x));

namespace hobbes {
template<> struct lift<PECharContinous *, false>
    : liftEnum<PECharContinous, PECharContinous::rep_t> {};
template<> struct lift<PECharNContinous *, false>
    : liftEnum<PECharNContinous, PECharNContinous::rep_t> {};
} // namespace hobbes

TEST(Variants, PEnumsChar) {
  struct PECharNFail : PEnumBase<char, '2', '4', '2'> {};
  PECharNFail penf;
  // raise from liftEnum
  EXPECT_EXCEPTION_MSG((c().compileFn<const array<char>*(PECharNFail)>("x", "show(x)")(PECharNFail{})), std::exception, "(50)"); // 50 == '2';

  SP_C_Char spcc;
  spcc.pe.value = PECharContinous::Enum::e2;
  spcc.pen.value = PECharNContinous::Enum::e1;
  spcc.x = 42;

  cc x;
  x.bind("spcc", &spcc);
  compile(&x, x.readModule(R"(
type e012 = ((penum char |e0('0'), e1('1'), e2('2')|))

newpen :: e012
newpen = unsafeCast('0')::e012
)"));

  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pe) == \"|e2|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pen) == \"|e1|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc) == \"{pe=|e2|, pen=|e1|, x=42}\"")());

  // show with pre-defined type
  EXPECT_TRUE(x.compileFn<bool()>("show(|e1|::e012) == \"|e1|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(unsafeCast('2')::e012) == \"|e2|\"")());

  // show with type defined on the fly
  EXPECT_TRUE(x.compileFn<bool()>("show(unsafeCast('A')::((penum char |AP('A'), BP('B')|))) == \"|AP|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(|CP|::((penum char |CP(3), DP(4), EP(5)|))) == \"|CP|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(unsafeCast(unsafeCast(0X01)::char)::((penum char |AN, BN|))) == \"|BN|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(|CN|::((penum char |CN, DN, EN|))) == \"|CN|\"")());

  // either all or none have custom defined values
  EXPECT_EXCEPTION_MSG(x.compileFn<void()>("let _ = |FP|::((penum char |FP('F'), GP, HP('H')|)) in ()")(), std::exception, R"(syntax error, unexpected ",", expecting ()");

  // value must be unique
  EXPECT_EXCEPTION_MSG(x.compileFn<void()>("let _ = |GN|::((penum char |FN('O'), GN('P'), HN('O')|)) in ()")(), std::exception, "(79)"); // 79 == 'O'

  // write to a penum defined in C++ land
  x.compileFn<void()>("spcc.pen <- unsafeCast('2')::e012")();
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pen) == \"|e2|\"")());
  x.compileFn<void()>("spcc.pen <- |e1|::e012")();
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pen) == \"|e1|\"")());

  // write to a penum defined in hobbes
  EXPECT_TRUE(x.compileFn<bool()>("show(newpen) == \"|e0|\"")());
  x.compileFn<void()>("newpen <- unsafeCast('1')::e012")();
  EXPECT_TRUE(x.compileFn<bool()>("show(newpen) == \"|e1|\"")());
  x.compileFn<void()>("newpen <- |e2|::e012")();
  EXPECT_TRUE(x.compileFn<bool()>("show(newpen) == \"|e2|\"")());
}

struct PEShortNContinous : PEnumBase<short, 3, 4, 7> {};
static_assert(sizeof(PEShortNContinous::rep_t) == sizeof(PEShortNContinous), "");
DEFINE_PACKED_ENUM(PEShortContinous, short, (e0), (e1), (e2));
DEFINE_STRUCT(SP_C_Short, (PEShortContinous, pe), (PEShortNContinous, pen),
              (int, x));

namespace hobbes {
template<> struct lift<PEShortContinous *, false>
    : liftEnum<PEShortContinous, PEShortContinous::rep_t> {};
template<> struct lift<PEShortNContinous *, false>
    : liftEnum<PEShortNContinous, PEShortNContinous::rep_t> {};
} // namespace hobbes

TEST(Variants, PEnumsShort) {
  SP_C_Short spcc;
  spcc.pe.value = PEShortContinous::Enum::e2;
  spcc.pen.value = PEShortNContinous::Enum::e1;
  spcc.x = 42;

  cc x;
  x.bind("spcc", &spcc);
  compile(&x, x.readModule(R"(
type e347 = ((penum short |e0(3), e1(4), e2(7)|))

newpen :: e347
newpen = unsafeCast(3S)::e347
)"));

  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pe) == \"|e2|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pen) == \"|e1|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc) == \"{pe=|e2|, pen=|e1|, x=42}\"")());

  // show with pre-defined type
  EXPECT_TRUE(x.compileFn<bool()>("show(|e1|::e347) == \"|e1|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(unsafeCast(7S)::e347) == \"|e2|\"")());

  // show with type defined on the fly
  EXPECT_TRUE(x.compileFn<bool()>("show(unsafeCast(1S)::((penum short |AP(1), BP(2)|))) == \"|AP|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(|CP|::((penum short |CP(3), DP(4), EP(5)|))) == \"|CP|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(unsafeCast(1S)::((penum short |AN, BN|))) == \"|BN|\"")());
  EXPECT_TRUE(x.compileFn<bool()>("show(|CN|::((penum short |CN, DN, EN|))) == \"|CN|\"")());

  // either all or none have custom defined values
  EXPECT_EXCEPTION_MSG(x.compileFn<void()>("let _ = |FP|::((penum char |FP(3), GP, HP(5)|)) in ()")(), std::exception, R"(syntax error, unexpected ",", expecting ()");

  // value must be unique
  EXPECT_EXCEPTION_MSG(x.compileFn<void()>("let _ = |GN|::((penum short |FN(79), GN(80), HN(79)|)) in ()")(), std::exception, "(79)");

  // write to a penum defined in C++ land
  x.compileFn<void()>("spcc.pen <- unsafeCast(7S)::e347")();
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pen) == \"|e2|\"")());
  x.compileFn<void()>("spcc.pen <- |e1|::e347")();
  EXPECT_TRUE(x.compileFn<bool()>("show(spcc.pen) == \"|e1|\"")());

  // write to a penum defined in hobbes
  EXPECT_TRUE(x.compileFn<bool()>("show(newpen) == \"|e0|\"")());
  x.compileFn<void()>("newpen <- unsafeCast(4S)::e347")();
  EXPECT_TRUE(x.compileFn<bool()>("show(newpen) == \"|e1|\"")());
  x.compileFn<void()>("newpen <- |e2|::e347")();
  EXPECT_TRUE(x.compileFn<bool()>("show(newpen) == \"|e2|\"")());
}

DEFINE_PACKED_ENUM(PELong, long, (e0), (e1));
struct PESigned : PEnumBase<short, -1, 1, 2> {};
DEFINE_STRUCT(SP_C_Wide, (PELong, l), (PESigned, s));

namespace hobbes {
template<> struct lift<PESigned *, false>
    : liftEnum<PESigned, PESigned::rep_t> {};
} // namespace hobbes

// a penum's value is as wide as its number is in LLVM, neither eight bits for each byte (a bool) nor always
// within 32 bits (a long), and constructors and 'show' have to be made at that width
TEST(Variants, PEnumsWidth) {
  cc x;
  compile(&x, x.readModule(R"(
type onoff = ((penum bool |off, on|))
type ablong = ((penum long |AL, BL|))
)"));

  // a constructor meets a value where an if, a match and a case merge
  for (const char* e : {"show(if c then (unsafeCast(b)::onoff) else |on|)",
                        "show(match (if c then 1 else 2) with | 1 -> (unsafeCast(b)::onoff) | 2 -> |on| | _ -> |off|)",
                        "show(case (if c then (|0=b|::bool+()) else |1=()|) of |0:v=(unsafeCast(v)::onoff), 1:_=|on||)"}) {
    auto f = x.compileFn<const array<char>*(bool, bool)>("c", "b", e);
    EXPECT_EQ(makeStdString(f(true, false)), "|off|");
    EXPECT_EQ(makeStdString(f(true, true)), "|on|");
    EXPECT_EQ(makeStdString(f(false, false)), "|on|");
  }
  EXPECT_EQ(x.verifyCodeForExpr(x.readExpr("\\b.(unsafeCast(b::bool)::onoff) === |on|")), std::string());

  for (const char* t : {"bool", "char", "byte", "short", "int", "long", "int128"}) {
    EXPECT_EQ(x.verifyCodeForExpr(x.readExpr(std::string("\\e.penumShow(e::((penum ") + t + " |A, B|)))")), std::string());
  }

  // (a number that has a constructor's number as its low 64 bits is not that constructor)
  auto wide = x.compileFn<const array<char>*(long)>("n", "show([show(unsafeCast({x=i}.x)::((penum int128 |A, B|))) | i <- [convert(n)::int128, (convert(n)::int128)+18446744073709551616H]])");
  EXPECT_EQ(makeStdString(wide(1)), "[\"|B|\", \"?\"]");

  // (the number is an argument: a constant is folded before code is generated for it)
  auto showL = x.compileFn<const array<char>*(long)>("n", "show(unsafeCast(n)::ablong)");
  EXPECT_EQ(makeStdString(showL(0)), "|AL|");
  EXPECT_EQ(makeStdString(showL(1)), "|BL|");
  EXPECT_EQ(makeStdString(showL(2)), "?");
  EXPECT_EQ(makeStdString(showL((1L << 32) + 1)), "?");

  // a number that isn't whole is refused, for a constructor and for 'show'
  EXPECT_EXCEPTION_MSG(x.compileFn<void()>("let _ = |AD|::((penum double |AD, BD|)) in ()"), std::exception, "whole number");
  EXPECT_EXCEPTION_MSG((x.compileFn<const array<char>*(double)>("d", "penumShow(unsafeCast(d)::((penum double |AD, BD|)))")), std::exception, "whole number");
}

TEST(Variants, PEnumsShowNegativeNumbers) {
  cc x;
  static SP_C_Wide w;
  w.l.value = PELong::Enum::e1;
  w.s.value = PESigned::Enum::e0;
  x.bind("w", &w);
  EXPECT_EQ(makeStdString(x.compileFn<const array<char>*()>("show(w)")()), "{l=|e1|, s=|e0|}");
}

// a type description can have any number of constructors in it
TEST(Variants, PEnumsWithManyConstructorsAreShown) {
  Variant::Members ms;
  for (unsigned int i = 0; i < 20000; ++i) {
    ms.push_back(Variant::Member("C" + str::from(i), primty("unit"), i));
  }
  // (two names for one number: the first is shown)
  ms.push_back(Variant::Member("again", primty("unit"), 1));

  for (const char* t : {"short", "int", "long"}) {
    cc x;
    x.defineTypeAlias("Many", str::seq(), tapp(primty("penum", tabs(str::strings("r", "v"), tvar("r"))), list(primty(t), Variant::make(ms))));
    auto f = x.compileFn<const array<char>*(long)>("n", std::string("show(unsafeCast({x=") + (std::string(t) == "long" ? "n" : std::string(t) == "int" ? "tl2i(n)" : "ti2s(tl2i(n))") + "}.x)::Many)");
    EXPECT_EQ(makeStdString(f(1)), "|C1|");
    EXPECT_EQ(makeStdString(f(19999)), "|C19999|");
    EXPECT_EQ(makeStdString(f(20000)), "?");
  }
}

// two constructors may have the same ID (which is how an enumeration gets aliases), and a case over them was
// a switch with that ID in it twice, for which LLVM allocated until there was no memory left
TEST(Variants, CaseOverConstructorsThatShareAnID) {
  auto decoded = [](const MonoTypePtr& payload) {
    bytes enc;
    encode(Variant::make(Variant::Members{Variant::Member("a", payload, 0), Variant::Member("b", payload, 0), Variant::Member("c", payload, 1), Variant::Member("d", payload, 1)}), &enc);
    return decode(enc);
  };
  cc vc;
  vc.defineTypeAlias("V", str::seq(), decoded(primty("int")));
  vc.defineTypeAlias("E", str::seq(), decoded(primty("unit")));

  // an ID goes to the first binding that asks for it, so explicit bindings
  // come before a default, which is left with whatever IDs nobody named
  const std::vector<std::pair<std::string, int>> cases = {
    {"variantApp(|d=1|::V, {a=toClosure(\\x.x+10), b=toClosure(\\x.x+20), c=toClosure(\\x.x+30), d=toClosure(\\x.x+40)})", 31},
    {"(\\v.(case v of |a=a+10, b=b+20| default 0))(|b=1|::V)", 11},
    {"(\\v.(case v of |b=b+20| default 0))(|a=1|::V)", 21},
    {"(\\v.(case v of |b=b+20| default 0))(|c=1|::V)", 0},
    {"match (|a|::E) with | |b| -> 1 | _ -> 2", 1},
    {"match (|d|::E) with | |b| -> 1 | _ -> 2", 2},
    {"match (|a|::E) with | |b| -> 1 | |a| -> 2 | _ -> 3", 1},
    {"(\\v.(case v of |0:x=x, 0:y=y+1| default 0))(|0=42|::int+int)", 42} // (the same constructor written twice)
  };
  for (const auto& e : cases) {
    EXPECT_EQ(vc.verifyCodeForExpr(vc.readExpr(e.first)), std::string()); // (checked first, so a bad switch is reported and never handed to LLVM's code generator)
    EXPECT_EQ(vc.compileFn<int()>(e.first)(), e.second);
  }
}

// a case whose payload type cannot be lowered (here a type variable the type
// checker let through) must fail without closing a scope it never opened --
// it used to pop its caller's, leaving the compiler's scope stack empty
TEST(Variants, CaseUnlowerablePayloadKeepsScopes) {
  cc vc;
  EXPECT_EXCEPTION(vc.compileFn<int()>("(\\v.(case v of |0:x=x| default -1))(|0=42|::int+int+in4)"));
  EXPECT_EQ(vc.compileFn<int()>("let f = (\\x.x+1) in f(41)")(), 42);
}

TEST(Variants, UnsafeCastUnitToVariant) {
  cc vc;
  // unit is i1 and a variant is a pointer, which LLVM cannot bitcast between
  EXPECT_EQ(vc.verifyCodeForExpr(vc.readExpr("unsafeCast()::(|t|)")), std::string());
  EXPECT_EQ(vc.verifyCodeForExpr(vc.readExpr("unsafeCast(())::|a:int,b:bool|")), std::string());
  // the prelude's variant reader names a variant type this way
  EXPECT_EQ(vc.verifyCodeForExpr(vc.readExpr("variantHeadLabel(unsafeCast(())::|a:int,b:bool|)")), std::string());
  EXPECT_TRUE(vc.compileFn<bool()>("variantHeadLabel(unsafeCast(())::|a:int,b:bool|) == \"a\"")());
}

TEST(Variants, UnsafeCastUnitToUnloweredType) {
  cc vc;
  // a tuple with a type variable in it has no memory layout yet, and used to lower
  // to LLVM's void type, which has no zero value to make (OSS-Fuzz 573787443)
  for (const char* e : {"unsafeCast()::(|t|)*xfseq", "unsafeCast()::(|t|)*a", "unsafeCast()::(int*a)",
                        "unsafeCast()::{x:a,y:int}", "unsafeCast(1)::(int*a)", "newPrim()::(int*a)"}) {
    EXPECT_EXCEPTION(vc.verifyCodeForExpr(vc.readExpr(e)));
  }
  // these do lower, unit-like ones to nothing and the rest to a zero value
  for (const char* e : {"unsafeCast()::(()*())", "unsafeCast()::{x:()}", "unsafeCast()::(()->())",
                        "unsafeCast()::(int*())", "unsafeCast()::((|t|)*int)", "unsafeCast(())::(quote a)"}) {
    EXPECT_EQ(vc.verifyCodeForExpr(vc.readExpr(e)), std::string());
  }
}

TEST(Variants, ATagThatNamesNoConstructorIsNoPayload) {
  // a variant's tag can be set from outside (its bytes copied out of a data
  // file, say), so it may name no constructor. Using such a variant fails, but
  // it has no payload to destroy or copy, and its destructor in particular
  // must not reject the tag by throwing: that ended the process.
  using IorS = variant<int, std::string>;
  const std::string text(64, 'x');
  {
    IorS bad(1);
    bad.unsafeTag() = 7;
    EXPECT_TRUE(bad.get<int>() == nullptr && bad.get<std::string>() == nullptr);

    IorS copy(bad);
    EXPECT_EQ(copy.unsafeTag(), uint32_t(7));

    IorS assigned(text);
    assigned = bad;
    EXPECT_EQ(assigned.unsafeTag(), uint32_t(7));

    assigned = IorS(text);
    EXPECT_TRUE(assigned.get<std::string>() != nullptr && *assigned.get<std::string>() == text);

    std::ostringstream ss;
    EXPECT_EXCEPTION(ss << bad);
  }
}

TEST(Variants, ResetReplacesThePayloadOrChangesNothing) {
  using IorS = variant<int, std::string>;
  const std::string text(64, 'x');

  IorS var(text);
  EXPECT_EXCEPTION(var.unsafeReset(2));
  EXPECT_TRUE(var.get<std::string>() != nullptr && *var.get<std::string>() == text);

  var.unsafeReset(0);
  EXPECT_TRUE(var.get<int>() != nullptr && *var.get<int>() == 0);
  var.unsafeReset(1);
  EXPECT_TRUE(var.get<std::string>() != nullptr && var.get<std::string>()->empty());

  var.unsafeClear();
  EXPECT_EQ(var.unsafeTag(), uint32_t(2));
  var.unsafeReset(1);
  EXPECT_TRUE(var.get<std::string>() != nullptr);
}

// a payload of no size is a unit, with no address to copy it from, though by its
// type (a record, a fixed-length array) it looks like one that is copied
TEST(Variants, PayloadsOfNoSize) {
  cc vc;
  for (const char* e : {"|1=newPrim()::(()*())|::(()+(()*()))",
                        "\\f.(|1=f(0)|::(()+(()*())))",
                        "|1=newPrim()::{x:(),y:()}|::(()+{x:(),y:()})",
                        "|1=newPrim()::[:int|0:]|::(()+[:int|0:])",
                        "|1=newPrim()::[:()|3:]|::(()+[:()|3:])"}) {
    EXPECT_EQ(vc.verifyCodeForExpr(vc.readExpr(e)), std::string());
  }
  // the constructor is still recorded, and matched
  EXPECT_EQ(vc.compileFn<int()>("case (|1=newPrim()::(()*())|::(()+(()*()))) of |0:_=0,1:_=1|")(), 1);
  EXPECT_EQ(vc.compileFn<int()>("(\\f.case (|1=f(0)|::(()+{x:(),y:()})) of |0:_=0,1:_=1|)(\\_.newPrim())")(), 1);
  EXPECT_EQ(vc.compileFn<long()>("case (|1=newPrim()::[:int|0:]|::(()+[:int|0:])) of |0:_=-1L,1:xs=salength(xs)|")(), 0L);
}

// variants are copied whole, into files as well, so the bytes that a constructor
// doesn't use must not be whatever was in the recycled memory before
TEST(Variants, BytesThatAConstructorDoesNotUseAreCleared) {
  auto unusedBytes = [](const std::string& expr, size_t size, const std::vector<std::pair<size_t, size_t>>& used) {
    auto f = c().compileFn<const array<char>*(int)>("x", "unsafeCast(" + expr + ")");
    resetMemoryPool();
    memset(memalloc(16384, 8), 0xff, 16384);
    resetMemoryPool();
    const auto* v = reinterpret_cast<const uint8_t*>(f(1));
    size_t n = 0;
    for (size_t i = 0; i < size; ++i) {
      if (v[i] != 0 && std::none_of(used.begin(), used.end(), [i](const std::pair<size_t, size_t>& u) { return i >= u.first && i < u.second; })) {
        ++n;
      }
    }
    resetMemoryPool();
    return n;
  };
  EXPECT_EQ(unusedBytes("(if (x == 0) then |1=newPrimZ()| else |0=()|)::(()+[:char|64:])", 68, {{0, 4}}), size_t{0});
  EXPECT_EQ(unusedBytes("(if (x == 0) then |0=()| else |1=convert(x)|)::(()+long)",         16, {{0, 4}, {8, 16}}), size_t{0});
  EXPECT_EQ(unusedBytes("(if (x == 0) then |0=1L| else |1=x|)::(long+int)",                 16, {{0, 4}, {8, 12}}), size_t{0});
}

// A variant gets a copy of a record it is made with, a case sees the payload
// by reference, and a variant made a member of a record is copied into it.
TEST(Variants, APayloadThatIsARecordIsCopiedInAndSeenByReference) {
  const std::string made = "v = (|s=r| :: |n:int, s:{f:int,g:int}|)";
  const std::string read = "(match v with | |s=q| -> q.f | _ -> 0)";
  const std::string write = "(match v with | |s=q| -> q.f <- 7 | _ -> ())";
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; " + made + " in do { r.f <- 5; return " + read + " })(1)")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; " + made + " in do { " + write + "; return " + read + " })(1)")(), 7);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; " + made + " in do { " + write + "; return r.f })(1)")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; " + made + "; x = {a=v, b=1} in do { " + write + "; return (match x.a with | |s=q| -> q.f | _ -> 0) })(1)")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; " + made + "; x = {a=v, b=1}; u = x.a in do { (match u with | |s=q| -> q.f <- 7 | _ -> ()); return (match x.a with | |s=q| -> q.f | _ -> 0) })(1)")(), 7);
}

TEST(Variants, ATailHasTheConstructorIDsOfItsVariant) {
  // 'variantLiftTail' as a function from 't' to 'r', where 'r' and 't' are only known once
  // the constraints in 'tys' are refined (which is after the function's own type is ascribed)
  const auto lift = [](const std::string& tys, const std::string& v) {
    return "((((\\x.variantLiftTail(x)) :: (ConsVariant q r \"a\" int t) => t -> r) :: (" + tys + ") => t -> r)(" + v + "))";
  };
  const std::string r = "Array [|a:int, b:long, c:[char]|] r";

  // where the tail's type is left to be determined by the variant's, it is the variant's tail
  EXPECT_EQ(c().compileFn<long()>("match " + lift(r, "|b=5L|") + " with | |b=x| -> x | _ -> 0L")(), 5L);

  // (this is only compiled) a variant of the same constructors on its own numbers them
  // from zero, so it isn't the tail
  EXPECT_EXCEPTION(c().compileFn<long()>("match " + lift(r + ", Array [|b:long, c:[char]|] t", "|b=5L|") + " with | |b=x| -> x | _ -> 0L"));
}

TEST(Variants, ATailLiftedIsTheConstructorItWas) {
  // a value of a variant's tail, taken as the variant, is the constructor and the payload
  // it was (the model in lean/ has this as a rule of its own, and is compared on these)
  EXPECT_EQ(c().compileFn<int()>("case (variantLiftTail(|b=5|)::|a:char,b:int|) of |a=0,b=b+1|")(), 6);
  EXPECT_EQ(c().compileFn<int()>("case (variantLiftTail(|b=5|)::|a:char,b:int,c:int|) of |a=0,b=b+1,c=c|")(), 6);
  EXPECT_EQ(c().compileFn<int()>("case (variantLiftTail(variantLiftTail(|c=7|))::|a:char,b:int,c:int|) of |a=0,b=1,c=c|")(), 7);
}

TEST(Variants, ConsVariantIsStrictAboutTailsOnlyWhenTakingVariantsApart) {
  const auto pred = [](long fwd, const MonoTypePtr& v, const MonoTypePtr& t) {
    return std::make_shared<Constraint>(VariantDeconstructor::constraintName(), list(tlong(fwd), v, tstring("a"), primty("int"), t));
  };
  const auto sat = [](const ConstraintPtr& cst) {
    return VariantDeconstructor().satisfied(c().typeEnv(), cst, nullptr);
  };
  const MonoTypePtr var2(Variant::make(list(Variant::Member("a", primty("int"), 0), Variant::Member("b", primty("long"), 1))));
  const MonoTypePtr alone(Variant::make(list(Variant::Member("b", primty("long"), 0)))), tail = is<Variant>(var2)->tailType();

  EXPECT_TRUE(sat(pred(1, var2, tail)));
  EXPECT_FALSE(sat(pred(1, var2, alone)));
  EXPECT_TRUE(sat(pred(0, var2, tail)));
  EXPECT_TRUE(sat(pred(0, var2, alone)));

  // whatever was decided of a constraint before, it is checked where 'variantLiftTail' is resolved with it
  const auto resolve = [&](const ConstraintPtr& cst, const MonoTypePtr& t) {
    cst->state = Constraint::Satisfied;
    ExprPtr f(var("variantLiftTail", LexicalAnnotation::null()));
    f->type(qualtype(list(cst), functy(list(t), var2)));
    return show(VariantDeconstructor().unqualify(c().typeEnv(), cst, f, nullptr));
  };
  EXPECT_EQ(resolve(pred(1, var2, tail), tail), ".cast");
  EXPECT_EXCEPTION(resolve(pred(1, var2, alone), alone));
}
