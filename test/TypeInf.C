
#include "test.H"
#include <hobbes/lang/constraints.H>
#include <hobbes/lang/preds/consrecord.H>
#include <hobbes/hobbes.H>
#include <hobbes/db/series.H>
#include <hobbes/parse/parser.H>
#include <hobbes/util/codec.H>
#include <hobbes/util/stream.H>
#include <algorithm>
#include <cctype>
#include <cstring>
#include <map>
#include <memory>
#include <limits>
#include <sstream>
#include <chrono>
#include <vector>
#include <functional>
#include <atomic>
#include <thread>
#include <type_traits>
#include <utility>
#include <pthread.h>

using namespace hobbes;

TEST(TypeInf, Unification) {
  MonoTypeUnifier u(std::make_shared<TEnv>());

  // test unification and substitution between recursive types
  MonoTypePtr t0(Recursive::make("x", sumtype(primty("unit"), tuplety(list(tvar("a"), tvar("x"))))));
  MonoTypePtr t1(Recursive::make("x", sumtype(primty("unit"), tuplety(list(tvar("b"), tvar("x"))))));
  MonoTypePtr t2(Recursive::make("x", sumtype(primty("unit"), tuplety(list(tvar("c"), tvar("x"))))));
  MonoTypePtr t3(Recursive::make("x", sumtype(primty("unit"), tuplety(list(tvar("d"), tvar("x"))))));
  MonoTypePtr t4(Recursive::make("x", sumtype(primty("unit"), tuplety(list(tvar("e"), tvar("x"))))));
  MonoTypePtr t5(Recursive::make("x", sumtype(primty("unit"), tuplety(list(primty("int"), tvar("x"))))));
  mgu(t4, t5, &u);
  mgu(t2, t3, &u);
  mgu(t0, t1, &u);
  mgu(t1, t2, &u);
  mgu(t3, t4, &u);

  EXPECT_TRUE(*substitute(&u, t0) == *t5);
}

// A variable's binding can be asked for by its name or by the variable itself,
// and substitution asks by the variable: the two must answer alike, for a
// variable bound to nothing, to another variable, and to a type through others.
TEST(TypeInf, BindingOfAVariableIsTheBindingOfItsName) {
  MonoTypeUnifier u(std::make_shared<TEnv>());
  const char* names[] = { "a", "b", "c", "d", "free" };

  auto agree = [&]() {
    for (const char* n : names) {
      EXPECT_TRUE(u.binding(tvar(n)) == u.binding(std::string(n)));
    }
  };

  agree();
  mgu(tvar("a"), tvar("b"), &u);
  agree();
  mgu(tvar("c"), tvar("d"), &u);
  mgu(tvar("b"), tvar("c"), &u);
  agree();
  mgu(tvar("d"), arrayty(primty("int")), &u);
  agree();

  EXPECT_TRUE(*u.binding(tvar("a")) == *arrayty(primty("int")));
  EXPECT_TRUE(*substitute(&u, tuplety(list(tvar("a"), tvar("free")))) == *tuplety(list(arrayty(primty("int")), tvar("free"))));

  // a type abstraction is substituted into as it stands, and its body is the variables
  // that it is written with: not the abstraction over again
  MonoTypeUnifier w(std::make_shared<TEnv>());
  MonoTypePtr fn = tabs(str::strings("x"), tvar("tb"));
  mgu(tvar("ta"), fn, &w);
  EXPECT_TRUE(*substitute(&w, tvar("ta")) == *fn);
  mgu(tvar("tb"), primty("int"), &w);
  EXPECT_TRUE(*substitute(&w, tvar("ta")) == *tabs(str::strings("x"), primty("int")));
  mgu(tvar("tc"), primty("int"), &w);
  EXPECT_TRUE(*substitute(&w, arrayty(tvar("ta"))) == *arrayty(tabs(str::strings("x"), primty("int"))));
}

TEST(TypeInf, UnificationPreservesDecodedLayoutAttributes) {
  auto rejects = [](const MonoTypePtr& lhs, const MonoTypePtr& rhs) {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    EXPECT_EXCEPTION(mgu(lhs, rhs, &u));
  };

  rejects(OpaquePtr::make("p", 8, true), OpaquePtr::make("p", 16, true));
  rejects(
    Variant::make(list(Variant::Member("x", primty("int"), 0))),
    Variant::make(list(Variant::Member("x", primty("int"), 1))));
  rejects(
    Record::make(list(Record::Member("x", tvar("a"), 0))),
    Record::make(list(Record::Member("x", tvar("a"), 8))));
  rejects(Prim::make("int"), Prim::make("int", primty("long")));
}

// unify_type_mismatch renders its message only when what() is called; it must
// read as it did when rendered at the throw, with the types substituted as
// they stood then, even once the unifier has moved on or is gone
TEST(TypeInf, UnifyMismatchMessageIsRenderedFaithfully) {
  // 'x' is bound to an array of 'y', and 'y' is unbound when the failure is
  // raised, so the message shows a variable there (named 'a' by show)
  const std::string atTheThrow = "Cannot unify types: [a] != long";

  // 'y' is bound after the failure and before the message is first read, with
  // the unifier still alive: substituting at the read would say [int]
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    mgu(tvar("x"), arrayty(tvar("y")), &u);
    bool raised = false;
    try {
      mgu(tvar("x"), primty("long"), &u);
    } catch (std::exception& ex) {
      raised = true;
      EXPECT_TRUE(dynamic_cast<unify_type_mismatch*>(&ex) != nullptr);
      mgu(tvar("y"), primty("int"), &u);
      EXPECT_EQ(show(u.substitute(tvar("x"))), std::string("[int]"));
      EXPECT_EQ(std::string(ex.what()), atTheThrow);
      EXPECT_EQ(std::string(ex.what()), atTheThrow);
    }
    EXPECT_TRUE(raised);
  }

  // and the same with the unifier gone by the time the message is read
  std::string msg;
  try {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    mgu(tvar("x"), arrayty(tvar("y")), &u);
    try {
      mgu(tvar("x"), primty("long"), &u);
    } catch (std::runtime_error&) {
      mgu(tvar("y"), primty("int"), &u);
      throw;
    }
  } catch (std::exception& ex) {
    msg = ex.what();
  }
  EXPECT_EQ(msg, atTheThrow);

  // bound variables are substituted at the throw
  msg.clear();
  try {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    mgu(tvar("y"), primty("int"), &u);
    mgu(tvar("x"), arrayty(tvar("y")), &u);
    mgu(tvar("x"), primty("long"), &u);
  } catch (std::exception& ex) {
    msg = ex.what();
  }
  EXPECT_EQ(msg, std::string("Cannot unify types: [int] != long"));

  try {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    mgu(Prim::make("int"), Prim::make("int", primty("long")), &u);
    EXPECT_TRUE(false);
  } catch (std::exception& ex) {
    EXPECT_EQ(std::string(ex.what()),
              std::string("Cannot unify an intrinsic primitive type carrying a representation: int != int"));
  }
}

// a failure that is caught and dropped renders nothing, and one that is read
// is rendered once for all of its copies, whichever threads ask
static void raiseUnifyMismatch() {
  MonoTypeUnifier u(std::make_shared<TEnv>());
  mgu(arrayty(primty("int")), primty("long"), &u);
}

TEST(TypeInf, UnifyMismatchMessageIsRenderedAtMostOnce) {
  static_assert(std::is_nothrow_copy_constructible<unify_type_mismatch>::value,
                "copying an exception must not throw");
  const std::string expected = "Cannot unify types: [int] != long";

  size_t raised   = unify_type_mismatch::raised();
  size_t rendered = unify_type_mismatch::rendered();
  try {
    raiseUnifyMismatch();
  } catch (std::exception&) {
  }
  EXPECT_EQ(unify_type_mismatch::raised() - raised, size_t(1));
  EXPECT_EQ(unify_type_mismatch::rendered() - rendered, size_t(0));

  // copies made before and after the message is first read, and readers on
  // several threads, all see the one message
  rendered = unify_type_mismatch::rendered();
  std::unique_ptr<unify_type_mismatch> kept;
  try {
    raiseUnifyMismatch();
    EXPECT_TRUE(false);
  } catch (unify_type_mismatch& ex) {
    unify_type_mismatch early(ex);

    std::vector<std::string> seen(8);
    std::vector<std::thread> readers;
    for (size_t i = 0; i < seen.size(); ++i) {
      readers.emplace_back([&ex, &seen, i]() { seen[i] = ex.what(); });
    }
    for (auto& r : readers) {
      r.join();
    }
    for (const auto& m : seen) {
      EXPECT_EQ(m, expected);
    }

    EXPECT_EQ(std::string(early.what()), expected);
    EXPECT_EQ(std::string(ex.what()), expected);
    kept.reset(new unify_type_mismatch(ex));

    // a move is a copy: what was moved from still has its message
    unify_type_mismatch from(ex);
    unify_type_mismatch to(std::move(from));
    EXPECT_EQ(std::string(to.what()), expected);
    EXPECT_EQ(std::string(from.what()), expected);
    unify_type_mismatch assigned(ex);
    assigned = std::move(to);
    EXPECT_EQ(std::string(assigned.what()), expected);
    EXPECT_EQ(std::string(to.what()), expected);
  }
  // the copy outlives the exception it was made from
  EXPECT_TRUE(kept != nullptr);
  EXPECT_EQ(std::string(kept->what()), expected);
  EXPECT_EQ(unify_type_mismatch::rendered() - rendered, size_t(1));
}

TEST(TypeInf, InstantiateRejectsOutOfRangeTGen) {
  EXPECT_EXCEPTION(instantiate(list(primty("int")), MonoTypePtr(TGen::make(1))));
}

// Build a `depth`-level nested Array over `leaf`, holding every node so the
// chain can be released without recursion. Destroying a deep shared_ptr chain
// the naive way recurses one destructor frame per level -- the very stack
// overflow these tests are about -- so keep the nodes and drop them outermost
// first, which frees each one without cascading into its child.
struct DeepType {
  std::vector<MonoTypePtr> nodes; // leaf .. outer
  MonoTypePtr outer() const { return this->nodes.back(); }
  DeepType(const MonoTypePtr& leaf, size_t depth) {
    this->nodes.push_back(leaf);
    for (size_t i = 0; i < depth; ++i) {
      this->nodes.push_back(MonoTypePtr(Array::make(this->nodes.back())));
    }
  }
  ~DeepType() {
    for (size_t i = this->nodes.size(); i-- > 0; ) {
      this->nodes[i] = MonoTypePtr();
    }
  }
};

TEST(TypeInf, DeeplyNestedTypesAreRejectedNotCrashed) {
  // A type deep enough to run the unifier's / substitution's native recursion
  // off the stack must raise a recoverable error, not SIGSEGV. Such a type can
  // reach inference before anything is evaluated -- written in an annotation
  // (which the parse-time expression-depth check does not walk) or decoded from
  // the wire -- so a depth guard inside unify/substitute is what stands between
  // it and an uncatchable crash (STRFR-433979). Build one well past the guard.
  DeepType deepVar(tvar("a"), 4000);

  // substitution recurses once per level; past the guard it throws rather than
  // running the stack out
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    EXPECT_EXCEPTION(substitute(&u, deepVar.outer()));
  }

  // unification recurses once per constituent; unifying against a differently
  // shaped type of the same depth descends both and throws past the guard.
  // deepInt outlives the unifier so that when the unifier's node map is torn
  // down, deepInt still holds every node and the map releases them flatly.
  {
    DeepType deepInt(primty("int"), 4000);
    {
      MonoTypeUnifier u(std::make_shared<TEnv>());
      EXPECT_EXCEPTION(mgu(deepVar.outer(), deepInt.outer(), &u));
    }
  }
}

namespace {
// sets the inference depth limit for one test and restores it after
struct InferenceDepthLimit {
  size_t saved;
  explicit InferenceDepthLimit(size_t n) : saved(maxInferenceRecursionDepth()) { setMaxInferenceRecursionDepth(n); }
  ~InferenceDepthLimit() { setMaxInferenceRecursionDepth(this->saved); }
};
}

TEST(TypeInf, InferenceDepthLimitCanBeSet) {
  EXPECT_EQ(maxInferenceRecursionDepth(), size_t(2000));

  DeepType deepVar(tvar("a"), 500), deepInt(primty("int"), 500);
  const auto infer = [&]() {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    mgu(deepVar.outer(), deepInt.outer(), &u);
    return substitute(&u, deepVar.outer());
  };

  EXPECT_TRUE(infer() != nullptr);
  {
    InferenceDepthLimit lower(100);
    EXPECT_EXCEPTION_MSG(infer(), std::runtime_error, "limit of 100 levels");
    {
      MonoTypeUnifier u(std::make_shared<TEnv>());
      EXPECT_EXCEPTION_MSG(substitute(&u, deepVar.outer()), std::runtime_error, "limit of 100 levels");
    }
    // (0 is a limit like any other, and not the lack of one)
    setMaxInferenceRecursionDepth(0);
    MonoTypeUnifier u(std::make_shared<TEnv>());
    EXPECT_EXCEPTION_MSG(substitute(&u, tvar("a")), std::runtime_error, "limit of 0 levels");
  }
  EXPECT_EQ(maxInferenceRecursionDepth(), size_t(2000));
  EXPECT_TRUE(infer() != nullptr);

  // and it goes up as well
  DeepType deeper(tvar("a"), 2500);
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    EXPECT_EXCEPTION_MSG(substitute(&u, deeper.outer()), std::runtime_error, "limit of 2000 levels");
  }
  InferenceDepthLimit higher(3000);
  MonoTypeUnifier u(std::make_shared<TEnv>());
  EXPECT_TRUE(substitute(&u, deeper.outer()) != nullptr);
}

TEST(TypeInf, ModeratelyDeepTypesStillResolve) {
  // the guard sits well above any legitimate type's nesting, so a type
  // comfortably under the limit still substitutes without being refused
  DeepType deep(tvar("a"), 500);
  MonoTypeUnifier u(std::make_shared<TEnv>());
  MonoTypePtr r = substitute(&u, deep.outer()); // must not throw
  EXPECT_TRUE(r != nullptr);
}


TEST(TypeInf, DecodeRejectsTruncatedInput) {
  // the binary type decoder consumes buffers that can be malformed or truncated
  // (they may arrive from a file or an untrusted network peer), so a short or
  // hostile buffer must throw rather than read out of bounds
  MonoTypePtr ty = tuplety(list(primty("int"), arrayty(primty("char")), tvar("elephant")));

  std::vector<unsigned char> enc;
  encode(ty, &enc);
  EXPECT_TRUE(enc.size() > 0);

  // the full buffer round-trips
  EXPECT_TRUE(show(decode(enc)) == show(ty));

  // every proper-prefix truncation is rejected with an exception, not an
  // out-of-bounds read
  for (size_t k = 0; k < enc.size(); ++k) {
    std::vector<unsigned char> trunc(enc.begin(), enc.begin() + static_cast<long>(k));
    bool threw = false;
    try { decode(trunc); } catch (const std::exception&) { threw = true; }
    EXPECT_TRUE(threw);
  }

  // a length field that overruns the buffer must be rejected rather than trusted:
  // encode a bare type variable ([int tag][size_t namelen][name...]) and rewrite
  // the name length to SIZE_MAX -- the pre-fix code trusted this via a subtraction
  // that underflows once the cursor passes the end of the buffer
  std::vector<unsigned char> craft;
  encode(tvar("x"), &craft);
  EXPECT_TRUE(craft.size() >= sizeof(int) + sizeof(size_t));
  size_t huge = ~static_cast<size_t>(0);
  memcpy(&craft[sizeof(int)], &huge, sizeof(huge));
  bool threw = false;
  try { decode(craft); } catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);
}

TEST(TypeInf, DecodeReadsAnEmptyNameAtTheEndOfTheBuffer) {
  // an empty string that is the last thing in a description has no bytes of
  // its own, and no element of the buffer stands where they would be
  for (const MonoTypePtr& ty : { MonoTypePtr(TString::make("")), MonoTypePtr(TString::make("s")) }) {
    std::vector<unsigned char> enc;
    encode(ty, &enc);
    EXPECT_TRUE(*decode(enc) == *ty);
  }
}

TEST(TypeInf, DecodeRejectsRepresentationsOfBuiltinTypes) {
  auto decoded = [](const MonoTypePtr& ty) {
    std::vector<unsigned char> enc;
    encode(ty, &enc);
    return decode(enc);
  };
  MonoTypePtr wide = tabs(str::strings("x"), primty("int128"));
  MonoTypePtr tint = primty("int");

  // a built-in type is laid out by name, in some places and not in others: with
  // a representation of its own, 'closure int' was allocated as a pointer and
  // stored as an int128. A description can arrive from a file or an untrusted
  // network peer, so it can't be allowed to say that.
  for (const char* n : {"closure", "fseq", "lseq", "fileref", "->", "[]", "list", "file", "process", "promise"}) {
    EXPECT_EXCEPTION(decoded(tapp(primty(n, wide), list(tint))));
  }
  EXPECT_EXCEPTION(decoded(primty("long", primty("int128"))));
  EXPECT_EXCEPTION(decoded(tapp(primty("fseq", tabs(str::strings("t", "c"), tapp(primty("fileref", wide), list(tvar("t"))))), list(tint, tlong(10)))));

  // the representations that these types are written with are still read, as
  // is an alias that doesn't take the name of a built-in type
  EXPECT_EQ(sizeOf(decoded(fileRefTy(tint))), sizeof(long));
  EXPECT_EQ(sizeOf(decoded(fileRefTy(tint, tvar("f")))), sizeof(long));
  EXPECT_TRUE(show(decoded(storedStreamOf(tint, 10))) == show(storedStreamOf(tint, 10)));
  EXPECT_EQ(sizeOf(decoded(storedStreamOf(tint, 10))), sizeof(long));
  EXPECT_EQ(sizeOf(decoded(tapp(primty("reading", wide), list(tint)))), sizeof(int128_t));
}

TEST(TypeInf, DecodeRejectsOutOfRangeTGen) {
  // a TGen carries an index into the type variables quantified by the enclosing
  // polytype, and the type constructor derives a count of 'index + 1' from it.
  // A decoded index of INT_MAX overflows that increment (signed overflow is
  // undefined behavior), and a negative index is meaningless, so both must be
  // rejected rather than constructed.
  auto encodeTGenIndex = [](int i) {
    std::vector<unsigned char> bs(sizeof(int) + sizeof(int));
    int tag = TGen::type_case_id;
    memcpy(&bs[0], &tag, sizeof(tag));
    memcpy(&bs[sizeof(int)], &i, sizeof(i));
    return bs;
  };

  // a well-formed index still round-trips
  EXPECT_TRUE(show(decode(encodeTGenIndex(3))) == show(TGen::make(3)));

  for (int i : {std::numeric_limits<int>::max(), std::numeric_limits<int>::min(), -1}) {
    bool threw = false;
    try { decode(encodeTGenIndex(i)); } catch (const std::exception&) { threw = true; }
    EXPECT_TRUE(threw);
  }
}

TEST(TypeInf, SizeAndLayoutRejectUnrepresentableTypes) {
  // A type description can be read from a file or handed over by an untrusted
  // peer, and nothing in it is bounded by what a value in memory could be. The
  // size of a type is computed as an 'unsigned int' and a record member offset
  // is held in an 'int' (with -1 reserved for 'not yet determined'), so a
  // fixed array long enough to run past those used to be multiplied and summed
  // through signed overflow -- undefined behavior -- into a wrapped-around
  // layout. Such a type has no representation here and must be rejected.
  const MonoTypePtr huge(FixedArray::make(primty("long"), MonoTypePtr(TLong::make(std::numeric_limits<long>::max()))));

  // sizing the array on its own is rejected: this is the multiplication that
  // overflowed, 8 bytes an element by a length only the encoding bounds
  EXPECT_EXCEPTION(sizeOf(huge));

  // a length that multiplies out without overflowing, but still to a size no
  // value can have, is out of range just the same
  EXPECT_EXCEPTION(sizeOf(MonoTypePtr(FixedArray::make(primty("char"), MonoTypePtr(TLong::make(0x100000000L))))));

  // as is any record laid out over it
  EXPECT_EXCEPTION(Record::make(list(Record::Member("a", huge))));

  // a negative length describes no array at all
  EXPECT_EXCEPTION(sizeOf(MonoTypePtr(FixedArray::make(primty("char"), MonoTypePtr(TLong::make(-1))))));

  // A fixed array can fit in the unsigned size API by itself but leave no room
  // for the tag stored before a variant payload. Adding the tag used to wrap
  // through zero, making allocations disagree with accessors for the payload.
  const unsigned int maxTypeSize = std::numeric_limits<unsigned int>::max();
  const MonoTypePtr nearlyMax(
    FixedArray::make(primty("byte"), tlong(static_cast<long>(maxTypeSize) - 3L)));
  EXPECT_EQ(sizeOf(nearlyMax), maxTypeSize - 3U);

  const MonoTypePtr oversizedVariant(
    Variant::make(list(Variant::Member("x", nearlyMax, 0))));
  EXPECT_EXCEPTION_MSG(sizeOf(oversizedVariant), std::runtime_error, "Variant size is out of range");

  // The same hostile type arriving through the binary decoder must be refused
  // when a consumer asks for its layout.
  std::vector<unsigned char> oversizedVariantBytes;
  encode(oversizedVariant, &oversizedVariantBytes);
  EXPECT_EXCEPTION_MSG(
    sizeOf(decode(oversizedVariantBytes)), std::runtime_error, "Variant size is out of range");

  // Keep the boundary precise: the largest four-byte-aligned result that the
  // unsigned size API can represent is still a valid size.
  const MonoTypePtr largestVariant(
    Variant::make(list(Variant::Member(
      "x", FixedArray::make(primty("byte"), tlong(static_cast<long>(maxTypeSize) - 7L)), 0))));
  EXPECT_EQ(sizeOf(largestVariant), maxTypeSize - 3U);

  // members that each fit but together run past the end of the layout are
  // rejected too -- here it is the running offset that goes out of range
  const MonoTypePtr big(FixedArray::make(primty("char"), MonoTypePtr(TLong::make(0x40000000))));
  Record::Members ms;
  for (size_t i = 0; i < 4; ++i) {
    ms.push_back(Record::Member(".f" + str::from(i), big));
  }
  EXPECT_EXCEPTION(Record::make(ms));

  // a record that ends exactly at the last representable offset is in range
  // until its trailing padding is added, and adding it is what carries the
  // layout past what an offset can hold -- so that record is rejected too,
  // rather than being built and then refusing to give its size
  EXPECT_EXCEPTION(
    Record::make(list(
      Record::Member("a", primty("long")),
      Record::Member("b", MonoTypePtr(FixedArray::make(primty("char"), MonoTypePtr(TLong::make(std::numeric_limits<int>::max() - 8)))))
    ))
  );

  // and the same record arriving as an encoded type description -- which is
  // what the binary decoder consumes -- is rejected rather than crashing it
  std::vector<unsigned char> enc;
  auto put = [&](const void* p, size_t n) {
    const auto* b = static_cast<const unsigned char*>(p);
    enc.insert(enc.end(), b, b + n);
  };
  const int          tcode  = Record::type_case_id;
  const size_t       nmems  = 1;
  const size_t       namesz = 1;
  const unsigned int offset = static_cast<unsigned int>(-1); // 'determine this offset'
  put(&tcode,  sizeof(tcode));
  put(&nmems,  sizeof(nmems));
  put(&namesz, sizeof(namesz));
  put("a", 1);
  put(&offset, sizeof(offset));
  encode(huge, &enc);

  bool threw = false;
  try { decode(enc); } catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // sizes that do fit are unaffected, including an empty array of a type too
  // large to have any elements
  EXPECT_EQ(sizeOf(arrayty(primty("int"), 4)), 16U);
  EXPECT_EQ(sizeOf(MonoTypePtr(FixedArray::make(big, MonoTypePtr(TLong::make(0))))), 0U);
  EXPECT_EQ(sizeOf(tuplety(list(primty("char"), primty("int")))), 8U);

  // ordinary records are laid out as before
  const MonoTypePtr rty =
    Record::make(list(Record::Member("a", primty("char")), Record::Member("b", primty("long"))));
  EXPECT_EQ(sizeOf(rty), 16U);

  const Record* rec = is<Record>(rty);
  EXPECT_TRUE(rec != nullptr);
  EXPECT_EQ(rec->alignedMembers().size(), size_t(3)); // 'a', 7 bytes of padding, 'b'

  // and one whose members do fit still decodes to the layout it describes
  std::vector<unsigned char> ok;
  encode(Record::make(list(Record::Member("x", arrayty(primty("int"), 4), 0))), &ok);
  EXPECT_EQ(sizeOf(decode(ok)), 16U);
}

TEST(TypeInf, CodecRejectsInvalidBoolValue) {
  // the stream codec decodes data that can arrive from an untrusted peer;
  // loading any byte other than 0 or 1 into a bool is undefined behavior, so
  // an out-of-range byte must be rejected rather than read into a bool
  for (unsigned int v = 0; v < 256; ++v) {
    std::string raw(1, static_cast<char>(static_cast<unsigned char>(v)));
    std::istringstream in(raw);

    bool x = false;
    bool threw = false;
    try { decode(&x, in); } catch (const std::exception&) { threw = true; }

    if (v <= 1) {
      EXPECT_TRUE(!threw);
      EXPECT_TRUE(x == (v == 1));
    } else {
      EXPECT_TRUE(threw);
    }
  }

  // valid values still round-trip
  for (bool b : {false, true}) {
    std::ostringstream out;
    encode(b, out);
    std::istringstream in(out.str());
    bool r = !b;
    decode(&r, in);
    EXPECT_TRUE(r == b);
  }
}

TEST(TypeInf, CodecRejectsTruncatedPrimitiveAndMap) {
  {
    std::istringstream in(std::string(sizeof(long) - 1, '\0'));
    long value = 42;
    EXPECT_EXCEPTION(decode(&value, in));
    EXPECT_EQ(value, 42L);
  }

  {
    std::ostringstream out;
    encode(std::numeric_limits<size_t>::max(), out);
    std::istringstream in(out.str());
    std::map<int, int> values;
    EXPECT_EXCEPTION(decode(&values, in));
    EXPECT_TRUE(values.empty());
  }
}

TEST(TypeInf, CodecRejectsOversizedLength) {
  // a length field taken from untrusted data must be checked against what the
  // input can supply, else a hostile count drives an unbounded allocation
  // before the read that would fail
  std::ostringstream out;
  encode(std::numeric_limits<size_t>::max(), out);   // absurd length, no payload
  out.write("hi", 2);

  {
    std::istringstream in(out.str());
    std::string s;
    bool threw = false;
    try { decode(&s, in); } catch (const std::exception&) { threw = true; }
    EXPECT_TRUE(threw);
  }
  {
    std::istringstream in(out.str());
    std::vector<int> xs;
    bool threw = false;
    try { decode(&xs, in); } catch (const std::exception&) { threw = true; }
    EXPECT_TRUE(threw);
  }

  // well-formed data is unaffected
  std::ostringstream good;
  encode(std::string("elephant"), good);
  std::istringstream gin(good.str());
  std::string s;
  decode(&s, gin);
  EXPECT_TRUE(s == "elephant");
}

TEST(TypeInf, CodecRejectsOversizedLengthOnNonSeekableStream) {
  // The length check above passes over a std::istringstream, which can seek.
  // The stream the RPC path actually decodes expressions over cannot:
  // stream::raw_istream sets its get area with setg() and never overrides
  // seekoff, so tellg() on it fails. A check that consulted only tellg() was
  // therefore inert on exactly the untrusted surface it guards, and a hostile
  // length reached the allocation unchecked.
  std::ostringstream out;
  encode(std::numeric_limits<size_t>::max(), out);   // absurd length, no payload
  out.write("hi", 2);
  const std::string enc = out.str();
  std::vector<uint8_t> raw(enc.begin(), enc.end());

  // the premise: this stream really cannot report a position
  {
    stream::raw_istream<char> in(raw);
    EXPECT_TRUE(in.tellg() == std::streampos(-1));
  }

  // Check the message, not merely that something was thrown: resize() on an
  // absurd count throws std::length_error all by itself, so a test that only
  // asked "did it throw" would pass just as happily with the check removed.
  auto rejectedAsTruncated = [](const std::function<void(std::istream&)>& f,
                                const std::vector<uint8_t>& d) {
    stream::raw_istream<char> in(d);
    try {
      f(in);
    } catch (const std::exception& ex) {
      return std::string(ex.what()).find("truncated") != std::string::npos;
    }
    return false;
  };

  EXPECT_TRUE(rejectedAsTruncated(
    [](std::istream& in) { std::string s; decode(&s, in); }, raw));
  EXPECT_TRUE(rejectedAsTruncated(
    [](std::istream& in) { std::vector<int> xs; decode(&xs, in); }, raw));

  // and a well-formed payload still round-trips over the same stream type
  std::ostringstream good;
  encode(std::string("elephant"), good);
  const std::string genc = good.str();
  std::vector<uint8_t> graw(genc.begin(), genc.end());
  stream::raw_istream<char> gin(graw);
  std::string s;
  decode(&s, gin);
  EXPECT_TRUE(s == "elephant");
}

TEST(TypeInf, DecodeRejectsNonPrimitiveSwitchSelector) {
  // A switch binding holds its selector as a Primitive, and the switch
  // constructor calls Primitive's virtuals on it (operator< via PrimPtrLT, to
  // reject duplicate selectors). The selector is encoded as an ordinary
  // expression, though, and nothing in the encoding obliges a peer to put a
  // primitive constant there. Converting the decoded pointer unchecked
  // dispatched those virtuals through the vtable of an unrelated Expr subclass.
  //
  // Two OSS-Fuzz reports of the same defect, differing only in what the
  // selector named and therefore in which sanitizer caught it first:
  //   549385905 -- a record selector, reaching MkRecord::operator==, which read
  //                its std::vector member past the end of the object (ASan
  //                heap-buffer-overflow)
  //   549508407 -- a variable and a nested switch (UBSan bad-cast)
  // Both were found by fuzz-type-decode, which reaches the expression decoder
  // through a type-level expression.
  auto unitExpr = [](std::ostream& out) {
    encode(Unit::type_case_id, out);
    encode(false, out);                                // no annotated type
  };
  auto switchWithSelectors =
    [&](const std::vector<std::function<void(std::ostream&)>>& sels) {
      std::ostringstream ss;
      encode(Switch::type_case_id, ss);
      unitExpr(ss);                                    // scrutinee: ()
      encode(static_cast<size_t>(sels.size()), ss);
      for (const auto& sel : sels) {
        sel(ss);                                       // the selector...
        unitExpr(ss);                                  // ...and its body
      }
      encode(false, ss);                               // no default case
      encode(false, ss);                               // no annotated type
      const std::string s = ss.str();
      return std::vector<uint8_t>(s.begin(), s.end());
    };

  // a record, a variable, and a nested switch: none is a primitive constant, so
  // all three must be rejected
  auto recordSel = [&](std::ostream& out) {
    encode(MkRecord::type_case_id, out);
    encode(static_cast<size_t>(1), out);               // one field...
    encode(std::string("x"), out);                     // ...named x...
    unitExpr(out);                                     // ...holding unit
    encode(false, out);
  };
  auto varSel = [](std::ostream& out) {
    encode(Var::type_case_id, out);
    encode(std::string("x"), out);
    encode(false, out);
  };
  auto nestedSwitchSel = [&](std::ostream& out) {
    encode(Switch::type_case_id, out);
    unitExpr(out);                                     // scrutinee: ()
    encode(static_cast<size_t>(1), out);               // one valid binding
    unitExpr(out);                                     // selector: ()
    unitExpr(out);                                     // body: ()
    encode(false, out);                                // no default case
    encode(false, out);
  };

  std::vector<std::vector<uint8_t>> hostile;
  hostile.push_back(switchWithSelectors({varSel}));
  hostile.push_back(switchWithSelectors({nestedSwitchSel}));
  // the record needs a preceding primitive selector to compare against: with a
  // single binding the duplicate check never invokes the comparator, and it is
  // that comparison which reached MkRecord::operator== in 549385905
  hostile.push_back(switchWithSelectors({unitExpr, recordSel}));

  // Check the message, not merely that something was thrown: constructing a
  // switch can throw on its own (inexhaustive coverage, duplicate selectors),
  // so a test that only asked "did it throw" would pass with the check removed.
  for (const auto& enc : hostile) {
    // rejected where the expression is decoded ...
    std::string msg;
    try {
      ExprPtr e;
      decode(enc, &e);
    } catch (const std::exception& ex) {
      msg = ex.what();
    }
    EXPECT_TRUE(msg.find("primitive constant") != std::string::npos);

    // ... and so also on the type-decoder surface the fuzzer drives, where the
    // same bytes arrive wrapped in a type-level expression
    std::vector<unsigned char> tenc;
    auto append = [&](const void* p, size_t n) {
      const auto* b = static_cast<const unsigned char*>(p);
      tenc.insert(tenc.end(), b, b + n);
    };
    const int tag = TExpr::type_case_id;
    const size_t len = enc.size();
    append(&tag, sizeof(tag));
    append(&len, sizeof(len));
    tenc.insert(tenc.end(), enc.begin(), enc.end());

    msg.clear();
    try {
      decode(tenc);
    } catch (const std::exception& ex) {
      msg = ex.what();
    }
    EXPECT_TRUE(msg.find("primitive constant") != std::string::npos);
  }

  // a switch whose selectors really are primitive constants still round-trips
  Switch::Bindings bs;
  bs.push_back(Switch::Binding(
    PrimitivePtr(new Bool(true, LexicalAnnotation::null())),
    ExprPtr(new Unit(LexicalAnnotation::null()))));
  bs.push_back(Switch::Binding(
    PrimitivePtr(new Bool(false, LexicalAnnotation::null())),
    ExprPtr(new Unit(LexicalAnnotation::null()))));
  ExprPtr sw(new Switch(ExprPtr(new Unit(LexicalAnnotation::null())), bs, LexicalAnnotation::null()));

  std::vector<uint8_t> good;
  encode(sw, &good);
  ExprPtr rt;
  decode(good, &rt);
  EXPECT_TRUE(*rt == *sw);
}

// Every kind of constant that encode writes is one decode reads back. A float
// was written and not read: an expression with a float in it could be encoded
// and then was refused as an unknown kind of expression.
TEST(TypeInf, DecodeReadsEveryKindOfConstantEncodeWrites) {
  const LexicalAnnotation la = LexicalAnnotation::null();
  auto back = [](const ExprPtr& e) {
    std::vector<uint8_t> enc;
    encode(e, &enc);
    ExprPtr r;
    decode(enc, &r);
    return r;
  };

  ExprPtr     fe = back(ExprPtr(new Float(1.5F, la)));
  const Float* f = is<Float>(fe);
  EXPECT_TRUE(f != nullptr);
  if (f != nullptr) { EXPECT_TRUE(f->value() == 1.5F); }

  // (and inside another expression)
  ExprPtr fs = back(ExprPtr(new MkArray(list(ExprPtr(new Float(-0.25F, la)), ExprPtr(new Float(3.0F, la))), la)));
  const MkArray* a = is<MkArray>(fs);
  EXPECT_TRUE(a != nullptr && a->values().size() == 2);
  if (a != nullptr && a->values().size() == 2) {
    const Float* f0 = is<Float>(a->values()[0]);
    EXPECT_TRUE(f0 != nullptr && f0->value() == -0.25F);
  }

  // the other kinds, as before
  const std::vector<ExprPtr> constants = {
    ExprPtr(new Unit(la)),
    ExprPtr(new Bool(true, la)),
    ExprPtr(new Char('c', la)),
    ExprPtr(new Byte(0xfe, la)),
    ExprPtr(new Short(-3, la)),
    ExprPtr(new Int(70000, la)),
    ExprPtr(new Long(1L << 40, la)),
    ExprPtr(new Int128(int128_t(1) << 100, la)),
    ExprPtr(new Float(2.5F, la)),
    ExprPtr(new Double(2.5, la)),
  };
  for (const auto& c : constants) {
    ExprPtr r = back(c);
    EXPECT_EQ(r->case_id(), c->case_id());
    EXPECT_TRUE(show(r) == show(c));
  }
}

TEST(TypeInf, DecodeRejectsEmptySwitchBindings) {
  std::ostringstream out;
  encode(Switch::type_case_id, out);
  encode(Unit::type_case_id, out);                     // scrutinee
  encode(false, out);                                  // no scrutinee type
  encode(static_cast<size_t>(0), out);                 // empty bindings
  encode(true, out);                                   // default follows
  encode(Unit::type_case_id, out);
  encode(false, out);                                  // no default type
  encode(false, out);                                  // no switch type

  const std::string raw = out.str();
  std::vector<uint8_t> enc(raw.begin(), raw.end());
  ExprPtr result;
  EXPECT_EXCEPTION(decode(enc, &result));
}

TEST(TypeInf, ShowToleratesFileRefWithoutArguments) {
  // "fileref" applied to one or two arguments is printed in a special spelling
  // ("t@?", "t@off"), and showFileRef read its first argument before asking how
  // many there were. The compiler only ever applies "fileref" to one or two
  // arguments, but the binary decoder builds a TApp from whatever the buffer
  // says, and nothing in the encoding obliges a peer to supply any -- so a
  // decoded application of "fileref" to nothing indexed an empty vector.
  //
  // OSS-Fuzz 550998929 reaches show() without leaving the decoder: the record
  // layout diagnostics added with SizeAndLayoutRejectUnrepresentableTypes above
  // render the record they reject, member types and all. But any rendering of a
  // decoded type gets there too, e.g. a type error against a peer-supplied
  // type description (ipc/net.C feeds both sides' decoded types to the
  // typechecker, whose errors print them).

  // an application of "fileref" to no arguments, arriving as encoded bytes the
  // way the fuzz harness and the RPC layer receive it, falls back to the
  // generic constructor spelling instead of reading absent arguments
  std::vector<unsigned char> noargs;
  encode(MonoTypePtr(TApp::make(primty("fileref"), MonoTypes())), &noargs);
  EXPECT_EQ(show(decode(noargs)), "(fileref)");

  // more arguments than the spelling has slots for fall back the same way
  // (before, the extras were silently dropped rather than shown)
  std::vector<unsigned char> extra;
  encode(MonoTypePtr(TApp::make(primty("fileref"), list(primty("int"), primty("long"), primty("char")))), &extra);
  EXPECT_EQ(show(decode(extra)), "(fileref int long char)");

  // the reproducer's own shape: a record whose member -- a variant carrying the
  // no-argument application -- has an offset the layout check rejects, where
  // the rejection message renders the record; it must throw, not crash
  const MonoTypePtr payload(TApp::make(primty("fileref"), MonoTypes()));
  Variant::Members vms;
  vms.push_back(Variant::Member(".f0", payload, 0));

  std::vector<unsigned char> rec;
  auto put = [&](const void* p, size_t n) {
    const auto* b = static_cast<const unsigned char*>(p);
    rec.insert(rec.end(), b, b + n);
  };
  const int          tcode  = Record::type_case_id;
  const size_t       nmems  = 1;
  const size_t       namesz = 1;
  const unsigned int offset = 2; // calculated offset is 0; mismatch is rejected
  put(&tcode,  sizeof(tcode));
  put(&nmems,  sizeof(nmems));
  put(&namesz, sizeof(namesz));
  put("a", 1);
  put(&offset, sizeof(offset));
  encode(MonoTypePtr(Variant::make(vms)), &rec);

  bool threw = false;
  try { decode(rec); } catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // the spellings for one and two arguments are unchanged
  std::vector<unsigned char> one, two;
  encode(fileRefTy(primty("int")), &one);
  EXPECT_EQ(show(decode(one)), "int@?");
  encode(fileRefTy(primty("int"), tlong(42)), &two);
  EXPECT_EQ(show(decode(two)), "int@42L");
}

TEST(TypeInf, SubstitutionTerminatesOnCyclicSubstitutions) {
  // substitution is applied to its fixed point, which only exists while no variable
  // stands for a type that mentions it -- unification maintains that, but a
  // substitution derived from decoded type data can be cyclic, and the fixed point it
  // asks for is an infinite type
  MonoTypeSubst self;
  self["a"] = tvar("a");
  EXPECT_TRUE(show(substitute(self, MonoTypePtr(tvar("a")))) == "a");

  MonoTypeSubst nested;
  nested["a"] = arrayty(tvar("a"));
  EXPECT_TRUE(show(substitute(nested, MonoTypePtr(tvar("a")))) == "[a]");

  MonoTypeSubst mutual;
  mutual["a"] = tvar("b");
  mutual["b"] = tvar("a");
  EXPECT_TRUE(show(substitute(mutual, MonoTypePtr(tvar("a")))) == "a");

  // an acyclic substitution must still be carried all the way to its fixed point
  MonoTypeSubst chain;
  chain["a"] = arrayty(tvar("b"));
  chain["b"] = tvar("c");
  chain["c"] = primty("int");
  EXPECT_TRUE(show(substitute(chain, MonoTypePtr(tvar("a")))) == "[int]");
}

TEST(TypeInf, TypeApplicationReductionIsBounded) {
  // '\x.(x x)' named as a type alias, so that applying it to itself is the type-level
  // reading of the term whose reduction never reaches a normal form
  auto omega = [](const std::string& n) {
    return MonoTypePtr(
      Prim::make(n, TAbs::make(str::strings("x"), TApp::make(tvar("x"), list(MonoTypePtr(tvar("x")))))));
  };
  MonoTypePtr diverges = TApp::make(omega("p"), list(omega("q")));

  EXPECT_EXCEPTION(repType(diverges));
  EXPECT_EXCEPTION(sizeOf(diverges));

  // and as the field of a record, where laying the record out in memory is what
  // reduces the application (this is how a decoded type reaches the reduction)
  EXPECT_EXCEPTION(Record::make(list(Record::Member("f", diverges, 0))));

  // an application that does reduce is still reduced, to a normal form
  MonoTypePtr ident = Prim::make("id", TAbs::make(str::strings("x"), tvar("x")));
  EXPECT_TRUE(show(repType(TApp::make(ident, list(primty("int"))))) == "int");
}

TEST(TypeInf, RecordLayoutCostsTheTypesSharedSize) {
  // Interning makes a type with two same-typed fields per level a DAG: k
  // levels hold k+1 distinct types, but 2^k paths reach the innermost one.
  // Laying out each record asks for its members' alignment and representation
  // type, and before those were memoized on the type (as sizeOf already was),
  // each was recomputed per path -- building this type cost 2^k, which is what
  // OSS-Fuzz 554911449 ran into through the same layout walk on a decoded
  // description (its reproducer is in the type-decode fuzz corpus).
  //
  // 24 levels is small enough that every offset stays far inside the record
  // arithmetic bounds, and big enough to tell the two costs apart from either
  // side: measured on one machine (ASan+UBSan), ~39s unmemoized against ~1ms
  // memoized. The 10s deadline sits well away from both.
  const size_t levels = 24;
  const auto t0 = std::chrono::steady_clock::now();

  MonoTypePtr ty = primty("int");
  for (size_t i = 0; i < levels; ++i) {
    Record::Members ms;
    ms.push_back(Record::Member("a", ty));
    ms.push_back(Record::Member("b", ty));
    ty = Record::make(ms);
  }

  const auto elapsed = std::chrono::duration_cast<std::chrono::seconds>(std::chrono::steady_clock::now() - t0);
  EXPECT_TRUE(elapsed.count() < 10);

  // and the layout it computed is the real one: int is 4 bytes aligned to
  // itself, doubling per level
  EXPECT_EQ(alignment(ty), 4U);
  EXPECT_EQ(sizeOf(ty), 4U << levels);
}

// The type decoder accepts TExpr, a whole serialized expression tree carried
// inside a type. A consumer that hands decoded types to the compiler and has
// no use for quoted expressions (hog's log-session init message, off an
// unauthenticated socket) needs to be able to tell, wherever in the type the
// expression sits, including after a round trip through the encoder that an
// untrusted peer would have used.
TEST(TypeInf, EmbedsExpressionFindsATExprAnywhereInAType) {
  auto la = LexicalAnnotation::null();
  MonoTypePtr quoted = texpr(ExprPtr(new Int(42, la)));

  // nothing a producer legitimately stores has one
  EXPECT_FALSE(embedsExpression(primty("int")));
  EXPECT_FALSE(embedsExpression(arrayty(primty("char"))));
  EXPECT_FALSE(embedsExpression(tuplety(list(primty("int"), arrayty(primty("char")), tvar("x")))));
  EXPECT_FALSE(embedsExpression(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("b", arrayty(primty("byte")))})));

  // at the top, and buried at every kind of child position
  EXPECT_TRUE(embedsExpression(quoted));
  EXPECT_TRUE(embedsExpression(arrayty(quoted)));
  EXPECT_TRUE(embedsExpression(tuplety(list(primty("int"), quoted))));
  EXPECT_TRUE(embedsExpression(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("q", quoted)})));
  EXPECT_TRUE(embedsExpression(Variant::make(Variant::Members{Variant::Member("l", primty("int"), 0), Variant::Member("r", arrayty(quoted), 1)})));
  EXPECT_TRUE(embedsExpression(functy(list(primty("int")), quoted)));
  EXPECT_TRUE(embedsExpression(TApp::make(primty("fileref"), list(quoted))));

  // a primitive's representation is a child position too (decoded primitives bring their own)
  EXPECT_FALSE(embedsExpression(primty("p", primty("long"))));
  EXPECT_TRUE(embedsExpression(primty("p", arrayty(quoted))));
  EXPECT_TRUE(embedsExpression(tapp(primty("p", tabs(str::strings("x"), tuplety(list(tvar("x"), quoted)))), list(primty("int")))));

  // ... which is looked at once, however often the type gets to it
  MonoTypePtr nested = primty("long");
  for (size_t i = 0; i < 60; ++i) {
    nested = tapp(primty("p", tabs(str::strings("x"), arrayty(nested))), list(nested));
  }
  EXPECT_FALSE(embedsExpression(nested));

  // and after the round trip an untrusted peer's bytes take
  std::vector<unsigned char> enc;
  encode(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("q", arrayty(quoted))}), &enc);
  EXPECT_TRUE(embedsExpression(decode(enc)));

  enc.clear();
  encode(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("b", arrayty(primty("byte")))}), &enc);
  EXPECT_FALSE(embedsExpression(decode(enc)));
}

// hog reads a producer's values out of a transaction by the type description
// that the producer sent, and stores them in a file that says they have that
// type, so the description has to be one of plain data. The type decoder takes
// more than that, and each of these has been a way to make hog or a reader of
// its log follow the producer's bytes:
//  * head/tail deconstruction hides the member it has taken by renaming it with
//    a ".p" prefix, so that the tail keeps the layout of the whole: the layout
//    counts a hidden member, and instances that walk a type by head and tail
//    skip it. The decoder takes member names verbatim, so a description can
//    arrive with members already hidden, and hog's readers then check for the
//    bytes of the members they can see and load the whole value
//  * a file reference is a number to whoever stores it, and a value of the type
//    it refers to (any type) to whoever loads it
//  * functions, existentials, recursive types and opaque C++ types are addresses
// whyNotPlainData has to find them wherever in the type they sit, including in
// the representation of a named type and after a round trip through the encoder
// that an untrusted peer would have used.
TEST(TypeInf, WhyNotPlainDataFindsWhatHogCannotStore) {
  MonoTypePtr filler      = arrayty(primty("byte"), 4096);
  MonoTypePtr hiddenField = Record::make(Record::Members{Record::Member(".pfiller", filler), Record::Member("y", primty("int"))});
  MonoTypePtr hiddenCtor  = Variant::make(Variant::Members{Variant::Member(".pfiller", filler, 0), Variant::Member("tick", primty("unit"), 1)});

  // this is what makes a hidden member dangerous to such a consumer: all that
  // can be seen is an int or a payload-free constructor, in a value 4096 bytes larger
  EXPECT_EQ(is<Record>(hiddenField)->headMember().field, "y");
  EXPECT_TRUE(is<Record>(hiddenField)->tailType() == primty("unit"));
  EXPECT_EQ(sizeOf(hiddenField), 4100U);
  EXPECT_EQ(is<Variant>(hiddenCtor)->headMember().selector, "tick");
  EXPECT_EQ(sizeOf(hiddenCtor), 4100U);

  // what a producer stores (storage.H): primitives, strings and arrays, fixed
  // arrays, tuples and sums (members ".f0", ".f1", ...), records, variants,
  // enumerations and named types of those
  MonoTypePtr rec = Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("b", arrayty(primty("byte")))});
  MonoTypePtr var = Variant::make(Variant::Members{Variant::Member("l", primty("int"), 0), Variant::Member("r", primty("unit"), 1)});
  EXPECT_EQ(whyNotPlainData(primty("int")), "");
  EXPECT_EQ(whyNotPlainData(primty("unit")), "");
  EXPECT_EQ(whyNotPlainData(arrayty(primty("char"))), "");
  EXPECT_EQ(whyNotPlainData(arrayty(primty("double"), 8)), "");
  EXPECT_EQ(whyNotPlainData(tuplety(list(primty("int"), arrayty(primty("char")), arrayty(rec)))), "");
  EXPECT_EQ(whyNotPlainData(sumtype(primty("int"), primty("double"))), "");
  EXPECT_EQ(whyNotPlainData(rec), "");
  EXPECT_EQ(whyNotPlainData(var), "");
  EXPECT_EQ(whyNotPlainData(primty("datetime", primty("long"))), "");
  EXPECT_EQ(whyNotPlainData(tapp(primty("penum", tabs(str::strings("r", "v"), tvar("r"))), list(primty("short"), var))), "");

  // the tails that deconstruction itself makes have hidden members
  EXPECT_TRUE(whyNotPlainData(is<Record>(rec)->tailType()) != "");
  EXPECT_TRUE(whyNotPlainData(is<Variant>(var)->tailType()) != "");

  // each of the things that are not data, as hog would say it
  MonoTypePtr stream = Recursive::make("x", closty(primty("unit"), tuplety(list(primty("int"), tvar("x"))))); // 'stream int' in streams.hob
  EXPECT_EQ(whyNotPlainData(hiddenField), "the hidden field '.pfiller'");
  EXPECT_EQ(whyNotPlainData(hiddenCtor), "the hidden constructor '.pfiller'");
  EXPECT_EQ(whyNotPlainData(fileRefTy(primty("long"))), "a file reference");
  EXPECT_EQ(whyNotPlainData(fileRefTy(stream)), "a file reference");
  EXPECT_EQ(whyNotPlainData(functy(list(primty("int")), primty("int"))), "a function");
  EXPECT_TRUE(whyNotPlainData(stream) != "");
  EXPECT_EQ(whyNotPlainData(Exists::make("E", tuplety(list(tvar("E"), primty("int"))))), "an existential type");
  EXPECT_EQ(whyNotPlainData(lift<std::string, true>::type(nulltdb)), "the opaque type <std::string>");
  EXPECT_EQ(whyNotPlainData(Recursive::make("x", sumtype(primty("unit"), tuplety(list(primty("long"), tvar("x")))))), "a recursive type");

  // a type with type variables describes no value (and each one that hog decodes
  // may build sets of variable names up to maxTypeVarSetBytes, so hog stops at
  // the first); a name that a type function or a recursive type binds is not one
  EXPECT_EQ(whyNotPlainData(tvar("plaindatafv")), "a type variable");
  EXPECT_EQ(whyNotPlainData(arrayty(tuplety(list(primty("int"), tvar("plaindatafv"))))), "a type variable");
  EXPECT_EQ(whyNotPlainData(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("b", TGen::make(0))})), "a type variable");
  EXPECT_EQ(whyNotPlainData(tapp(primty("x"), list(tvar("plaindatafv")))), "a type variable");

  // a type function counts as having no type variables, whatever its body
  // says, so its body's are found by looking, and it is not data itself
  const MonoTypePtr hides = TAbs::make(str::seq(), tuplety(list(tvar("hiddenfv0"), tvar("hiddenfv1"))));
  EXPECT_TRUE(!hasFreeVariables(hides));
  EXPECT_EQ(whyNotPlainData(hides), "a type function");
  EXPECT_EQ(whyNotPlainData(TAbs::make(str::seq(), primty("int"))), "a type function");
  EXPECT_EQ(whyNotPlainData(arrayty(hides)), "a type function");
  EXPECT_EQ(whyNotPlainData(tuplety(list(primty("int"), arrayty(hides)))), "a type function");
  EXPECT_EQ(whyNotPlainData(primty("alias", hides)), "a type function");
  EXPECT_EQ(whyNotPlainData(primty("penum", tabs(str::strings("r", "v"), tvar("r")))), "a type function");

  // the one use that data has for a type function is a named one applied to all
  // of its arguments (as 'penum' is above), whose body is looked at with its
  // argument names bound; any other application is refused
  const std::string notNamed = "an application of something other than a named type function to its arguments";
  EXPECT_EQ(whyNotPlainData(tapp(primty("alias", tabs(str::strings("x"), tuplety(list(tvar("x"), tvar("hiddenfv0"))))), list(primty("int")))), "a type variable");
  EXPECT_EQ(whyNotPlainData(tapp(primty("alias", tabs(str::strings("x"), arrayty(tabs(str::strings("y"), tvar("x"))))), list(primty("int")))), "a type function");
  EXPECT_EQ(whyNotPlainData(tapp(TAbs::make(str::strings("x"), primty("int")), list(primty("long")))), notNamed);
  EXPECT_EQ(whyNotPlainData(tapp(primty("x"), list(primty("int")))), notNamed);
  EXPECT_EQ(whyNotPlainData(tapp(primty("penum", tabs(str::strings("r", "v"), tvar("r"))), list(primty("short")))), notNamed);
  EXPECT_EQ(whyNotPlainData(arrayty(tapp(primty("x"), list(primty("int"))))), notNamed);
  EXPECT_EQ(whyNotPlainData(tapp(primty("penum", tabs(str::strings("r", "v"), tvar("r"))), list(primty("short"), arrayty(primty("penum", tabs(str::strings("r", "v"), tvar("r"))))))), "a type function");

  // buried at every kind of child position
  MonoTypes bad = list(hiddenField, hiddenCtor, fileRefTy(arrayty(primty("char"))), functy(list(primty("int")), primty("int")), lift<std::string, true>::type(nulltdb));
  for (const auto& b : bad) {
    EXPECT_TRUE(whyNotPlainData(arrayty(b)) != "");
    EXPECT_TRUE(whyNotPlainData(arrayty(b, 3)) != "");
    EXPECT_TRUE(whyNotPlainData(tuplety(list(primty("long"), b))) != "");
    EXPECT_TRUE(whyNotPlainData(Record::make(Record::Members{Record::Member("a", arrayty(primty("char"))), Record::Member("b", b)})) != "");
    EXPECT_TRUE(whyNotPlainData(Variant::make(Variant::Members{Variant::Member("l", primty("int"), 0), Variant::Member("r", b, 1)})) != "");

    // and in the representation of a named type, which is its layout
    EXPECT_TRUE(whyNotPlainData(primty("alias", b)) != "");
    EXPECT_TRUE(whyNotPlainData(arrayty(primty("alias", b))) != "");
    EXPECT_TRUE(whyNotPlainData(tapp(primty("alias", tabs(str::strings("x"), tuplety(list(tvar("x"), b)))), list(primty("int")))) != "");

    // and after the round trip an untrusted peer's bytes take
    std::vector<unsigned char> enc;
    encode(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("b", primty("alias", b))}), &enc);
    EXPECT_TRUE(whyNotPlainData(decode(enc)) != "");
  }

  // a function's argument names stand for types in its own body only: in the
  // body of another named function applied in there they are type variables
  // (reduction never substitutes into a named type's representation), whichever
  // of the two applications is met first
  MonoTypePtr inner   = primty("pinner", tabs(str::strings("y"), tuplety(list(tvar("y"), tvar("x")))));
  MonoTypePtr outerFn = primty("qouter", tabs(str::strings("x"), tapp(inner, list(primty("int")))));
  MonoTypePtr outerAp = tapp(outerFn, list(primty("long")));
  EXPECT_EQ(whyNotPlainData(outerAp), "a type variable");
  EXPECT_EQ(whyNotPlainData(arrayty(outerAp)), "a type variable");
  EXPECT_EQ(whyNotPlainData(tuplety(list(arrayty(outerAp), arrayty(tapp(inner, list(primty("int"))))))), "a type variable");
  EXPECT_EQ(whyNotPlainData(tuplety(list(arrayty(tapp(inner, list(primty("int")))), arrayty(outerAp)))), "a type variable");
  {
    std::vector<unsigned char> oenc;
    encode(arrayty(outerAp), &oenc);
    EXPECT_EQ(whyNotPlainData(decode(oenc)), "a type variable");
  }
  // (an inner function that uses only its own argument is fine there)
  MonoTypePtr innerOk = primty("pinnerok", tabs(str::strings("y"), arrayty(tvar("y"))));
  EXPECT_EQ(whyNotPlainData(tapp(primty("qouterok", tabs(str::strings("x"), tuplety(list(tvar("x"), tapp(innerOk, list(tvar("x"))))))), list(primty("long")))), "");

  // nor do they stand for types in the representation of a named type that is
  // not a function and is mentioned in the body, directly or through another
  // named type, whichever function that mentions it is met first
  MonoTypePtr named   = primty("qnamed", arrayty(tvar("x")));
  MonoTypePtr namedAp = tapp(primty("fnamed", tabs(str::strings("x"), named)), list(primty("long")));
  MonoTypePtr otherAp = tapp(primty("gnamed", tabs(str::strings("z"), named)), list(primty("long")));
  EXPECT_EQ(whyNotPlainData(namedAp), "a type variable");
  EXPECT_EQ(whyNotPlainData(tuplety(list(namedAp, otherAp))), "a type variable");
  EXPECT_EQ(whyNotPlainData(tuplety(list(otherAp, namedAp))), "a type variable");
  EXPECT_EQ(whyNotPlainData(tapp(primty("fnamed2", tabs(str::strings("x"), primty("qnamed2", named))), list(primty("long")))), "a type variable");
  {
    std::vector<unsigned char> nenc;
    encode(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("b", namedAp)}), &nenc);
    EXPECT_EQ(whyNotPlainData(decode(nenc)), "a type variable");
  }
  // (a named type without variables is fine there)
  EXPECT_EQ(whyNotPlainData(tapp(primty("fnamedok", tabs(str::strings("x"), tuplety(list(tvar("x"), primty("qnamedok", arrayty(primty("int"))))))), list(primty("long")))), "");

  // a stored sequence is a file reference by another name
  EXPECT_EQ(whyNotPlainData(storedStreamOf(primty("long"), 10)), "a file reference");

  // a named type's representation is looked at once, however often the type gets to it
  MonoTypePtr nested = primty("long");
  for (size_t i = 0; i < 60; ++i) {
    nested = tapp(primty("p", tabs(str::strings("x"), arrayty(nested))), list(nested));
  }
  EXPECT_EQ(whyNotPlainData(nested), "");

  std::vector<unsigned char> enc;
  encode(rec, &enc);
  EXPECT_EQ(whyNotPlainData(decode(enc)), "");
}

// show() renames a type's variables to a, b, ..., z, t0, t1, ... and a type can
// already use those names. The renaming used to be applied to its fixed point:
// renaming 'c' to 'b' where 'b' is itself renamed 'a' took both to 'a', and a
// run of such names ('t3' to 't2' to 't1' ...) was followed once per name from
// each name on it. A type description read from a file or from a peer chooses
// its own names. The renaming is now applied in one simultaneous step.
TEST(TypeInf, CanonicalVariableNamesDoNotChain) {
  const MonoTypePtr bcd(tapp(primty("f"), list(tvar("b"), tvar("c"), tvar("d"))));
  EXPECT_EQ(show(bcd), "(f a b c)");
  EXPECT_EQ(show(qualtype(bcd)), "(f a b c)");
  EXPECT_EQ(show(std::make_shared<Constraint>("C", list(tvar("b"), tvar("c"), tvar("d")))), "C a b c");
  EXPECT_EQ(str::cdelim(showNoSimpl(simplifyVarNames(list(tvar("b"), tvar("c"), tvar("d")))), " "), "a b c");
  EXPECT_EQ(show(std::make_shared<PolyType>(0, qualtype(bcd))), "(f a b c)");

  Record::Members ms;
  ms.push_back(Record::Member("x", tvar("b")));
  ms.push_back(Record::Member("y", tvar("c")));
  ms.push_back(Record::Member("z", tvar("d")));
  EXPECT_EQ(show(Record::make(ms)), "{ x:a, y:b, z:c }");
  EXPECT_EQ(show(Func::make(tvar("b"), tvar("c"))), "a -> b");
  EXPECT_EQ(show(Func::make(tvar(".t5"), tvar("a"))), "a -> b");

  // two names that swap
  EXPECT_EQ(show(Func::make(tvar("b"), tvar("a"))), "b -> a");
  EXPECT_EQ(show(tapp(primty("f"), list(tvar("t0"), tvar("a")))), "(f b a)");

  // an instance shows its types under one renaming, applied the same way
  std::ostringstream inst;
  TCInstanceFn("C", list(std::make_shared<Constraint>("D", list(tvar("c")))), list(tvar("b"), tvar("c")), MemberMapping(), LexicalAnnotation::null()).show(inst);
  EXPECT_EQ(inst.str(), "instance (D b) => C a b where\n");

  // names that are not in each other's way are renamed as they always were
  EXPECT_EQ(show(tapp(primty("f"), list(tvar("y"), tvar("a"), tvar("x")))), "(f c a b)");
  EXPECT_EQ(show(tapp(primty("f"), list(tvar("zz"), tvar("yy")))), "(f b a)");
  EXPECT_EQ(show(Func::make(tvar(".t12"), tvar(".t5"))), "a -> b");
  EXPECT_EQ(show(tuplety(list(tvar(".t5"), tvar(".t7"), tvar(".t5")))), "(a * b * a)");

  // and simplifying what is already simplified changes nothing, with any
  // number of names (the canonical names do not sort as they count: 't10'
  // comes before 't2')
  EXPECT_TRUE(simplifyVarNames(simplifyVarNames(bcd)) == simplifyVarNames(bcd));
  MonoTypes forty;
  for (int k = 0; k < 40; ++k) {
    forty.push_back(tvar("idem" + str::from(100 + k)));
  }
  const MonoTypePtr wide(tapp(primty("f"), forty));
  const MonoTypePtr once = simplifyVarNames(wide);
  EXPECT_EQ(show(once).substr(0, 12), "(f a b c d e");
  EXPECT_EQ(show(once).substr(show(once).size() - 17), " t10 t11 t12 t13)");
  EXPECT_TRUE(simplifyVarNames(once) == once);
  EXPECT_EQ(show(wide), show(once));
}

TEST(TypeInf, CanonicalRenamingIsAppliedInOneStep) {
  // The names that sort first here use up 'a' to 't998', so that 't1000' comes up
  // where the canonical name is 't999', 't1001' where it is 't1000', and so on:
  // followed to its fixed point, each of the 300 became the one before it and
  // then what that one became. What is checked is the result, not how long it
  // takes: each name gets a canonical name of its own.
  NameSet    names;
  MonoTypes  vars;
  for (int k = 0; k < 1025; ++k) {
    names.insert("a" + str::from(10000 + k));
  }
  for (int k = 1000; k < 1300; ++k) {
    names.insert("t" + str::from(k));
  }
  for (const auto& n : names) {
    vars.push_back(tvar(n));
  }
  EXPECT_EQ(canonicalName(26 + 999), "t999");

  NameSet canonical;
  for (size_t i = 0; i < names.size(); ++i) {
    canonical.insert(canonicalName(static_cast<int>(i)));
  }

  const MonoTypePtr chained(tapp(primty("f"), vars));
  const MonoTypePtr simple = simplifyVarNames(chained);
  EXPECT_TRUE(tvarNames(simple) == canonical);
  EXPECT_TRUE(tvarNames(simplifyVarNames(qualtype(chained))) == canonical);
  EXPECT_TRUE(tvarNames(simplifyVarNames(vars)) == canonical);
  EXPECT_TRUE(tvarNames(simplifyVarNames(std::make_shared<Constraint>("C", vars))) == canonical);

  // in order: the first name is 'a' and the last is the last canonical name
  const TApp* sapp = is<TApp>(simple);
  EXPECT_TRUE(sapp != nullptr && sapp->args().size() == vars.size());
  auto nameOf = [](const MonoTypePtr& t) { const TVar* v = is<TVar>(t); return v != nullptr ? v->name() : std::string(); };
  EXPECT_EQ(nameOf(sapp->args().front()), "a");
  EXPECT_EQ(nameOf(sapp->args()[1025]), "t999");
  EXPECT_EQ(nameOf(sapp->args().back()), canonicalName(static_cast<int>(vars.size()) - 1));

  EXPECT_TRUE(simplifyVarNames(simple) == simple);
}

// A type abstraction prints its body in place. It used to print it with show()
// into a string of its own -- so n nested abstractions copied the body's text n
// times -- and that show renamed the body's variables without renaming the
// argument names in front of them: '\x.[x]' printed as '\x.[a]'. The printed
// text is also what unification compares two abstractions by.
TEST(TypeInf, TypeAbstractionsShowTheirBodiesInPlace) {
  const MonoTypePtr idArr = TAbs::make(str::strings("x"), arrayty(tvar("x")));
  EXPECT_EQ(show(idArr), "\\x.[x]");
  EXPECT_EQ(show(TAbs::make(str::strings("x"), TAbs::make(str::strings("y"), tapp(tvar("y"), list(tvar("x")))))), "\\x.\\y.(y x)");
  EXPECT_EQ(show(TAbs::make(str::strings("x", "y"), Func::make(tvar("y"), tvar("x")))), "\\x y.y -> x");
  EXPECT_EQ(show(TAbs::make(str::seq(), primty("int"))), "\\().int");

  // a name that the abstraction does not bind is printed as it is, too
  EXPECT_EQ(show(TAbs::make(str::strings("x"), arrayty(tvar("elephant")))), "\\x.[elephant]");

  // inside a type with variables of its own, those are renamed as ever, in the
  // body as well, and the argument names are left alone
  EXPECT_EQ(show(tuplety(list(tvar("q"), TAbs::make(str::strings("x"), tuplety(list(tvar("x"), tvar("q"))))))), "(a * \\x.(x * a))");

  // every level writes to the stream it was given: what 400 nested abstractions
  // around a body write is the body once and each level's own three characters
  MonoTypePtr nested = arrayty(primty("int"));
  std::string expect = "[int]";
  for (size_t i = 0; i < 400; ++i) {
    nested = TAbs::make(str::strings("x"), nested);
    expect = "\\x." + expect;
  }
  std::ostringstream direct;
  nested->show(direct);
  EXPECT_EQ(direct.str(), expect);
  EXPECT_EQ(show(nested), expect);

}

TEST(TypeInf, TypeAbstractionsUnifyByWhatTheyPrint) {
  // unification does not look inside a type abstraction: two of them are the
  // same type to it if they print the same (lang/typeinf.C). These two are
  // different types that do -- 'int' is a different type when it is given a
  // representation, and prints as 'int' either way
  const MonoTypePtr plain = TAbs::make(str::strings("x"), arrayty(Prim::make("int")));
  const MonoTypePtr named = TAbs::make(str::strings("x"), arrayty(Prim::make("int", primty("long"))));
  EXPECT_TRUE(!(*plain == *named));
  EXPECT_EQ(show(plain), show(named));
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    mgu(plain, named, &u);
    EXPECT_EQ(u.size(), size_t(0));
  }

  // so abstractions that differ in a free variable of their bodies no longer
  // are the same -- they both printed as '\x.[a]', and were taken as equal
  // without 'y' and 'z' being made equal -- and neither are '\x.x' and '\x.y'
  // (both '\x.a'), nor two with variables that inference made
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    EXPECT_EXCEPTION(mgu(TAbs::make(str::strings("x"), arrayty(tvar("y"))), TAbs::make(str::strings("x"), arrayty(tvar("z"))), &u));
  }
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    EXPECT_EXCEPTION(mgu(TAbs::make(str::strings("x"), tvar("x")), TAbs::make(str::strings("x"), tvar("y")), &u));
  }
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    EXPECT_EXCEPTION(mgu(TAbs::make(str::strings("x"), arrayty(tvar(".t5"))), TAbs::make(str::strings("x"), arrayty(tvar(".t7"))), &u));
  }

  // what was so before and still is: the names in the body of an abstraction
  // are not among a type's variables, so substitution leaves an abstraction as
  // it is, and show() names the variables around one without regard to it
  const MonoTypePtr abs = TAbs::make(str::strings("x"), arrayty(tvar("a")));
  EXPECT_TRUE(tvarNames(abs).empty());
  MonoTypeSubst sub;
  sub["a"] = primty("int");
  EXPECT_TRUE(substitute(sub, abs) == abs);
  EXPECT_EQ(show(tuplety(list(tvar("q"), abs))), "(a * \\x.[a])");
}

// The errors about a type's size and layout say what the type is, and are raised
// for what a type-level application reduced to as well as for what a description
// spelled out. Types are shared, so a type that is small in memory can print at
// gigabytes; and a type of few nodes can be long as text. Each of these errors
// now shows a type only if its term is small, and only the start of a long text.
TEST(TypeInf, SizeAndLayoutErrorsBoundTheTypesTheyShow) {
  auto errorOf = [](const std::function<void()>& f) {
    std::string msg;
    try {
      f();
    } catch (const std::exception& ex) {
      msg = ex.what();
    }
    return msg;
  };
  const MonoTypePtr huge = TLong::make(std::numeric_limits<long>::max());

  // 12 doublings: 13 records, whose term has 4,096 leaves
  MonoTypePtr dag = primty("char");
  for (size_t i = 0; i < 12; ++i) {
    Record::Members ms;
    ms.push_back(Record::Member("boundedShowA", dag));
    ms.push_back(Record::Member("boundedShowB", dag));
    dag = Record::make(ms);
  }
  EXPECT_EQ(sizeOf(dag), 4096U);

  const std::string described = "a type whose term has more than 1000 nodes";
  EXPECT_EQ(showBounded(dag), described);
  EXPECT_EQ(showBounded(arrayty(primty("int"))), "[int]");
  EXPECT_EQ(showBounded(std::make_shared<Constraint>("C", list(tvar("x"), dag))), "C over types whose terms have more than 1000 nodes");
  EXPECT_EQ(showBounded(std::make_shared<Constraint>("C", list(tvar("x"), primty("int")))), "C a int");

  EXPECT_EQ(errorOf([&]() { sizeOf(FixedArray::make(dag, huge)); }), "Array size exceeds the maximum representable type size: " + described);
  EXPECT_EQ(errorOf([&]() { sizeOf(FixedArray::make(dag, TLong::make(-1))); }), "Can't determine size of array of negative length: " + described);
  EXPECT_EQ(errorOf([&]() { sizeOf(TAbs::make(str::strings("x"), dag)); }), "Can't determine size of type abstraction: " + described);
  EXPECT_EQ(errorOf([&]() { sizeOf(tapp(primty("boundedShowNoSuchType"), list(dag))); }), "Can't determine size of monotype: " + described);
  EXPECT_EQ(errorOf([&]() { is<FixedArray>(FixedArray::make(primty("char"), dag))->requireLength(); }), "Cannot determine length of array from non-fixed length: " + described);
  EXPECT_EQ(errorOf([&]() { is<Record>(dag)->member("boundedShowC"); }).find("Field 'boundedShowC'"), size_t(0));
  EXPECT_TRUE(errorOf([&]() { is<Record>(dag)->member("boundedShowC"); }).size() < 200);

  Variant::Members vms;
  vms.push_back(Variant::Member("boundedShowL", dag, 0));
  vms.push_back(Variant::Member("boundedShowR", dag, 1));
  const MonoTypePtr var = Variant::make(vms);
  EXPECT_EQ(errorOf([&]() { is<Variant>(var)->payload("nope"); }), "No selector named 'nope' in the variant '" + described + "'.");
  EXPECT_EQ(errorOf([&]() { is<Variant>(var)->index("nope"); }),   "No selector named 'nope' in the variant '" + described + "'.");
  EXPECT_EQ(errorOf([&]() { is<Variant>(var)->id("nope"); }),      "No selector named 'nope' in the variant '" + described + "'.");

  // the members a record or variant is refused for are shown the same way
  Record::Members dupFields;
  dupFields.push_back(Record::Member("boundedShowDup", dag));
  dupFields.push_back(Record::Member("boundedShowDup", dag));
  EXPECT_EQ(errorOf([&]() { Record::make(dupFields); }), "Can't construct record with duplicate field name 'boundedShowDup': " + described);

  Variant::Members dupCtors;
  dupCtors.push_back(Variant::Member("boundedShowDup", dag, 0));
  dupCtors.push_back(Variant::Member("boundedShowDup", dag, 1));
  EXPECT_EQ(errorOf([&]() { Variant::make(dupCtors); }), "Can't construct variant with duplicate constructor name 'boundedShowDup': " + described);

  // a small type is still shown in full
  EXPECT_EQ(
    errorOf([&]() { sizeOf(FixedArray::make(primty("long"), huge)); }),
    "Array size exceeds the maximum representable type size: [:long|9223372036854775807L:]"
  );

  // 20 fields with names of 10,000 characters are 21 nodes and 200,000
  // characters: the first 65,536 of them are shown
  Record::Members longNames;
  for (size_t i = 0; i < 20; ++i) {
    longNames.push_back(Record::Member(std::string(10000, 'n') + str::from(i), primty("char")));
  }
  const MonoTypePtr longRecord = Record::make(longNames);
  const std::string prefix = "Array size exceeds the maximum representable type size: ";
  const std::string longMsg = errorOf([&]() { sizeOf(FixedArray::make(longRecord, huge)); });
  EXPECT_EQ(longMsg.size(), prefix.size() + 65536 + 3);
  EXPECT_EQ(longMsg.substr(0, prefix.size() + 8), prefix + "[:{ nnnn");
  EXPECT_EQ(longMsg.substr(longMsg.size() - 4), "n...");
  EXPECT_EQ(showBounded(longRecord).size(), size_t(65536 + 3));
  EXPECT_TRUE(show(longRecord).size() > 200000);

  // the cut does not leave part of a character behind: here it falls inside
  // one of two bytes, and the text ends with the character before it
  const std::string eacute = "\xC3\xA9";
  std::string accents;
  for (size_t i = 0; i < 5000; ++i) {
    accents += eacute;
  }
  Record::Members accented;
  for (size_t i = 0; i < 20; ++i) {
    accented.push_back(Record::Member("x" + accents + str::from(i), primty("char")));
  }
  const std::string cut = showBounded(Record::make(accented));
  EXPECT_EQ(cut.size(), size_t(65535 + 3));
  EXPECT_EQ(cut.substr(0, 5), "{ x" + eacute);
  EXPECT_EQ(cut.substr(cut.size() - 5), eacute + "...");
}

// Every type knows the names of the type variables free in it. A type used to own
// a copy of that set, so a description of some variables inside some levels of
// nesting -- as many bytes as their sum -- decoded to as many copied names as
// their product. A type now shares the set of the part that has all of its
// names, and the sets that still have to be built while a description is decoded
// (or a type-level application reduced) are charged to a fixed budget.
TEST(TypeInf, TypesShareTheirFreeVariableNames) {
  auto built = [](const TypeVarSetStats& since) {
    TypeVarSetStats now = typeVarSetStats();
    now.sets  -= since.sets;
    now.names -= since.names;
    return now;
  };

  // all types without type variables hold one empty set
  EXPECT_TRUE(primty("int")->freeTVars.empty());
  EXPECT_TRUE(primty("int")->freeTVars.sharedWith(arrayty(tuplety(list(primty("char"), primty("long"))))->freeTVars));
  EXPECT_TRUE(primty("int")->freeTVars.sharedWith(TLong::make(42)->freeTVars));

  // [[[...(x v0 v1 v2 ...)...]]]: one set is built, for the application, and
  // every level around it holds that set (the names are not used anywhere else,
  // so that these types are new to the type memo)
  const size_t vars = 300, levels = 200;
  MonoTypes vs;
  for (size_t i = 0; i < vars; ++i) {
    vs.push_back(tvar("sharedfv" + str::from(i)));
  }
  TypeVarSetStats s0 = typeVarSetStats();
  const MonoTypePtr inner = tapp(primty("x"), vs);
  MonoTypePtr outer = inner;
  for (size_t i = 0; i < levels; ++i) {
    outer = arrayty(outer);
  }
  EXPECT_EQ(built(s0).sets, size_t(1));
  EXPECT_EQ(built(s0).names, vars);
  EXPECT_TRUE(outer->freeTVars.sharedWith(inner->freeTVars));
  EXPECT_EQ(outer->freeTVars.size(), vars);
  EXPECT_EQ(tvarNames(outer).size(), vars);
  EXPECT_TRUE(isFreeVarNameIn("sharedfv299", outer));
  EXPECT_TRUE(!isFreeVarNameIn("sharedfv300", outer));
  EXPECT_TRUE(!isMonoSingular(outer));
  EXPECT_TRUE(hasFreeVariables(outer));

  // each kind of type shares with the part that has all of its names, where one
  // does: the other parts may have none, the same set, or some of its names
  s0 = typeVarSetStats();
  const MonoTypePtr one = tvar("sharedfv7");
  Record::Members rms;
  rms.push_back(Record::Member("p", primty("int")));
  rms.push_back(Record::Member("q", inner));
  rms.push_back(Record::Member("r", outer));
  rms.push_back(Record::Member("s", one));
  Variant::Members vms;
  vms.push_back(Variant::Member("P", one, 0));
  vms.push_back(Variant::Member("Q", inner, 1));
  vms.push_back(Variant::Member("R", primty("unit"), 2));
  for (const MonoTypePtr& t : list(
         Prim::make("sharedfvAlias", inner),
         tapp(one, list(primty("int"), inner, one)),
         tapp(outer, list(one)),
         FixedArray::make(inner, one),
         FixedArray::make(one, inner),
         FixedArray::make(inner, TLong::make(3)),
         Record::make(rms),
         Variant::make(vms),
         Func::make(inner, outer),
         Func::make(one, inner),
         Func::make(inner, primty("int")),
         Exists::make("sharedfvNotThere", inner),
         Recursive::make("sharedfvNotThere", inner))) {
    EXPECT_TRUE(t->freeTVars.sharedWith(inner->freeTVars));
  }
  EXPECT_EQ(built(s0).sets, size_t(0));

  // a type whose parts each have a name that the others lack has all of them,
  // in a set of its own, which the types around it share again
  s0 = typeVarSetStats();
  const MonoTypePtr joined = Func::make(tvar("leftfv"), arrayty(tvar("rightfv")));
  EXPECT_TRUE(tvarNames(joined) == toSet(str::strings("leftfv", "rightfv")));
  EXPECT_TRUE(tuplety(list(tvar("leftfv"), joined, primty("int")))->freeTVars.sharedWith(joined->freeTVars));
  EXPECT_EQ(built(s0).sets, size_t(1));
  EXPECT_EQ(built(s0).names, size_t(2));

  // binding a name takes it out of the set, and only then is the set not shared
  const MonoTypePtr body = tuplety(list(tvar("boundfv"), tvar("freefv")));
  EXPECT_TRUE(tvarNames(Recursive::make("boundfv", body)) == toSet(str::strings("freefv")));
  EXPECT_TRUE(tvarNames(Exists::make("freefv", body)) == toSet(str::strings("boundfv")));
  EXPECT_TRUE(isMonoSingular(Exists::make("boundfv", arrayty(tvar("boundfv")))));
  EXPECT_TRUE(Exists::make("boundfv", arrayty(tvar("boundfv")))->freeTVars.sharedWith(primty("int")->freeTVars));

  // what is decoded shares in the same way: the description below is of the
  // nested arrays above, with names of its own
  using bytes = std::vector<unsigned char>;
  auto raw = [](bytes* bs, const void* p, size_t n) {
    const auto* b = reinterpret_cast<const unsigned char*>(p);
    bs->insert(bs->end(), b, b + n);
  };
  auto tag  = [&](bytes* bs, int id) { raw(bs, &id, sizeof(id)); };
  auto text = [&](bytes* bs, const std::string& s) { const size_t n = s.size(); raw(bs, &n, sizeof(n)); raw(bs, s.data(), n); };

  bytes wide;
  for (size_t i = 0; i < levels; ++i) {
    tag(&wide, Array::type_case_id);
  }
  tag(&wide, TApp::type_case_id);
  tag(&wide, Prim::type_case_id); text(&wide, "x"); wide.push_back(0);
  raw(&wide, &vars, sizeof(vars));
  for (size_t i = 0; i < vars; ++i) {
    tag(&wide, TVar::type_case_id); text(&wide, "decodedfv" + str::from(i));
  }
  s0 = typeVarSetStats();
  const MonoTypePtr decoded = decode(wide);
  EXPECT_EQ(built(s0).sets, size_t(1));
  EXPECT_EQ(built(s0).names, vars);
  EXPECT_EQ(tvarNames(decoded).size(), vars);
  EXPECT_TRUE(is<Array>(decoded) != nullptr);
  EXPECT_TRUE(decoded->freeTVars.sharedWith(is<Array>(decoded)->type()->freeTVars));

}

// The sets of type variable names that types can't share are charged to a fixed
// budget while a type description is decoded, and the description refused when
// it is spent.
TEST(TypeInf, DecodeBoundsTheTypeVariableSetsItBuilds) {
  auto built = [](const TypeVarSetStats& since) {
    TypeVarSetStats now = typeVarSetStats();
    now.sets  -= since.sets;
    now.names -= since.names;
    return now;
  };
  using bytes = std::vector<unsigned char>;
  auto raw = [](bytes* bs, const void* p, size_t n) {
    const auto* b = reinterpret_cast<const unsigned char*>(p);
    bs->insert(bs->end(), b, b + n);
  };
  auto tag  = [&](bytes* bs, int id) { raw(bs, &id, sizeof(id)); };
  auto text = [&](bytes* bs, const std::string& s) { const size_t n = s.size(); raw(bs, &n, sizeof(n)); raw(bs, s.data(), n); };

  // v0 -> (v1 -> (v2 -> ... -> ())): every level has one more name than the
  // level inside it, so no two can share a set, and the names copied are the
  // square of the levels. A few levels of that are an ordinary polymorphic type
  auto chain = [&](const std::string& prefix, size_t n) {
    bytes bs;
    for (size_t i = 0; i < n; ++i) {
      tag(&bs, Func::type_case_id);
      tag(&bs, TVar::type_case_id); text(&bs, prefix + str::from(i));
    }
    tag(&bs, Prim::type_case_id); text(&bs, "unit"); bs.push_back(0);
    return bs;
  };
  TypeVarSetStats s0 = typeVarSetStats();
  const MonoTypePtr fn = decode(chain("chainfv", 40));
  EXPECT_EQ(tvarNames(fn).size(), size_t(40));
  EXPECT_EQ(built(s0).sets, size_t(39));
  EXPECT_EQ(built(s0).names, size_t((40 * 41) / 2 - 1));

  // many levels are refused, before more is built than the budget allows (each
  // name in each set is charged 64 bytes and its length)
  const std::string refusal = "bytes for the sets of type variable names";
  auto refused = [&](const bytes& bs) {
    std::string msg;
    try {
      decode(bs);
    } catch (const std::exception& ex) {
      msg = ex.what();
    }
    return msg.find(refusal) != std::string::npos;
  };
  s0 = typeVarSetStats();
  EXPECT_TRUE(refused(chain("longchainfv", 600)));
  EXPECT_TRUE(built(s0).names * 64 <= maxTypeVarSetBytes);

  // the budget is not in proportion to the description, so making the
  // description larger buys nothing
  bytes padded = chain("paddedchainfv", 600);
  padded.resize(padded.size() + (4 << 20), 0);
  s0 = typeVarSetStats();
  EXPECT_TRUE(refused(padded));
  EXPECT_TRUE(built(s0).names * 64 <= maxTypeVarSetBytes);

  // and a long name is charged at its length: 100 levels over a name of 100,000
  // characters copy that name at each level
  bytes longName;
  for (size_t i = 0; i < 100; ++i) {
    tag(&longName, Func::type_case_id);
    tag(&longName, TVar::type_case_id); text(&longName, "longnamefv" + str::from(i));
  }
  tag(&longName, TVar::type_case_id); text(&longName, std::string(100000, 'v'));
  s0 = typeVarSetStats();
  EXPECT_TRUE(refused(longName));
  EXPECT_TRUE(built(s0).sets <= maxTypeVarSetBytes / 100000);

  // a refusal leaves nothing behind for the next description (one that is new
  // to the type memo, so that its sets are built, and charged to a full budget:
  // 150 levels take most of one)
  s0 = typeVarSetStats();
  EXPECT_EQ(tvarNames(decode(chain("nextchainfv", 150))).size(), size_t(150));
  EXPECT_EQ(built(s0).sets, size_t(149));

}

TEST(TypeInf, ReductionBoundsTheTypeVariableSetsItBuilds) {
  // a type-level application is reduced by substituting into the function's
  // body, which builds the body's types again around the argument: 60 levels
  // that each add a name, around an argument of 2,000 names, are 60 sets of
  // 2,000 names and more. That is charged as decoding it would be, wherever the
  // reduction starts (here, from asking for the type's size)
  const std::string refusal = "bytes for the sets of type variable names";
  MonoTypes wideArgs;
  for (size_t i = 0; i < 2000; ++i) {
    wideArgs.push_back(tvar("reducedfv" + str::from(i)));
  }
  MonoTypePtr fbody = tvar("x");
  for (size_t i = 0; i < 60; ++i) {
    fbody = Func::make(tvar("reducedchainfv" + str::from(i)), fbody);
  }
  const MonoTypePtr app = tapp(TAbs::make(str::strings("x"), fbody), list(tapp(primty("x"), wideArgs)));
  const TypeVarSetStats s0 = typeVarSetStats();
  std::string rmsg;
  try {
    sizeOf(app);
  } catch (const std::exception& ex) {
    rmsg = ex.what();
  }
  EXPECT_TRUE(rmsg.find(refusal) != std::string::npos);
  EXPECT_TRUE((typeVarSetStats().names - s0.names) * 64 <= maxTypeVarSetBytes);

  // the same function applied to a type of few names reduces as ever
  const MonoTypePtr smallApp = tapp(TAbs::make(str::strings("x"), fbody), list(arrayty(tvar("reducedfv0"))));
  EXPECT_EQ(sizeOf(smallApp), 8U);

  // types made any other way are not charged
  MonoTypePtr byHand = primty("unit");
  for (size_t i = 0; i < 300; ++i) {
    byHand = Func::make(tvar("byhandfv" + str::from(i)), byHand);
  }
  EXPECT_EQ(tvarNames(byHand).size(), size_t(300));
}

TEST(TypeInf, DecodeRejectsDeeplyNestedDescriptions) {
  // A type description nests as deeply as its bytes say, and the decoder recurs
  // once per level. The bytes are untrusted (a file, or a peer on the RPC path),
  // and nothing in them bounds that nesting, so a description that is merely
  // deep -- not malformed, not diverging -- used to run the stack out inside
  // decode(). Here it is rejected instead.
  //
  // The nesting can be written out directly: an array type is its tag followed
  // by its element type, so a run of array tags is a run of nesting levels. The
  // run below is never terminated, which doesn't matter -- the bound is reached
  // long before the decoder would ask what the innermost element type is.
  auto arrayNest = [](size_t levels) {
    std::vector<unsigned char> bs;
    const int tag = Array::type_case_id;
    const auto* b = reinterpret_cast<const unsigned char*>(&tag);
    bs.reserve(levels * sizeof(tag));
    for (size_t i = 0; i < levels; ++i) {
      bs.insert(bs.end(), b, b + sizeof(tag));
    }
    return bs;
  };

  // one level past the bound is enough to be rejected, and the depths here are
  // written in terms of the bound so that they still say what they mean if it
  // is ever retuned
  std::string msg;
  try {
    decode(arrayNest(maxDecodeNesting + 1));
  } catch (const std::exception& ex) {
    msg = ex.what();
  }
  EXPECT_TRUE(msg.find("nests more than") != std::string::npos);

  // however deep it goes past that, the answer is the same rejection rather
  // than a deeper walk
  msg = "";
  try {
    decode(arrayNest(100 * maxDecodeNesting));
  } catch (const std::exception& ex) {
    msg = ex.what();
  }
  EXPECT_TRUE(msg.find("nests more than") != std::string::npos);

  // an expression description is bounded the same way, through the same guard:
  // this is the decoder the type decoder calls for a TExpr
  ExprPtr deep(new Unit(LexicalAnnotation::null()));
  for (size_t i = 0; i < maxDecodeNesting + 1; ++i) {
    deep = ExprPtr(new App(deep, list(ExprPtr(new Unit(LexicalAnnotation::null()))), LexicalAnnotation::null()));
  }
  std::vector<uint8_t> denc;
  encode(deep, &denc);

  std::string emsg;
  try {
    ExprPtr rt;
    decode(denc, &rt);
  } catch (const std::exception& ex) {
    emsg = ex.what();
  }
  EXPECT_TRUE(emsg.find("nests more than") != std::string::npos);

  // ordinary descriptions are nowhere near the bound and round-trip as before,
  // including nesting deep enough to be unusual but still sane
  MonoTypePtr ty = tuplety(list(primty("int"), arrayty(primty("char")), tvar("elephant")));
  std::vector<unsigned char> enc;
  encode(ty, &enc);
  EXPECT_TRUE(show(decode(enc)) == show(ty));

  // and the boundary itself is where it says it is: an array wrapped one level
  // short of the bound is a description of exactly maxDecodeNesting levels --
  // the deepest the decoder accepts -- and it round-trips
  MonoTypePtr nested = primty("int");
  for (size_t i = 0; i < maxDecodeNesting - 1; ++i) {
    nested = arrayty(nested);
  }
  std::vector<unsigned char> nenc;
  encode(nested, &nenc);
  EXPECT_TRUE(show(decode(nenc)) == show(nested));
}

// The nesting bound is only a defense if a description at the bound fits on
// the stack, and so it is the stack cost of each level that this checks. A
// quoted expression inside a type (TExpr) is decoded by the expression decoder,
// whose per-kind functions an optimizing build used to inline back into one
// recursing frame of 3.6KB under the OSS-Fuzz build, which ran ClusterFuzz's
// stack out short of the bound (OSS-Fuzz issue 569129860). Here a
// description as deep as the bound allows, nesting the node kinds that
// reproducer did, is decoded on a thread with a 2MB stack: room for two
// thousand levels of small frames, not of large ones. An unfixed build,
// sanitized and optimized as OSS-Fuzz builds it, overflows here rather than
// failing the test.
//
// AddressSanitizer pads every frame with redzones, so a sanitized build gets
// twice that. Unoptimized and sanitized, the decoder takes about 1KB a level;
// the regression this catches took 3.6KB a level under the OSS-Fuzz build.
#if defined(__SANITIZE_ADDRESS__)
#define HOBBES_TEST_ASAN 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define HOBBES_TEST_ASAN 1
#endif
#endif
#if defined(HOBBES_TEST_ASAN)
static const size_t decodeTestStackSize = 4 * 1024 * 1024;
#else
static const size_t decodeTestStackSize = 2 * 1024 * 1024;
#endif

TEST(TypeInf, DecodeAtTheNestingBoundFitsOnASmallStack) {
  auto la = LexicalAnnotation::null();
  ExprPtr deep(new Unit(la));
  // one level is taken by the TExpr type that carries the expression
  for (size_t i = 0; i + 2 < maxDecodeNesting; ++i) {
    switch (i % 3) {
    case 0:  deep = ExprPtr(new App(deep, list(ExprPtr(new Unit(la))), la)); break;
    case 1:  deep = ExprPtr(new AIndex(deep, ExprPtr(new Unit(la)), la)); break;
    default: deep = ExprPtr(new Proj(deep, "f", la)); break;
    }
  }
  std::vector<unsigned char> enc;
  encode(texpr(deep), &enc);
  releaseNesting(deep);

  struct Run {
    const std::vector<unsigned char>* enc;
    MonoTypePtr                       result;
    std::string                       error;
  } run{&enc, MonoTypePtr(), ""};

  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr, decodeTestStackSize);
  auto body = [](void* p) -> void* {
    auto* r = static_cast<Run*>(p);
    try {
      // the decoded type is handed back rather than dropped here, so that
      // releasing it -- which also recurses per level -- is not what is measured
      r->result = decode(*r->enc);
    } catch (const std::exception& ex) {
      r->error = ex.what();
    }
    return nullptr;
  };
  pthread_t t;
  EXPECT_EQ(pthread_create(&t, &attr, body, &run), 0);
  pthread_join(t, nullptr);
  pthread_attr_destroy(&attr);

  EXPECT_EQ(run.error, std::string());
  EXPECT_TRUE(embedsExpression(run.result));
}

// A type description can carry an expression (TExpr), and an encoded
// expression can be annotated with a type at every node. Type-level
// expressions are interned by their structure, which leaves those
// annotations out, so the type decoded here is the one that a program
// writing the same expression afterwards gets (a file reference carries the
// expression that yields its file, and loads from it are compiled from
// that). The types that a file or a peer annotated it with must not come
// along with it.
TEST(TypeInf, DecodedTypeLevelExpressionsCarryNoTypes) {
  auto la = LexicalAnnotation::null();

  // aVarInADescription.feed, typed as the description likes
  ExprPtr rec = var("aVarInADescription", la);
  rec->type(qualtype(Record::make(Record::Members{Record::Member("sizes", primty("long")), Record::Member("feed", primty("long"))})));
  ExprPtr prj(new Proj(rec, "feed", la));
  prj->type(qualtype(primty("long")));

  // [TExpr][length][expression], put together by hand so that the decoder is
  // the first to intern these expressions (texpr() here would be)
  auto quote = [](const ExprPtr& e) {
    std::vector<uint8_t> ebs;
    encode(e, &ebs);

    const int    tag = TExpr::type_case_id;
    const size_t len = ebs.size();
    std::vector<unsigned char> enc(sizeof(tag) + sizeof(len));
    memcpy(&enc[0], &tag, sizeof(tag));
    memcpy(&enc[sizeof(tag)], &len, sizeof(len));
    enc.insert(enc.end(), ebs.begin(), ebs.end());
    return enc;
  };

  // the encoder's own output for an annotated expression does carry the types
  // (or there is nothing here to leave behind)
  {
    std::vector<uint8_t> ebs;
    encode(prj, &ebs);
    ExprPtr rt;
    decode(ebs, &rt);
    EXPECT_TRUE(rt->type() != QualTypePtr());
  }

  MonoTypePtr  decoded = decode(quote(prj));
  const TExpr* te      = is<TExpr>(decoded);
  EXPECT_TRUE(te != nullptr);
  EXPECT_EQ(show(te->expr()), "aVarInADescription.feed");

  const Proj* dprj = is<Proj>(te->expr());
  EXPECT_TRUE(dprj != nullptr);
  EXPECT_TRUE(dprj->type() == QualTypePtr());
  EXPECT_TRUE(dprj->record()->type() == QualTypePtr());

  // and this is the expression that the next one to write it shares
  ExprPtr mine(new Proj(var("aVarInADescription", la), "feed", la));
  const TExpr* shared = is<TExpr>(texpr(mine));
  EXPECT_TRUE(shared != nullptr);
  EXPECT_TRUE(shared->expr().get() == te->expr().get());

  // A quote inside a type that the description's expression ascribes, or
  // that it annotates a node with, is decoded the same way. The description
  // is written by the encoder, which has to make those types to write them,
  // and making one interns its expression: so they are made, written, and
  // forgotten again (nothing holds them past this block), and the decoder is
  // the first to intern them after that.
  std::vector<unsigned char> around;
  {
    ExprPtr ascribedIn = var("aVarInAnAscribedType", la);
    ascribedIn->type(qualtype(primty("long")));
    ExprPtr annotatedIn = var("aVarInAnAnnotatedType", la);
    annotatedIn->type(qualtype(primty("long")));

    ExprPtr unit(new Unit(la));
    unit->type(qualtype(arrayty(texpr(annotatedIn))));
    ExprPtr ascribed = assume(unit, arrayty(texpr(ascribedIn)), la);
    ascribed->type(qualtype(primty("long")));

    around = quote(ascribed);
  }
  compactMTypeMemory();

  MonoTypePtr  aroundTy = decode(around);
  const TExpr* ate      = is<TExpr>(aroundTy);
  EXPECT_TRUE(ate != nullptr);
  const Assump* as = is<Assump>(ate->expr());
  EXPECT_TRUE(as != nullptr);
  EXPECT_TRUE(as->type() == QualTypePtr());
  EXPECT_TRUE(as->expr()->type() == QualTypePtr());

  // the type an assumption ascribes is part of the expression: it is kept and
  // printed, and the expression quoted in it has no types either
  EXPECT_EQ(show(ate->expr()), "()::[aVarInAnAscribedType]");
  const Array* asty = is<Array>(as->ty()->monoType());
  EXPECT_TRUE(asty != nullptr);
  const TExpr* inAscribed = is<TExpr>(asty->type());
  EXPECT_TRUE(inAscribed != nullptr);
  EXPECT_TRUE(inAscribed->expr()->type() == QualTypePtr());

  // the annotated type went with the annotation, but the expression quoted in
  // it was decoded on the way, and is the one that the next to write it gets
  ExprPtr mineToo = var("aVarInAnAnnotatedType", la);
  const TExpr* inAnnotated = is<TExpr>(texpr(mineToo));
  EXPECT_TRUE(inAnnotated != nullptr);
  EXPECT_TRUE(inAnnotated->expr().get() != mineToo.get());
  EXPECT_TRUE(inAnnotated->expr()->type() == QualTypePtr());
}

// [TExpr][length][expression]: a type description that quotes an expression,
// put together by hand so that decoding it is what first makes the type
static std::vector<unsigned char> describeQuoted(const ExprPtr& e) {
  std::vector<uint8_t> ebs;
  encode(e, &ebs);

  const int    tag = TExpr::type_case_id;
  const size_t len = ebs.size();
  std::vector<unsigned char> enc(sizeof(tag) + sizeof(len));
  memcpy(&enc[0], &tag, sizeof(tag));
  memcpy(&enc[sizeof(tag)], &len, sizeof(len));
  enc.insert(enc.end(), ebs.begin(), ebs.end());
  return enc;
}

// Two expressions in types are the same type if they are the same expression,
// and printing the same does not make them that. Each pair here prints alike
// and used to be one type, holding whichever expression was made into a type
// first -- which a type description read from a file or a peer could arrange
// to be its own.
TEST(TypeInf, TypeLevelExpressionsThatPrintAlikeAreDifferentTypes) {
  auto la = LexicalAnnotation::null();

  auto differ = [](const ExprPtr& a, const ExprPtr& b) {
    if (show(a) != show(b)) { return false; } // (or the pair shows nothing)
    MonoTypePtr ta = texpr(a);
    MonoTypePtr tb = texpr(b);
    const TExpr* ea = is<TExpr>(ta);
    const TExpr* eb = is<TExpr>(tb);
    return ta != tb && ea != nullptr && eb != nullptr &&
           ea->expr().get() != eb->expr().get() &&
           texpr(a) == ta && texpr(b) == tb &&     // (and each is found again
           texpr(ExprPtr(a->clone())) == ta;       //  by another like it)
  };

  // a variable with a dot in its name, and a field access
  EXPECT_TRUE(differ(var("idA.idB", la), ExprPtr(new Proj(var("idA", la), "idB", la))));

  // an int and a double, and doubles past the sixth significant digit
  EXPECT_TRUE(differ(ExprPtr(new Int(1, la)), ExprPtr(new Double(1.0, la))));
  EXPECT_TRUE(differ(ExprPtr(new Double(0.1234567, la)), ExprPtr(new Double(0.12345674, la))));
  EXPECT_TRUE(differ(
    fncall(var("idScale", la), list(ExprPtr(new Double(1000000.2, la))), la),
    fncall(var("idScale", la), list(ExprPtr(new Double(1000000.4, la))), la)
  ));

  // an ascribed type variable named like a primitive, and the primitive
  EXPECT_TRUE(differ(assume(var("idX", la), tvar("int"), la), assume(var("idX", la), primty("int"), la)));

  // ascribed opaque pointers to objects of different sizes
  EXPECT_TRUE(differ(
    assume(var("idP", la), OpaquePtr::make("idObject", 8,  true), la),
    assume(var("idP", la), OpaquePtr::make("idObject", 16, true), la)
  ));

  // and a constant is the same one if it is the same bits: there is one type
  // for a NaN however many times it is made, and zero is not negative zero
  const double nan = std::numeric_limits<double>::quiet_NaN();
  EXPECT_TRUE(texpr(ExprPtr(new Double(nan, la))) == texpr(ExprPtr(new Double(nan, la))));
  EXPECT_TRUE(texpr(ExprPtr(new Double(0.0, la))) != texpr(ExprPtr(new Double(-0.0, la))));

  // two that print alike do not unify either, and the failure says why
  // its two sides look the same
  {
    cc c;
    MonoTypeUnifier u(c.typeEnv());
    EXPECT_EXCEPTION(mgu(texpr(var("idA.idB", la)), texpr(ExprPtr(new Proj(var("idA", la), "idB", la))), &u));
    EXPECT_EXCEPTION_MSG(
      mgu(texpr(ExprPtr(new Int(1, la))), texpr(ExprPtr(new Double(1.0, la))), &u),
      std::exception,
      "Cannot unify types: 1 != 1 (different types that print alike)"
    );
  }
}

// The expression that a type holds is the type's own: a copy made with the
// type, without the types that inference annotates, whoever made the type
// first and whatever they do with their expression afterwards. A type is then
// the same thing to a program whether or not a description (or another
// program) made it earlier.
TEST(TypeInf, ATypeLevelExpressionIsTheTypesOwnCopy) {
  auto la = LexicalAnnotation::null();

  ExprPtr rec = var("ownCopyRec", la);
  ExprPtr prj(new Proj(rec, "feed", la));
  rec->type(qualtype(primty("long")));
  prj->type(qualtype(primty("long")));

  MonoTypePtr  t  = texpr(prj);
  const TExpr* te = is<TExpr>(t);
  EXPECT_TRUE(te != nullptr);
  EXPECT_TRUE(te->expr().get() != prj.get());
  EXPECT_TRUE(te->expr()->type() == QualTypePtr());
  const Proj* tprj = is<Proj>(te->expr());
  EXPECT_TRUE(tprj != nullptr);
  EXPECT_TRUE(tprj->record().get() != rec.get());
  EXPECT_TRUE(tprj->record()->type() == QualTypePtr());

  // changing the expression it was made from afterwards changes nothing
  // about the type
  is<Var>(rec)->value("ownCopyOther");
  EXPECT_EQ(show(t), "ownCopyRec.feed");
  EXPECT_TRUE(texpr(prj) != t);
  EXPECT_TRUE(texpr(ExprPtr(new Proj(var("ownCopyRec", la), "feed", la))) == t);

  // the type made from the type's own expression is that type, with the
  // types that it ascribes
  MonoTypePtr ascribing = texpr(assume(var("ownCopyX", la), arrayty(texpr(var("ownCopyY", la))), la));
  const TExpr* ae = is<TExpr>(ascribing);
  EXPECT_TRUE(ae != nullptr);
  EXPECT_TRUE(texpr(ae->expr()) == ascribing);
  EXPECT_TRUE(texpr(te->expr()) == t);

  // also when an ascribed type repeats a constraint, which the copy that the
  // type keeps leaves out: the type is found by the expression that it holds
  Constraints twice;
  twice.push_back(std::make_shared<Constraint>("OwnCopyK", list(primty("int"))));
  twice.push_back(std::make_shared<Constraint>("OwnCopyK", list(primty("int"))));
  ExprPtr constrained(new Assump(var("ownCopyQ", la), qualtype(twice, primty("int")), la));
  MonoTypePtr  cty = texpr(constrained);
  const TExpr* ce  = is<TExpr>(cty);
  EXPECT_TRUE(ce != nullptr);
  const Assump* cas = is<Assump>(ce->expr());
  EXPECT_TRUE(cas != nullptr);
  EXPECT_EQ(cas->ty()->constraints().size(), size_t(1));
  EXPECT_TRUE(texpr(ce->expr()) == cty);
  EXPECT_TRUE(texpr(constrained) == cty);
}

// A description decoded before a program first writes an expression does not
// decide what the program's expression is. Whether the description quotes
// something that only prints like it, or the very same expression annotated
// to its liking, the program's type holds what the program wrote and nothing
// else, and it is the same type in either order.
TEST(TypeInf, ADecodedExpressionDoesNotStandInForOneThatPrintsLikeIt) {
  auto la = LexicalAnnotation::null();

  // a variable named 'dsiMarket.feed', and 12.3456789 where the program has 12.3456701
  MonoTypePtr theirVar   = decode(describeQuoted(var("dsiMarket.feed", la)));
  MonoTypePtr theirConst = decode(describeQuoted(fncall(var("dsiScale", la), list(ExprPtr(new Double(12.3456789, la))), la)));
  EXPECT_EQ(show(theirVar),   "dsiMarket.feed");
  EXPECT_EQ(show(theirConst), "dsiScale(12.3457)");

  ExprPtr myPrj(new Proj(var("dsiMarket", la), "feed", la));
  ExprPtr myApp = fncall(var("dsiScale", la), list(ExprPtr(new Double(12.3456701, la))), la);
  MonoTypePtr myPrjTy = texpr(myPrj);
  MonoTypePtr myAppTy = texpr(myApp);
  EXPECT_EQ(show(myPrjTy), show(theirVar));
  EXPECT_EQ(show(myAppTy), show(theirConst));
  EXPECT_TRUE(myPrjTy != theirVar);
  EXPECT_TRUE(myAppTy != theirConst);

  // what the program's types hold is what the program wrote (this is what is
  // compiled for a file reference, and what is sent to a peer to evaluate)
  const Proj* p = is<Proj>(is<TExpr>(myPrjTy)->expr());
  EXPECT_TRUE(p != nullptr);
  EXPECT_TRUE(is<Var>(p->record()) != nullptr);
  const App* a = is<App>(is<TExpr>(myAppTy)->expr());
  EXPECT_TRUE(a != nullptr && a->args().size() == 1);
  const Double* d = is<Double>(a->args()[0]);
  EXPECT_TRUE(d != nullptr);
  EXPECT_TRUE(d->value() == 12.3456701);
  EXPECT_TRUE(*is<TExpr>(myAppTy)->expr() == *myApp);

  // the same expression is the same type, and survives a round trip as that
  // type -- annotated by the description or not
  ExprPtr annRec = var("dsiMarket", la);
  annRec->type(qualtype(primty("long")));
  ExprPtr annPrj(new Proj(annRec, "feed", la));
  annPrj->type(qualtype(primty("long")));
  EXPECT_TRUE(decode(describeQuoted(annPrj)) == myPrjTy);
  EXPECT_TRUE(is<TExpr>(myPrjTy)->expr()->type() == QualTypePtr());

  std::vector<unsigned char> enc;
  encode(myAppTy, &enc);
  EXPECT_TRUE(decode(enc) == myAppTy);

  // and in the other order: a description decoded after the program wrote
  // its expression does not become it either
  ExprPtr laterPrj(new Proj(var("dsiLater", la), "feed", la));
  MonoTypePtr laterTy = texpr(laterPrj);
  EXPECT_TRUE(decode(describeQuoted(var("dsiLater.feed", la))) != laterTy);
  EXPECT_TRUE(is<Proj>(is<TExpr>(laterTy)->expr()) != nullptr);
}

// TypeOf is as it was: the type of a quoted expression is inferred the first
// time that it is asked for and kept on the expression that the type holds,
// which is now the type's own copy (and is still shared by every compiler in
// the process: see doc/en/security.rst). These hold it to what it did before
// that copy existed.
TEST(TypeInf, TypeOfKeepsTheTypeItInfersOnTheTypesExpression) {
  auto la = LexicalAnnotation::null();

  // a closed type is inferred once: after the first use it is on the
  // expression, where the next use finds it
  {
    MonoTypePtr  q  = texpr(var("tofKeptV", la));
    const TExpr* qe = is<TExpr>(q);
    EXPECT_TRUE(qe != nullptr);
    EXPECT_TRUE(qe->expr()->type() == QualTypePtr());

    cc c;
    compile(&c, c.readModule(
      "tofKeptV = 42\n"
      "type TofKept = (TypeOf `tofKeptV` x) => x\n"
      "tofKept :: TofKept\n"
      "tofKept = 3\n"
    ));
    EXPECT_EQ(c.compileFn<int()>("tofKept")(), 3);
    EXPECT_TRUE(qe->expr()->type() != QualTypePtr());
    EXPECT_TRUE(*qe->expr()->type()->monoType() == *primty("int"));

    // (and the type is still found by the expression, typed or not -- this
    // one being a variable, with no type ascribed in it: see below)
    EXPECT_TRUE(texpr(var("tofKeptV", la)) == q);
    EXPECT_TRUE(texpr(qe->expr()) == q);
  }

  // an expression whose type is not closed does not satisfy the constraint
  for (const char* open : {"[]", "\\x.x"}) {
    cc c;
    std::string msg;
    try {
      c.compileFn<void()>(std::string("let x = (unsafeCast(()) :: (TypeOf `") + open + "` x) => x) in ()");
    } catch (std::exception& ex) {
      msg = ex.what();
    }
    EXPECT_TRUE(msg.find("Unsatisfiable predicate: TypeOf (quote ") != std::string::npos);
  }

  // What is kept is not only the type. The expression is typed in place, and
  // that substitutes into a type that it ascribes: 'tofAscV :: tofAscA' is
  // left as 'tofAscV :: int'. The type is still found by the expression as
  // it was written, but the expression that it holds is then another one,
  // of another type. (This is as it was when a type shared the expression
  // that it was made from, and is recorded as open: it is here so that a
  // change to it is noticed, not because it is wanted.)
  {
    MonoTypePtr  q  = texpr(assume(var("tofAscV", la), tvar("tofAscA"), la));
    const TExpr* qe = is<TExpr>(q);
    EXPECT_TRUE(qe != nullptr);
    EXPECT_EQ(show(q), "tofAscV::tofAscA");
    EXPECT_TRUE(texpr(qe->expr()) == q);

    cc c;
    compile(&c, c.readModule(
      "tofAscV = 42\n"
      "type TofAsc = (TypeOf `tofAscV :: tofAscA` x) => x\n"
      "tofAsc :: TofAsc\n"
      "tofAsc = 3\n"
    ));
    EXPECT_EQ(c.compileFn<int()>("tofAsc")(), 3);
    EXPECT_EQ(show(q), "tofAscV::int");
    EXPECT_TRUE(texpr(assume(var("tofAscV", la), tvar("tofAscA"), la)) == q);
    EXPECT_TRUE(texpr(qe->expr()) != q);
  }

  // a chain of signatures, each the type of the one before, compiles
  {
    std::string m = "tofChain0 = 7\n";
    for (size_t i = 1; i <= 40; ++i) {
      const std::string n = str::from(i);
      m += "tofChain" + n + " :: (TypeOf `tofChain" + str::from(i - 1) + "` x) => x\n";
      m += "tofChain" + n + " = " + n + "\n";
    }
    cc c;
    compile(&c, c.readModule(m));
    EXPECT_EQ(c.compileFn<int()>("tofChain40")(), 40);
  }
}

// A quoted expression can hold a type that holds a quoted expression, and so
// on, and each such level is copied out of the one around it and walked, with
// everything inside it, when it is decoded (the type is interned by the
// structure of its expression). Only the general nesting bound limited how
// deep the two alternate, at about a thousand levels, each costing as much as
// the whole description. How deeply they alternate has a much lower bound of
// its own, whichever way the type gets into the expression.
TEST(TypeInf, DecodeBoundsQuotedExpressionsNestedInTypes) {
  auto la = LexicalAnnotation::null();

  // `qnf(qnv::`qnf(qnv::...`qnv`)`)`, as the encoder writes it
  auto ascribed = [&la](size_t levels) {
    MonoTypePtr ty = texpr(var("qnv", la));
    for (size_t i = 1; i < levels; ++i) {
      ty = texpr(fncall(var("qnf", la), assume(var("qnv", la), ty, la), la));
    }
    return ty;
  };
  // The same nesting through the type annotated on a node. A type does not
  // keep the annotations of its expression, so the encoder does not write
  // this for any type there is; a description can say it all the same, and
  // this one is put together as the encoder would write a node with its
  // type: [the node][true][0 constraints][the type's description].
  auto annotated = [&la](size_t levels) {
    std::vector<unsigned char> desc = describeQuoted(var("qna", la));
    for (size_t i = 1; i < levels; ++i) {
      std::vector<uint8_t> node;
      encode(var("qna" + str::from(i), la), &node);
      node.pop_back(); // (the 'false' that says the node has no type)

      std::ostringstream ann;
      encode(true, ann);
      encode(static_cast<size_t>(0), ann);
      encode(desc, ann);
      const std::string annd = ann.str();
      node.insert(node.end(), annd.begin(), annd.end());

      const int    tag = TExpr::type_case_id;
      const size_t len = node.size();
      desc.assign(sizeof(tag) + sizeof(len), 0);
      memcpy(&desc[0], &tag, sizeof(tag));
      memcpy(&desc[sizeof(tag)], &len, sizeof(len));
      desc.insert(desc.end(), node.begin(), node.end());
    }
    return desc;
  };
  auto roundTrip = [](const MonoTypePtr& ty) {
    std::vector<unsigned char> enc;
    encode(ty, &enc);
    return decode(enc);
  };
  auto refusal = [](const std::function<void()>& f) {
    try {
      f();
    } catch (const std::exception& ex) {
      return std::string(ex.what());
    }
    return std::string();
  };
  const std::string refused = "nests quoted expressions more than " + str::from(maxDecodeQuoteNesting) + " levels deep";

  // a quote inside a quote is as deep as these ordinarily go, and everything
  // up to the bound still decodes, to the type that was written (types are
  // interned, so that is the same type and not just an equal one)
  EXPECT_EQ(maxDecodeQuoteNesting, 4U); // (the texts below are written out for this bound)
  EXPECT_EQ(show(roundTrip(ascribed(2))), "qnf(qnv::qnv)");
  EXPECT_EQ(show(roundTrip(ascribed(maxDecodeQuoteNesting))), "qnf(qnv::qnf(qnv::qnf(qnv::qnv)))");
  EXPECT_TRUE(roundTrip(ascribed(maxDecodeQuoteNesting)).get() == ascribed(maxDecodeQuoteNesting).get());
  EXPECT_EQ(decodeQuoteNestingDepth, 0U);

  // by way of annotations only the outermost name is printed, but the levels
  // inside it are in the description, each quoted in the type annotated on
  // the level around it, and are decoded and counted (or the same route one
  // level deeper would not be refused, below)
  {
    const std::vector<unsigned char> enc = annotated(maxDecodeQuoteNesting);
    const std::string text(enc.begin(), enc.end());
    EXPECT_TRUE(text.find("qna1") != std::string::npos);
    EXPECT_TRUE(text.find("qna2") != std::string::npos);
    EXPECT_TRUE(text.find("qna3") != std::string::npos);
    EXPECT_EQ(show(decode(enc)), "qna3");
  }
  EXPECT_EQ(decodeQuoteNestingDepth, 0U);

  // one level past it is refused, by either way into the expression ...
  EXPECT_TRUE(refusal([&]() { roundTrip(ascribed(maxDecodeQuoteNesting + 1)); }).find(refused) != std::string::npos);
  EXPECT_EQ(decodeQuoteNestingDepth, 0U);
  EXPECT_TRUE(refusal([&]() { decode(annotated(maxDecodeQuoteNesting + 1)); }).find(refused) != std::string::npos);
  EXPECT_EQ(decodeQuoteNestingDepth, 0U);

  // ... and whether the description is of a type or of an expression that
  // carries the type
  std::vector<uint8_t> eenc;
  encode(assume(var("qnv", la), ascribed(maxDecodeQuoteNesting + 1), la), &eenc);
  EXPECT_TRUE(refusal([&]() { ExprPtr rt; decode(eenc, &rt); }).find(refused) != std::string::npos);
  EXPECT_EQ(decodeQuoteNestingDepth, 0U);

  // quotes beside each other are not nested in each other: the count is of
  // depth, and a level is given back when its quote has been decoded
  MonoTypes beside;
  for (size_t i = 0; i < 3 * maxDecodeQuoteNesting; ++i) {
    beside.push_back(ascribed(maxDecodeQuoteNesting));
  }
  // (all that can go wrong here is a refusal)
  EXPECT_TRUE(roundTrip(tuplety(beside)).get() == tuplety(beside).get());

  // and a refusal leaves nothing counted for the next description
  EXPECT_EQ(show(roundTrip(ascribed(maxDecodeQuoteNesting))), "qnf(qnv::qnf(qnv::qnf(qnv::qnv)))");
}

// An assumption writes its type to the stream it is given, piece by piece as
// the type prints, as every other expression and type writes its parts. It
// used to print the type into a string of its own and copy that to the stream,
// and the type may quote an expression that has an assumption in it in turn:
// what was innermost was then copied once for every level around it, each
// time a quoted expression was printed. This counts what reaches the stream
// rather than timing anything: no piece of it may be longer than the longest
// name.
namespace {
class pieceSizes : public std::streambuf {
public:
  size_t      longest = 0;
  std::string text;
protected:
  std::streamsize xsputn(const char* s, std::streamsize n) override {
    this->longest = std::max(this->longest, static_cast<size_t>(n));
    this->text.append(s, static_cast<size_t>(n));
    return n;
  }
  int_type overflow(int_type c) override {
    if (!traits_type::eq_int_type(c, traits_type::eof())) {
      this->longest = std::max<size_t>(this->longest, 1);
      this->text.push_back(traits_type::to_char_type(c));
    }
    return traits_type::not_eof(c);
  }
};
}

TEST(TypeInf, AnAssumptionPrintsItsTypeInPlace) {
  auto la = LexicalAnnotation::null();

  // what is printed is what was printed before: the type as it stands, its
  // variables under their own names
  EXPECT_EQ(show(assume(var("x", la), primty("int"), la)), "x::int");
  EXPECT_EQ(show(assume(var("x", la), functy(list(tvar("zz")), arrayty(tvar("q"))), la)), "x::(zz) -> [q]");
  EXPECT_EQ(
    show(assume(var("x", la), qualtype(list(std::make_shared<Constraint>("Show", list(tvar("zz")))), tvar("zz")), la)),
    "x::Show zz => zz"
  );
  EXPECT_EQ(showAnnotated(assume(var("x", la), tvar("zz"), la)), "(x)::zz");

  // `v::(`v::(`v::(aLongNameInnermost)`)`)`
  const std::string name = "aLongNameInnermostOfTheseAssumptions";
  ExprPtr e = var(name, la);
  for (size_t i = 0; i < 3; ++i) {
    e = assume(var("v", la), tuplety(list(texpr(e), primty("int"))), la);
  }

  pieceSizes   pieces;
  std::ostream out(&pieces);
  e->show(out);
  EXPECT_EQ(pieces.text, show(e));
  EXPECT_TRUE(pieces.text.find(name) != std::string::npos);
  EXPECT_TRUE(pieces.longest <= name.size());

  pieceSizes   apieces;
  std::ostream aout(&apieces);
  e->showAnnotated(aout);
  EXPECT_EQ(apieces.text, showAnnotated(e));
  EXPECT_TRUE(apieces.longest <= name.size());
}

// Instance resolution recurses through instance generators, and the memos that
// stop a well-founded recursive instance from looping never see an instance
// whose context asks about a type larger than its head: every step asks about
// a new type. Resolving `Grow int` under the instance below asks about
// `Grow [int]`, then `Grow [[int]]`, and so on, and used to run for minutes and
// then crash on the stack. It is now rejected, in seconds, once the type asked
// about has outgrown the request by a fixed factor, with a message that names
// the instance.
TEST(TypeInf, NonTerminatingInstanceResolutionIsRejected) {
  cc lc;
  compile(&lc, lc.readModule(
    "class Grow a where\n"
    "  grow :: a -> a\n"
    "instance (Grow [a]) => Grow a where\n"
    "  grow x = x\n"
  ));

  const auto t0 = std::chrono::steady_clock::now();
  EXPECT_EXCEPTION_MSG(lc.compileFn<int()>("grow(1)"), std::exception, "instance resolution for Grow [");

  // a rejected resolution must not leave its "assumed satisfiable" memo
  // entries behind: answered from those, a repeat request skipped resolution
  // and hung where the first had been rejected in milliseconds. Now the memo
  // is settled as unsatisfiable, so repeats are rejected outright, and a type
  // not asked about before is resolved (and rejected) afresh
  EXPECT_EXCEPTION(lc.compileFn<int()>("grow(1)"));
  EXPECT_EXCEPTION(lc.compileFn<int()>("grow(2)"));
  EXPECT_EXCEPTION_MSG(lc.compileFn<double()>("grow(1.5)"), std::exception, "larger than its head");
  const auto elapsed = std::chrono::duration_cast<std::chrono::seconds>(std::chrono::steady_clock::now() - t0);
  EXPECT_TRUE(elapsed.count() < 60);

  // and the compiler is still usable afterwards
  EXPECT_EQ(lc.compileFn<int()>("1+2")(), 3);
}

// the bound is on the size of the type asked about, not on how many steps it
// took to get there, so an instance that doubles its type at each step is
// rejected after a handful of steps rather than after a fixed count of them
// (by which point the type would be astronomically large, and the compiler
// long since out of time and memory building it)
TEST(TypeInf, ExponentiallyGrowingInstanceResolutionIsRejected) {
  cc lc;
  compile(&lc, lc.readModule(
    "class Double a where\n"
    "  double :: a -> a\n"
    "instance (Double (a*a)) => Double a where\n"
    "  double x = x\n"
  ));

  const auto t0 = std::chrono::steady_clock::now();
  EXPECT_EXCEPTION_MSG(lc.compileFn<int()>("double(1)"), std::exception, "larger than its head");
  const auto elapsed = std::chrono::duration_cast<std::chrono::seconds>(std::chrono::steady_clock::now() - t0);
  EXPECT_TRUE(elapsed.count() < 10);
  EXPECT_EQ(lc.compileFn<int()>("1+2")(), 3);
}

// depth by itself is not the signature of divergence: the Prelude's record and
// tuple instances recurse once per field, so a wide record nests as many
// generators deep as it has fields, and a group of mutually recursive
// instances nests once per member while their dictionaries are bound. None of
// these steps asks about a type larger than the request, and they resolve as
// they always have (a fixed depth limit of 256 refused all three)
TEST(TypeInf, DeepButNotGrowingInstanceResolutionIsAllowed) {
  cc lc;

  std::ostringstream rec;
  rec << "{";
  for (size_t i = 0; i < 300; ++i) {
    rec << (i > 0 ? ", " : "") << "f" << i << "=" << i;
  }
  rec << "}";
  EXPECT_TRUE(lc.compileFn<bool()>(rec.str() + " == " + rec.str())());

  std::ostringstream tup;
  tup << "(";
  for (size_t i = 0; i < 300; ++i) {
    tup << (i > 0 ? ", " : "") << i;
  }
  tup << ")";
  EXPECT_TRUE(lc.compileFn<bool()>(tup.str() + " == " + tup.str())());

  std::ostringstream group;
  group << "class A a where\n  fa :: a -> int\n";
  for (size_t i = 0; i < 300; ++i) {
    group << "class B" << i << " a where\n  fb" << i << " :: a -> int\n";
  }
  group << "instance (";
  for (size_t i = 0; i < 300; ++i) {
    group << (i > 0 ? ", " : "") << "B" << i << " a";
  }
  group << ") => A a where\n  fa x = 300\n";
  for (size_t i = 0; i < 300; ++i) {
    group << "instance (A a) => B" << i << " a where\n  fb" << i << " x = 1\n";
  }
  compile(&lc, lc.readModule(group.str()));
  EXPECT_EQ(lc.compileFn<int()>("fa(1)")(), 300);
}

// a class memoizes the constraints it has found unsatisfiable, and nothing
// cleared that memo when an instance was added: once `Grow int` had been asked
// about and refused, defining `instance Grow int` afterwards changed nothing,
// and the constraint stayed unsatisfiable for the life of the compiler. That
// is how a REPL session goes -- ask, see the error, define the instance, ask
// again -- and it is where a resolution refused for depth (above) would have
// been stuck for good. Adding an instance now resets the class's memos.
TEST(TypeInf, InstancesDefinedAfterARefusalAreFound) {
  cc lc;
  compile(&lc, lc.readModule(
    "class Grow a where\n"
    "  grow :: a -> a\n"
    "instance Grow [a] where\n"
    "  grow x = x\n"
  ));
  EXPECT_EXCEPTION_MSG(lc.compileFn<int()>("grow(1)"), std::exception, "Grow int");

  compile(&lc, lc.readModule(
    "instance Grow int where\n"
    "  grow x = x + 1\n"
  ));
  EXPECT_EQ(lc.compileFn<int()>("grow(1)")(), 2);
}

// the instance that unblocks a refused constraint can belong to another class:
// (Base a) => Derived a is refused at int until Base int is defined, and it
// is Base's instance list that grows, not Derived's (Base has an instance
// already because a class with none is taken to be satisfiable anywhere)
TEST(TypeInf, InstancesOfAnotherClassDefinedAfterARefusalAreFound) {
  cc lc;
  compile(&lc, lc.readModule(
    "class Base a where\n"
    "  base :: a -> int\n"
    "instance Base double where\n"
    "  base x = 0\n"
    "class Derived a where\n"
    "  derived :: a -> int\n"
    "instance (Base a) => Derived a where\n"
    "  derived x = base(x) * 2\n"
  ));
  EXPECT_EXCEPTION_MSG(lc.compileFn<int()>("derived(3)"), std::exception, "Derived int");
  EXPECT_EXCEPTION_MSG(lc.compileFn<int()>("derived(3)"), std::exception, "Derived int"); // the refusal is memoized by now

  compile(&lc, lc.readModule(
    "instance Base int where\n"
    "  base x = x + 1\n"
  ));
  EXPECT_EQ(lc.compileFn<int()>("derived(3)")(), 8);
}

// A name that isn't an ordinary binding is looked for among the type
// predicates, and so is a new name, to decide that it is free. That search
// asked every type class in turn, and there is a class for each generic
// definition: reading a regex literal defines its matcher, generic in the
// array it runs on, so a text of N distinct regexes took time quadratic in N
// to read -- and each text read after it was slower as well, even where that
// one was rejected, since the classes stay. A class's members are found by
// name now, however many classes there are.
TEST(TypeInf, FindingANameDoesNotAskEveryClass) {
  struct CountedClass : public TClass {
    CountedClass(const std::string& name, const Members& ms, size_t* asked) : TClass(name, 1, ms, LexicalAnnotation::null()), asked(asked) { }
    PolyTypePtr lookup(const std::string& vn) const override {
      ++*this->asked;
      return TClass::lookup(vn);
    }
    size_t* asked;
  };

  TEnvPtr tenv = std::make_shared<TEnv>();
  size_t asked = 0;
  auto bindClass = [&](const std::string& cname, const std::string& member) {
    TClass::Members ms;
    ms[member] = functy(list(tgen(0)), primty("int"));
    tenv->bind(cname, UnqualifierPtr(new CountedClass(cname, ms, &asked)));
  };

  // binding a class checks that its members are free, which is not a question
  // for the classes bound before it (19,900 questions, where each was asked)
  const size_t classes = 200;
  for (size_t i = 0; i < classes; ++i) {
    bindClass("C" + str::from(i), "m" + str::from(i));
  }
  EXPECT_EQ(asked, size_t(0));

  // nor is a name that is bound nowhere
  EXPECT_FALSE(tenv->hasBinding("nosuch"));
  EXPECT_EQ(asked, size_t(0));

  // a member is found in its own class, and only that one is asked
  for (size_t i = 0; i < classes; i += 50) {
    asked = 0;
    QualTypePtr mty = tenv->lookup("m" + str::from(i))->instantiate();
    EXPECT_EQ(asked, size_t(1));
    EXPECT_EQ(mty->constraints().size(), size_t(1));
    EXPECT_EQ(mty->constraints()[0]->name(), "C" + str::from(i));
  }
  EXPECT_TRUE(tenv->boundVariables().count("m7") == 1);

  // a member's name is still taken, for a variable and for another class
  EXPECT_EXCEPTION_MSG(tenv->bind("m7", polytype(primty("int"))), std::exception, "Variable already defined: m7");
  EXPECT_EXCEPTION_MSG(bindClass("D", "m7"), std::exception, "Variable already defined: m7");

  // predicates that aren't classes are still asked, wherever they sort
  EXPECT_FALSE(tenv->hasBinding("unroll"));
  tenv->bind(FixIsoRecur::constraintName(), UnqualifierPtr(new FixIsoRecur()));
  asked = 0;
  EXPECT_TRUE(tenv->hasBinding("unroll"));
  EXPECT_EXCEPTION_MSG(bindClass("E", "unroll"), std::exception, "Variable already defined: unroll");
  EXPECT_EQ(asked, size_t(0));
  EXPECT_TRUE(tenv->boundVariables().count("unroll") == 1);

  // and in a compiler: each regex literal read leaves a class behind, also in
  // a text that is rejected, and names resolve as they did
  cc lc;
  const size_t before = lc.typeEnv()->unqualifiers().size();
  EXPECT_EXCEPTION(lc.readExpr("['aaa','aab','aac','aad','aae','aaf','aag','aah'] ))"));
  EXPECT_TRUE(lc.typeEnv()->unqualifiers().size() >= before + 8);
  EXPECT_TRUE(lc.compileFn<bool()>("\"aac\" matches 'aa[a-h]' and (case unroll(cons(1,nil())) of |0:_=0, 1:p=p.0|) == 1")());
}

// the limit is far from what ordinary code resolves through: a recursive
// instance whose context asks about a smaller type than its head bottoms out,
// and one that nests sixty levels deep resolves as it always has
TEST(TypeInf, WellFoundedRecursiveInstancesStillResolve) {
  cc lc;
  compile(&lc, lc.readModule(
    "class Peel a where\n"
    "  peel :: a -> int\n"
    "instance Peel int where\n"
    "  peel x = x\n"
    "instance (Peel a) => Peel [a] where\n"
    "  peel xs = peel(xs[0])\n"
  ));

  EXPECT_EQ(lc.compileFn<int()>("peel(7)")(), 7);
  EXPECT_EQ(lc.compileFn<int()>("peel([[[7]]])")(), 7);

  std::string nested = "7";
  for (size_t i = 0; i < 60; ++i) {
    nested = "[" + nested + "]";
  }
  EXPECT_EQ(lc.compileFn<int()>("peel(" + nested + ")")(), 7);
}

// a named type is a name and a representation, and a binary type description
// pairs any name with any representation: two statements of one hog session
// can each describe a 'blob', 40000 bytes long in one and 8 in the other. The
// map that a class keeps its instances in ordered named types by name alone,
// so the instance generated for the first 'blob' was the one found for the
// second, and the reader compiled for 40000 bytes was run on the 8-byte value.
TEST(TypeInf, InstancesOfANamedTypeAreKeptPerRepresentation) {
  auto blob = [](long n) { return primty("blob", FixedArray::make(primty("byte"), tlong(n))); };
  auto rec  = [&](long n) { return Record::make(list(Record::Member("x", blob(n)))); };

  type_map<int> m;
  m.insert(list(rec(40000)), 1);
  m.insert(list(primty("blob")), 2);
  EXPECT_TRUE(m.lookup(list(rec(40000))) != nullptr);
  EXPECT_TRUE(m.lookup(list(rec(8))) == nullptr);
  EXPECT_TRUE(m.lookup(list(blob(40000))) == nullptr);
  EXPECT_EQ(*m.lookup(list(primty("blob"))), 2);

  m.insert(list(rec(8)), 3);
  EXPECT_EQ(*m.lookup(list(rec(40000))), 1);
  EXPECT_EQ(*m.lookup(list(rec(8))), 3);

  // and through instance resolution, where the generated instance is code
  // that depends on the layout of the type it was generated for
  cc lc;
  compile(&lc, lc.readModule(
    "class Width a where\n"
    "  width :: a -> long\n"
    "instance Width [:t|n:] where\n"
    "  width x = salength(x)\n"
    "instance (Data d t, Width t) => Width d where\n"
    "  width x = width(unsafeCast(x)::t)\n"
    "instance (r={h*t}, Width h) => Width r where\n"
    "  width r = width(recordHeadValue(r))\n"
  ));

  std::vector<char> value(40000, 0);
  auto width = [&](const MonoTypePtr& ty) {
    using WidthFn = long (*)(const char*);
    return rcast<WidthFn>(lc.unsafeCompileFn(primty("long"), str::strings("x"), list(ty), lc.readExpr("width(x)")))(value.data());
  };
  EXPECT_EQ(width(rec(40000)), 40000L);
  EXPECT_EQ(width(rec(8)), 8L);
  EXPECT_EQ(width(blob(16)), 16L);
  EXPECT_EQ(width(blob(40000)), 40000L);
}

// The binary type descriptions a net REPL peer sends are decoded before the
// peer is trusted (Server::prepare reads them straight off the wire), so a
// length that cannot describe a value in memory has to be refused where it
// enters rather than left for whichever consumer computes a size from it
// first.
TEST(TypeInf, ADecodedFixedArrayLengthCannotBeNegative) {
  hobbes::bytes enc;
  hobbes::encode(hobbes::FixedArray::make(hobbes::primty("byte"), hobbes::tlong(-1)), &enc);
  EXPECT_EXCEPTION(hobbes::decode(enc));

  // a wildly large one is not refused here -- it may name a type that is
  // never laid out -- but it cannot be turned into a size
  hobbes::bytes big;
  hobbes::encode(hobbes::FixedArray::make(hobbes::primty("long"), hobbes::tlong(1L << 40)), &big);
  hobbes::MonoTypePtr bigty = hobbes::decode(big);
  EXPECT_EXCEPTION(hobbes::sizeOf(bigty));

  // and an ordinary one still round-trips
  hobbes::bytes ok;
  hobbes::MonoTypePtr t = hobbes::FixedArray::make(hobbes::primty("byte"), hobbes::tlong(4));
  hobbes::encode(t, &ok);
  EXPECT_TRUE(*hobbes::decode(ok) == *t);
}

// A std::vector is lifted to 'vector t s n', laid out as the bytes of the object
// itself: its pointers, which the Array instance for the type follows. A type
// description is decoded from a file or an untrusted peer (a hog producer's
// statement type, the result type an RPC server answers with) and arrives with
// bytes of their choosing, so it can't be allowed to lay one out.
TEST(TypeInf, ADecodedTypeCannotLayOutAStdVector) {
  auto decoded = [](const MonoTypePtr& ty) {
    bytes enc;
    encode(ty, &enc);
    return decode(enc);
  };
  auto bytesOf = [](const char* name) {
    return primty(name, tabs(str::strings("t", "s", "n"), FixedArray::make(primty("byte"), tvar("n"))));
  };
  MonoTypes longs = list(primty("long"), tlong(sizeof(long)), tlong(sizeof(std::vector<long>)));

  // exactly as it is lifted, and as boot/amapping.hob declares it
  MonoTypePtr lifted = lift<std::vector<long>*>::type(nulltdb);
  EXPECT_EQ(sizeOf(lifted), sizeof(std::vector<long>));
  EXPECT_EXCEPTION_MSG(decoded(lifted), std::runtime_error, "'vector'");
  EXPECT_EXCEPTION_MSG(decoded(tapp(bytesOf("vector"), longs)), std::runtime_error, "'vector'");

  // the name selects the Array instance whatever the representation is, and
  // wherever in a type it appears
  EXPECT_EXCEPTION(decoded(primty("vector", primty("long"))));
  EXPECT_EXCEPTION(decoded(arrayty(tuplety(list(primty("int"), lifted)))));
  EXPECT_EXCEPTION(decoded(primty("samples", lifted)));

  // named without a representation it is still decoded, but has no layout
  // for a value to be read through
  EXPECT_EXCEPTION(sizeOf(decoded(tapp(primty("vector"), longs))));

  // the same bytes under another name are just those bytes
  MonoTypePtr buffer = tapp(bytesOf("buffer"), longs);
  EXPECT_TRUE(*decoded(buffer) == *buffer);
  EXPECT_EQ(sizeOf(decoded(buffer)), sizeof(std::vector<long>));

  // two more prelude types are used by their name as the arrays the prelude
  // says they are ('Print bitvec', 'Array (darray a) a'), so a description
  // can't say that they are anything else, such as a number to be followed
  EXPECT_EXCEPTION_MSG(decoded(primty("bitvec", primty("long"))), std::runtime_error, "'bitvec'");
  EXPECT_EXCEPTION(decoded(primty("bitvec", arrayty(primty("long")))));
  EXPECT_EXCEPTION(decoded(tuplety(list(primty("bitvec", fileRefTy(primty("long")))))));
  MonoTypePtr bitvec = primty("bitvec", arrayty(primty("byte")));
  EXPECT_TRUE(*decoded(bitvec) == *bitvec);

  EXPECT_EXCEPTION_MSG(decoded(tapp(primty("darray", tabs(str::strings("x"), primty("long"))), list(primty("char")))), std::runtime_error, "'darray'");
  EXPECT_EXCEPTION(decoded(primty("darray", arrayty(primty("char")))));
  EXPECT_TRUE(*decoded(darrayty(primty("char"))) == *darrayty(primty("char")));
  MonoTypePtr preludeDArray = tapp(primty("darray", tabs(str::strings("a"), arrayty(tvar("a")))), list(primty("char")));
  EXPECT_TRUE(*decoded(preludeDArray) == *preludeDArray);
}

// Three prelude types have instances that cast a value to what one of the
// type's arguments says, whatever the representation in a description lays
// out: 'Array (darray a) a' casts to an array of 'a', 'UnpackEnum (penum t v)
// v' to a 't' and then to a 'v', and the 'cseq' instances to a file reference. A 'darray' laid
// out as bytes and applied to '[[char]]' compiled 'element(x, 0L)' at
// '[[char]]': bytes followed as pointers by whoever read the value. hog -z
// stored such a field as the bytes it is and wrote that type to the log file.
TEST(TypeInf, ADecodedTypeCannotDisagreeWithWhatAPreludeInstanceCastsTo) {
  auto decoded = [](const MonoTypePtr& ty) {
    bytes enc;
    encode(ty, &enc);
    return decode(enc);
  };
  MonoTypePtr strs = arrayty(arrayty(primty("char")));

  // darray: both forms that exist are still read, applied to their own element
  // type, alone or inside another type. The form that names its element type
  // (what darrayty used to write, and what files have in them) is read as the
  // prelude's form, an array of the argument's name, which is what darrayty
  // writes now
  auto oldForm = [](const MonoTypePtr& t) { return tapp(primty("darray", tabs(str::strings("x"), arrayty(t))), list(t)); };
  MonoTypePtr prelude = tapp(primty("darray", tabs(str::strings("a"), arrayty(tvar("a")))), list(strs));
  EXPECT_TRUE(*darrayty(strs) == *prelude);
  EXPECT_TRUE(*decoded(prelude) == *prelude);
  EXPECT_TRUE(*decoded(oldForm(strs)) == *prelude);
  EXPECT_TRUE(*decoded(fileRefTy(arrayty(oldForm(strs)))) == *fileRefTy(arrayty(prelude)));
  EXPECT_TRUE(*repType(decoded(oldForm(strs))) == *arrayty(strs));
  EXPECT_TRUE(*repType(decoded(prelude)) == *arrayty(strs));

  // the body and the argument can't disagree
  MonoTypePtr bytesFn = primty("darray", tabs(str::strings("x"), arrayty(primty("byte"))));
  EXPECT_EXCEPTION_MSG(decoded(tapp(bytesFn, list(strs))), std::runtime_error, "'darray'");
  EXPECT_EXCEPTION(decoded(Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("b", tapp(bytesFn, list(strs)))})));
  EXPECT_EXCEPTION(decoded(tapp(primty("darray", tabs(str::strings("x"), arrayty(arrayty(tvar("x"))))), list(primty("char")))));
  // (an element type may mention a variable with the function's own argument
  //  name, as the arrays in a recursive type over 'x' did when darrayty wrote
  //  this form: it is read as an array of the argument, which is what the
  //  instance casts it to. So may the argument mention one named as the
  //  prelude's function names its own)
  EXPECT_TRUE(*repType(decoded(oldForm(tuplety(list(tvar("a"), primty("int")))))) == *arrayty(tuplety(list(tvar("a"), primty("int")))));
  EXPECT_TRUE(*decoded(oldForm(arrayty(tvar("x")))) == *darrayty(arrayty(tvar("x"))));
  MonoTypePtr inRecX = Recursive::make("x", tuplety(list(primty("int"), oldForm(fileRefTy(tvar("x"))))));
  EXPECT_TRUE(*decoded(inRecX) == *Recursive::make("x", tuplety(list(primty("int"), darrayty(fileRefTy(tvar("x")))))));
  // (an array holds an opaque C++ type in one form, in place or not. Inside
  //  another type the two are different layouts)
  MonoTypePtr blob = OpaquePtr::make("Blob", 16, true);
  EXPECT_TRUE(*decoded(oldForm(blob)) == *darrayty(blob));
  EXPECT_EXCEPTION_MSG(decoded(tapp(primty("darray", tabs(str::strings("x"), arrayty(tuplety(list(OpaquePtr::make("Blob", 16, false)))))), list(tuplety(list(blob))))), std::runtime_error, "'darray'");
  // (nor is the old form read once something was substituted in its argument
  //  alone, which is how it came to disagree)
  EXPECT_EXCEPTION_MSG(decoded(instantiate(list(primty("long")), oldForm(tgen(0)))), std::runtime_error, "'darray'");
  // nor can it take another number of arguments
  EXPECT_EXCEPTION(decoded(tapp(primty("darray", tabs(str::strings("a"), arrayty(tvar("a")))), list(primty("char"), primty("char")))));
  EXPECT_EXCEPTION(decoded(tapp(primty("darray", tabs(str::strings("a", "b"), arrayty(tvar("a")))), list(primty("char"), primty("char")))));
  // and the form that names its element type is read only where it is applied
  // to that type: on its own, something else could apply it to another
  EXPECT_EXCEPTION_MSG(decoded(bytesFn), std::runtime_error, "'darray'");
  EXPECT_EXCEPTION_MSG(decoded(arrayty(bytesFn)), std::runtime_error, "'darray'");
  EXPECT_EXCEPTION_MSG(decoded(fileRefTy(bytesFn)), std::runtime_error, "'darray'");
  EXPECT_EXCEPTION_MSG(decoded(tapp(primty("other", tabs(str::strings("f"), tvar("f"))), list(bytesFn))), std::runtime_error, "'darray'");
  EXPECT_EXCEPTION_MSG(decoded(primty("holder", arrayty(bytesFn))), std::runtime_error, "'darray'");
  // (nor through another application, or as the head of an application's head)
  EXPECT_EXCEPTION_MSG(decoded(tapp(tapp(tabs(str::strings("z"), bytesFn), list(primty("int"))), list(strs))), std::runtime_error, "'darray'");
  EXPECT_EXCEPTION_MSG(decoded(tapp(tapp(bytesFn, list(strs)), list(primty("int")))), std::runtime_error, "'darray'");
  // on its own it is the prelude's function, whatever it calls its argument
  MonoTypePtr bare = primty("darray", tabs(str::strings("a"), arrayty(tvar("a"))));
  EXPECT_TRUE(*decoded(bare) == *bare);
  EXPECT_TRUE(*decoded(primty("darray", tabs(str::strings("q"), arrayty(tvar("q"))))) == *bare);
  EXPECT_TRUE(*decoded(tapp(primty("darray", tabs(str::strings("q"), arrayty(tvar("q")))), list(strs))) == *prelude);
  EXPECT_EXCEPTION(decoded(tapp(primty("darray", tabs(str::strings("a"), arrayty(tvar("a")))), MonoTypes())));

  // read as the prelude's form, its element type can't be left behind by what
  // happens to the argument afterwards: substitution, instantiation and
  // unification reach the argument of an application, but not the
  // representation of a named type
  MonoTypePtr ofVar = decoded(oldForm(tvar("v")));
  EXPECT_TRUE(*ofVar == *darrayty(tvar("v")));
  MonoTypeSubst vIsStrs;
  vIsStrs["v"] = strs;
  EXPECT_TRUE(*repType(substitute(vIsStrs, ofVar)) == *arrayty(strs));
  EXPECT_TRUE(*decoded(oldForm(tgen(0))) == *darrayty(tgen(0)));
  EXPECT_TRUE(*repType(instantiate(list(strs), decoded(oldForm(tgen(0))))) == *arrayty(strs));
  // (the unifier takes the head of an application as a part like any other,
  //  so a variable there comes to stand for the function and applies it again)
  {
    MonoTypeUnifier u(std::make_shared<TEnv>());
    mgu(tapp(tvar("darrayfn"), list(tvar("darrayarg"))), decoded(oldForm(primty("byte"))), &u);
    MonoTypePtr reapplied = u.substitute(tapp(tvar("darrayfn"), list(strs)));
    EXPECT_TRUE(*reapplied == *darrayty(strs));
    EXPECT_TRUE(*repType(reapplied) == *arrayty(strs));
  }
  // (and whatever is written in the element type, a type function too)
  MonoTypePtr hidden = tapp(tabs(str::strings("y"), tvar("q")), list(primty("int")));
  EXPECT_TRUE(*decoded(oldForm(hidden)) == *darrayty(hidden));
  EXPECT_TRUE(*decoded(oldForm(arrayty(hidden))) == *darrayty(arrayty(hidden)));
  // arrays inside a recursive type, and an array of a recursive or an
  // existential type
  MonoTypePtr inRec = Recursive::make("r", tuplety(list(primty("int"), oldForm(fileRefTy(tvar("r"))))));
  EXPECT_TRUE(*decoded(inRec) == *Recursive::make("r", tuplety(list(primty("int"), darrayty(fileRefTy(tvar("r")))))));
  MonoTypePtr lst = Recursive::make("r", sumtype(primty("unit"), tuplety(list(primty("int"), fileRefTy(tvar("r"))))));
  EXPECT_TRUE(*decoded(oldForm(lst)) == *darrayty(lst));
  MonoTypePtr ex = Exists::make("e", tuplety(list(tvar("e"), primty("int"))));
  EXPECT_TRUE(*decoded(oldForm(ex)) == *darrayty(ex));
  EXPECT_TRUE(*decoded(oldForm(oldForm(primty("char")))) == *darrayty(darrayty(primty("char"))));
  MonoTypePtr preludeOfVar = tapp(primty("darray", tabs(str::strings("a"), arrayty(tvar("a")))), list(tvar("v")));
  EXPECT_TRUE(*decoded(preludeOfVar) == *preludeOfVar);
  // (named without a representation it has no layout, as before)
  EXPECT_TRUE(*decoded(tapp(primty("darray"), list(strs))) == *tapp(primty("darray"), list(strs)));

  // penum: a type function to its first argument, applied to a number and to
  // the variant of constructors without payloads that it is the ID of, as
  // enums are lifted
  MonoTypePtr colors  = Variant::make(Variant::Members{Variant::Member("red", primty("unit"), 0), Variant::Member("blue", primty("unit"), 1)});
  MonoTypePtr penumFn = primty("penum", tabs(str::strings("r", "v"), tvar("r")));
  MonoTypePtr penum   = tapp(penumFn, list(primty("short"), colors));
  EXPECT_TRUE(*decoded(penum) == *penum);
  for (const char* number : {"bool", "char", "byte", "short", "int", "long"}) {
    MonoTypePtr e = tapp(penumFn, list(primty(number), colors));
    EXPECT_TRUE(*decoded(e) == *e);
    EXPECT_TRUE(*repType(decoded(e)) == *primty(number));
  }
  EXPECT_EXCEPTION_MSG(decoded(tapp(primty("penum", tabs(str::strings("r", "v"), primty("byte"))), list(primty("long"), colors))), std::runtime_error, "'penum'");
  EXPECT_EXCEPTION(decoded(tapp(primty("penum", tabs(str::strings("r", "v"), tvar("v"))), list(primty("int"), colors))));
  EXPECT_EXCEPTION(decoded(tapp(primty("penum", tabs(str::strings("r", "r"), tvar("r"))), list(primty("int"), colors))));
  EXPECT_EXCEPTION(decoded(tapp(primty("penum", tabs(str::strings("r"), tvar("r"))), list(primty("int")))));
  EXPECT_EXCEPTION(decoded(primty("penum", primty("int"))));
  // the value is cast to the second argument too, and shown by its IDs
  MonoTypePtr chars = arrayty(primty("char"));
  EXPECT_EXCEPTION_MSG(decoded(tapp(penumFn, list(primty("int"), Record::make(Record::Members{Record::Member("a", chars), Record::Member("b", chars)})))), std::runtime_error, "'penum'");
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(primty("int"), chars))));
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(primty("int"), Variant::make(Variant::Members{Variant::Member("red", primty("unit"), 0), Variant::Member("blue", chars, 1)})))));
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(primty("int"), Variant::make(Variant::Members{Variant::Member("red", primty("unit"), 0), Variant::Member("blue", primty("int"), 1)})))));
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(primty("int"), Variant::make(Variant::Members())))));
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(primty("int"), tvar("v")))));
  // and the number is one
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(primty("double"), colors))));
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(chars, colors))));
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(tvar("t"), colors))));
  EXPECT_EXCEPTION(decoded(tapp(penumFn, list(primty("int"), colors, colors))));
  // on its own, something else could apply it to anything
  EXPECT_EXCEPTION_MSG(decoded(penumFn), std::runtime_error, "'penum'");
  EXPECT_EXCEPTION_MSG(decoded(arrayty(penumFn)), std::runtime_error, "'penum'");

  // cseq: a type function of three arguments to a file reference
  MonoTypePtr cseqFn = primty("cseq", tabs(str::strings("T", "M", "S"), fileRefTy(tuplety(list(tvar("T"), tvar("M"))))));
  MonoTypePtr cseq   = tapp(cseqFn, list(primty("int"), primty("long"), tlong(100)));
  EXPECT_TRUE(*decoded(cseq) == *cseq);
  EXPECT_EXCEPTION_MSG(decoded(tapp(primty("cseq", tabs(str::strings("T", "M", "S"), primty("byte"))), list(primty("int"), primty("long"), tlong(100)))), std::runtime_error, "'cseq'");
  EXPECT_EXCEPTION(decoded(tapp(primty("cseq", tabs(str::strings("T", "M"), fileRefTy(tvar("T")))), list(primty("int"), primty("long")))));
  EXPECT_EXCEPTION(decoded(primty("cseq", fileRefTy(primty("int")))));
}

// A variant value carries its constructor's ID and nothing else of it, and the
// ID is what the payload is read back by. A description that gives one ID to
// two constructors with different payloads therefore describes values that are
// made as one and taken apart as the other: hog, which reads a statement's
// value by constructor position and stores it by ID, stored a 'long' sent by a
// producer as the '[char]' sharing its ID, and followed it as a pointer. The
// IDs come off the wire with the rest of the description, so this is refused
// where they are read, wherever in the description the variant sits.
TEST(TypeInf, ADecodedVariantCannotShareAnIDBetweenDifferentPayloads) {
  auto roundTrip = [](const MonoTypePtr& t) {
    hobbes::bytes enc;
    hobbes::encode(t, &enc);
    return hobbes::decode(enc);
  };

  MonoTypePtr ambiguous = Variant::make(Variant::Members{Variant::Member("a", arrayty(primty("char")), 5), Variant::Member("b", primty("long"), 5)});
  EXPECT_EXCEPTION_MSG(roundTrip(ambiguous), std::runtime_error, "Variant constructor ID");
  EXPECT_EXCEPTION(roundTrip(arrayty(ambiguous)));
  EXPECT_EXCEPTION(roundTrip(Record::make(Record::Members{Record::Member("x", ambiguous), Record::Member("y", primty("int"))})));
  EXPECT_EXCEPTION(roundTrip(primty("named", ambiguous)));

  // a constructor without a payload is no exception: its ID would still pick
  // out the payload of the one it shares with, whichever comes first
  EXPECT_EXCEPTION(roundTrip(Variant::make(Variant::Members{Variant::Member("a", arrayty(primty("char")), 5), Variant::Member("c", primty("unit"), 5)})));
  EXPECT_EXCEPTION(roundTrip(Variant::make(Variant::Members{Variant::Member("c", primty("unit"), 5), Variant::Member("a", arrayty(primty("char")), 5)})));
  EXPECT_EXCEPTION(roundTrip(Variant::make(Variant::Members{Variant::Member("c", primty("unit"), 5), Variant::Member("d", primty("unit"), 5), Variant::Member("a", arrayty(primty("char")), 5)})));

  // IDs need not be dense or ordered, only unambiguous
  MonoTypePtr sparse = Variant::make(Variant::Members{Variant::Member("a", arrayty(primty("char")), 9), Variant::Member("b", primty("long"), 5)});
  EXPECT_TRUE(*roundTrip(sparse) == *sparse);

  // and two names for one value still round-trip, as an enumeration with
  // aliases has them
  MonoTypePtr aliases = Variant::make(Variant::Members{Variant::Member("a", primty("unit"), 1), Variant::Member("b", primty("unit"), 1), Variant::Member("c", primty("unit"), 2)});
  EXPECT_TRUE(*roundTrip(aliases) == *aliases);
}

// A tuple's members and a sum's constructors are named .f0, .f1, ... in order,
// and the instances that walk one count on it: 'p=(h*t)' takes the head member
// by position and 'p.0' reaches it by name. A description decoded from a file
// or a peer names its members as it likes, and for '(.f1:a, .f0:b)' the two
// disagreed -- 'hog -s' read one member twice and the other never, and with
// '-z' called a handler that was never assigned -- so names out of order are
// refused where they are decoded.
TEST(TypeInf, ADecodedTupleOrSumNamesItsMembersInOrder) {
  auto encodedRecord = [](const str::seq& names) {
    Record::Members ms;
    for (const auto& name : names) {
      ms.push_back(Record::Member(name, primty("int")));
    }
    hobbes::bytes enc;
    hobbes::encode(Record::make(ms), &enc);
    return enc;
  };
  auto encodedVariant = [](const str::seq& names) {
    Variant::Members ms;
    for (const auto& name : names) {
      ms.push_back(Variant::Member(name, primty("int"), static_cast<unsigned int>(ms.size())));
    }
    hobbes::bytes enc;
    hobbes::encode(Variant::make(ms), &enc);
    return enc;
  };

  EXPECT_EXCEPTION(hobbes::decode(encodedRecord(str::strings(".f1", ".f0"))));
  EXPECT_EXCEPTION(hobbes::decode(encodedRecord(str::strings("a", ".f0"))));
  EXPECT_EXCEPTION(hobbes::decode(encodedRecord(str::strings(".f0", "a"))));
  EXPECT_EXCEPTION(hobbes::decode(encodedRecord(str::strings(".f0", ".f2"))));
  EXPECT_EXCEPTION(hobbes::decode(encodedVariant(str::strings(".f1", ".f0"))));
  EXPECT_EXCEPTION(hobbes::decode(encodedVariant(str::strings("a", ".f0"))));

  // a sum can label some of its constructors and leave the others positional
  // (as one lifted from a C++ variant does), as long as each positional
  // constructor is named for the position it is at
  for (const auto& names : {str::strings("x", ".f1"), str::strings(".f0", "x"), str::strings(".f0", "x", ".f2")}) {
    hobbes::bytes enc = encodedVariant(names);
    hobbes::bytes renc;
    hobbes::encode(hobbes::decode(enc), &renc);
    EXPECT_TRUE(enc == renc);
  }
  EXPECT_EXCEPTION(hobbes::decode(encodedVariant(str::strings("x", ".f0"))));
  EXPECT_EXCEPTION(hobbes::decode(encodedVariant(str::strings(".f0", "x", ".f1"))));

  // in a tuple a hidden member can't follow a visible one: its tail renumbers
  // every member after its head, and would make it visible again. In a sum it
  // is passed over like a labelled constructor, which leaves '.f1' at position 2
  EXPECT_EXCEPTION(hobbes::decode(encodedRecord(str::strings(".f0", ".p.x", ".f1"))));
  EXPECT_EXCEPTION(hobbes::decode(encodedVariant(str::strings(".f0", ".p.x", ".f1"))));

  // the tuples, sums and records made here still round-trip, and so do their
  // tails (which hide the head, and for a tuple renumber the rest) and variants
  // whose constructor names merely begin with ".f", as a parser's do
  MonoTypePtr tup = tuplety(list(primty("int"), primty("char"), primty("double")));
  MonoTypePtr sum = sumtype(primty("unit"), primty("int"));
  MonoTypePtr rec = Record::make(list(Record::Member("f0", primty("int")), Record::Member("a", primty("char"))));
  MonoTypePtr pv  = Variant::make(list(Variant::Member(".failure", primty("unit"), 0), Variant::Member(".success", primty("int"), 1)));

  for (const auto& t : list(tup, sum, rec, pv, is<Record>(tup)->tailType(), is<Variant>(sum)->tailType())) {
    hobbes::bytes enc;
    hobbes::encode(t, &enc);
    EXPECT_TRUE(*hobbes::decode(enc) == *t);
  }
}

// sizeOf uncurried a type-level application to find its head, then reduced only
// the innermost application: '(k char) long', with 'k = \x.\y.{a:y}', was sized as
// 'k char', an abstraction, which has no size, though the whole application
// reduces to '{a:long}'. And an application of an abstraction itself wasn't reduced
// at all. alignment() reduces the whole type, so either could have an alignment
// but no size.
TEST(TypeInf, SizeOfACurriedTypeApplication) {
  auto y  = tvar("y");
  auto k  = primty("k", tabs(str::strings("x"), tabs(str::strings("y"), Record::make(list(Record::Member("a", y))))));
  auto cl = tapp(tapp(k, list(primty("char"))), list(primty("long")));
  EXPECT_TRUE(*repType(cl) == *Record::make(list(Record::Member("a", primty("long")))));
  EXPECT_EQ(sizeOf(cl), 8U);
  EXPECT_EQ(alignment(cl), 8U);
  EXPECT_EQ(sizeOf(Record::make(list(Record::Member("f", primty("char")), Record::Member("g", cl)))), 16U);

  // the abstraction applied directly, rather than through a named type
  auto direct = tapp(tabs(str::strings("y"), Record::make(list(Record::Member("a", y)))), list(primty("long")));
  EXPECT_EQ(sizeOf(direct), 8U);
  EXPECT_EQ(alignment(direct), 8U);

  // the named type constructors are still sized by their head, whatever their arguments
  EXPECT_EQ(sizeOf(tapp(tapp(primty("->"), list(primty("int"))), list(primty("long")))), static_cast<unsigned int>(sizeof(void*)));

  // and so is a type function that reduces to a named type constructor applied to
  // only some of its arguments
  auto x  = tvar("x");
  auto pf = primty("pf", tabs(str::strings("x"), tapp(primty("->"), list(x))));
  EXPECT_EQ(sizeOf(tapp(tapp(pf, list(primty("int"))), list(primty("long")))), static_cast<unsigned int>(sizeof(void*)));
}

// '(\x.x x) w' reduces to 'w w', and with 'w = \x.[x x : n]' that is an array of
// 'w w' again: every reduction finishes, but the layout of the result holds the
// application it came from. Laying out such a type (as constructing a record
// that holds one inline does) has to be refused, not unfolded until the stack
// runs out. OSS-Fuzz issues 570955317 and 570957169 decode exactly this shape.
TEST(TypeInf, LayoutOfATypeThatUnfoldsWithoutEndIsRefused) {
  auto x     = tvar("x");
  auto omega = [&](const MonoTypePtr& w) { return tapp(tabs(str::strings("x"), tapp(x, list(x))), list(w)); };

  // \x.[x x : 1] -- the application is an array of itself
  auto selfArray = omega(tabs(str::strings("x"), FixedArray::make(tapp(x, list(x)), tlong(1))));
  EXPECT_EXCEPTION(alignment(selfArray));
  EXPECT_EXCEPTION(Record::make(list(Record::Member("f", selfArray))));
  EXPECT_EXCEPTION(sizeOf(Variant::make(list(Variant::Member("f", selfArray, 0)))));

  // the same through a named type function, whose size can be asked for directly
  auto w = primty("w", tabs(str::strings("x"), FixedArray::make(tapp(x, list(x)), tlong(1))));
  EXPECT_EXCEPTION(sizeOf(tapp(w, list(w))));

  // \x.{f:x x} -- the application is a record of itself
  auto selfRecord = omega(tabs(str::strings("x"), Record::make(list(Record::Member("f", tapp(x, list(x)))))));
  EXPECT_EXCEPTION(Record::make(list(Record::Member("f", selfRecord))));

  // \x y.{f:x x {g:y}} -- the application grows by a level with each unfolding,
  // so no type in it repeats
  auto y       = tvar("y");
  auto grow    = tabs(str::strings("x", "y"),
                      Record::make(list(Record::Member("f", tapp(x, list(x, Record::make(list(Record::Member("g", y)))))))));
  auto growing = tapp(grow, list(grow, primty("int")));
  EXPECT_EXCEPTION(Record::make(list(Record::Member("f", growing))));

  // \x.{f:(..((x x) int)..) int} -- reaching 'x x' at the head of a spine of
  // applications takes a reduction call per application, and those calls are
  // still live while the record 'x x' reduces to is laid out. Each unfolding is
  // well within the step budget of the reduction that starts it, so the
  // reductions nested across unfoldings have to be bounded together.
  auto spine = [](MonoTypePtr t, const MonoTypePtr& arg, size_t n) {
    for (size_t i = 0; i < n; ++i) {
      t = tapp(t, list(arg));
    }
    return t;
  };
  auto spineRecord = omega(tabs(str::strings("x"), Record::make(list(Record::Member("f", spine(tapp(x, list(x)), primty("int"), 900))))));
  EXPECT_EXCEPTION(Record::make(list(Record::Member("f", spineRecord))));

  // \x.[..[{f:x x}]..] -- the same for the substitution that builds the record
  // 'x x' reduces to, which is under way while that record is laid out
  auto buried = [](MonoTypePtr t, size_t n) {
    for (size_t i = 0; i < n; ++i) {
      t = arrayty(t);
    }
    return t;
  };
  auto buriedRecord = omega(tabs(str::strings("x"), buried(Record::make(list(Record::Member("f", tapp(x, list(x))))), 900)));
  EXPECT_EXCEPTION(Record::make(list(Record::Member("f", buriedRecord))));

  // and as an encoded type description, a record holding such a type is
  // rejected by the decoder rather than crashing it
  for (const auto& ty : list(selfArray, selfRecord, growing, spineRecord, buriedRecord)) {
    bytes enc;
    auto put = [&](const void* p, size_t n) {
      const auto* b = static_cast<const unsigned char*>(p);
      enc.insert(enc.end(), b, b + n);
    };
    const int          tcode  = Record::type_case_id;
    const size_t       nmems  = 1;
    const size_t       namesz = 1;
    const unsigned int offset = static_cast<unsigned int>(-1); // 'determine this offset'
    put(&tcode,  sizeof(tcode));
    put(&nmems,  sizeof(nmems));
    put(&namesz, sizeof(namesz));
    put("f", 1);
    put(&offset, sizeof(offset));
    encode(ty, &enc);
    EXPECT_EXCEPTION(decode(enc));
  }

  // a type-level application with a finite layout is laid out as before
  auto pair = primty("pair", tabs(str::strings("x", "y"), Record::make(list(Record::Member("a", x), Record::Member("b", y)))));
  EXPECT_EQ(sizeOf(Record::make(list(Record::Member("f", tapp(pair, list(primty("char"), primty("long"))))))), 16U);

  // and long spines of applications, and deep terms, still reduce
  auto idf = primty("idf", tabs(str::strings("x"), x));
  EXPECT_TRUE(*repType(tapp(spine(idf, idf, 300), list(primty("long")))) == *primty("long"));
  auto deep = buried(primty("long"), 1500);
  EXPECT_TRUE(*repType(tapp(idf, list(deep))) == *deep);
}

// A variant's size is memoized on the type, and types are interned for the life
// of the process, so a size must be remembered only once it has been worked out
// in full. Sizing a member can fail -- always, for a member with no size, or just
// this once, for a member reached past the layout nesting bound -- and the
// variant used to keep the largest member it had got to as its payload size. The
// next request for its size then succeeded with too small an answer: a 'hog -s'
// peer could have a variant measured that way by describing it inside two types
// that are refused, and the reader compiled for it afterwards copied a whole
// payload into an allocation of the tag alone.
TEST(TypeInf, VariantSizeIsNotMemoizedFromAFailedLayout) {
  // a variant with a member that can't be sized can't be sized, however often
  // it is asked
  const MonoTypePtr unsizable(FixedArray::make(primty("long"), tlong(1L << 40)));
  const MonoTypePtr never(
    Variant::make(list(Variant::Member("n", primty("int"), 0), Variant::Member("u", unsizable, 1))));
  EXPECT_EXCEPTION(sizeOf(never));
  EXPECT_EXCEPTION(sizeOf(never));

  // one whose members can be sized, first reached at the nesting bound so that
  // its own layout is allowed and its member's is refused. Its alignment is
  // taken beforehand, as laying out an enclosing record does, so that it is
  // sizing the member and not aligning it that meets the bound
  const MonoTypePtr sizable(
    Variant::make(list(Variant::Member("blob", arrayty(primty("byte"), 123457), 0), Variant::Member("n", primty("int"), 1))));
  EXPECT_EQ(alignment(sizable), 4U);

  MonoTypePtr nested = sizable;
  for (size_t i = 0; i < 199; ++i) {
    nested = FixedArray::make(nested, tlong(1));
  }
  EXPECT_EXCEPTION_MSG(sizeOf(nested), std::runtime_error, "Type layout nests");

  // asked for directly, it has the size of its tag and its largest member
  EXPECT_EQ(sizeOf(sizable), 123464U);

  // and so does what holds it, in allocation and in member offsets alike
  const MonoTypePtr rty(
    Record::make(list(Record::Member("a", sizable), Record::Member("b", primty("long")))));
  const Record* rec = is<Record>(rty);
  EXPECT_TRUE(rec != nullptr);
  EXPECT_EQ(rec->mmember("b")->offset, 123464);
  EXPECT_EQ(sizeOf(rty), 123472U);
}

// A reduction can finish within its step budget and still take unbounded time:
// each step substitutes into the term it has so far, and that term can double at
// every step while the type that holds it, whose parts are shared, stays small.
// OSS-Fuzz issue 574069291 decodes a record holding 'P (\x.x (P (\x.x (x y))))'
// with 'P = \x.x x', where every variable is named alike. Substitution used to go
// under the inner abstractions as well, which made the term double, and laying it
// out took minutes on a type of a few dozen nodes. It is now quick either way.
//
// Respecting binders does not bound the work by itself. Here a correctly scoped
// term passes on a type twice the size of the one it was handed at each step, in
// continuation-passing style:
//
//   dbl int (\a0. dbl a0 (\a1. dbl a1 (... (\an. an))))   where dbl = \x k. k (x -> x)
//
// which reaches a normal form in a few steps per level: a function type 2^n nodes
// in size, but of n distinct ones. The work of a reduction is bounded, and the
// type refused.
TEST(TypeInf, ReductionWhoseTermGrowsWithoutEndIsRefused) {
  auto x = tvar("x");
  auto P = primty("P", tabs(str::strings("x"), tapp(x, list(x))));
  auto inner = tabs(str::strings("x"), tapp(x, list(tapp(x, list(tvar("y"))))));
  auto outer = tabs(str::strings("x"), tapp(x, list(tapp(P, list(inner)))));
  auto t     = tapp(P, list(outer));

  auto t0 = std::chrono::steady_clock::now();
  try {
    Record::make(list(Record::Member("f", t)));
  } catch (std::exception& e) {
    // what it reduces to leaves 'y' applied, which has no layout -- but it must
    // get there by reducing, not by running out of budget
    EXPECT_TRUE(std::string(e.what()).find("Type-level reduction visits more than") == std::string::npos);
  }
  EXPECT_TRUE(std::chrono::steady_clock::now() - t0 < std::chrono::seconds(5));

  auto dbl = primty("dbl", tabs(str::strings("x", "k"), tapp(tvar("k"), list(functy(x, x)))));
  auto doublings = [&](size_t levels, const MonoTypePtr& base, const std::string& sfx) {
    auto a = [&](size_t i) { return "a" + str::from(i) + sfx; };
    MonoTypePtr k = tabs(str::strings(a(levels)), tvar(a(levels)));
    for (size_t i = levels; i > 0; --i) {
      k = tabs(str::strings(a(i - 1)), tapp(dbl, list(tvar(a(i - 1)), k)));
    }
    return tapp(dbl, list(base, k));
  };

  t0 = std::chrono::steady_clock::now();
  EXPECT_EXCEPTION(repType(doublings(64, primty("int"), "")));
  EXPECT_EXCEPTION(Record::make(list(Record::Member("f", doublings(64, primty("long"), "")))));
  EXPECT_TRUE(std::chrono::steady_clock::now() - t0 < std::chrono::seconds(5));

  // while a few levels of the same reduce, to a normal form of the expected size
  auto i2 = functy(primty("int"), primty("int"));
  auto i4 = functy(i2, i2);
  EXPECT_TRUE(*repType(doublings(2, primty("int"), "")) == *functy(i4, i4));

  // The budget covers all of the reductions that decoding one description makes.
  // Each field of this record reduces within it on its own, but a peer could send a
  // record with as many fields as it likes. It is encoded by hand: building the
  // record would reduce (and memoize) its fields, each of which reduces to a
  // function type, laid out as a pointer.
  auto recordOf = [](const MonoTypes& fields) {
    std::vector<unsigned char> out;
    auto put = [&](const void* p, size_t n) { out.insert(out.end(), static_cast<const unsigned char*>(p), static_cast<const unsigned char*>(p) + n); };
    int cid = Record::type_case_id;
    size_t n = fields.size();
    put(&cid, sizeof(cid));
    put(&n, sizeof(n));
    for (size_t i = 0; i < fields.size(); ++i) {
      std::string f = "f" + str::from(i);
      size_t fn = f.size();
      unsigned int offset = static_cast<unsigned int>(i * sizeof(void*));
      put(&fn, sizeof(fn));
      put(f.data(), f.size());
      put(&offset, sizeof(offset));
      std::vector<unsigned char> ty;
      encode(fields[i], &ty);
      out.insert(out.end(), ty.begin(), ty.end());
    }
    return out;
  };
  MonoTypes fields;
  for (size_t i = 0; i < 8; ++i) {
    fields.push_back(doublings(15, primty("int"), "_" + str::from(i)));
  }
  EXPECT_TRUE(decode(recordOf(list(fields[0]))) != MonoTypePtr());
  t0 = std::chrono::steady_clock::now();
  EXPECT_EXCEPTION(decode(recordOf(fields)));
  EXPECT_TRUE(std::chrono::steady_clock::now() - t0 < std::chrono::seconds(5));
}

// Substitution into the body of a type function stops at its binders: applying
// '\x.(x -> \x.x)' to int gives 'int -> \x.x', not 'int -> \x.int'.
TEST(TypeInf, TypeApplicationRespectsTheBindersOfTypeFunctions) {
  auto inner = tabs(str::strings("x"), tvar("x"));
  auto k = primty("k", tabs(str::strings("x"), functy(tvar("x"), inner)));
  EXPECT_TRUE(*repType(tapp(k, list(primty("int")))) == *functy(primty("int"), inner));

  // a binder only shadows its own name
  auto j = primty("j", tabs(str::strings("x"), functy(tvar("x"), tabs(str::strings("y"), functy(tvar("x"), tvar("y"))))));
  EXPECT_TRUE(*repType(tapp(j, list(primty("int")))) == *functy(primty("int"), tabs(str::strings("y"), functy(primty("int"), tvar("y")))));

  // a cyclic substitution is still cut off under a binder that shadows: '\a b.a'
  // applied to '\b.a' and int maps 'a' to a type mentioning 'a', which expands
  // once to '\b.a' and no further, rather than once more per shadowing binder
  auto f = primty("F", tabs(str::strings("a", "b"), tvar("a")));
  auto cyc = tabs(str::strings("b"), tvar("a"));
  EXPECT_TRUE(*repType(tapp(f, list(cyc, primty("int")))) == *cyc);
}

// Substituting the arguments of a type-level application for its parameters is
// transitive: an argument that names a parameter is itself substituted into. So
// in '(\x0 .. xn-1.x0) [..[x1]..] .. [..[xn]..]', where each argument leads to
// the next parameter, the substitution goes from one argument into the next and
// recurs as deep as all of them together, though the type nests no deeper than
// one of them. Only the deepest argument used to be counted against the nesting
// of the reduction, so 50 arguments of 1,900 arrays each (all that a decoder
// accepts) ran the stack out in hobbes::decode. The body and the deepest
// argument are counted as they were, each argument that is reached from inside
// another one is counted on top of them while it is substituted into, and the
// links of the chain that is walked to tell a cycle count as work.
TEST(TypeInf, ReductionWhoseArgumentsChainIsBounded) {
  // each argument is the next parameter, 'depth' arrays deep
  auto chain = [](size_t n, size_t depth, const std::string& sfx) {
    str::seq  params;
    MonoTypes args;
    for (size_t i = 0; i < n; ++i) {
      MonoTypePtr arg = tvar("x" + str::from(i + 1) + sfx);
      for (size_t d = 0; d < depth; ++d) {
        arg = arrayty(arg);
      }
      params.push_back("x" + str::from(i) + sfx);
      args.push_back(arg);
    }
    return tapp(tabs(params, tvar("x0" + sfx)), args);
  };

  // a short chain is followed to its end
  EXPECT_TRUE(*repType(chain(10, 0, "a")) == *tvar("x10a"));
  EXPECT_TRUE(*repTypeStep(chain(10, 0, "b")) == *tvar("x10b"));
  EXPECT_TRUE(*repType(chain(2, 1, "c")) == *MonoTypePtr(arrayty(arrayty(tvar("x2c")))));

  // Arguments that are counted as deep, and that lead to one another: each is
  // 'x(i+1) -> DEEP', with DEEP 1,400 arrays of int, so it counts 1,402 levels
  // while it is substituted into -- and the substitution is never in more than
  // one DEEP at a time (they are beside the way to the next argument, not on
  // it), so however many are counted, it recurs no deeper than about 1,410
  // levels: less than LayoutOfATypeThatUnfoldsWithoutEndIsRefused already
  // takes a substitution, here or if the count were wrong. The body and the
  // deepest argument are 1,403, and each argument reached from another one
  // 1,402 more: three arguments are 4,207 levels (4,208 through repType,
  // which counts a level for the reduction itself where repTypeStep does
  // not), within the bound of 5,000, and four are 5,609 (5,610).
  MonoTypePtr deepLeaf = primty("int");
  for (size_t d = 0; d < 1400; ++d) {
    deepLeaf = arrayty(deepLeaf);
  }
  auto besideDeep = [&deepLeaf](size_t n, const std::string& sfx) {
    str::seq  params;
    MonoTypes args;
    for (size_t i = 0; i < n; ++i) {
      params.push_back("x" + str::from(i) + sfx);
      args.push_back(functy(tvar("x" + str::from(i + 1) + sfx), deepLeaf));
    }
    return tapp(tabs(params, tvar("x0" + sfx)), args);
  };
  // closed, as a type has to be for a record to lay it out: '(\q x1 .. xn.chain) int'
  auto boundBesideDeep = [&besideDeep](size_t n, const std::string& sfx) {
    str::seq params = str::strings("q");
    for (size_t i = 0; i < n; ++i) {
      params.push_back("x" + str::from(i + 1) + sfx);
    }
    return tapp(tabs(params, besideDeep(n, sfx)), list(primty("int")));
  };
  EXPECT_TRUE(is<Func>(repType(besideDeep(3, "d"))) != nullptr);
  EXPECT_TRUE(is<Func>(repTypeStep(besideDeep(3, "e"))) != nullptr);

  const char* nests = "Type-level reduction nests more than";
  const MonoTypePtr deep4 = besideDeep(4, "f");
  EXPECT_EXCEPTION_MSG(repType(deep4), std::exception, nests);
  EXPECT_EXCEPTION_MSG(repTypeStep(deep4), std::exception, nests);
  const MonoTypePtr bound4 = boundBesideDeep(4, "g");
  EXPECT_EXCEPTION_MSG(Record::make(list(Record::Member("f", bound4))), std::exception, nests);

  // a chain of plain variables is walked from each of them to tell a cycle, so
  // it costs the square of its length in links: 1,000 are followed (500,000
  // links), and 3,000 refused (well short of the nesting bound)
  EXPECT_TRUE(*repType(chain(1000, 0, "h")) == *tvar("x1000h"));
  EXPECT_TRUE(reductionWorkStats().lastCharged > 500000);
  const MonoTypePtr long3000 = chain(3000, 0, "i");
  EXPECT_EXCEPTION_MSG(repType(long3000), std::exception, "Type-level reduction visits more than");
  EXPECT_EXCEPTION_MSG(repTypeStep(long3000), std::exception, "Type-level reduction visits more than");

  // An argument is measured before it is substituted, used or not, and that
  // counts as work: '(\a b.[a]) int BIG' cost the same whatever the size of
  // 'BIG', so that an ignored argument handed on to many applications was
  // measured for nothing at each of them. What counts is each look at a type,
  // from each type that holds it, since that is what measuring costs: counted
  // by distinct types, a record of 10,000 ints was 2.
  MonoTypePtr big = primty("long");
  for (size_t i = 0; i < 500; ++i) {
    big = Func::make(arrayty(primty("byte"), static_cast<long>(70000 + i)), big);
  }
  auto ignoring = [](const MonoTypePtr& b) {
    return tapp(tabs(str::strings("a", "b"), arrayty(tvar("a"))), list(primty("int"), b));
  };
  EXPECT_TRUE(*repType(ignoring(primty("char"))) == *MonoTypePtr(arrayty(primty("int"))));
  const size_t small = reductionWorkStats().lastCharged;
  EXPECT_TRUE(small < 20);
  EXPECT_TRUE(*repType(ignoring(big)) == *MonoTypePtr(arrayty(primty("int"))));
  // (at each of 500 levels a function type, its array, and the array's element
  // type and length; 'long' at the end takes the place of 'char')
  EXPECT_EQ(reductionWorkStats().lastCharged, small + 4 * 500);
  const MonoTypePtr wide = tuplety(MonoTypes(10000, primty("int")));
  EXPECT_TRUE(*repType(ignoring(wide)) == *MonoTypePtr(arrayty(primty("int"))));
  // (the record in place of 'char', and a look at 'int' for each member)
  EXPECT_EQ(reductionWorkStats().lastCharged, small + 10000);

  // arguments that lead to no parameter do not add up, however many there are
  str::seq params;
  for (size_t i = 0; i < 3000; ++i) {
    params.push_back("x" + str::from(i));
  }
  EXPECT_TRUE(*repType(tapp(tabs(params, arrayty(tvar("x0"))), MonoTypes(params.size(), primty("int")))) == *MonoTypePtr(arrayty(primty("int"))));
  EXPECT_TRUE(reductionWorkStats().lastCharged < 10000);
}

// A single step of reduction (repTypeStep, which resolving a Data constraint
// asks for) substituted with no budget at all. Where each argument names the
// next parameter twice, 'v0' becomes 'v1 -> v1', each 'v1' becomes 'v2 -> v2',
// and the substitution visits 2^n nodes for n arguments while the type it makes
// stays n nodes (its parts are shared): 40 arguments in a statement type kept
// 'hog -s' from opening a session for anyone. A step has the work budget that a
// whole reduction has.
TEST(TypeInf, ReductionStepWhoseTermDoublesIsRefused) {
  auto doubling = [](size_t n) {
    str::seq  vns;
    MonoTypes args;
    for (size_t i = 0; i <= n; ++i) {
      vns.push_back("v" + str::from(i));
    }
    for (size_t i = 1; i <= n; ++i) {
      args.push_back(functy(tvar(vns[i]), tvar(vns[i])));
    }
    args.push_back(primty("int"));
    return tapp(primty("dstep", tabs(vns, tvar(vns[0]))), args);
  };
  auto doubled = [](size_t n) {
    MonoTypePtr t = primty("int");
    for (size_t i = 0; i < n; ++i) {
      t = functy(t, t);
    }
    return t;
  };

  // for 14 arguments 2^15 variables are replaced, and from each of them the
  // chain of those being replaced is walked to tell a cycle, which counts too:
  // 491,579 in all. For 16 that is past the bound of 1,000,000
  EXPECT_TRUE(*repTypeStep(doubling(2)) == *doubled(2));
  EXPECT_TRUE(*repTypeStep(doubling(14)) == *doubled(14));
  EXPECT_TRUE(reductionWorkStats().lastCharged > (1U << 15) && reductionWorkStats().lastCharged < maxReductionWork);

  const MonoTypePtr d16 = doubling(16);
  EXPECT_EXCEPTION_MSG(repTypeStep(d16), std::exception, "Type-level reduction visits more than");
  // (it was refused for having spent the budget, and not for anything else)
  EXPECT_TRUE(reductionWorkStats().lastCharged > maxReductionWork - 100);

  // A step also builds the types it substitutes into, and with them their sets
  // of type variable names, which a whole reduction charges to a budget of
  // their own (ReductionBoundsTheTypeVariableSetsItBuilds). A step is charged
  // the same: 'p99 -> (.. -> p0)' with a variable of 205 characters for each
  // parameter needs a set at each level, of all the names inside it
  auto widening = [](size_t n) {
    str::seq    params;
    MonoTypes   args;
    MonoTypePtr body;
    for (size_t i = 0; i < n; ++i) {
      params.push_back("p" + str::from(i));
      args.push_back(tvar(std::string(200, 'V') + str::from(i)));
      body = body ? MonoTypePtr(Func::make(tvar(params.back()), body)) : MonoTypePtr(tvar(params.back()));
    }
    return tapp(primty("dwide", tabs(params, body)), args);
  };
  EXPECT_TRUE(is<Func>(repTypeStep(widening(10))) != nullptr);
  const MonoTypePtr w100 = widening(100);
  EXPECT_EXCEPTION_MSG(repTypeStep(w100), std::exception, "bytes for the sets of type variable names");
}

// The work of a reduction is not only the nodes its substitutions visit: a node
// is made again as it is visited, which copies the names in it (and hashes and
// compares them), and a name in a decoded type description is as long as the
// description says. With
//   let a = T in let b = p a .. a in let c = p b .. b in let d = p c .. c in let e = p d .. d in [e]
// ('let v = t in b' for '(\v.b) t') 'T' is visited about twice as often as the
// fourth power of the uses of each variable. With 25 uses that is within the
// budget, and with 'T' a primitive whose name is most of a 250KB description it
// was 199GB of names copied -- 46 seconds in which a net REPL answered nobody.
// The names copied count as work too (one for each 64 bytes). A type-level
// expression is walked at every visit to make its type again, and is charged
// for by the length of what it prints.
TEST(TypeInf, ReductionWorkCountsTheNamesCopied) {
  auto let = [](const std::string& v, const MonoTypePtr& t, const MonoTypePtr& b) {
    return tapp(tabs(str::strings(v), b), list(t));
  };
  // with 'uses' of each variable, the leaf is visited uses + uses^2 + uses^3 + 2*uses^4 times
  auto multiplied = [&let](size_t uses, const MonoTypePtr& leaf) {
    MonoTypePtr body = arrayty(tvar("e"));
    for (const char* vs : {"ed", "dc", "cb", "ba"}) {
      body = let(std::string(1, vs[0]), tapp(primty("p"), MonoTypes(uses, tvar(std::string(1, vs[1])))), body);
    }
    return let("a", leaf, body);
  };
  auto charged = [&multiplied](size_t uses, const MonoTypePtr& leaf) {
    EXPECT_TRUE(is<Array>(repType(multiplied(uses, leaf))) != nullptr);
    return reductionWorkStats().lastCharged;
  };
  auto la = LexicalAnnotation::null();

  // Each kind of type that carries a name, with a short name and with one of
  // 640 bytes, which counts 10 more each time it is copied (80 more, for the
  // text of an expression). The sizes are small -- 3 uses, so 201 visits of the
  // leaf and 128KB of names copied -- as what is checked is the count
  const size_t      leafVisits = 3 + 9 + 27 + 2 * 81;
  const std::string n(640, 'A');
  const std::vector<std::pair<MonoTypePtr, MonoTypePtr>> leaves = {
    {MonoTypePtr(Prim::make("B")),                                      MonoTypePtr(Prim::make(n))},
    {OpaquePtr::make("B", 8, false),                                    OpaquePtr::make(n, 8, false)},
    {tstring("B"),                                                      tstring(n)},
    {MonoTypePtr(tabs(str::strings("B"), primty("int"))),               MonoTypePtr(tabs(str::strings(n), primty("int")))},
    {Variant::make(list(Variant::Member("B", primty("unit"), 0))),      Variant::make(list(Variant::Member(n, primty("unit"), 0)))},
    {Record::make(list(Record::Member("B", primty("int")))),            Record::make(list(Record::Member(n, primty("int"))))},
    {Exists::make("B", primty("int")),                                  Exists::make(n, primty("int"))},
    {Recursive::make("B", primty("int")),                               Recursive::make(n, primty("int"))},
    {MonoTypePtr(tvar("B")),                                            MonoTypePtr(tvar(n))}
  };
  for (const auto& leaf : leaves) {
    const size_t shortName = charged(3, leaf.first);
    const size_t longName  = charged(3, leaf.second);
    EXPECT_TRUE(shortName >= leafVisits && shortName < 2000);
    EXPECT_EQ(longName, shortName + 10 * leafVisits);
  }
  const size_t shortExpr = charged(3, texpr(ExprPtr(new Var("B", la))));
  const size_t longExpr  = charged(3, texpr(ExprPtr(new Var(n, la))));
  EXPECT_EQ(longExpr, shortExpr + 80 * leafVisits);

  // and so a long name can be visited only as often as the budget has room for
  // it: 6 uses are 2,850 visits, within the budget 350 times over for a short
  // name, and past it for one of 25,600 bytes (400 more for each visit: 73MB
  // of names would have been copied)
  EXPECT_TRUE(charged(6, primty("B")) < 6000);
  const MonoTypePtr refused = multiplied(6, primty(std::string(25600, 'A').c_str()));
  EXPECT_EXCEPTION_MSG(repType(refused), std::exception, "Type-level reduction visits more than");
}

// A layout reduces the types it comes to one after another, and those reductions
// share one budget for their work (maxReductionWork): with a budget for each, a
// type function applied to two different types at each of k levels was 2^k
// budgets. These types are small and flat -- some hundreds of applications in a
// row, each of which measures an argument of 1,000 members -- so what they cost
// is the same with or without the bound, and what is checked is the count.
namespace {
MonoTypePtr layoutWideRecord() {
  Record::Members ms;
  for (size_t i = 0; i < 1000; ++i) {
    ms.push_back(Record::Member("f" + str::from(i), primty("int")));
  }
  return Record::make(ms);
}

// 'n' different applications of a type function to the wide record, which reduce
// to different types: of size 0 ('[wide:0] * [char:0]' ...) or not
MonoTypes layoutApps(const std::string& fn, bool sized, size_t n) {
  static const MonoTypePtr wide = layoutWideRecord();
  const MonoTypePtr len  = sized ? tlong(1) : tlong(0);
  const MonoTypePtr body = tuplety(list(FixedArray::make(tvar("x"), len), tvar("y")));
  const MonoTypePtr f    = primty(fn.c_str(), tabs(str::strings("x", "y"), body));

  MonoTypes r;
  for (size_t i = 0; i < n; ++i) {
    r.push_back(tapp(f, list(wide, FixedArray::make(FixedArray::make(primty("char"), tlong(static_cast<long>(i))), len))));
  }
  return r;
}

MonoTypePtr layoutVariant(const MonoTypes& tys) {
  Variant::Members ms;
  for (size_t i = 0; i < tys.size(); ++i) {
    ms.push_back(Variant::Member("c" + str::from(i), tys[i], static_cast<unsigned int>(i)));
  }
  return Variant::make(ms);
}

// 'k' arrays of one element around a type: a level of layout each
MonoTypePtr layoutNest(size_t k, MonoTypePtr t) {
  for (size_t i = 0; i < k; ++i) {
    t = FixedArray::make(t, tlong(1));
  }
  return t;
}

// what is thrown for a type that could not be sized, if anything is
enum class Unsized { No, HasNoSize, Other };
Unsized whyUnsized(const MonoTypePtr& t) {
  try {
    sizeOf(t);
    return Unsized::No;
  } catch (const type_has_no_size&) {
    return Unsized::HasNoSize;
  } catch (const std::runtime_error&) {
    return Unsized::Other;
  }
}
}

TEST(TypeInf, LayoutSharesOneReductionWorkBudget) {
  // one application, sized alone
  EXPECT_TRUE(sizeOf(layoutApps("LayoutOne", true, 1)[0]) > 0);
  const size_t one = reductionWorkStats().lastCharged;
  EXPECT_TRUE(one > 2000 && one < 3000);

  // 100 of them as the constructors of a variant: one layout, charged for all
  // of them (where each had a budget of its own, the last was charged 'one')
  const MonoTypePtr v100 = layoutVariant(layoutApps("LayoutHundred", true, 100));
  EXPECT_TRUE(sizeOf(v100) > 0);
  EXPECT_EQ(reductionWorkStats().lastCharged, 100 * one);

  // the same through each way into a layout
  EXPECT_TRUE(alignment(layoutVariant(layoutApps("LayoutAligned", true, 100))) > 0);
  EXPECT_EQ(reductionWorkStats().lastCharged, 100 * one);
  EXPECT_TRUE(is<Variant>(layoutVariant(layoutApps("LayoutPayload", true, 100)))->payloadSize() > 0);
  EXPECT_EQ(reductionWorkStats().lastCharged, 100 * one);
  EXPECT_TRUE(is<Variant>(layoutVariant(layoutApps("LayoutOffset", true, 100)))->payloadOffset() > 0);
  EXPECT_EQ(reductionWorkStats().lastCharged, 100 * one);
  EXPECT_TRUE(!isUnit(layoutVariant(layoutApps("LayoutIsUnit", true, 100))));
  EXPECT_EQ(reductionWorkStats().lastCharged, 100 * one);

  Record::Members ms;
  for (const auto& ty : layoutApps("LayoutRecord", true, 100)) {
    ms.push_back(Record::Member("f" + str::from(ms.size()), ty));
  }
  EXPECT_TRUE(is<Record>(Record::make(ms)) != nullptr);
  EXPECT_EQ(reductionWorkStats().lastCharged, 100 * one);

  // 600 are more than one budget, where each is 1/400th of one: refused
  EXPECT_TRUE(600 * one > maxReductionWork && 400 * one < maxReductionWork);
  const MonoTypePtr v600 = layoutVariant(layoutApps("LayoutSixHundred", true, 600));
  EXPECT_EXCEPTION_MSG(sizeOf(v600), std::runtime_error, "Type-level reduction visits more than");
  EXPECT_TRUE(reductionWorkStats().lastCharged > maxReductionWork - one && reductionWorkStats().lastCharged <= maxReductionWork);

  ms.clear();
  for (const auto& ty : layoutApps("LayoutRecordSixHundred", true, 600)) {
    ms.push_back(Record::Member("f" + str::from(ms.size()), ty));
  }
  EXPECT_EXCEPTION_MSG(Record::make(ms), std::runtime_error, "Type-level reduction visits more than");

  // The bound is on one layout, and not on the type. What a layout finished
  // before it ran out is remembered, so the next one starts further on: here
  // the second has only the applications left that the first could not afford.
  EXPECT_TRUE(sizeOf(v600) > 0);
  EXPECT_EQ(reductionWorkStats().lastCharged, 600 * one - (maxReductionWork - (maxReductionWork % one)));
}

// Whether a type is unit decides what the compiler leaves out, and it asks at
// more than one moment (see isUnit), so the answers for a type must agree. A
// type has no size for one of two kinds of reason. What it is: a type variable,
// a type function -- and then it is "not unit" whenever it is asked about. Or a
// bound that sizing it reached, which depends on what was sized before and on
// what the question was asked inside of: that is no answer, and the question
// throws.
TEST(TypeInf, TypesWithNoSizeAreNotUnitAndSayWhy) {
  const MonoTypes noSize = {
         tvar("a"),
         tgen(0),
         MonoTypePtr(tabs(str::strings("x"), tvar("x"))),
         primty("LayoutNoSuchPrimitive"),
         tapp(primty("wpipe"), list(primty("int"))),
         tapp(tvar("f"), list(primty("int"))),
         FixedArray::make(primty("int"), tvar("n")),
         FixedArray::make(tvar("a"), tlong(3)),
         Record::make(list(Record::Member("x", tvar("a")))),
         // (these two had sizes, 0 and 4, worked out from offsets that were not determined)
         tuplety(list(tvar("a"), primty("bool"))),
         tuplety(list(tvar("a"), primty("int"))),
         Variant::make(list(Variant::Member("x", tvar("a"), 0)))
  };
  for (const auto& ty : noSize) {
    EXPECT_TRUE(whyUnsized(ty) == Unsized::HasNoSize);
    EXPECT_TRUE(!isUnit(ty));
    EXPECT_TRUE(!isUnit(ty));
  }

  // a size that can't be represented is not that: the type is not "not unit
  // yet"
  const MonoTypePtr negative = FixedArray::make(primty("int"), tlong(-1));
  EXPECT_TRUE(whyUnsized(negative) == Unsized::Other);
  EXPECT_EXCEPTION(isUnit(negative));

  // nor is a type-level application with no normal form
  const MonoTypePtr selfApp = primty("LayoutSelfApp", tabs(str::strings("x"), tapp(tvar("x"), list(tvar("x")))));
  const MonoTypePtr omega   = tapp(selfApp, list(selfApp));
  EXPECT_TRUE(whyUnsized(omega) == Unsized::Other);
  EXPECT_EXCEPTION_MSG(isUnit(omega), std::runtime_error, "does not reduce");
}

// A type that is unit, and too much work to size in one layout. It was "not
// unit" when it could not be sized and unit once it could be (what the first
// attempt finished is remembered): a function whose type was made between the
// two had a parameter that its callers did not pass.
TEST(TypeInf, IsUnitNeverAnswersForATypeItCouldNotSizeWithinTheWorkBound) {
  const MonoTypePtr u = FixedArray::make(layoutVariant(layoutApps("LayoutUnitSixHundred", false, 600)), tlong(0));

  EXPECT_EXCEPTION_MSG(isUnit(u), std::runtime_error, "Type-level reduction visits more than");

  size_t answers = 0, notUnit = 0;
  for (size_t i = 0; i < 4; ++i) {
    try {
      if (!isUnit(u)) {
        ++notUnit;
      }
      ++answers;
    } catch (const std::runtime_error&) {
    }
  }
  EXPECT_EQ(notUnit, static_cast<size_t>(0));
  EXPECT_EQ(answers, static_cast<size_t>(4));
  EXPECT_EQ(sizeOf(u), static_cast<unsigned int>(0));
}

// The depth of a layout is bounded too, and a type's depth is counted from
// where the question is asked: a type met at the bottom of a layout 200 levels
// deep can't be sized there, and can be on its own. That did not make it "not
// unit" on main either, where the same exception was taken for the answer.
TEST(TypeInf, IsUnitNeverAnswersForATypeItCouldNotSizeWithinTheNestingBound) {
  EXPECT_TRUE(isUnit(primty("unit")));

  // 200 levels around a type that has not been sized: one level too many
  const MonoTypePtr leaf = primty("LayoutUnsizedUnit", primty("unit"));
  const MonoTypePtr deep = layoutNest(200, leaf);
  EXPECT_TRUE(whyUnsized(deep) == Unsized::Other);
  EXPECT_EXCEPTION_MSG(isUnit(deep), std::runtime_error, "Type layout nests more than");

  // the type at the bottom was not decided by that: it is unit, asked about on
  // its own, though it could not be sized where it was met
  EXPECT_TRUE(isUnit(leaf));

  // and now that its size is remembered the layout around it is within the
  // bound, and unit: the one answer that it has ever had
  EXPECT_TRUE(isUnit(deep));

  // A named type is a level deeper than what it stands for, so the name can
  // be past the bound where its representation is just within it. They were
  // "not unit" and unit, and the compiler asks about the representation of an
  // argument where it asks about the name for the parameter.
  const MonoTypePtr rep   = layoutNest(199, primty("LayoutUnsizedUnitUnderAName", primty("unit")));
  const MonoTypePtr named = primty("LayoutNamedNest", rep);
  EXPECT_EXCEPTION_MSG(isUnit(named), std::runtime_error, "Type layout nests more than");
  EXPECT_TRUE(isUnit(rep));
  EXPECT_TRUE(isUnit(named));
}

// A record leaves its members of size 0 out of its layout (alignedMembers), and
// the compiler leaves a member out of the code it makes by isUnit: for every
// member of a record that could be made, those agree. A member that can't be
// sized within a bound is a record that can't be made.
TEST(TypeInf, RecordLayoutAndIsUnitAgreeAboutEveryMember) {
  const MonoTypePtr rep   = layoutNest(199, primty("LayoutUnsizedUnitInARecord", primty("unit")));
  const MonoTypePtr named = primty("LayoutNamedNestInARecord", rep);
  const MonoTypePtr zero  = layoutApps("LayoutRecordZero", false, 1)[0];

  const Record::Members ms = list(
    Record::Member("a", primty("int")),
    Record::Member("u", named),
    Record::Member("z", zero),
    Record::Member("b", primty("int")),
    Record::Member("v", primty("unit"))
  );
  EXPECT_EXCEPTION_MSG(Record::make(ms), std::runtime_error, "Type layout nests more than");

  EXPECT_TRUE(isUnit(rep));
  const MonoTypePtr rty = Record::make(ms);
  const Record*     r   = is<Record>(rty);
  EXPECT_TRUE(r != nullptr);

  size_t kept = 0;
  for (const auto& m : r->members()) {
    EXPECT_EQ(isUnit(m.type), sizeOf(m.type) == 0);
    if (!isUnit(m.type)) {
      ++kept;
    }
  }
  EXPECT_EQ(kept, static_cast<size_t>(2));
  EXPECT_EQ(r->alignedMembers().size(), kept);
  for (const auto& am : r->alignedMembers()) {
    EXPECT_TRUE(!isUnit(am.type));
  }
  EXPECT_EQ(r->index("a"), static_cast<unsigned int>(0));
  EXPECT_EQ(r->index("b"), static_cast<unsigned int>(1));
  EXPECT_EQ(r->alignedIndex("b"), r->index("b"));
  EXPECT_EQ(sizeOf(rty), static_cast<unsigned int>(2 * sizeof(int)));
}

// A thread that leaves the library by longjmp (hi, interrupted) runs no
// destructors, so what the library keeps per thread about the work under way is
// left as it was: the budget of a scope whose frame is gone, depths never given
// back. abandonThreadWork puts that back, and says what it found.
//
// Nothing jumps in these tests, and no signal is sent. What is "abandoned" is
// either a scope that is made and never destroyed, or -- for the state that
// only the library's own scopes set -- the scopes that are live when the
// library calls back into the test, which are then left in the ordinary way
// (they give back no more than is still counted). Each runs on a thread of its
// own, so that the state of the thread that runs the tests is not what is
// tested, and reports back: a failed expectation throws, and an exception that
// leaves a thread ends the process.
namespace {

// (only what is set, so that a failure shows what was not expected)
std::string showWork(const AbandonedThreadWork& w) {
  std::ostringstream ss;
  if (w.reductionWork) { ss << " reductionWork"; }
  if (w.typeVarSets)   { ss << " typeVarSets"; }
  if (w.inferenceWork) { ss << " inferenceWork"; }
  if (w.parserSize)    { ss << " parserSize"; }
  if (w.exprDepths)    { ss << " exprDepths"; }
  if (w.exprReleases)  { ss << " exprReleases"; }
  const auto count = [&ss](const char* n, size_t c) { if (c != 0) { ss << " " << n << "=" << c; } };
  count("layoutNesting",                 w.layoutNesting);
  count("reductionNesting",              w.reductionNesting);
  count("translationNesting",            w.translationNesting);
  count("inferenceNesting",              w.inferenceNesting);
  count("decodeNesting",                 w.decodeNesting);
  count("decodeQuoteNesting",            w.decodeQuoteNesting);
  count("reflectDecodeNesting",          w.reflectDecodeNesting);
  count("instanceResolutionSteps",       w.instanceResolutionSteps);
  count("instanceResolutionGrowthSteps", w.instanceResolutionGrowthSteps);
  count("resolutionsInProgress",         w.resolutionsInProgress);
  count("questionsInProgress",           w.questionsInProgress);
  count("importDirectories",             w.importDirectories);
  return ss.str();
}

// run 'fn' on a thread of its own; what it throws is thrown again here
void onItsOwnThread(const std::function<void()>& fn) {
  std::string failed;
  std::thread t([&]() {
    try {
      fn();
    } catch (std::exception& ex) {
      failed = std::string("on its own thread: ") + ex.what();
    } catch (...) {
      failed = "on its own thread: threw something that is not an exception";
    }
  });
  t.join();
  if (!failed.empty()) {
    throw std::runtime_error(failed);
  }
}

// calls back when it is asked whether its constraint can be satisfied (which
// is as the call says), or to refine it
struct CallingUnqualifier : public Unqualifier {
  std::function<bool(const TEnvPtr&)> asked;
  explicit CallingUnqualifier(const std::function<bool(const TEnvPtr&)>& asked) : asked(asked) { }

  bool refine(const TEnvPtr& tenv, const ConstraintPtr&, MonoTypeUnifier*, Definitions*) override { this->asked(tenv); return false; }
  bool satisfied(const TEnvPtr&, const ConstraintPtr&, Definitions*) const override { return true; }
  bool satisfiable(const TEnvPtr& tenv, const ConstraintPtr&, Definitions*) const override { return this->asked(tenv); }
  void explain(const TEnvPtr&, const ConstraintPtr&, const ExprPtr&, Definitions*, annmsgs*) override { }
  ExprPtr unqualify(const TEnvPtr&, const ConstraintPtr&, const ExprPtr& e, Definitions*) const override { return e; }
  PolyTypePtr lookup(const std::string&) const override { return PolyTypePtr(); }
  SymSet bindings() const override { return SymSet(); }
  FunDeps dependencies(const ConstraintPtr&) const override { return FunDeps(); }
};

}

TEST(TypeInf, AbandonedThreadWorkIsForgotten) {
  size_t one = 0, nested = 0, after = 0;
  std::string was, wasAfter;

  onItsOwnThread([&]() {
    sizeOf(layoutApps("AbandonOne", true, 1)[0]);
    one = reductionWorkStats().lastCharged;

    // a scope that is never left: as far as the thread knows, everything
    // after it is nested in it, and spends its budget
    void* frame = ::operator new(sizeof(TypeReductionWork));
    new (frame) TypeReductionWork();

    sizeOf(layoutVariant(layoutApps("AbandonNested", true, 3)));
    nested = reductionWorkStats().lastCharged; // (no budget finished: still what it was)

    was      = showWork(abandonThreadWork());
    wasAfter = showWork(abandonThreadWork());

    sizeOf(layoutVariant(layoutApps("AbandonAfter", true, 2)));
    after = reductionWorkStats().lastCharged;

    ::operator delete(frame); // (not destroyed: its frame "is gone")
  });

  EXPECT_TRUE(one > 0);
  EXPECT_EQ(nested, one);
  EXPECT_EQ(after, 2 * one);
  EXPECT_EQ(was, " reductionWork typeVarSets");
  EXPECT_EQ(wasAfter, "");
}

// the budgets and depths whose scopes a program can open itself: each is found
// set, is put back, and is not counted below zero when its scope is left
TEST(TypeInf, AbandonThreadWorkPutsBackEachBudgetAndDepth) {
  std::vector<std::string> was;

  onItsOwnThread([&]() {
    const auto abandon = [&was]() {
      was.push_back(showWork(abandonThreadWork()));
      was.push_back(showWork(abandonThreadWork())); // (put back: nothing the second time)
    };

    { TypeReductionWork work; abandon(); }
    { ParserSizeScope size; abandon(); }
    { NestingDepthScope depths; abandon(); }
    { decodeNesting a, b, c; abandon(); }
    { decodeQuoteNesting a, b; abandon(); }
    { ty::reflectDecodeGuard a; abandon(); }
    abandon(); // (every scope above has been left since its depth was put back)

    // and what was put back is the thread's again: a scope opened now is the
    // outermost, and holds a budget of its own
    {
      TypeReductionWork work;
      sizeOf(layoutApps("AbandonEach", true, 1)[0]);
    }
    was.push_back(reductionWorkStats().lastCharged > 0 ? "charged" : "not charged");
  });

  EXPECT_EQ(
    str::cdelim(was, "|"),
    " reductionWork typeVarSets||"
    " parserSize||"
    " exprDepths||"
    " decodeNesting=3||"
    " decodeQuoteNesting=2||"
    " reflectDecodeNesting=1||"
    "||"
    "charged"
  );
}

// released expressions are drained by the outermost destructor on the thread,
// and one that is reached from inside the drain leaves its children on the
// list. A drain that was abandoned was "under way" for good, and nothing
// released on that thread afterwards was ever destroyed.
TEST(TypeInf, AbandonThreadWorkLetsReleasedExpressionsDrainAgain) {
  std::vector<std::string> log;

  onItsOwnThread([&]() {
    const auto la = LexicalAnnotation::null();

    // 'inner' is released from inside the release of 'outer', which is inside a drain
    const auto releaseInner = [&log](Expr* e) { log.push_back("inner released"); delete e; };
    const auto releaseOuter = [&](Expr* e) {
      log.push_back("drain:" + showWork(abandonThreadWork()));
      log.push_back("again:" + showWork(abandonThreadWork()));
      {
        ExprPtr inner(new Var("inner", la), releaseInner);
        ExprPtr holdsInner(new App(inner, Exprs(), la));
        inner.reset();
      } // (holdsInner is destroyed here: is its child released now, or left on the list?)
      log.push_back("outer released");
      delete e;
    };

    ExprPtr outer(new Var("outer", la), releaseOuter);
    ExprPtr holdsOuter(new App(outer, Exprs(), la));
    outer.reset();
    holdsOuter.reset();
    log.push_back("after:" + showWork(abandonThreadWork()));
  });

  const std::vector<std::string> expected = {
    "drain: exprReleases", "again:", "inner released", "outer released", "after:"
  };
  EXPECT_EQ(log.size(), expected.size());
  for (size_t i = 0; i < std::min(log.size(), expected.size()); ++i) {
    EXPECT_EQ(log[i], expected[i]);
  }
}

// An inference holds the budget for the constraints it refines while it asks
// each constraint's unqualifier to refine it.
TEST(TypeInf, AbandonThreadWorkPutsBackTheInferenceBudget) {
  std::vector<std::string> was;

  onItsOwnThread([&]() {
    cc c;
    c.typeEnv()->bind("AbandonRefine", UnqualifierPtr(new CallingUnqualifier([&was](const TEnvPtr&) {
      if (was.empty()) {
        was.push_back(showWork(abandonThreadWork()));
        was.push_back(showWork(abandonThreadWork()));
      }
      return true;
    })));
    c.typeEnv()->bind("abandonRefined", polytype(qualtype(list(std::make_shared<Constraint>("AbandonRefine", list(primty("int")))), primty("int"))));

    Definitions ds;
    validateType(c.typeEnv(), var("abandonRefined", LexicalAnnotation::null()), &ds);
    was.push_back(showWork(abandonThreadWork())); // (the inference has been left since)
  });

  const std::vector<std::string> expected = { " inferenceWork", "", "" };
  EXPECT_EQ(was.size(), expected.size());
  for (size_t i = 0; i < std::min(was.size(), expected.size()); ++i) {
    EXPECT_EQ(was[i], expected[i]);
  }
}

// A class that is asked whether a type has an instance remembers the type as
// "assumed satisfiable" while it finds out, and an instance generator counts a
// step while it is asked. Abandoned there, the class would answer the next
// request for that type from what it had assumed. So the classes forget what
// they remember: asked again, from inside the first request, the class works
// the answer out again (and asks the constraint in the instance's context a
// second time) where it would have answered from its memo.
TEST(TypeInf, AbandonThreadWorkHasClassesForgetWhatTheyAssumed) {
  std::vector<std::string> was;
  size_t asked = 0;
  bool   first = false, again = false;

  onItsOwnThread([&]() {
    cc c;
    const ConstraintPtr request = std::make_shared<Constraint>("AbandonC", list(arrayty(primty("int"))));

    c.typeEnv()->bind("AbandonCtx", UnqualifierPtr(new CallingUnqualifier([&](const TEnvPtr& tenv) {
      if (++asked == 1) {
        was.push_back(showWork(abandonThreadWork()));
        was.push_back(showWork(abandonThreadWork()));

        Definitions ds;
        again = satisfiable(tenv, request, &ds);
      }
      return true;
    })));
    compile(&c, c.readModule(
      "class AbandonC a where\n"
      "  abandonC :: a -> int\n"
      "instance (AbandonCtx a) => AbandonC [a] where\n"
      "  abandonC _ = 1\n"
    ));
    asked = 0;
    was.clear();

    Definitions ds;
    first = satisfiable(c.typeEnv(), request, &ds);
    was.push_back(showWork(abandonThreadWork())); // (the steps have been left since)
  });

  // (the constraint in the context is asked about twice for each time the
  // instance generator is: to refine it, and whether it can be satisfied)
  EXPECT_TRUE(first);
  EXPECT_TRUE(again);
  EXPECT_EQ(asked, static_cast<size_t>(4));
  const std::vector<std::string> expected = { " instanceResolutionSteps=1 resolutionsInProgress=2", "", "" };
  EXPECT_EQ(was.size(), expected.size());
  for (size_t i = 0; i < std::min(was.size(), expected.size()); ++i) {
    EXPECT_EQ(was[i], expected[i]);
  }
}

// An instance generator whose context asks about a larger type than its head
// counts a step that "grew", against a bound on how many may. The count is put
// back with the steps, and the steps that are then left count no lower than
// zero.
TEST(TypeInf, AbandonThreadWorkPutsBackInstanceStepsThatGrew) {
  std::vector<std::string> was;

  onItsOwnThread([&]() {
    cc c;
    size_t asked = 0;
    c.typeEnv()->bind("AbandonGrowCtx", UnqualifierPtr(new CallingUnqualifier([&](const TEnvPtr&) {
      // asked twice for each step (to refine, and whether it can be satisfied):
      // for 'AbandonGrow int', then for the 'AbandonGrow [int]' in its context,
      // which is where the resolution is stopped
      if (++asked == 3) {
        was.push_back(showWork(abandonThreadWork()));
        was.push_back(showWork(abandonThreadWork()));
      }
      return asked < 3;
    })));
    compile(&c, c.readModule(
      "class AbandonGrow a where\n"
      "  abandonGrow :: a -> int\n"
      "instance (AbandonGrowCtx a, AbandonGrow [a]) => AbandonGrow a where\n"
      "  abandonGrow _ = 1\n"
    ));
    asked = 0;
    was.clear();

    Definitions ds;
    was.push_back(satisfiable(c.typeEnv(), std::make_shared<Constraint>("AbandonGrow", list(primty("int"))), &ds) ? "satisfiable" : "not satisfiable");
    was.push_back(showWork(abandonThreadWork())); // (the steps have been left since)
  });

  EXPECT_EQ(
    str::cdelim(was, "|"),
    " instanceResolutionSteps=2 instanceResolutionGrowthSteps=1 resolutionsInProgress=4||not satisfiable|"
  );
}

// A binder that binds a name being substituted for hides it in its body. The
// substitution used to carry on there with a copy of itself less that name, a
// copy for every such binder, and the copies for binders nested in one another
// were all live at once: a type function of 10,601 arguments around 1,990 nested
// binders of them (a 261KB description, and about 2,000 visits) took 19 million
// map entries and 1.7GB. The names bound are kept in one set instead.
//
// What this test can see of that is a proxy. Making a substitution visitor
// counts as work for each entry of its substitution, and exactly one visitor is
// made for an application now, so the charge asserted here would grow by an
// entry per parameter per binder if a visitor were made at each binder again.
// A copy made some other way, without a visitor, would not show here.
TEST(TypeInf, SubstitutionUnderShadowingBindersDoesNotCopyTheSubstitution) {
  const size_t nparams = 300;
  using Binder = std::function<MonoTypePtr(const std::string&, const MonoTypePtr&)>;
  const std::vector<std::pair<std::string, Binder>> binders = {
    {"e", [](const std::string& n, const MonoTypePtr& b) { return Exists::make(n, b); }},
    {"r", [](const std::string& n, const MonoTypePtr& b) { return Recursive::make(n, b); }},
    {"f", [](const std::string& n, const MonoTypePtr& b) { return MonoTypePtr(tabs(str::strings(n), b)); }}
  };
  for (const auto& binder : binders) {
    // (\v0 .. v299 z.z -> B v299. .. B v0.[z]) int .. int long
    auto nested = [&](const MonoTypePtr& inner) {
      MonoTypePtr t = inner;
      for (size_t i = 0; i < nparams; ++i) {
        t = binder.second("v" + str::from(i) + binder.first, t);
      }
      return t;
    };
    str::seq  params;
    MonoTypes args;
    for (size_t i = 0; i < nparams; ++i) {
      params.push_back("v" + str::from(i) + binder.first);
      args.push_back(primty("int"));
    }
    params.push_back("z");
    args.push_back(primty("long"));

    // (beside a use of 'z', as a type function alone is taken to have no variables)
    const MonoTypePtr app = tapp(tabs(params, functy(tvar("z"), nested(arrayty(tvar("z"))))), args);
    EXPECT_TRUE(*repType(app) == *functy(primty("long"), nested(arrayty(primty("long")))));

    // 301 entries, a look at each of the 301 arguments and at the 300 binders
    // to measure them, and a visit for each binder and what is around and in
    // them (1,233 in all, and 1,533 where the binders are type functions,
    // which count one more for each name they bind): a copy for each binder
    // would have been 45,000 entries more
    EXPECT_TRUE(reductionWorkStats().lastCharged >= 2 * nparams);
    EXPECT_TRUE(reductionWorkStats().lastCharged < 6 * nparams);
  }

  // and a binder hides what it always did: its own name, in its body, also in
  // what replaces another variable there -- and nothing outside of it
  auto x = tvar("x");
  auto y = tvar("y");
  auto i = primty("int");
  auto l = primty("long");
  auto ap = [](const MonoTypePtr& body, const MonoTypes& args) { return tapp(tabs(str::strings("x", "y"), body), args); };

  EXPECT_TRUE(*repType(ap(tuplety(list(x, Exists::make("x", tuplety(list(x, y))), x)), list(i, l)))
              == *tuplety(list(i, Exists::make("x", tuplety(list(x, l))), i)));
  EXPECT_TRUE(*repType(ap(tuplety(list(x, Recursive::make("x", tuplety(list(x, y))), x)), list(i, l)))
              == *tuplety(list(i, Recursive::make("x", tuplety(list(x, l))), i)));

  // the argument for 'y' names 'x', which is replaced where 'y' stands outside
  // of the binder and left alone (and so bound) where it stands inside
  EXPECT_TRUE(*repType(ap(functy(y, Exists::make("x", y)), list(i, arrayty(x))))
              == *functy(arrayty(i), Exists::make("x", arrayty(x))));

  // a name bound twice stays bound when the inner binder is left
  EXPECT_TRUE(*repType(ap(functy(y, Exists::make("x", tuplety(list(Exists::make("x", x), x)))), list(i, l)))
              == *functy(l, Exists::make("x", tuplety(list(Exists::make("x", x), x)))));
}

// Type inference refines each node's constraints as it types the node, and those
// are all the unresolved constraints of the nodes under it. In a chain of
// 'x.f0*y.g0 ~ x.f1*y.g1 ~ ...' none is resolved until the whole expression is
// unqualified, so every link refines all of those before it again and the work
// grows with the square of the chain: OSS-Fuzz issue 579182043 is 18KB of a chain
// like it that ran past the fuzzer's 60s. The constraints refined are counted,
// and a chain that refines too many is refused rather than typed.
TEST(TypeInf, InferenceWhoseConstraintsAccumulateIsBounded) {
  auto chain = [](size_t n) {
    std::ostringstream ss;
    ss << "\\x y.x.f0*y.g0";
    for (size_t i = 1; i < n; ++i) {
      ss << " ~ x.f" << i << "*y.g" << i;
    }
    return ss.str();
  };

  hobbes::cc lc;
  // a short chain fails for the reason it always did
  EXPECT_EXCEPTION_MSG(lc.unsweetenExpression(lc.readExpr(chain(10))), std::exception, "Constraint not satisfiable");
  // a long one runs out of inference work first
  EXPECT_EXCEPTION_MSG(lc.unsweetenExpression(lc.readExpr(chain(900))), std::exception, "Type inference refines more than");

  // and the compiler is as good as it was afterwards: nothing that the abandoned inference was
  // in the middle of deciding is remembered as decided
  EXPECT_TRUE(!lc.compileFn<bool()>("\"a\" === \"b\"")());
  EXPECT_EQ(lc.compileFn<short()>("match [(\"zz\",1S)].zz with | |1=x| -> x | _ -> 0S")(), 1);
  EXPECT_EXCEPTION_MSG(lc.unsweetenExpression(lc.readExpr(chain(10))), std::exception, "Constraint not satisfiable");
}

// An instance that a generator makes is entered in its class and then its members are type
// checked. If that check fails the instance must leave the class again: left there, it answers
// the next use of the class at that type, and the use is rewritten to members that never got
// their types (here, an int read as an array).
TEST(TypeInf, InstanceWhoseMembersFailToTypeCheckIsWithdrawn) {
  hobbes::cc lc;
  compile(&lc, lc.readModule(
    "class WdK a where\n"
    "  wdk :: a\n"
    "instance WdK int where\n"
    "  wdk = 7\n"
    "instance WdK [a] where\n"
    "  wdk = 42\n"
  ));
  EXPECT_EQ(lc.compileFn<int()>("wdk :: int")(), 7);

  // the same failure each time, not a failure and then an accepted expression
  for (size_t i = 0; i < 3; ++i) {
    EXPECT_EXCEPTION_MSG(lc.compileFn<void()>("let _ = wdk :: [int] in ()"), std::exception, "Cannot unify types");
    EXPECT_EXCEPTION_MSG(lc.compileFn<long()>("length(wdk :: [int])"), std::exception, "Cannot unify types");
  }

  // (and the rest of the class is as it was)
  EXPECT_EQ(lc.compileFn<int()>("wdk :: int")(), 7);
}

// The inference budget is shared with the inferences nested in one, and with it running out
// there the error passes through code that takes a failure for an answer. Two places where it
// used to be taken for one:
//  * an instance being made while an expression is inferred (a class with a functional
//    dependency makes its instances then): the instance stayed in the class with its members
//    typed halfway, and the next use of it crashed;
//  * an instance being made after the expression is inferred, where its generator "did not
//    apply" and a more general instance was quietly used in its place.
TEST(TypeInf, InferenceBudgetSpentMakingAnInstanceIsNotAnAnswer) {
  // (as in the test above: about a second of inference at 500, out of work at 900)
  auto sums = [](size_t n) {
    std::ostringstream ss;
    ss << "(\\x.(\\a b c d.a)(";
    for (size_t k = 0; k < 2; ++k) {
      ss << "x";
      for (size_t i = 1; i < n; ++i) {
        ss << "+x";
      }
      ss << ", ";
    }
    ss << "x, x))(1L)";
    return ss.str();
  };

  {
    hobbes::cc lc;
    compile(&lc, lc.readModule(
      "class WbF a b | a -> b where\n"
      "  wbfv :: a -> b\n"
      "instance WbF int long where\n"
      "  wbfv x = 1L\n"
      "instance WbF [a] long where\n"
      "  wbfv = let n = " + sums(900) + " in \\x.n\n"
    ));
    for (size_t i = 0; i < 2; ++i) {
      EXPECT_EXCEPTION_MSG(lc.compileFn<long()>("wbfv([1])"), std::exception, "Type inference refines more than");
    }
    EXPECT_EQ(lc.compileFn<long()>("wbfv(1)")(), 1L);
    EXPECT_TRUE(!lc.compileFn<bool()>("\"a\" === \"b\"")());
  }

  {
    hobbes::cc lc;
    compile(&lc, lc.readModule(
      "class WbInner a where\n"
      "  wbinner :: long\n"
      "instance WbInner [a] where\n"
      "  wbinner = " + sums(900) + "\n"
      "class WbOuter a where\n"
      "  wbouter :: a -> int\n"
      "instance (WbInner [a]) => WbOuter [a] where\n"
      "  wbouter x = 1\n"
      "instance WbOuter a where\n"
      "  wbouter x = 2\n"
    ));
    EXPECT_EXCEPTION_MSG(lc.compileFn<int()>("wbouter([1])"), std::exception, "Type inference refines more than");
    EXPECT_EQ(lc.compileFn<int()>("wbouter(1)")(), 2);
  }

  // an instance of another class, made and finished while the members of one that then fails
  // were typed, was resolved through that one: it goes as well
  for (size_t k = 0; k < 3; ++k) {
    const std::string kb2 = k == 0 ? "let n = 5L in \\x.n" : k == 1 ? "let n = \"no\" in \\x.n" : "let n = " + sums(900) + " in \\x.n";
    hobbes::cc lc;
    compile(&lc, lc.readModule(
      "class WbKA a where\n"
      "  wbka :: a -> long\n"
      "class WbKB a where\n"
      "  wbkb1 :: a -> long\n"
      "  wbkb2 :: a -> long\n"
      "instance WbKB [a] where\n"
      "  wbkb1 = let g = (\\x.wbka(x)) in g\n"
      "  wbkb2 = " + kb2 + "\n"
      "instance (WbKB [a]) => WbKA [a] where\n"
      "  wbka = let h = (\\x.wbkb2(x)) in h\n"
    ));
    if (k == 0) {
      EXPECT_EQ(lc.compileFn<long()>("wbkb1([1])")(), 5L);
      EXPECT_EQ(lc.compileFn<long()>("wbka([1])")(), 5L);
    } else {
      // (where the member is ill-typed, the instance asked for through the other is just not there)
      EXPECT_EXCEPTION_MSG(lc.compileFn<long()>("wbkb1([1])"), std::exception, k == 1 ? "Cannot unify types" : "Type inference refines more than");
      for (size_t i = 0; i < (k == 1 ? 2 : 1); ++i) {
        EXPECT_EXCEPTION_MSG(lc.compileFn<long()>("wbka([1])"), std::exception, k == 1 ? "unresolved type constraint" : "Type inference refines more than");
      }
    }
  }
}

// What inference keeps from one node of an expression to the next (OSS-Fuzz issue 598735857:
// it used to reduce and refine every unresolved constraint beneath a node again at each
// node) has to come to what doing it all again would.
TEST(TypeInf, ManyUnresolvedConstraintsResolveAsFewDo) {
  hobbes::cc lc;

  // the field selections are unresolved until the function is applied
  {
    std::ostringstream fn, rec;
    long sum = 0;
    fn << "(\\x.x.f0";
    rec << "{f0=0L";
    for (long i = 1; i < 60; ++i) {
      fn  << "+x.f" << i;
      rec << ", f" << i << "=" << i << "L";
      sum += i;
    }
    fn  << ")";
    rec << "}";
    EXPECT_EQ(lc.compileFn<long()>(fn.str() + "(" + rec.str() + ")")(), sum);
  }

  // the same selection many times is one constraint, and others are made equal to it as
  // more is learned (the fields selected through 'y' are those of 'x' once the two are)
  {
    std::ostringstream fn;
    fn << "(\\x y.(x.a";
    for (size_t i = 0; i < 20; ++i) {
      fn << "+x.a+y.a+x.b+y.b";
    }
    fn << ", [x,y]).0)";
    EXPECT_EQ(lc.compileFn<long()>(fn.str() + "({a=1L,b=2L}, {a=3L,b=4L})")(), 1L + 20L*(1L+3L+2L+4L));
  }

  // constraints that are resolved part way up (each sum is of known types as soon as its
  // operands are), among ones that are not until the end
  {
    std::ostringstream fn;
    fn << "(\\x.(x.f0";
    for (size_t i = 1; i < 30; ++i) {
      fn << "+(convert(" << i << ")::long)*x.f" << (i % 3);
    }
    fn << "))";
    long expect = 1;
    for (long i = 1; i < 30; ++i) {
      expect += i * ((i % 3) + 1);
    }
    EXPECT_EQ(lc.compileFn<long()>(fn.str() + "({f0=1L,f1=2L,f2=3L})")(), expect);
  }

  // the selections are made inside functions of their own, of an argument whose type is
  // learned in the enclosing scope
  {
    std::ostringstream fn;
    fn << "(\\x.(\\r.r.f0)(x)";
    for (size_t i = 1; i < 40; ++i) {
      fn << "+(\\r.r.f" << (i % 4) << ")(x)";
    }
    fn << ")";
    EXPECT_EQ(lc.compileFn<long()>(fn.str() + "({f0=1L,f1=2L,f2=3L,f3=4L})")(), 1L + 10L*(1L+2L+3L+4L) - 1L);
  }

  // Two selections of the same field are of the same type once the records are known to be
  // the same record, however many other constraints there are with them. (That is found
  // when the later of the two is put with the earlier as it is written by then, which is a
  // node after the one that makes the records equal.)
  {
    std::ostringstream sels;
    for (size_t i = 0; i < 16; ++i) {
      sels << "p.a" << i << ", ";
    }
    EXPECT_EXCEPTION_MSG(
      lc.unsweetenExpression(lc.readExpr("\\x y p.(not(x.f), y.f ++ \"a\", " + sels.str() + "if true then x else y)")),
      std::exception,
      "Cannot unify types"
    );

    ExprPtr e = lc.unsweetenExpression(lc.readExpr("\\x y p.(x.f, y.f, " + sels.str() + "if true then x else y)"));
    const Func* fty = is<Func>(e->type()->monoType());
    EXPECT_TRUE(fty != nullptr);
    const Record* rty = is<Record>(fty->result());
    EXPECT_TRUE(rty != nullptr && rty->members().size() == 19);
    EXPECT_TRUE(*rty->members()[0].type == *rty->members()[1].type);
  }

  // the same, where the two selections are in different members and the records are made
  // equal between them, and at the end of a chain of selections
  {
    std::ostringstream sels;
    for (size_t i = 0; i < 16; ++i) {
      sels << ", p.a" << i;
    }
    EXPECT_EXCEPTION_MSG(
      lc.unsweetenExpression(lc.readExpr("\\x y p.(not(y.f.g.h.i.j.k.l), (if true then x else y, x.f.g.h.i.j.k.l ++ \"a\"" + sels.str() + "))")),
      std::exception,
      "[char] != bool"
    );
    EXPECT_EXCEPTION_MSG(
      lc.unsweetenExpression(lc.readExpr("\\x y p.((not(y.f), (if true then x else y, x.f ++ \"a\"" + sels.str() + ")) :: int)")),
      std::exception,
      "[char] != bool"
    );

    // a field that is written is not the same constraint as that field read, though the
    // one was made out of the other
    ExprPtr e = lc.unsweetenExpression(lc.readExpr("\\p v q.(not(q.x), (let u = (p.a0" + sels.str() + ") in q).x <- v, v ++ \"a\")"));
    EXPECT_TRUE(e->type()->constraints().size() >= 2);
  }

  // an error in one place is reported there, though the types of the variables in scope
  // are looked at on the way to it
  EXPECT_EXCEPTION_MSG(
    lc.unsweetenExpression(lc.readExpr("\\x3 x1.((if true then x3 else (2, x3)), x1.g, not(3))")),
    std::exception,
    "bool != int"
  );

  // and where one stays unresolved, it is still the reason given
  {
    std::ostringstream fn;
    fn << "(\\x.x.f0";
    for (size_t i = 1; i < 40; ++i) {
      fn << "+x.f" << i;
    }
    fn << ")({f0=1L})";
    EXPECT_EXCEPTION_MSG(lc.compileFn<long()>(fn.str()), std::exception, "unresolved type constraint");
  }
}

// A type is substituted as its variables are bound, one after another, and the unifier of
// an inference over a whole expression keeps a record of the variables that have stopped
// standing for themselves.
TEST(TypeInf, VariablesThatStopStandingForThemselvesAreOnRecord) {
  hobbes::cc lc;
  MonoTypeUnifier u(lc.typeEnv());

  MonoTypePtr a = tvar("sfa"), b = tvar("sfb"), c = tvar("sfc"), d = tvar("sfd");
  MonoTypePtr ab = functy(list(a), b);

  EXPECT_TRUE(*u.substitute(ab) == *ab);

  // (a variable of another type is bound: this one is as it was)
  u.unify(c, primty("int"));
  EXPECT_TRUE(*u.substitute(ab) == *ab);
  EXPECT_TRUE(*u.substitute(arrayty(c)) == *arrayty(primty("int")));

  // one of its own is bound, to a type with a variable in it
  u.unify(a, arrayty(d));
  EXPECT_TRUE(*u.substitute(ab) == *functy(list(arrayty(d)), b));

  // and then that one is, and the other is made equal to a third
  u.unify(d, primty("long"));
  EXPECT_TRUE(*u.substitute(ab) == *functy(list(arrayty(primty("long"))), b));
  u.unify(b, tvar("sfe"));
  u.unify(tvar("sfe"), primty("bool"));
  EXPECT_TRUE(*u.substitute(ab) == *functy(list(arrayty(primty("long"))), primty("bool")));

  // the variables that stopped standing for themselves are on record only for an inference
  // over a whole expression
  EXPECT_EQ(u.rebindings(), size_t(0));
  MonoTypeUnifier w(lc.typeEnv());
  w.forWholeExpression();
  w.unify(tvar("sfx"), tvar("sfy"));
  EXPECT_EQ(w.rebindings(), size_t(1));
  w.unify(tvar("sfx"), primty("int"));
  EXPECT_EQ(w.rebindings(), size_t(2));
  w.unify(tvar("sfy"), primty("int"));
  EXPECT_EQ(w.rebindings(), size_t(2));
}

// The type memo is process-wide, and compacting it frees every type that only
// the memo still holds. Type inference holds plain pointers and references
// into types it has not (yet) taken a reference to, so a compaction from
// another thread -- a net REPL request finishing, some other compiler being
// destroyed -- must not run in the middle of it. Compile expressions whose
// types are new each time (so they are garbage as soon as the compile is over)
// while another thread compacts as fast as it can.
TEST(TypeInf, typeMemoCompactionWaitsForInferenceOnOtherThreads) {
  hobbes::cc lc;
  std::atomic<bool> done{false};
  std::thread compactor([&done] {
    // with a pause between: a compaction waits for a compile in progress,
    // and one retried the moment it finishes would hold the compiling thread
    // off the compiler lock all the time
    while (!done.load()) {
      compactMTypeMemory();
      std::this_thread::sleep_for(std::chrono::microseconds(100));
    }
  });
  struct Stop {
    std::atomic<bool>& done;
    std::thread& t;
    ~Stop() { this->done = true; this->t.join(); }
  } stop{done, compactor};

  // method-call syntax (x.append(y)) resolves by looking up and instantiating
  // the function's type, a fresh type every time, which inference then reads
  // through a plain pointer
  for (int i = 0; i < 500; ++i) {
    const std::string n = str::from(i);
    EXPECT_EQ(lc.compileFn<int()>(
      "(\\r.r.f" + n + ".append(r.g" + n + ")[0])({f" + n + "=[" + n + "], g" + n + "=[1]})")(), i);
  }
}

// A record or variant type gathers the free type variables of its members.
// Each member's set was once unioned into a fresh copy of everything gathered
// so far, quadratic in the number of members: a tuple pattern of n variables
// makes a record type of n members with a type variable each, and OSS-Fuzz
// 585817239 (a match with a 126,800-wide tuple pattern) ran for minutes. A
// type this wide now takes a fraction of a second; the old way took minutes.
TEST(TypeInf, WideRecordAndVariantTypesGatherTheirVariablesInLinearTime) {
  const size_t n = 200000;
  Record::Members rms;
  Variant::Members vms;
  for (size_t i = 0; i < n; ++i) {
    const std::string v = "wide" + str::from(i);
    rms.push_back(Record::Member(".f" + str::from(i), tvar(v)));
    vms.push_back(Variant::Member("c" + str::from(i), tvar(v), static_cast<unsigned int>(i)));
  }

  auto t0 = std::chrono::steady_clock::now();
  MonoTypePtr wideRecord = Record::make(rms);
  MonoTypePtr wideVariant = Variant::make(vms);
  EXPECT_TRUE(std::chrono::steady_clock::now() - t0 < std::chrono::seconds(5));
  EXPECT_EQ(wideRecord->freeTVars.size(), n);
  EXPECT_EQ(wideVariant->freeTVars.size(), n);

  // release the 200k interned variables and both wide types rather than leaving
  // them in the type memo for every test that runs after this one
  wideRecord = MonoTypePtr();
  wideVariant = MonoTypePtr();
  rms.clear();
  vms.clear();
  compactMTypeMemory();
}

// Eliminating a constraint rewrites the whole expression that states it, and
// an expression states a field constraint for each field it reads and a
// constructor constraint for each case it tests: the parser made for a
// `parse {}` grammar has hundreds of them, and at a rewrite or two of the
// whole parser for each, unqualifying one took a minute (OSS-Fuzz 586582947).
// unqualifyTypes now hands an unqualifier that can take them together
// (Unqualifier::batchable) each run of its constraints at once.
namespace {

// eliminates its constraints by taking them out of the types that state them,
// and says how it was asked to
struct RecordingUnqualifier : public Unqualifier {
  bool                      batches;
  std::vector<std::string>* asked;

  RecordingUnqualifier(bool batches, std::vector<std::string>* asked) : batches(batches), asked(asked) { }

  struct Strip : public switchExprTyFn {
    EliminatedConstraints cs;
    explicit Strip(const Constraints& cs) : cs(cs) { }
    QualTypePtr withTy(const QualTypePtr& qt) const override { return removeConstraints(this->cs, qt); }
  };

  bool refine(const TEnvPtr&, const ConstraintPtr&, MonoTypeUnifier*, Definitions*) override { return false; }
  bool satisfied(const TEnvPtr&, const ConstraintPtr&, Definitions*) const override { return true; }
  bool satisfiable(const TEnvPtr&, const ConstraintPtr&, Definitions*) const override { return true; }
  void explain(const TEnvPtr&, const ConstraintPtr&, const ExprPtr&, Definitions*, annmsgs*) override { }
  PolyTypePtr lookup(const std::string&) const override { return PolyTypePtr(); }
  SymSet bindings() const override { return SymSet(); }
  FunDeps dependencies(const ConstraintPtr&) const override { return FunDeps(); }

  ExprPtr unqualify(const TEnvPtr&, const ConstraintPtr& cst, const ExprPtr& e, Definitions*) const override {
    this->asked->push_back("one " + cst->name());
    return switchOf(e, Strip(list(cst)));
  }

  bool batchable(const TEnvPtr&, const ConstraintPtr&, Definitions*) const override {
    return this->batches;
  }
  ExprPtr unqualifyBatch(const TEnvPtr&, const Constraints& csts, const ExprPtr& e, Definitions*) const override {
    this->asked->push_back(str::from(csts.size()) + " " + csts[0]->name());
    return switchOf(e, Strip(csts));
  }
};

}

TEST(TypeInf, BatchableConstraintsAreUnqualifiedARunAtATime) {
  cc c;
  std::vector<std::string> asked;
  c.typeEnv()->bind("TogetherA", UnqualifierPtr(new RecordingUnqualifier(true, &asked)));
  c.typeEnv()->bind("TogetherB", UnqualifierPtr(new RecordingUnqualifier(true, &asked)));
  c.typeEnv()->bind("Apart",     UnqualifierPtr(new RecordingUnqualifier(false, &asked)));

  auto cst = [](const std::string& n, long i) { return std::make_shared<Constraint>(n, list(tlong(i))); };

  // runs are kept in the order that the constraints are stated in: a run ends
  // where the next constraint is another unqualifier's, or can't be batched
  Constraints cs;
  for (long i = 0; i < 300; ++i) { cs.push_back(cst("TogetherA", i)); }
  cs.push_back(cst("Apart", 0));
  cs.push_back(cst("Apart", 1));
  cs.push_back(cst("TogetherA", 300));
  cs.push_back(cst("TogetherB", 0));
  cs.push_back(cst("TogetherB", 1));
  cs.push_back(std::make_shared<Constraint>("Eq", list(primty("int")))); // a class constraint, batched by its own means
  cs.push_back(cst("TogetherB", 2));

  const auto la = LexicalAnnotation::null();
  ExprPtr e = fncall(var("id", qualtype(cs, functy(list(primty("int")), primty("int"))), la), list(constant(static_cast<int>(1), la)), la);
  e->type(qualtype(cs, primty("int")));
  const_cast<ExprPtr&>(is<App>(e)->args()[0])->type(qualtype(primty("int")));

  Definitions ds;
  ExprPtr u = unqualifyTypes(c.typeEnv(), e, &ds);
  EXPECT_TRUE(u->type()->constraints().empty());
  EXPECT_TRUE(is<App>(u)->fn()->type()->constraints().empty());

  const std::vector<std::string> expected = { "300 TogetherA", "one Apart", "one Apart", "1 TogetherA", "2 TogetherB", "1 TogetherB" };
  EXPECT_TRUE(asked == expected);
}

// (to give an unqualifier a record to write through, with a field that is a std::string)
DEFINE_STRUCT(
  BatchedWrites,
  (int,         n),
  (std::string, s),
  (double,      d)
);

// The constraints that are batched are those for the fields of records and
// for the constructors of variants. Eliminating them one at a time is kept
// (it is what Unqualifier::unqualifyBatch does unless it is overridden), and
// is the reference here: for a run of constraints, the two must give the same
// expression, with the same type at every term of it.
//
// A use of 'fieldValue' or 'maybeFromCtor' that isn't applied becomes a
// function of a variable with a fresh name, which differs between any two
// rewrites, so those names are numbered in the order they appear before the
// two are compared.
static std::string withFreshNamesNumbered(const std::string& x) {
  std::map<std::string, std::string> names;
  std::string r;
  for (size_t i = 0; i < x.size();) {
    if (x.compare(i, 2, ".t") == 0 && i + 2 < x.size() && std::isdigit(static_cast<unsigned char>(x[i + 2])) != 0) {
      size_t j = i + 2;
      while (j < x.size() && std::isdigit(static_cast<unsigned char>(x[j])) != 0) { ++j; }
      auto n = names.insert(std::make_pair(x.substr(i, j - i), ".fresh" + str::from(names.size()))).first;
      r += n->second;
      i = j;
    } else {
      r += x[i++];
    }
  }
  return r;
}

static std::string unqualified(const ExprPtr& e) {
  return withFreshNamesNumbered(showAnnotated(e));
}

static bool batchUnqualifiesAsOneAtATime(cc& c, const std::string& pred, size_t atLeast, const std::string& expr) {
  const TEnvPtr& tenv = c.typeEnv();
  Definitions ds;
  ExprPtr e = validateType(tenv, c.readExpr(expr), &ds);

  UnqualifierPtr uq;
  Constraints cs;
  for (const auto& cst : e->type()->constraints()) {
    if (cst->name() == pred) {
      uq = tenv->lookupUnqualifier(cst);
      if (uq->satisfied(tenv, cst, &ds) && uq->batchable(tenv, cst, &ds)) {
        cs.push_back(cst);
      }
    }
  }
  if (cs.size() < atLeast) {
    return false;
  }

  // (out of the order they were stated in as well, since the first of a run to match a term decides it)
  Constraints rcs(cs.rbegin(), cs.rend());
  return unqualified(uq->unqualifyBatch(tenv, cs,  e, &ds)) == unqualified(uq->Unqualifier::unqualifyBatch(tenv, cs,  e, &ds)) &&
         unqualified(uq->unqualifyBatch(tenv, rcs, e, &ds)) == unqualified(uq->Unqualifier::unqualifyBatch(tenv, rcs, e, &ds));
}

TEST(TypeInf, BatchedFieldAndConstructorConstraintsUnqualifyAsTheyDoOneAtATime) {
  cc c;

  // fields read by projection, by 'fieldValue' applied, and with one field read twice
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasField", 4,
    "(\\r.(r.x, r.y, r.z, r.x, (fieldValue(r) :: ({x:int,y:double,z:[char]}/\"y\" :: double) => double)))({x=1, y=2.0, z=\"c\"})"
  ));
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasField", 4, "(\\p q.p.a + q.b + p.c.d + q.b)({a=1, c={d=2}}, {b=3})"));

  // 'fieldValue' applied to what another 'fieldValue' reads, and to that again
  // (each is rewritten once, and the constraint taken out of what is under them all in one pass)
  const std::string r0 = "{a:{b:{c:int}}}";
  const std::string f1 = "(fieldValue(r) :: (" + r0 + "/\"a\" :: {b:{c:int}}) => {b:{c:int}})";
  const std::string f2 = "(fieldValue(" + f1 + ") :: ({b:{c:int}}/\"b\" :: {c:int}) => {c:int})";
  const std::string f3 = "(fieldValue(" + f2 + ") :: ({c:int}/\"c\" :: int) => int)";
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasField", 3, "(\\r.(" + f3 + ", " + f2 + ".c, r.a.b))({a={b={c=7}}})"));
  EXPECT_EQ(c.compileFn<int()>("(\\r." + f3 + " + " + f2 + ".c)({a={b={c=7}}})")(), 14);

  // 'fieldValue' used without being applied, alongside uses that are
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasField", 3,
    "(\\r.((fieldValue :: ({x:int,y:double}/\"x\" :: int) => {x:int,y:double} -> int)(r), (fieldValue :: ({x:int,y:double}/\"y\" :: double) => {x:int,y:double} -> double), r.y, r.x))({x=1, y=2.0})"
  ));

  // fields written, one of them a std::string written from a [char] (which is rewritten to a call that copies it)
  static BatchedWrites w;
  c.bind("batchedWrites", &w);
  const std::string writes = "do { batchedWrites.s <- \"written\"; batchedWrites.n <- 7; batchedWrites.d <- batchedWrites.d + 1.5; }";
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasField", 3, writes));
  w.n = 0; w.s = ""; w.d = 1.0;
  c.compileFn<void()>(writes)();
  EXPECT_EQ(w.n, 7);
  EXPECT_EQ(w.s, "written");
  EXPECT_EQ(w.d, 2.5);

  // constructors selected by 'maybeFromCtor' applied, one selection inside another
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasCtor", 2,
    "(\\v.(maybeFromCtor(maybeFromCtor(v) :: (|\"a\"/(()+int)| :: |a:(()+int),b:double|) => (()+(()+int))) :: (|\".f1\"/(()+int)| :: (()+(()+int))) => (()+(()+int))))(|a=just(3)|)"
  ));

  // five selections deep, each at a constraint of its own, and one that isn't applied
  const std::string v0 = "|a:(()+int),b:double|", m1 = "(()+(()+int))", m2 = "(()+())";
  const std::string s1 = "(maybeFromCtor(v) :: (|\"a\"/(()+int)| :: " + v0 + ") => " + m1 + ")";
  const std::string s2 = "(maybeFromCtor(" + s1 + ") :: (|\".f1\"/(()+int)| :: " + m1 + ") => " + m1 + ")";
  const std::string s3 = "(maybeFromCtor(" + s2 + ") :: (|\".f0\"/()| :: " + m1 + ") => " + m2 + ")";
  const std::string s4 = "(maybeFromCtor(" + s3 + ") :: (|\".f1\"/()| :: " + m2 + ") => " + m2 + ")";
  const std::string s5 = "(maybeFromCtor(" + s4 + ") :: (|\".f0\"/()| :: " + m2 + ") => " + m2 + ")";
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasCtor", 5, "(\\v." + s5 + ")(|a=just(3)|)"));
  EXPECT_TRUE(batchUnqualifiesAsOneAtATime(c, "HasCtor", 2,
    "(\\v.((maybeFromCtor :: (|\"a\"/(()+int)| :: " + v0 + ") => " + v0 + " -> " + m1 + "), " + s2 + "))(|a=just(3)|)"
  ));

  // and through the compiler, where every way of reading a field and selecting a constructor is resolved
  EXPECT_EQ(c.compileFn<int()>("(\\r.(fieldValue :: ({x:int,y:int}/\"x\" :: int) => {x:int,y:int} -> int)(r) + (fieldValue(r) :: ({x:int,y:int}/\"y\" :: int) => int) + r.x)({x=1,y=20})")(), 22);
  EXPECT_EQ(c.compileFn<int()>("match (maybeFromCtor :: (|\"a\"/int| :: |a:int,b:double|) => |a:int,b:double| -> (()+int))(|a=3|) with | |1=x| -> x | _ -> -1")(), 3);
  EXPECT_EQ(c.compileFn<int()>("match (maybeFromCtor(|b=3.0|) :: (|\"a\"/int| :: |a:int,b:double|) => (()+int)) with | |1=x| -> x | _ -> -1")(), -1);
  EXPECT_EQ(c.compileFn<int()>("(\\v.match v with | |a=x| -> x | |b=y| -> y.p + y.q | |c=z| -> z.r)(|b={p=1,q=2}| :: |a:int,b:{p:int,q:int},c:{r:int}|)")(), 3);
}

// The type memo lets go of what nothing refers to by going through its entries
// newest first, so that a value and everything it alone was keeping go in one
// pass. In the maps' own order a value nested n deep took about n/2 passes
// over the whole memo, and source text or a type description chooses n.
// Shown here on a memo of two maps of its own (each kind of type has its own
// map, so the order has to hold across maps), by the number of passes.
namespace {
std::atomic<long> liveMemoLinks{0}; // how many links exist, in a memo or out of it
struct MemoLinkA { std::shared_ptr<const void> inner; mutable std::shared_ptr<const void> cached; explicit MemoLinkA(const std::shared_ptr<const void>& i) : inner(i) { ++liveMemoLinks; } ~MemoLinkA() { --liveMemoLinks; } };
struct MemoLinkB { std::shared_ptr<const void> inner; explicit MemoLinkB(const std::shared_ptr<const void>& i) : inner(i) { ++liveMemoLinks; } ~MemoLinkB() { --liveMemoLinks; } };
using MemoLinkAs = unique_refc_map<const MemoLinkA, std::shared_ptr<const void>>;
using MemoLinkBs = unique_refc_map<const MemoLinkB, std::shared_ptr<const void>>;
using MemoLinks  = unique_refc_maps<MemoLinkAs, MemoLinkBs>;

std::shared_ptr<const MemoLinkA> memoLinkA(MemoLinks& m, const std::shared_ptr<const void>& inner) {
  return m.at<MemoLinkAs>().get([](const std::shared_ptr<const void>& i) { return new MemoLinkA(i); }, inner);
}
std::shared_ptr<const void> memoLinkB(MemoLinks& m, const std::shared_ptr<const void>& inner) {
  return m.at<MemoLinkBs>().get([](const std::shared_ptr<const void>& i) { return new MemoLinkB(i); }, inner);
}
// a chain of n values, each made of the one before, alternating between the maps
std::shared_ptr<const void> memoChain(MemoLinks& m, size_t n) {
  std::shared_ptr<const void> v;
  for (size_t i = 0; i < n; ++i) {
    v = (i % 2 == 0) ? std::shared_ptr<const void>(memoLinkA(m, v)) : memoLinkB(m, v);
  }
  return v;
}
}

TEST(TypeInf, typeMemoCompactionTakesOnePassHoweverDeepAValueNests) {
  for (size_t depth : {static_cast<size_t>(1), static_cast<size_t>(2), static_cast<size_t>(10), static_cast<size_t>(1000)}) {
    MemoLinks m;
    std::shared_ptr<const void> top = memoChain(m, depth);

    // nothing goes while the outermost value is held
    size_t passes = 0;
    EXPECT_EQ(m.compact(&passes), static_cast<size_t>(0));
    EXPECT_EQ(passes, static_cast<size_t>(1));

    // and all of it goes in one pass when it is not (the second finds nothing)
    top.reset();
    EXPECT_EQ(m.compact(&passes), depth);
    EXPECT_EQ(passes, static_cast<size_t>(2));

    // the memo is empty again: the same chain is made anew, and held from the
    // middle it keeps exactly its inner half
    std::shared_ptr<const void> half = memoChain(m, depth / 2);
    top = memoChain(m, depth);
    top.reset();
    EXPECT_EQ(m.compact(&passes), depth - depth / 2);
    EXPECT_EQ(passes, static_cast<size_t>(2));
    half.reset();
    EXPECT_EQ(m.compact(), depth / 2);
  }
}

// a value can come to refer to one made after it (a type caches results that
// are types, as its representation). That is not the order the entries were
// made in, so it takes a further pass -- and it is still all let go of.
TEST(TypeInf, typeMemoCompactionLetsGoOfValuesThatReferToNewerOnes) {
  MemoLinks m;
  // (made of something that is not in the memo, so that it is no part of
  // the chain it will refer to)
  std::shared_ptr<const MemoLinkA> older = memoLinkA(m, std::make_shared<int>(0));
  std::shared_ptr<const void>      newer = memoChain(m, 100);
  older->cached = newer;

  size_t passes = 0;
  EXPECT_EQ(m.compact(&passes), static_cast<size_t>(0));

  // the first pass comes to the chain while the older value still holds it,
  // and lets go of the older value; the second lets go of the chain; the
  // third finds nothing
  newer.reset();
  older.reset();
  EXPECT_EQ(m.compact(&passes), static_cast<size_t>(101));
  EXPECT_EQ(passes, static_cast<size_t>(3));
  EXPECT_EQ(m.compact(), static_cast<size_t>(0));
}

// values made while the memo is being compacted are not lost to it: they are
// let go of by the next compaction. A value that had dropped out of the order
// would stay in its map for good, and still exist when everything else is gone.
TEST(TypeInf, typeMemoCompactionKeepsWhatIsMadeMeanwhile) {
  const long before = liveMemoLinks;
  {
    MemoLinks m;
    std::atomic<bool>   stop{false};
    std::atomic<size_t> compactions{0};
    std::thread compactor([&] {
      while (!stop) { m.compact(); ++compactions; }
    });

    // make chains, each unreferenced as soon as it is made, until many
    // compactions have run while they were being made
    for (size_t i = 0; i < 200 || compactions < 200; ++i) {
      memoChain(m, 50);
    }
    stop = true;
    compactor.join();

    m.compact();
    EXPECT_EQ(static_cast<long>(liveMemoLinks), before);
    EXPECT_EQ(m.compact(), static_cast<size_t>(0));
  }
  EXPECT_EQ(static_cast<long>(liveMemoLinks), before);
}

// The memo finds a value by its constructor arguments, and those can be chosen
// by whoever sends a type description: numbers, names, field lists. It keeps
// them in order rather than in a hash table whose hash is known, so that no
// choice of keys makes a lookup go through every entry. Shown by the number of
// comparisons that looking up n keys takes.
namespace {
struct CountedKey {
  long value;
  static size_t& comparisons() { static size_t n = 0; return n; }
  bool operator<(const CountedKey& rhs) const { ++comparisons(); return this->value < rhs.value; }
};
struct CountedValue { long value; explicit CountedValue(const CountedKey& k) : value(k.value) { } };
}

TEST(TypeInf, typeMemoLookupsTakeLogarithmicallyManyComparisons) {
  using Memo = unique_refc_map<const CountedValue, CountedKey>;
  auto mk = [](const CountedKey& k) { return new CountedValue(k); };

  for (size_t n : {static_cast<size_t>(1024), static_cast<size_t>(4096)}) {
    Memo m;
    std::vector<std::shared_ptr<const CountedValue>> vs;

    // numbers that all fall in one bucket of a table of 1024 or of 4096
    // buckets under an identity hash
    CountedKey::comparisons() = 0;
    for (size_t i = 0; i < n; ++i) {
      vs.push_back(m.get(mk, CountedKey{static_cast<long>(i) * 4096L}));
    }
    const size_t inserting = CountedKey::comparisons();

    CountedKey::comparisons() = 0;
    for (size_t i = 0; i < n; ++i) {
      EXPECT_TRUE(m.get(mk, CountedKey{static_cast<long>(i) * 4096L}).get() == vs[i].get());
    }
    const size_t finding = CountedKey::comparisons();

    // a balanced tree of n keys is at most 2*log2(n+1) deep; a lookup goes
    // down it once and then tells "found" from "next", and the key is a tuple,
    // which compares its parts both ways: at most 4*log2(n)+4 comparisons, 52
    // at n=4096 (an insertion looks the key up once and then puts it in at
    // the place found, which takes a few more). Going through every
    // entry would be n/2 = 2048 per lookup.
    size_t log2n = 0;
    while ((static_cast<size_t>(1) << log2n) < n) { ++log2n; }
    EXPECT_TRUE(finding   <= n * (4 * log2n + 4));
    EXPECT_TRUE(inserting <= 2 * n * (4 * log2n + 4));
  }
}

// An insertion keeps the place it found for a key across constructing the
// value, and constructing it can erase entries (letting go of a value can run
// something that compacts): the place it kept may be one of those.
namespace {
struct ErasedValue { long value; explicit ErasedValue(long v) : value(v) { } };
}

TEST(TypeInf, typeMemoInsertsAfterConstructionErasesEntries) {
  using Memo = unique_refc_map<const ErasedValue, long>;
  unique_refc_order order;
  Memo m;
  m.orderBy(&order);

  size_t made = 0;
  auto mk = [&](long v) { ++made; return new ErasedValue(v); };

  // entries nothing else refers to, which a compaction erases
  for (long k : {0L, 10L, 20L}) {
    EXPECT_EQ(m.get(mk, k)->value, k);
  }
  EXPECT_EQ(made, static_cast<size_t>(3));

  // 15 goes in just before 20, which is erased while 15 is being made
  auto compactingMk = [&](long v) { order.compact(); ++made; return new ErasedValue(v); };
  auto v15 = m.get(compactingMk, 15L);
  EXPECT_EQ(v15->value, 15L);
  EXPECT_EQ(made, static_cast<size_t>(4));

  // 15 is there, and the others were erased and are made again
  EXPECT_TRUE(m.get(mk, 15L).get() == v15.get());
  EXPECT_EQ(made, static_cast<size_t>(4));
  for (long k : {0L, 10L, 20L}) {
    EXPECT_EQ(m.get(mk, k)->value, k);
  }
  EXPECT_EQ(made, static_cast<size_t>(7));
}

// and types are still told apart by every argument they are made with
TEST(TypeInf, typeMemoStillInternsByEveryArgument) {
  // multiples of libstdc++'s successive bucket counts: one bucket, there,
  // under std::hash<long>
  const long step = 20753L * 42043L * 85229L;
  std::vector<MonoTypePtr> ns;
  for (long i = 0; i < 2000; ++i) {
    ns.push_back(tlong(i * step));
  }
  for (long i = 0; i < 2000; ++i) {
    EXPECT_TRUE(tlong(i * step).get() == ns[static_cast<size_t>(i)].get());
    EXPECT_EQ(is<TLong>(ns[static_cast<size_t>(i)])->value(), i * step);
    if (i > 0) { EXPECT_TRUE(ns[static_cast<size_t>(i)].get() != ns[static_cast<size_t>(i - 1)].get()); }
  }

  const MonoTypePtr tint = primty("int"), tdbl = primty("double");
  // (a member whose type has no known size can be put at any offset)
  const MonoTypePtr tv = tvar("a");
  EXPECT_TRUE(Record::make(list(Record::Member("x", tint, 0))).get() == Record::make(list(Record::Member("x", tint, 0))).get());
  EXPECT_TRUE(Record::make(list(Record::Member("x", tint, 0))).get() != Record::make(list(Record::Member("y", tint, 0))).get());
  EXPECT_TRUE(Record::make(list(Record::Member("x", tint, 0))).get() != Record::make(list(Record::Member("x", tdbl, 0))).get());
  EXPECT_TRUE(Record::make(list(Record::Member("x", tv, 0))).get() != Record::make(list(Record::Member("x", tv, 8))).get());
  EXPECT_TRUE(Variant::make(list(Variant::Member("x", tint, 0))).get() == Variant::make(list(Variant::Member("x", tint, 0))).get());
  EXPECT_TRUE(Variant::make(list(Variant::Member("x", tint, 0))).get() != Variant::make(list(Variant::Member("x", tint, 1))).get());
  EXPECT_TRUE(Prim::make("memoNamed", tint).get() == Prim::make("memoNamed", tint).get());
  EXPECT_TRUE(Prim::make("memoNamed", tint).get() != Prim::make("memoNamed", tdbl).get());
  EXPECT_TRUE(tstring("a").get() != tstring("b").get());
  EXPECT_TRUE(functy(tint, tdbl).get() != functy(tdbl, tint).get());
  EXPECT_TRUE(tapp(primty("memoF"), list(tint, tdbl)).get() != tapp(primty("memoF"), list(tdbl, tint)).get());
}

// The order of types (MonoTypeLT, which keys class instances and the like)
// looks into each pair of parts once. Asking "less?" one way and then the
// other of every pair of parts made a comparison of two types nested n deep
// take about n*n/2 steps, with n chosen by whoever described the types.
namespace {
// what the order has to be: one of less / greater / neither, and the opposite
// the other way around
int typeOrder(const MonoTypePtr& a, const MonoTypePtr& b) {
  const bool lt = MonoTypeLT()(a, b);
  const bool gt = MonoTypeLT()(b, a);
  if (lt && gt) { throw std::runtime_error("each of two types is less than the other"); }
  return lt ? -1 : (gt ? 1 : 0);
}

using TypeWrap = std::function<MonoTypePtr(const MonoTypePtr&)>;
std::vector<TypeWrap> typeWraps() {
  const MonoTypePtr tint = primty("int");
  return {
    [=](const MonoTypePtr& t) { return MonoTypePtr(Record::make(list(Record::Member("a", tint), Record::Member("b", t)))); },
    [=](const MonoTypePtr& t) { return MonoTypePtr(Variant::make(list(Variant::Member("a", tint, 0), Variant::Member("b", t, 1)))); },
    [=](const MonoTypePtr& t) { return functy(tint, t); },
    [=](const MonoTypePtr& t) { return functy(t, tint); },
    [=](const MonoTypePtr& t) { return tapp(primty("orderF"), list(tint, t)); },
    [=](const MonoTypePtr& t) { return tapp(t, list(tint)); },
    [=](const MonoTypePtr& t) { return arrayty(t); },
    [=](const MonoTypePtr& t) { return MonoTypePtr(FixedArray::make(t, tlong(2))); },
    [=](const MonoTypePtr& t) { return MonoTypePtr(Exists::make("e", t)); },
    [=](const MonoTypePtr& t) { return MonoTypePtr(Recursive::make("r", t)); },
    [=](const MonoTypePtr& t) { return tabs(str::strings("p"), t); },
    [=](const MonoTypePtr& t) { return MonoTypePtr(Prim::make("orderNamed", t)); },
  };
}
}

TEST(TypeInf, theOrderOfTypesIsAnOrder) {
  // a few types that differ in one place, of every kind, and what they make
  std::vector<MonoTypePtr> ts = {
    primty("int"), primty("long"), tvar("a"), tvar("b"), tlong(1), tlong(2), tstring("a"), tstring("b"), tgen(0), tgen(1),
    Prim::make("orderNamed", primty("int")), Prim::make("orderNamed", primty("short")),
    MonoTypePtr(OpaquePtr::make("orderO", 4, true)), MonoTypePtr(OpaquePtr::make("orderO", 8, true)), MonoTypePtr(OpaquePtr::make("orderO", 0, false)),
    MonoTypePtr(Record::make(list(Record::Member("a", tvar("a"), 0)))),
    MonoTypePtr(Record::make(list(Record::Member("a", tvar("a"), 8)))),
    MonoTypePtr(Record::make(list(Record::Member("b", tvar("a"), 0)))),
    MonoTypePtr(Record::make(list(Record::Member("a", primty("int"), 0), Record::Member("b", primty("int"), 4)))),
    MonoTypePtr(Variant::make(list(Variant::Member("a", primty("int"), 0)))),
    MonoTypePtr(Variant::make(list(Variant::Member("a", primty("int"), 1)))),
    tabs(str::strings("p"), tvar("p")), tabs(str::strings("p", "q"), tvar("p")),
    tapp(primty("orderF"), list(primty("int"))), tapp(primty("orderF"), list(primty("int"), primty("int"))),
  };
  const size_t leaves = ts.size();
  for (const auto& w : typeWraps()) {
    for (size_t i = 0; i < leaves; i += 3) {
      // (not every type can be made of every other: a record of something
      // that has no layout, say)
      try {
        ts.push_back(w(ts[i]));
        ts.push_back(w(w(ts[i])));
      } catch (std::exception&) {
      }
    }
  }

  // different types are ordered one way or the other, the same type neither
  for (size_t i = 0; i < ts.size(); ++i) {
    for (size_t j = 0; j < ts.size(); ++j) {
      const int o = typeOrder(ts[i], ts[j]);
      EXPECT_TRUE((o == 0) == (ts[i].get() == ts[j].get()));
    }
  }
  // and it is transitive: sorted by it, each type is less than all after it
  std::vector<MonoTypePtr> sorted = ts;
  std::sort(sorted.begin(), sorted.end(), MonoTypeLT());
  sorted.erase(std::unique(sorted.begin(), sorted.end()), sorted.end());
  for (size_t i = 0; i < sorted.size(); ++i) {
    for (size_t j = i + 1; j < sorted.size(); ++j) {
      EXPECT_EQ(typeOrder(sorted[i], sorted[j]), -1);
    }
  }
}

TEST(TypeInf, comparingNestedTypesDoesNotLookIntoThemTwice) {
  // types of each kind nested around two leaves, compared both ways, by the
  // number of pairs of types looked at: one for each level, and a few more
  // for a level's other parts. Looking into each part both ways it was about
  // depth*depth/2 one of the two ways: 125,000 at 500 deep.
  for (const auto& w : typeWraps()) {
    for (size_t depth : {static_cast<size_t>(10), static_cast<size_t>(100), static_cast<size_t>(500)}) {
      // (two leaves of one size, so that what is made of them is laid out
      // alike and differs only at the leaf)
      MonoTypePtr a = primty("int"), b = primty("float");
      for (size_t i = 0; i < depth; ++i) {
        a = w(a);
        b = w(b);
      }

      const size_t s0 = typeOrderSteps();
      const bool lt = MonoTypeLT()(a, b);
      const size_t s1 = typeOrderSteps();
      const bool gt = MonoTypeLT()(b, a);
      const size_t s2 = typeOrderSteps();

      EXPECT_TRUE(lt != gt);
      EXPECT_TRUE(s1 - s0 >= depth);
      EXPECT_TRUE(s1 - s0 <= 3 * depth + 3);
      EXPECT_EQ(s2 - s1, s1 - s0);
    }
  }
}

TEST(TypeInf, DataDoesNotRepresentATypeByItself) {
  hobbes::cc lc;
  const MonoTypePtr named = primty("named", primty("int"));

  for (const auto& t : {primty("int"), MonoTypePtr(TString::make("x")), tlong(3), named}) {
    const bool      stands = t == named;
    const auto      rep    = freshTypeVar();
    MonoTypeUnifier u(lc.typeEnv());
    EXPECT_EQ(refine(lc.typeEnv(), std::make_shared<Constraint>("Data", list(t, rep)), &u, nullptr), stands);
    EXPECT_EQ(satisfiable(lc.typeEnv(), std::make_shared<Constraint>("Data", list(t, rep)), nullptr), stands);
    EXPECT_TRUE(*u.substitute(rep) == (stands ? *primty("int") : *rep));
  }
}

TEST(TypeInf, aQuestionThatLeadsBackToItselfHasNoAnswer) {
  hobbes::cc lc;
  compile(&lc, lc.readModule(
    "class Shape t s | t -> s where\n  shapeOf :: t -> s\n"
    "instance Shape int long where\n  shapeOf _ = 0L\n"
    "instance (Data d t, Shape t s) => Shape d s where\n  shapeOf x = shapeOf(unsafeCast(x)::t)\n"
  ));
  const auto shape = [&](const MonoTypePtr& t) {
    const auto      v = freshTypeVar();
    MonoTypeUnifier u(lc.typeEnv());
    lc.refineFully(list(std::make_shared<Constraint>("Shape", list(t, v))), &u);
    return show(u.substitute(v)) == "long";
  };

  // a (b b a) and (d d c) that lead to each other, and not to anything else
  const auto flips = [](const char* n, const char* x, const char* y) {
    return primty(n, tabs(str::strings(x, y), tapp(tvar(y), list(tvar(y), tvar(x)))));
  };
  const MonoTypePtr p = flips("p", "a", "b"), q = flips("q", "c", "d");

  for (size_t i = 0; i < 2; ++i) {
    EXPECT_TRUE(!shape(TString::make("x")));
    EXPECT_TRUE(!shape(tapp(p, list(p, q))));
    // (and they leave nothing behind for one that does have an answer)
    EXPECT_TRUE(shape(primty("outer", primty("inner", primty("int")))));
  }
}

TEST(TypeInf, aQuestionThatLeadsToAnotherHasAnAnswer) {
  // each of these asks its own class about its own 't' on the way to an answer, and isn't circular
  hobbes::cc lc;
  compile(&lc, lc.readModule(
    // ... with another 'u'
    "class Loc t u s | t -> s where\n  loc :: (t,u) -> s\n"
    "instance Loc int char long where\n  loc _ _ = 7L\n"
    "instance (Loc t char s) => Loc t int s where\n  loc x _ = loc(x,'c')\n"
    // ... in a member that isn't a function, when there is an instance but it's still being defined
    "class Sz t s | t -> s where\n  sz :: t -> s\n  nm :: [char]\n"
    "instance Sz [t] long where\n  sz xs = length(xs)\n  nm = show(sz([]::[t]))\n"
    // ... in such a member of another class's instance, which is there by then
    "class Bn t where\n  bn :: [char]\n"
    "class Cn t s | t -> s where\n  cn :: t -> s\n"
    "instance (Bn t) => Cn [t] long where\n  cn xs = length(xs)\n"
    "instance (Show t) => Bn t where\n  bn = show(cn([]::[t]))\n"
    // ... in an instance that's needed for the answer, and that needs the answer (so it's assumed)
    "class Dd t where\n  dd :: (t,int) -> [char]\n"
    "class Cd t s | t -> s where\n  cd :: (t,int) -> s\n"
    "instance (Dd t) => Cd t [char] where\n  cd x n = if (n==0) then \"c\" else dd(x,n-1)\n"
    "instance (Cd t s, Show s) => Dd t where\n  dd x n = if (n==0) then \"d\" else show(cd(x,n-1))\n"
  ));
  EXPECT_EQ(lc.compileFn<long()>("loc(1,2)")(), 7L);
  EXPECT_EQ(makeStdString(lc.compileFn<const array<char>*()>("(nm :: (Sz [int] _) => [char])")()), "0");
  EXPECT_EQ(makeStdString(lc.compileFn<const array<char>*()>("show(cn([1,2,3]))++(bn::(Bn int)=>[char])")()), "30");
  EXPECT_EQ(makeStdString(lc.compileFn<const array<char>*()>("cd(1,0)++cd(1,1)++show(cd(1,0))")()), "cd\"c\"");
}

// (see AbandonThreadWorkHasClassesForgetWhatTheyAssumed)
TEST(TypeInf, AbandonThreadWorkForgetsTheQuestionsBeingAsked) {
  std::vector<std::string> was;

  onItsOwnThread([&]() {
    cc   c;
    bool asking = false;
    c.typeEnv()->bind("AbandonCtx", UnqualifierPtr(new CallingUnqualifier([&](const TEnvPtr&) {
      if (asking) {
        was.push_back(showWork(abandonThreadWork()));
        was.push_back(showWork(abandonThreadWork()));
        // (so that no instance comes of this: the constraint is a stand-in, and its functions couldn't be made)
        throw std::runtime_error("abandoned");
      }
      return true;
    })));
    compile(&c, c.readModule(
      "class AbandonQ a b | a -> b where\n  abandonQ :: a -> b\n"
      "instance (AbandonCtx a) => AbandonQ [a] int where\n  abandonQ _ = 1\n"
    ));

    MonoTypeUnifier u(c.typeEnv());
    asking = true;
    c.refineFully(list(std::make_shared<Constraint>("AbandonQ", list(arrayty(primty("int")), freshTypeVar()))), &u);
    asking = false;
    was.push_back(showWork(abandonThreadWork())); // (the question has been left since)
  });

  EXPECT_EQ(was.size(), size_t{3});
  EXPECT_TRUE(was[0].find("questionsInProgress=1") != std::string::npos);
  EXPECT_EQ(was[1], "");
  EXPECT_EQ(was[2], "");
}

// While types are inferred, a use of a local variable repeats the constraints of the value that
// it's bound to, so an annotation on the use can refine them. Clearing those constraints when
// inference is done must not change that.
TEST(TypeInf, AnnotationsRefineTheConstraintsOfLocalVariables) {
  cc c;
  EXPECT_EQ(c.compileFn<long()>("let x = convert(3) in (x :: (Convert int long) => _)")(), 3L);
  EXPECT_EQ(c.compileFn<long()>("match convert(3) with | x -> (x :: (Convert int long) => _)")(), 3L);
  EXPECT_EQ(c.compileFn<long()>("let x = convert(3) in (x :: long)")(), 3L);

  // the value's one constraint can't be refined in two ways
  EXPECT_EXCEPTION(c.compileFn<long()>("let x = convert(3) in ((x :: (Convert int double) => _), (x :: long)).1"));
}

// A constraint can be written with fewer arguments than its predicate takes.
// The dependencies between arguments that the predicate declares then refer to
// some that aren't there.
TEST(TypeInf, DependenciesOnMissingArgumentsAreIgnored) {
  cc lc;
  compile(&lc, lc.readModule("class Dep3 a b c | a -> c where\n  dep3 :: (a, b) -> c\n"));
  const TEnvPtr tenv = lc.typeEnv();

  // two constraints that agree on what determines the argument that is missing
  const auto insertBoth = [&](const std::string& pred, const MonoTypes& xs, const MonoTypes& ys) {
    MonoTypeUnifier u(tenv);
    ConstraintSet cs;
    cs.insert(tenv, std::make_shared<Constraint>(pred, xs), &u);
    cs.insert(tenv, std::make_shared<Constraint>(pred, ys), &u);
    EXPECT_EQ(u.size(), size_t(0));
    EXPECT_EQ(cs.constraints().size(), size_t(2));
  };
  const MonoTypePtr i = primty("int"), a = TVar::make("a"), b = TVar::make("b");
  insertBoth("Dep3", {i, a}, {i, b});
  insertBoth("AppendsTo", {i, a}, {i, b});
  insertBoth("AppendsTo", {a, i}, {b, i});
  insertBoth(RecordDeconstructor::constraintName(), {a, a, i}, {b, b, i});

  // where they are all there, the dependency is used as ever
  {
    MonoTypeUnifier u(tenv);
    ConstraintSet cs;
    cs.insert(tenv, std::make_shared<Constraint>("Dep3", MonoTypes({i, i, a})), &u);
    cs.insert(tenv, std::make_shared<Constraint>("Dep3", MonoTypes({i, primty("long"), b})), &u);
    EXPECT_TRUE(*u.substitute(a) == *u.substitute(b));
  }

  // the same when a class infers its dependencies from what it requires, and in
  // the types of expressions
  size_t n = 0;
  for (const std::string& req : {std::string("Dep3 a b"), std::string("Dep3 a"), std::string("AppendsTo a b"), std::string("SizeOf a"), std::string("ConsRecord a b a")}) {
    const std::string cls = "Needs" + std::to_string(n++);
    try {
      compile(&lc, lc.readModule("class (" + req + ") => " + cls + " a b where\n  f" + cls + " :: a -> b\n"));
    } catch (std::exception&) {
      // (refusing it is as good)
    }
  }
  EXPECT_EXCEPTION(lc.compileFn<int()>("((\\x y.0) :: (Dep3 a b, Dep3 a c) => (a, b, c) -> int)(1, 2L)"));
  EXPECT_EXCEPTION(lc.compileFn<int()>("((\\x y z.0) :: (Dep3 a b, Dep3 a c) => (a, b, c) -> int)(1, 2L, 'c')"));
  EXPECT_EXCEPTION(lc.compileFn<int()>("((\\x y z.0) :: (AppendsTo a b, AppendsTo a c) => (a, b, c) -> int)(1, 2L, 'c')"));
  EXPECT_EQ(lc.compileFn<int()>("1+2")(), 3);
}
