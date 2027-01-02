
#ifndef HOBBES_LANG_TYPE_HPP_INCLUDED
#define HOBBES_LANG_TYPE_HPP_INCLUDED

#include <hobbes/lang/threadwork.H>
#include <hobbes/util/array.H>
#include <hobbes/util/hash.H>
#include <hobbes/util/lannotation.H>
#include <hobbes/util/ptr.H>
#include <hobbes/util/str.H>
#include <map>
#include <memory>
#include <set>
#include <stdexcept>
#include <string>
#include <vector>

namespace hobbes {

// there is a type for holding type equality constraints
class MonoTypeUnifier;

// forall a0..aN : T
class PolyType;
using PolyTypePtr = std::shared_ptr<PolyType>;
using PolyTypes = std::vector<PolyTypePtr>;

// (C0, ..., Cn) => T
class QualType;
using QualTypePtr = std::shared_ptr<QualType>;
using QualTypes = std::vector<QualTypePtr>;

// P(T)
class Constraint;
using ConstraintPtr = std::shared_ptr<Constraint>;
using Constraints = std::vector<ConstraintPtr>;

// T
class MonoType {
public:
  virtual ~MonoType();
  using ptr = std::shared_ptr<MonoType>;

  virtual void show(std::ostream&) const = 0;
  bool operator==(const MonoType& rhs) const;

  // improves performance of case-analysis over instances (to avoid 'dynamic_cast')
public:
  int case_id() const;
protected:
  MonoType(int cid);

  // memoize type construction
  template <typename Class, typename T, typename ... Args>
    static ptr makeType(const Args&... args);
private:
  int cid;

public:
  // improves performance of identifying type variables and tgens
  using TypeVarNames = std::set<std::string>;

  // the names of the type variables free in a type, read as the set they are
  // (empty, size, find, count, begin/end, or the std::set itself).
  //
  // The set is shared rather than owned: a type with just the free variables
  // of one of its parts (an array and its element type, say) holds that part's
  // set, and every type without type variables holds the same empty one. With
  // a copy in every type, the memory of a nested type was the product of its
  // nesting and its variable names, where the bytes that describe it (a type
  // description can come from a file or a network peer) are only their sum.
  // A type's set is decided when the type is made and never changes.
  class FreeTypeVarNames {
  public:
    using value_type     = TypeVarNames::value_type;
    using const_iterator = TypeVarNames::const_iterator;
    using iterator       = TypeVarNames::const_iterator;

    FreeTypeVarNames(); // the empty set
    explicit FreeTypeVarNames(const std::shared_ptr<const TypeVarNames>& ns) : ns(ns) { }

    const TypeVarNames& names() const { return *this->ns; }
    operator const TypeVarNames&() const { return *this->ns; }

    bool           empty() const { return this->ns->empty(); }
    size_t         size()  const { return this->ns->size(); }
    const_iterator begin() const { return this->ns->begin(); }
    const_iterator end()   const { return this->ns->end(); }
    const_iterator find (const std::string& n) const { return this->ns->find(n); }
    size_t         count(const std::string& n) const { return this->ns->count(n); }

    // do two types hold one set (not just equal ones)?
    bool sharedWith(const FreeTypeVarNames& rhs) const { return this->ns == rhs.ns; }
    const std::shared_ptr<const TypeVarNames>& shared() const { return this->ns; }
  private:
    std::shared_ptr<const TypeVarNames> ns; // never null
  };
  FreeTypeVarNames freeTVars;
  int tgenCount;

  // improves performance of computing the memory size of a type
  mutable unsigned int memorySize;

  // improves performance of unhiding opaque type aliases
  mutable ptr unaliasedType;

  // improves performance of computing memory alignment
  mutable unsigned int memoryAlignment;

  // improves performance of reducing a type to its representation type.
  // null means not-yet-reduced or reduces-to-itself; only a reduction to a
  // different type is stored. A self-reference would keep the type from ever
  // looking unreferenced to interning's compaction, and a type that reduces to
  // itself finds that out in one case-check anyway, so there is nothing worth
  // storing for it.
  mutable ptr repTypeMemo;

  // improves performance of translating a type to its LLVM form, which record
  // layout asks for once per member at every level of a nested type: without
  // the memo a shared subterm is translated once per path that reaches it, so
  // a type whose structure is a DAG costs what its tree expansion would (a
  // 22-level balanced tuple took 22s to compile, doubling per level).
  //
  // Held as void* so that the language core stays free of LLVM headers. The
  // two entries are the 'asArg' false/true translations, and both are safe to
  // hold for as long as the type lives: LLVM types belong to the one
  // process-wide context (threadSafeContext in util/llvm.H) and are never
  // freed before it.
  mutable void* llvmTypeMemo[2];
};

using MonoTypePtr = MonoType::ptr;
using MonoTypes = std::vector<MonoTypePtr>;

// Types share their sets of free type variable names (MonoType::freeTVars), and
// a set is built only for a type whose parts can't supply one. While one type
// description is decoded, or one type-level application reduced (or all of
// those that one layout or one translation to LLVM types reduces, together with
// what else it builds), the sets built
// may take this much in all (64 bytes and its length for each name in each set),
// and a type that needs more is refused with a std::runtime_error.
//
// Types that are decoded or reduced seldom have type variables at all:
// constructing a compiler (which loads the Prelude) charges nothing, and the
// most that one decode or reduction was charged in a run of the test suite as
// it was before this budget's own tests were added was 325 bytes. The budget has
// room for a type that introduces a type variable at each of about 170 nested
// levels, or at each of 13 levels around 1,000 other names; any number of
// levels can share one set of any size, and that is not charged.
constexpr size_t maxTypeVarSetBytes = 1024 * 1024;

// on the calling thread: how many sets of type variable names have been built
// (not shared), how many names went into them, and the most that was charged
// to one budget
struct TypeVarSetStats {
  size_t sets;
  size_t names;
  size_t maxBytesCharged;
};
TypeVarSetStats typeVarSetStats();

// Reducing a type-level application substitutes its arguments into the body of
// the type function applied, and the work of those substitutions is counted
// against a budget: a unit for each node visited, and more for what a visit
// copies besides (the names in the node, the text of an embedded expression,
// the entries of the substitution itself, the names that a type function
// binds), and a unit for each look at a type in measuring the function body
// and the arguments before the substitution starts. A type whose reduction
// needs more is refused with a std::runtime_error.
//
// The budget belongs to the outermost of these on a thread, and everything
// nested in it draws from it: decoding one type description, one layout
// (sizeOf, alignment, isUnit, and the sizes and offsets that a record or a
// variant works out for itself), one translation to LLVM types (toLLVM,
// together with the sizes it asks for), or else one reduction (repType, one
// step of repTypeStep). A layout or a translation reduces the types it comes
// to one after another, so with a budget for each reduction a type function
// applied to two different types at each of k levels was 2^k budgets.
//
// Measured by logging what each budget had been charged when it finished, over
// one run of the test suite (a Release build on macOS): outside of the tests
// of the bounds on types themselves (the reduction, layout and decode bound
// tests in test/TypeInf.C, and the TypeTranslation tests in test/Codegen.C)
// the most that one budget was charged is 371 units, with every
// compile of the prelude included.
constexpr size_t maxReductionWork = 1000000;

// instrumentation, as typeVarSetStats is: on the calling thread, what was
// charged to the budget that finished last, and the most that was charged to
// any one budget since the thread started (it is never reset)
struct ReductionWorkStats {
  size_t lastCharged;
  size_t maxCharged;
};
ReductionWorkStats reductionWorkStats();

// The scope that holds the budgets above (and the one for sets of type variable
// names, maxTypeVarSetBytes): the outermost one alive on a thread owns them, and
// one made inside it does nothing. It is here for the library's own use, in
// eval/ctype.C (there is no header private to the library to put it in), and is
// not meant for embedders: it has to be a local variable, destroyed on the
// thread that made it, and one held across unrelated work has all of that work
// spend one budget.
//
// The thread remembers the outermost scope by the address of its budgets, so a
// scope has to be left by returning or by an exception. Code that leaves one
// with longjmp (as 'hi' leaves whatever is running when it is interrupted: see
// interruptEval in bin/hi/main.C) leaves the thread pointing at a frame that
// is gone, and later scopes on that thread take themselves to be inside it.
// That was so of a reduction or a decode, and is now so of every layout and
// translation. A thread that has been left that way calls abandonThreadWork
// (lang/threadwork.H) before it uses the library again, as 'hi' does.
class TypeReductionWork {
public:
  TypeReductionWork();
  ~TypeReductionWork();
  TypeReductionWork(const TypeReductionWork&) = delete;
  TypeReductionWork& operator=(const TypeReductionWork&) = delete;
private:
  size_t work;
  size_t typeVarSetBytes;
  bool   outermostWork;
  bool   outermostTypeVarSets;
};

inline std::ostream& operator<<(std::ostream& out, const MonoTypePtr& t) {
  t->show(out);
  return out;
}

// nested environments for types and type predicate resolvers
class TEnv;
using TEnvPtr = std::shared_ptr<TEnv>;

class Unqualifier;
using UnqualifierPtr = std::shared_ptr<Unqualifier>;

class UnqualifierSet;
using UnqualifierSetPtr = std::shared_ptr<UnqualifierSet>;

// counts the changes to any outermost type environment (a variable or a predicate bound or
// unbound), and to the local variables of any other
uint64_t rootEnvChanges();
uint64_t localEnvChanges();

class TEnv {
public:
  TEnv(const TEnvPtr& parent);
  TEnv();

  // a number that no other type environment has had (where an address may be used again)
  uint64_t id() const { return this->uid; }

  // is this a scope within the outermost one?  and if so, the scope that it is in, the
  // types of the variables bound in it (as they are bound, with whatever type variables
  // they have) and how many times one has been bound or unbound
  bool local() const { return this->parent != nullptr; }
  const TEnv* outer() const { return this->parent.get(); }
  void ownTypes(MonoTypes*) const;
  uint64_t bindCount() const { return this->binds; }

  bool hasBinding(const std::string& vname) const;
  bool hasImmediateBinding(const std::string& vname) const;

  // in/out type bindings
  void bind(const std::string& vname, const PolyTypePtr&);
  void bind(const std::string& vname, const QualTypePtr&);
  void bind(const std::string& vname, const MonoTypePtr&);
  void unbind(const std::string& vname);
  PolyTypePtr lookup(const std::string& vname) const;

  // overloading / subtyping
  void bind(const std::string& predName, const UnqualifierPtr& uq);
  UnqualifierPtr lookupUnqualifier(const std::string& predName) const;
  UnqualifierPtr lookupUnqualifier(const ConstraintPtr& cst) const;

  // get access to the parent and root type environment from here
  const TEnvPtr& parentTypeEnv() const;
  TEnv* root();
public:
  // get access to the internal type environment map (should only be used for debugging)
  using PolyTypeEnv = std::map<std::string, PolyTypePtr>;

  PolyTypeEnv typeEnvTable(std::function<std::string const&(std::string const&)> const& = [](std::string const& binding) -> std::string const& { return binding; }) const;
  str::set boundVariables() const;

  using Unqualifiers = std::map<std::string, UnqualifierPtr>;
  const Unqualifiers& unqualifiers() const;
private:
  uint64_t          uid;
  uint64_t          binds = 0;
  void              changed();

  TEnvPtr           parent;
  UnqualifierSetPtr unquals; // non-empty iff parent==0
  PolyTypeEnv       ptenv;

public:
  // pack/unpack opaque type aliases
  void alias(const std::string&, const MonoTypePtr&);
  MonoTypePtr unalias(const std::string&) const;
  bool isOpaqueTypeAlias(const std::string&) const;
private:
  using TypeAliases = std::map<std::string, MonoTypePtr>;
  TypeAliases typeAliases;

public:
  // debug/trace type constraint resolution
  // (normally this isn't needed, but it can help explain cases where resolution diverges)
  bool debugConstraintRefine() const;
  void debugConstraintRefine(bool);
private:
  bool dbgCstRefine;
};

TEnvPtr fnFrame(const TEnvPtr&, const str::seq&, const MonoTypes&);
TEnvPtr bindFrame(const TEnvPtr&, const std::string&, const MonoTypePtr&);
TEnvPtr bindFrame(const TEnvPtr&, const std::string&, const QualTypePtr&);

using TVName = std::string;
using Names = std::vector<TVName>;
using NameSet = std::set<TVName>;
using MonoTypeSubst = std::map<TVName, MonoTypePtr>;

inline MonoTypeSubst substitution(const str::seq& ns, const MonoTypes& ts) {
  MonoTypeSubst s;
  size_t n = std::min<size_t>(ns.size(), ts.size());
  for (size_t i = 0; i < n; ++i) {
    s[ns[i]] = ts[i];
  }
  return s;
}

// determine if a constraint is satisfied/satisfiable in this type environment (or if a sequence of constraints are all satisfied/satisfiable)
// (forward declare the 'definitions' type from expr -- this is a little awkward)
class Expr;
bool satisfied(const UnqualifierPtr&, const TEnvPtr&, const ConstraintPtr&, std::vector<std::pair<std::string, std::shared_ptr<Expr> > >*);
bool satisfied(const TEnvPtr& tenv, const ConstraintPtr& c, std::vector<std::pair<std::string, std::shared_ptr<Expr> > >*);
bool satisfied(const TEnvPtr& tenv, const Constraints& cs, std::vector<std::pair<std::string, std::shared_ptr<Expr> > >*);
bool satisfiable(const UnqualifierPtr&, const TEnvPtr&, const ConstraintPtr&, std::vector<std::pair<std::string, std::shared_ptr<Expr> > >*);
bool satisfiable(const TEnvPtr& tenv, const ConstraintPtr& c, std::vector<std::pair<std::string, std::shared_ptr<Expr> > >*);
bool satisfiable(const TEnvPtr& tenv, const Constraints& cs, std::vector<std::pair<std::string, std::shared_ptr<Expr> > >*);

// a polytype (or type scheme) can describe many types
class PolyType {
public:
  PolyType(size_t vs, const QualTypePtr& qt);
  PolyType(const QualTypePtr& qt);

  size_t typeVariables() const;
  QualTypePtr instantiate() const;

  void show(std::ostream&) const;
  bool operator==(const PolyType& rhs) const;

  // this should only be used if you don't mind capturing bound type variables
  const QualTypePtr& qualtype() const;
private:
  size_t      vs;
  QualTypePtr qt;
};

inline std::ostream& operator<<(std::ostream& out, const PolyTypePtr& t) {
  t->show(out);
  return out;
}

// a qualified type is a monotype with a set of constraints
class QualType {
public:
  QualType(const Constraints& cs, const MonoTypePtr& mt);
  QualType(const MonoTypePtr& mt);

  const Constraints& constraints() const;
  const MonoTypePtr& monoType() const;

  Constraints& constraints();
  void monoType(const MonoTypePtr&);

  void show(std::ostream&) const;
  bool operator==(const QualType& rhs) const;
private:
  Constraints cs;
  MonoTypePtr mt;
};

inline std::ostream& operator<<(std::ostream& out, const QualTypePtr& t) {
  t->show(out);
  return out;
}

// a constraint qualifies types
class Constraint {
public:
  Constraint(const std::string& cat, const MonoTypes& mts);

  // the name of the predicate for this constraint
  std::string name() const;

  // the predicate's arguments
  const MonoTypes& arguments() const;

  // type variable names in/out
  ConstraintPtr instantiate(const MonoTypes& ts) const;
  NameSet tvarNames() const;
  ConstraintPtr substitute(const MonoTypeSubst& s) const;

  // update internally-stored types in-place according to a unification set
  void update(MonoTypeUnifier*);

  // compare/show
  void show(std::ostream&) const;
  bool operator==(const Constraint& rhs) const;

  // are there free variables referenced in this constraint?
  bool hasFreeVariables() const;
private:
  std::string cat;
  MonoTypes   mts;
public:
  // avoid unnecessary satisfied/satisfiable checks
  enum { Unresolved, Satisfied, Unsatisfiable } state;

  // what refining this constraint last came to nothing with (see refine, in typeinf.C):
  // the unifier, the type environment, what the classes and the outermost environments
  // knew, the constraint's arguments and what was known of the types of the local variables
  // in scope
  struct Unrefined {
    uint64_t unifier = 0; // (no unifier has this id)
    uint64_t tenv    = 0;
    uint64_t roots   = 0;
    uint64_t locals  = 0;
    std::pair<uint64_t, uint64_t> classes;
    MonoTypes args;
  };
  Unrefined unrefined;
};

inline std::ostream& operator<<(std::ostream& out, const ConstraintPtr& t) {
  t->show(out);
  return out;
}

// improves performance of case-analysis over MonoType instances (to avoid 'dynamic_cast')
template <typename Case>
  class MonoTypeCase : public MonoType {
  public:
    MonoTypeCase();
  };

// a type treated as primitive (by name)
// may be an "actual primitive" (void, unit, bool, byte, char, int, long, float, double, ...)
// or may be an alias for a composite type
class Prim : public MonoTypeCase<Prim> {
public:
  void show(std::ostream& out) const override;

  const std::string& name() const;
  const MonoTypePtr& representation() const;

  static const int type_case_id = 0;

  static MonoTypePtr make(const std::string&, const MonoTypePtr& t = MonoTypePtr());
private:
  std::string nm;
  MonoTypePtr t;

  friend class MonoType;
  Prim(const std::string&, const MonoTypePtr&);
};

// an opaque pointer to some C++ type
class OpaquePtr : public MonoTypeCase<OpaquePtr> {
public:
  void show(std::ostream& out) const override;

  const std::string& name()               const;
  unsigned int       size()               const;
  bool               storedContiguously() const;

  static const int type_case_id = 1;

  static MonoTypePtr make(const std::string& nm, unsigned int sz, bool scontig = false);
private:
  std::string  nm;
  unsigned int sz;
  bool         scontig;

  friend class MonoType;
  OpaquePtr(const std::string&, unsigned int, bool);
};

// remove the contiguity flag on opaque pointers
MonoTypePtr normIfOpaquePtr(const MonoTypePtr& ty);

// a type variable (may be substituted for some type)
class TVar : public MonoTypeCase<TVar> {
public:
  const std::string& name() const;
  void show(std::ostream& out) const override;

  static const int type_case_id = 2;

  static MonoTypePtr make(const std::string&);
private:
  std::string nm;

  friend class MonoType;
  TVar(const std::string&);
};

// this constructor is ONLY used for polytype instantiation
class TGen : public MonoTypeCase<TGen> {
public:
  int id() const;
  void show(std::ostream& out) const override; // should never be shown

  static const int type_case_id = 3;

  static MonoTypePtr make(int);
private:
  int x;

  friend class MonoType;
  TGen(int);
};

// an array whose length is determined
class FixedArray : public MonoTypeCase<FixedArray> {
public:
  void show(std::ostream& out) const override;

  const MonoTypePtr& type() const;
  const MonoTypePtr& length() const;

  long requireLength() const;

  static const int type_case_id = 4;

  static MonoTypePtr make(const MonoTypePtr& ty, const MonoTypePtr& len);
private:
  MonoTypePtr ty;
  MonoTypePtr len;

  friend class MonoType;
  FixedArray(const MonoTypePtr&, const MonoTypePtr&);
};

// an array whose length is not known at compile-time
class Array : public MonoTypeCase<Array> {
public:
  void show(std::ostream& out) const override;

  const MonoTypePtr& type() const;

  static const int type_case_id = 5;

  static MonoTypePtr make(const MonoTypePtr&);
private:
  MonoTypePtr ty;

  friend class MonoType;
  Array(const MonoTypePtr&);
};

// the 'coproduct' construction (a variant is _one of_ a set of types)
class Variant : public MonoTypeCase<Variant> {
public:
  struct Member {
    Member(const std::string& selector, const MonoTypePtr& type, unsigned int id);
    Member();
    bool operator==(const Member&) const;
    bool operator<(const Member&) const;

    std::string  selector;
    MonoTypePtr  type;
    unsigned int id;
  };
  using Members = std::vector<Member>;

  void show(std::ostream& out) const override;

  // get the first visible member and the type of the 'remainder' of the variant after ignoring the first field
  // (these are used for structural decomposition in generic functions)
  Member headMember() const;
  MonoTypePtr tailType() const;

  const Members& members() const;
  const MonoTypePtr& payload(const std::string& selector) const;
  unsigned int index(const std::string& selector) const;
  unsigned int id(const std::string& selector) const;
  const Member* mmember(const std::string& selector) const;

  // does this variant actually represent a 'sum'?
  bool isSum() const;

  // handle layout logic for variants
  mutable unsigned int payloadSizeM; // cache for 'payloadSize' query

  unsigned int payloadOffset() const;
  unsigned int payloadSize() const;
  unsigned int size() const;

  static const int type_case_id = 6;

  static MonoTypePtr make(const Members&);
  static MonoTypePtr make(const MonoTypePtr& hty, const Members& tty);
  static MonoTypePtr make(const std::string& lbl, const MonoTypePtr& hty, const Members& tty);
private:
  Members ms;

  friend class MonoType;
  Variant(const Members&);
};

// the 'product' construction (a record is _all of_ a set of types)
class Record : public MonoTypeCase<Record> {
public:
  struct Member {
    Member(const std::string& field, const MonoTypePtr& type, int offset = -1);
    Member();
    bool operator==(const Member&) const;
    bool operator<(const Member&) const;

    std::string field;
    MonoTypePtr type;
    int         offset;
  };
  using Members = std::vector<Member>;

  void show(std::ostream& out) const override;

  const Members& members() const;
  const MonoTypePtr& member(const std::string& mn) const;
  unsigned int index(const std::string& mn) const;
  const Member* mmember(const std::string& mn) const;

  // get the first visible member and the type of the 'remainder' of the struct after ignoring the first field
  // (these are used for structural decomposition in generic functions)
  Member headMember() const;
  MonoTypePtr tailType() const;

  // handle alignment determination (with explicit padding added)
  const Members& alignedMembers() const;
  unsigned int alignedIndex(const std::string& mn) const;

  // the amount of contiguous memory used to represent this record
  unsigned int size() const;

  // does this record actually represent a 'tuple'?
  bool isTuple() const;

  // this function must be idempotent
  static Members withExplicitPadding(const Members&, const std::string& pfx = ".p");

  static const int type_case_id = 7;
private:
  Members ms;
  Members ams;

  mutable unsigned int maxFieldAlignmentM;
  unsigned int maxFieldAlignment() const;

  static void showRecord(std::ostream&, const Members&);
  static std::string showRecord(const Members&);

  unsigned int index(const Members& ms, const std::string& mn) const;
public:
  // this function must be idempotent
  static Members withResolvedMemoryLayout(const Members&);

  // constructors
  static MonoTypePtr make(const Members& ms);
  static MonoTypePtr make(const MonoTypePtr& hty, const Members& tty);
  static MonoTypePtr make(const std::string& lbl, const MonoTypePtr& hty, const Members& tty);
private:
  friend class MonoType;
  Record(const Members& ms);
};

// determine type alignment (for efficient/correct access in memory)
unsigned int alignment(const MonoTypePtr&);

// a flat (contextless) function type
class Func : public MonoTypeCase<Func> {
public:
  void show(std::ostream& out) const override;

  const MonoTypePtr& argument() const;
  const MonoTypePtr& result() const;

  // untuples the 'argument' type, for convenience
  MonoTypes parameters() const;

  static const int type_case_id = 8;

  static MonoTypePtr make(const MonoTypePtr&, const MonoTypePtr&);
private:
  MonoTypePtr aty;
  MonoTypePtr rty;

  friend class MonoType;
  Func(const MonoTypePtr&, const MonoTypePtr&);
};

// an abstraction of type structure suitable for unifying otherwise distinct types
class Exists : public MonoTypeCase<Exists> {
public:
  void show(std::ostream& out) const override;

  const std::string& absTypeName() const;
  const MonoTypePtr& absType() const;

  static const int type_case_id = 9;

  static MonoTypePtr make(const std::string& tname, const MonoTypePtr& bty);
private:
  std::string tname;
  MonoTypePtr bty;

  friend class MonoType;
  Exists(const std::string& tname, const MonoTypePtr& bty);
};

// project out of existential types
//
// 'unpackedType' is how an opened package is laid out: the hidden type is replaced
// by a stand-in with the representation that every hidden value has (stored in
// place, and passed by reference). It says nothing about which package was opened,
// so it must not be what an 'unpack' is type-checked with: that is 'openedType' at
// a 'freshHiddenType', an abstract type with the same representation that unifies
// with nothing but itself.
MonoTypePtr unpackedType(const Exists* e);
MonoTypePtr unpackedType(const MonoTypePtr& mty);
QualTypePtr unpackedType(const QualTypePtr& qty);

MonoTypePtr freshHiddenType(const Exists* e);
bool        isHiddenType(const Prim* p);
MonoTypePtr openedType(const Exists* e, const MonoTypePtr& hiddenTy);

// type-level values (the writing is on the wall here -- this is a hack and we are going to need full dependent types)
class TString : public MonoTypeCase<TString> {
public:
  void show(std::ostream& out) const override;

  const std::string& value() const;

  static const int type_case_id = 10;

  static MonoTypePtr make(const std::string&);
private:
  std::string val;

  friend class MonoType;
  TString(const std::string&);
};

class TLong : public MonoTypeCase<TLong> {
public:
  void show(std::ostream& out) const override;

  long value() const;

  static const int type_case_id = 11;

  static MonoTypePtr make(long);
private:
  long x;

  friend class MonoType;
  TLong(long x);
};

// a type-level abstraction
class TAbs : public MonoTypeCase<TAbs> {
public:
  void show(std::ostream&) const override;

  const str::seq&    args() const;
  const MonoTypePtr& body() const;

  static const int type_case_id = 15;

  static MonoTypePtr make(const str::seq&, const MonoTypePtr&);
private:
  str::seq    targns;
  MonoTypePtr b;

  friend class MonoType;
  TAbs(const str::seq&, const MonoTypePtr&);
};

// a type-level application
class TApp : public MonoTypeCase<TApp> {
public:
  void show(std::ostream&) const override;

  const MonoTypePtr& fn() const;
  const MonoTypes&   args() const;

  static const int type_case_id = 12;

  static MonoTypePtr make(const MonoTypePtr&, const MonoTypes&);
private:
  MonoTypePtr f;
  MonoTypes   targs;

  friend class MonoType;
  TApp(const MonoTypePtr&, const MonoTypes&);
};

// a recursive type
class Recursive : public MonoTypeCase<Recursive> {
public:
  void show(std::ostream&) const override;

  const std::string& recTypeName() const;
  const MonoTypePtr& recType() const;

  static const int type_case_id = 13;

  static MonoTypePtr make(const std::string&, const MonoTypePtr&);
private:
  std::string tname;
  MonoTypePtr bty;

  friend class MonoType;
  Recursive(const std::string& tname, const MonoTypePtr& bty);
};

// expressions in types
//  (eventually we will need to eliminate the distinction between types and expressions)
class Expr;
using ExprPtr = std::shared_ptr<Expr>;

class TExpr : public MonoTypeCase<TExpr> {
public:
  void show(std::ostream&) const override;

  // The type's own copy of the expression, which nobody else wrote and which
  // is made without the types that inference annotates. It is the same
  // object whoever asks, in any compiler, so what is annotated on it is not
  // to be compiled from: it is typed (in a copy) where it is used. The one
  // thing that writes to it is TypeOf (lang/preds/typeof.C), which infers its
  // type in place: that annotates every node (also when the inference fails
  // part-way), and rewrites a type that the expression ascribes if it has
  // type variables. See TExpr::make.
  const ExprPtr& expr() const;

  static const int type_case_id = 14;

  static MonoTypePtr make(const ExprPtr&);
private:
  ExprPtr   e;
  MonoTypes ascribed; // (held, not read: see TExpr::make)

  friend class MonoType;
  TExpr(const ExprPtr&, const MonoTypes&);
};

template <typename Case>
  MonoTypeCase<Case>::MonoTypeCase() : MonoType(Case::type_case_id) {
  }

// simplify showing types (with or without simplifying type variable names)
std::string show(const PolyType& e);
std::string show(const PolyType* e);
std::string show(const PolyTypePtr& e);
std::string show(const QualType& e);
std::string show(const QualType* e);
std::string show(const QualTypePtr& e);
std::string show(const Constraint& e);
std::string show(const Constraint* e);
std::string show(const ConstraintPtr& e);
std::string show(const MonoType& e);
std::string show(const MonoType* e);
std::string show(const MonoTypePtr& e);

// what show() prints, for an error message about a type that may have been read
// from a file or a network peer: types are shared, so a small one can stand for
// a term that prints at gigabytes. A term of more than a fixed number of nodes
// is described rather than printed, and a long text is cut short (ending "...")
std::string showBounded(const MonoType* e);
std::string showBounded(const MonoTypePtr& e);
std::string showBounded(const ConstraintPtr& e);

str::seq showNoSimpl(const MonoTypes&);
str::seq showNoSimpl(const Constraints&);
std::string showNoSimpl(const PolyType& e);
std::string showNoSimpl(const PolyType* e);
std::string showNoSimpl(const PolyTypePtr& e);
std::string showNoSimpl(const QualType& e);
std::string showNoSimpl(const QualType* e);
std::string showNoSimpl(const QualTypePtr& e);
std::string showNoSimpl(const Constraint& e);
std::string showNoSimpl(const Constraint* e);
std::string showNoSimpl(const ConstraintPtr& e);
std::string showNoSimpl(const MonoType& e);
std::string showNoSimpl(const MonoType* e);
std::string showNoSimpl(const MonoTypePtr& e);

// 'safely' consume types
//    (if the set of mono types is extended but functions on types aren't extended, it will be a compile-error)
template <typename T>
  struct switchType {
    virtual T with(const Prim*       v) const = 0;
    virtual T with(const OpaquePtr*  v) const = 0;
    virtual T with(const TVar*       v) const = 0;
    virtual T with(const TGen*       v) const = 0;
    virtual T with(const TAbs*       v) const = 0;
    virtual T with(const TApp*       v) const = 0;
    virtual T with(const FixedArray* v) const = 0;
    virtual T with(const Array*      v) const = 0;
    virtual T with(const Variant*    v) const = 0;
    virtual T with(const Record*     v) const = 0;
    virtual T with(const Func*       v) const = 0;
    virtual T with(const Exists*     v) const = 0;
    virtual T with(const Recursive*  v) const = 0;

    virtual T with(const TString* v) const = 0;
    virtual T with(const TLong*   v) const = 0;

    virtual T with(const TExpr*) const = 0;
  };

struct CPtr {
  template <typename T>
    struct as {
      using ty = const T *;
    };
};

struct MPtr {
  template <typename T>
    struct as {
      using ty = T *;
    };
};

template <typename T, typename Ptr, typename PtrC, typename F>
  T switchOfF(Ptr ty, F f) {
    using PrimT = typename PtrC::template as<Prim>::ty;
    using OpaquePtrT = typename PtrC::template as<OpaquePtr>::ty;
    using TVarT = typename PtrC::template as<TVar>::ty;
    using TGenT = typename PtrC::template as<TGen>::ty;
    using TAbsT = typename PtrC::template as<TAbs>::ty;
    using TAppT = typename PtrC::template as<TApp>::ty;
    using FixedArrayT = typename PtrC::template as<FixedArray>::ty;
    using ArrayT = typename PtrC::template as<Array>::ty;
    using VariantT = typename PtrC::template as<Variant>::ty;
    using RecordT = typename PtrC::template as<Record>::ty;
    using FuncT = typename PtrC::template as<Func>::ty;
    using ExistsT = typename PtrC::template as<Exists>::ty;
    using RecursiveT = typename PtrC::template as<Recursive>::ty;
    using TStringT = typename PtrC::template as<TString>::ty;
    using TLongT = typename PtrC::template as<TLong>::ty;
    using TExprT = typename PtrC::template as<TExpr>::ty;

    switch (ty->case_id()) {
    case Prim::type_case_id:
      return f.with(static_cast<PrimT>(ty));
    case OpaquePtr::type_case_id:
      return f.with(static_cast<OpaquePtrT>(ty));
    case TVar::type_case_id:
      return f.with(static_cast<TVarT>(ty));
    case TGen::type_case_id:
      return f.with(static_cast<TGenT>(ty));
    case TAbs::type_case_id:
      return f.with(static_cast<TAbsT>(ty));
    case TApp::type_case_id:
      return f.with(static_cast<TAppT>(ty));
    case FixedArray::type_case_id:
      return f.with(static_cast<FixedArrayT>(ty));
    case Array::type_case_id:
      return f.with(static_cast<ArrayT>(ty));
    case Variant::type_case_id:
      return f.with(static_cast<VariantT>(ty));
    case Record::type_case_id:
      return f.with(static_cast<RecordT>(ty));
    case Func::type_case_id:
      return f.with(static_cast<FuncT>(ty));
    case Exists::type_case_id:
      return f.with(static_cast<ExistsT>(ty));
    case Recursive::type_case_id:
      return f.with(static_cast<RecursiveT>(ty));
    case TString::type_case_id:
      return f.with(static_cast<TStringT>(ty));
    case TLong::type_case_id:
      return f.with(static_cast<TLongT>(ty));
    case TExpr::type_case_id:
      return f.with(static_cast<TExprT>(ty));
    default:
      throw std::runtime_error("Internal error, cannot switch on unknown type: " + show(ty));
    }
  }

template <typename T>
  T switchOf(const MonoType& ty, const switchType<T>& f) {
    return switchOfF< T, const MonoType*, CPtr, const switchType<T>& >(&ty, f);
  }

template <typename T>
  T switchOf(const MonoTypePtr& ty, const switchType<T>& f) {
    return switchOfF< T, const MonoType*, CPtr, const switchType<T>& >(ty.get(), f);
  }

template <typename T>
  std::vector<T> switchOf(const MonoTypes& ts, const switchType<T>& f) {
    std::vector<T> result;
    for (const auto &t : ts) {
      result.push_back(switchOf(t, f));
    }
    return result;
  }

template <typename T>
  T switchOf(const MonoTypes& ts, T s, T (*appendF)(T,T), const switchType<T>& f) {
    for (const auto &t : ts) {
      s = appendF(s, switchOf(t, f));
    }
    return s;
  }

template <typename K, typename T>
  std::vector< std::pair<K, T> > switchOf(const std::vector< std::pair<K, MonoTypePtr> >& kts, const switchType<T>& f) {
    using KT = std::pair<K, T>;
    using KTS = std::vector<KT>;
    KTS r;
    for (typename std::vector< std::pair<K, MonoTypePtr> >::const_iterator kt = kts.begin(); kt != kts.end(); ++kt) {
      r.push_back(KT(kt->first, switchOf(kt->second, f)));
    }
    return r;
  }

template <typename T>
  Variant::Members switchOf(const Variant::Members& ms, const switchType<T>& f) {
    Variant::Members r;
    for (const auto &m : ms) {
      r.push_back(Variant::Member(m.selector, switchOf(m.type, f), m.id));
    }
    return r;
  }

template <typename T>
  Record::Members switchOf(const Record::Members& ms, const switchType<T>& f) {
    Record::Members r;
    for (const auto &m : ms) {
      r.push_back(Record::Member(m.field, switchOf(m.type, f), m.offset));
    }
    return r;
  }

inline MonoTypes selectTypes(const Variant::Members& ms) {
  MonoTypes r;
  for (const auto &m : ms) {
    r.push_back(m.type);
  }
  return r;
}

inline str::seq selectNames(const Variant::Members& ms) {
  str::seq r;
  for (const auto& m : ms) {
    r.push_back(m.selector);
  }
  return r;
}

inline MonoTypes selectTypes(const Record::Members& ms) {
  MonoTypes r;
  for (const auto &m : ms) {
    r.push_back(m.type);
  }
  return r;
}

inline str::seq selectNames(const Record::Members& ms) {
  str::seq r;
  for (const auto& m : ms) {
    r.push_back(m.field);
  }
  return r;
}

// walk a type structure for a side-effect (override any part to do per-constructor walks)
struct walkTy : public switchType<UnitV> {
  UnitV with(const Prim*       v) const override;
  UnitV with(const OpaquePtr*  v) const override;
  UnitV with(const TVar*       v) const override;
  UnitV with(const TGen*       v) const override;
  UnitV with(const TAbs*       v) const override;
  UnitV with(const TApp*       v) const override;
  UnitV with(const FixedArray* v) const override;
  UnitV with(const Array*      v) const override;
  UnitV with(const Variant*    v) const override;
  UnitV with(const Record*     v) const override;
  UnitV with(const Func*       v) const override;
  UnitV with(const Exists*     v) const override;
  UnitV with(const Recursive*  v) const override;
  UnitV with(const TString*    v) const override;
  UnitV with(const TLong*      v) const override;
  UnitV with(const TExpr*      v) const override;
};

// copy a type structure entirely (override any part to do a partial 'Type -> Type' transform)
struct switchTyFn : public switchType<MonoTypePtr> {
  MonoTypePtr with(const Prim*       v) const override;
  MonoTypePtr with(const OpaquePtr*  v) const override;
  MonoTypePtr with(const TVar*       v) const override;
  MonoTypePtr with(const TGen*       v) const override;
  MonoTypePtr with(const TAbs*       v) const override;
  MonoTypePtr with(const TApp*       v) const override;
  MonoTypePtr with(const FixedArray* v) const override;
  MonoTypePtr with(const Array*      v) const override;
  MonoTypePtr with(const Variant*    v) const override;
  MonoTypePtr with(const Record*     v) const override;
  MonoTypePtr with(const Func*       v) const override;
  MonoTypePtr with(const Exists*     v) const override;
  MonoTypePtr with(const Recursive*  v) const override;

  // bleh
  MonoTypePtr with(const TString* v) const override;
  MonoTypePtr with(const TLong*   v) const override;

  // not quite as bleh
  MonoTypePtr with(const TExpr*) const override;
};

MonoTypePtr clone(const MonoTypePtr&);
MonoTypePtr clone(const MonoType*);
MonoTypePtr clone(const MonoType&);

QualTypePtr cloneP(const QualTypePtr& p);
MonoTypePtr cloneP(const MonoTypePtr& p);

// simplify working with record types
QualTypePtr lookupFieldType(const QualTypePtr& qt, const std::string& fieldName);
MonoTypePtr lookupFieldType(const MonoTypePtr& mt, const std::string& fieldName);

// join two sets of constraints together (eliminating redundant constraints)
Constraints mergeConstraints(const Constraints& lhs, const Constraints& rhs);
void mergeConstraints(const Constraints& fcs, Constraints* tcs);

// polytype / gen utilities
MonoTypes tgens(int vs);
int tgenSize(const MonoTypePtr& mt);
int tgenSize(const MonoTypes& mts);
[[noreturn]] int tgenSize(const Constraints& cs);
int tgenSize(const ConstraintPtr& c);
[[noreturn]] int tgenSize(const QualTypePtr& qt);

using TGenVarSet = std::set<int>;
TGenVarSet tgenVars(const MonoTypePtr&);

TVName        canonicalName(int v);

// the renaming of a set of type variable names to canonical names (a, b, ...,
// z, t0, t1, ...). Prefer simplifyVarNames, which makes and applies it. A
// canonical name can be one of the names being renamed, so the renaming must be
// applied in one simultaneous step, with substituteStep: applied to its fixed
// point with substitute(), it takes distinct variables to one name and recurs
// once per name along a run of such names.
MonoTypeSubst canonicalNameSubst(const NameSet& ns);
TVName        freshName();

// A local variable is compiled under a name that no program can write (see hideLocalNames in lang/expr.H).
//   hiddenVarName  : the name that a variable written as 'vn' is compiled under
//   writtenVarName : the name that a variable was written with (for anything shown to a person)
//   isWrittenVarName : could a program have written this name? (the compiler's own names start with '.')
std::string hiddenVarName(const std::string& vn);
std::string writtenVarName(const std::string& vn);
bool        isWrittenVarName(const std::string& vn);
Names         freshNames(int vs);
MonoTypePtr   freshTypeVar();
MonoTypes     freshTypeVars(int vs);
MonoTypes     typeVars(const Names& ns);

MonoTypes     freshen(const MonoTypes&);
ConstraintPtr freshen(const ConstraintPtr&);
Constraints   freshen(const Constraints& cs);

QualTypePtr   instantiate(int vs, const QualTypePtr& scheme);
Constraints   instantiate(int vs, const Constraints& cs);
ConstraintPtr instantiate(int vs, const ConstraintPtr& c);
MonoTypePtr   instantiate(int vs, const MonoTypePtr& mt);
MonoTypes     instantiate(int vs, const MonoTypes& ts);
QualTypePtr   instantiate(const Names& ns, const QualTypePtr& scheme);
Constraints   instantiate(const Names& ns, const Constraints& cs);
ConstraintPtr instantiate(const Names& ns, const ConstraintPtr& c);
MonoTypePtr   instantiate(const Names& ns, const MonoTypePtr& mt);
MonoTypes     instantiate(const Names& ns, const MonoTypes& ts);
QualTypePtr   instantiate(const MonoTypes& ts, const QualTypePtr& scheme);
Constraints   instantiate(const MonoTypes& ts, const Constraints& cs);
ConstraintPtr instantiate(const MonoTypes& ts, const ConstraintPtr& c);
MonoTypePtr   instantiate(const MonoTypes& ts, const MonoTypePtr& mt);
MonoTypes     instantiate(const MonoTypes& ts, const MonoTypes& sts);

NameSet tvarNames(const QualTypePtr& qt);
NameSet tvarNames(const Constraints& cs);
NameSet tvarNames(const ConstraintPtr& c);
NameSet tvarNames(const MonoTypePtr& mt);
NameSet tvarNames(const MonoType& mt);
NameSet tvarNames(const MonoTypes&   mts);
void tvarNames(const QualTypePtr& qt,  NameSet* out);
void tvarNames(const Constraints& cs,  NameSet* out);
void tvarNames(const ConstraintPtr& c, NameSet* out);
void tvarNames(const MonoTypePtr& mt,  NameSet* out);
void tvarNames(const MonoType& mt,     NameSet* out);
void tvarNames(const MonoTypes& mts,   NameSet* out);

bool isFreeVarNameIn(const TVName&, const MonoTypePtr&);
bool isFreeVarNameIn(const TVName&, const MonoTypes&);

bool hasFreeVariables(const QualTypePtr&);
bool hasFreeVariables(const Constraints&);
bool hasFreeVariables(const ConstraintPtr&);
bool hasFreeVariables(const MonoTypePtr&);
bool hasFreeVariables(const MonoTypes&);

// does this type carry an expression (a TExpr node) anywhere inside it?
// A type description decoded from an untrusted source can: the decoder
// accepts a whole serialized expression tree inside a type. A consumer that
// will hand the type to the compiler, and has no use for quoted expressions,
// checks this and refuses (hog's log-session init message is one).
bool embedsExpression(const MonoTypePtr&);

// the number of nodes in the term that a type stands for, or 'limit' if it has
// at least that many. Types are shared, so the term can be exponentially larger
// than the type; the count is remembered for each shared type as it is taken,
// and costs what the type does.
size_t typeTermSize(const MonoTypePtr&, size_t limit);

// the most nodes that the term of a type alias may have: as it is defined,
// and as it is applied to arguments (see cc::replaceTypeAliases)
const size_t maxTypeAliasExpansionSize = 100000;

// is this type more than a description of plain data? If it is, what was
// found is named (as in "a file reference"); if not, the result is empty.
//
// A consumer that takes values off a wire by a type description that came
// with them (hog reads a producer's transactions this way, and stores them in
// a file that says they have that type) can only do that for records,
// variants and arrays of primitive values. A decoded description can also say:
//  * a record field or variant constructor hidden by head/tail deconstruction
//    (named with the ".p" prefix). The memory layout counts such a member, but
//    instances that walk a type by head and tail never see it, so a reader
//    derived that way accounts for fewer bytes than the value has
//  * a file reference, which is a number to whoever stores it and a value of
//    any type at all to whoever loads it from the file
//  * a function, an existential type, a recursive type or an opaque C++
//    type, whose values are addresses in the memory of one process
//  * a type variable (free, or the index of a quantified one), which no value
//    has a layout for, wherever it is -- the body of a type function included,
//    though a type function counts as having no type variables
//  * a type function, or an application of anything but a named type function
//    (a primitive whose representation is one, as 'penum' has) to as many
//    arguments as it takes. Such an application is laid out as what it reduces
//    to, so the function's body is looked at, with its argument names standing
//    for types there
// Types with type variables are what the budget maxTypeVarSetBytes is for, so a
// consumer that reads many descriptions and refuses these is left with the
// sets that the bodies of named type functions need for their own argument
// names, each description still within that budget.
// The representations of named types are looked at as well.
std::string whyNotPlainData(const MonoTypePtr&);

void show(const MonoTypeSubst& s, std::ostream& out);
std::string show(const MonoTypeSubst& s);

QualTypePtr   substitute(const MonoTypeSubst& s, const QualTypePtr& qt);
Constraints   substitute(const MonoTypeSubst& s, const Constraints& cs);
ConstraintPtr substitute(const MonoTypeSubst& s, const ConstraintPtr& p);
MonoTypePtr   substitute(const MonoTypeSubst& s, const MonoType& mt);
MonoTypePtr   substitute(const MonoTypeSubst& s, const MonoTypePtr& mt);
MonoTypes     substitute(const MonoTypeSubst& s, const MonoTypes& ts);

// one simultaneous step of a substitution: each variable is replaced by what
// the substitution has for it, and the replacement is not substituted into
MonoTypePtr   substituteStep(const MonoTypeSubst& s, const MonoTypePtr& mt);
MonoTypePtr   substituteStep(const MonoTypeSubst& s, const MonoType& mt);
MonoTypes     substituteStep(const MonoTypeSubst& s, const MonoTypes& ts);
ConstraintPtr substituteStep(const MonoTypeSubst& s, const ConstraintPtr& p);
Constraints   substituteStep(const MonoTypeSubst& s, const Constraints& cs);
QualTypePtr   substituteStep(const MonoTypeSubst& s, const QualTypePtr& qt);

PolyTypePtr generalize(const QualTypePtr& qt);

QualTypePtr   simplifyVarNames(const PolyType&);
QualTypePtr   simplifyVarNames(const PolyTypePtr&);
ConstraintPtr simplifyVarNames(const Constraint&);
ConstraintPtr simplifyVarNames(const ConstraintPtr&);
QualTypePtr   simplifyVarNames(const QualType&);
QualTypePtr   simplifyVarNames(const QualTypePtr&);
MonoTypePtr   simplifyVarNames(const MonoType&);
MonoTypePtr   simplifyVarNames(const MonoTypePtr&);
MonoTypes     simplifyVarNames(const MonoTypes& mts);

// determine a single step of type alias removal (or the identity function at types that are already representation-determined)
MonoTypePtr repTypeStep(const MonoTypePtr&);

// forget type aliases, determine a final reduced representation type (the fixed point of repTypeStep)
MonoTypePtr repType(const MonoTypePtr&);

// apply a type function to arguments, as one step of reducing the application
// 'app' (named in the error if a bound is reached): the arguments are put in
// place of the function's argument names in its body, within the bounds on
// work (maxReductionWork), on nesting, and on the sets of type variable names
// built (maxTypeVarSetBytes): those of the reduction that this is a step of,
// or its own if it is made with no reduction around it. Unless
// 'transitive' is false, an argument is itself substituted into where it is
// put (as substitute does, and substituteStep does not).
//
// This is declared here for eval/ctype.C, which reduces applications as it
// translates them (there is no header private to the library to put it in);
// repType and repTypeStep are what to call otherwise. 'tf' and 'app' must not
// be null (std::runtime_error if one is). The arguments need not be as many
// as the function takes: they stand for the first of its argument names, or
// the first of them do, as reduction has always had it (a function given too
// few arguments keeps the rest of its names as variables in the result).
MonoTypePtr applyTypeFnWithinBounds(const TAbs* tf, const MonoTypes& args, const MonoType* app, bool transitive = true);

// simplify working with type structures lifting of C++ types
inline MonoTypePtr primty(const char* x) {
  return Prim::make(x);
}

inline MonoTypePtr primty(const char* x, const MonoTypePtr& aty) {
  return Prim::make(x, aty);
}

inline QualTypePtr qualtype(const Constraints& cs, const MonoTypePtr& p) {
  return std::make_shared<QualType>(cs, p);
}

inline QualTypePtr qualtype(const Constraints& cs, MonoType* mt) {
  return qualtype(cs, MonoTypePtr(mt));
}

inline QualTypePtr qualtype(const MonoTypePtr& p) {
  return std::make_shared<QualType>(p);
}

inline QualTypePtr qualtype(MonoType* mt) {
  return std::make_shared<QualType>(MonoTypePtr(mt));
}

inline QualTypePtr qualtype(const char* x) {
  return qualtype(primty(x));
}

inline PolyTypePtr polytype(int tvs, const QualTypePtr& qt) {
  return std::make_shared<PolyType>(tvs, qt);
}

inline PolyTypePtr polytype(const QualTypePtr& qt) {
  return std::make_shared<PolyType>(qt);
}

inline PolyTypePtr polytype(const MonoTypePtr& p) {
  return polytype(qualtype(p));
}

inline PolyTypePtr polytype(MonoType* mt) {
  return polytype(MonoTypePtr(mt));
}

inline PolyTypePtr polytype(const char* x) {
  return polytype(primty(x));
}

inline MonoTypePtr tgen(int i) {
  return TGen::make(i);
}

inline MonoTypePtr tvar(const std::string& vn) {
  return TVar::make(vn);
}

inline MonoTypePtr tstring(const std::string& x) {
  return TString::make(x);
}

inline MonoTypePtr tuplety(const MonoTypes& mtys = MonoTypes()) {
  if (mtys.empty()) {
    return primty("unit");
  } else {
    Record::Members ms;
    for (unsigned int i = 0; i < mtys.size(); ++i) {
      ms.push_back(Record::Member(".f" + str::from(i), mtys[i]));
    }
    return Record::make(ms);
  }
}

inline MonoTypePtr sumtype(const MonoTypePtr& t0, const MonoTypePtr& t1) {
  Variant::Members ms;
  ms.push_back(Variant::Member(".f0", t0, 0));
  ms.push_back(Variant::Member(".f1", t1, 1));
  return Variant::make(ms);
}

inline MonoTypePtr maybety(const MonoTypePtr& t) {
  return sumtype(primty("unit"), t);
}

inline MonoTypePtr isMaybe(const MonoTypePtr& t) {
  if (const Variant* vt = is<Variant>(t)) {
    const Variant::Members& ms = vt->members();
    if (ms.size() == 2 && ms[0].selector == ".f0" && ms[1].selector == ".f1" && ms[0].type == primty("unit")) {
      return ms[1].type;
    }
  }
  return MonoTypePtr();
}

inline MonoTypePtr tstrings(const std::vector<std::string>& xs) {
  MonoTypes ts;
  for (const auto& x : xs) {
    ts.push_back(tstring(x));
  }
  return tuplety(ts);
}

inline MonoTypePtr functy(const MonoTypePtr& aty, const MonoTypePtr& rty) {
  return Func::make(aty, rty);
}

inline MonoTypePtr functy(const MonoTypes& atys, const MonoTypePtr& rty) {
  if (atys.empty()) {
    return Func::make(tuplety(list(tuplety())), rty);
  } else {
    return Func::make(tuplety(atys), rty);
  }
}

inline MonoTypePtr closty(const MonoTypePtr& aty, const MonoTypePtr& rty) {
  return Exists::make("E", tuplety(list(functy(tuplety(list(tvar("E"), aty)), rty), tvar("E"))));
}

inline MonoTypePtr closty(const MonoTypes& atys, const MonoTypePtr& rty) {
  return Exists::make("E", tuplety(list(functy(tuplety(cons(tvar("E"), atys)), rty), tvar("E"))));
}

inline MonoTypePtr tabs(const str::seq& tns, const MonoTypePtr& body) {
  return TAbs::make(tns, body);
}

inline MonoTypePtr tapp(const MonoTypePtr& f, const MonoTypes& args) {
  return TApp::make(f, args);
}

inline MonoTypePtr tlong(long x) {
  return TLong::make(x);
}

inline MonoTypePtr texpr(const ExprPtr& x) {
  return TExpr::make(x);
}

bool isMonoSingular(const MonoType&);
bool isMonoSingular(const MonoType*);
bool isMonoSingular(const MonoTypePtr&);
bool isMonoSingular(const QualTypePtr&);
bool isMonotype(const QualTypePtr& qt);
bool isMonotype(const PolyTypePtr& pt);
MonoTypePtr requireMonotype(const QualTypePtr& qt);
MonoTypePtr requireMonotype(const PolyTypePtr& pt);
MonoTypes requireMonotype(const PolyTypes& pts);

inline MonoTypePtr arrayty(const MonoTypePtr& ty, size_t n) {
  return FixedArray::make(ty, tlong(n));
}

inline MonoTypePtr arrayty(const MonoTypePtr& ty) {
  return Array::make(ty);
}

template <typename T>
  MonoTypePtr opaqueptr(bool insertcontig) {
    return OpaquePtr::make(str::demangle<T>(), insertcontig ? sizeof(T) : 0, insertcontig);
  }

inline bool isVoid(const MonoTypePtr& t) {
  if (Prim* pt = is<Prim>(t)) {
    return pt->name() == "void";
  } else {
    return false;
  }
}

// determine the size of monotypes
unsigned int sizeOf(const MonoTypePtr& mt);

// What sizeOf throws for a type that has no size because of what it is: a type
// variable or a polytype argument, a type function, a primitive or an
// application that nothing gives a size to, an array whose length is not a
// number yet, a record whose offsets have not been determined. Whether a type
// has such a part where its size depends on it is a function of the type alone.
//
// Every other failure to size a type is a plain std::runtime_error: a bound
// that was reached (the nesting of a layout, the steps, nesting or work of a
// reduction, the sets of type variable names built) or a size that can't be
// represented. Whether a bound is reached is not a function of the type: it
// depends on what is under way around the question and on what has been sized
// before (sizes and reductions are remembered as they are finished, so an
// attempt that runs out gets further the next time).
class type_has_no_size : public std::runtime_error {
public:
  explicit type_has_no_size(const std::string& msg) : std::runtime_error(msg) { }
};

// a type is equivalent to unit if its size is 0
//
// The compiler asks this of one type at more than one moment and leaves unit
// values out by the answer (a parameter where a function is defined, the
// argument where it is called, a field where a record is built and where it is
// read), so the answers for a type have to agree: every answer given for a type
// in a process is the same, or else the question throws. 'true' is given only
// for a size of 0 that was worked out, and that is remembered on the type.
// 'false' is given only for a size that was worked out, or for a type with no
// size (type_has_no_size, "not unit yet": a type with a type variable in it is
// asked about while types are inferred). A type with a type variable in it can
// still have a size, where the size does not depend on the variable (an array
// '[a]' is a pointer, 'quote a' is nothing); a record has none until its
// offsets are determined, which is when every member's type is known unless
// it was made with its offsets given. A type that could not be sized for any
// other reason has not been decided, and the exception is the caller's.
inline bool isUnit(const MonoTypePtr& t) {
  try {
    return sizeOf(t) == 0;
  } catch (const type_has_no_size&) {
    return false;
  }
}

// does this string refer to a named primitive type?
bool isPrimName(const std::string& tn);

// unroll a recursive type
MonoTypePtr unroll(const MonoTypePtr&);

// support an efficient binary codec for type descriptions
void encode(const QualTypePtr&, std::ostream&);
void encode(const MonoTypePtr&, std::ostream&);

void decode(QualTypePtr*, std::istream&);
void decode(MonoTypePtr*, std::istream&);

void        encode(const QualTypePtr&, std::vector<unsigned char>*);
void        encode(const MonoTypePtr&, std::vector<unsigned char>*);
MonoTypePtr decode(const std::vector<unsigned char>& in);
MonoTypePtr decode(const unsigned char* b, const unsigned char* e);

// open all opaque type aliases
MonoTypePtr unalias(const MonoTypePtr&);

// record type constructors
template <typename ... Xs>
  struct accumRecTy {
    static void accum(Record::Members*) {
    }
  };

template <typename ... Xs>
  struct accumRecTy<const char*, MonoTypePtr, Xs...> {
    static void accum(Record::Members* r, const char* n, const MonoTypePtr& t, Xs ... xs) {
      r->push_back(Record::Member(n, t));
      accumRecTy<Xs...>::accum(r, xs...);
    }
  };

template <typename ... Xs>
  inline MonoTypePtr makeRecordType(Xs ... xs) {
    Record::Members ms;
    accumRecTy<Xs...>::accum(&ms, xs...);
    return Record::make(ms);
  }


// some temporary abstraction/hacking on the way to fully general type constructor form
inline MonoTypePtr fnresult(const MonoTypePtr& fty) {
  if (const Func* f = is<Func>(fty)) {
    return f->result();
  } else if (const TApp* fa = is<TApp>(fty)) {
    if (const Prim* fn = is<Prim>(fa->fn())) {
      if (fn->name() == "->" && fa->args().size() == 2) {
        return fa->args()[1];
      }
    }
  }

  throw std::runtime_error("Expected function type: " + show(fty));
}

// release the memo entries for types nothing else holds. This takes the
// compiler lock (hlock, eval/hlock.H), so it waits for a compile in progress
// on any other thread to finish first
void compactMTypeMemory();

// compact the type memo when the enclosing scope ends, however it ends: for
// code that decodes types it may not keep -- a request handler, say -- so that
// the types a rejected input interned are released on the failure path as
// well as on success
class CompactMTypeMemoryAtExit {
public:
  explicit CompactMTypeMemoryAtExit(bool armed = true) : armed(armed) { }
  ~CompactMTypeMemoryAtExit() { if (this->armed) { compactMTypeMemory(); } }
  CompactMTypeMemoryAtExit(const CompactMTypeMemoryAtExit&) = delete;
  CompactMTypeMemoryAtExit& operator=(const CompactMTypeMemoryAtExit&) = delete;
private:
  bool armed;
};

// shorthand for making file ref types
MonoTypePtr fileRefTy(const MonoTypePtr&, const MonoTypePtr&);
MonoTypePtr fileRefTy(const MonoTypePtr&);

// hash record and variant members
template <>
  struct genHash<Record::Member> {
    inline size_t operator()(const Record::Member& x) const {
      using RMTup = std::tuple<std::string, MonoTypePtr, unsigned int>;
      static genHash<RMTup> h;
      return h(RMTup(x.field, x.type, x.offset));
    }
  };
template <>
  struct genHash<Variant::Member> {
    inline size_t operator()(const Variant::Member& x) const {
      using VMTup = std::tuple<std::string, MonoTypePtr, unsigned int>;
      static genHash<VMTup> h;
      return h(VMTup(x.selector, x.type, x.id));
    }
  };
template <>
  struct genHash<MonoTypePtr> {
    inline size_t operator()(const MonoTypePtr& x) const {
      static std::hash<void*> h;
      return h(rcast<void*>(x.get()));
    }
  };

}

#endif

