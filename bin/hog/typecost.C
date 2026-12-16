#include "typecost.H"

#include <algorithm>
#include <limits>
#include <map>
#include <stdexcept>
#include <unordered_map>

using namespace hobbes;

namespace hog {

namespace {

class cost_limit_error : public std::runtime_error {
public:
  cost_limit_error() : std::runtime_error("type cost limit") { }
};

// adds the cost of a type to 'total', and answers how deep it nests
//
// Every call adds at least one unit or finds a type it has already charged for,
// and it stops as soon as the limit is passed, so it does no more work than the
// limit and the edges of the type it is given allow. It recurs as deep as the
// type nests, which the type decoder bounds (maxDecodeNesting).
class chargeType : public switchType<uint64_t> {
public:
  using Depths = std::unordered_map<MonoTypePtr, uint64_t>;

  chargeType(uint64_t* total, uint64_t limit, Depths* depths) : total(total), limit(limit), depths(depths) { }

  uint64_t charge(const MonoTypePtr& t) const {
    auto d = this->depths->find(t);
    if (d != this->depths->end()) {
      return d->second;
    }
    const uint64_t depth = switchOf(t, *this);
    (*this->depths)[t] = depth;
    return depth;
  }

  // (a named type stands for what it names)
  uint64_t with(const Prim* v) const override {
    add(1);
    return v->representation() ? charge(v->representation()) : 1;
  }
  uint64_t with(const OpaquePtr*) const override { return leaf(); }
  uint64_t with(const TVar*)      const override { return leaf(); }
  uint64_t with(const TGen*)      const override { return leaf(); }
  uint64_t with(const TString*)   const override { return leaf(); }
  uint64_t with(const TLong*)     const override { return leaf(); }
  uint64_t with(const TExpr*)     const override { return leaf(); }

  uint64_t with(const TAbs* v) const override { return level(charge(v->body())); }

  uint64_t with(const TApp* v) const override {
    uint64_t argDepth = 0;
    for (const auto& a : v->args()) {
      argDepth = std::max(argDepth, charge(a));
    }

    // what the function makes of these arguments is a type of its own, so its
    // body is charged afresh for each distinct application
    const auto* fn = is<Prim>(v->fn());
    if (fn != nullptr && fn->representation()) {
      Depths body;
      return level(argDepth + chargeType(this->total, this->limit, &body).charge(fn->representation()));
    }
    return level(std::max(argDepth, charge(v->fn())));
  }

  uint64_t with(const FixedArray* v) const override { return level(std::max(charge(v->type()), charge(v->length()))); }
  uint64_t with(const Array*      v) const override { return level(charge(v->type())); }
  uint64_t with(const Func*       v) const override { return level(std::max(charge(v->argument()), charge(v->result()))); }
  uint64_t with(const Exists*     v) const override { return level(charge(v->absType())); }
  uint64_t with(const Recursive*  v) const override { return level(charge(v->recType())); }

  uint64_t with(const Variant* v) const override {
    const uint64_t n = v->members().size();
    if (std::all_of(v->members().begin(), v->members().end(), [](const Variant::Member& m) { return isUnit(m.type); })) {
      add(n / 4 + n * n / 512 + ofNames(v->members(), [](const Variant::Member& m) { return m.selector.size(); }));
      return level(0);
    }
    add(n * n / 64);
    return members(v->members(), [](const Variant::Member& m) { return m.selector.size(); });
  }
  uint64_t with(const Record* v) const override { return members(v->members(), [](const Record::Member& m) { return m.field.size(); }); }
private:
  uint64_t* total;
  uint64_t  limit;
  Depths*   depths;

  void add(uint64_t n) const {
    *this->total += n;
    if (*this->total > this->limit) {
      throw cost_limit_error();
    }
  }

  uint64_t leaf() const {
    add(1);
    return 1;
  }

  // one more level around something 'depth' deep
  uint64_t level(uint64_t depth) const {
    add(2 + depth / 8);
    return depth + 1;
  }

  // (the names are in a description that fits in a segment, so this doesn't wrap)
  template <typename Members, typename NameSize>
  static uint64_t ofNames(const Members& ms, const NameSize& nameSize) {
    uint64_t bytes = 0;
    for (const auto& m : ms) {
      bytes += nameSize(m);
    }
    return ms.size() * bytes / 16384;
  }

  template <typename Members, typename NameSize>
  uint64_t members(const Members& ms, const NameSize& nameSize) const {
    const uint64_t n = ms.size();
    add(n + n * n / 128 + ofNames(ms, nameSize));

    uint64_t depth = 0;
    for (const auto& m : ms) {
      depth = std::max(depth, charge(m.type));
    }
    return level(depth);
  }
};

// how many bytes of a value the model for compressing it describes (the UCModel
// instances in boot/zstorage.hob)
//
// The count for a type is worked out once, however often the type appears, and
// never goes past 'most' (a type can have more parts, written out, than any
// number counts). It recurs on the depth of the type, which checkStatementType
// (session.H) has bounded by the time that this is asked.
class ModelledBytes {
public:
  uint64_t in(const MonoTypePtr& t) {
    const auto s = this->seen.find(t);
    if (s != this->seen.end()) {
      return s->second;
    }
    const MonoTypePtr rt = repType(t);

    uint64_t n = 0;
    if (const auto* a = is<Array>(rt)) {
      n = add(sizeof(long), in(a->type()));
    } else if (const auto* fa = is<FixedArray>(rt)) {
      n = add(sizeof(long), in(fa->type()));
    } else if (const auto* r = is<Record>(rt)) {
      for (const auto& m : r->members()) {
        n = add(n, in(m.type));
      }
    } else if (const auto* v = is<Variant>(rt)) {
      // (a symbol for each constructor, of the 256 that the model of a byte has)
      n = 1 + v->members().size() / 256;
      for (const auto& m : v->members()) {
        n = add(n, in(m.type));
      }
    } else if (is<Prim>(rt) != nullptr) {
      n = sizeOf(rt);
    }
    this->seen[t] = n;
    return n;
  }
private:
  static constexpr uint64_t most = std::numeric_limits<uint64_t>::max() / 2; // (adding two of these doesn't wrap)

  TypeReductionWork               work;
  std::map<MonoTypePtr, uint64_t> seen;

  static uint64_t add(uint64_t x, uint64_t y) { return (x + y > most) ? most : x + y; }
};

}

void CompileCost::refuse(const std::string& name) const {
  throw std::runtime_error(
    "rejected log session: the first " + std::to_string(this->statements) + " statements (up to '" + name + "') have types that would take too long to prepare for " +
    (this->compressed ? "and to make compression models of " : "") +
    "(an estimated cost of more than " + std::to_string(this->limit) + ", see hog --max-session-cost)"
  );
}

void CompileCost::addDescription(const std::string& name, size_t n) {
  // (n * n / 1024 for the n statements so far, as it grows)
  const uint64_t k = ++this->statements;
  this->total += 1 + (k * k / 1024 - (k - 1) * (k - 1) / 1024) + n / 1024;
  if (this->total > this->limit) {
    refuse(name);
  }
}

void CompileCost::addStatement(const std::string& name, const MonoTypePtr& t) {
  try {
    chargeType(&this->total, this->limit, &this->depths).charge(t);

    // (a series has its own models, whatever others store)
    if (this->compressed) {
      const uint64_t models = ModelledBytes().in(t) / 4;
      if (models > this->limit - this->total) {
        throw cost_limit_error();
      }
      this->total += models;
    }
  } catch (const cost_limit_error&) {
    refuse(name);
  }
}

}

