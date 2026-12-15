
#include <hobbes/lang/typemap.H>

namespace hobbes {

// The order of types is worked out as a three-way comparison, so that each
// pair of parts is looked into once. Asking "is the left less?" and then "is
// the right less?" of every pair of parts, each of which asks the same of its
// own parts, made one comparison of two types nested n deep take on the order
// of n*n steps (and 2^n where neither answer was yes), with the depth chosen
// by whoever described the types.
static int compareTypes(const MonoTypePtr&, const MonoTypePtr&); // <0, 0, >0

template <typename T>
  static int compareValues(const T& lhs, const T& rhs) {
    return (lhs < rhs) ? -1 : ((rhs < lhs) ? 1 : 0);
  }

static int compareNames(const std::string& lhs, const std::string& rhs) {
  const int c = lhs.compare(rhs);
  return (c < 0) ? -1 : ((c > 0) ? 1 : 0);
}

struct mtyCmp : public switchType<int> {
  const MonoTypePtr& rhs;
  mtyCmp(const MonoTypePtr& rhs) : rhs(rhs) { }
  template <typename T>
    const T* right() const {
      const T* r = is<T>(this->rhs);
      if (!r) {
        throw std::runtime_error("Internal error, type IDs must be out of sequence");
      }
      return r;
    }

  // A named type is its name and its representation: Prim::make interns on
  // both, and a binary type description can attach any representation to any
  // name. Ordered by name alone, every type of one name was the same key, and
  // the class instance generated for one of them was found for the others --
  // code compiled for one layout, run on a value of another.
  int with(const Prim* v) const override {
    const auto* r = right<Prim>();

    if (int c = compareNames(v->name(), r->name())) {
      return c;
    } else if (!v->representation() || !r->representation()) {
      return compareValues(static_cast<bool>(v->representation()), static_cast<bool>(r->representation()));
    } else {
      return compareTypes(v->representation(), r->representation());
    }
  }

  int with(const TVar*    v) const override { return compareNames(v->name(), right<TVar>()->name()); }
  int with(const TGen*    v) const override { return compareValues(v->id(), right<TGen>()->id()); }
  int with(const Array*   v) const override { return compareTypes(v->type(), right<Array>()->type()); }
  int with(const TString* v) const override { return compareNames(v->value(), right<TString>()->value()); }
  int with(const TLong*   v) const override { return compareValues(v->value(), right<TLong>()->value()); }

  int with(const TAbs* v) const override {
    if (int c = compareValues(v->args(), right<TAbs>()->args())) {
      return c;
    } else {
      return compareTypes(v->body(), right<TAbs>()->body());
    }
  }

  int with(const TApp* v) const override {
    const MonoTypes& largs = v->args();
    const MonoTypes& rargs = right<TApp>()->args();

    if (int c = compareTypes(v->fn(), right<TApp>()->fn())) {
      return c;
    } else if (largs.size() != rargs.size()) {
      return compareValues(largs.size(), rargs.size());
    } else {
      for (size_t i = 0; i < largs.size(); ++i) {
        if (int ac = compareTypes(largs[i], rargs[i])) {
          return ac;
        }
      }
      return 0;
    }
  }

  int with(const OpaquePtr* v) const override {
    const auto* r = right<OpaquePtr>();

    if (int c = compareNames(v->name(), r->name())) {
      return c;
    } else if (v->storedContiguously() != r->storedContiguously()) {
      return compareValues(static_cast<int>(v->storedContiguously()), static_cast<int>(r->storedContiguously()));
    } else if (v->storedContiguously()) {
      return compareValues(v->size(), r->size());
    } else {
      return 0;
    }
  }

  int with(const FixedArray* v) const override {
    const auto* r = right<FixedArray>();

    if (int c = compareTypes(v->type(), r->type())) {
      return c;
    } else {
      return compareTypes(v->length(), r->length());
    }
  }
  
  int with(const Func* v) const override {
    const Func* r = right<Func>();

    if (int c = compareTypes(v->argument(), r->argument())) {
      return c;
    } else {
      return compareTypes(v->result(), r->result());
    }
  }

  int with(const Variant* v) const override {
    const auto* r = right<Variant>();

    if (v->members().size() != r->members().size()) {
      return compareValues(v->members().size(), r->members().size());
    } else {
      for (size_t i = 0; i < v->members().size(); ++i) {
        const Variant::Member& lm = v->members()[i];
        const Variant::Member& rm = r->members()[i];

        if (int c = compareNames(lm.selector, rm.selector)) {
          return c;
        } else if (lm.id != rm.id) {
          return compareValues(lm.id, rm.id);
        } else if (int tc = compareTypes(lm.type, rm.type)) {
          return tc;
        }
      }
      return 0;
    }
  }

  int with(const Record* v) const override {
    const auto* r = right<Record>();

    if (v->members().size() != r->members().size()) {
      return compareValues(v->members().size(), r->members().size());
    } else {
      for (size_t i = 0; i < v->members().size(); ++i) {
        const Record::Member& lm = v->members()[i];
        const Record::Member& rm = r->members()[i];

        if (int c = compareNames(lm.field, rm.field)) {
          return c;
        } else if (lm.offset != rm.offset) {
          return compareValues(lm.offset, rm.offset);
        } else if (int tc = compareTypes(lm.type, rm.type)) {
          return tc;
        }
      }
      return 0;
    }
  }

  int with(const Exists* v) const override {
    const auto* r = right<Exists>();

    if (int c = compareNames(v->absTypeName(), r->absTypeName())) {
      return c;
    } else {
      return compareTypes(v->absType(), r->absType());
    }
  }

  int with(const Recursive* v) const override {
    const auto* r = right<Recursive>();

    if (int c = compareNames(v->recTypeName(), r->recTypeName())) {
      return c;
    } else {
      return compareTypes(v->recType(), r->recType());
    }
  }

  int with(const TExpr* v) const override {
    const auto* r = right<TExpr>();

    // a type holds its own copy of its expression, so different types hold
    // different copies (the same type was dealt with by the caller), and
    // their order is the order of the copies. Two expressions that are
    // written the same are one type (TExpr::make); two copies can still come
    // to read the same, if TypeOf has rewritten an ascription in one of them,
    // and those are different types all the same.
    return compareValues(v->expr().get(), r->expr().get());
  }
};

static thread_local size_t typeOrderStepCount = 0;
size_t typeOrderSteps() { return typeOrderStepCount; }

static int compareTypes(const MonoTypePtr& lhs, const MonoTypePtr& rhs) {
  ++typeOrderStepCount;
  if (lhs.get() == rhs.get()) {
    return 0; // if the types are the same objects in memory, then they must be equal
  }

  int ltid = lhs->case_id();
  int rtid = rhs->case_id();
  if (ltid != rtid) {
    return (ltid < rtid) ? -1 : 1;
  } else {
    return switchOf(lhs, mtyCmp(rhs));
  }
}

bool MonoTypeLT::operator()(const MonoTypePtr& lhs, const MonoTypePtr& rhs) const {
  return compareTypes(lhs, rhs) < 0;
}


}
