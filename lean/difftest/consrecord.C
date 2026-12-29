/*
 * The group LeanConsRecord: has the model's tests of a ConsRecord and a
 * ConsVariant constraint (lean/HobbesCore/ConsRecord.lean and
 * ConsVariant.lean) checked against RecordDeconstructor::satisfied and
 * VariantDeconstructor::satisfied (lang/preds), and its tail of a record or
 * variant type and its layout of a record against Record::tailType,
 * Variant::tailType and Record::make (lang/type.C).
 *
 * With HOBBES_LEAN_CONSRECORD naming a file, it writes a line for each case:
 *
 *   (rec FWD TUPLE TYPE LABEL HEAD TAIL ANSWER RECORDTAIL)
 *   (var FWD TYPE LABEL HEAD TAIL ANSWER VARIANTTAIL)
 *   (make (MEMBER ...) MADE)
 *   (cons TUPLE LABEL HEAD (MEMBER ...) MADE)
 *   (vcons LABEL HEAD (CTOR ...) MADE)
 *   (sub "v" T FWD TUPLE TYPE LABEL HEAD TAIL AFTER)
 *   (skip "why")
 *
 * A 'rec' or 'var' line is a constraint as it is given to satisfied(), each
 * time a new one so that no earlier answer is kept with it. ANSWER is yes, no
 * or threw. RECORDTAIL is what tailType() makes of the record or variant
 * type (- when TYPE is not one, threw when it throws).
 * A 'make' line is what Record::make makes of some members, a 'cons' line
 * what it makes of a head and a tail's members, and a 'vcons' line what
 * Variant::make makes of a constructor and a tail's; MADE is the type or
 * threw. A 'sub' line is a constraint and what it is with a type put for the
 * type variable "v": AFTER is (TYPE HEAD TAIL), or threw.
 *
 * A type T is u (unit), void, (p "name" K) for a primitive type of 2^K bytes,
 * (a T) for an array, (fx T N) for a fixed-length array, (o "name" SIZE 0|1)
 * for a C++ object held behind a pointer or in place, and (v "name") for a
 * type variable. A TYPE is (r MEMBER ...) for a record, (vr CTOR ...) for a
 * variant and (t T) for another type, where MEMBER is (m "name" T OFFSET)
 * and CTOR is (c "name" T ID). LABEL is (l "name"), or (n) for a label that
 * is not a name.
 *
 * A case with a type that has no such notation (a record inside a record,
 * say) is written as a 'skip' line and counted.
 *
 * 'difftest --consrecord' has the model answer each line and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/type.H>
#include <hobbes/lang/preds/consrecord.H>
#include <hobbes/lang/preds/consvariant.H>
#include "test.H"

#include <cstdlib>
#include <fstream>
#include <functional>
#include <sstream>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

struct NoNotation {
  std::string why;
};

std::string quoted(const std::string& s) {
  for (char c : s) {
    if (c == '"' || c == '\\') {
      throw NoNotation{"a name with a quote in it"};
    }
  }
  return "\"" + s + "\"";
}

std::string ty(const MonoTypePtr& t) {
  if (const Prim* p = is<Prim>(t)) {
    if (p->representation()) { throw NoNotation{"a named type"}; }
    const std::string& n = p->name();
    if (n == "unit") { return "u"; }
    if (n == "void") { return "void"; }
    if (n == "bool" || n == "char" || n == "byte") { return "(p " + quoted(n) + " 0)"; }
    if (n == "short") { return "(p " + quoted(n) + " 1)"; }
    if (n == "int" || n == "float") { return "(p " + quoted(n) + " 2)"; }
    if (n == "long" || n == "double") { return "(p " + quoted(n) + " 3)"; }
    if (n == "int128") { return "(p " + quoted(n) + " 4)"; }
    throw NoNotation{"a primitive type of no known size"};
  } else if (const Array* a = is<Array>(t)) {
    return "(a " + ty(a->type()) + ")";
  } else if (const FixedArray* fa = is<FixedArray>(t)) {
    if (const TLong* n = is<TLong>(fa->length())) {
      if (n->value() >= 0) {
        return "(fx " + ty(fa->type()) + " " + str::from(n->value()) + ")";
      }
    }
    throw NoNotation{"a fixed-length array whose length is not a number"};
  } else if (const OpaquePtr* o = is<OpaquePtr>(t)) {
    return "(o " + quoted(o->name()) + " " + str::from(o->size()) + (o->storedContiguously() ? " 1)" : " 0)");
  } else if (const TVar* v = is<TVar>(t)) {
    return "(v " + quoted(v->name()) + ")";
  } else if (is<Record>(t) != nullptr) {
    throw NoNotation{"a record inside a type"};
  } else if (is<Variant>(t) != nullptr) {
    throw NoNotation{"a variant inside a type"};
  }
  throw NoNotation{"a type of another kind"};
}

std::string members(const Record::Members& ms) {
  std::string s;
  for (const auto& m : ms) {
    s += " (m " + quoted(m.field) + " " + ty(m.type) + " " + str::from(m.offset) + ")";
  }
  return s;
}

std::string ctors(const Variant::Members& ms) {
  std::string s;
  for (const auto& m : ms) {
    s += " (c " + quoted(m.selector) + " " + ty(m.type) + " " + str::from(m.id) + ")";
  }
  return s;
}

std::string type(const MonoTypePtr& t) {
  if (const Record* r = is<Record>(t)) {
    return "(r" + members(r->members()) + ")";
  } else if (const Variant* v = is<Variant>(t)) {
    return "(vr" + ctors(v->members()) + ")";
  } else {
    return "(t " + ty(t) + ")";
  }
}

std::string label(const MonoTypePtr& t) {
  if (const TString* s = is<TString>(t)) {
    return "(l " + quoted(s->value()) + ")";
  }
  return "(n)";
}

struct Writer {
  std::ofstream out;
  size_t        skipped = 0;

  void skip(const NoNotation& n) {
    ++this->skipped;
    this->out << "(skip " << quoted(n.why) << ")\n";
  }

  // a ConsRecord constraint, asked of a constraint made for the asking
  void rec(bool fwd, bool tup, const MonoTypePtr& r, const MonoTypePtr& lbl, const MonoTypePtr& h, const MonoTypePtr& t) {
    try {
      std::ostringstream line;
      line << "(rec " << (fwd ? 1 : 0) << " " << (tup ? 1 : 0) << " " << type(r) << " " << label(lbl) << " " << ty(h) << " " << type(t) << " ";

      ConstraintPtr c = std::make_shared<Constraint>(RecordDeconstructor::constraintName(), MonoTypes{tlong(fwd ? 1 : 0), tlong(tup ? 1 : 0), r, lbl, h, t});
      try {
        line << (RecordDeconstructor().satisfied(TEnvPtr(), c, nullptr) ? "yes" : "no");
      } catch (std::exception&) {
        line << "threw";
      }

      line << " ";
      if (const Record* rty = is<Record>(r)) {
        std::string tail;
        try {
          tail = type(rty->tailType());
        } catch (NoNotation&) {
          throw;
        } catch (std::exception&) {
          tail = "threw";
        }
        line << tail;
      } else {
        line << "-";
      }
      this->out << line.str() << ")\n";
    } catch (NoNotation& n) {
      skip(n);
    }
  }

  void var(bool fwd, const MonoTypePtr& v, const MonoTypePtr& lbl, const MonoTypePtr& h, const MonoTypePtr& t) {
    try {
      std::ostringstream line;
      line << "(var " << (fwd ? 1 : 0) << " " << type(v) << " " << label(lbl) << " " << ty(h) << " " << type(t) << " ";

      ConstraintPtr c = std::make_shared<Constraint>(VariantDeconstructor::constraintName(), MonoTypes{tlong(fwd ? 1 : 0), v, lbl, h, t});
      try {
        line << (VariantDeconstructor().satisfied(TEnvPtr(), c, nullptr) ? "yes" : "no");
      } catch (std::exception&) {
        line << "threw";
      }

      line << " ";
      if (const Variant* vty = is<Variant>(v)) {
        std::string tail;
        try {
          tail = type(vty->tailType());
        } catch (NoNotation&) {
          throw;
        } catch (std::exception&) {
          tail = "threw";
        }
        line << tail;
      } else {
        line << "-";
      }
      this->out << line.str() << ")\n";
    } catch (NoNotation& n) {
      skip(n);
    }
  }

  // Record::make, or null where it throws
  static MonoTypePtr made(const Record::Members& ms) {
    try {
      return Record::make(ms);
    } catch (std::exception&) {
      return MonoTypePtr();
    }
  }
  static MonoTypePtr madeV(const Variant::Members& ms) {
    try {
      return Variant::make(ms);
    } catch (std::exception&) {
      return MonoTypePtr();
    }
  }

  void make(const Record::Members& ms) {
    try {
      MonoTypePtr r = made(ms);
      const std::string line = "(make (" + members(ms) + ") " + (r ? type(r) : std::string("threw")) + ")\n";
      this->out << line;
    } catch (NoNotation& n) {
      skip(n);
    }
  }

  void cons(bool tup, const std::string& lbl, const MonoTypePtr& h, const Record::Members& tail) {
    try {
      std::string r;
      try {
        r = type(tup ? Record::make(h, tail) : Record::make(lbl, h, tail));
      } catch (NoNotation&) {
        throw;
      } catch (std::exception&) {
        r = "threw";
      }
      const std::string line = std::string("(cons ") + (tup ? "1" : "0") + " (l " + quoted(lbl) + ") " + ty(h) + " (" + members(tail) + ") " + r + ")\n";
      this->out << line;
    } catch (NoNotation& n) {
      skip(n);
    }
  }

  void vcons(const std::string& lbl, const MonoTypePtr& h, const Variant::Members& tail) {
    try {
      std::string r;
      try {
        r = type(Variant::make(lbl, h, tail));
      } catch (NoNotation&) {
        throw;
      } catch (std::exception&) {
        r = "threw";
      }
      const std::string line = "(vcons (l " + quoted(lbl) + ") " + ty(h) + " (" + ctors(tail) + ") " + r + ")\n";
      this->out << line;
    } catch (NoNotation& n) {
      skip(n);
    }
  }

  // a constraint, and the constraint with a type for the variable "v"
  void sub(const MonoTypePtr& to, bool fwd, bool tup, const MonoTypePtr& r, const MonoTypePtr& lbl, const MonoTypePtr& h, const MonoTypePtr& t) {
    try {
      std::ostringstream line;
      line << "(sub \"v\" " << ty(to) << " " << (fwd ? 1 : 0) << " " << (tup ? 1 : 0) << " " << type(r) << " " << label(lbl) << " " << ty(h) << " " << type(t) << " ";

      ConstraintPtr c = std::make_shared<Constraint>(RecordDeconstructor::constraintName(), MonoTypes{tlong(fwd ? 1 : 0), tlong(tup ? 1 : 0), r, lbl, h, t});
      MonoTypeSubst s;
      s["v"] = to;
      try {
        ConstraintPtr d = c->substitute(s);
        line << "(" << type(d->arguments()[2]) << " " << ty(d->arguments()[4]) << " " << type(d->arguments()[5]) << ")";
        this->out << line.str() << ")\n";
        // (and the answer to it afterwards)
        rec(fwd, tup, d->arguments()[2], d->arguments()[3], d->arguments()[4], d->arguments()[5]);
      } catch (NoNotation&) {
        throw;
      } catch (std::exception&) {
        this->out << line.str() << "threw)\n";
      }
    } catch (NoNotation& n) {
      skip(n);
    }
  }
};

// another type of the same size and alignment (or the type, where there is none here)
MonoTypePtr alike(const MonoTypePtr& t) {
  if (const Prim* p = is<Prim>(t)) {
    if (p->name() == "char") { return primty("bool"); }
    if (p->name() == "int")  { return primty("float"); }
    if (p->name() == "long") { return primty("double"); }
  }
  return t;
}

bool hiddenName(const std::string& n) {
  return n.substr(0, 2) == ".p";
}

// the constraints asked about one record type
void aboutRecord(Writer& w, bool tup, const Record::Members& ms) {
  MonoTypePtr rty = Writer::made(ms);
  if (!rty) {
    w.make(ms);
    return;
  }
  const Record* r = is<Record>(rty);

  // the first member in sight, and the members in sight after it
  size_t h = 0;
  while (h < r->members().size() && hiddenName(r->members()[h].field)) { ++h; }
  if (h == r->members().size()) {
    // nothing in sight: no head, and the answer is no whatever is asked
    for (bool fwd : { true, false }) {
      w.rec(fwd, tup, rty, TString::make(tup ? ".f0" : "a"), primty("int"), primty("unit"));
      w.rec(fwd, tup, rty, TString::make(tup ? ".f0" : "a"), primty("int"), rty);
    }
    return;
  }
  const Record::Member head = r->headMember();
  MonoTypePtr lbl = TString::make(head.field);
  MonoTypePtr tail = r->tailType();

  Record::Members rest; // the members in sight after the head, as a record of their own
  for (size_t i = h + 1; i < r->members().size(); ++i) {
    const auto& m = r->members()[i];
    if (!hiddenName(m.field)) {
      rest.push_back(Record::Member(tup ? ".f" + str::from(rest.size()) : m.field, m.type));
    }
  }

  std::vector<MonoTypePtr> tails;
  tails.push_back(tail);                 // the tail itself
  tails.push_back(Record::make(rest));   // the members in sight alone, laid out afresh
  tails.push_back(primty("unit"));
  if (const Record* t = is<Record>(tail)) {
    // the tail with a hidden member of another type in the same place, and of another name
    Record::Members a = t->members();
    Record::Members b = t->members();
    for (auto& m : a) { if (hiddenName(m.field)) { m.type = alike(m.type); } }
    for (auto& m : b) { if (hiddenName(m.field)) { m.field = ".pz"; break; } }
    for (const auto& x : { a, b }) {
      if (MonoTypePtr p = Writer::made(x)) { tails.push_back(p); }
    }
    // with a member in sight of another type
    Record::Members c = t->members();
    for (auto& m : c) { if (!hiddenName(m.field)) { m.type = alike(m.type); break; } }
    if (MonoTypePtr p = Writer::made(c)) { tails.push_back(p); }
    // without its last member, and with one more
    Record::Members d = t->members();
    d.pop_back();
    if (MonoTypePtr p = Writer::made(d)) { tails.push_back(p); }
    Record::Members e = t->members();
    e.push_back(Record::Member(tup ? ".f" + str::from(rest.size()) : "more", primty("char"), -1));
    if (MonoTypePtr p = Writer::made(e)) { tails.push_back(p); }
    // with a member one byte on, which is not a layout a record type can have
    Record::Members f = t->members();
    f.back().offset += 1;
    w.make(f);
  }

  for (bool fwd : { true, false }) {
    for (const auto& t : tails) {
      w.rec(fwd, tup, rty, lbl, head.type, t);
    }
    w.rec(fwd, tup, rty, lbl, alike(head.type) == head.type ? primty("short") : alike(head.type), tail);
    w.rec(fwd, tup, rty, TString::make(tup ? ".f1" : "zz"), head.type, tail);
    w.rec(fwd, tup, rty, TVar::make("l"), head.type, tail);
    w.rec(fwd, !tup, rty, lbl, head.type, tail);
  }

  // the record made of the head and each tail's members
  for (const auto& t : tails) {
    if (const Record* tr = is<Record>(t)) {
      w.cons(tup, head.field, head.type, tr->members());
    }
  }
  w.cons(tup, head.field, head.type, Record::Members());
}

void aboutVariant(Writer& w, const Variant::Members& ms) {
  MonoTypePtr vty = Writer::madeV(ms);
  if (!vty) {
    return;
  }
  const Variant* v = is<Variant>(vty);

  size_t h = 0;
  while (h < ms.size() && hiddenName(ms[h].selector)) { ++h; }
  if (h == ms.size()) {
    for (bool fwd : { true, false }) {
      w.var(fwd, vty, TString::make("a"), primty("int"), primty("void"));
      w.var(fwd, vty, TString::make("a"), primty("int"), vty);
    }
    return;
  }
  const Variant::Member head = v->headMember();
  MonoTypePtr lbl = TString::make(head.selector);
  MonoTypePtr tail = v->tailType();

  Variant::Members rest; // the constructors in sight after the head, as a variant of their own
  for (size_t i = h + 1; i < ms.size(); ++i) {
    if (!hiddenName(ms[i].selector)) {
      rest.push_back(Variant::Member(ms[i].selector, ms[i].type, static_cast<unsigned int>(rest.size())));
    }
  }

  std::vector<MonoTypePtr> tails;
  tails.push_back(tail);
  tails.push_back(Variant::make(rest));
  tails.push_back(primty("void"));
  if (const Variant* t = is<Variant>(tail)) {
    Variant::Members a = t->members();
    Variant::Members b = t->members();
    Variant::Members c = t->members();
    Variant::Members d = t->members();
    Variant::Members e = t->members();
    for (auto& m : a) { if (hiddenName(m.selector)) { m.type = alike(m.type); } }
    for (auto& m : b) { if (hiddenName(m.selector)) { m.selector = ".pz"; break; } }
    for (auto& m : c) { if (!hiddenName(m.selector)) { m.type = alike(m.type); break; } }
    d.back().id += 1;
    e.pop_back();
    for (const auto& x : { a, b, c, d, e }) {
      if (MonoTypePtr p = Writer::madeV(x)) { tails.push_back(p); }
    }
  }

  for (bool fwd : { true, false }) {
    for (const auto& t : tails) {
      w.var(fwd, vty, lbl, head.type, t);
    }
    w.var(fwd, vty, lbl, alike(head.type) == head.type ? primty("short") : alike(head.type), tail);
    w.var(fwd, vty, TString::make("zz"), head.type, tail);
    w.var(fwd, vty, TVar::make("l"), head.type, tail);
  }

  for (const auto& t : tails) {
    if (const Variant* tv = is<Variant>(t)) {
      w.vcons(head.selector, head.type, tv->members());
    }
  }
  w.vcons(head.selector, head.type, Variant::Members());
}

// every list of up to 'most' members, each in sight or hidden, of each of some types
template <typename F>
  void eachShape(unsigned int most, const std::vector<MonoTypePtr>& tys, F f) {
    std::vector<std::pair<bool, size_t>> shape;
    std::function<void()> step = [&]() {
      if (!shape.empty()) {
        f(shape);
      }
      if (shape.size() == most) {
        return;
      }
      for (bool hidden : { false, true }) {
        for (size_t t = 0; t < tys.size(); ++t) {
          shape.push_back(std::make_pair(hidden, t));
          step();
          shape.pop_back();
        }
      }
    };
    step();
  }

} // namespace

TEST(LeanConsRecord, Written) {
  const char* path = std::getenv("HOBBES_LEAN_CONSRECORD");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));

  const MonoTypePtr tchar = primty("char"), tint = primty("int"), tlng = primty("long"), tunit = primty("unit");
  const MonoTypePtr tshort = primty("short"), tdbl = primty("double");
  const MonoTypePtr tv = TVar::make("v");
  const std::vector<MonoTypePtr> tys = { tchar, tint, tlng, tunit };

  // small record and tuple types, made in every way
  static const char* names[] = { "a", "b", "c", "d" };
  for (bool tup : { false, true }) {
    eachShape(3, tys, [&](const std::vector<std::pair<bool, size_t>>& shape) {
      Record::Members ms;
      size_t seen = 0;
      for (size_t i = 0; i < shape.size(); ++i) {
        std::string n;
        if (shape[i].first) {
          n = ".p" + str::from(i);
        } else {
          n = tup ? ".f" + str::from(seen) : names[i];
          ++seen;
        }
        ms.push_back(Record::Member(n, tys[shape[i].second]));
      }
      aboutRecord(w, tup, ms);
    });
  }

  // and small variant types, numbered from zero and otherwise
  for (unsigned int from : { 0u, 3u }) {
    eachShape(3, tys, [&](const std::vector<std::pair<bool, size_t>>& shape) {
      Variant::Members ms;
      for (size_t i = 0; i < shape.size(); ++i) {
        ms.push_back(Variant::Member(shape[i].first ? ".p" + str::from(i) : names[i], tys[shape[i].second], from + static_cast<unsigned int>(i)));
      }
      aboutVariant(w, ms);
    });
  }

  // cases by hand
  using RM = Record::Member;
  using VM = Variant::Member;

  // padding between members, and members wider than a pointer
  aboutRecord(w, false, { RM("a", tchar), RM("b", primty("int128")), RM("c", tshort), RM("d", tdbl) });
  aboutRecord(w, false, { RM("a", tint), RM("b", arrayty(tchar)), RM("c", tchar), RM("d", FixedArray::make(tshort, TLong::make(3))), RM("e", tlng) });
  aboutRecord(w, true,  { RM(".f0", tchar), RM(".f1", tlng), RM(".f2", tchar), RM(".f3", tint) });
  // a tail's tail, and so on down
  {
    MonoTypePtr t = Record::make({ RM("a", tchar), RM("b", tint), RM("c", tlng), RM("d", tchar) });
    while (const Record* r = is<Record>(t)) {
      aboutRecord(w, false, r->members());
      t = r->tailType();
    }
    t = Record::make({ RM(".f0", tchar), RM(".f1", tint), RM(".f2", tlng), RM(".f3", tchar) });
    while (const Record* r = is<Record>(t)) {
      aboutRecord(w, true, r->members());
      t = r->tailType();
    }
  }
  // a tuple with a hidden member after its first
  aboutRecord(w, true, { RM(".f0", tint), RM(".pq", tchar), RM(".f1", tlng) });
  // a tuple whose first member is not the one named .f0
  aboutRecord(w, true, { RM(".f1", tint), RM(".f0", tlng) });
  // a record of units, whose tail is a record and is unit
  aboutRecord(w, false, { RM("a", tunit), RM("b", tunit) });
  aboutRecord(w, false, { RM("a", tint), RM("b", FixedArray::make(tint, TLong::make(0))) });
  // a C++ object in place, which is given as the pointer to it when it is the head
  {
    MonoTypePtr in = OpaquePtr::make("S", 16, true), out = OpaquePtr::make("S", 16, false);
    Record::Members ms = { RM("a", in), RM("b", tlng) };
    aboutRecord(w, false, ms);
    MonoTypePtr r = Record::make(ms);
    for (bool fwd : { true, false }) {
      w.rec(fwd, false, r, TString::make("a"), in, is<Record>(r)->tailType());
      w.rec(fwd, false, r, TString::make("a"), out, is<Record>(r)->tailType());
    }
    aboutRecord(w, false, { RM("a", tint), RM("b", in), RM("c", tchar) });
  }
  // type variables: no offset is decided
  {
    Record::Members ms = { RM("a", tv), RM("b", tlng) };
    aboutRecord(w, false, ms);
    aboutRecord(w, false, { RM("a", tint), RM("b", arrayty(tv)) });
    aboutRecord(w, true, { RM(".f0", tv), RM(".f1", tv) });
    MonoTypePtr r = Record::make(ms);
    MonoTypePtr t = is<Record>(r)->tailType();
    for (bool fwd : { true, false }) {
      // tails that differ from the record's in an offset alone
      w.rec(fwd, false, r, TString::make("a"), tv, Record::make({ RM(".pa", tv, -1), RM("b", tlng, 8) }));
      w.rec(fwd, false, r, TString::make("a"), tv, Record::make({ RM(".pa", tv, 0), RM("b", tlng, -1) }));
      MonoTypePtr r8 = Record::make({ RM("a", tv, 0), RM("b", tlng, 8) });
      w.rec(fwd, false, r8, TString::make("a"), tv, Record::make({ RM(".pa", tv, 0), RM("b", tlng, 8) }));
      w.rec(fwd, false, r8, TString::make("a"), tv, Record::make({ RM(".pa", tv, 0), RM("b", tlng, 16) }));
      w.rec(fwd, false, r8, TString::make("a"), tv, Record::make({ RM(".pa", tv, 0), RM("b", tlng, 0) }));
      w.rec(fwd, false, r8, TString::make("a"), tv, t);
      // the record, the head or the tail not known yet
      w.rec(fwd, false, tv, TString::make("a"), tint, t);
      w.rec(fwd, false, r, TString::make("a"), tv, tv);
      w.rec(fwd, false, r, TString::make("a"), tint, t);

      // a constraint that holds with a type variable, and the type put for it
      for (const MonoTypePtr& to : { tint, tchar, tunit, OpaquePtr::make("S", 16, true), OpaquePtr::make("S", 16, false), arrayty(tint) }) {
        w.sub(to, fwd, false, r, TString::make("a"), tv, t);
        w.sub(to, fwd, false, r, TString::make("a"), tv, Record::make({ RM("b", tlng) }));
        w.sub(to, fwd, false, r8, TString::make("a"), tv, Record::make({ RM(".pa", tv, 0), RM("b", tlng, 8) }));
        w.sub(to, fwd, true, Record::make({ RM(".f0", tlng), RM(".f1", tv) }), TString::make(".f0"), tlng, Record::make({ RM(".p.f0", tlng), RM(".f0", tv) }));
      }
    }
  }
  // offsets given: where they are the layout's they are kept, and elsewhere there is no such type
  w.make({ RM("a", tint, 0), RM("b", tlng, 8) });
  w.make({ RM("a", tint, 0), RM("b", tlng, 4) });
  w.make({ RM("a", tint, 0), RM("b", tlng, 16) });
  w.make({ RM("a", tint, -1), RM("b", tlng, 8) });
  w.make({ RM("a", tint, 4), RM("b", tv, -1) });
  w.make({ RM("a", tv, 4), RM("b", tint, 2) });
  w.make({});
  // a type with no notation here
  aboutRecord(w, false, { RM("a", tint), RM("b", Record::make({ RM("x", tint) })) });
  aboutRecord(w, false, { RM("a", Variant::make({ VM("x", tint, 0) })), RM("b", tint) });
  // a record as the tail of a constraint whose type is none
  for (bool fwd : { true, false }) {
    w.rec(fwd, false, tint, TString::make("a"), tint, tunit);
    w.rec(fwd, false, Record::make(Record::Members()), TString::make("a"), tint, tunit);
    w.rec(fwd, false, Record::make({ RM("a", tint) }), TString::make("a"), tint, Record::make(Record::Members()));
    w.rec(fwd, false, Record::make({ RM("a", tint) }), TString::make("a"), tint, Record::make({ RM(".pa", tint) }));
    w.rec(fwd, false, Record::make({ RM("a", tint) }), TString::make("a"), tint, tint);
    w.rec(fwd, false, Record::make({ RM("a", tint) }), TString::make("a"), tint, FixedArray::make(tint, TLong::make(0)));
  }

  // variants
  aboutVariant(w, { VM("a", tint, 0), VM("b", tlng, 1) });
  aboutVariant(w, { VM("a", tlng, 0), VM("b", tint, 1) });
  aboutVariant(w, { VM("a", tchar, 0), VM("b", arrayty(tchar), 1), VM("c", primty("int128"), 2) });
  aboutVariant(w, { VM("a", tint, 7), VM("b", tlng, 2), VM("c", tchar, 5) });
  aboutVariant(w, { VM(".f0", tint, 0), VM(".f1", tlng, 1) });
  aboutVariant(w, { VM("a", OpaquePtr::make("S", 16, true), 0), VM("b", tlng, 1) });
  aboutVariant(w, { VM("a", tv, 0), VM("b", tlng, 1) });
  {
    MonoTypePtr t = Variant::make({ VM("a", tchar, 0), VM("b", tint, 1), VM("c", tlng, 2), VM("d", tchar, 3) });
    while (const Variant* v = is<Variant>(t)) {
      aboutVariant(w, v->members());
      t = v->tailType();
    }
  }
  aboutVariant(w, { VM("a", tint, 0), VM("b", Record::make({ RM("x", tint) }), 1) });
  for (bool fwd : { true, false }) {
    w.var(fwd, tint, TString::make("a"), tint, primty("void"));
    w.var(fwd, tv, TString::make("a"), tint, primty("void"));
    w.var(fwd, Variant::make(Variant::Members()), TString::make("a"), tint, primty("void"));
    w.var(fwd, Variant::make({ VM("a", tint, 0) }), TString::make("a"), tint, Variant::make(Variant::Members()));
    w.var(fwd, Variant::make({ VM("a", tint, 0) }), TString::make("a"), tint, Variant::make({ VM(".pa", tint, 0) }));
    w.var(fwd, Variant::make({ VM("a", tint, 0) }), TString::make("a"), tint, tint);
  }

  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
  std::cout << w.skipped << " cases have a type with no notation" << std::endl;
}
