/*
 * The other half of hobbes-lean-export (see export.C): how the compiler
 * chooses type class instances, for the Lean model's resolver to choose
 * again (lean/HobbesCore/Classes.lean).
 *
 * With HOBBES_LEAN_RESOLUTIONS naming a file, every answer a class gives for
 * types without variables while the tests run (TClass::observeResolutions) is
 * written as
 *
 *   (resolve WORLD "Class" (TYPE ...) ANSWER REPS)
 *   (size TYPE N REPS)       the size in bytes of a type asked about, or none
 *
 * where ANSWER is (inst i), the i-th instance declared for the class;
 * (gen k), the k-th of the class's instance generators (an instance with
 * type variables or constraints of its own); (none); or (many n). WORLD names
 * a line written before it,
 *
 *   (world WORLD REPS (class "Class" ARITY (reqs NEED ...) (deps ((i ...) j) ...) (inst TYPE ...) ... (gen VARS (TYPE ...) NEED ...) ...) ...)
 *
 * with the class asked and every class that can be reached from it through
 * the constraints of its generators, as they stood when the answer was given.
 * The reqs are the constraints the class itself states, over its parameters
 * (class (Eq a) => Ord a), and the deps are its functional dependencies: the
 * parameters at the places i ... decide the one at place j (class Array a b |
 * a -> b). A NEED is (need "Class" TYPE ...) for a class
 * constraint, (apart TYPE TYPE) for two types that have to differ (a != b),
 * (consrecord record|tuple apart|made TYPE LABEL HEAD TAIL) for a record or
 * tuple type taken apart (r={lbl:h*t}, r=(h*t)) or made of a head and a tail
 * ({lbl:h*t}=r), (consvariant apart|made TYPE NAME HEAD TAIL) for a variant
 * type likewise (v=|lbl:h+t|), and (other "name" TYPE ...) for
 * any other kind.
 *
 * Choosing an instance only ever compares types, so a type is written as a
 * tree of constructors and nothing more is said about what it means:
 * (c "name" TYPE ...), or (v i) for the i-th type variable of a generator or
 * the i-th parameter of a class.
 * REPS is (reps ("name" TYPE) ...): the types that the names in the line stand
 * for (Prim::representation), which a Data constraint asks for. They are not
 * in the types themselves, since two types of one name are the same type to
 * the compiler whatever each stands for.
 * The variable a recursive or existential type binds is written by how many
 * binders out it is bound, so that renaming it does not change the tree.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/preds/class.H>
#include <hobbes/lang/preds/not.H>
#include <hobbes/lang/preds/consrecord.H>
#include <hobbes/lang/preds/consvariant.H>

#include <cstdlib>
#include <fstream>
#include <functional>
#include <iostream>
#include <map>
#include <memory>
#include <set>
#include <sstream>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

std::string quoted(const std::string& s) {
  std::string r = "\"";
  for (char c : s) {
    if (c == '"' || c == '\\') {
      r += '\\';
    }
    r += c;
  }
  return r + "\"";
}

// the type variables of a generator, numbered as they are met (null for a type that has none)
using Vars = std::vector<std::string>;

std::string con(const std::string& name, const std::string& args = "") {
  return "(c " + quoted(name) + args + ")";
}

// the types that names stand for, as they are met while types are written (if anything is noting them)
using Reps = std::map<std::string, std::set<std::string>>;
Reps*& notingReps() {
  static Reps* r = nullptr;
  return r;
}

std::string tree(const MonoTypePtr& t, Vars* vars, std::vector<std::string>& bound);
void noteRep(const Prim* p) {
  static std::set<const MonoType*> inProgress;
  if (notingReps() == nullptr || !p->representation() || !inProgress.insert(p->representation().get()).second) {
    return;
  }
  std::vector<std::string> none;
  std::string r = tree(p->representation(), nullptr, none);
  (*notingReps())[p->name()].insert(r);
  inProgress.erase(p->representation().get());
}

std::string tree(const MonoTypePtr& t, Vars* vars, std::vector<std::string>& bound) {
  if (const auto* p = is<Prim>(t)) {
    // (two types of one name are the same type to the compiler, whatever each stands for,
    // so what a name stands for is written apart from the type)
    noteRep(p);
    return con("prim " + p->name());
  } else if (const auto* o = is<OpaquePtr>(t)) {
    // (its size, and whether it is kept in place or behind a pointer, are part of which
    // type it is, and what the size of a type holding it is worked out from)
    return con("opaque " + o->name() + " " + std::to_string(o->size()) + (o->storedContiguously() ? " c" : " p"));
  } else if (const auto* v = is<TVar>(t)) {
    for (size_t i = bound.size(); i > 0; --i) {
      if (bound[i - 1] == v->name()) {
        return con("bound " + std::to_string(bound.size() - i));
      }
    }
    if (vars == nullptr) {
      return con("free " + v->name());
    }
    size_t k = 0;
    while (k < vars->size() && (*vars)[k] != v->name()) {
      ++k;
    }
    if (k == vars->size()) {
      vars->push_back(v->name());
    }
    return "(v " + std::to_string(k) + ")";
  } else if (const auto* g = is<TGen>(t)) {
    // (a parameter of a class, in a constraint the class states)
    return "(v " + std::to_string(g->id()) + ")";
  } else if (const auto* fa = is<FixedArray>(t)) {
    return con("fixed array", " " + tree(fa->type(), vars, bound) + " " + tree(fa->length(), vars, bound));
  } else if (const auto* a = is<Array>(t)) {
    return con("array", " " + tree(a->type(), vars, bound));
  } else if (const auto* vt = is<Variant>(t)) {
    std::string ms;
    for (const auto& m : vt->members()) {
      ms += " " + con("constructor " + m.selector + " " + std::to_string(m.id), " " + tree(m.type, vars, bound));
    }
    return con("variant", ms);
  } else if (const auto* r = is<Record>(t)) {
    std::string ms;
    for (const auto& m : r->members()) {
      ms += " " + con("field " + m.field, " " + tree(m.type, vars, bound));
    }
    return con("record", ms);
  } else if (const auto* f = is<Func>(t)) {
    return con("function", " " + tree(f->argument(), vars, bound) + " " + tree(f->result(), vars, bound));
  } else if (const auto* e = is<Exists>(t)) {
    bound.push_back(e->absTypeName());
    std::string b = tree(e->absType(), vars, bound);
    bound.pop_back();
    return con("exists", " " + b);
  } else if (const auto* m = is<Recursive>(t)) {
    bound.push_back(m->recTypeName());
    std::string b = tree(m->recType(), vars, bound);
    bound.pop_back();
    return con("recursive", " " + b);
  } else if (const auto* s = is<TString>(t)) {
    return con("string " + s->value());
  } else if (const auto* l = is<TLong>(t)) {
    return con("long " + std::to_string(l->value()));
  } else if (const auto* ab = is<TAbs>(t)) {
    for (const auto& n : ab->args()) {
      bound.push_back(n);
    }
    std::string b = tree(ab->body(), vars, bound);
    for (size_t i = 0; i < ab->args().size(); ++i) {
      bound.pop_back();
    }
    return con("abstraction " + std::to_string(ab->args().size()), " " + b);
  } else if (const auto* ap = is<TApp>(t)) {
    std::string as = " " + tree(ap->fn(), vars, bound);
    for (const auto& x : ap->args()) {
      as += " " + tree(x, vars, bound);
    }
    return con("application", as);
  } else {
    return con("other " + show(t));
  }
}

std::string trees(const MonoTypes& ts, Vars* vars) {
  std::string r;
  std::vector<std::string> bound;
  for (const auto& t : ts) {
    r += (r.empty() ? "" : " ") + tree(t, vars, bound);
  }
  return r;
}

struct Resolutions {
  std::ofstream         out;
  std::set<std::string> written;

  // what was last written for each class, and what the class looked like then
  struct ClassText {
    std::weak_ptr<Unqualifier> cls;
    size_t                     instances = 0;
    size_t                     generators = 0;
    const void*                lastInstance = nullptr;
    std::string                text;
    Reps                       reps;  // what the names in it stand for
    std::set<std::string>      needs; // the classes its generators and its own constraints name
  };
  std::map<const TClass*, ClassText> classes;
};
Resolutions& resolutions() {
  static Resolutions r;
  return r;
}

bool wasMade(const TCInstancePtr& i, size_t* by) {
  if (i->generatedBy < 0) {
    return false;
  }
  *by = static_cast<size_t>(i->generatedBy);
  return true;
}

const TClass* classNamed(const TEnvPtr& tenv, const std::string& name, UnqualifierPtr* held) {
  try {
    *held = tenv->lookupUnqualifier(name);
  } catch (std::exception&) {
    return nullptr;
  }
  return dynamic_cast<const TClass*>(held->get());
}

// a constraint that a generator or a class states
std::string need(const TEnvPtr& tenv, const ConstraintPtr& n, Vars* vars) {
  UnqualifierPtr held;
  if (classNamed(tenv, n->name(), &held) != nullptr) {
    return "(need " + quoted(n->name()) + " " + trees(n->arguments(), vars) + ")";
  }
  if (n->name() == NotEqualTypes::constraintName() && n->arguments().size() == 2) {
    return "(apart " + trees(n->arguments(), vars) + ")";
  }
  if (n->name() == RecordDeconstructor::constraintName() && n->arguments().size() == 6) {
    const TLong* forward = is<TLong>(n->arguments()[0]);
    const TLong* asTuple = is<TLong>(n->arguments()[1]);
    if (forward != nullptr && asTuple != nullptr) {
      MonoTypes parts(n->arguments().begin() + 2, n->arguments().end());
      return "(consrecord " + std::string(asTuple->value() != 0 ? "tuple" : "record") + (forward->value() != 0 ? " apart " : " made ") + trees(parts, vars) + ")";
    }
  }
  if (n->name() == VariantDeconstructor::constraintName() && n->arguments().size() == 5 && is<TLong>(n->arguments()[0]) != nullptr) {
    MonoTypes parts(n->arguments().begin() + 1, n->arguments().end());
    return "(consvariant " + std::string(is<TLong>(n->arguments()[0])->value() != 0 ? "apart " : "made ") + trees(parts, vars) + ")";
  }
  return "(other " + quoted(n->name()) + (n->arguments().empty() ? "" : " " + trees(n->arguments(), vars)) + ")";
}

// the instances declared for a class. Declaring an instance again for the same
// types replaces the one before (the class looks its instances up by their
// types), so of those only the last is listed
TCInstances declared(const TClass* c) {
  TCInstances           r;
  std::set<std::string> seen;
  for (auto i = c->instances().rbegin(); i != c->instances().rend(); ++i) {
    size_t by = 0;
    if (!wasMade(*i, &by) && seen.insert(trees((*i)->types(), nullptr)).second) {
      r.push_back(*i);
    }
  }
  return TCInstances(r.rbegin(), r.rend());
}

const Resolutions::ClassText& classText(const TEnvPtr& tenv, const TClass* c, const UnqualifierPtr& held) {
  Resolutions::ClassText& ct = resolutions().classes[c];
  const void* last = c->instances().empty() ? nullptr : c->instances().back().get();
  if (ct.cls.lock() == held && ct.instances == c->instances().size() && ct.generators == c->instanceFns().size() && ct.lastInstance == last) {
    return ct;
  }
  ct.cls          = held;
  ct.instances    = c->instances().size();
  ct.generators   = c->instanceFns().size();
  ct.lastInstance = last;
  ct.needs.clear();
  ct.reps.clear();
  Reps* notingBefore = notingReps();
  notingReps() = &ct.reps;

  std::ostringstream ss;
  ss << "(class " << quoted(c->name()) << " " << c->typeVars() << " (reqs";
  for (const auto& req : c->constraints()) {
    ss << " " << need(tenv, req, nullptr);
    ct.needs.insert(req->name());
  }
  ss << ") (deps";
  for (const auto& fd : c->deps()) {
    ss << " ((";
    for (size_t k = 0; k < fd.first.size(); ++k) {
      ss << (k == 0 ? "" : " ") << fd.first[k];
    }
    ss << ") " << fd.second << ")";
  }
  ss << ")";
  for (const auto& i : declared(c)) {
    ss << " (inst " << trees(i->types(), nullptr) << ")";
  }
  for (const auto& f : c->instanceFns()) {
    Vars        vars;
    std::string pats = trees(f->itys, &vars);
    std::string needs;
    for (const auto& n : f->constraints()) {
      needs += " " + need(tenv, n, &vars);
      ct.needs.insert(n->name());
    }
    ss << " (gen " << vars.size() << " (" << pats << ")" << needs << ")";
  }
  ss << ")";
  ct.text = ss.str();
  notingReps() = notingBefore;
  return ct;
}

std::string repsText(const Reps& reps) {
  std::string r = "(reps";
  for (const auto& n : reps) {
    for (const auto& t : n.second) {
      r += " (" + quoted(n.first) + " " + t + ")";
    }
  }
  return r + ")";
}

void writeLine(const std::string& line) {
  if (resolutions().written.insert(line).second) {
    resolutions().out << line << "\n";
  }
}

TClass::ResolutionObserver& resolutionsBefore() {
  static TClass::ResolutionObserver f;
  return f;
}

void exportResolution(const TClass::Resolution& r);
void exportResolutionAndPass(const TClass::Resolution& r) {
  exportResolution(r);
  if (resolutionsBefore()) {
    resolutionsBefore()(r);
  }
}

void exportResolution(const TClass::Resolution& r) {
  UnqualifierPtr held;
  if (classNamed(r.tenv, r.cls->name(), &held) != r.cls) {
    return; // (a class that its environment does not know by its name)
  }

  // the class, and the classes that can be reached from it
  std::map<std::string, std::string> world;
  Reps                               reps;
  std::vector<std::string>           todo;
  todo.push_back(r.cls->name());
  while (!todo.empty()) {
    std::string name = todo.back();
    todo.pop_back();
    if (world.count(name) != 0) {
      continue;
    }
    UnqualifierPtr h;
    const TClass*  c = classNamed(r.tenv, name, &h);
    if (c == nullptr) {
      continue;
    }
    const Resolutions::ClassText& ct = classText(r.tenv, c, h);
    world[name] = ct.text;
    for (const auto& n : ct.reps) {
      reps[n.first].insert(n.second.begin(), n.second.end());
    }
    todo.insert(todo.end(), ct.needs.begin(), ct.needs.end());
  }
  std::string text = " " + repsText(reps);
  for (const auto& c : world) {
    text += " " + c.second;
  }
  std::string id = std::to_string(std::hash<std::string>()(text));
  writeLine("(world " + id + text + ")");

  std::string answer;
  if (r.found.empty()) {
    answer = "(none)";
  } else if (r.found.size() > 1) {
    answer = "(many " + std::to_string(r.found.size()) + ")";
  } else {
    size_t by = 0;
    if (wasMade(r.found[0], &by)) {
      answer = "(gen " + std::to_string(by) + ")";
    } else {
      size_t i = 0;
      for (const auto& inst : declared(r.cls)) {
        if (inst == r.found[0]) {
          break;
        }
        ++i;
      }
      answer = "(inst " + std::to_string(i) + ")";
    }
  }
  Reps asked;
  Reps* notingBefore = notingReps();
  notingReps() = &asked;
  std::string types = trees(r.types, nullptr);
  notingReps() = notingBefore;
  writeLine("(resolve " + id + " " + quoted(r.cls->name()) + " (" + types + ") " + answer + " " + repsText(asked) + ")");

  // the size of each type asked about, for the model's layout rules to be checked against
  // (choosing an instance does not show whether a size was worked out right)
  for (const auto& t : r.types) {
    if (hasFreeVariables(t)) {
      continue;
    }
    std::string size = "none";
    try {
      size = std::to_string(sizeOf(t));
    } catch (std::exception&) {
    }
    Reps sized;
    notingReps() = &sized;
    std::vector<std::string> none;
    std::string text = tree(t, nullptr, none);
    notingReps() = notingBefore;
    writeLine("(size " + text + " " + size + " " + repsText(sized) + ")");
  }
}

struct WatchResolutions {
  WatchResolutions() {
    const char* path = std::getenv("HOBBES_LEAN_RESOLUTIONS");
    if (path != nullptr && *path != '\0') {
      resolutions().out.open(path, std::ios::out | std::ios::trunc);
      if (!resolutions().out) {
        std::cerr << path << ": cannot write\n";
        std::exit(2);
      }
      // (export.C may be watching too, for the members of the instances: whichever
      // of the two was set first is called by the other)
      resolutionsBefore() = TClass::observeResolutions(&exportResolutionAndPass);
    }
  }
};
WatchResolutions watchResolutions;

} // namespace
