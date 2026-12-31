
#include <hobbes/lang/expr.H>
#include <hobbes/lang/preds/class.H>
#include <hobbes/util/array.H>
#include <hobbes/util/time.H>
#include <hobbes/util/codec.H>
#include <hobbes/util/stream.H>
#include <algorithm>
#include <memory>
#include <new>
#include <sstream>
#include <unordered_map>
#include <unordered_set>

namespace hobbes {

Exprs clones(const Exprs& es) {
  Exprs r;
  for (const auto &e : es) {
    r.push_back(ExprPtr(e->clone()));
  }
  return r;
}

std::string show(const Expr& e) {
  std::ostringstream ss;
  e.show(ss);
  return ss.str();
}
std::string show(const Expr* e)    { return show(*e); }
std::string show(const ExprPtr& e) { return show(*e); }

std::string show(const Definition& d) {
  return d.first + " = " + show(d.second);
}

inline void showTy(std::ostream& out, const QualTypePtr& qty) {
  if (qty != QualTypePtr()) {
    out << ":" << showNoSimpl(qty);
  }
}

Expr::Expr(int cid, const LexicalAnnotation& la) : LexicallyAnnotated(la), cid(cid) { }
Expr::~Expr() = default;

// Destroying an expression used to recurse through its nesting: each node's
// destructor released its children, whose destructors released theirs, one
// stack frame per level. The parser builds a tree as deep as its input
// describes -- a chain of left-associative operators gains a level per term
// -- and while the nesting bound in parser.C rejects what the parser
// *returns*, a deep tree can be torn down from places the bound cannot
// reach: the parser's autorelease set holds argument-list vectors whose
// elements reference deep subtrees, and after a syntax error discards the
// enclosing nodes, deleting such a vector released a chain tens of
// thousands of levels deep (OSS-Fuzz 554085275: stack overflow in
// App::~App under fuzz-parse-expr, from 116KB of `N<N<N<...`).
//
// So teardown is iterative at the source, for every owner: a destructor
// moves its children onto a thread-local list instead of releasing them in
// place, and the outermost destructor drains the list one expression at a
// time. Each drained expression's destructor defers its own children the
// same way, so the recursion never runs more than one level deep no matter
// how the tree nests or who lets go of it.
namespace {
  // expression teardown can run at any point in a thread's life -- including
  // during static destruction, after thread_local destructors have already
  // run: the fuzz harnesses hold their compiler in a static slot, and
  // destroying that compiler at exit releases every expression it still
  // holds. So the list lives in trivially-destructible thread-local storage
  // and is never destructed (a list with a destructor was freed first, and
  // deferring into it then was a use-after-free). Its heap buffer is handed
  // back at the end of every drain, so between teardowns it retains nothing
  // and a thread's exit leaks nothing.
  Exprs& deferredReleases() {
    alignas(Exprs) thread_local unsigned char storage[sizeof(Exprs)];
    thread_local Exprs* es = new (storage) Exprs();
    return *es;
  }
  thread_local bool drainingReleases = false;

  void deferRelease(ExprPtr& e) {
    if (e) {
      deferredReleases().push_back(std::move(e));
    }
  }
  void deferRelease(Exprs& es) {
    for (auto& e : es) {
      deferRelease(e);
    }
  }

  // called at the end of every child-deferring destructor; only the
  // outermost one on this thread does the work, so a destructor reached
  // from inside the drain just leaves its children on the list
  void drainDeferredReleases() {
    if (drainingReleases) {
      return;
    }
    drainingReleases = true;
    Exprs& es = deferredReleases();
    while (!es.empty()) {
      ExprPtr e = std::move(es.back());
      es.pop_back();
      e.reset();
    }
    Exprs().swap(es); // hand the buffer back: the list must hold no heap between teardowns
    drainingReleases = false;
  }
}

Let::~Let()       { deferRelease(this->e); deferRelease(this->b); drainDeferredReleases(); }
Fn::~Fn()         { deferRelease(this->e); drainDeferredReleases(); }
App::~App()       { deferRelease(this->fne); deferRelease(this->argl); drainDeferredReleases(); }
Assign::~Assign() { deferRelease(this->lhs); deferRelease(this->rhs); drainDeferredReleases(); }
MkArray::~MkArray()     { deferRelease(this->es); drainDeferredReleases(); }
MkVariant::~MkVariant() { deferRelease(this->e); drainDeferredReleases(); }
AIndex::~AIndex() { deferRelease(this->arr); deferRelease(this->i); drainDeferredReleases(); }
Proj::~Proj()     { deferRelease(this->r); drainDeferredReleases(); }
Assump::~Assump() { deferRelease(this->e); drainDeferredReleases(); }
Pack::~Pack()     { deferRelease(this->e); drainDeferredReleases(); }
Unpack::~Unpack() { deferRelease(this->pkg); deferRelease(this->body); drainDeferredReleases(); }

LetRec::~LetRec() {
  for (auto& b : this->bs) {
    deferRelease(b.second);
  }
  deferRelease(this->e);
  drainDeferredReleases();
}

MkRecord::~MkRecord() {
  for (auto& f : this->fs) {
    deferRelease(f.second);
  }
  drainDeferredReleases();
}

Case::~Case() {
  deferRelease(this->v);
  for (auto& b : this->bs) {
    deferRelease(b.exp);
  }
  deferRelease(this->def);
  drainDeferredReleases();
}

Switch::~Switch() {
  deferRelease(this->v);
  for (auto& b : this->bs) {
    deferRelease(b.exp);
  }
  deferRelease(this->def);
  drainDeferredReleases();
}
const QualTypePtr& Expr::type() const { return this->annotatedType; }
void Expr::type(const QualTypePtr& ty) { this->annotatedType = ty; }
int Expr::case_id() const { return this->cid; }

Primitive::Primitive(int cid, const LexicalAnnotation& la) : Expr(cid, la) { }
bool PrimPtrLT::operator()(const PrimitivePtr& p0, const PrimitivePtr& p1) const { return *p0 < *p1; }

Unit::Unit(const LexicalAnnotation& la) : Base(la) { }
Expr* Unit::clone() const { return new Unit(la()); }
void Unit::show(std::ostream& out) const          { out << "()"; }
void Unit::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Unit::equiv(const Unit&)               const { return true; }
bool Unit::lt(const Unit&)                  const { return false; }
MonoTypePtr Unit::primType() const { return MonoTypePtr(Prim::make("unit")); }

Bool::Bool(bool x, const LexicalAnnotation& la) : Base(la), x(x) { }
bool Bool::value() const { return this->x; }
void Bool::value(bool nx) { this->x = nx; }
Expr* Bool::clone() const { return new Bool(this->x,la()); }
void Bool::show(std::ostream& out)          const { out << (this->x ? "true" : "false"); }
void Bool::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Bool::equiv(const Bool& rhs)           const { return this->x == rhs.x; }
bool Bool::lt(const Bool& rhs)              const { return static_cast<int>(this->x) < static_cast<int>(rhs.x); }
MonoTypePtr Bool::primType() const { return MonoTypePtr(Prim::make("bool")); }

Char::Char(char x, const LexicalAnnotation& la) : Base(la), x(x) { }
char Char::value() const { return this->x; }
void Char::value(char nx) { this->x = nx; }
Expr* Char::clone() const { return new Char(this->x,la()); }
void Char::show(std::ostream& out)          const { out << "'" << this->x << "'"; }
void Char::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Char::equiv(const Char& rhs)           const { return this->x == rhs.x; }
bool Char::lt(const Char& rhs)              const { return this->x < rhs.x; }
MonoTypePtr Char::primType() const { return MonoTypePtr(Prim::make("char")); }

Byte::Byte(unsigned char x, const LexicalAnnotation& la) : Base(la), x(x) { }
unsigned char Byte::value() const { return this->x; }
void Byte::value(unsigned char nx) { this->x = nx; }
Expr* Byte::clone() const { return new Byte(this->x,la()); }
void Byte::show(std::ostream& out)          const { out << str::hex(this->x); }
void Byte::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Byte::equiv(const Byte& rhs)           const { return this->x == rhs.x; }
bool Byte::lt(const Byte& rhs)              const { return this->x < rhs.x; }
MonoTypePtr Byte::primType() const { return MonoTypePtr(Prim::make("byte")); }

Short::Short(short x, const LexicalAnnotation& la) : Base(la), x(x) { }
short Short::value() const { return this->x; }
void Short::value(short nx) { this->x = nx; }
Expr* Short::clone() const { return new Short(this->x,la()); }
void Short::show(std::ostream& out)          const { out << this->x << "S"; }
void Short::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Short::equiv(const Short& rhs)          const { return this->x == rhs.x; }
bool Short::lt(const Short& rhs)             const { return this->x < rhs.x; }
MonoTypePtr Short::primType() const { return MonoTypePtr(Prim::make("short")); }

Int::Int(int x, const LexicalAnnotation& la) : Base(la), x(x) { }
int Int::value() const { return this->x; }
void Int::value(int nx) { this->x = nx; }
Expr* Int::clone() const { return new Int(this->x,la()); }
void Int::show(std::ostream& out)          const { out << this->x; }
void Int::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Int::equiv(const Int& rhs)            const { return this->x == rhs.x; }
bool Int::lt(const Int& rhs)               const { return this->x < rhs.x; }
MonoTypePtr Int::primType() const { return MonoTypePtr(Prim::make("int")); }

Long::Long(long x, const LexicalAnnotation& la) : Base(la), x(x) { }
long Long::value() const { return this->x; }
void Long::value(long nx) { this->x = nx; }
Expr* Long::clone() const { return new Long(this->x,la()); }
void Long::show(std::ostream& out)          const { out << this->x << "L"; }
void Long::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Long::equiv(const Long& rhs)           const { return this->x == rhs.x; }
bool Long::lt(const Long& rhs)              const { return this->x < rhs.x; }
MonoTypePtr Long::primType() const { return MonoTypePtr(Prim::make("long")); }

Int128::Int128(int128_t x, const LexicalAnnotation& la) : Base(la), x(x) { }
int128_t Int128::value() const { return this->x; }
void Int128::value(int128_t nx) { this->x = nx; }
Expr* Int128::clone() const { return new Int128(this->x,la()); }
void Int128::show(std::ostream& out)          const { printInt128(out, this->x); out << "H"; }
void Int128::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Int128::equiv(const Int128& rhs)         const { return this->x == rhs.x; }
bool Int128::lt(const Int128& rhs)            const { return this->x < rhs.x; }
MonoTypePtr Int128::primType() const { return MonoTypePtr(Prim::make("int128")); }

Float::Float(float x, const LexicalAnnotation& la) : Base(la), x(x) { }
float Float::value() const { return this->x; }
void Float::value(float nx) { this->x = nx; }
Expr* Float::clone() const { return new Float(this->x,la()); }
void Float::show(std::ostream& out)          const { out << this->x << "e"; }
void Float::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Float::equiv(const Float& rhs)          const { return this->x == rhs.x; }
bool Float::lt(const Float& rhs)             const { return this->x < rhs.x; }
MonoTypePtr Float::primType() const { return MonoTypePtr(Prim::make("float")); }

Double::Double(double x, const LexicalAnnotation& la) : Base(la), x(x) { }
double Double::value() const { return this->x; }
void Double::value(double nx) { this->x = nx; }
Expr* Double::clone() const { return new Double(this->x,la()); }
void Double::show(std::ostream& out)          const { out << this->x; }
void Double::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }
bool Double::equiv(const Double& rhs)         const { return this->x == rhs.x; }
bool Double::lt(const Double& rhs)            const { return this->x < rhs.x; }
MonoTypePtr Double::primType() const { return MonoTypePtr(Prim::make("double")); }

Var::Var(const std::string& id, const LexicalAnnotation& la) : Base(la), id(id) { }
bool Var::operator==(const Var& rhs) const { return this->id == rhs.id; }
const std::string& Var::value() const { return this->id; }
void Var::value(const std::string& nid) { this->id = nid; }
Expr* Var::clone() const { return new Var(this->id,la()); }
void Var::show(std::ostream& out) const { out << writtenVarName(this->id); }
void Var::showAnnotated(std::ostream& out) const { show(out); showTy(out, type()); }

Let::Let(const std::string& id, const ExprPtr& e, const ExprPtr& b, const LexicalAnnotation& la) : Base(la), id(id), e(e), b(b) { }
bool Let::operator==(const Let& rhs) const { return this->id == rhs.id && *this->e == *rhs.e && *this->b == *rhs.b; }

const std::string& Let::var()      const { return this->id; }
const ExprPtr&     Let::varExpr()  const { return this->e; }
const ExprPtr&     Let::bodyExpr() const { return this->b; }
Expr*              Let::clone()    const { return new Let(this->id, ExprPtr(this->e->clone()), ExprPtr(this->b->clone()),la()); }

void Let::var(const std::string&  nid) { this->id = nid; }
void Let::varExpr(const ExprPtr&  ne)  { this->e  = ne; }
void Let::bodyExpr(const ExprPtr& nb)  { this->b  = nb; }

void Let::show(std::ostream& out) const {
  out << "let " << writtenVarName(this->id) << " = ";
  this->e->show(out);
  out << " in ";
  this->b->show(out);
}

void Let::showAnnotated(std::ostream& out) const {
  out << "(let " << writtenVarName(this->id) << " = ";
  this->e->showAnnotated(out);
  out << " in ";
  this->b->showAnnotated(out);
  out << ")";
  showTy(out, type());
}

LetRec::LetRec(const Bindings& bs, const ExprPtr& e, const LexicalAnnotation& la) : Base(la), bs(bs), e(e) { }
const LetRec::Bindings& LetRec::bindings() const { return this->bs; }
const ExprPtr& LetRec::bodyExpr() const { return this->e; }
LetRec::Bindings& LetRec::bindings() { return this->bs; }
void LetRec::bodyExpr(const ExprPtr& e) { this->e = e; }

bool LetRec::operator==(const LetRec& rhs) const {
  if (this->bs.size() != rhs.bs.size() || !(*this->e == *rhs.e)) {
    return false;
  } else {
    for (size_t i = 0; i < this->bs.size(); ++i) {
      if ((this->bs[i].first != rhs.bs[i].first) || !(*this->bs[i].second == *rhs.bs[i].second)) {
        return false;
      }
    }
    return true;
  }
}

str::seq LetRec::varNames() const {
  str::seq r;
  for (const auto& b : this->bs) {
    r.push_back(b.first);
  }
  return r;
}

Expr* LetRec::clone() const {
  Bindings bs;
  for (const auto& b : this->bs) {
    bs.push_back(Binding(b.first, ExprPtr(b.second->clone())));
  }
  return new LetRec(bs, ExprPtr(this->e->clone()),la());
}

void LetRec::show(std::ostream& out) const {
  if (this->bs.empty()) {
    out << "letrec {} in ";
    this->e->show(out);
  } else {
    out << "letrec ";
    out << writtenVarName(this->bs[0].first) << " = ";
    this->bs[0].second->show(out);
    for (size_t i = 1; i < this->bs.size(); ++i) {
      out << "; " << writtenVarName(this->bs[i].first) << " = ";
      this->bs[i].second->show(out);
    }
    out << " in ";
    this->e->show(out);
  }
}

void LetRec::showAnnotated(std::ostream& out) const {
  if (this->bs.empty()) {
    out << "letrec {} in ";
    this->e->showAnnotated(out);
  } else {
    out << "letrec ";
    out << writtenVarName(this->bs[0].first) << " = ";
    this->bs[0].second->showAnnotated(out);
    for (size_t i = 1; i < this->bs.size(); ++i) {
      out << "; " << writtenVarName(this->bs[i].first) << " = ";
      this->bs[i].second->showAnnotated(out);
    }
    out << " in ";
    this->e->showAnnotated(out);
  }
}

Fn::Fn(const VarNames& vs, const ExprPtr& e, const LexicalAnnotation& la) : Base(la), vs(vs), e(e) {
  // to make type-checking homogeneous, we equate the empty parameter list with a parameter list containing just unit
  //   (unit is compiled away to nothing, so it's equivalent)
  if (this->vs.empty()) {
    this->vs.push_back("_");
  }
}
bool Fn::operator==(const Fn& rhs) const { return this->vs == rhs.vs && *this->e == *rhs.e; }
const Fn::VarNames& Fn::varNames() const { return this->vs; }
const ExprPtr& Fn::body() const { return this->e; }
Fn::VarNames& Fn::varNames() { return this->vs; }
void Fn::body(const ExprPtr& ne) { this->e = ne; }
Expr* Fn::clone() const { return new Fn(this->vs, ExprPtr(this->e->clone()),la()); }
void Fn::show(std::ostream& out) const {
  out << "\\(";
  if (this->vs[0] != "_") {
    out << writtenVarName(this->vs[0]);
    for (size_t i = 1; i < this->vs.size(); ++i) {
      out << ", ";
      out << writtenVarName(this->vs[i]);
    }
  }
  out << ").(";
  this->e->show(out);
  out << ")";
}
void Fn::showAnnotated(std::ostream& out) const {
  out << "(\\(";
  if (this->vs[0] != "_") {
    out << writtenVarName(this->vs[0]);
    for (size_t i = 1; i < this->vs.size(); ++i) {
      out << ", ";
      out << writtenVarName(this->vs[i]);
    }
  }
  out << ").(";
  this->e->showAnnotated(out);
  out << "))";
  showTy(out, type());
}

App::App(const ExprPtr& fne, const Exprs& argl, const LexicalAnnotation& la) : Base(la), fne(fne), argl(argl) {
  // to make type-checking homogeneous, we equate the empty parameter list with a parameter list containing just unit
  //   (unit is compiled away to nothing, so it's equivalent)
  if (this->argl.empty()) {
    this->argl.push_back(ExprPtr(new Unit(la)));
  }
}

bool App::operator==(const App& rhs) const {
  if (this->argl.size() != rhs.argl.size() || !(*this->fne == *rhs.fne)) {
    return false;
  } else {
    for (size_t i = 0; i < this->argl.size(); ++i) {
      if (!(*this->argl[i] == *rhs.argl[i])) {
        return false;
      }
    }
    return true;
  }
}

const ExprPtr& App::fn() const { return this->fne; }
const Exprs& App::args() const { return this->argl; }
void App::fn(const ExprPtr& nfne) { this->fne = nfne; }
Exprs& App::args() { return this->argl; }
Expr* App::clone() const { return new App(ExprPtr(this->fne->clone()), clones(this->argl),la()); }
void App::show(std::ostream& out) const {
  // show the function part
  if (Var* fnv = is<Var>(this->fne)) {
    out << writtenVarName(fnv->value());
  } else {
    out << "(";
    this->fne->show(out);
    out << ")";
  }

  // show the argl part
  out << "(";
  if (!this->argl.empty()) {
    auto e = this->argl.begin();
    (*e)->show(out);
    while (++e != this->argl.end()) {
      out << ", ";
      (*e)->show(out);
    }
  }
  out << ")";
}
void App::showAnnotated(std::ostream& out) const {
  // show the function part
  out << "(";
  this->fne->showAnnotated(out);
  out << ")";

  // show the argl part
  out << "(";
  if (!this->argl.empty()) {
    auto e = this->argl.begin();
    (*e)->showAnnotated(out);
    while (++e != this->argl.end()) {
      out << ", ";
      (*e)->showAnnotated(out);
    }
  }
  out << ")";
  showTy(out, type());
}

Assign::Assign(const ExprPtr& lhs, const ExprPtr& rhs, const LexicalAnnotation& la) : Base(la), lhs(lhs), rhs(rhs) {
}
bool Assign::operator==(const Assign& rhs) const {
  return (*this->lhs == *rhs.lhs) && (*this->rhs == *rhs.rhs);
}
const ExprPtr& Assign::left()  const { return this->lhs; }
const ExprPtr& Assign::right() const { return this->rhs; }
void Assign::left(const ExprPtr&  nlhs) { this->lhs = nlhs; }
void Assign::right(const ExprPtr& nrhs) { this->rhs = nrhs; }
Expr* Assign::clone() const { return new Assign(ExprPtr(this->lhs->clone()), ExprPtr(this->rhs->clone()),la()); }

void Assign::show(std::ostream& out) const {
  this->lhs->show(out);
  out << " <- ";
  this->rhs->show(out);
}

void Assign::showAnnotated(std::ostream& out) const {
  this->lhs->showAnnotated(out);
  out << " <- ";
  this->rhs->showAnnotated(out);
}

MkArray::MkArray(const Exprs& es, const LexicalAnnotation& la) : Base(la), es(es) {
}
bool MkArray::operator==(const MkArray& rhs) const {
  if (this->es.size() != rhs.es.size()) {
    return false;
  } else {
    for (size_t i = 0; i < this->es.size(); ++i) {
      if (!(this->es[i] == rhs.es[i])) {
        return false;
      }
    }
    return true;
  }
}
const Exprs& MkArray::values() const { return this->es; }
Exprs& MkArray::values() { return this->es; }
Expr* MkArray::clone() const { return new MkArray(clones(this->es),la()); }
void MkArray::show(std::ostream& out) const {
  out << "[";
  if (!this->es.empty()) {
    this->es[0]->show(out);
    for (size_t i = 1; i < this->es.size(); ++i) {
      out << ", ";
      this->es[i]->show(out);
    }
  }
  out << "]";
}
void MkArray::showAnnotated(std::ostream& out) const {
  out << "[";
  if (!this->es.empty()) {
    this->es[0]->showAnnotated(out);
    for (size_t i = 1; i < this->es.size(); ++i) {
      out << ", ";
      this->es[i]->showAnnotated(out);
    }
  }
  out << "]";
  showTy(out, type());
}

MkVariant::MkVariant(const std::string& lbl, const ExprPtr& e, const LexicalAnnotation& la) : Base(la), lbl(lbl), e(e) { }
bool MkVariant::operator==(const MkVariant& rhs) const { return this->lbl == rhs.lbl && *this->e == *rhs.e; }
const std::string& MkVariant::label() const { return this->lbl; }
const ExprPtr& MkVariant::value() const { return this->e; }
void MkVariant::label(const std::string& nlbl) { this->lbl = nlbl; }
void MkVariant::value(const ExprPtr& ne) { this->e = ne; }
Expr* MkVariant::clone() const { return new MkVariant(this->lbl, ExprPtr(this->e->clone()),la()); }
void MkVariant::show(std::ostream& out) const {
  out << "|" << this->lbl << " = ";
  this->e->show(out);
  out << "|";
}
void MkVariant::showAnnotated(std::ostream& out) const {
  out << "|" << this->lbl << " = ";
  this->e->showAnnotated(out);
  out << "|";
  showTy(out, type());
}

MkRecord::MkRecord(const FieldDefs& fs, const LexicalAnnotation& la) : Base(la), fs(fs) { }
bool MkRecord::operator==(const MkRecord& rhs) const {
  if (this->fs.size() != rhs.fs.size()) {
    return false;
  } else {
    for (size_t i = 0; i < this->fs.size(); ++i) {
      if ((this->fs[i].first != rhs.fs[i].first) || !(*this->fs[i].second == *rhs.fs[i].second)) {
        return false;
      }
    }
    return true;
  }
}
const MkRecord::FieldDefs& MkRecord::fields() const { return this->fs; }
MkRecord::FieldDefs& MkRecord::fields() { return this->fs; }
bool MkRecord::isTuple() const { return !this->fs.empty() && !this->fs[0].first.empty() && this->fs[0].first[0] == '.'; }
Expr* MkRecord::clone() const {
  FieldDefs cfs;
  for (const auto &f : this->fs) {
    cfs.push_back(FieldDef(f.first, ExprPtr(f.second->clone())));
  }
  return new MkRecord(cfs,la());
}
void MkRecord::show(std::ostream& out) const {
  if (isTuple()) {
    showTuple(out);
  } else {
    showRecord(out);
  }
}
void MkRecord::showAnnotated(std::ostream& out) const {
  if (isTuple()) {
    showTupleAnnotated(out);
  } else {
    showRecordAnnotated(out);
  }
}
void MkRecord::showRecord(std::ostream& out) const {
  out << "{";
  if (!this->fs.empty()) {
    out << this->fs[0].first << " = "; this->fs[0].second->show(out);
    for (size_t i = 1; i < this->fs.size(); ++i) {
      out << ", " << this->fs[i].first << " = "; this->fs[i].second->show(out);
    }
  }
  out << "}";
}
void MkRecord::showRecordAnnotated(std::ostream& out) const {
  out << "{";
  if (!this->fs.empty()) {
    out << this->fs[0].first << " = "; this->fs[0].second->showAnnotated(out);
    for (size_t i = 1; i < this->fs.size(); ++i) {
      out << ", " << this->fs[i].first << " = "; this->fs[i].second->showAnnotated(out);
    }
  }
  out << "}";
  showTy(out, type());
}
void MkRecord::showTuple(std::ostream& out) const {
  out << "(";
  this->fs[0].second->show(out);
  for (size_t i = 1; i < this->fs.size(); ++i) {
    out << ", ";
    this->fs[i].second->show(out);
  }
  out << ")";
}
void MkRecord::showTupleAnnotated(std::ostream& out) const {
  out << "(";
  this->fs[0].second->showAnnotated(out);
  for (size_t i = 1; i < this->fs.size(); ++i) {
    out << ", ";
    this->fs[i].second->showAnnotated(out);
  }
  out << ")";
  showTy(out, type());
}

AIndex::AIndex(const ExprPtr& arr, const ExprPtr& i, const LexicalAnnotation& la) : Base(la), arr(arr), i(i) { }
bool AIndex::operator==(const AIndex& rhs) const { return *this->arr == *rhs.arr && *this->i == *rhs.i; }
const ExprPtr& AIndex::array() const { return this->arr; }
const ExprPtr& AIndex::index() const { return this->i; }
void AIndex::array(const ExprPtr& na) { this->arr = na; }
void AIndex::index(const ExprPtr& ni) { this->i   = ni; }
Expr* AIndex::clone() const { return new AIndex(ExprPtr(this->arr->clone()), ExprPtr(this->i->clone()),la()); }
void AIndex::show(std::ostream& out) const {
  out << "(";
  this->arr->show(out);
  out << ")[";
  this->i->show(out);
  out << "]";
}
void AIndex::showAnnotated(std::ostream& out) const {
  out << "(";
  this->arr->showAnnotated(out);
  out << ")[";
  this->i->showAnnotated(out);
  out << "]";
  showTy(out, type());
}

Case::Case(const ExprPtr& v, const Bindings& bs, const ExprPtr& def, const LexicalAnnotation& la) : Base(la), v(v), bs(bs), def(def) {
}

Case::Case(const ExprPtr& v, const Bindings& bs, const LexicalAnnotation& la) : Case(v, bs, ExprPtr(), la) {
}

bool Case::operator==(const Case& rhs) const {
  if ((this->bs.size() != rhs.bs.size()) || !(*this->v == *rhs.v)) {
    return false;
  } else {
    if (this->def.get() != nullptr) {
      if ((rhs.def.get() == nullptr) || !(*this->def == *rhs.def)) {
        return false;
      }
    } else if (rhs.def.get() != nullptr) {
      return false;
    }

    for (size_t i = 0; i < this->bs.size(); ++i) {
      if (
        (this->bs[i].selector != rhs.bs[i].selector) ||
        (this->bs[i].vname != rhs.bs[i].vname) ||
        !(*this->bs[i].exp == *rhs.bs[i].exp)
      ) {
        return false;
      }
    }
    return true;
  }
}

const ExprPtr&        Case::variant()     const { return this->v; }
const Case::Bindings& Case::bindings()    const { return this->bs; }
const ExprPtr&        Case::defaultExpr() const { return this->def; }

void            Case::variant(const ExprPtr& nv)       { this->v = nv; }
Case::Bindings& Case::bindings()                       { return this->bs; }
void            Case::defaultExpr(const ExprPtr& ndef) { this->def = ndef; }

bool Case::hasBinding(const std::string& bn) const {
  for (const auto &b : this->bs) {
    if (b.selector == bn) {
      return true;
    }
  }
  return false;
}
void Case::addBinding(const std::string& selector, const std::string& vname, const ExprPtr& exp) {
  this->bs.push_back(Case::Binding(selector, vname, exp));
}
Expr* Case::clone() const {
  Bindings cbs;
  for (const auto &b : this->bs) {
    cbs.push_back(Binding(b.selector, b.vname, ExprPtr(b.exp->clone())));
  }
  return new Case(ExprPtr(this->v->clone()), cbs, this->def.get() != nullptr ? ExprPtr(this->def->clone()) : ExprPtr(),la());
}
void Case::show(std::ostream& out) const {
  out << "case (";
  this->v->show(out);
  out << ") {";
  for (auto b = this->bs.begin(); b != this->bs.end(); ++b) {
    if (b != this->bs.begin()) out << ", ";

    const std::string vn = writtenVarName(b->vname);
    if (b->selector != vn) {
      out << b->selector << ":" << vn;
    } else {
      out << b->selector;
    }
    out << ".";
    b->exp->show(out);
  }
  if (this->def.get() != nullptr) {
    out << ",default.";
    this->def->show(out);
  }
  out << "}";
}
void Case::showAnnotated(std::ostream& out) const {
  out << "case (";
  this->v->showAnnotated(out);
  out << ") {";
  for (auto b = this->bs.begin(); b != this->bs.end(); ++b) {
    if (b != this->bs.begin()) out << ", ";

    const std::string vn = writtenVarName(b->vname);
    if (b->selector != vn) {
      out << b->selector << ":" << vn;
    } else {
      out << b->selector;
    }
    out << ".";
    b->exp->showAnnotated(out);
  }
  out << "}";
  showTy(out, type());
}

Switch::Switch(const ExprPtr& v, const Bindings& bs, const ExprPtr& def, const LexicalAnnotation& la) : Base(la), v(v), bs(bs), def(def) {
  // ensure exhaustive selection
  // (only a few primitive types work with no default case)
  bool exhaustive = def != ExprPtr();

  if (!bs.empty()) {
    switch (bs[0].value->case_id()) {
    case Unit::type_case_id:
      exhaustive = true;
      break;
    case Bool::type_case_id:
      exhaustive |= bs.size() == 2;
      break;
    case Byte::type_case_id:
      exhaustive |= bs.size() == 256;
      break;
    case Case::type_case_id:
      exhaustive |= bs.size() == 256;
      break;
    }
  }

  if (!exhaustive) {
    std::ostringstream ss;
    ss << "Inexhaustive switch coverage:\n  ";
    show(ss);
    throw annotated_error(la, ss.str());
  }

  // ensure unambiguous selection
  PrimitiveSet selectors;

  for (const auto &b : bs) {
    if (selectors.find(b.value) != selectors.end()) {
      std::ostringstream ss;
      ss << "Duplicate selector in switch expression:\n";
      show(ss);
      throw annotated_error(la, ss.str());
    } else {
      selectors.insert(b.value);
    }
  }
}

Switch::Switch(const ExprPtr& v, const Bindings& bs, const LexicalAnnotation& la) : Switch(v, bs, ExprPtr(), la) {
}

bool Switch::operator==(const Switch& rhs) const {
  if (this->bs.size() != rhs.bs.size() || !(*this->v == *rhs.v)) {
    return false;
  } else {
    if (this->def.get() != nullptr) {
      if ((rhs.def.get() == nullptr) || !(*this->def == *rhs.def)) {
        return false;
      }
    } else if (rhs.def.get() != nullptr) {
      return false;
    }

    for (size_t i = 0; i < this->bs.size(); ++i) {
      if (
        !(*this->bs[i].value == *rhs.bs[i].value) ||
        !(*this->bs[i].exp   == *rhs.bs[i].exp)
      ) {
        return false;
      }
    }
    return true;
  }
}

const ExprPtr&          Switch::expr()        const { return this->v; }
const Switch::Bindings& Switch::bindings()    const { return this->bs; }
const ExprPtr&          Switch::defaultExpr() const { return this->def; }

void Switch::expr(const ExprPtr& x) { this->v = x; }
Switch::Bindings& Switch::bindings() { return this->bs; }
void Switch::defaultExpr(const ExprPtr& x) { this->def = x; }

Expr* Switch::clone() const {
  ExprPtr cdef = this->def ? ExprPtr(this->def->clone()) : ExprPtr();
  Bindings cbs;
  for (const auto& b : this->bs) {
    // a downcast, not a reinterpretation: clone() is declared on Expr but the
    // object really is a Primitive, so let the compiler adjust the pointer
    cbs.push_back(Binding(PrimitivePtr(static_cast<Primitive*>(b.value->clone())), ExprPtr(b.exp->clone())));
  }
  return new Switch(ExprPtr(this->v->clone()), cbs, cdef, la());
}

void Switch::show(std::ostream& out) const {
  out << "switch (";
  this->v->show(out);
  out << ") {";
  for (const auto& b : this->bs) {
    b.value->show(out);
    out << " => ";
    b.exp->show(out);
    out << "; ";
  }
  if (this->def) {
    out << "default => ";
    this->def->show(out);
    out << "; ";
  }
  out << "}";
}

void Switch::showAnnotated(std::ostream& out) const {
  out << "switch (";
  this->v->showAnnotated(out);
  out << ") {";
  for (const auto& b : this->bs) {
    b.value->show(out);
    out << " => ";
    b.exp->showAnnotated(out);
    out << "; ";
  }
  if (this->def) {
    out << "default => ";
    this->def->showAnnotated(out);
    out << "; ";
  }
  out << "}";
  showTy(out, type());
}


Proj::Proj(const ExprPtr& r, const std::string& fn, const LexicalAnnotation& la) : Base(la), r(r), fn(fn) { }
bool Proj::operator==(const Proj& rhs) const { return *this->r == *rhs.r && this->fn == rhs.fn; }
const ExprPtr& Proj::record() const { return this->r; }
const std::string& Proj::field() const { return this->fn; }
void Proj::record(const ExprPtr& nr) { this->r = nr; }
void Proj::field(const std::string& nfn) { this->fn = nfn; }
Expr* Proj::clone() const { return new Proj(ExprPtr(this->r->clone()), this->fn, la()); }

void Proj::show(std::ostream& out) const {
  this->r->show(out);
  out << "." << this->fn;
}
void Proj::showAnnotated(std::ostream& out) const {
  out << "(";
  this->r->showAnnotated(out);
  out << ")." << this->fn;
  showTy(out, type());
}

Assump::Assump(const ExprPtr& e, const QualTypePtr& t, const LexicalAnnotation& la) : Base(la), e(e), t(t) { }
bool Assump::operator==(const Assump& rhs) const { return *this->e == *rhs.e && *this->t == *rhs.t; }
Expr* Assump::clone() const { return new Assump(ExprPtr(this->e->clone()), hobbes::cloneP(this->t), la()); }
const ExprPtr& Assump::expr() const { return this->e; }
const QualTypePtr& Assump::ty() const { return this->t; }
void Assump::expr(const ExprPtr& ne) { this->e = ne; }
void Assump::ty(const QualTypePtr& nt) { this->t = nt; }

// The type is written straight to 'out', as it stands (showNoSimpl() does the
// same into a string of its own). It may quote an expression that has an
// assumption in it in turn, and each string on the way out was another copy of
// everything inside it.
void Assump::show(std::ostream& out) const {
  this->e->show(out);
  out << "::";
  this->t->show(out);
}
void Assump::showAnnotated(std::ostream& out) const {
  out << "(";
  this->e->showAnnotated(out);
  out << ")::";
  this->t->show(out);
}

// existential introduction
Pack::Pack(const ExprPtr& e, const LexicalAnnotation& la) : Base(la), e(e) { }
bool Pack::operator==(const Pack& rhs) const { return *this->e == *rhs.e; }
Expr* Pack::clone() const { return new Pack(ExprPtr(this->e->clone()), la()); }
const ExprPtr& Pack::expr() const { return this->e; }
void Pack::expr(const ExprPtr& ne) { this->e = ne; }

void Pack::show(std::ostream& out) const {
  out << "pack ";
  this->e->show(out);
}
void Pack::showAnnotated(std::ostream& out) const {
  out << "pack (";
  this->e->showAnnotated(out);
  out << ")";
  showTy(out, type());
}

// existential elimination
Unpack::Unpack(const std::string& vn, const ExprPtr& pkg, const ExprPtr& body, const LexicalAnnotation& la) : Base(la), vn(vn), pkg(pkg), body(body) { }
bool Unpack::operator==(const Unpack& rhs) const { return this->vn == rhs.vn && *this->pkg == *rhs.pkg && *this->body == *rhs.body; }
Expr* Unpack::clone() const { return new Unpack(this->vn, ExprPtr(this->pkg->clone()), ExprPtr(this->body->clone()), la()); }
const std::string& Unpack::varName() const { return this->vn; }
const ExprPtr&     Unpack::package() const { return this->pkg; }
const ExprPtr&     Unpack::expr()    const { return this->body; }

void Unpack::varName(const std::string& nvn)   { this->vn   = nvn; }
void Unpack::package(const ExprPtr&     npkg)  { this->pkg  = npkg; }
void Unpack::expr   (const ExprPtr&     nbody) { this->body = nbody; }

void Unpack::show(std::ostream& out) const {
  out << "unpack ";
  this->pkg->show(out);
  out << " as " << writtenVarName(this->vn) << " in ";
  this->body->show(out);
}

void Unpack::showAnnotated(std::ostream& out) const {
  out << "unpack (";
  this->pkg->showAnnotated(out);
  out << ") as " << writtenVarName(this->vn);
  if (this->pkg->type() != QualTypePtr()) {
    out << " ";
    showTy(out, unpackedType(this->pkg->type()));
  }
  out << " in ";
  this->body->showAnnotated(out);
}

// a convenience method for showing expressions with explicit type annotations (useful for debugging/testing the compiler)
std::string showAnnotated(const Expr& e) {
  std::ostringstream ss;
  e.showAnnotated(ss);
  return ss.str();
}

std::string showAnnotated(const Expr* e) {
  return showAnnotated(*e);
}

std::string showAnnotated(const ExprPtr& e) {
  return showAnnotated(*e);
}

std::string showAnnotated(const Definition& d) {
  return d.first + " = " + showAnnotated(d.second);
}

// replace variables in an expression with other expressions
struct substVarF : public switchExprC<ExprPtr> {
  const VarMapping& vm;
  bool* mapped;
  substVarF(const VarMapping& vm, bool* mapped) : vm(vm), mapped(mapped) { }

  // The mapped names that a binder around the term being rewritten binds
  // again, and so must be left alone there. They used to be taken out of a
  // copy of the mapping, made at every binder and kept until its body had been
  // rewritten: N mapped names and B binders cost N*B map entries, in time
  // where the binders sit side by side and in memory as well where they nest
  // -- and a match row maps every variable its patterns bind, while source
  // text is only being read (ANT-2026-98RZ7LKK: 10,000 variables beside
  // 10,000 small functions, 110KB of text, took over a minute to read). So
  // there is one mapping for the whole substitution, and a binder costs a
  // lookup for each name it binds.
  mutable str::set hidden;

  // hides names for as long as it lives. Only the names it hid itself are
  // shown again when it goes: one that a binder further out had hidden
  // already stays hidden when an inner binder of the same name is left
  struct Hide {
    const substVarF* f;
    str::seq         names;

    Hide(const substVarF* f, const str::seq& ns) : f(f) {
      for (const auto& n : ns) {
        hide(n);
      }
    }
    Hide(const substVarF* f, const std::string& n) : f(f) { hide(n); }
    ~Hide() {
      for (const auto& n : this->names) {
        this->f->hidden.erase(n);
      }
    }
    Hide(const Hide&) = delete;
    Hide& operator=(const Hide&) = delete;

    void hide(const std::string& n) {
      if (this->f->vm.find(n) != this->f->vm.end() && this->f->hidden.insert(n).second) {
        this->names.push_back(n);
      }
    }
  };

  ExprPtr withoutNames(const str::seq& ns, const ExprPtr& e) const {
    Hide h(this, ns);
    return switchOf(e, *this);
  }
  ExprPtr withoutNames(const std::string& n, const ExprPtr& e) const {
    Hide h(this, n);
    return switchOf(e, *this);
  }

  ExprPtr withConst(const Expr* v) const override { return ExprPtr(v->clone()); }

  ExprPtr with(const Var* v) const override {
    auto ve = this->vm.find(v->value());
    if (ve == this->vm.end() || this->hidden.count(v->value()) != 0) {
      return ExprPtr(v->clone());
    } else {
      if (mapped != nullptr) *mapped = true;

      return ve->second;
    }
  }

  ExprPtr with(const Let* v) const override {
    return ExprPtr(new Let(v->var(), switchOf(v->varExpr(), *this), withoutNames(v->var(), v->bodyExpr()), v->la()));
  }

  ExprPtr with(const LetRec* v) const override {
    // every binding and the body are in the scope of all the names bound
    Hide h(this, v->varNames());
    LetRec::Bindings bs;
    for (const auto& b : v->bindings()) {
      bs.push_back(LetRec::Binding(b.first, switchOf(b.second, *this)));
    }
    return ExprPtr(new LetRec(bs, switchOf(v->bodyExpr(), *this), v->la()));
  }

  ExprPtr with(const Fn* v) const override {
    return ExprPtr(new Fn(v->varNames(), withoutNames(v->varNames(), v->body()), v->la()));
  }

  ExprPtr with(const App* v) const override {
    return ExprPtr(new App(switchOf(v->fn(), *this), switchOf(v->args(), *this), v->la()));
  }

  ExprPtr with(const Assign* v) const override {
    return ExprPtr(new Assign(switchOf(v->left(), *this), switchOf(v->right(), *this), v->la()));
  }

  ExprPtr with(const MkArray* v) const override {
    return ExprPtr(new MkArray(switchOf(v->values(), *this), v->la()));
  }

  ExprPtr with(const MkVariant* v) const override {
    return ExprPtr(new MkVariant(v->label(), switchOf(v->value(), *this), v->la()));
  }
  
  ExprPtr with(const MkRecord* v) const override {
    return ExprPtr(new MkRecord(switchOf(v->fields(), *this), v->la()));
  }

  ExprPtr with(const AIndex* v) const override {
    return ExprPtr(new AIndex(switchOf(v->array(), *this), switchOf(v->index(), *this), v->la()));
  }

  ExprPtr with(const Case* v) const override {
    const Case::Bindings& cbs = v->bindings();
    Case::Bindings rcbs;
    for (const auto &cb : cbs) {
      rcbs.push_back(Case::Binding(cb.selector, cb.vname, withoutNames(cb.vname, cb.exp)));
    }
    ExprPtr de = v->defaultExpr();
    if (de.get() != nullptr) {
      de = switchOf(de, *this);
    }
    return ExprPtr(new Case(switchOf(v->variant(), *this), rcbs, de, v->la()));
  }

  ExprPtr with(const Switch* v) const override {
    Switch::Bindings rsbs;
    for (const auto& sb : v->bindings()) {
      rsbs.push_back(Switch::Binding(sb.value, switchOf(sb.exp, *this)));
    }
    ExprPtr de = v->defaultExpr();
    if (de) {
      de = switchOf(de, *this);
    }
    return ExprPtr(new Switch(switchOf(v->expr(), *this), rsbs, de, v->la()));
  }

  ExprPtr with(const Proj* v) const override {
    return ExprPtr(new Proj(switchOf(v->record(), *this), v->field(), v->la()));
  }

  ExprPtr with(const Assump* v) const override {
    return ExprPtr(new Assump(switchOf(v->expr(), *this), v->ty(), v->la()));
  }

  ExprPtr with(const Pack* v) const override {
    return ExprPtr(new Pack(switchOf(v->expr(), *this), v->la()));
  }

  ExprPtr with(const Unpack* v) const override {
    return ExprPtr(new Unpack(v->varName(), switchOf(v->package(), *this), withoutNames(v->varName(), v->expr()), v->la()));
  }
};

ExprPtr substitute(const VarMapping& vm, const ExprPtr& e, bool* mapped) {
  return switchOf(e, substVarF(vm, mapped));
}

// The local variables of a program, under names that it can't write
//
// Some of the code that the compiler writes for a program refers to functions
// by name. The one that matters here is a method call: where 'x' has no field
// 'f', 'x.f(y)' is the call 'f(x, y)' of the function 'f' of the type
// environment, and it is written as a call of the variable 'f' (see
// HFTEnvLookupUnqualify in preds/hasfield/tenvlookup.C). The function that an
// overloaded call selects is named the same way ('showInt' for 'show(3)').
// If the program has a local variable of that name in scope there, the call
// would name the local variable, whatever it is.
//
// So no local variable is compiled under a name that a function can have.
// The variables of patterns ('let', 'match', function arguments, 'do') are
// renamed by the match compiler where they are bound (assignNames in
// pat/pattern.C). Every other one is renamed here, in one pass over an
// expression as it comes to be compiled (cc::unsweetenExpression, with
// cc::unsafeCompileFn for the arguments of a compiled function, and
// TCInstance::bind for an instance member that is compiled there): the
// variables of 'case' and 'unpack', the arguments of a definition or of a
// compiled function, the named groups of a regex, and the variables of terms
// made through the C++ API. It is done there, and not
// where the parser makes the term, so that everything before it reads the
// names as written: a term that is printed, and the checks of a language
// option ('Safe' goes by the names of variables).
//
// The name given is the written one behind a prefix that no identifier, and
// no name made up by the compiler, starts with (hiddenVarName). It is not a
// new name each time: variables shadow each other exactly as they did under
// their written names, which is all that's wanted of them, and variables that
// were one name stay one name. (That matters to compile time. A method call
// on a variable has a constraint that mentions the variable, and each
// distinct constraint is eliminated by a pass over the whole expression: a
// 'case' of 400 constructors that each bind 'x' and call a method on it
// compiled in 0.15s with one name for them, and in 1.1s with 400.)
// Anything that shows a variable to a person shows it by writtenVarName.
//
// A use of a variable keeps its own place in the source, so an error at it
// is reported where it is.
//
// An expression inside a type is not touched. A quoted expression is text
// that may be evaluated somewhere else (the far side of a connection, for
// 'invoke'), and stays as the program wrote it; whoever reads one in the scope
// it was written in resolves its names against that scope when it does
// (TypeOf: hideLocalNames(tenv, e)). And an expression that the compiler takes
// out of its scope, the file of a file reference, which is evaluated again at
// global scope, is put back as it was written (writtenLocalNames).
//
// What this can't tell apart is a name that the parser itself wrote: 'y[i:]'
// is read as a call of 'size', which an argument named 'size' still hides.
struct hideLocalNamesF : public switchExprTyFn {
  // the written names bound around the expression being read (how many times each)
  mutable std::map<std::string, size_t> bound;
  mutable bool                          renamed = false;

  // the variables around the expression, if it was written inside another one (hideLocalNames(tenv, e))
  const TEnv* tenv = nullptr;

  struct Scope {
    const hideLocalNamesF* f;
    str::seq               vns;

    Scope(const hideLocalNamesF* f, const str::seq& names) : f(f) {
      for (const auto& vn : names) { bind(vn); }
    }
    Scope(const hideLocalNamesF* f, const std::string& name) : f(f) {
      bind(name);
    }
    ~Scope() {
      for (const auto& vn : this->vns) {
        auto b = this->f->bound.find(vn);
        if (--b->second == 0) { this->f->bound.erase(b); }
      }
    }
    Scope(const Scope&) = delete;
    Scope& operator=(const Scope&) = delete;

    void bind(const std::string& vn) {
      if (isWrittenVarName(vn)) {
        ++this->f->bound[vn];
        this->vns.push_back(vn);
        this->f->renamed = true;
      }
    }
  };

  static std::string hidden(const std::string& vn) {
    return isWrittenVarName(vn) ? hiddenVarName(vn) : vn;
  }

  // is this name, where it is read, a local variable?
  bool local(const std::string& vn) const {
    if (this->bound.count(vn) != 0) {
      return true;
    } else if (this->tenv != nullptr && isWrittenVarName(vn) && this->tenv->hasBinding(hiddenVarName(vn))) {
      this->renamed = true;
      return true;
    }
    return false;
  }

  ExprPtr with(const Var* v) const override {
    return wrapWithTy(v->type(), new Var(local(v->value()) ? hiddenVarName(v->value()) : v->value(), v->la()));
  }

  ExprPtr with(const Let* v) const override {
    ExprPtr ve = switchOf(v->varExpr(), *this);
    Scope   s(this, v->var());
    return wrapWithTy(v->type(), new Let(hidden(v->var()), ve, switchOf(v->bodyExpr(), *this), v->la()));
  }

  ExprPtr with(const LetRec* v) const override {
    Scope            s(this, v->varNames());
    LetRec::Bindings bs;
    for (const auto& b : v->bindings()) {
      bs.push_back(LetRec::Binding(hidden(b.first), switchOf(b.second, *this)));
    }
    return wrapWithTy(v->type(), new LetRec(bs, switchOf(v->bodyExpr(), *this), v->la()));
  }

  ExprPtr with(const Fn* v) const override {
    Scope        s(this, v->varNames());
    Fn::VarNames vns;
    for (const auto& vn : v->varNames()) {
      vns.push_back(hidden(vn));
    }
    return wrapWithTy(v->type(), new Fn(vns, switchOf(v->body(), *this), v->la()));
  }

  ExprPtr with(const Case* v) const override {
    ExprPtr        ve = switchOf(v->variant(), *this);
    Case::Bindings bs;
    for (const auto& b : v->bindings()) {
      Scope s(this, b.vname);
      bs.push_back(Case::Binding(b.selector, hidden(b.vname), switchOf(b.exp, *this)));
    }
    ExprPtr de = v->defaultExpr();
    if (de) {
      de = switchOf(de, *this);
    }
    return wrapWithTy(v->type(), new Case(ve, bs, de, v->la()));
  }

  ExprPtr with(const Unpack* v) const override {
    ExprPtr pe = switchOf(v->package(), *this);
    Scope   s(this, v->varName());
    return wrapWithTy(v->type(), new Unpack(hidden(v->varName()), pe, switchOf(v->expr(), *this), v->la()));
  }
};

ExprPtr hideLocalNames(const ExprPtr& e, str::seq* argNames) {
  hideLocalNamesF f;
  if (argNames == nullptr) {
    ExprPtr r = switchOf(e, f);
    return f.renamed ? r : e;
  } else {
    hideLocalNamesF::Scope s(&f, *argNames);
    for (auto& vn : *argNames) {
      vn = hideLocalNamesF::hidden(vn);
    }
    return switchOf(e, f);
  }
}

ExprPtr hideLocalNames(const TEnvPtr& tenv, const ExprPtr& e) {
  hideLocalNamesF f;
  f.tenv = tenv.get();
  ExprPtr r = switchOf(e, f);
  return f.renamed ? r : e;
}

// the reverse, for an expression that is taken out of the scope it was compiled in
struct writtenLocalNamesF : public switchExprTyFn {
  mutable bool renamed = false;

  std::string written(const std::string& vn) const {
    std::string r = writtenVarName(vn);
    if (r.size() != vn.size()) { this->renamed = true; }
    return r;
  }

  ExprPtr with(const Var* v) const override {
    return wrapWithTy(v->type(), new Var(written(v->value()), v->la()));
  }
  ExprPtr with(const Let* v) const override {
    return wrapWithTy(v->type(), new Let(written(v->var()), switchOf(v->varExpr(), *this), switchOf(v->bodyExpr(), *this), v->la()));
  }
  ExprPtr with(const LetRec* v) const override {
    LetRec::Bindings bs;
    for (const auto& b : v->bindings()) {
      bs.push_back(LetRec::Binding(written(b.first), switchOf(b.second, *this)));
    }
    return wrapWithTy(v->type(), new LetRec(bs, switchOf(v->bodyExpr(), *this), v->la()));
  }
  ExprPtr with(const Fn* v) const override {
    Fn::VarNames vns;
    for (const auto& vn : v->varNames()) {
      vns.push_back(written(vn));
    }
    return wrapWithTy(v->type(), new Fn(vns, switchOf(v->body(), *this), v->la()));
  }
  ExprPtr with(const Case* v) const override {
    Case::Bindings bs;
    for (const auto& b : v->bindings()) {
      bs.push_back(Case::Binding(b.selector, written(b.vname), switchOf(b.exp, *this)));
    }
    ExprPtr de = v->defaultExpr();
    if (de) {
      de = switchOf(de, *this);
    }
    return wrapWithTy(v->type(), new Case(switchOf(v->variant(), *this), bs, de, v->la()));
  }
  ExprPtr with(const Unpack* v) const override {
    return wrapWithTy(v->type(), new Unpack(written(v->varName()), switchOf(v->package(), *this), switchOf(v->expr(), *this), v->la()));
  }
};

ExprPtr writtenLocalNames(const ExprPtr& e) {
  writtenLocalNamesF f;
  ExprPtr r = switchOf(e, f);
  return f.renamed ? r : e;
}

struct substTyF : public switchExprTyFn {
  const MonoTypeSubst& s;
  bool                 step;
  substTyF(const MonoTypeSubst& s, bool step = false) : s(s), step(step) { }

  QualTypePtr withTy(const QualTypePtr& qt) const override {
    if (qt) {
      return this->step ? substituteStep(this->s, qt) : substitute(this->s, qt);
    } else {
      return qt;
    }
  }
};

ExprPtr substitute(const MonoTypeSubst& s, const ExprPtr& e) {
  return switchOf(e, substTyF(s));
}

ExprPtr substituteStep(const MonoTypeSubst& s, const ExprPtr& e) {
  return switchOf(e, substTyF(s, true));
}

struct isConstP : switchExprC<bool> {
  bool withConst(const Expr*)      const override { return true; }
  bool with     (const Var*)       const override { return false; }
  bool with     (const Let*)       const override { return false; }
  bool with     (const LetRec*)    const override { return false; }
  bool with     (const Fn*)        const override { return false; }
  bool with     (const App*)       const override { return false; }
  bool with     (const Assign*)    const override { return false; }
  bool with     (const MkArray*)   const override { return false; }
  bool with     (const MkVariant*) const override { return false; }
  bool with     (const MkRecord*)  const override { return false; }
  bool with     (const AIndex*)    const override { return false; }
  bool with     (const Case*)      const override { return false; }
  bool with     (const Switch*)    const override { return false; }
  bool with     (const Proj*)      const override { return false; }
  bool with     (const Assump*)    const override { return false; }
  bool with     (const Pack*)      const override { return false; }
  bool with     (const Unpack*)    const override { return false; }
};

bool isConst(const ExprPtr& e) {
  return switchOf(e, isConstP());
}

// the sub-expressions immediately under an expression
struct subExprsF : public switchExprC<Exprs> {
  Exprs withConst(const Expr*) const override { return Exprs(); }
  Exprs with(const Var*)       const override { return Exprs(); }

  Exprs with(const Let* v) const override { return list(v->varExpr(), v->bodyExpr()); }

  Exprs with(const LetRec* v) const override {
    Exprs r;
    for (const auto& b : v->bindings()) {
      r.push_back(b.second);
    }
    r.push_back(v->bodyExpr());
    return r;
  }

  Exprs with(const Fn* v) const override { return list(v->body()); }

  Exprs with(const App* v) const override {
    Exprs r = list(v->fn());
    r.insert(r.end(), v->args().begin(), v->args().end());
    return r;
  }

  Exprs with(const Assign* v)    const override { return list(v->left(), v->right()); }
  Exprs with(const MkArray* v)   const override { return v->values(); }
  Exprs with(const MkVariant* v) const override { return list(v->value()); }

  Exprs with(const MkRecord* v) const override {
    Exprs r;
    for (const auto& f : v->fields()) {
      r.push_back(f.second);
    }
    return r;
  }

  Exprs with(const AIndex* v) const override { return list(v->array(), v->index()); }

  Exprs with(const Case* v) const override {
    Exprs r = list(v->variant());
    for (const auto& b : v->bindings()) {
      r.push_back(b.exp);
    }
    if (v->defaultExpr()) {
      r.push_back(v->defaultExpr());
    }
    return r;
  }

  // a switch selects on constants, so only its branches are sub-expressions
  Exprs with(const Switch* v) const override {
    Exprs r = list(v->expr());
    for (const auto& b : v->bindings()) {
      r.push_back(b.exp);
    }
    if (v->defaultExpr()) {
      r.push_back(v->defaultExpr());
    }
    return r;
  }

  Exprs with(const Proj* v)   const override { return list(v->record()); }
  Exprs with(const Assump* v) const override { return list(v->expr()); }
  Exprs with(const Pack* v)   const override { return list(v->expr()); }
  Exprs with(const Unpack* v) const override { return list(v->package(), v->expr()); }
};

Exprs subExprs(const ExprPtr& e) {
  return e ? switchOf(e, subExprsF()) : Exprs();
}

// the functions below walk expressions with an explicit stack rather than
// by recursion: they are what a caller reaches for when a tree may be nested
// more deeply than the call stack can follow, so they cannot recur themselves

// One level of nesting is an expression or a type, since each is held in the
// other: an expression is ascribed a type ('e :: T'), and a type quotes an
// expression ('`e`'). Whatever walks one of them walks into the other on the
// same stack -- printing 'e :: T' prints T, and printing a quote prints the
// expression in it -- so levels of both add up to one depth.
struct NestedTerm {
  ExprPtr     e;
  MonoTypePtr t;

  NestedTerm(const ExprPtr& e)     : e(e) { }
  NestedTerm(const MonoTypePtr& t) : t(t) { }

  const void* id() const { return this->e ? static_cast<const void*>(this->e.get()) : static_cast<const void*>(this->t.get()); }
};
using NestedTerms = std::vector<NestedTerm>;

// the types (and the quoted expression) immediately under a type
//
// What a named type stands for is under it too. Printing a named type prints
// only its name, but other walks go on into what it stands for (laying it
// out, lowering it, the walks that look for a type variable), and a named
// type may be defined in terms of another: without counting this, a chain of
// definitions each within the limit would add up to a type that is not.
//
// That covers named types without parameters. An application of one with
// parameters ('data W a = [[..[a]..]]', then 'W (W (W int))') is not unrolled
// here: it measures as its body or its argument, whichever is deeper, plus a
// few levels, where unrolled it is the sum of them. So such applications can
// still stand for a type past the limit; some walks that unroll them have a
// guard of their own (the LLVM type translation, repTypeWithin in type.C) and
// the rest have not been audited (sizeOfF, encodeMonoTypeF,
// unaliasPrimTypesF).
struct subTermsOfTypeF : public switchType<UnitV> {
  NestedTerms* out;
  explicit subTermsOfTypeF(NestedTerms* out) : out(out) { }

  void add(const MonoTypePtr& t) const { if (t) { this->out->push_back(NestedTerm(t)); } }
  void add(const MonoTypes& ts)  const { for (const auto& t : ts) { add(t); } }

  UnitV with(const Prim* v)    const override { add(v->representation()); return unitv; }
  UnitV with(const OpaquePtr*) const override { return unitv; }
  UnitV with(const TVar*)      const override { return unitv; }
  UnitV with(const TGen*)      const override { return unitv; }
  UnitV with(const TString*)   const override { return unitv; }
  UnitV with(const TLong*)     const override { return unitv; }

  UnitV with(const TAbs* v)       const override { add(v->body()); return unitv; }
  UnitV with(const TApp* v)       const override { add(v->fn()); add(v->args()); return unitv; }
  UnitV with(const FixedArray* v) const override { add(v->type()); add(v->length()); return unitv; }
  UnitV with(const Array* v)      const override { add(v->type()); return unitv; }
  UnitV with(const Func* v)       const override { add(v->argument()); add(v->result()); return unitv; }
  UnitV with(const Exists* v)     const override { add(v->absType()); return unitv; }
  UnitV with(const Recursive* v)  const override { add(v->recType()); return unitv; }

  UnitV with(const Variant* v) const override {
    for (const auto& m : v->members()) {
      add(m.type);
    }
    return unitv;
  }

  UnitV with(const Record* v) const override {
    for (const auto& m : v->members()) {
      add(m.type);
    }
    return unitv;
  }

  UnitV with(const TExpr* v) const override {
    if (v->expr()) {
      this->out->push_back(NestedTerm(v->expr()));
    }
    return unitv;
  }
};

static NestedTerms subTerms(const NestedTerm& x) {
  NestedTerms r;
  if (x.e) {
    for (const auto& c : subExprs(x.e)) {
      if (c) {
        r.push_back(NestedTerm(c));
      }
    }
    if (const Assump* a = is<Assump>(x.e)) {
      if (a->ty()) {
        subTermsOfTypeF f(&r);
        for (const auto& c : a->ty()->constraints()) {
          if (c) {
            f.add(c->arguments());
          }
        }
        f.add(a->ty()->monoType());
      }
    }
  } else {
    switchOf(x.t, subTermsOfTypeF(&r));
  }
  return r;
}

// the depths of types already measured, kept with the types themselves so
// that an address found here is that of a live type
using KnownTypeDepths = std::unordered_map<const MonoType*, std::pair<MonoTypePtr, size_t>>;

// The depths remembered on this thread while a NestingDepthScope is open
// (see lang/expr.H), and how many terms have been walked to measure nesting.
//
// A type that quotes an expression is not remembered, nor is a type over one:
// such a type is found by what its expression is made of, but the expression
// inside it can be changed afterwards (its setters, the types that TypeOf
// annotates), and a depth remembered for it could then be out of date. What
// else is under a type cannot change once the type is made.
static thread_local KnownTypeDepths* knownTypeDepths    = nullptr;
static thread_local size_t           nestingTermsWalked = 0;

// (see abandonThreadWork, in lang/threadwork.H: the depths that an abandoned
// scope had remembered are left where they are, as its destructor would have
// freed them and never ran; and a drain of released expressions that was
// abandoned is no longer under way, so the next release drains what it left)
void abandonExprWork(AbandonedThreadWork* was) {
  was->exprDepths   = knownTypeDepths != nullptr;
  was->exprReleases = drainingReleases;

  knownTypeDepths  = nullptr;
  drainingReleases = false;
}

size_t nestingTermsMeasured() {
  return nestingTermsWalked;
}

struct NestingDepthScope::Known {
  KnownTypeDepths depths;
};

NestingDepthScope::NestingDepthScope() : known(nullptr) {
  if (knownTypeDepths == nullptr) {
    this->known     = new Known();
    knownTypeDepths = &this->known->depths;
  }
}

NestingDepthScope::~NestingDepthScope() {
  if (this->known != nullptr) {
    knownTypeDepths = nullptr;
    delete this->known;
  }
}

static size_t nestingDepth(const NestedTerm& root) {
  KnownTypeDepths* known = knownTypeDepths;

  // A term can reach the same sub-term by more than one path (types are
  // shared wherever they are equal), so depths are memoized -- without that,
  // a tree of shared sub-terms takes exponential time to measure.
  //
  // A term is finished, and its depth known, once all of its children are.
  // The stack is depth-first, so a child still unfinished when its parent is
  // expanded is pushed again above that parent, whether or not it is also
  // waiting further down for another parent: the nearer frame finishes it
  // first, and the further one is dropped when it is reached. (Leaving it to
  // the further frame measured the parent before the child, as if the child
  // were not there: '(T * [[[T]]])' came out shallower than '([[[T]]] * T)'.)
  // Each term is still expanded only once, so this pushes at most one frame
  // per edge.
  //
  // A term is entered at 0, which no finished term measures, when its
  // children are pushed. The terms in that state are the ones on the path
  // down to the frame on top, so a child found in it is its own ancestor,
  // and no walk over such an expression would finish (an expression can be
  // made so through its setters; a type cannot).
  const size_t inProgress = 0;
  std::unordered_map<const void*, size_t> depths;
  std::unordered_set<const void*> quoting; // the types here that have an expression somewhere under them

  auto finished = [&](const NestedTerm& x, size_t* d) -> bool {
    auto k = depths.find(x.id());
    if (k != depths.end()) {
      if (k->second == inProgress) {
        throw std::runtime_error("expression contains itself as a sub-expression");
      }
      *d = k->second;
      return true;
    }
    if (known != nullptr && x.t) {
      auto kt = known->find(x.t.get());
      if (kt != known->end()) {
        *d = kt->second.second;
        return true;
      }
    }
    return false;
  };

  using Frame = std::pair<NestedTerm, bool>; // the term, and whether its children are on the stack
  std::vector<Frame> stack;
  stack.push_back(Frame(root, false));

  size_t rootDepth = 0;
  while (!stack.empty()) {
    if (!stack.back().second) {
      const NestedTerm x = stack.back().first;

      size_t d = 0;
      if (finished(x, &d)) {
        // finished through another parent since this was pushed (or, for
        // the root, known from an earlier measurement)
        if (stack.size() == 1) {
          rootDepth = d;
        }
        stack.pop_back();
        continue;
      }
      stack.back().second = true;
      depths[x.id()] = inProgress;
      ++nestingTermsWalked;

      for (const auto& c : subTerms(x)) {
        ++nestingTermsWalked; // (a term costs what it has under it, the same sub-term 200 times or 200 of them)
        if (!finished(c, &d)) {
          stack.push_back(Frame(c, false));
        }
      }
    } else {
      // every child was finished or pushed above this frame, and everything
      // above it has since been popped, so every child is finished now
      const NestedTerm x = stack.back().first;
      stack.pop_back();

      size_t d       = 1;
      bool   quotes  = false;
      for (const auto& c : subTerms(x)) {
        size_t cd = 0;
        finished(c, &cd);
        d = std::max(d, cd + 1);
        quotes = quotes || !c.t || quoting.count(c.id()) != 0;
      }
      depths[x.id()] = d;
      if (x.t) {
        if (quotes) {
          quoting.insert(x.id());
        } else if (known != nullptr) {
          (*known)[x.t.get()] = std::make_pair(x.t, d);
        }
      }
      if (stack.empty()) {
        rootDepth = d;
      }
    }
  }

  return rootDepth;
}

size_t nestingDepth(const ExprPtr& root) {
  return root ? nestingDepth(NestedTerm(root)) : 0;
}

size_t nestingDepth(const MonoTypePtr& root) {
  return root ? nestingDepth(NestedTerm(root)) : 0;
}

void releaseNesting(ExprPtr& root) {
  if (!root) {
    return;
  }

  // hold a reference to every sub-expression before letting go of the root:
  // with that second reference in hand, releasing a level only decrements its
  // children rather than destroying them in turn, so the destructor chain never
  // runs deeper than one level
  Exprs nodes;
  Exprs pending = list(root);
  root.reset();

  while (!pending.empty()) {
    const ExprPtr e = pending.back();
    pending.pop_back();

    for (const auto& c : subExprs(e)) {
      if (c) {
        pending.push_back(c);
      }
    }
    nodes.push_back(e);
  }

  // released from the root down, so that each level is already unreferenced by
  // its parent by the time it is dropped here
  for (auto& n : nodes) {
    n.reset();
  }
}

const size_t maxExprNestingDepth = 1000;

[[noreturn]] static void throwNestsTooDeep(const char* what, size_t d) {
  throw std::runtime_error(
    std::string(what) + " nests " + str::from(d) + " levels deep, past the limit of " + str::from(maxExprNestingDepth)
  );
}

void checkNestingDepth(const ExprPtr& e) {
  const size_t d = nestingDepth(e);
  if (d > maxExprNestingDepth) {
    throwNestsTooDeep("Expression", d);
  }
}

void checkNestingDepth(const MonoTypePtr& t) {
  const size_t d = nestingDepth(t);
  if (d > maxExprNestingDepth) {
    throwNestsTooDeep("Type", d);
  }
}

// a convenient encapsulation of type-directed term transformation (e.g.: for unqualification)
QualTypePtr switchExprTyFn::withTy(const QualTypePtr& qt) const {
  return qt;
}

ExprPtr switchExprTyFn::wrapWithTy(const QualTypePtr& qty, Expr* e) const {
  e->type(withTy(qty));
  return ExprPtr(e);
}

Case::Bindings switchOf(const Case::Bindings& bs, const switchExpr<ExprPtr>& f) {
  Case::Bindings r;
  for (const auto &b : bs) {
    r.push_back(Case::Binding(b.selector, b.vname, switchOf(b.exp, f)));
  }
  return r;
}

Switch::Bindings switchOf(const Switch::Bindings& bs, const switchExpr<ExprPtr>& f) {
  Switch::Bindings r;
  for (const auto& b : bs) {
    r.push_back(Switch::Binding(b.value, switchOf(b.exp, f)));
  }
  return r;
}

ExprPtr switchExprTyFn::withConst(const Expr* v)      const { return wrapWithTy(v->type(), v->clone()); }
ExprPtr switchExprTyFn::with     (const Var* v)       const { return wrapWithTy(v->type(), v->clone()); }
ExprPtr switchExprTyFn::with     (const Let* v)       const { return wrapWithTy(v->type(), new Let(v->var(), switchOf(v->varExpr(), *this), switchOf(v->bodyExpr(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const Fn* v)        const { return wrapWithTy(v->type(), new Fn(v->varNames(), switchOf(v->body(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const App* v)       const { return wrapWithTy(v->type(), new App(switchOf(v->fn(), *this), switchOf(v->args(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const Assign* v)    const { return wrapWithTy(v->type(), new Assign(switchOf(v->left(), *this), switchOf(v->right(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const MkArray* v)   const { return wrapWithTy(v->type(), new MkArray(switchOf(v->values(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const MkVariant* v) const { return wrapWithTy(v->type(), new MkVariant(v->label(), switchOf(v->value(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const MkRecord* v)  const { return wrapWithTy(v->type(), new MkRecord(switchOf(v->fields(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const AIndex* v)    const { return wrapWithTy(v->type(), new AIndex(switchOf(v->array(), *this), switchOf(v->index(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const Proj* v)      const { return wrapWithTy(v->type(), new Proj(switchOf(v->record(), *this), v->field(), v->la())); }
ExprPtr switchExprTyFn::with     (const Assump* v)    const { return wrapWithTy(v->type(), new Assump(switchOf(v->expr(), *this), withTy(v->ty()), v->la())); }
ExprPtr switchExprTyFn::with     (const Pack* v)      const { return wrapWithTy(v->type(), new Pack(switchOf(v->expr(), *this), v->la())); }
ExprPtr switchExprTyFn::with     (const Unpack* v)    const { return wrapWithTy(v->type(), new Unpack(v->varName(), switchOf(v->package(), *this), switchOf(v->expr(), *this), v->la())); }

ExprPtr switchExprTyFn::with(const LetRec* v) const {
  LetRec::Bindings bs;
  for (const auto& b : v->bindings()) {
    bs.push_back(LetRec::Binding(b.first, switchOf(b.second, *this)));
  }
  return wrapWithTy(v->type(), new LetRec(bs, switchOf(v->bodyExpr(), *this), v->la()));
}

ExprPtr switchExprTyFn::with(const Case* v) const {
  ExprPtr de = v->defaultExpr();
  if (de.get() != nullptr) { de = switchOf(de, *this); }

  return wrapWithTy(v->type(), new Case(switchOf(v->variant(), *this), switchOf(v->bindings(), *this), de, v->la()));
}

ExprPtr switchExprTyFn::with(const Switch* v) const {
  ExprPtr de = v->defaultExpr();
  if (de) { de = switchOf(de, *this); }

  return wrapWithTy(v->type(), new Switch(switchOf(v->expr(), *this), switchOf(v->bindings(), *this), de, v->la()));
}

// mutable type-translation in terms
UnitV switchOf(const Case::Bindings& bs, const switchExprTyFnM& f) {
  for (const auto &b : bs) {
    switchOf(b.exp, const_cast<switchExprTyFnM&>(f));
  }
  return unitv;
}

UnitV switchOf(const Switch::Bindings& bs, const switchExprTyFnM& f) {
  for (const auto& b : bs) {
    switchOf(b.exp, const_cast<switchExprTyFnM&>(f));
  }
  return unitv;
}

QualTypePtr switchExprTyFnM::withTy(const QualTypePtr& qt) const {
  return qt;
}

UnitV switchExprTyFnM::updateTy(Expr* e) const {
  if (e->type() != QualTypePtr()) {
    e->type(withTy(e->type()));
  }
  return unitv;
}

UnitV switchExprTyFnM::with(Unit* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Bool* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Char* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Byte* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Short* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Int* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Long* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Int128* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Float* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Double* v) { return updateTy(v); }
UnitV switchExprTyFnM::with(Var* v) { return updateTy(v); }

UnitV switchExprTyFnM::with(Let* v) {
  switchOf(v->varExpr(), *this);
  switchOf(v->bodyExpr(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(LetRec* v) {
  for (const auto& b : v->bindings()) {
    switchOf(b.second, *this);
  }
  switchOf(v->bodyExpr(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Fn* v) {
  switchOf(v->body(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(App* v) {
  switchOf(v->fn(), *this);
  switchOf(v->args(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Assign* v) {
  switchOf(v->left(), *this);
  switchOf(v->right(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(MkArray* v) {
  switchOf(v->values(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(MkVariant* v) {
  switchOf(v->value(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(MkRecord* v) {
  switchOf(v->fields(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(AIndex* v) {
  switchOf(v->array(), *this);
  switchOf(v->index(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Case* v) {
  ExprPtr de = v->defaultExpr();
  if (de.get() != nullptr) { switchOf(de, *this); }

  switchOf(v->variant(), *this);
  switchOf(v->bindings(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Switch* v) {
  ExprPtr de = v->defaultExpr();
  if (de) { switchOf(de, *this); }

  switchOf(v->expr(), *this);
  switchOf(v->bindings(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Proj* v) {
  switchOf(v->record(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Assump* v) {
  switchOf(v->expr(), *this);
  v->ty(withTy(v->ty()));
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Pack* v) {
  switchOf(v->expr(), *this);
  return updateTy(v);
}

UnitV switchExprTyFnM::with(Unpack* v) {
  switchOf(v->package(), *this);
  switchOf(v->expr(), *this);
  return updateTy(v);
}

// lift any inferred type information to explicit assumptions (avoid losing type info over multiple runs of inference)
struct liftTypeAsAssumpF : public switchExprTyFn {
  const ExprPtr& setTy(const ExprPtr& e, const QualTypePtr& qty) const {
    e->type(qty);
    return e;
  }

  ExprPtr wrapWithTy(const QualTypePtr& qty, Expr* e) const override {
    if (qty != QualTypePtr()) {
      return setTy(ExprPtr(new Assump(setTy(ExprPtr(e), qty), qty, e->la())), qty);
    } else {
      return ExprPtr(e);
    }
  }
};


unsolved_constraints::unsolved_constraints(const LexicalAnnotation&  la, const std::string& msg, const Constraints& cs) : annotated_error(la, msg), cs(cs) { }
unsolved_constraints::unsolved_constraints(const LexicallyAnnotated& la, const std::string& msg, const Constraints& cs) : annotated_error(la, msg), cs(cs) { }
const Constraints& unsolved_constraints::constraints() const { return this->cs; }

const MonoTypePtr& requireMonotype(const TEnvPtr& tenv, const ExprPtr& e) {
  if (e->type() == QualTypePtr()) {
    throw annotated_error(*e, "Expression '" + show(e) + "' not explicitly annotated.  Internal compiler error.");
  }

  if (!e->type()->constraints().empty()) {
    Constraints cs = expandHiddenTCs(tenv, simplifyVarNames(e->type())->constraints());
    std::ostringstream ss;
    ss << "Failed to compile expression due to unresolved type constraint" << (cs.size() > 1 ? "s" : "");
    throw unsolved_constraints(*e, ss.str(), cs);
  }
  
  return e->type()->monoType();
}

MonoTypes requireMonotype(const TEnvPtr& tenv, const Exprs& es) {
  MonoTypes r;
  for (const auto& e : es) {
    r.push_back(requireMonotype(tenv, e));
  }
  return r;
}

ExprPtr liftTypesAsAssumptions(const ExprPtr& e) {
  return switchOf(e, liftTypeAsAssumpF());
}

struct stripAssumpF : public switchExprTyFn {
  ExprPtr with(const Assump* v) const override {
    return switchOf(v->expr(), *this);
  }
};

ExprPtr stripExplicitAssumptions(const ExprPtr& e) {
  return switchOf(e, stripAssumpF());
}

const ExprPtr& stripAssumpHead(const ExprPtr& e) {
  if (const Assump* ae = is<Assump>(e)) {
    return stripAssumpHead(ae->expr());
  } else {
    return e;
  }
}

// find the set of free variables in an expression
//
// this is one walk that adds names to one result set (making a set at each node and merging
// the sets on the way up copies every name once per level of nesting)
//
// 'bound' counts, for each name, the binders for it that enclose the current point
// (a count rather than a flag, so that a name bound again inside its own scope is still
// bound when the inner binder is left)
struct freeVarF : public switchExprC<UnitV> {
  using BoundVars = std::map<std::string, size_t>;

  VarSet*    out;
  BoundVars* bound;
  freeVarF(VarSet* out, BoundVars* bound) : out(out), bound(bound) { }

  void bind(const std::string& vn) const { ++(*this->bound)[vn]; }
  void unbind(const std::string& vn) const { --(*this->bound)[vn]; }
  void bind(const str::seq& vns) const { for (const auto& vn : vns) { bind(vn); } }
  void unbind(const str::seq& vns) const { for (const auto& vn : vns) { unbind(vn); } }

  void walk(const ExprPtr& e) const { switchOf(e, *this); }
  void walk(const Exprs& es) const { for (const auto& e : es) { walk(e); } }

  UnitV withConst(const Expr*) const override { return unitv; }

  UnitV with(const Var* v) const override {
    auto b = this->bound->find(v->value());
    if (b == this->bound->end() || b->second == 0) {
      this->out->insert(v->value());
    }
    return unitv;
  }

  // the bound expression is outside of the scope of the name that it's bound to
  UnitV with(const Let* v) const override {
    walk(v->varExpr());
    bind(v->var());
    walk(v->bodyExpr());
    unbind(v->var());
    return unitv;
  }

  // every bound expression is inside of the scope of every name bound here
  UnitV with(const LetRec* v) const override {
    str::seq vns = v->varNames();
    bind(vns);
    for (const auto& b : v->bindings()) {
      walk(b.second);
    }
    walk(v->bodyExpr());
    unbind(vns);
    return unitv;
  }

  UnitV with(const Fn* v) const override {
    bind(v->varNames());
    walk(v->body());
    unbind(v->varNames());
    return unitv;
  }

  UnitV with(const App* v)       const override { walk(v->fn()); walk(v->args()); return unitv; }
  UnitV with(const Assign* v)    const override { walk(v->left()); walk(v->right()); return unitv; }
  UnitV with(const MkArray* v)   const override { walk(v->values()); return unitv; }
  UnitV with(const MkVariant* v) const override { walk(v->value()); return unitv; }
  UnitV with(const AIndex* v)    const override { walk(v->array()); walk(v->index()); return unitv; }
  UnitV with(const Proj* v)      const override { walk(v->record()); return unitv; }
  UnitV with(const Assump* v)    const override { walk(v->expr()); return unitv; }
  UnitV with(const Pack* v)      const override { walk(v->expr()); return unitv; }

  UnitV with(const MkRecord* v) const override {
    for (const auto& f : v->fields()) {
      walk(f.second);
    }
    return unitv;
  }

  // the package is outside of the scope of the name that it's unpacked to
  UnitV with(const Unpack* v) const override {
    walk(v->package());
    bind(v->varName());
    walk(v->expr());
    unbind(v->varName());
    return unitv;
  }

  // each case binds its name in its own result only (not in the variant, another case or the default)
  UnitV with(const Case* v) const override {
    walk(v->variant());
    for (const auto& b : v->bindings()) {
      bind(b.vname);
      walk(b.exp);
      unbind(b.vname);
    }
    if (v->defaultExpr().get() != nullptr) {
      walk(v->defaultExpr());
    }
    return unitv;
  }

  // a switch binds no names
  UnitV with(const Switch* v) const override {
    walk(v->expr());
    for (const auto& sb : v->bindings()) {
      walk(sb.exp);
    }
    if (v->defaultExpr()) {
      walk(v->defaultExpr());
    }
    return unitv;
  }
};

VarSet freeVars(const ExprPtr& e) {
  return freeVars(*e);
}

VarSet freeVars(const Expr& e) {
  VarSet              r;
  freeVarF::BoundVars bound;
  switchOf(e, freeVarF(&r, &bound));
  return r;
}

// find the set of type variables in an expression
struct etvarNamesF : public switchExprC<UnitV> {
  NameSet* out;
  etvarNamesF(NameSet* out) : out(out) { }
  UnitV an(const Expr* v) const { if (v->type()) { tvarNames(v->type(), this->out); } return unitv; }

  UnitV withConst(const Expr*)        const override { return unitv; }
  UnitV with     (const Var* v)       const override { return an(v); }
  UnitV with     (const Let* v)       const override { switchOf(v->varExpr(), *this); switchOf(v->bodyExpr(), *this); return an(v); }
  UnitV with     (const Fn* v)        const override { switchOf(v->body(), *this); return an(v); }
  UnitV with     (const App* v)       const override { switchOf(v->fn(), *this); switchOf(v->args(), *this); return an(v); }
  UnitV with     (const Assign* v)    const override { switchOf(v->left(), *this); switchOf(v->right(), *this); return an(v); }
  UnitV with     (const MkArray* v)   const override { switchOf(v->values(), *this); return an(v); }
  UnitV with     (const MkVariant* v) const override { switchOf(v->value(), *this); return an(v); }
  UnitV with     (const MkRecord* v)  const override { switchOf(exprs(v->fields()), *this); return an(v); }
  UnitV with     (const AIndex* v)    const override { switchOf(v->array(), *this); switchOf(v->index(), *this); return an(v); }
  UnitV with     (const Proj* v)      const override { switchOf(v->record(), *this); return an(v); }
  UnitV with     (const Assump* v)    const override { switchOf(v->expr(), *this); tvarNames(v->ty(), this->out); return an(v); }
  UnitV with     (const Pack* v)      const override { switchOf(v->expr(), *this); return an(v); }
  UnitV with     (const Unpack* v)    const override { switchOf(v->package(), *this); switchOf(v->expr(), *this); return an(v); }
  
  UnitV with(const LetRec* v) const override {
    for (const auto& b : v->bindings()) {
      switchOf(b.second, *this);
    }
    switchOf(v->bodyExpr(), *this);
    return an(v);
  }

  UnitV with(const Case* v) const override {
    switchOf(v->variant(), *this);
    for (const auto &b : v->bindings()) {
      switchOf(b.exp, *this);
    }
    if (v->defaultExpr().get() != nullptr) {
      switchOf(v->defaultExpr(), *this);
    }
    return an(v);
  }

  UnitV with(const Switch* v) const override {
    switchOf(v->expr(), *this);
    for (const auto& sb : v->bindings()) {
      switchOf(sb.exp, *this);
    }
    if (v->defaultExpr()) {
      switchOf(v->defaultExpr(), *this);
    }
    return an(v);
  }
};

NameSet tvarNames(const ExprPtr& e) {
  NameSet r;
  switchOf(e, etvarNamesF(&r));
  return r;
}

// generate a format expression from a format string
ExprPtr fmtFoldConst(const ExprPtr& e, const std::string& c) {
  return fncall(var("append", e->la()), list(e, ExprPtr(mkarray(c, e->la()))), e->la());
}

ExprPtr fmtFoldExpr(const ExprPtr& e, const std::string& expr) {
  return fncall(var("append", e->la()), list(e, fncall(var("format", e->la()), list(var(expr, e->la())), e->la())), e->la());
}

ExprPtr mkFormatExpr(const std::string& fmt, const LexicalAnnotation& la) {
  if (fmt.empty()) {
    return ExprPtr(mkarray("", la));
  } else {
    return str::foldWithFormat(str::trimq(fmt, '`'), ExprPtr(mkarray("", la)), &fmtFoldConst, &fmtFoldExpr);
  }
}

PrimitivePtr mkTimespanPrim(const str::seq& x, const LexicalAnnotation& la) {
  return PrimitivePtr(new Long(readTimespan(x), la));
}
ExprPtr mkTimespanExpr(const str::seq& x, const LexicalAnnotation& la) {
  return assume(fncall(var("convert", la), list(ExprPtr(new Long(readTimespan(x), la))), la), qualtype(primty("timespan", primty("long"))), la);
}

PrimitivePtr mkTimePrim(const std::string& x, const LexicalAnnotation& la) {
  return PrimitivePtr(new Long(readTime(x), la));
}
ExprPtr mkTimeExpr(const std::string& x, const LexicalAnnotation& la) {
  return assume(fncall(var("convert", la), list(ExprPtr(new Long(readTime(x), la))), la), qualtype(primty("time", primty("long"))), la);
}

PrimitivePtr mkDateTimePrim(const std::string& x, const LexicalAnnotation& la) {
  return PrimitivePtr(new Long(readDateTime(x), la));
}
ExprPtr mkDateTimeExpr(const std::string& x, const LexicalAnnotation& la) {
  return assume(fncall(var("convert", la), list(ExprPtr(new Long(readDateTime(x), la))), la), qualtype(primty("datetime", primty("long"))), la);
}

// support a binary codec for expressions
void encode(const Case::Binding& b, std::ostream& out) {
  encode(b.selector, out);
  encode(b.vname,    out);
  encode(b.exp,      out);
}

void decode(Case::Binding* b, std::istream& in) {
  decode(&b->selector, in);
  decode(&b->vname,    in);
  decode(&b->exp,      in);
}

void encode(const Switch::Binding& b, std::ostream& out) {
  encode(b.value, out);
  encode(b.exp,   out);
}

void decode(Switch::Binding* b, std::istream& in) {
  decode(&b->value, in);
  decode(&b->exp,   in);
}

struct encodeExprF : public switchExpr<UnitV> {
  std::ostream& out;
  encodeExprF(std::ostream& out) : out(out) { }

  UnitV with(const Unit*) const override {
    encode(Unit::type_case_id, this->out);
    return unitv;
  }

  UnitV with(const Bool* v) const override {
    encode(Bool::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Char* v) const override {
    encode(Char::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Byte* v) const override {
    encode(Byte::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Short* v) const override {
    encode(Short::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Int* v) const override {
    encode(Int::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Long* v) const override {
    encode(Long::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Int128* v) const override {
    encode(Int128::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Float* v) const override {
    encode(Float::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Double* v) const override {
    encode(Double::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const Var* v) const override {
    encode(Var::type_case_id, this->out);
    encode(v->value(), this->out);
    return unitv;
  }
  
  UnitV with(const Let* v) const override {
    encode(Let::type_case_id, this->out);
    encode(v->var(),      this->out);
    encode(v->varExpr(),  this->out);
    encode(v->bodyExpr(), this->out);
    return unitv;
  }

  UnitV with(const LetRec* v) const override {
    encode(LetRec::type_case_id, this->out);
    encode(v->bindings(), this->out);
    encode(v->bodyExpr(), this->out);
    return unitv;
  }
  
  UnitV with(const Fn* v) const override {
    encode(Fn::type_case_id, this->out);
    encode(v->varNames(), this->out);
    encode(v->body(),     this->out);
    return unitv;
  }
  
  UnitV with(const App* v) const override {
    encode(App::type_case_id, this->out);
    encode(v->fn(),   this->out);
    encode(v->args(), this->out);
    return unitv;
  }
  
  UnitV with(const Assign* v) const override {
    encode(Assign::type_case_id, this->out);
    encode(v->left(),  this->out);
    encode(v->right(), this->out);
    return unitv;
  }

  UnitV with(const MkArray* v) const override {
    encode(MkArray::type_case_id, this->out);
    encode(v->values(), this->out);
    return unitv;
  }

  UnitV with(const MkVariant* v) const override {
    encode(MkVariant::type_case_id, this->out);
    encode(v->label(), this->out);
    encode(v->value(), this->out);
    return unitv;
  }

  UnitV with(const MkRecord* v) const override {
    encode(MkRecord::type_case_id, this->out);
    encode(v->fields(), this->out);
    return unitv;
  }

  UnitV with(const AIndex* v) const override {
    encode(AIndex::type_case_id, this->out);
    encode(v->array(), this->out);
    encode(v->index(), this->out);
    return unitv;
  }

  UnitV with(const Case* v) const override {
    encode(Case::type_case_id, this->out);
    encode(v->variant(), this->out);
    encode(v->bindings(), this->out);
    if (v->defaultExpr()) {
      encode(true,             this->out);
      encode(v->defaultExpr(), this->out);
    } else {
      encode(false, this->out);
    }
    return unitv;
  }
  
  UnitV with(const Switch* v) const override {
    encode(Switch::type_case_id, this->out);
    encode(v->expr(), this->out);
    encode(v->bindings(), this->out);
    if (v->defaultExpr()) {
      encode(true, this->out);
      encode(v->defaultExpr(), this->out);
    } else {
      encode(false, this->out);
    }
    return unitv;
  }
 
  UnitV with(const Proj* v) const override {
    encode(Proj::type_case_id, this->out);
    encode(v->record(), this->out);
    encode(v->field(),  this->out);
    return unitv;
  }
  
  UnitV with(const Assump* v) const override {
    encode(Assump::type_case_id, this->out);
    encode(v->expr(), this->out);
    encode(v->ty(),   this->out);
    return unitv;
  }

  UnitV with(const Pack* v) const override {
    encode(Pack::type_case_id, this->out);
    encode(v->expr(), this->out);
    return unitv;
  }
  
  UnitV with(const Unpack* v) const override {
    encode(Unpack::type_case_id, this->out);
    encode(v->varName(), this->out);
    encode(v->package(), this->out);
    encode(v->expr(),    this->out);
    return unitv;
  }
};

void encode(const PrimitivePtr& p, std::ostream& out) {
  encode(std::static_pointer_cast<Expr>(p), out);
}

// A primitive is encoded as a plain expression, so what comes back is whatever
// expression the input names -- it is not necessarily a Primitive. Decoding a
// case id into a PrimitivePtr must therefore be a checked conversion: these
// bytes can come from a file or an untrusted peer, and a Switch binding holds
// its selector as a Primitive and calls Primitive's virtuals on it. Casting the
// pointer unchecked would dispatch those calls through the vtable of an
// unrelated Expr subclass and read past the end of the object.
void decode(PrimitivePtr* p, std::istream& in) {
  ExprPtr e;
  decode(&e, in);

  PrimitivePtr r = std::dynamic_pointer_cast<Primitive>(e);
  if (!r) {
    throw std::runtime_error(
      "Expected a primitive constant in encoded expression, but found: " + show(e));
  }
  *p = r;
}

void encode(const ExprPtr& e, std::ostream& out) {
  try {
    switchOf(e, encodeExprF(out));

    if (e->type()) {
      encode(true, out);
      encode(e->type(), out);
    } else {
      encode(false, out);
    }
  } catch (std::exception& ex) {
    std::cout << "while encoding expression:" << std::endl << showAnnotated(e) << std::endl;
    throw;
  }
}

// Every nested expression is decoded through decode(ExprPtr*) below, which
// recurs once per level of nesting, and decodeNesting bounds how deep that
// goes so that a description from an untrusted source cannot run the stack
// out. The bound only means something if each level costs a bounded, and
// small, amount of stack -- which one function holding the locals of every
// node kind at once does not: unoptimized, each of those locals has its own
// slot in the frame whether its case runs or not, and under AddressSanitizer
// each carries redzones besides, so a frame of that shape came to over 4KB
// and two thousand of them overran an 8MB stack before the bound was
// reached (TypeInf.DecodeRejectsDeeplyNestedDescriptions, under the
// sanitizer builds). So each kind is decoded by a function of its own, and
// the frame that recurs holds only that kind's locals.
//
// Each of those functions is marked noinline, because splitting them out is
// not enough by itself: each has one caller, so an optimizing build inlines
// all of them back into decodeExprNode, and that into decode, which brings
// back the one large frame. Under the OSS-Fuzz build (-O1 with
// AddressSanitizer) that frame was 3.6KB, so the 2000 levels the bound allows
// needed about 7MB of stack: a 4MB stack ran out at about 1300 levels, and
// ClusterFuzz's ran out short of the bound too (OSS-Fuzz issue 569129860,
// fuzz/corpus/type-decode/ossfuzz_569129860_deep_expr.bin).
namespace {

[[gnu::noinline]] ExprPtr decodeUnit(std::istream&) {
  return ExprPtr(new Unit(LexicalAnnotation::null()));
}

template <typename Node, typename T>
  [[gnu::noinline]] ExprPtr decodePrim(std::istream& in) {
    T x = T();
    decode(&x, in);
    return ExprPtr(new Node(x, LexicalAnnotation::null()));
  }

[[gnu::noinline]] ExprPtr decodeVar(std::istream& in) {
  std::string x;
  decode(&x, in);
  return ExprPtr(new Var(x, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeLet(std::istream& in) {
  std::string vn;
  ExprPtr     ve;
  ExprPtr     be;

  decode(&vn, in);
  decode(&ve, in);
  decode(&be, in);

  return ExprPtr(new Let(vn, ve, be, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeLetRec(std::istream& in) {
  LetRec::Bindings bs;
  ExprPtr          e;

  decode(&bs, in);
  decode(&e,  in);

  return ExprPtr(new LetRec(bs, e, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeFn(std::istream& in) {
  Fn::VarNames args;
  ExprPtr      b;

  decode(&args, in);
  decode(&b,    in);

  return ExprPtr(new Fn(args, b, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeApp(std::istream& in) {
  ExprPtr f;
  Exprs   args;

  decode(&f,    in);
  decode(&args, in);

  return ExprPtr(new App(f, args, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeAssign(std::istream& in) {
  ExprPtr le;
  ExprPtr re;

  decode(&le, in);
  decode(&re, in);

  return ExprPtr(new Assign(le, re, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeMkArray(std::istream& in) {
  Exprs es;
  decode(&es, in);
  return ExprPtr(new MkArray(es, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeMkVariant(std::istream& in) {
  std::string lbl;
  ExprPtr     v;

  decode(&lbl, in);
  decode(&v,   in);

  return ExprPtr(new MkVariant(lbl, v, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeMkRecord(std::istream& in) {
  MkRecord::FieldDefs fs;
  decode(&fs, in);
  return ExprPtr(new MkRecord(fs, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeAIndex(std::istream& in) {
  ExprPtr a;
  ExprPtr i;

  decode(&a, in);
  decode(&i, in);

  return ExprPtr(new AIndex(a, i, LexicalAnnotation::null()));
}

// Case and Switch are encoded alike: the scrutinee, the bindings, then a
// flag saying whether a default expression follows
template <typename Node>
  [[gnu::noinline]] ExprPtr decodeCaseLike(std::istream& in) {
    ExprPtr v;
    typename Node::Bindings bs;

    decode(&v,  in);
    decode(&bs, in);

    // The Switch type-inference path inspects binding zero.  Preserve that
    // invariant at the binary trust boundary without changing Case, whose
    // default-only form does not make that assumption.
    if (Node::type_case_id == Switch::type_case_id && bs.empty()) {
      throw std::runtime_error("Invalid encoded switch expression: empty binding set");
    }

    bool hasDef = false;
    decode(&hasDef, in);
    if (hasDef) {
      ExprPtr d;
      decode(&d, in);
      return ExprPtr(new Node(v, bs, d, LexicalAnnotation::null()));
    } else {
      return ExprPtr(new Node(v, bs, LexicalAnnotation::null()));
    }
  }

[[gnu::noinline]] ExprPtr decodeProj(std::istream& in) {
  ExprPtr     r;
  std::string f;

  decode(&r, in);
  decode(&f, in);

  return ExprPtr(new Proj(r, f, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeAssump(std::istream& in) {
  ExprPtr     e;
  QualTypePtr t;

  decode(&e, in);
  decode(&t, in);

  return ExprPtr(new Assump(e, t, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodePack(std::istream& in) {
  ExprPtr e;
  decode(&e, in);
  return ExprPtr(new Pack(e, LexicalAnnotation::null()));
}

[[gnu::noinline]] ExprPtr decodeUnpack(std::istream& in) {
  std::string vn;
  ExprPtr     p;
  ExprPtr     e;

  decode(&vn, in);
  decode(&p,  in);
  decode(&e,  in);

  return ExprPtr(new Unpack(vn, p, e, LexicalAnnotation::null()));
}

ExprPtr decodeExprNode(int cid, std::istream& in) {
  switch (cid) {
  case Unit::type_case_id:      return decodeUnit(in);
  case Bool::type_case_id:      return decodePrim<Bool,   bool>(in);
  case Char::type_case_id:      return decodePrim<Char,   char>(in);
  case Byte::type_case_id:      return decodePrim<Byte,   unsigned char>(in);
  case Short::type_case_id:     return decodePrim<Short,  short>(in);
  case Int::type_case_id:       return decodePrim<Int,    int>(in);
  case Long::type_case_id:      return decodePrim<Long,   long>(in);
  case Int128::type_case_id:    return decodePrim<Int128, int128_t>(in);
  case Float::type_case_id:     return decodePrim<Float,  float>(in);
  case Double::type_case_id:    return decodePrim<Double, double>(in);
  case Var::type_case_id:       return decodeVar(in);
  case Let::type_case_id:       return decodeLet(in);
  case LetRec::type_case_id:    return decodeLetRec(in);
  case Fn::type_case_id:        return decodeFn(in);
  case App::type_case_id:       return decodeApp(in);
  case Assign::type_case_id:    return decodeAssign(in);
  case MkArray::type_case_id:   return decodeMkArray(in);
  case MkVariant::type_case_id: return decodeMkVariant(in);
  case MkRecord::type_case_id:  return decodeMkRecord(in);
  case AIndex::type_case_id:    return decodeAIndex(in);
  case Case::type_case_id:      return decodeCaseLike<Case>(in);
  case Switch::type_case_id:    return decodeCaseLike<Switch>(in);
  case Proj::type_case_id:      return decodeProj(in);
  case Assump::type_case_id:    return decodeAssump(in);
  case Pack::type_case_id:      return decodePack(in);
  case Unpack::type_case_id:    return decodeUnpack(in);
  default:
    throw std::runtime_error("Internal error, cannot switch on unknown expression type: " + str::from(cid));
  }
}

}

void decode(ExprPtr* out, std::istream& in) {
  decodeNesting nesting;

  int cid = 0;
  decode(&cid, in);

  *out = decodeExprNode(cid, in);

  // pull out the annotated type if it's there
  bool hasType = false;
  decode(&hasType, in);

  if (hasType) {
    QualTypePtr qty;
    decode(&qty, in);
    (*out)->type(qty);
  }
}

// also encode/decode to/from raw byte arrays
void encode(const ExprPtr& e, std::vector<uint8_t>* d) {
  stream::raw_ostream<char> ds(d);
  encode(e, ds);
}

void decode(const std::vector<uint8_t>& d, ExprPtr* e) {
  stream::raw_istream<char> ds(d);
  return decode(e, ds);
}

// What identifies an expression inside a type (TExpr::make). It is written
// from the expression's structure rather than from how the expression prints,
// which says less than what it is made of: a variable whose name has a dot in
// it prints as a field access does, a double prints six significant digits,
// and the types an expression ascribes print without all that tells them
// apart. So here every node writes its kind, every name its length, and every
// constant its bytes (two doubles are the same constant if they are the same
// bits), and a type that the expression ascribes ('e :: T') is written as the
// type that it is: types are interned, so that is its address (and the
// addresses of what its constraints are applied to). Those types are handed
// back as well, every one whose address was written, for whoever keeps the
// key to hold on to -- an address only identifies a type for as long as the
// type is alive. (The types themselves, not the qualified type that the
// expression has them in: that one can be changed where it stands.)
//
// 'constrained' says whether a type that the expression ascribes has
// constraints. Copying an expression (clone()) copies such a type with any
// constraint that it repeats left out, so the key of the copy can differ from
// the key of what it was copied from: TExpr::make, which keeps a copy, takes
// the key from the copy for these.
//
// Not written: the type annotated on a node, which is what inference made of
// the expression where somebody used it, and where in a source file the
// expression was read from.
namespace {
struct identityOut {
  std::string* key;
  MonoTypes*   ascribed;
  bool*        constrained;

  template <typename T>
    void raw(const T& x) const { this->key->append(reinterpret_cast<const char*>(&x), sizeof(x)); }
  void tag(int cid)                const { raw(cid); }
  void count(size_t n)             const { raw(n); }
  void name(const std::string& x)  const { count(x.size()); this->key->append(x); }
  void type(const MonoTypePtr& t)  const { raw(reinterpret_cast<uintptr_t>(t.get())); this->ascribed->push_back(t); }
  void type(const QualTypePtr& qt) const {
    if (!qt) {
      count(0);
      return;
    }
    count(1 + qt->constraints().size());
    if (!qt->constraints().empty()) {
      *this->constrained = true;
    }
    for (const auto& c : qt->constraints()) {
      name(c->name());
      count(c->arguments().size());
      for (const auto& a : c->arguments()) {
        type(a);
      }
    }
    type(qt->monoType());
  }
};

struct exprIdentityF : public switchExpr<UnitV> {
  identityOut out;
  exprIdentityF(const identityOut& out) : out(out) { }

  void sub(const ExprPtr& e) const {
    if (e) {
      switchOf(e, *this);
    } else {
      out.tag(-1);
    }
  }
  void opt(const ExprPtr& e) const {
    out.raw(static_cast<uint8_t>(e ? 1 : 0));
    if (e) { sub(e); }
  }
  template <typename P>
    UnitV constant(const P* v) const {
      out.tag(P::type_case_id);
      out.raw(v->value());
      return unitv;
    }

  UnitV with(const Unit*)     const override { out.tag(Unit::type_case_id); return unitv; }
  UnitV with(const Bool*   v) const override { out.tag(Bool::type_case_id); out.raw(static_cast<uint8_t>(v->value() ? 1 : 0)); return unitv; }
  UnitV with(const Char*   v) const override { return constant(v); }
  UnitV with(const Byte*   v) const override { return constant(v); }
  UnitV with(const Short*  v) const override { return constant(v); }
  UnitV with(const Int*    v) const override { return constant(v); }
  UnitV with(const Int128* v) const override { return constant(v); }
  UnitV with(const Long*   v) const override { return constant(v); }
  UnitV with(const Float*  v) const override { return constant(v); }
  UnitV with(const Double* v) const override { return constant(v); }

  UnitV with(const Var* v) const override {
    out.tag(Var::type_case_id);
    out.name(v->value());
    return unitv;
  }

  UnitV with(const Let* v) const override {
    out.tag(Let::type_case_id);
    out.name(v->var());
    sub(v->varExpr());
    sub(v->bodyExpr());
    return unitv;
  }

  UnitV with(const LetRec* v) const override {
    out.tag(LetRec::type_case_id);
    out.count(v->bindings().size());
    for (const auto& b : v->bindings()) {
      out.name(b.first);
      sub(b.second);
    }
    sub(v->bodyExpr());
    return unitv;
  }

  UnitV with(const Fn* v) const override {
    out.tag(Fn::type_case_id);
    out.count(v->varNames().size());
    for (const auto& vn : v->varNames()) {
      out.name(vn);
    }
    sub(v->body());
    return unitv;
  }

  UnitV with(const App* v) const override {
    out.tag(App::type_case_id);
    sub(v->fn());
    out.count(v->args().size());
    for (const auto& a : v->args()) {
      sub(a);
    }
    return unitv;
  }

  UnitV with(const Assign* v) const override {
    out.tag(Assign::type_case_id);
    sub(v->left());
    sub(v->right());
    return unitv;
  }

  UnitV with(const MkArray* v) const override {
    out.tag(MkArray::type_case_id);
    out.count(v->values().size());
    for (const auto& x : v->values()) {
      sub(x);
    }
    return unitv;
  }

  UnitV with(const MkVariant* v) const override {
    out.tag(MkVariant::type_case_id);
    out.name(v->label());
    sub(v->value());
    return unitv;
  }

  UnitV with(const MkRecord* v) const override {
    out.tag(MkRecord::type_case_id);
    out.count(v->fields().size());
    for (const auto& f : v->fields()) {
      out.name(f.first);
      sub(f.second);
    }
    return unitv;
  }

  UnitV with(const AIndex* v) const override {
    out.tag(AIndex::type_case_id);
    sub(v->array());
    sub(v->index());
    return unitv;
  }

  UnitV with(const Case* v) const override {
    out.tag(Case::type_case_id);
    sub(v->variant());
    out.count(v->bindings().size());
    for (const auto& b : v->bindings()) {
      out.name(b.selector);
      out.name(b.vname);
      sub(b.exp);
    }
    opt(v->defaultExpr());
    return unitv;
  }

  UnitV with(const Switch* v) const override {
    out.tag(Switch::type_case_id);
    sub(v->expr());
    out.count(v->bindings().size());
    for (const auto& b : v->bindings()) {
      sub(b.value);
      sub(b.exp);
    }
    opt(v->defaultExpr());
    return unitv;
  }

  UnitV with(const Proj* v) const override {
    out.tag(Proj::type_case_id);
    sub(v->record());
    out.name(v->field());
    return unitv;
  }

  UnitV with(const Assump* v) const override {
    out.tag(Assump::type_case_id);
    sub(v->expr());
    out.type(v->ty());
    return unitv;
  }

  UnitV with(const Pack* v) const override {
    out.tag(Pack::type_case_id);
    sub(v->expr());
    return unitv;
  }

  UnitV with(const Unpack* v) const override {
    out.tag(Unpack::type_case_id);
    out.name(v->varName());
    sub(v->package());
    sub(v->expr());
    return unitv;
  }
};
}

void exprIdentity(const ExprPtr& e, std::string* key, MonoTypes* ascribed, bool* constrained) {
  *constrained = false;

  identityOut out;
  out.key         = key;
  out.ascribed    = ascribed;
  out.constrained = constrained;
  exprIdentityF(out).sub(e);
}

// determine whether or not an expression is fully annotated everywhere with a singular type
struct hasSingularTypeF : public switchExprC<bool> {
  bool withConst(const Expr* v) const override {
    return d(v);
  }

  bool with(const Var* v) const override {
    return d(v);
  }

  bool with(const Let* v) const override {
    return d(v) && r(v->varExpr()) && r(v->bodyExpr());
  }

  bool with(const LetRec* v) const override {
    if (!d(v) || !r(v->bodyExpr())) return false;

    for (const auto& b : v->bindings()) {
      if (!r(b.second)) {
        return false;
      }
    }
    return true;
  }

  bool with(const Fn* v) const override {
    return d(v) && r(v->body());
  }

  bool with(const App* v) const override {
    if (!d(v) || !r(v->fn())) return false;

    for (const auto& a : v->args()) {
      if (!r(a)) {
        return false;
      }
    }
    return true;
  }

  bool with(const Assign* v) const override {
    return d(v) && r(v->left()) && r(v->right());
  }

  bool with(const MkArray* v) const override {
    if (!d(v)) return false;
    for (const auto& val : v->values()) {
      if (!r(val)) return false;
    }
    return true;
  }

  bool with(const MkVariant* v) const override {
    return d(v) && r(v->value());
  }

  bool with(const MkRecord* v) const override {
    if (!d(v)) return false;
    for (const auto& f : v->fields()) {
      if (!r(f.second)) return false;
    }
    return true;
  }

  bool with(const AIndex* v) const override {
    return d(v) && r(v->array()) && r(v->index());
  }

  bool with(const Case* v) const override {
    if (!d(v) || !r(v->variant()) || (v->defaultExpr() && !r(v->defaultExpr()))) return false;
    for (const auto& b : v->bindings()) {
      if (!r(b.exp)) return false;
    }
    return true;
  }

  bool with(const Switch* v) const override {
    if (!d(v) || !r(v->expr()) || (v->defaultExpr() && !r(v->defaultExpr()))) return false;
    for (const auto& b : v->bindings()) {
      if (!r(b.exp)) return false;
    }
    return true;
  }

  bool with(const Proj* v) const override {
    return d(v) && r(v->record());
  }

  bool with(const Assump* v) const override {
    return d(v) && r(v->expr()) && isMonoSingular(v->ty());
  }

  bool with(const Pack* v) const override {
    return d(v) && r(v->expr());
  }

  bool with(const Unpack* v) const override {
    return d(v) && r(v->package()) && r(v->expr());
  }
private:
  bool d(const Expr*    v) const { return (v->type().get() != nullptr) && isMonoSingular(v->type()); }
  bool r(const ExprPtr& v) const { return switchOf(v, *this); }
};

bool hasSingularType(const ExprPtr& e) {
  return switchOf(e, hasSingularTypeF());
}

// determine the tgen size of types across an expression
struct tgenSizeExprF : public switchExprC<int> {
  int withConst(const Expr* v) const override {
    return d(v);
  }

  int with(const Var* v) const override {
    return d(v);
  }

  int with(const Let* v) const override {
    return c(c(d(v), r(v->varExpr())), r(v->bodyExpr()));
  }

  int with(const LetRec* v) const override {
    int x = c(d(v), r(v->bodyExpr()));
    for (const auto& b : v->bindings()) {
      x = c(x, r(b.second));
    }
    return x;
  }

  int with(const Fn* v) const override {
    return c(d(v), r(v->body()));
  }

  int with(const App* v) const override {
    int x = c(d(v), r(v->fn()));
    for (const auto& a : v->args()) {
      x = c(x, r(a));
    }
    return x;
  }

  int with(const Assign* v) const override {
    return c(c(d(v), r(v->left())), r(v->right()));
  }

  int with(const MkArray* v) const override {
    int x = d(v);
    for (const auto& val : v->values()) {
      x = c(x, r(val));
    }
    return x;
  }

  int with(const MkVariant* v) const override {
    return c(d(v), r(v->value()));
  }

  int with(const MkRecord* v) const override {
    int x = d(v);
    for (const auto& f : v->fields()) {
      x = c(x, r(f.second));
    }
    return x;
  }

  int with(const AIndex* v) const override {
    return c(c(d(v), r(v->array())), r(v->index()));
  }

  int with(const Case* v) const override {
    int x = c(d(v), r(v->variant()));
    if (v->defaultExpr()) x = c(x, r(v->defaultExpr()));
    for (const auto& b : v->bindings()) {
      x = c(x, r(b.exp));
    }
    return x;
  }

  int with(const Switch* v) const override {
    int x = c(d(v), r(v->expr()));
    if (v->defaultExpr()) x = c(x, r(v->defaultExpr()));
    for (const auto& b : v->bindings()) {
      x = c(x, r(b.exp));
    }
    return x;
  }

  int with(const Proj* v) const override {
    return c(d(v), r(v->record()));
  }

  int with(const Assump* v) const override {
    return c(c(d(v), r(v->expr())), tgenSize(v->ty()));
  }

  int with(const Pack* v) const override {
    return c(d(v), r(v->expr()));
  }

  int with(const Unpack* v) const override {
    return c(c(d(v), r(v->package())), r(v->expr()));
  }
private:
  int d(const Expr*    v) const { return v->type().get() != nullptr ? tgenSize(v->type()) : 0; }
  int r(const ExprPtr& v) const { return switchOf(v, *this); }
  int c(int x, int y)     const { return std::max<int>(x, y); }
};

int tgenSize(const ExprPtr& e) {
  return switchOf(e, tgenSizeExprF());
}

}

