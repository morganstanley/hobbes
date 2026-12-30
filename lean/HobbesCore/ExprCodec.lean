/-
The bytes an expression is written as, and the reading of them.

`encode` and `decode` in `lib/hobbes/lang/expr.C` write an expression as
bytes and read it back. A network server reads one that way from each
request to evaluate an expression, so `decode` reads bytes that somebody
else chose.

`decodeFromC` here follows `decode(ExprPtr*, std::istream&)` and the
functions it calls field by field, over the buffer that
`decode(const bytes&, ExprPtr*)` gives it, with a count kept of the reads it
starts. `decodeFrom` is what it gives. The readers of a number and of a name
are those of `HobbesCore/TypeCodec.lean` (in the C++ they are
`decode(T*, std::istream&)` and `ensureAvail` of `util/codec.H`, which refuse
the same reads), and a type that an expression carries is read by the reader
of types there. The refusals are told apart as that file tells them apart:
`truncated` is a read or a count that the bytes left have no room for,
`malformed` is a kind of expression that the reader has no case for, a flag
that is neither 0 nor 1, a type of no bytes, a `switch` with no cases or one
whose case is not a constant, and `tooDeep` is the limit on nesting.

What the reading of a type does besides reading its bytes is left out, as it
is there. That includes the decoding of an expression that a type quotes.

`difftest.sh` has `decode` here and `decode` in the C++ read the same
buffers, and compares what each makes of them (`difftest/exprcodec.C`).
-/
import HobbesCore.TypeCodecCost

namespace HobbesCore.ExprCodec

open HobbesCore.TypeCodec

/-! ## Expressions as they are written -/

mutual
/-- An expression as its bytes have it: what kind it is, and the type it is
annotated with if it is. -/
inductive Expr where
  | mk (nd : Node) (ty : Option Desc)
/-- The kinds of expression. A number is the bytes that were written, read
as a number without a sign. -/
inductive Node where
  | unit
  | bool (b : Bool)
  /-- A constant of another type: the kind (`Char` 2, `Byte` 3, `Short` 4,
  `Int` 5, `Long` 6, `Float` 7, `Double` 8, `Int128` 25) and its bytes. -/
  | num (tag v : Nat)
  | var (x : Bytes)
  | let_ (x : Bytes) (a b : Expr)
  | letrec (bs : Items) (b : Expr)
  | fn (xs : List Bytes) (b : Expr)
  | app (f : Expr) (as : Items)
  | assign (a b : Expr)
  | mkarray (es : Items)
  | mkvariant (l : Bytes) (e : Expr)
  | mkrecord (fs : Items)
  | aindex (a i : Expr)
  /-- `Case` (`sw` false) or `Switch` (`sw` true) with no default. -/
  | cases (sw : Bool) (e : Expr) (bs : Items)
  /-- `Case` or `Switch` with a default. -/
  | casesD (sw : Bool) (e : Expr) (bs : Items) (d : Expr)
  | proj (r : Expr) (f : Bytes)
  | assump (e : Expr) (t : Desc)
  | pack (e : Expr)
  | unpack (x : Bytes) (p e : Expr)
/-- The elements of a vector: arguments and array elements (`plain`), the
bindings of a `letrec` and the fields of a record (`named`), the cases of a
`Case` (`cased`) and of a `Switch` (`switched`). -/
inductive Items where
  | nil
  | plain (e : Expr) (r : Items)
  | named (s : Bytes) (e : Expr) (r : Items)
  | cased (s v : Bytes) (e : Expr) (r : Items)
  | switched (c e : Expr) (r : Items)
end

/-- Which of the four an element of a vector is. -/
inductive Kind where
  | plain | named | cased | switched

def Items.length : Items → Nat
  | .nil => 0
  | .plain _ r | .named _ _ r | .cased _ _ _ r | .switched _ _ r => r.length + 1

/-- A `Primitive`: what the value of a case of a `Switch` has to be. -/
def Expr.isConst : Expr → Bool
  | .mk .unit _ | .mk (.bool _) _ | .mk (.num _ _) _ => true
  | _ => false

/-- The bytes of a constant of each kind that `decodeExprNode` reads as a
number, and 0 for every other kind. -/
def width : Nat → Nat
  | 2 | 3 => 1
  | 4 => 2
  | 5 | 7 => 4
  | 6 | 8 => 8
  | 25 => 16
  | _ => 0

/-- `Fn::Fn`: a function of no arguments is one of an argument `_`. -/
def fnNames (xs : List Bytes) : List Bytes := if xs = [] then [[95]] else xs

/-- `App::App`: an application to no arguments is one to `()`. -/
def appArgs : Items → Items
  | .nil => .plain (.mk .unit none) .nil
  | as => as

/-- `Case` or `Switch`. -/
def caseKind (sw : Bool) : Kind := if sw then .switched else .cased

/-! ## Writing -/

/-- `encode(const QualTypePtr&, std::ostream&)`: a count of constraints,
which is zero, and the type's description as a vector of bytes. -/
def writeType (t : Desc) : Bytes := toLE 8 0 ++ writeStr (TypeCodec.encode t)

mutual
/-- `encode(const ExprPtr&, std::ostream&)`. -/
def encode : Expr → Bytes
  | .mk nd none => encodeNode nd ++ writeBool false
  | .mk nd (some t) => encodeNode nd ++ writeBool true ++ writeType t
/-- `encodeExprF`. -/
def encodeNode : Node → Bytes
  | .unit => toLE 4 0
  | .bool b => toLE 4 1 ++ writeBool b
  | .num tag v => toLE 4 tag ++ toLE (width tag) v
  | .var x => toLE 4 9 ++ writeStr x
  | .let_ x a b => toLE 4 10 ++ writeStr x ++ encode a ++ encode b
  | .letrec bs b => toLE 4 11 ++ toLE 8 bs.length ++ encodeItems bs ++ encode b
  | .fn xs b => toLE 4 12 ++ toLE 8 xs.length ++ writeStrs xs ++ encode b
  | .app f as => toLE 4 13 ++ encode f ++ toLE 8 as.length ++ encodeItems as
  | .assign a b => toLE 4 14 ++ encode a ++ encode b
  | .mkarray es => toLE 4 15 ++ toLE 8 es.length ++ encodeItems es
  | .mkvariant l e => toLE 4 16 ++ writeStr l ++ encode e
  | .mkrecord fs => toLE 4 17 ++ toLE 8 fs.length ++ encodeItems fs
  | .aindex a i => toLE 4 18 ++ encode a ++ encode i
  | .cases sw e bs =>
    toLE 4 (if sw then 20 else 19) ++ encode e ++ toLE 8 bs.length ++ encodeItems bs ++ writeBool false
  | .casesD sw e bs d =>
    toLE 4 (if sw then 20 else 19) ++ encode e ++ toLE 8 bs.length ++ encodeItems bs ++ writeBool true
      ++ encode d
  | .proj r f => toLE 4 21 ++ encode r ++ writeStr f
  | .assump e t => toLE 4 22 ++ encode e ++ writeType t
  | .pack e => toLE 4 23 ++ encode e
  | .unpack x p e => toLE 4 24 ++ writeStr x ++ encode p ++ encode e
def encodeItems : Items → Bytes
  | .nil => []
  | .plain e r => encode e ++ encodeItems r
  | .named s e r => writeStr s ++ encode e ++ encodeItems r
  | .cased s v e r => writeStr s ++ writeStr v ++ encode e ++ encodeItems r
  | .switched c e r => encode c ++ encode e ++ encodeItems r
end

/-! ## Reading -/

/-- `decode(bool*, std::istream&)`: a byte that is 0 or 1. -/
def readFlag (inp : Bytes) (n : Nat) : Except Err (Bool × Nat) :=
  match readNum inp n 1 with
  | .ok (v, n) => if v = 0 then .ok (false, n) else if v = 1 then .ok (true, n) else .error .malformed
  | .error e => .error e

/-- The vector of bytes of `decode(MonoTypePtr*, std::istream&)` and the
reading of the type they describe, with the levels of nesting it may go
down. The reads the reader of types starts in those bytes are counted
with the read of the vector. -/
def readTyBytesC (inp : Bytes) (fuel n : Nat) : Counted (Desc × Nat) :=
  match readStr inp n with
  | .error e => (.error e, 1)
  | .ok (cs, n') =>
    if cs = [] then (.error .malformed, 1)
    else (match TypeCodec.decodeFrom cs fuel 0 with
          | .ok (t, _) => .ok (t, n')
          | .error e => .error e,
          1 + (TypeCodec.decodeFromC cs fuel 0).2)

/-- `decode(QualTypePtr*, std::istream&)`: a count that nothing is made of,
and a type. -/
def readTypeC (inp : Bytes) (fuel n : Nat) : Counted (Desc × Nat) :=
  andThen (one (readNum inp n 8)) fun x => readTyBytesC inp fuel x.2

/-- A counted reader of one expression. -/
abbrev RdC := Nat → Counted (Expr × Nat)

/-- The loop of `decode(std::vector<T>*, std::istream&)` for each `T` that
holds an expression. -/
def readItemsC (inp : Bytes) (rd : RdC) (k : Kind) : Nat → Nat → Counted (Items × Nat)
  | 0, n => done (.nil, n)
  | c + 1, n =>
    match k with
    | .plain =>
      andThen (rd n) fun e =>
      andThen (readItemsC inp rd k c e.2) fun r => done (.plain e.1 r.1, r.2)
    | .named =>
      andThen (one (readStr inp n)) fun s =>
      andThen (rd s.2) fun e =>
      andThen (readItemsC inp rd k c e.2) fun r => done (.named s.1 e.1 r.1, r.2)
    | .cased =>
      andThen (one (readStr inp n)) fun s =>
      andThen (one (readStr inp s.2)) fun v =>
      andThen (rd v.2) fun e =>
      andThen (readItemsC inp rd k c e.2) fun r => done (.cased s.1 v.1 e.1 r.1, r.2)
    | .switched =>
      andThen (rd n) fun v =>
        if v.1.isConst then
          andThen (rd v.2) fun e =>
          andThen (readItemsC inp rd k c e.2) fun r => done (.switched v.1 e.1 r.1, r.2)
        else (.error .malformed, 0)

/-- `decode(std::vector<T>*, std::istream&)`: a count, which is refused if
it is more than the bytes left, and that many elements. -/
def readVecC (inp : Bytes) (rd : RdC) (k : Kind) (n : Nat) : Counted (Items × Nat) :=
  andThen (one (readNum inp n 8)) fun c =>
    if c.1 ≤ inp.length - c.2 then readItemsC inp rd k c.1 c.2 else (.error .truncated, 0)

/-- The same for a vector of names. -/
def readNamesC (inp : Bytes) (n : Nat) : Counted (List Bytes × Nat) :=
  andThen (one (readNum inp n 8)) fun c =>
    if c.1 ≤ inp.length - c.2 then readStrsC inp c.1 c.2 else (.error .truncated, 0)

/-- `decodeCaseLike<Node>`. -/
def caseLikeC (inp : Bytes) (rd : RdC) (sw : Bool) (n : Nat) : Counted (Node × Nat) :=
  andThen (rd n) fun v =>
  andThen (readVecC inp rd (caseKind sw) v.2) fun bs =>
    if sw = true ∧ bs.1.length = 0 then (.error .malformed, 0)
    else
      andThen (one (readFlag inp bs.2)) fun d =>
        if d.1 then andThen (rd d.2) fun e => done (.casesD sw v.1 bs.1 e.1, e.2)
        else done (.cases sw v.1 bs.1, d.2)

/-- The kind of an expression and `decodeExprNode`, over a reader of one
expression. -/
def decodeNodeC (inp : Bytes) (fuel : Nat) (rd : RdC) (n : Nat) : Counted (Node × Nat) :=
  andThen (one (readNum inp n 4)) fun t =>
    match t.1 with
    | 0 => done (.unit, t.2)
    | 1 => andThen (one (readFlag inp t.2)) fun b => done (.bool b.1, b.2)
    | 9 => andThen (one (readStr inp t.2)) fun x => done (.var x.1, x.2)
    | 10 =>
      andThen (one (readStr inp t.2)) fun x =>
      andThen (rd x.2) fun a =>
      andThen (rd a.2) fun b => done (.let_ x.1 a.1 b.1, b.2)
    | 11 =>
      andThen (readVecC inp rd .named t.2) fun bs =>
      andThen (rd bs.2) fun b => done (.letrec bs.1 b.1, b.2)
    | 12 =>
      andThen (readNamesC inp t.2) fun xs =>
      andThen (rd xs.2) fun b => done (.fn (fnNames xs.1) b.1, b.2)
    | 13 =>
      andThen (rd t.2) fun f =>
      andThen (readVecC inp rd .plain f.2) fun as => done (.app f.1 (appArgs as.1), as.2)
    | 14 =>
      andThen (rd t.2) fun a =>
      andThen (rd a.2) fun b => done (.assign a.1 b.1, b.2)
    | 15 => andThen (readVecC inp rd .plain t.2) fun es => done (.mkarray es.1, es.2)
    | 16 =>
      andThen (one (readStr inp t.2)) fun l =>
      andThen (rd l.2) fun e => done (.mkvariant l.1 e.1, e.2)
    | 17 => andThen (readVecC inp rd .named t.2) fun fs => done (.mkrecord fs.1, fs.2)
    | 18 =>
      andThen (rd t.2) fun a =>
      andThen (rd a.2) fun i => done (.aindex a.1 i.1, i.2)
    | 19 => caseLikeC inp rd false t.2
    | 20 => caseLikeC inp rd true t.2
    | 21 =>
      andThen (rd t.2) fun r =>
      andThen (one (readStr inp r.2)) fun f => done (.proj r.1 f.1, f.2)
    | 22 =>
      andThen (rd t.2) fun e =>
      andThen (readTypeC inp fuel e.2) fun ty => done (.assump e.1 ty.1, ty.2)
    | 23 => andThen (rd t.2) fun e => done (.pack e.1, e.2)
    | 24 =>
      andThen (one (readStr inp t.2)) fun x =>
      andThen (rd x.2) fun p =>
      andThen (rd p.2) fun e => done (.unpack x.1 p.1 e.1, e.2)
    | tag =>
      if width tag = 0 then (.error .malformed, 0)
      else andThen (one (readNum inp t.2 (width tag))) fun v => done (.num tag v.1, v.2)

/-- `decode(ExprPtr*, std::istream&)`, with the levels of nesting it may
still go down (`decodeNesting`) as its first number and its place in the
buffer as its second. It gives the expression and the place after it, and
the number of reads it started: each number, flag and name, read or
refused, each read the reader of types started in the bytes of a type, and a
call refused for its depth. -/
def decodeFromC (inp : Bytes) : Nat → Nat → Counted (Expr × Nat)
  | 0, _ => one (.error .tooDeep)
  | fuel + 1, n =>
    andThen (decodeNodeC inp fuel (decodeFromC inp fuel) n) fun nd =>
    andThen (one (readFlag inp nd.2)) fun h =>
      if h.1 then andThen (readTypeC inp fuel h.2) fun ty => done (.mk nd.1 (some ty.1), ty.2)
      else done (.mk nd.1 none, h.2)

/-- What the reading gives. -/
def decodeFrom (inp : Bytes) (fuel n : Nat) : Except Err (Expr × Nat) := (decodeFromC inp fuel n).1

/-- `decode(const bytes&, ExprPtr*)`: the expression at the start of a
buffer. -/
def decode (inp : Bytes) : Except Err Expr :=
  match decodeFrom inp maxDecodeNesting 0 with
  | .ok (e, _) => .ok e
  | .error e => .error e

/-! ## Every reading stops within the bytes -/

theorem readFlag_ok {inp : Bytes} {n : Nat} {b : Bool} {n' : Nat}
    (h : readFlag inp n = .ok (b, n')) : n' = n + 1 ∧ n' ≤ inp.length := by
  unfold readFlag at h
  split at h
  · rename_i v m hv
    have := readNum_ok hv
    repeat' split at h
    all_goals first
      | (cases h; done)
      | (injection h with h; injection h with _ h2; subst h2; exact this)
  · cases h

theorem one_readFlag {inp : Bytes} {n : Nat} : Bounded inp n (one (readFlag inp n)) := by
  refine ⟨by simp [one], ?_⟩
  intro a ha
  obtain ⟨v, n'⟩ := a
  have := readFlag_ok ha
  simp [one]; omega

theorem readTyBytesC_bounded (inp : Bytes) (fuel n : Nat) :
    Bounded inp n (readTyBytesC inp fuel n) := by
  unfold readTyBytesC
  split
  · exact ⟨by simp, fun a ha => by simp at ha⟩
  · rename_i cs n' hs
    have h1 := readStr_ok hs
    have h2 := TypeCodec.decodeFromC_reads cs fuel 0
    split
    · exact ⟨by simp, fun a ha => by simp at ha⟩
    · refine ⟨by simp only; omega, ?_⟩
      intro a ha
      simp only at ha
      split at ha
      · injection ha with ha; subst ha; simp only; omega
      · cases ha

theorem readTypeC_bounded (inp : Bytes) (fuel n : Nat) : Bounded inp n (readTypeC inp fuel n) := by
  unfold readTypeC
  apply andThen_bounded (one_readNum (by decide))
  intro x _
  exact readTyBytesC_bounded inp fuel x.2

theorem readItemsC_bounded {inp : Bytes} {rd : RdC} (hrd : ∀ n, Bounded inp n (rd n))
    (k : Kind) (c n : Nat) (hn : n ≤ inp.length) : Bounded inp n (readItemsC inp rd k c n) := by
  induction c generalizing n with
  | zero => exact done_bounded _ hn
  | succ c ih =>
    unfold readItemsC
    split
    · apply andThen_bounded (hrd n); intro a ha
      apply andThen_bounded (ih _ ha); intro b hb; exact done_bounded _ hb
    · apply andThen_bounded one_readStr; intro s _
      apply andThen_bounded (hrd _); intro a ha
      apply andThen_bounded (ih _ ha); intro b hb; exact done_bounded _ hb
    · apply andThen_bounded one_readStr; intro s _
      apply andThen_bounded one_readStr; intro v _
      apply andThen_bounded (hrd _); intro a ha
      apply andThen_bounded (ih _ ha); intro b hb; exact done_bounded _ hb
    · apply andThen_bounded (hrd n); intro v _
      split
      · apply andThen_bounded (hrd _); intro a ha
        apply andThen_bounded (ih _ ha); intro b hb; exact done_bounded _ hb
      · exact error_bounded _

theorem readVecC_bounded {inp : Bytes} {rd : RdC} (hrd : ∀ n, Bounded inp n (rd n))
    (k : Kind) (n : Nat) : Bounded inp n (readVecC inp rd k n) := by
  unfold readVecC
  apply andThen_bounded (one_readNum (by decide)); intro c hc
  split
  · exact readItemsC_bounded hrd k _ _ hc
  · exact error_bounded _

theorem readNamesC_bounded (inp : Bytes) (n : Nat) : Bounded inp n (readNamesC inp n) := by
  unfold readNamesC
  apply andThen_bounded (one_readNum (by decide)); intro c hc
  split
  · exact readStrsC_bounded inp _ _ hc
  · exact error_bounded _

theorem caseLikeC_bounded {inp : Bytes} {rd : RdC} (hrd : ∀ n, Bounded inp n (rd n))
    (sw : Bool) (n : Nat) : Bounded inp n (caseLikeC inp rd sw n) := by
  unfold caseLikeC
  apply andThen_bounded (hrd n); intro v _
  apply andThen_bounded (readVecC_bounded hrd _ _); intro bs _
  split
  · exact error_bounded _
  · apply andThen_bounded one_readFlag; intro d hd
    split
    · apply andThen_bounded (hrd _); intro e he; exact done_bounded _ he
    · exact done_bounded _ hd

theorem decodeNodeC_bounded {inp : Bytes} {rd : RdC} (hrd : ∀ n, Bounded inp n (rd n))
    (fuel n : Nat) : Bounded inp n (decodeNodeC inp fuel rd n) := by
  unfold decodeNodeC
  apply andThen_bounded (one_readNum (by decide))
  intro t ht
  split
  all_goals
    repeat (first
      | exact error_bounded _
      | exact one_readNum (by omega)
      | exact one_readStr
      | exact one_readFlag
      | exact hrd _
      | exact readTypeC_bounded _ _ _
      | exact readVecC_bounded hrd _ _
      | exact readNamesC_bounded _ _
      | exact caseLikeC_bounded hrd _ _
      | (apply done_bounded; assumption)
      | (apply andThen_bounded)
      | intro _ _
      | split)

theorem decodeFromC_bounded (inp : Bytes) (fuel : Nat) :
    ∀ n, Bounded inp n (decodeFromC inp fuel n) := by
  induction fuel with
  | zero =>
    intro n
    refine ⟨by simp [decodeFromC, one], ?_⟩
    intro a ha; cases ha
  | succ fuel ih =>
    intro n
    unfold decodeFromC
    apply andThen_bounded (decodeNodeC_bounded ih fuel n); intro nd _
    apply andThen_bounded one_readFlag; intro h hh
    split
    · apply andThen_bounded (readTypeC_bounded _ _ _); intro ty hty; exact done_bounded _ hty
    · exact done_bounded _ hh

/-- **Reading an expression stops within the bytes it was given.** Whatever
the bytes are, however deep the reader may go, and whether it gives an
expression or refuses, the reads it starts from `n` on are at most one more
than the bytes from `n` to the end of the buffer. A count in the bytes can
be any number of eight bytes; the loop it governs still goes round no more
times than that. -/
theorem decodeFromC_reads (inp : Bytes) (fuel n : Nat) :
    (decodeFromC inp fuel n).2 ≤ inp.length - n + 1 :=
  (decodeFromC_bounded inp fuel n).1

theorem andThen_ge {α β : Type} (x : Counted α) (f : α → Counted β) : x.2 ≤ (andThen x f).2 := by
  obtain ⟨r, c⟩ := x
  cases r <;> simp [andThen]

/-- Every call starts a read. -/
theorem decodeFromC_pos (inp : Bytes) (fuel n : Nat) : 1 ≤ (decodeFromC inp fuel n).2 := by
  cases fuel with
  | zero => simp [decodeFromC, one]
  | succ fuel =>
    unfold decodeFromC
    refine Nat.le_trans ?_ (andThen_ge _ _)
    unfold decodeNodeC
    exact andThen_ge (one (readNum inp n 4)) _

/-- **Reading an expression stays inside the buffer.** Whatever the bytes
are and wherever the reading starts, if it gives an expression then it ends
inside the buffer, further on than where it started. -/
theorem decodeFrom_advances (inp : Bytes) (fuel n : Nat) (e : Expr) (n' : Nat)
    (h : decodeFrom inp fuel n = .ok (e, n')) : n < n' ∧ n' ≤ inp.length := by
  have h1 := (decodeFromC_bounded inp fuel n).2 (e, n') h
  have h2 := decodeFromC_pos inp fuel n
  simp only at h1
  omega

/-- **`decode` starts at most one more read than the buffer has bytes**, on
every buffer. -/
theorem decodeReads_le (inp : Bytes) : (decodeFromC inp maxDecodeNesting 0).2 ≤ inp.length + 1 := by
  have := decodeFromC_reads inp maxDecodeNesting 0
  simpa using this

/-! ## What was written is read back -/

/-- A type nests no deeper than a reader that may go down `f` levels goes,
its numbers fit, and so does the length of its description. -/
def TyWithin (t : Desc) (f : Nat) : Prop :=
  t.depth ≤ f ∧ t.Fits ∧ (TypeCodec.encode t).length < 256 ^ 8

mutual
/-- The expression nests no deeper than a reader that may go down `f` levels
goes, and every number in it fits the bytes it is written in: a length or a
count in eight, a constant in the bytes of its kind. The elements of each
vector are of the kind its place takes, a function has an argument and an
application one, a `switch` has a case, and the value of each of its cases
is a constant. -/
def Expr.Within : Expr → Nat → Prop
  | _, 0 => False
  | .mk nd none, f + 1 => nd.Within f
  | .mk nd (some t), f + 1 => nd.Within f ∧ TyWithin t f
def Node.Within : Node → Nat → Prop
  | .unit, _ | .bool _, _ => True
  | .num tag v, _ => width tag ≠ 0 ∧ v < 256 ^ width tag
  | .var x, _ => x.length < 256 ^ 8
  | .let_ x a b, f | .unpack x a b, f => x.length < 256 ^ 8 ∧ a.Within f ∧ b.Within f
  | .letrec bs b, f => bs.length < 256 ^ 8 ∧ bs.Within .named f ∧ b.Within f
  | .fn xs b, f => xs ≠ [] ∧ xs.length < 256 ^ 8 ∧ (∀ s ∈ xs, s.length < 256 ^ 8) ∧ b.Within f
  | .app g as, f => g.Within f ∧ as.length ≠ 0 ∧ as.length < 256 ^ 8 ∧ as.Within .plain f
  | .assign a b, f | .aindex a b, f => a.Within f ∧ b.Within f
  | .mkarray es, f => es.length < 256 ^ 8 ∧ es.Within .plain f
  | .mkvariant l e, f | .proj e l, f => l.length < 256 ^ 8 ∧ e.Within f
  | .mkrecord fs, f => fs.length < 256 ^ 8 ∧ fs.Within .named f
  | .cases sw e bs, f =>
    e.Within f ∧ bs.length < 256 ^ 8 ∧ bs.Within (caseKind sw) f ∧ (sw = true → bs.length ≠ 0)
  | .casesD sw e bs d, f =>
    e.Within f ∧ bs.length < 256 ^ 8 ∧ bs.Within (caseKind sw) f ∧ (sw = true → bs.length ≠ 0)
      ∧ d.Within f
  | .assump e t, f => e.Within f ∧ TyWithin t f
  | .pack e, f => e.Within f
def Items.Within : Items → Kind → Nat → Prop
  | .nil, _, _ => True
  | .plain e r, k, f => k = .plain ∧ e.Within f ∧ r.Within k f
  | .named s e r, k, f => k = .named ∧ s.length < 256 ^ 8 ∧ e.Within f ∧ r.Within k f
  | .cased s v e r, k, f =>
    k = .cased ∧ s.length < 256 ^ 8 ∧ v.length < 256 ^ 8 ∧ e.Within f ∧ r.Within k f
  | .switched c e r, k, f =>
    k = .switched ∧ c.isConst = true ∧ c.Within f ∧ e.Within f ∧ r.Within k f
end

theorem encode_pos : ∀ e : Expr, 1 ≤ (encode e).length
  | .mk nd none => by simp [encode, writeBool]
  | .mk nd (some t) => by simp [encode, writeBool] <;> omega

theorem items_le : ∀ is : Items, is.length ≤ (encodeItems is).length
  | .nil => by simp [Items.length]
  | .plain e r | .named _ e r | .cased _ _ e r | .switched _ e r => by
    have := items_le r
    have := encode_pos e
    simp [Items.length, encodeItems]; omega

theorem strs_le (xs : List Bytes) : xs.length ≤ (writeStrs xs).length := by
  induction xs with
  | nil => simp
  | cons x xs ih => simp [writeStrs, writeStr]; omega

theorem flag_at {inp : Bytes} {n : Nat} {b : Bool} {rest : Bytes}
    (h : At inp n (writeBool b ++ rest)) : ∃ n', readFlag inp n = .ok (b, n') ∧ At inp n' rest := by
  have h1 : At inp n (toLE 1 (if b then 1 else 0) ++ rest) := by
    cases b <;> simpa [writeBool, toLE] using h
  obtain ⟨n', e, h'⟩ := h1.num (by cases b <;> decide)
  exact ⟨n', by cases b <;> simp_all [readFlag], h'⟩

theorem type_at {inp : Bytes} {n fuel : Nat} {t : Desc} {rest : Bytes}
    (h : At inp n (writeType t ++ rest)) (ht : TyWithin t fuel) :
    ∃ n', (readTypeC inp fuel n).1 = .ok (t, n') ∧ At inp n' rest := by
  simp only [writeType, List.append_assoc] at h
  obtain ⟨_, e1, h⟩ := h.num (by decide)
  obtain ⟨_, e2, h⟩ := h.str ht.2.2
  have e3 := TypeCodec.decodeFrom_encode [] [] t fuel ht.1 ht.2.1
  simp only [List.nil_append, List.append_nil, List.length_nil] at e3
  have e4 : TypeCodec.encode t ≠ [] := by cases t <;> simp [TypeCodec.encode, toLE]
  exact ⟨_, by simp [readTypeC, readTyBytesC, andThen_fst, one, e1, e2, e3, e4], h⟩

theorem vec_at {inp : Bytes} {rd : RdC} {k : Kind} {is : Items} {n : Nat} {rest : Bytes}
    (hI : ∀ n rest, At inp n (encodeItems is ++ rest) →
      ∃ n', (readItemsC inp rd k is.length n).1 = .ok (is, n') ∧ At inp n' rest)
    (hl : is.length < 256 ^ 8) (h : At inp n (toLE 8 is.length ++ (encodeItems is ++ rest))) :
    ∃ n', (readVecC inp rd k n).1 = .ok (is, n') ∧ At inp n' rest := by
  obtain ⟨n1, e1, h⟩ := h.num hl
  have h3 := congrArg List.length h.eq
  simp at h3
  have h4 := items_le is
  have hc : is.length ≤ inp.length - n1 := by omega
  obtain ⟨n2, e2, h⟩ := hI _ _ h
  exact ⟨n2, by simp [readVecC, andThen_fst, one, e1, e2, hc], h⟩

theorem names_at {inp : Bytes} {xs : List Bytes} {n : Nat} {rest : Bytes}
    (hl : xs.length < 256 ^ 8) (hs : ∀ s ∈ xs, s.length < 256 ^ 8)
    (h : At inp n (toLE 8 xs.length ++ (writeStrs xs ++ rest))) :
    ∃ n', (readNamesC inp n).1 = .ok (xs, n') ∧ At inp n' rest := by
  obtain ⟨n1, e1, h⟩ := h.num hl
  have h3 := congrArg List.length h.eq
  simp at h3
  have h4 := strs_le xs
  have hc : xs.length ≤ inp.length - n1 := by omega
  obtain ⟨n2, e2, h⟩ := At.strs xs h hs
  exact ⟨n2, by simp [readNamesC, andThen_fst, one, readStrsC_fst, e1, e2, hc], h⟩

theorem appArgs_pos {as : Items} (h : as.length ≠ 0) : appArgs as = as := by
  cases as <;> first | rfl | simp [Items.length] at h

/-- The kinds of constant that are read as a number. -/
theorem width_tags {tag : Nat} (h : width tag ≠ 0) :
    tag = 2 ∨ tag = 3 ∨ tag = 4 ∨ tag = 5 ∨ tag = 6 ∨ tag = 7 ∨ tag = 8 ∨ tag = 25 := by
  unfold width at h
  split at h <;> simp_all

set_option maxHeartbeats 2000000 in
mutual
theorem expr_at {inp : Bytes} : ∀ (e : Expr) (fuel n : Nat) (rest : Bytes),
    e.Within fuel → At inp n (encode e ++ rest) →
    ∃ n', (decodeFromC inp fuel n).1 = .ok (e, n') ∧ At inp n' rest
  | .mk nd none, 0, _, _, hw, _ | .mk nd (some _), 0, _, _, hw, _ => by simp [Expr.Within] at hw
  | .mk nd none, fuel + 1, n, rest, hw, h => by
    simp only [encode, List.append_assoc] at h; simp only [Expr.Within] at hw
    obtain ⟨_, e1, h⟩ := node_at nd fuel _ _ hw h
    obtain ⟨_, e2, h⟩ := flag_at h
    exact ⟨_, by simp [decodeFromC, andThen_fst, one, done, e1, e2], h⟩
  | .mk nd (some t), fuel + 1, n, rest, hw, h => by
    simp only [encode, List.append_assoc] at h; simp only [Expr.Within] at hw
    obtain ⟨_, e1, h⟩ := node_at nd fuel _ _ hw.1 h
    obtain ⟨_, e2, h⟩ := flag_at h
    obtain ⟨_, e3, h⟩ := type_at h hw.2
    exact ⟨_, by simp [decodeFromC, andThen_fst, one, done, e1, e2, e3], h⟩
theorem node_at {inp : Bytes} : ∀ (nd : Node) (fuel n : Nat) (rest : Bytes),
    nd.Within fuel → At inp n (encodeNode nd ++ rest) →
    ∃ n', (decodeNodeC inp fuel (decodeFromC inp fuel) n).1 = .ok (nd, n') ∧ At inp n' rest
  | .unit, fuel, n, rest, _, h => by
    simp only [encodeNode] at h
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1], h⟩
  | .bool b, fuel, n, rest, _, h => by
    simp only [encodeNode, List.append_assoc] at h
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := flag_at h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2], h⟩
  | .num tag v, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨hw1, hw2⟩ := hw
    rcases width_tags hw1 with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl
    all_goals
      obtain ⟨_, e1, h⟩ := h.num (by decide)
      obtain ⟨_, e2, h⟩ := h.num hw2
      simp only [width] at e2
      exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, width, e1, e2], h⟩
  | .var x, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hw
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2], h⟩
  | .let_ x a b, fuel, n, rest, hw, h | .unpack x a b, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hw.1
    obtain ⟨_, e3, h⟩ := expr_at a fuel _ _ hw.2.1 h
    obtain ⟨_, e4, h⟩ := expr_at b fuel _ _ hw.2.2 h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2, e3, e4], h⟩
  | .letrec bs b, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := vec_at (fun n rest h => items_at bs .named fuel n rest hw.2.1 h) hw.1 h
    obtain ⟨_, e3, h⟩ := expr_at b fuel _ _ hw.2.2 h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2, e3], h⟩
  | .fn xs b, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := names_at hw.2.1 hw.2.2.1 h
    obtain ⟨_, e3, h⟩ := expr_at b fuel _ _ hw.2.2.2 h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, fnNames, e1, e2, e3, hw.1], h⟩
  | .app g as, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := expr_at g fuel _ _ hw.1 h
    obtain ⟨_, e3, h⟩ := vec_at (fun n rest h => items_at as .plain fuel n rest hw.2.2.2 h) hw.2.2.1 h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, appArgs_pos hw.2.1, e1, e2, e3], h⟩
  | .assign a b, fuel, n, rest, hw, h | .aindex a b, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := expr_at a fuel _ _ hw.1 h
    obtain ⟨_, e3, h⟩ := expr_at b fuel _ _ hw.2 h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2, e3], h⟩
  | .mkarray es, fuel, n, rest, hw, h | .mkrecord es, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := vec_at (fun n rest h => items_at es _ fuel n rest hw.2 h) hw.1 h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2], h⟩
  | .mkvariant l e, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hw.1
    obtain ⟨_, e3, h⟩ := expr_at e fuel _ _ hw.2 h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2, e3], h⟩
  | .proj e l, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := expr_at e fuel _ _ hw.2 h
    obtain ⟨_, e3, h⟩ := h.str hw.1
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2, e3], h⟩
  | .cases sw e bs, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by cases sw <;> decide)
    obtain ⟨_, e2, h⟩ := expr_at e fuel _ _ hw.1 h
    obtain ⟨_, e3, h⟩ := vec_at (fun n rest h => items_at bs _ fuel n rest hw.2.2.1 h) hw.2.1 h
    obtain ⟨_, e4, h⟩ := flag_at h
    have hne := hw.2.2.2
    exact ⟨_, by cases sw <;> simp_all [decodeNodeC, caseLikeC, andThen_fst, one, done], h⟩
  | .casesD sw e bs d, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by cases sw <;> decide)
    obtain ⟨_, e2, h⟩ := expr_at e fuel _ _ hw.1 h
    obtain ⟨_, e3, h⟩ := vec_at (fun n rest h => items_at bs _ fuel n rest hw.2.2.1 h) hw.2.1 h
    obtain ⟨_, e4, h⟩ := flag_at h
    obtain ⟨_, e5, h⟩ := expr_at d fuel _ _ hw.2.2.2.2 h
    have hne := hw.2.2.2.1
    exact ⟨_, by cases sw <;> simp_all [decodeNodeC, caseLikeC, andThen_fst, one, done], h⟩
  | .assump e t, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := expr_at e fuel _ _ hw.1 h
    obtain ⟨_, e3, h⟩ := type_at h hw.2
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2, e3], h⟩
  | .pack e, fuel, n, rest, hw, h => by
    simp only [encodeNode, List.append_assoc] at h; simp only [Node.Within] at hw
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := expr_at e fuel _ _ hw h
    exact ⟨_, by simp [decodeNodeC, andThen_fst, one, done, e1, e2], h⟩
theorem items_at {inp : Bytes} : ∀ (is : Items) (k : Kind) (fuel n : Nat) (rest : Bytes),
    is.Within k fuel → At inp n (encodeItems is ++ rest) →
    ∃ n', (readItemsC inp (decodeFromC inp fuel) k is.length n).1 = .ok (is, n') ∧ At inp n' rest
  | .nil, k, fuel, n, rest, _, h =>
    ⟨n, by simp [readItemsC, Items.length, done], by simpa [encodeItems] using h⟩
  | .plain e r, k, fuel, n, rest, hw, h => by
    simp only [Items.Within] at hw; obtain ⟨rfl, hw⟩ := hw
    simp only [encodeItems, List.append_assoc] at h
    obtain ⟨_, e1, h⟩ := expr_at e fuel _ _ hw.1 h
    obtain ⟨_, e2, h⟩ := items_at r .plain fuel _ _ hw.2 h
    exact ⟨_, by simp [readItemsC, Items.length, andThen_fst, done, e1, e2], h⟩
  | .named s e r, k, fuel, n, rest, hw, h => by
    simp only [Items.Within] at hw; obtain ⟨rfl, hw⟩ := hw
    simp only [encodeItems, List.append_assoc] at h
    obtain ⟨_, e0, h⟩ := h.str hw.1
    obtain ⟨_, e1, h⟩ := expr_at e fuel _ _ hw.2.1 h
    obtain ⟨_, e2, h⟩ := items_at r .named fuel _ _ hw.2.2 h
    exact ⟨_, by simp [readItemsC, Items.length, andThen_fst, one, done, e0, e1, e2], h⟩
  | .cased s v e r, k, fuel, n, rest, hw, h => by
    simp only [Items.Within] at hw; obtain ⟨rfl, hw⟩ := hw
    simp only [encodeItems, List.append_assoc] at h
    obtain ⟨_, e0, h⟩ := h.str hw.1
    obtain ⟨_, e3, h⟩ := h.str hw.2.1
    obtain ⟨_, e1, h⟩ := expr_at e fuel _ _ hw.2.2.1 h
    obtain ⟨_, e2, h⟩ := items_at r .cased fuel _ _ hw.2.2.2 h
    exact ⟨_, by simp [readItemsC, Items.length, andThen_fst, one, done, e0, e1, e2, e3], h⟩
  | .switched c e r, k, fuel, n, rest, hw, h => by
    simp only [Items.Within] at hw; obtain ⟨rfl, hw⟩ := hw
    simp only [encodeItems, List.append_assoc] at h
    obtain ⟨_, e0, h⟩ := expr_at c fuel _ _ hw.2.1 h
    obtain ⟨_, e1, h⟩ := expr_at e fuel _ _ hw.2.2.1 h
    obtain ⟨_, e2, h⟩ := items_at r .switched fuel _ _ hw.2.2.2 h
    exact ⟨_, by simp [readItemsC, Items.length, andThen_fst, done, e0, e1, e2, hw.1], h⟩
end

/-- **Reading what `encode` wrote gives the expression back**, wherever in a
buffer it was written and whatever follows it, and the reading ends where
the expression's bytes end. -/
theorem decodeFrom_encode (pre rest : Bytes) (e : Expr) (fuel : Nat) (hw : e.Within fuel) :
    decodeFrom (pre ++ encode e ++ rest) fuel pre.length
      = .ok (e, pre.length + (encode e).length) := by
  have h : At (pre ++ encode e ++ rest) pre.length (encode e ++ rest) :=
    ⟨by simp, by simp [List.append_assoc]⟩
  obtain ⟨n', e1, h'⟩ := expr_at e fuel _ _ hw h
  have hl := congrArg List.length h'.eq
  have hle := h'.le
  simp at hl hle
  have : n' = pre.length + (encode e).length := by omega
  rw [decodeFrom, e1, this]

/-- **`decode (encode e) = e`**, for an expression that nests no more than
2000 levels deep. Bytes after it make no difference. -/
theorem decode_encode (e : Expr) (rest : Bytes) (hw : e.Within maxDecodeNesting) :
    decode (encode e ++ rest) = .ok e := by
  have := decodeFrom_encode [] rest e maxDecodeNesting hw
  simp at this
  simp [decode, this]

end HobbesCore.ExprCodec
