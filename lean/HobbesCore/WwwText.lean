/-
The text functions of hi's web server.

`hi -w` serves pages and files over HTTP (`bin/hi/www.C`, `bin/hi/www.H`).
What a client sends reaches it as the text of a request's document, and a
handful of functions on text decide what is done with that: where the
document is split into a path and a query string, how the query string is
decoded into an expression, which paths are refused before any file is
looked for, which names are pages, and what is written for a byte of text
that is put into HTML or into a JavaScript string.

This file transcribes those functions onto lists of bytes:

  * `urlDecode`, `htmlEncode` and `jsEscape` (`www.C`; the last is
    `str::escape` of `lib/hobbes/util/str.C`);
  * `lsplit`, which `WWWServer::eval` and `isWebEvalRequest` split a document
    with (`str::lsplit`), and `route`, the choice `eval` then makes;
  * `relativePathInRoot` (`str.C`) and `requestPath` (`wwwRequestPath` in
    `www.H`), the decision `findWWWFile` makes on the text of a path;
  * `isHxpPath` and `isWebEvalRequest` (`www.H`);
  * `mimeExt` (`mimeTypeExtension` in `www.H`).
  * `translate` (`translateHxpFile` in `www.C`), the expression that a page
    is made into.

The proofs are about the transcriptions below, not about the C++;
`lean/difftest/wwwtext.C` runs the C++ and `difftest --wwwtext` compares.
The file system is not here: whether a path that is not refused names a file,
and which file, is `resolveFileInRoot`'s to say.
-/
import HobbesCore.StringLiteral

namespace HobbesCore.WwwText

open StringLiteral (denyb nyb forall_byte)

/-- A text, as the bytes of a C++ `std::string`. -/
abbrev Bytes := List UInt8

/-! ## Characters the functions name -/

/-- `'+'` -/ abbrev cPlus : UInt8 := 0x2b
/-- `'%'` -/ abbrev cPercent : UInt8 := 0x25
/-- `'&'` -/ abbrev cAmp : UInt8 := 0x26
/-- `'<'` -/ abbrev cLt : UInt8 := 0x3c
/-- `'>'` -/ abbrev cGt : UInt8 := 0x3e
/-- `'\\'` -/ abbrev cBackslash : UInt8 := 0x5c
/-- `'?'` -/ abbrev cQuery : UInt8 := 0x3f
/-- `'/'` -/ abbrev cSlash : UInt8 := 0x2f
/-- `'.'` -/ abbrev cDot : UInt8 := 0x2e

/-! ## `urlDecode` -/

/--
`std::string urlDecode(const std::string&)`. A `'+'` is a space. A `'%'` with
two bytes after it is the byte those two spell in hex, where a byte that is
not a hex digit counts as the digit 0 (`denyb`). A `'%'` with fewer than two
bytes after it is dropped, and what follows it is read as it stands.
-/
def urlDecode : Bytes → Bytes
  | [] => []
  | c :: r =>
    if c = cPlus then 0x20 :: urlDecode r
    else if c = cPercent then
      match h : r with
      | a :: b :: r' => (denyb a * 16 + denyb b) :: urlDecode r'
      | _ => urlDecode r
    else c :: urlDecode r
termination_by s => s.length
decreasing_by all_goals first | (simp; done) | (subst_vars; simp; done) | (subst_vars; simp; omega)

/-- `'%'` and the two hex digits of a byte. -/
def pct (b : UInt8) : Bytes := [cPercent, nyb (b >>> 4), nyb (b &&& 0x0f)]

/-- A text with each byte either written as it is, where `keep` says so, or
as `'%'` and two hex digits: every way of percent-encoding it. -/
def urlEncode (keep : UInt8 → Bool) : Bytes → Bytes
  | [] => []
  | b :: r => (if keep b then [b] else pct b) ++ urlEncode keep r

theorem urlDecode_plus (r : Bytes) : urlDecode (cPlus :: r) = 0x20 :: urlDecode r := by
  rw [urlDecode.eq_def]; simp

theorem urlDecode_pct (a b : UInt8) (r : Bytes) :
    urlDecode (cPercent :: a :: b :: r) = (denyb a * 16 + denyb b) :: urlDecode r := by
  rw [urlDecode.eq_def]; simp +decide

theorem urlDecode_plain (c : UInt8) (r : Bytes) (h1 : c ≠ cPlus) (h2 : c ≠ cPercent) :
    urlDecode (c :: r) = c :: urlDecode r := by
  rw [urlDecode.eq_def]; simp [h1, h2]

/-- A `'%'` at the end is dropped. -/
theorem urlDecode_pct_nil : urlDecode [cPercent] = [] := by
  rw [urlDecode.eq_def]; simp +decide [urlDecode]

/-- A `'%'` with one byte after it is dropped, and the byte is read as it
stands. -/
theorem urlDecode_pct_one (a : UInt8) : urlDecode [cPercent, a] = urlDecode [a] := by
  rw [urlDecode.eq_def]; simp +decide

set_option maxRecDepth 100000 in
/-- The two digits written for a byte are read back as the byte. -/
theorem denyb_nyb : ∀ x : UInt8, denyb (nyb (x >>> 4)) * 16 + denyb (nyb (x &&& 0x0f)) = x :=
  forall_byte (by decide)

/-- Decoding gives back the text that was encoded, whichever bytes were
written as they are, so long as `'+'` and `'%'` were not. -/
theorem urlDecode_urlEncode (keep : UInt8 → Bool) (hp : keep cPlus = false)
    (hq : keep cPercent = false) (s : Bytes) : urlDecode (urlEncode keep s) = s := by
  induction s with
  | nil => simp [urlEncode, urlDecode]
  | cons b r ih =>
    by_cases hk : keep b = true
    · have h1 : b ≠ cPlus := fun h => by rw [h, hp] at hk; cases hk
      have h2 : b ≠ cPercent := fun h => by rw [h, hq] at hk; cases hk
      simp [urlEncode, hk, urlDecode_plain _ _ h1 h2, ih]
    · simp [urlEncode, hk, pct, urlDecode_pct, denyb_nyb, ih]

/-- What is decoded is never longer than what it was decoded from. -/
theorem urlDecode_length (s : Bytes) : (urlDecode s).length ≤ s.length := by
  suffices h : ∀ n (s : Bytes), s.length ≤ n → (urlDecode s).length ≤ s.length from h _ s (Nat.le_refl _)
  intro n
  induction n with
  | zero => intro s hs; cases s with | nil => simp [urlDecode] | cons _ _ => simp at hs
  | succ n ih =>
    intro s hs
    cases s with
    | nil => simp [urlDecode]
    | cons c r =>
      have hr := ih r (by simpa using hs)
      by_cases h1 : c = cPlus
      · subst h1; rw [urlDecode_plus]; simpa using hr
      · by_cases h2 : c = cPercent
        · subst h2
          match r, hs, hr with
          | [], _, _ => simp [urlDecode_pct_nil]
          | [a], _, hr => rw [urlDecode_pct_one]; simp at hr ⊢; omega
          | a :: b :: r', hs, _ =>
            have := ih r' (by simp at hs; omega)
            rw [urlDecode_pct]; simp; omega
        · rw [urlDecode_plain _ _ h1 h2]; simpa using hr

/-- Two bytes that are not hex digits make the byte 0, and a `'%'` can be one
of the two. -/
example : urlDecode [cPercent, 0x7a, 0x7a] = [0] ∧
    urlDecode [cPercent, cPercent, 0x34, 0x31] = [0x04, 0x31] := by
  have h : (0x31 : UInt8) ≠ cPlus ∧ (0x31 : UInt8) ≠ cPercent := by decide
  simp +decide [urlDecode_pct, urlDecode_plain _ _ h.1 h.2, urlDecode]

/-! ## `htmlEncode` -/

/-- What one byte becomes: `"&amp;"`, `"&lt;"`, `"&gt;"`, or the byte. -/
def htmlByte (c : UInt8) : Bytes :=
  if c = cAmp then [cAmp, 0x61, 0x6d, 0x70, 0x3b]
  else if c = cLt then [cAmp, 0x6c, 0x74, 0x3b]
  else if c = cGt then [cAmp, 0x67, 0x74, 0x3b]
  else [c]

/-- `std::string htmlEncode(const std::string&)`. -/
def htmlEncode : Bytes → Bytes
  | [] => []
  | c :: r => htmlByte c ++ htmlEncode r

set_option linter.unusedVariables false in
/-- A reader of the three entities `htmlEncode` writes. It is the model's
own, to say that nothing is lost: an `'&'` that does not begin one of the
three is read as itself. -/
def htmlDecode : Bytes → Bytes
  | [] => []
  | c :: r =>
    if c = cAmp then
      match h : r with
      | a :: b :: d :: r3 =>
        if a = 0x6c ∧ b = 0x74 ∧ d = 0x3b then cLt :: htmlDecode r3
        else if a = 0x67 ∧ b = 0x74 ∧ d = 0x3b then cGt :: htmlDecode r3
        else match h3 : r3 with
          | e :: r4 =>
            if a = 0x61 ∧ b = 0x6d ∧ d = 0x70 ∧ e = 0x3b then cAmp :: htmlDecode r4
            else c :: htmlDecode r
          | [] => c :: htmlDecode r
      | _ => c :: htmlDecode r
    else c :: htmlDecode r
termination_by s => s.length
decreasing_by all_goals first | (simp; done) | (subst_vars; simp; done) | (subst_vars; simp; omega)

set_option maxRecDepth 100000 in
theorem htmlByte_no_angle : ∀ c : UInt8, ∀ b ∈ htmlByte c, b ≠ cLt ∧ b ≠ cGt :=
  forall_byte (by decide)

/-- Nothing `htmlEncode` writes is a `'<'` or a `'>'`. -/
theorem htmlEncode_no_angle (s : Bytes) : ∀ b ∈ htmlEncode s, b ≠ cLt ∧ b ≠ cGt := by
  induction s with
  | nil => intro b hb; cases hb
  | cons c r ih =>
    intro b hb
    rcases List.mem_append.mp hb with h | h
    · exact htmlByte_no_angle c b h
    · exact ih b h

theorem htmlDecode_htmlByte (c : UInt8) (r : Bytes) :
    htmlDecode (htmlByte c ++ r) = c :: htmlDecode r := by
  by_cases h1 : c = cAmp
  · subst h1; simp only [htmlByte, if_true, List.cons_append, List.nil_append]
    rw [htmlDecode.eq_def]; simp +decide
  · by_cases h2 : c = cLt
    · subst h2; simp +decide only [htmlByte, if_true, if_false, List.cons_append, List.nil_append]
      rw [htmlDecode.eq_def]; simp +decide
    · by_cases h3 : c = cGt
      · subst h3; simp +decide only [htmlByte, if_true, if_false, List.cons_append, List.nil_append]
        rw [htmlDecode.eq_def]; simp +decide
      · simp only [htmlByte, h1, h2, h3, if_false, List.cons_append, List.nil_append]
        rw [htmlDecode.eq_def]; simp [h1]

/-- Every `'&'` that `htmlEncode` writes begins one of its three entities, and
reading them gives the text back. -/
theorem htmlDecode_htmlEncode (s : Bytes) : htmlDecode (htmlEncode s) = s := by
  induction s with
  | nil => simp [htmlEncode, htmlDecode]
  | cons c r ih => rw [htmlEncode, htmlDecode_htmlByte, ih]

/-! ## `jsEscape` -/

/-- What one byte becomes: one case of the `switch` of `str::escape`. -/
def jsByte (c : UInt8) : Bytes :=
  if c = 0x22 then [cBackslash, 0x22]
  else if c = 0x27 then [cBackslash, 0x27]
  else if c = 0x0a then [cBackslash, 0x6e]
  else if c = 0x09 then [cBackslash, 0x74]
  else if c = 0x0d then [cBackslash, 0x72]
  else if c = cBackslash then [cBackslash, cBackslash]
  else if c = 0x00 then [cBackslash, 0x30]
  else [c]

/-- The `jsEscape` binding: `str::escape` of the text. -/
def jsEscape : Bytes → Bytes
  | [] => []
  | c :: r => jsByte c ++ jsEscape r

/--
Whether a text is made of escapes and plain bytes only: each backslash has
after it one of the seven bytes `str::escape` writes after one, and no other
byte is a quote of either kind, a line feed, a carriage return, a tab or a
NUL.
-/
def jsBody : Bytes → Bool
  | [] => true
  | c :: r =>
    if c = cBackslash then
      match r with
      | e :: r' =>
        (e == 0x22 || e == 0x27 || e == 0x6e || e == 0x74 || e == 0x72 || e == cBackslash || e == 0x30)
          && jsBody r'
      | [] => false
    else c != 0x22 && c != 0x27 && c != 0x0a && c != 0x09 && c != 0x0d && c != 0x00 && jsBody r

/-- A reader of the escapes `str::escape` writes. It is the model's own, to
say that nothing is lost: a backslash and a byte are one byte. -/
def jsRead : Bytes → Bytes
  | [] => []
  | c :: r =>
    if c = cBackslash then
      match r with
      | e :: r' =>
        (if e = 0x6e then 0x0a else if e = 0x74 then 0x09 else if e = 0x72 then 0x0d
         else if e = 0x30 then 0x00 else e) :: jsRead r'
      | [] => [c]
    else c :: jsRead r

theorem jsBody_jsByte (c : UInt8) (r : Bytes) : jsBody (jsByte c ++ r) = jsBody r := by
  unfold jsByte
  repeat' split
  all_goals (simp only [List.cons_append, List.nil_append]; rw [jsBody.eq_def]; simp_all +decide)

theorem jsRead_jsByte (c : UInt8) (r : Bytes) : jsRead (jsByte c ++ r) = c :: jsRead r := by
  unfold jsByte
  repeat' split
  all_goals (simp only [List.cons_append, List.nil_append]; rw [jsRead.eq_def]; simp_all +decide)

/-- What `jsEscape` writes has no quote of either kind, line feed, carriage
return, tab, NUL or backslash that is not one of its own escapes, and does
not end part of the way through one. -/
theorem jsBody_jsEscape (s : Bytes) : jsBody (jsEscape s) = true := by
  induction s with
  | nil => rfl
  | cons c r ih => rw [jsEscape, jsBody_jsByte, ih]

/-- Reading the escapes gives the text back. -/
theorem jsRead_jsEscape (s : Bytes) : jsRead (jsEscape s) = s := by
  induction s with
  | nil => rfl
  | cons c r ih => rw [jsEscape, jsRead_jsByte, ih]

/-! ## Splitting a document (`str::lsplit`) -/

/-- `str::lsplit(s, d)` for a one-byte `d`: what is before the first `d` and
what is after it, or all of `s` and nothing where there is none. -/
def lsplit (d : UInt8) : Bytes → Bytes × Bytes
  | [] => ([], [])
  | c :: r => if c = d then ([], r) else (c :: (lsplit d r).1, (lsplit d r).2)

/-- With a `d` in the text, the two parts and the `d` between them are the
text: the split loses nothing. -/
theorem lsplit_mem (d : UInt8) (s : Bytes) (h : d ∈ s) :
    (lsplit d s).1 ++ d :: (lsplit d s).2 = s := by
  induction s with
  | nil => cases h
  | cons c r ih =>
    by_cases hc : c = d
    · simp [lsplit, hc]
    · have : d ∈ r := by
        rcases List.mem_cons.mp h with h | h
        · exact absurd h.symm hc
        · exact h
      simp [lsplit, hc, ih this]

/-- With none, the first part is the text and the second is empty. -/
theorem lsplit_not_mem (d : UInt8) (s : Bytes) (h : d ∉ s) : lsplit d s = (s, []) := by
  induction s with
  | nil => rfl
  | cons c r ih =>
    have hc : c ≠ d := fun e => h (by simp [e])
    have hr : d ∉ r := fun e => h (List.mem_cons_of_mem _ e)
    simp [lsplit, hc, ih hr]

/-- The first part has no `d`: the split is at the first one. -/
theorem lsplit_fst (d : UInt8) (s : Bytes) : d ∉ (lsplit d s).1 := by
  induction s with
  | nil => simp [lsplit]
  | cons c r ih =>
    by_cases hc : c = d
    · simp [lsplit, hc]
    · simp only [lsplit, hc, if_false, List.mem_cons, not_or]
      exact ⟨fun e => hc e.symm, ih⟩

/-! ## The path that is looked for (`str::relativePathInRoot`, `wwwRequestPath`) -/

/-- `str::csplit(s, d)` for a one-byte `d`: the pieces between each `d` and
the next, one more than there are `d`s. -/
def splitOn (d : UInt8) : Bytes → List Bytes
  | [] => [[]]
  | c :: r =>
    if c = d then [] :: splitOn d r
    else match splitOn d r with
      | s :: ss => (c :: s) :: ss
      | [] => [[c]]

/-- `str::cdelim(ss, "/")`: the pieces with a `'/'` between each two. -/
def cdelim : List Bytes → Bytes
  | [] => []
  | [s] => s
  | s :: t :: ss => s ++ cSlash :: cdelim (t :: ss)

/-- `"."` -/ abbrev dot : Bytes := [cDot]
/-- `".."` -/ abbrev dotdot : Bytes := [cDot, cDot]

/-- The loop of `relativePathInRoot`: an empty segment or `"."` is passed
over, `".."` takes back the last segment kept and fails if there is none, and
any other segment is kept. `out` is the segments kept, last first. -/
def reduce : List Bytes → List Bytes → Option (List Bytes)
  | [], out => some out.reverse
  | seg :: rest, out =>
    if seg = [] ∨ seg = dot then reduce rest out
    else if seg = dotdot then
      match out with
      | [] => none
      | _ :: o => reduce rest o
    else reduce rest (seg :: out)

/-- The segments `relativePathInRoot` keeps of a path; none for the empty
path and for one that would leave its root. -/
def relSegs (path : Bytes) : Option (List Bytes) :=
  if path = [] then none else reduce (splitOn cSlash path) []

/-- `bool str::relativePathInRoot(path, &relPath)`. -/
def relativePathInRoot (path : Bytes) : Option Bytes := (relSegs path).map cdelim

/-- `wwwRequestPath`, the decision of `findWWWFile` on the text of a path: a
path with a NUL in it is refused, and so is one `relativePathInRoot` refuses;
any other is looked for under each root as the relative path given. -/
def requestPath (urlPath : Bytes) : Option Bytes :=
  if (0x00 : UInt8) ∈ urlPath then none else relativePathInRoot urlPath

theorem splitOn_ne_nil (d : UInt8) (p : Bytes) : splitOn d p ≠ [] := by
  cases p with
  | nil => simp [splitOn]
  | cons c r =>
    unfold splitOn
    split
    · simp
    · split <;> simp

/-- A piece has no `d` in it, and its bytes are bytes of the text. -/
theorem splitOn_mem (d : UInt8) : ∀ (p s : Bytes), s ∈ splitOn d p → d ∉ s ∧ ∀ b ∈ s, b ∈ p := by
  intro p
  induction p with
  | nil => intro s hs; simp [splitOn] at hs; subst hs; simp
  | cons c r ih =>
    intro s hs
    by_cases hc : c = d
    · simp only [splitOn, hc, if_true, List.mem_cons] at hs
      rcases hs with rfl | hs
      · simp
      · exact ⟨(ih s hs).1, fun b hb => List.mem_cons_of_mem _ ((ih s hs).2 b hb)⟩
    · cases hsp : splitOn d r with
      | nil => exact absurd hsp (splitOn_ne_nil d r)
      | cons s0 ss =>
        simp only [splitOn, hc, if_false, hsp, List.mem_cons] at hs
        rcases hs with rfl | hs
        · have h0 := ih s0 (by simp [hsp])
          refine ⟨fun h => ?_, fun b hb => ?_⟩
          · rcases List.mem_cons.mp h with h | h
            · exact hc h.symm
            · exact h0.1 h
          · rcases List.mem_cons.mp hb with h | h
            · simp [h]
            · exact List.mem_cons_of_mem _ (h0.2 b h)
        · have h1 := ih s (by simp [hsp, hs])
          exact ⟨h1.1, fun b hb => List.mem_cons_of_mem _ (h1.2 b hb)⟩

/-- The pieces of two texts with a `d` between them are the pieces of the
first and then the pieces of the second. -/
theorem splitOn_append (d : UInt8) (a b : Bytes) :
    splitOn d (a ++ d :: b) = splitOn d a ++ splitOn d b := by
  induction a with
  | nil => simp [splitOn]
  | cons c a ih =>
    by_cases hc : c = d
    · simp [splitOn, hc, ih]
    · cases hsp : splitOn d a with
      | nil => exact absurd hsp (splitOn_ne_nil d a)
      | cons s0 ss => simp [splitOn, hc, ih, hsp]

theorem splitOn_plain (d : UInt8) (s : Bytes) (h : d ∉ s) : splitOn d s = [s] := by
  induction s with
  | nil => rfl
  | cons c r ih =>
    have hc : c ≠ d := fun e => h (by simp [e])
    have hr : d ∉ r := fun e => h (List.mem_cons_of_mem _ e)
    simp [splitOn, hc, ih hr]

/-- Segments with no `'/'` in them, joined, split into those segments. -/
theorem splitOn_cdelim : ∀ segs : List Bytes, segs ≠ [] → (∀ s ∈ segs, cSlash ∉ s) →
    splitOn cSlash (cdelim segs) = segs
  | [], h, _ => absurd rfl h
  | [s], _, hs => by simpa [cdelim] using splitOn_plain cSlash s (hs s (by simp))
  | s :: t :: ss, _, hs => by
    have ih := splitOn_cdelim (t :: ss) (by simp) (fun x hx => hs x (List.mem_cons_of_mem _ hx))
    rw [cdelim, splitOn_append, splitOn_plain cSlash s (hs s (by simp)), ih]
    rfl

theorem cdelim_mem : ∀ (segs : List Bytes) (b : UInt8), b ∈ cdelim segs → b = cSlash ∨ ∃ s ∈ segs, b ∈ s
  | [], b, h => by simp [cdelim] at h
  | [s], b, h => Or.inr ⟨s, by simp, by simpa [cdelim] using h⟩
  | s :: t :: ss, b, h => by
    rw [cdelim] at h
    rcases List.mem_append.mp h with h | h
    · exact Or.inr ⟨s, by simp, h⟩
    · rcases List.mem_cons.mp h with h | h
      · exact Or.inl h
      · rcases cdelim_mem (t :: ss) b h with h | ⟨x, hx, hb⟩
        · exact Or.inl h
        · exact Or.inr ⟨x, List.mem_cons_of_mem _ hx, hb⟩

/-- A segment that is kept: not empty, not `"."` and not `".."`. -/
def Kept (s : Bytes) : Prop := s ≠ [] ∧ s ≠ dot ∧ s ≠ dotdot

/-- Every segment `reduce` gives is a kept one, and has whatever property the
segments it was given have. -/
theorem reduce_all (P : Bytes → Prop) : ∀ (segs out r : List Bytes), (∀ s ∈ segs, P s) →
    (∀ s ∈ out, P s ∧ Kept s) → reduce segs out = some r → ∀ s ∈ r, P s ∧ Kept s := by
  intro segs
  induction segs with
  | nil =>
    intro out r _ ho h s hs
    simp [reduce] at h
    subst h
    exact ho s (List.mem_reverse.mp hs)
  | cons seg rest ih =>
    intro out r hp ho h
    have hrest : ∀ s ∈ rest, P s := fun s hs => hp s (List.mem_cons_of_mem _ hs)
    unfold reduce at h
    split at h
    · exact ih out r hrest ho h
    · rename_i hn
      split at h
      · cases out with
        | nil => cases h
        | cons o os => exact ih os r hrest (fun s hs => ho s (List.mem_cons_of_mem _ hs)) h
      · rename_i hd
        refine ih (seg :: out) r hrest (fun s hs => ?_) h
        rcases List.mem_cons.mp hs with rfl | hs
        · exact ⟨hp s (by simp), fun e => hn (Or.inl e), fun e => hn (Or.inr e), hd⟩
        · exact ho s hs

/-- A path that is not refused is looked for as segments joined by `'/'`,
none of them empty, `"."` or `".."`, and none with a `'/'` or a NUL in it. -/
theorem requestPath_segs (p r : Bytes) (h : requestPath p = some r) :
    ∃ segs, r = cdelim segs ∧ ∀ s ∈ segs, (cSlash ∉ s ∧ (0x00 : UInt8) ∉ s) ∧ Kept s := by
  unfold requestPath at h
  split at h
  · cases h
  · rename_i h0
    unfold relativePathInRoot relSegs at h
    split at h
    · cases h
    · cases hred : reduce (splitOn cSlash p) [] with
      | none => simp [hred] at h
      | some segs =>
        simp [hred] at h
        refine ⟨segs, h.symm, reduce_all (fun s => cSlash ∉ s ∧ (0x00 : UInt8) ∉ s) _ [] segs ?_ ?_ hred⟩
        · intro s hs
          have := splitOn_mem cSlash p s hs
          exact ⟨this.1, fun e => h0 (this.2 _ e)⟩
        · intro s hs; cases hs

/-- A path that is not refused has no NUL in it. -/
theorem requestPath_no_nul (p r : Bytes) (h : requestPath p = some r) : (0x00 : UInt8) ∉ r := by
  obtain ⟨segs, rfl, hs⟩ := requestPath_segs p r h
  intro e
  rcases cdelim_mem segs _ e with e | ⟨s, hs', hb⟩
  · exact absurd e (by decide)
  · exact (hs s hs').1.2 hb

/-- A path that is not refused stays under its root, as text: put after a
root and a `'/'`, its segments come after the root's own, and none of them is
empty, `"."` or `".."`. (The empty path names the root itself.) -/
theorem requestPath_under_root (root p r : Bytes) (h : requestPath p = some r) (hr : r ≠ []) :
    ∃ segs, splitOn cSlash (root ++ cSlash :: r) = splitOn cSlash root ++ segs ∧ ∀ s ∈ segs, Kept s := by
  obtain ⟨segs, rfl, hs⟩ := requestPath_segs p r h
  have hne : segs ≠ [] := fun e => hr (by simp [e, cdelim])
  refine ⟨segs, ?_, fun s h => (hs s h).2⟩
  rw [splitOn_append, splitOn_cdelim segs hne (fun s h => (hs s h).1.1)]

/-! ## Pages, and requests that need the secret (`isHxpPath`, `isWebEvalRequest`) -/

/-- `std::tolower` of a byte, in the C locale. -/
def lower (c : UInt8) : UInt8 := if 0x41 ≤ c ∧ c ≤ 0x5a then c + 0x20 else c

/-- `bool isHxpPath(const std::string&)`: whether the last four bytes are
`".hxp"` in any case. -/
def isHxpPath (p : Bytes) : Bool :=
  decide (4 ≤ p.length) && (p.drop (p.length - 4)).map lower == [cDot, 0x68, 0x78, 0x70]

/-- `bool isWebEvalRequest(const HTTPRequest&)`, of the request's document:
whether the request has to carry the secret. -/
def isWebEvalRequest (doc : Bytes) : Bool :=
  ((lsplit cQuery doc).1 == [cSlash] && !(lsplit cQuery doc).2.isEmpty) ||
    (match relativePathInRoot (lsplit cQuery doc).1 with
     | some n => isHxpPath n
     | none => false)

/-- What `WWWServer::eval` does with a document. -/
inductive Route where
  /-- `/` with no query: `/index.html` if a root has it, or the default page -/
  | index
  /-- `/?...`: the decoded query string is evaluated as an expression -/
  | query (expr : Bytes)
  /-- the path is refused before any file is looked for -/
  | notFound
  /-- the relative path is looked for under each root; `page` is whether what
  is found is run as a page (`resolveFileInRoot` refuses a file whose own name
  says otherwise than the path's), with the query string as its argument -/
  | file (rel : Bytes) (page : Bool) (queryString : Bytes)
  deriving DecidableEq, Repr

/-- The choice `WWWServer::eval` makes, as far as the text decides it. -/
def route (doc : Bytes) : Route :=
  if (lsplit cQuery doc).1 = [cSlash] then
    if (lsplit cQuery doc).2 = [] then .index else .query (urlDecode (lsplit cQuery doc).2)
  else match requestPath (lsplit cQuery doc).1 with
    | none => .notFound
    | some rel => .file rel (isHxpPath rel) (lsplit cQuery doc).2

/-- A document whose query is evaluated is one `isWebEvalRequest` says needs
the secret. -/
theorem route_query_gated (doc e : Bytes) (h : route doc = .query e) : isWebEvalRequest doc = true := by
  unfold route at h
  split at h
  · rename_i h1
    split at h
    · cases h
    · rename_i h2
      simp [isWebEvalRequest, h1, h2]
  · split at h <;> cases h

/-- A document that is run as a page is one `isWebEvalRequest` says needs the
secret. -/
theorem route_page_gated (doc rel q : Bytes) (h : route doc = .file rel true q) :
    isWebEvalRequest doc = true := by
  unfold route at h
  split at h
  · split at h <;> cases h
  · split at h
    · cases h
    · rename_i rel' hreq
      injection h with h1 h2 _
      unfold requestPath at hreq
      split at hreq
      · cases hreq
      · simp [isWebEvalRequest, hreq, h2]

/-! ## A page (`translateHxpFile`) -/

/-- What the translator is reading: the text of a page, the expression of a
`<%= e %>`, or the definitions of a `<% d %>`. -/
inductive Mode where
  | chars
  | exp
  | code
  deriving DecidableEq, Repr

/-- `'='` -/ abbrev cEq : UInt8 := 0x3d
/-- `'"'` -/ abbrev cQuote : UInt8 := 0x22

/-- `let _ = fdWriteChars(fd, "`, which a page's expression begins with. -/
def hxpOpen : Bytes := "let _ = fdWriteChars(fd, \"".toUTF8.toList

/-- `"); _ = fdWriteChars(fd, `, written for `<%=`. -/
def hxpToExp : Bytes := "\"); _ = fdWriteChars(fd, ".toUTF8.toList

/-- `"); `, written for `<%`. -/
def hxpToCode : Bytes := "\"); ".toUTF8.toList

/-- `; _ = fdWriteChars(fd, "`, written for `%>`. -/
def hxpToChars : Bytes := "; _ = fdWriteChars(fd, \"".toUTF8.toList

/-- ` in ()`, which a page's expression ends with. -/
def hxpShut : Bytes := " in ()".toUTF8.toList

/-- What is written for a byte of a page's text: a `"` and a line feed are
escaped, for the string they are written into. -/
def textByte (c : UInt8) : Bytes :=
  if c = cQuote then [cBackslash, cQuote]
  else if c = 0x0a then [cBackslash, 0x6e]
  else [c]

/-- What ends the piece being written when the page ends. -/
def hxpEnd : Mode → Bytes
  | .chars => [cQuote, 0x29]
  | .exp => [0x29]
  | .code => []

/-- The loop of `translateHxpFile`. In text, `<%=` begins an expression and
any other `<%` begins definitions, but a `<%` that the page ends with is
text; in an expression or definitions, `%>` goes back to text. -/
def hxpGo : Mode → Bytes → Bytes
  | m, [] => hxpEnd m
  | .chars, c :: r =>
    if c = cLt then
      match hr : r with
      | [p] => if p = cPercent then [cLt, cPercent] ++ hxpGo .chars [] else cLt :: hxpGo .chars r
      | p :: q :: r' =>
        if p = cPercent then
          if q = cEq then hxpToExp ++ hxpGo .exp r' else hxpToCode ++ hxpGo .code (q :: r')
        else cLt :: hxpGo .chars r
      | [] => cLt :: hxpGo .chars r
    else textByte c ++ hxpGo .chars r
  | .exp, c :: r =>
    if c = cPercent then
      match hr : r with
      | g :: r' => if g = cGt then 0x29 :: hxpToChars ++ hxpGo .chars r' else cPercent :: hxpGo .exp r
      | [] => cPercent :: hxpGo .exp r
    else c :: hxpGo .exp r
  | .code, c :: r =>
    if c = cPercent then
      match hr : r with
      | g :: r' => if g = cGt then hxpToChars ++ hxpGo .chars r' else cPercent :: hxpGo .code r
      | [] => cPercent :: hxpGo .code r
    else c :: hxpGo .code r
termination_by _ s => s.length
decreasing_by all_goals first | (simp; done) | (subst_vars; simp; done) | (subst_vars; simp; omega)

/-- `translateHxpFile`: the expression that writes a page. -/
def translate (page : Bytes) : Bytes := hxpOpen ++ hxpGo .chars page ++ hxpShut

/-- The text of a page escaped for the string it is written into. -/
def textBytes : Bytes → Bytes
  | [] => []
  | c :: r => textByte c ++ textBytes r

/-- Text with no `<` in it is written as itself, escaped, whatever follows. -/
theorem hxpGo_text (t r : Bytes) (h : cLt ∉ t) :
    hxpGo .chars (t ++ r) = textBytes t ++ hxpGo .chars r := by
  induction t with
  | nil => rfl
  | cons c t ih =>
    have hc : c ≠ cLt := fun e => h (by simp [e])
    have ht : cLt ∉ t := fun m => h (by simp [m])
    show hxpGo .chars (c :: (t ++ r)) = _
    rw [hxpGo.eq_def]
    simp [hc, textBytes, ih ht]

/-- **A page with no `<` in it writes its text.** Its expression is one
write of the text, escaped: each byte once, and nothing after the last. -/
theorem translate_text (t : Bytes) (h : cLt ∉ t) :
    translate t = hxpOpen ++ textBytes t ++ [cQuote, 0x29] ++ hxpShut := by
  have := hxpGo_text t [] h
  simp only [List.append_nil] at this
  simp [translate, this, hxpGo, hxpEnd]

/-- An expression with no `%` in it is written as it is, up to its `%>`. -/
theorem hxpGo_exp (e r : Bytes) (h : cPercent ∉ e) :
    hxpGo .exp (e ++ cPercent :: cGt :: r) = e ++ 0x29 :: hxpToChars ++ hxpGo .chars r := by
  induction e with
  | nil => show hxpGo .exp (cPercent :: cGt :: r) = _; rw [hxpGo.eq_def]; simp
  | cons c e ih =>
    have hc : c ≠ cPercent := fun x => h (by simp [x])
    have he : cPercent ∉ e := fun m => h (by simp [m])
    show hxpGo .exp (c :: (e ++ cPercent :: cGt :: r)) = _
    rw [hxpGo.eq_def]
    simp [hc, ih he]

/-- **Text, a value, and the rest of a page.** Text with no `<`, then
`<%= e %>` for an `e` with no `%`, is a write of the text, a write of `e`,
and what the rest of the page is made into. -/
theorem hxpGo_value (t e r : Bytes) (ht : cLt ∉ t) (he : cPercent ∉ e) :
    hxpGo .chars (t ++ cLt :: cPercent :: cEq :: (e ++ cPercent :: cGt :: r)) =
      textBytes t ++ hxpToExp ++ e ++ 0x29 :: hxpToChars ++ hxpGo .chars r := by
  rw [hxpGo_text t _ ht, hxpGo.eq_def]
  simp [hxpGo_exp e r he]

/-! ## The extension a content type is looked up by (`mimeTypeExtension`) -/

/-- The text before the last `d` and the text after it, if there is a `d`. -/
def rsplitOn (d : UInt8) : Bytes → Option (Bytes × Bytes)
  | [] => none
  | c :: r =>
    match rsplitOn d r with
    | some (a, b) => some (c :: a, b)
    | none => if c = d then some ([], r) else none

/-- `str::rsplit(s, d)` for a one-byte `d`: nothing and all of `s` where
there is no `d`. -/
def rsplit (d : UInt8) (s : Bytes) : Bytes × Bytes := (rsplitOn d s).getD ([], s)

/-- `mimeTypeExtension`: what follows the last `'.'` of the part of a path
after its last `'/'`, or none if nothing comes before that `'.'` or there is
no `'.'` (the content type is then `application/octet-stream`). -/
def mimeExt (fpath : Bytes) : Option Bytes :=
  if (rsplit cDot (rsplit cSlash fpath).2).1 = [] then none
  else some (rsplit cDot (rsplit cSlash fpath).2).2

/-- The second part of `rsplit` has no `d`, and its bytes are bytes of the
text. -/
theorem rsplit_snd (d : UInt8) (s : Bytes) : d ∉ (rsplit d s).2 ∧ ∀ b ∈ (rsplit d s).2, b ∈ s := by
  induction s with
  | nil => simp [rsplit, rsplitOn]
  | cons c r ih =>
    unfold rsplit at ih ⊢
    unfold rsplitOn
    cases h : rsplitOn d r with
    | some ab =>
      simp only [h, Option.getD_some] at ih ⊢
      exact ⟨ih.1, fun b hb => List.mem_cons_of_mem _ (ih.2 b hb)⟩
    | none =>
      simp only [h, Option.getD_none] at ih ⊢
      by_cases hc : c = d
      · simp only [hc, if_true, Option.getD_some]
        exact ⟨ih.1, fun b hb => List.mem_cons_of_mem _ hb⟩
      · simp only [hc, if_false, Option.getD_none]
        refine ⟨fun e => ?_, fun b hb => hb⟩
        rcases List.mem_cons.mp e with e | e
        · exact hc e.symm
        · exact ih.1 e

/-- An extension has no `'.'` and no `'/'` in it. -/
theorem mimeExt_plain (p e : Bytes) (h : mimeExt p = some e) : cDot ∉ e ∧ cSlash ∉ e := by
  unfold mimeExt at h
  split at h
  · cases h
  · injection h with h
    subst h
    exact ⟨(rsplit_snd cDot _).1,
      fun e => (rsplit_snd cSlash p).1 ((rsplit_snd cDot _).2 _ e)⟩

end HobbesCore.WwwText
