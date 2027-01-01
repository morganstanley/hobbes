/-
String literals: writing a string as Hobbes source and reading it back.

`hobbesStringLiteral` (`lib/hobbes/eval/funcdefs.C`) writes a string as a
double-quoted literal. The parser reads a literal back by taking the quotes
off its token (`str::trimq`, `include/hobbes/util/str.H`) and undoing the
escapes in what is left (`str::unescape`, `lib/hobbes/util/str.C`); see the
`"stringV"` productions in `lib/hobbes/read/pgen/hexpr.y`.

This file transcribes those three functions onto lists of bytes and proves
that reading back what was written gives the string that was written.

Nothing here depends on the rest of the model. The proofs are about the
transcriptions below, not about the C++; `TEST(Str, HobbesStringLiteralRoundTrip)`
in `test/Str.C` runs the C++ on the inputs the proofs turn on.
-/

namespace HobbesCore.StringLiteral

/-- A string, as the bytes of a C++ `std::string` or a Hobbes `[char]`. -/
abbrev Bytes := List UInt8

/-! ## Characters the functions name -/

/-- `'"'` -/
local notation "dquote" => (0x22 : UInt8)
/-- `'\\'` -/
local notation "backslash" => (0x5c : UInt8)

/-! ## Hex digits (`nyb`, `hex` and `denyb` in `str.C`) -/

/-- The table `nyb` indexes: `"0123456789abcdef"`. -/
def hexDigits : Bytes :=
  [0x30, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39,
   0x61, 0x62, 0x63, 0x64, 0x65, 0x66]

/-- `char nyb(unsigned char x)`: `cs[x % 16]`. -/
def nyb (x : UInt8) : UInt8 :=
  hexDigits.getD (x % 16).toNat 0

/-- `std::string hex(unsigned char x)`: `{nyb(x >> 4), nyb(x & 0x0F)}`,
always two characters. -/
def hex (x : UInt8) : Bytes :=
  [nyb (x >>> 4), nyb (x &&& 0x0f)]

/--
`char denyb(char c)`: the value of a hex digit, and 0 for anything else.

`char` is signed on some targets and unsigned on others. The comparisons come
out the same either way: a byte of 0x80 or more is outside all three ranges
whether it is read as negative or as large.
-/
def denyb (c : UInt8) : UInt8 :=
  if 0x61 ≤ c ∧ c ≤ 0x66 then 10 + (c - 0x61)
  else if 0x41 ≤ c ∧ c ≤ 0x46 then 10 + (c - 0x41)
  else if 0x30 ≤ c ∧ c ≤ 0x39 then c - 0x30
  else 0

/-- `(denyb(b1) << 4) + denyb(b2)`, stored in a `char`. -/
def hexByte (b1 b2 : UInt8) : UInt8 :=
  (denyb b1 <<< 4) + denyb b2

/-! ## Writing (`hobbesStringLiteral` in `funcdefs.C`) -/

/-- What one byte of the string becomes: one case of the `switch`. -/
def escapeByte (b : UInt8) : Bytes :=
  if b = dquote then [backslash, dquote]             -- case '"':  \"
  else if b = backslash then [backslash, backslash]  -- case '\\': \\
  else if b = 0x0a then [backslash, 0x6e]            -- case '\n': \n
  else if b = 0x0d then [backslash, 0x72]            -- case '\r': \r
  else if b = 0x09 then [backslash, 0x74]            -- case '\t': \t
  else if b < 0x20 ∨ b > 0x7e then backslash :: 0x78 :: hex b  -- \x and two digits
  else [b]

/-- The literal without its quotes: the loop over the input. -/
def escapeBody : Bytes → Bytes
  | [] => []
  | b :: bs => escapeByte b ++ escapeBody bs

/-- `hobbesStringLiteral`: a quote, the escaped bytes, a quote. -/
def escape (s : Bytes) : Bytes :=
  dquote :: (escapeBody s ++ [dquote])

/-! ## Reading (`str::trimq` and `str::unescape`) -/

/-- A list without its last element if that is a quote. -/
def dropLastQuote : Bytes → Bytes
  | [] => []
  | [c] => if c = dquote then [] else [c]
  | c :: d :: cs => c :: dropLastQuote (d :: cs)

/--
`str::trimq(s)` with the default quote character `'"'`: a string of one
character is emptied if that character is a quote; a longer one loses its
first character if that is a quote, and its last if that is.
-/
def trimq : Bytes → Bytes
  | [] => []
  | [c] => if c = dquote then [] else [c]
  | c :: d :: cs =>
      if c = dquote then dropLastQuote (d :: cs) else c :: dropLastQuote (d :: cs)

/--
`str::unescape`, as a function of its flag `esc` and of the characters not
yet read. `unescapeFrom false` is the function itself.

The cases are those of the C++, in its order:
- a backslash outside an escape sets the flag and writes nothing, so a
  string that ends in one loses it;
- inside an escape, `n`, `t`, `r` and `0` write a newline, a tab, a carriage
  return and a NUL;
- `x` takes the next two characters as hex digits, whatever they are, and
  takes a character that is not there as `'\0'`, whose value is 0;
- any other character inside an escape is written as it is.
-/
def unescapeFrom : Bool → Bytes → Bytes
  | _, [] => []
  | false, c :: cs =>
      if c = backslash then unescapeFrom true cs
      else c :: unescapeFrom false cs
  | true, c :: cs =>
      if c = 0x6e then 0x0a :: unescapeFrom false cs       -- case 'n'
      else if c = 0x74 then 0x09 :: unescapeFrom false cs  -- case 't'
      else if c = 0x72 then 0x0d :: unescapeFrom false cs  -- case 'r'
      else if c = 0x30 then 0x00 :: unescapeFrom false cs  -- case '0'
      else if c = 0x78 then                                -- case 'x'
        match cs with
        | [] => [hexByte 0 0]
        | [b1] => [hexByte b1 0]
        | b1 :: b2 :: rest => hexByte b1 b2 :: unescapeFrom false rest
      else c :: unescapeFrom false cs                      -- default

/-- `str::unescape`. -/
def unescape (s : Bytes) : Bytes :=
  unescapeFrom false s

/-- What the parser makes of a string token: `str::unescape(str::trimq(tok))`. -/
def readLiteral (tok : Bytes) : Bytes :=
  unescape (trimq tok)

/-! ## Where a literal ends -/

/--
Reads a literal's body from just after its opening quote: everything up to
the first quote that no backslash escapes, and what follows that quote. A
backslash escapes the one character after it; the flag says whether the last
character read was such a backslash. `none` if no such quote comes.

This is not the lexer's rule. The lexer (`hexpr.l`) takes the longest match
of `\"(\\.|[^"])*\"`, in which `[^"]` matches a backslash as well, so it can
read past a closing quote that follows a backslash when another quote comes
later. See "String literals" in `lean/README.md`.
-/
def splitBodyFrom : Bool → Bytes → Option (Bytes × Bytes)
  | _, [] => none
  | true, c :: cs => (splitBodyFrom false cs).map (fun p => (c :: p.1, p.2))
  | false, c :: cs =>
      if c = dquote then some ([], cs)
      else if c = backslash then (splitBodyFrom true cs).map (fun p => (c :: p.1, p.2))
      else (splitBodyFrom false cs).map (fun p => (c :: p.1, p.2))

/-- `splitBodyFrom`, starting outside an escape. -/
def splitBody (s : Bytes) : Option (Bytes × Bytes) :=
  splitBodyFrom false s

/-! ## Hex digits read back -/

/-- A property that holds of each of the 256 bytes holds of every byte. -/
theorem forall_byte {P : UInt8 → Prop}
    (h : ∀ n, n < 256 → P (UInt8.ofNat n)) : ∀ x, P x := by
  intro x
  have := h x.toNat x.toNat_lt
  simpa using this

set_option maxRecDepth 100000 in
/-- The two digits `hex` writes are read back as the byte they were written
for. -/
theorem hexByte_nyb : ∀ x : UInt8, hexByte (nyb (x >>> 4)) (nyb (x &&& 0x0f)) = x :=
  forall_byte (by decide)

set_option maxRecDepth 100000 in
/-- A hex digit is not a quote or a backslash. -/
theorem nyb_plain : ∀ x : UInt8, nyb x ≠ dquote ∧ nyb x ≠ backslash :=
  forall_byte (by decide)

/-! ## The round trip -/

/-- Reading what one byte was written as gives that byte, whatever follows. -/
theorem unescape_escapeByte (b : UInt8) (r : Bytes) :
    unescapeFrom false (escapeByte b ++ r) = b :: unescapeFrom false r := by
  unfold escapeByte
  split
  · subst b; rcases r with _ | ⟨d, _ | ⟨e, r⟩⟩ <;> simp [unescapeFrom]
  split
  · subst b; rcases r with _ | ⟨d, _ | ⟨e, r⟩⟩ <;> simp [unescapeFrom]
  split
  · subst b; rcases r with _ | ⟨d, _ | ⟨e, r⟩⟩ <;> simp [unescapeFrom]
  split
  · subst b; rcases r with _ | ⟨d, _ | ⟨e, r⟩⟩ <;> simp [unescapeFrom]
  split
  · subst b; rcases r with _ | ⟨d, _ | ⟨e, r⟩⟩ <;> simp [unescapeFrom]
  split
  · simp [unescapeFrom, hex, hexByte_nyb]
  · rename_i h _ _ _ _
    simp [unescapeFrom, h]

/-- Reading an escaped body gives the string, whatever follows. -/
theorem unescape_escapeBody_append (s r : Bytes) :
    unescapeFrom false (escapeBody s ++ r) = s ++ unescapeFrom false r := by
  induction s with
  | nil => rfl
  | cons b bs ih =>
      simp only [escapeBody, List.append_assoc, unescape_escapeByte, ih, List.cons_append]

/-- **Unescaping the escaped body of a string gives the string.** -/
theorem unescape_escapeBody (s : Bytes) : unescape (escapeBody s) = s := by
  have h := unescape_escapeBody_append s []
  simpa [unescape, unescapeFrom] using h

/-- `dropLastQuote` takes off a quote at the end. -/
theorem dropLastQuote_append_dquote (s : Bytes) : dropLastQuote (s ++ [dquote]) = s := by
  induction s with
  | nil => rfl
  | cons c cs ih =>
      cases cs with
      | nil => rfl
      | cons d ds => simpa [dropLastQuote] using ih

/-- `trimq` takes off exactly the two quotes `escape` put on. -/
theorem trimq_escape (s : Bytes) : trimq (escape s) = escapeBody s := by
  unfold escape
  cases h : escapeBody s ++ [dquote] with
  | nil => simp at h
  | cons d ds =>
      show (if dquote = dquote then dropLastQuote (d :: ds) else dquote :: dropLastQuote (d :: ds)) = _
      rw [if_pos rfl, ← h]
      exact dropLastQuote_append_dquote _

/-- **Reading the literal `hobbesStringLiteral` writes for a string, as the
parser reads a string token, gives the string.** -/
theorem readLiteral_escape (s : Bytes) : readLiteral (escape s) = s := by
  simp [readLiteral, trimq_escape, unescape_escapeBody]

/-! ## The literal ends at its closing quote -/

/-- What one byte was written as holds no quote that ends the literal. -/
theorem splitBodyFrom_escapeByte (b : UInt8) (r : Bytes) :
    splitBodyFrom false (escapeByte b ++ r) =
      (splitBodyFrom false r).map (fun p => (escapeByte b ++ p.1, p.2)) := by
  unfold escapeByte
  split
  · subst b; simp [splitBodyFrom, Function.comp_def]
  split
  · subst b; simp [splitBodyFrom, Function.comp_def]
  split
  · subst b; simp [splitBodyFrom, Function.comp_def]
  split
  · subst b; simp [splitBodyFrom, Function.comp_def]
  split
  · subst b; simp [splitBodyFrom, Function.comp_def]
  split
  · simp [splitBodyFrom, hex, nyb_plain, Function.comp_def]
  · rename_i h1 h2 _ _ _ _
    simp [splitBodyFrom, h1, h2]

/--
**An escaped body holds no quote outside an escape, and does not end inside
one.** Reading from just after the opening quote of the literal written for
`s`, with any text `r` after the literal, the first quote that no backslash
escapes is the literal's closing quote: the body read is the escaped body of
`s` and the text left over is `r`.
-/
theorem splitBody_escapeBody (s r : Bytes) :
    splitBody (escapeBody s ++ dquote :: r) = some (escapeBody s, r) := by
  unfold splitBody
  induction s with
  | nil => simp [escapeBody, splitBodyFrom]
  | cons b bs ih =>
      simp [escapeBody, List.append_assoc, splitBodyFrom_escapeByte, ih]

/-! ## What is read is no longer than what was given -/

/-- **`str::unescape` writes no more bytes than it was given.** Each byte
of the string is read once and at most one byte is written for it; the two
digits of a hex escape that are not there are taken as zero, not read from
past the end. -/
theorem unescapeFrom_length (esc : Bool) (s : Bytes) :
    (unescapeFrom esc s).length ≤ s.length := by
  fun_induction unescapeFrom esc s <;> simp_all <;> omega

theorem unescape_length (s : Bytes) : (unescape s).length ≤ s.length :=
  unescapeFrom_length false s

/-- A string that ends in a backslash loses it, and one that ends part of
the way through a hex escape is read as if zeros followed. -/
theorem unescape_cut_short (b1 : UInt8) :
    unescape [0x5c] = [] ∧ unescape [0x5c, 0x78] = [0] ∧
      unescape [0x5c, 0x78, b1] = [hexByte b1 0] := by
  refine ⟨by decide, by decide, ?_⟩
  simp [unescape, unescapeFrom]

end HobbesCore.StringLiteral
