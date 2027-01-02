/-
A request, as the HTTP server reads it from the bytes a client sends.

`lib/hobbes/events/httpd.C` reads a connection a buffer at a time
(`evaluatePartialHTTPRequest`) and gives each byte to a machine of eight
states (`PartialHTTPRequestState::transition`): the method and the document
up to a space each, the rest of the request line up to its line feed, then
header lines, a name up to `:` and a value up to a line feed, until a blank
line. A header is added under the name it was first sent with: a name sent
again, in any case, has the new value joined to the old by ", "
(`addHeader`). When the headers end the authenticator is asked, with no
body read, and then `Content-Length` says how many bytes of body to read
(`endHeaders`). A request line of more than 8192 bytes, headers of more
than 65536 bytes or 100 lines, a carriage return that no line feed
follows, and a `Content-Length` that is not a number within the limit on a
body are refused, and the handler is not called.

The model is `step`, one byte; `feed`, a buffer; and `readChunks`, the
buffers in turn. The machine takes a byte at a time, so what is read does
not depend on how the bytes are cut into buffers (`readChunks_eq_feed`).
The C++ keeps the headers in a `std::map`, which the handler walks in byte
order of the names; the model keeps them in the order the names first
came. No two names in a request that was read are the same without case
(`names_once`), so a search by name finds the same one in either order.

Also here are `findHTTPHeader` and `httpHeaderMatches`: the comparison with
an expected value is the one the C++ computes, and is shown to be equality
of the bytes. How long it takes is not modelled.

`difftest.sh` sends requests to the server, cut into pieces in several
ways, and has the model read the same pieces (`difftest/httprequest.C`).
-/
namespace HobbesCore.HttpRequest

abbrev Bytes := List UInt8

/-! ## Names, values and numbers -/

/-- `std::tolower` of a byte, in the "C" locale. -/
def lower (c : UInt8) : UInt8 := if 65 ≤ c ∧ c ≤ 90 then c + 32 else c

/-- `sameHTTPHeaderName`: the same length, and the same bytes without case. -/
def sameName (x y : Bytes) : Bool := x.map lower == y.map lower

/-- What `str::trim` drops from each end: `isspace` in the "C" locale, and
the zero byte. -/
def isSpace (c : UInt8) : Bool := c == 32 || (9 ≤ c && c ≤ 13) || c == 0

/-- `str::trim`: from the first byte that stays to the last, or nothing when
there is none. -/
def trim (s : Bytes) : Bytes := ((s.dropWhile isSpace).reverse.dropWhile isSpace).reverse

/-- The largest `size_t`. -/
def sizeMax : Nat := 2 ^ 64 - 1

/-- A turn of the loop in `str::parseNonNegative`. -/
def digitStep (max : Nat) (v : Nat) (c : UInt8) : Option Nat :=
  if c < 48 ∨ c > 57 then none
  else
    let d := c.toNat - 48
    if v > (sizeMax - d) / 10 then none
    else if v * 10 + d > max then none
    else some (v * 10 + d)

/-- `str::parseNonNegative`: decimal digits and nothing else, of a number no
more than `max`. -/
def parseNonNegative (s : Bytes) (max : Nat) : Option Nat :=
  if s.isEmpty then none else s.foldlM (digitStep max) 0

theorem foldlM_digitStep_le {max : Nat} : ∀ (s : Bytes) (v n : Nat), v ≤ max →
    s.foldlM (digitStep max) v = some n → n ≤ max
  | [], v, n, hv, h => by simp at h; omega
  | c :: cs, v, n, _, h => by
    rw [List.foldlM_cons] at h
    cases hd : digitStep max v c with
    | none => simp [hd] at h
    | some w =>
      rw [hd] at h
      refine foldlM_digitStep_le cs w n ?_ h
      unfold digitStep at hd
      split at hd
      · cases hd
      · simp only at hd
        split at hd
        · cases hd
        · split at hd
          · cases hd
          · cases hd; omega

/-- A number that is read is within the limit given. -/
theorem parseNonNegative_le {s : Bytes} {max n : Nat} (h : parseNonNegative s max = some n) :
    n ≤ max := by
  unfold parseNonNegative at h
  split at h
  · cases h
  · exact foldlM_digitStep_le s 0 n (Nat.zero_le _) h

/-! ## Finding a header, and comparing its value -/

/-- `findHTTPHeader`: the value of a header of that name without case, and
how many there are. (Which of several is found depends on the order; a
caller that gets more than one refuses.) -/
def findHeader (hs : List (Bytes × Bytes)) (name : Bytes) : Option Bytes × Nat :=
  let ms := hs.filter (fun h => sameName h.1 name)
  (ms.head?.map (·.2), ms.length)

/-- The loop of `httpHeaderMatches`: each byte of the expected value against
the byte of the actual one at its place, or 0 past its end. -/
def secretDiffGo : Bytes → Bytes → Nat → Nat
  | _, [], d => d
  | [], e :: es, d => secretDiffGo [] es (d ||| ((0 : UInt8) ^^^ e).toNat)
  | a :: as, e :: es, d => secretDiffGo as es (d ||| (a ^^^ e).toNat)

/-- `difference` in `httpHeaderMatches`. -/
def secretDiff (actual expected : Bytes) : Nat :=
  secretDiffGo actual expected (actual.length ^^^ expected.length)

/-- `httpHeaderMatches`. -/
def headerMatches (hs : List (Bytes × Bytes)) (name expected : Bytes) : Bool :=
  match findHeader hs name with
  | (none, _) => false
  | (some v, n) => if n ≠ 1 then false else secretDiff v expected == 0

/-- `httpSharedSecretAuthenticator`, of the headers of a request. -/
def sharedSecret (header secret : Bytes) (hs : List (Bytes × Bytes)) : Bool :=
  !header.isEmpty && !secret.isEmpty && headerMatches hs header secret

theorem xor_zero_eq {a b : Nat} (h : a ^^^ b = 0) : a = b := by
  apply Nat.eq_of_testBit_eq
  intro i
  have h2 := congrArg (fun n => n.testBit i) h
  simpa [Nat.testBit_xor] using h2

theorem or_zero {a b : Nat} (h : a ||| b = 0) : a = 0 ∧ b = 0 := by
  have ha : a = 0 := by
    apply Nat.eq_of_testBit_eq
    intro i
    have h2 := congrArg (fun n => n.testBit i) h
    simp [Nat.testBit_or] at h2
    simp [h2.1]
  have hb : b = 0 := by
    apply Nat.eq_of_testBit_eq
    intro i
    have h2 := congrArg (fun n => n.testBit i) h
    simp [Nat.testBit_or] at h2
    simp [h2.2]
  exact ⟨ha, hb⟩

theorem byte_xor_zero {a b : UInt8} (h : (a ^^^ b).toNat = 0) : a = b := by
  rw [UInt8.toNat_xor] at h
  exact UInt8.toNat_inj.mp (xor_zero_eq h)

theorem secretDiffGo_zero : ∀ (a e : Bytes) (d : Nat), secretDiffGo a e d = 0 → d = 0
  | _, [], d, h => by simpa [secretDiffGo] using h
  | [], e :: es, d, h => by
    have := secretDiffGo_zero [] es _ (by simpa [secretDiffGo] using h)
    exact (or_zero this).1
  | a :: as, e :: es, d, h => by
    have := secretDiffGo_zero as es _ (by simpa [secretDiffGo] using h)
    exact (or_zero this).1

theorem secretDiffGo_same : ∀ (a e : Bytes), a.length = e.length →
    (secretDiffGo a e 0 = 0 ↔ a = e)
  | [], [], _ => by simp [secretDiffGo]
  | [], _ :: _, h => by simp at h
  | _ :: _, [], h => by simp at h
  | a :: as, e :: es, h => by
    have ih := secretDiffGo_same as es (by simpa using h)
    simp only [secretDiffGo, Nat.zero_or]
    constructor
    · intro hz
      have hd := secretDiffGo_zero as es _ hz
      rw [hd] at hz
      rw [byte_xor_zero hd, ih.mp hz]
    · intro heq
      cases heq
      simpa using ih.mpr rfl

/-- The comparison says 0 exactly when the two values are the same bytes. -/
theorem secretDiff_eq_zero (a e : Bytes) : secretDiff a e = 0 ↔ a = e := by
  unfold secretDiff
  constructor
  · intro h
    have hl := xor_zero_eq (secretDiffGo_zero a e _ h)
    rw [hl, Nat.xor_self] at h
    exact (secretDiffGo_same a e hl).mp h
  · intro h
    subst h
    rw [Nat.xor_self]
    exact (secretDiffGo_same a a rfl).mpr rfl

/-- `httpHeaderMatches` says yes exactly when one header has the name,
without case, and its value is the expected bytes. -/
theorem headerMatches_iff (hs : List (Bytes × Bytes)) (name expected : Bytes) :
    headerMatches hs name expected = true ↔
      ∃ k, hs.filter (fun h => sameName h.1 name) = [(k, expected)] := by
  unfold headerMatches findHeader
  generalize hs.filter (fun h => sameName h.1 name) = ms
  rcases ms with _ | ⟨⟨k, v⟩, _ | ⟨y, t⟩⟩
  · simp
  · simp [secretDiff_eq_zero]
  · simp

/-! ## The machine -/

structure Request where
  method : Bytes
  document : Bytes
  headers : List (Bytes × Bytes)
  data : Bytes
  deriving DecidableEq, Repr

/-- The states of `PartialHTTPRequestState`. -/
inductive Phase where
  | method | document | findHeaderBegin | nameOrEnd | endLF | name | value | body
  deriving DecidableEq, Repr

/-- What a `PartialHTTPRequestState` holds. `r0`, `r1` and `data` are kept
last byte first. -/
structure St where
  phase : Phase := .method
  r0 : Bytes := []
  r1 : Bytes := []
  len : Nat := 0
  lineBytes : Nat := 0
  headerBytes : Nat := 0
  headerCount : Nat := 0
  method : Bytes := []
  document : Bytes := []
  headers : List (Bytes × Bytes) := []
  data : Bytes := []

/-- How a connection ends: closed with no answer (`asked` says whether the
headers had ended, which is when an authenticator is asked), answered 401,
or the request given to the handler. -/
inductive Outcome where
  | refused (asked : Bool)
  | unauthorized
  | handled (r : Request)

/-- A connection: still being read, or done with. -/
inductive Conn where
  | reading (s : St)
  | closed (o : Outcome)

/-- The limit on a body (`maxHTTPRequestBodyBytes`) and the listener's
authenticator, if it has one. -/
structure Config where
  bodyLimit : Nat
  auth : Option (Request → Bool)

def maxRequestLineBytes : Nat := 8192
def maxHeaderBytes : Nat := 65536
def maxHeaderCount : Nat := 100

/-- "Content-Length" -/
def contentLength : Bytes := [67, 111, 110, 116, 101, 110, 116, 45, 76, 101, 110, 103, 116, 104]

/-- `addHeader`: joined by ", " to the value of the same name without case,
or a new header. -/
def addHeader : List (Bytes × Bytes) → Bytes → Bytes → List (Bytes × Bytes)
  | [], n, v => [(n, v)]
  | (k, w) :: hs, n, v =>
    if sameName k n then (k, w ++ [44, 32] ++ v) :: hs else (k, w) :: addHeader hs n v

/-- The request as it stands. -/
def St.request (s : St) : Request := ⟨s.method, s.document, s.headers, s.data.reverse⟩

/-- `authenticate`: a listener with no authenticator lets every request by. -/
def allowed (cfg : Config) (r : Request) : Bool :=
  match cfg.auth with
  | none => true
  | some f => f r

/-- `endHeaders`, and `dispatch` where it ends the request. -/
def endHeaders (cfg : Config) (s : St) : Conn :=
  if allowed cfg s.request = false then .closed .unauthorized
  else
    match (findHeader s.headers contentLength).1 with
    | none => .closed (.handled s.request)
    | some cl =>
      match parseNonNegative cl cfg.bodyLimit with
      | none => .closed (.refused true)
      | some n => if n = 0 then .closed (.handled s.request) else .reading { s with len := n, phase := .body }

/-- The counts at the top of `transition(char)`: nothing when a limit is
passed. -/
def count (s : St) : Option St :=
  match s.phase with
  | .method | .document | .findHeaderBegin =>
    if s.lineBytes + 1 > maxRequestLineBytes then none else some { s with lineBytes := s.lineBytes + 1 }
  | .nameOrEnd | .name | .value =>
    if s.headerBytes + 1 > maxHeaderBytes then none else some { s with headerBytes := s.headerBytes + 1 }
  | .endLF | .body => some s

/-- The `switch` of `transition(char)`. -/
def act (cfg : Config) (s : St) (c : UInt8) : Conn :=
  match s.phase with
  | .method =>
    if c = 32 then .reading { s with method := s.r0.reverse, r0 := [], phase := .document }
    else .reading { s with r0 := c :: s.r0 }
  | .document =>
    if c = 32 then .reading { s with document := s.r0.reverse, r0 := [], phase := .findHeaderBegin }
    else .reading { s with r0 := c :: s.r0 }
  | .findHeaderBegin => if c = 10 then .reading { s with phase := .nameOrEnd } else .reading s
  | .nameOrEnd =>
    if c = 13 then .reading { s with phase := .endLF }
    else if c = 10 then endHeaders cfg s
    else .reading { s with r0 := c :: s.r0, phase := .name }
  | .name => if c = 58 then .reading { s with phase := .value } else .reading { s with r0 := c :: s.r0 }
  | .value =>
    if c = 10 then
      if s.headerCount + 1 > maxHeaderCount then .closed (.refused false)
      else .reading { s with headerCount := s.headerCount + 1,
                             headers := addHeader s.headers s.r0.reverse (trim s.r1.reverse),
                             r0 := [], r1 := [], phase := .nameOrEnd }
    else .reading { s with r1 := c :: s.r1 }
  | .endLF => if c = 10 then endHeaders cfg s else .closed (.refused false)
  | .body =>
    if (c :: s.data).length ≥ s.len then
      .closed (.handled ⟨s.method, s.document, s.headers, (c :: s.data).reverse⟩)
    else .reading { s with data := c :: s.data }

/-- `transition(char)`. -/
def step (cfg : Config) (s : St) (c : UInt8) : Conn :=
  match count s with
  | none => .closed (.refused false)
  | some s' => act cfg s' c

/-- `transition(b, e)` over a buffer that was read: the bytes after the one
that ends the request are not looked at. -/
def feed (cfg : Config) : Conn → Bytes → Conn
  | .closed o, _ => .closed o
  | .reading s, [] => .reading s
  | .reading s, c :: cs => feed cfg (step cfg s c) cs

/-- The buffers `evaluatePartialHTTPRequest` reads, in turn. A connection
that is still being read when the client closes it is dropped. -/
def readChunks (cfg : Config) : Conn → List Bytes → Conn
  | k, [] => k
  | k, ch :: rest => readChunks cfg (feed cfg k ch) rest

/-- A new connection. -/
def start : Conn := .reading {}

/-- Whether the headers ended, which is when an authenticator is asked. -/
def Conn.asked : Conn → Bool
  | .reading s => s.phase == .body
  | .closed (.refused a) => a
  | .closed _ => true

/-! ## However the bytes are cut -/

theorem feed_closed (cfg : Config) (o : Outcome) (bs : Bytes) : feed cfg (.closed o) bs = .closed o := by
  cases bs <;> rfl

theorem feed_append (cfg : Config) : ∀ (xs ys : Bytes) (k : Conn),
    feed cfg k (xs ++ ys) = feed cfg (feed cfg k xs) ys
  | [], ys, k => by cases k <;> simp [feed, feed_closed]
  | x :: xs, ys, .closed o => by simp [feed, feed_closed]
  | x :: xs, ys, .reading s => by simp [feed, feed_append cfg xs ys]

/-- What is read does not depend on how the bytes are cut into buffers. -/
theorem readChunks_eq_feed (cfg : Config) : ∀ (chunks : List Bytes) (k : Conn),
    readChunks cfg k chunks = feed cfg k chunks.flatten
  | [], k => by cases k <;> simp [readChunks, feed]
  | ch :: rest, k => by simp [readChunks, feed_append, readChunks_eq_feed cfg rest]

/-! ## What is held -/

/-- The bytes of the names and values of headers. -/
def hdrBytes : List (Bytes × Bytes) → Nat
  | [] => 0
  | h :: hs => h.1.length + h.2.length + hdrBytes hs

/-- The bytes held of the request line and the headers. -/
def St.held (s : St) : Nat :=
  s.r0.length + s.r1.length + s.method.length + s.document.length + hdrBytes s.headers

/-- No two headers have the same name without case. -/
def NoDupNames (hs : List (Bytes × Bytes)) : Prop :=
  (hs.map (·.1)).Pairwise (fun a b => sameName a b = false)

theorem hdrBytes_addHeader : ∀ (hs : List (Bytes × Bytes)) (n v : Bytes),
    hdrBytes (addHeader hs n v) ≤ hdrBytes hs + n.length + v.length + 2
  | [], n, v => by simp [addHeader, hdrBytes]
  | (k, w) :: hs, n, v => by
    have ih := hdrBytes_addHeader hs n v
    unfold addHeader
    split <;> simp [hdrBytes] <;> omega

theorem addHeader_length : ∀ (hs : List (Bytes × Bytes)) (n v : Bytes),
    (addHeader hs n v).length ≤ hs.length + 1
  | [], n, v => by simp [addHeader]
  | (k, w) :: hs, n, v => by
    have ih := addHeader_length hs n v
    unfold addHeader
    split <;> simp <;> omega

/-- A header that is added leaves the names as they were, or adds its own
after them when none is the same without case. -/
theorem addHeader_names : ∀ (hs : List (Bytes × Bytes)) (n v : Bytes),
    (addHeader hs n v).map (·.1) =
      if hs.any (fun h => sameName h.1 n) then hs.map (·.1) else hs.map (·.1) ++ [n]
  | [], n, v => by simp [addHeader]
  | (k, w) :: hs, n, v => by
    have ih := addHeader_names hs n v
    unfold addHeader
    by_cases hk : sameName k n = true
    · simp [hk]
    · simp only [hk, Bool.false_eq_true, if_false, List.map_cons, ih, List.any_cons, Bool.false_or]
      split <;> simp

theorem addHeader_noDup {hs : List (Bytes × Bytes)} (n v : Bytes) (h : NoDupNames hs) :
    NoDupNames (addHeader hs n v) := by
  unfold NoDupNames at *
  rw [addHeader_names]
  split
  · exact h
  · rename_i hany
    rw [List.pairwise_append]
    refine ⟨h, by simp, ?_⟩
    intro a ha b hb
    simp only [List.mem_singleton] at hb
    subst hb
    simp only [List.mem_map] at ha
    obtain ⟨p, hp, rfl⟩ := ha
    cases hs' : sameName p.1 b with
    | false => rfl
    | true => exact absurd (List.any_eq_true.mpr ⟨p, hp, hs'⟩) hany

/-- What holds of a connection while it is read: the counts are within
their limits, what is held of the line and the headers is no more than the
bytes counted, each name is there once, and the body is shorter than was
declared, which is within the limit; before the body, none of it is held. -/
structure Inv (cfg : Config) (s : St) : Prop where
  line : s.lineBytes ≤ maxRequestLineBytes
  hdr : s.headerBytes ≤ maxHeaderBytes
  cnt : s.headers.length ≤ s.headerCount ∧ s.headerCount ≤ maxHeaderCount
  held : s.held + (if s.phase = .value then 1 else 0) ≤ s.lineBytes + s.headerBytes
  noDup : NoDupNames s.headers
  body : if s.phase = .body then s.data.length < s.len ∧ s.len ≤ cfg.bodyLimit else s.data = []

/-- What holds of a request that the handler is given. -/
structure GoodReq (cfg : Config) (r : Request) : Prop where
  held : r.method.length + r.document.length + hdrBytes r.headers ≤ maxRequestLineBytes + maxHeaderBytes
  cnt : r.headers.length ≤ maxHeaderCount
  noDup : NoDupNames r.headers
  body : r.data.length ≤ cfg.bodyLimit

def Good (cfg : Config) : Conn → Prop
  | .reading s => Inv cfg s
  | .closed (.handled r) => GoodReq cfg r
  | .closed _ => True

theorem endHeaders_good {cfg : Config} {s : St} (h : Inv cfg s) (hp : s.phase ≠ .body) :
    Good cfg (endHeaders cfg s) := by
  obtain ⟨hl, hh, hc, hheld, hnd, hb⟩ := h
  have hd : s.data = [] := by simpa [hp] using hb
  have hheld' : s.held ≤ s.lineBytes + s.headerBytes := by omega
  have hreq : GoodReq cfg s.request := by
    refine ⟨?_, Nat.le_trans hc.1 hc.2, hnd, ?_⟩
    · simp only [St.request, St.held] at *; omega
    · simp [St.request, hd]
  unfold endHeaders
  by_cases ha : allowed cfg s.request = false
  · rw [if_pos ha]; exact True.intro
  · rw [if_neg ha]
    cases (findHeader s.headers contentLength).1 with
    | none => exact hreq
    | some cl =>
      dsimp only
      cases hn : parseNonNegative cl cfg.bodyLimit with
      | none => exact True.intro
      | some n =>
        have hle := parseNonNegative_le hn
        dsimp only
        by_cases h0 : n = 0
        · rw [if_pos h0]; exact hreq
        · rw [if_neg h0]
          change Inv cfg _
          refine ⟨hl, hh, hc, ?_, hnd, ?_⟩
          · simp only [St.held] at *; simp; omega
          · simp [hd]; omega

local macro "inv_done" : tactic =>
  `(tactic| (change Inv _ _; refine ⟨?_, ?_, ?_, ?_, ?_, ?_⟩ <;> (try simp_all [St.held]) <;> (try omega)))

theorem step_good {cfg : Config} {s : St} (h : Inv cfg s) (c : UInt8) : Good cfg (step cfg s c) := by
  have h0 := h
  obtain ⟨hl, hh, hc, hheld, hnd, hb⟩ := h
  have hadd := hdrBytes_addHeader s.headers s.r0.reverse (trim s.r1.reverse)
  have hlen := addHeader_length s.headers s.r0.reverse (trim s.r1.reverse)
  have htrim : (trim s.r1.reverse).length ≤ s.r1.length := by
    unfold trim
    have h1 := (List.dropWhile_sublist isSpace (l := s.r1.reverse)).length_le
    have h2 := (List.dropWhile_sublist isSpace (l := (s.r1.reverse.dropWhile isSpace).reverse)).length_le
    simp only [List.length_reverse] at *
    omega
  have hnd' := addHeader_noDup s.r0.reverse (trim s.r1.reverse) hnd
  unfold step count
  cases hp : s.phase <;> simp only [hp] at hheld hb ⊢
  case endLF =>
    simp only [act, hp]
    split
    · exact endHeaders_good h0 (by simp [hp])
    · exact True.intro
  case body =>
    simp only [act, hp]
    split
    · change GoodReq cfg _
      refine ⟨?_, Nat.le_trans hc.1 hc.2, hnd, ?_⟩
      · simp only [St.held] at hheld; simp; omega
      · simp_all; omega
    · inv_done
  case nameOrEnd =>
    by_cases hlim : s.headerBytes + 1 > maxHeaderBytes <;> simp only [hlim, ↓reduceIte]
    · exact True.intro
    · simp only [act]
      split
      · inv_done
      · split
        · apply endHeaders_good
          · inv_done
          · simp
        · inv_done
  case name =>
    by_cases hlim : s.headerBytes + 1 > maxHeaderBytes <;> simp only [hlim, ↓reduceIte]
    · exact True.intro
    · simp only [act]
      split <;> inv_done
  case value =>
    by_cases hlim : s.headerBytes + 1 > maxHeaderBytes <;> simp only [hlim, ↓reduceIte]
    · exact True.intro
    · simp only [act]
      split
      · split
        · exact True.intro
        · inv_done
      · inv_done
  all_goals
    by_cases hlim : s.lineBytes + 1 > maxRequestLineBytes <;> simp only [hlim, ↓reduceIte]
    · exact True.intro
    · simp only [act]
      split <;> inv_done

theorem feed_good {cfg : Config} : ∀ (bs : Bytes) (k : Conn), Good cfg k → Good cfg (feed cfg k bs)
  | [], k, h => by cases k <;> simpa [feed, feed_closed] using h
  | c :: cs, .closed o, h => by simpa [feed] using h
  | c :: cs, .reading s, h => feed_good cs _ (step_good h c)

theorem start_good (cfg : Config) : Good cfg start := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_⟩ <;> simp [St.held, hdrBytes, NoDupNames, maxRequestLineBytes,
    maxHeaderBytes, maxHeaderCount]

/-- Whatever bytes arrive and however they are cut, the reader holds no more
than its limits allow: of the request line and the headers at most the
8192 and 65536 bytes it counts, in at most 100 headers, and of the body
fewer bytes than the headers declared, which is within the limit. -/
theorem reading_within_limits (cfg : Config) (chunks : List Bytes) (s : St)
    (h : readChunks cfg start chunks = .reading s) :
    s.held ≤ maxRequestLineBytes + maxHeaderBytes ∧ s.headers.length ≤ maxHeaderCount ∧
      s.data.length ≤ cfg.bodyLimit ∧ (s.phase ≠ .body → s.data = []) := by
  have hg := feed_good (cfg := cfg) chunks.flatten start (start_good cfg)
  rw [← readChunks_eq_feed, h] at hg
  obtain ⟨hl, hh, hc, hheld, _, hb⟩ := hg
  refine ⟨by omega, Nat.le_trans hc.1 hc.2, ?_, ?_⟩
  · split at hb
    · omega
    · simp [hb]
  · intro hp; simpa [hp] using hb

/-- A request that the handler is given is within the same limits: its
method, document and headers are no more than 8192 + 65536 bytes, in at
most 100 headers, and its body is no longer than the limit on a body. -/
theorem handled_within_limits (cfg : Config) (chunks : List Bytes) (r : Request)
    (h : readChunks cfg start chunks = .closed (.handled r)) : GoodReq cfg r := by
  have hg := feed_good (cfg := cfg) chunks.flatten start (start_good cfg)
  rw [← readChunks_eq_feed, h] at hg
  exact hg

/-- Each header name is in the request once, whatever case it was sent in:
no two of its names are the same without case. -/
theorem names_once (cfg : Config) (chunks : List Bytes) (r : Request)
    (h : readChunks cfg start chunks = .closed (.handled r)) : NoDupNames r.headers :=
  (handled_within_limits cfg chunks r h).noDup

theorem sameName_trans {a b c : Bytes} (h1 : sameName a c = true) (h2 : sameName b c = true) :
    sameName a b = true := by
  simp only [sameName, beq_iff_eq] at *
  rw [h1, h2]

/-- So a name finds at most one header. -/
theorem findHeader_count_le_one : ∀ (hs : List (Bytes × Bytes)) (name : Bytes), NoDupNames hs →
    (findHeader hs name).2 ≤ 1
  | [], _, _ => by simp [findHeader]
  | (k, w) :: hs, name, h => by
    have h' : NoDupNames hs := (List.pairwise_cons.mp h).2
    have ih := findHeader_count_le_one hs name h'
    simp only [findHeader] at ih ⊢
    by_cases hk : sameName k name = true
    · have hnone : hs.filter (fun h => sameName h.1 name) = [] := by
        rw [List.filter_eq_nil_iff]
        intro p hp hpn
        have := (List.pairwise_cons.mp h).1 p.1 (List.mem_map.mpr ⟨p, hp, rfl⟩)
        rw [sameName_trans hk hpn] at this
        cases this
      simp [hk, hnone]
    · simpa [List.filter_cons, hk] using ih

/-! ## A request written in the plain way -/

/-- "HTTP/1.1" and a carriage return. -/
def version : Bytes := [72, 84, 84, 80, 47, 49, 46, 49, 13]

/-- A line "Name: value" for each header, ended by a carriage return and a
line feed. -/
def writeHeaders : List (Bytes × Bytes) → Bytes
  | [] => []
  | h :: hs => h.1 ++ 58 :: 32 :: (h.2 ++ 13 :: 10 :: writeHeaders hs)

/-- A request as a client writes it: the request line, the headers, a blank
line and the body. -/
def write (r : Request) : Bytes :=
  r.method ++ 32 :: (r.document ++ 32 :: (version ++ 10 :: (writeHeaders r.headers ++ 13 :: 10 :: r.data)))

/-- A request that can be written in the plain way and read under `cfg`: no
space in the method or the document; names that are not empty, have no `:`
and do not begin a line with a carriage return or a line feed, and differ
without case; values with no line feed and nothing at either end that
`trim` drops; all within the limits on the line and the headers; let by the
authenticator; and a body that is empty when no `Content-Length` is there,
and otherwise as long as `parseNonNegative` reads the header to say. -/
structure Plain (cfg : Config) (r : Request) : Prop where
  method : 32 ∉ r.method
  document : 32 ∉ r.document
  line : r.method.length + r.document.length + 12 ≤ maxRequestLineBytes
  names : ∀ h ∈ r.headers, 58 ∉ h.1 ∧ ∃ c k, h.1 = c :: k ∧ c ≠ 13 ∧ c ≠ 10
  values : ∀ h ∈ r.headers, 10 ∉ h.2 ∧ (∀ c, h.2.head? = some c → isSpace c = false) ∧
    (∀ c, h.2.getLast? = some c → isSpace c = false)
  noDup : NoDupNames r.headers
  size : (writeHeaders r.headers).length + 1 ≤ maxHeaderBytes ∧ r.headers.length ≤ maxHeaderCount
  auth : allowed cfg { r with data := [] } = true
  body : match (findHeader r.headers contentLength).1 with
    | none => r.data = []
    | some cl => parseNonNegative cl cfg.bodyLimit = some r.data.length

theorem run_method (cfg : Config) : ∀ (bs : Bytes) (s : St) (rest : Bytes), s.phase = .method → 32 ∉ bs →
    s.lineBytes + bs.length + 1 ≤ maxRequestLineBytes →
    feed cfg (.reading s) (bs ++ 32 :: rest) = feed cfg (.reading { s with
      method := (bs.reverse ++ s.r0).reverse, r0 := [], phase := .document,
      lineBytes := s.lineBytes + bs.length + 1 }) rest
  | [], s, rest, hp, _, hl => by
    have : ¬ (s.lineBytes + 1 > maxRequestLineBytes) := by simp at hl; omega
    simp [feed, step, count, act, hp, this]
  | c :: bs, s, rest, hp, hb, hl => by
    simp only [List.mem_cons, not_or, List.length_cons] at hb hl
    have : ¬ (s.lineBytes + 1 > maxRequestLineBytes) := by omega
    have hstep : step cfg s c = .reading { s with r0 := c :: s.r0, lineBytes := s.lineBytes + 1 } := by
      simp [step, count, act, hp, this, Ne.symm hb.1]
    rw [List.cons_append, feed, hstep, run_method cfg bs]
    · congr 2; simp <;> omega
    all_goals first | exact hp | exact hb.2 | (simp; omega)

theorem run_document (cfg : Config) : ∀ (bs : Bytes) (s : St) (rest : Bytes), s.phase = .document → 32 ∉ bs →
    s.lineBytes + bs.length + 1 ≤ maxRequestLineBytes →
    feed cfg (.reading s) (bs ++ 32 :: rest) = feed cfg (.reading { s with
      document := (bs.reverse ++ s.r0).reverse, r0 := [], phase := .findHeaderBegin,
      lineBytes := s.lineBytes + bs.length + 1 }) rest
  | [], s, rest, hp, _, hl => by
    have : ¬ (s.lineBytes + 1 > maxRequestLineBytes) := by simp at hl; omega
    simp [feed, step, count, act, hp, this]
  | c :: bs, s, rest, hp, hb, hl => by
    simp only [List.mem_cons, not_or, List.length_cons] at hb hl
    have : ¬ (s.lineBytes + 1 > maxRequestLineBytes) := by omega
    have hstep : step cfg s c = .reading { s with r0 := c :: s.r0, lineBytes := s.lineBytes + 1 } := by
      simp [step, count, act, hp, this, Ne.symm hb.1]
    rw [List.cons_append, feed, hstep, run_document cfg bs]
    · congr 2; simp <;> omega
    all_goals first | exact hp | exact hb.2 | (simp; omega)

theorem run_skip (cfg : Config) : ∀ (bs : Bytes) (s : St) (rest : Bytes), s.phase = .findHeaderBegin → 10 ∉ bs →
    s.lineBytes + bs.length + 1 ≤ maxRequestLineBytes →
    feed cfg (.reading s) (bs ++ 10 :: rest) = feed cfg (.reading { s with
      phase := .nameOrEnd, lineBytes := s.lineBytes + bs.length + 1 }) rest
  | [], s, rest, hp, _, hl => by
    have : ¬ (s.lineBytes + 1 > maxRequestLineBytes) := by simp at hl; omega
    simp [feed, step, count, act, hp, this]
  | c :: bs, s, rest, hp, hb, hl => by
    simp only [List.mem_cons, not_or, List.length_cons] at hb hl
    have : ¬ (s.lineBytes + 1 > maxRequestLineBytes) := by omega
    have hstep : step cfg s c = .reading { s with lineBytes := s.lineBytes + 1 } := by
      simp [step, count, act, hp, this, Ne.symm hb.1]
    rw [List.cons_append, feed, hstep, run_skip cfg bs]
    · congr 2; simp <;> omega
    all_goals first | exact hp | exact hb.2 | (simp; omega)

theorem run_name (cfg : Config) : ∀ (bs : Bytes) (s : St) (rest : Bytes), s.phase = .name → 58 ∉ bs →
    s.headerBytes + bs.length + 1 ≤ maxHeaderBytes →
    feed cfg (.reading s) (bs ++ 58 :: rest) = feed cfg (.reading { s with
      r0 := bs.reverse ++ s.r0, phase := .value, headerBytes := s.headerBytes + bs.length + 1 }) rest
  | [], s, rest, hp, _, hl => by
    have : ¬ (s.headerBytes + 1 > maxHeaderBytes) := by simp at hl; omega
    simp [feed, step, count, act, hp, this]
  | c :: bs, s, rest, hp, hb, hl => by
    simp only [List.mem_cons, not_or, List.length_cons] at hb hl
    have : ¬ (s.headerBytes + 1 > maxHeaderBytes) := by omega
    have hstep : step cfg s c = .reading { s with r0 := c :: s.r0, headerBytes := s.headerBytes + 1 } := by
      simp [step, count, act, hp, this, Ne.symm hb.1]
    rw [List.cons_append, feed, hstep, run_name cfg bs]
    · congr 2; simp <;> omega
    all_goals first | exact hp | exact hb.2 | (simp; omega)

theorem run_value (cfg : Config) : ∀ (bs : Bytes) (s : St) (rest : Bytes), s.phase = .value → 10 ∉ bs →
    s.headerBytes + bs.length + 1 ≤ maxHeaderBytes → s.headerCount + 1 ≤ maxHeaderCount →
    feed cfg (.reading s) (bs ++ 10 :: rest) = feed cfg (.reading { s with
      headers := addHeader s.headers s.r0.reverse (trim (bs.reverse ++ s.r1).reverse),
      headerCount := s.headerCount + 1, r0 := [], r1 := [], phase := .nameOrEnd,
      headerBytes := s.headerBytes + bs.length + 1 }) rest
  | [], s, rest, hp, _, hl, hn => by
    have : ¬ (s.headerBytes + 1 > maxHeaderBytes) := by simp at hl; omega
    have : ¬ (s.headerCount + 1 > maxHeaderCount) := by omega
    simp [feed, step, count, act, *]
  | c :: bs, s, rest, hp, hb, hl, hn => by
    simp only [List.mem_cons, not_or, List.length_cons] at hb hl
    have : ¬ (s.headerBytes + 1 > maxHeaderBytes) := by omega
    have hstep : step cfg s c = .reading { s with r1 := c :: s.r1, headerBytes := s.headerBytes + 1 } := by
      simp [step, count, act, hp, this, Ne.symm hb.1]
    rw [List.cons_append, feed, hstep, run_value cfg bs]
    · congr 2; simp <;> omega
    all_goals first | exact hp | exact hb.2 | exact hn | (simp; omega)

theorem run_body (cfg : Config) : ∀ (bs : Bytes) (s : St), s.phase = .body → bs ≠ [] →
    s.data.length + bs.length = s.len →
    feed cfg (.reading s) bs = .closed (.handled ⟨s.method, s.document, s.headers, s.data.reverse ++ bs⟩)
  | [], _, _, h, _ => absurd rfl h
  | [c], s, hp, _, hl => by
    have : s.len ≤ s.data.length + 1 := by simp at hl; omega
    simp [feed, step, count, act, hp, this]
  | c :: c' :: bs, s, hp, _, hl => by
    have : ¬ (s.len ≤ s.data.length + 1) := by simp at hl; omega
    have hstep : step cfg s c = .reading { s with data := c :: s.data } := by
      simp [step, count, act, hp, this]
    rw [feed, hstep, run_body cfg (c' :: bs)]
    · simp
    · exact hp
    · simp
    · simp at hl ⊢; omega

theorem addHeader_new : ∀ (hs : List (Bytes × Bytes)) (n v : Bytes),
    (∀ p ∈ hs, sameName p.1 n = false) → addHeader hs n v = hs ++ [(n, v)]
  | [], _, _, _ => rfl
  | (k, w) :: hs, n, v, h => by
    simp [addHeader, h (k, w) (by simp),
      addHeader_new hs n v (fun p hp => h p (List.mem_cons_of_mem _ hp))]

/-- What `trim` gives of the rest of a header line written in the plain
way: the value. -/
theorem trim_line {v : Bytes} (h1 : ∀ c, v.head? = some c → isSpace c = false)
    (h2 : ∀ c, v.getLast? = some c → isSpace c = false) : trim (32 :: (v ++ [13])) = v := by
  have h32 : isSpace 32 = true := by decide
  have h13 : isSpace 13 = true := by decide
  cases v with
  | nil => simp [trim, List.dropWhile, h32, h13]
  | cons a t =>
    have ha := h1 a rfl
    cases hr : (a :: t).reverse with
    | nil => simp at hr
    | cons b w =>
      have hb : isSpace b = false := h2 b (by rw [← List.head?_reverse, hr]; rfl)
      have e : (a :: (t ++ [13])).reverse = 13 :: b :: w := by
        rw [← List.cons_append, List.reverse_append, hr]; rfl
      simp only [trim, List.cons_append, List.dropWhile, h32, ha, e, h13, hb]
      rw [← hr, List.reverse_reverse]

/-- The state between header lines of a request written in the plain way. -/
def hdrState (m d : Bytes) (l : Nat) (hs : List (Bytes × Bytes)) (hb : Nat) : St :=
  { phase := .nameOrEnd, method := m, document := d, lineBytes := l, headers := hs,
    headerBytes := hb, headerCount := hs.length }

theorem feed_headers (cfg : Config) (m d : Bytes) (l : Nat) :
    ∀ (hs acc : List (Bytes × Bytes)) (hb : Nat) (rest : Bytes),
    (∀ h ∈ hs, (58 ∉ h.1 ∧ ∃ c k, h.1 = c :: k ∧ c ≠ 13 ∧ c ≠ 10) ∧ 10 ∉ h.2 ∧
      (∀ c, h.2.head? = some c → isSpace c = false) ∧ (∀ c, h.2.getLast? = some c → isSpace c = false)) →
    NoDupNames (acc ++ hs) → hb + (writeHeaders hs).length + 1 ≤ maxHeaderBytes →
    (acc ++ hs).length ≤ maxHeaderCount →
    feed cfg (.reading (hdrState m d l acc hb)) (writeHeaders hs ++ rest) =
      feed cfg (.reading (hdrState m d l (acc ++ hs) (hb + (writeHeaders hs).length))) rest
  | [], acc, hb, rest, _, _, _, _ => by simp [writeHeaders]
  | (k, v) :: hs, acc, hb, rest, hh, hnd, hl, hc => by
    obtain ⟨⟨hk, c, k', rfl, hc13, hc10⟩, hv, hv1, hv2⟩ := hh (_, v) (List.mem_cons_self ..)
    simp [writeHeaders] at hl
    simp only [List.length_append, List.length_cons] at hc
    have hnew : addHeader acc (c :: k') v = acc ++ [(c :: k', v)] := addHeader_new _ _ _ (fun p hp => by
      have h2 : ((acc.map (·.1)) ++ ((c :: k') :: hs.map (·.1))).Pairwise (fun a b => sameName a b = false) := by
        simpa [NoDupNames] using hnd
      exact (List.pairwise_append.mp h2).2.2 p.1 (List.mem_map.mpr ⟨p, hp, rfl⟩) (c :: k') (by simp))
    have e1 : step cfg (hdrState m d l acc hb) c =
        .reading { hdrState m d l acc hb with r0 := [c], headerBytes := hb + 1, phase := .name } := by
      have : ¬ (hb + 1 > maxHeaderBytes) := by omega
      simp [step, count, act, hdrState, this, hc13, hc10]
    have e2 : (32 :: (v ++ 13 :: 10 :: (writeHeaders hs ++ rest)) : Bytes) =
        (32 :: (v ++ [13])) ++ 10 :: (writeHeaders hs ++ rest) := by simp
    have ih := feed_headers cfg m d l hs (acc ++ [(c :: k', v)]) (hb + (k'.length + v.length + 5)) rest
      (fun h hm => hh h (List.mem_cons_of_mem _ hm)) (by simpa using hnd) (by omega) (by simp; omega)
    simp only [writeHeaders, List.cons_append, List.append_assoc]
    rw [feed, e1, run_name cfg k', e2, run_value cfg]
    · refine Eq.trans (congrArg (fun s => feed cfg (.reading s) _) ?_) (ih.trans ?_)
      · simp [hdrState, hnew, trim_line hv1 hv2] <;> omega
      · congr 2; simp [hdrState] <;> omega
    all_goals first | rfl | exact fun h => hk (List.mem_cons_of_mem _ h) | (simp [hv, hdrState]; done) |
      (simp [hdrState]; omega)

/-- A request written in the plain way is read back as itself. -/
theorem written_read {cfg : Config} {r : Request} (h : Plain cfg r) :
    feed cfg start (write r) = .closed (.handled r) := by
  obtain ⟨m, d, hs, data⟩ := r
  obtain ⟨hm, hd, hl, hn, hv, hnd, hsz, hauth, hbody⟩ := h
  simp only at hm hd hl hn hv hnd hsz hauth hbody
  have e0 : feed cfg start (write ⟨m, d, hs, data⟩) =
      feed cfg (.reading (hdrState m d (m.length + d.length + 12) [] 0)) (writeHeaders hs ++ 13 :: 10 :: data) := by
    unfold write start
    rw [run_method cfg, run_document cfg, run_skip cfg version]
    · congr 2; simp [hdrState, version] <;> omega
    all_goals first | rfl | assumption | decide | (simp [version]; omega)
  rw [e0, feed_headers cfg _ _ _ hs [] 0 _ (fun p hp => ⟨hn p hp, hv p hp⟩) (by simpa using hnd) (by omega)
    (by simpa using hsz.2)]
  have hlim : ¬ ((writeHeaders hs).length + 1 > maxHeaderBytes) := by omega
  cases hf : (findHeader hs contentLength).1 with
  | none =>
    rw [hf] at hbody
    simp only at hbody
    simp [feed, step, count, act, hdrState, hlim, endHeaders, St.request, hauth, hf, hbody]
  | some cl =>
    rw [hf] at hbody
    simp only at hbody
    by_cases h0 : data = []
    · simp [feed, step, count, act, hdrState, hlim, endHeaders, St.request, hauth, hf, hbody, h0]
    · simp [feed, step, count, act, hdrState, hlim, endHeaders, St.request, hauth, hf, hbody, h0]
      rw [run_body cfg data]
      · simp
      · rfl
      · exact h0
      · simp

/-- And so it is however the bytes written are cut into buffers. -/
theorem written_read_chunks {cfg : Config} {r : Request} (h : Plain cfg r) (chunks : List Bytes)
    (hc : chunks.flatten = write r) : readChunks cfg start chunks = .closed (.handled r) := by
  rw [readChunks_eq_feed, hc, written_read h]

end HobbesCore.HttpRequest
