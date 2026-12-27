/-
The reading of a storage file's page table and bindings: `readFile` in
`include/hobbes/fregion.H`.

A storage file starts with a header and a table that says what each of its
pages is for. The table is a chain: where it reaches the end of a page, the
last eight bytes of the page name the page it goes on in. After the table
come the bindings, in the pages the table marks for them: each a name, the
description of a type, and where in the file the value is.

All of that is bytes somebody else may have written. `readPageData` here
follows the C++ line by line.
-/
import HobbesCore.TypeCodec

namespace HobbesCore.FRegion

open TypeCodec (Bytes readBytes readNum readStr)

/-- Why a file is refused while its table and bindings are read. -/
inductive Err where
  /-- A read past the end of the file, or a length the file has no room for. -/
  | eof
  /-- "Not a valid structured data file": the first four bytes. -/
  | magic
  /-- "Cannot read file format version". -/
  | version
  /-- A page size `assertValidPageSize` refuses. -/
  | pageSize
  /-- The page table goes on in a page the file does not have, or one it
  has read already. -/
  | link
  /-- A binding ends in a page the page table does not have. -/
  | pageIndex
  /-- The model's own: more times round a loop than it was given. The
  theorems say it does not happen. -/
  | fuel
  deriving DecidableEq, Repr

/-- `pagedata::type()`: the upper two bits of the sixteen. Zero is the null
page, which ends the table. -/
def ptype (pd : Nat) : Nat := pd / 16384

/-- `pagedata::availBytes()`: the lower fourteen bits. -/
def availBytes (pd : Nat) : Nat := pd % 16384

/-- The loop of `readPageData`, from a place in the file, with the page size,
the pages read so far and the pages of the file the table has been read from
so far (`tocpages`, which is also what `readpages` holds). -/
def readPageData (fb : Bytes) (ps : Nat) :
    Nat → Nat → List Nat → List Nat → Except Err (List Nat × List Nat)
  | 0, _, _, _ => .error .fuel
  | fuel + 1, pos, pages, toc =>
    match readNum fb pos 2 with
    | .error _ => .error .eof
    | .ok (pd, _) =>
      if ptype pd = 0 then .ok (pages, toc)
      else
        if ps - (pos + 2) % ps = 8 then
          match readNum fb (pos + 2) 8 with
          | .error _ => .error .eof
          | .ok (next, _) =>
            if next < fb.length / ps ∧ next ∉ toc then
              readPageData fb ps fuel (ps * next) (pages ++ [pd]) (toc ++ [next])
            else .error .link
        else readPageData fb ps fuel (pos + 2) (pages ++ [pd]) toc

/-! ## The page table is read in a bounded number of steps -/

/-- Numbers that are all different and all below `n` are at most `n`. -/
theorem nodup_bound : ∀ (n : Nat) (l : List Nat), l.Nodup → (∀ x ∈ l, x < n) → l.length ≤ n
  | 0, l, _, h => by
    cases l with
    | nil => simp
    | cons a _ => exact absurd (h a (by simp)) (by omega)
  | n + 1, l, hn, h => by
    have hf : (l.filter (fun x => !decide (x = n))).length ≤ n := by
      apply nodup_bound n
      · exact hn.sublist List.filter_sublist
      · intro x hx
        simp at hx
        have := h x hx.1
        omega
    have hl : ∀ (l : List Nat), l.Nodup →
        l.length ≤ (l.filter (fun x => !decide (x = n))).length + 1 := by
      intro l
      induction l with
      | nil => simp
      | cons a t ih =>
        intro hnd
        rw [List.nodup_cons] at hnd
        by_cases ha : a = n
        · subst ha
          have : t.filter (fun x => !decide (x = a)) = t := by
            rw [List.filter_eq_self]
            intro x hx
            simp
            intro hxa; subst hxa; exact hnd.1 hx
          rw [List.filter_cons]
          simp [this]
        · have := ih hnd.2
          rw [List.filter_cons]
          simp [ha]
          omega
    have := hl l hn
    omega

/-- What holds each time round the loop: the place is an even number of
bytes into its page and at least ten short of the page's end, and the pages
the table has been read from are all different and all in the file (or the
first). -/
structure Inv (fb : Bytes) (ps pos : Nat) (toc : List Nat) : Prop where
  even : pos % 2 = 0
  room : pos % ps + 10 ≤ ps
  nodup : toc.Nodup
  inFile : ∀ x ∈ toc, x < fb.length / ps + 1

/-- How far the loop is from having to stop: the pages it has not read the
table from yet, as bytes, and the bytes left in the page it is in. -/
def measure (fb : Bytes) (ps pos : Nat) (toc : List Nat) : Nat :=
  (fb.length / ps + 1 - toc.length) * ps + (ps - pos % ps)

theorem readPageData_ends (fb : Bytes) (ps : Nat) (hps : ps % 2 = 0) (hmin : 256 ≤ ps) :
    ∀ (fuel pos : Nat) (pages toc : List Nat), Inv fb ps pos toc →
      measure fb ps pos toc < 2 * fuel →
      readPageData fb ps fuel pos pages toc ≠ .error .fuel := by
  intro fuel
  induction fuel with
  | zero => intro pos pages toc _ hm; omega
  | succ fuel ih =>
    intro pos pages toc inv hm
    unfold readPageData
    split
    · simp
    · split
      · simp
      · split
        · rename_i hjump
          split
          · simp
          · split
            · rename_i next _ _ hlink
              have hnd : (toc ++ [next]).Nodup := by
                rw [List.nodup_append]
                refine ⟨inv.nodup, by simp, ?_⟩
                intro a ha b hb
                simp at hb; subst hb
                intro hab; subst hab; exact hlink.2 ha
              have hin : ∀ x ∈ toc ++ [next], x < fb.length / ps + 1 := by
                intro x hx
                simp at hx
                rcases hx with hx | hx
                · exact inv.inFile x hx
                · omega
              have hlen := nodup_bound _ _ hnd hin
              simp at hlen
              have hmod : ps * next % ps = 0 := Nat.mul_mod_right ps next
              apply ih
              · refine ⟨?_, by omega, hnd, hin⟩
                rw [Nat.mul_mod, hps]; simp
              · -- one page fewer to read, and a whole page ahead
                unfold measure at hm ⊢
                simp only [List.length_append, List.length_singleton, hmod, Nat.sub_zero]
                obtain ⟨k, hk⟩ : ∃ k, fb.length / ps + 1 - toc.length = k + 1 :=
                  ⟨fb.length / ps - toc.length, by omega⟩
                have hk' : fb.length / ps + 1 - (toc.length + 1) = k := by omega
                rw [hk] at hm
                rw [hk']
                rw [Nat.succ_mul] at hm
                have := inv.room
                have : pos % ps < ps := Nat.mod_lt _ (by omega)
                omega
            · simp
        · rename_i hjump
          have hlt : pos % ps < ps := Nat.mod_lt _ (by omega)
          have hroom := inv.room
          have hstep : (pos + 2) % ps = pos % ps + 2 := by
            rw [Nat.add_mod, Nat.mod_eq_of_lt (show 2 < ps by omega)]
            exact Nat.mod_eq_of_lt (by omega)
          have heven : (pos % ps) % 2 = 0 := by
            have := inv.even
            have h1 : pos % ps = pos - ps * (pos / ps) := by
              have := Nat.div_add_mod pos ps; omega
            obtain ⟨j, hj⟩ : ∃ j, ps = 2 * j := ⟨ps / 2, by omega⟩
            have h2 : ps * (pos / ps) % 2 = 0 := by
              rw [hj, Nat.mul_assoc]; exact Nat.mul_mod_right 2 _
            have h3 : ps * (pos / ps) ≤ pos := Nat.mul_div_le pos ps
            omega
          apply ih
          · refine ⟨by have := inv.even; omega, ?_, inv.nodup, inv.inFile⟩
            rw [hstep]
            omega
          · unfold measure at hm ⊢
            rw [hstep]
            omega

/-- The pages the table is read from are all different, and each is a page
the file has (or the first): what `ensureTOCPageLink` is for. -/
theorem readPageData_pages (fb : Bytes) (ps : Nat) (hps : ps % 2 = 0) (hmin : 256 ≤ ps) :
    ∀ (fuel pos : Nat) (pages toc pages' toc' : List Nat), Inv fb ps pos toc →
      readPageData fb ps fuel pos pages toc = .ok (pages', toc') →
      toc'.Nodup ∧ ∀ x ∈ toc', x < fb.length / ps + 1 := by
  intro fuel
  induction fuel with
  | zero => intro pos pages toc pages' toc' _ h; cases h
  | succ fuel ih =>
    intro pos pages toc pages' toc' inv h
    unfold readPageData at h
    split at h
    · cases h
    · split at h
      · injection h with h; injection h with _ h2; subst h2
        exact ⟨inv.nodup, inv.inFile⟩
      · split at h
        · split at h
          · cases h
          · split at h
            · rename_i next _ _ hlink
              have hnd : (toc ++ [next]).Nodup := by
                rw [List.nodup_append]
                refine ⟨inv.nodup, by simp, ?_⟩
                intro a ha b hb
                simp at hb; subst hb
                intro hab; subst hab; exact hlink.2 ha
              have hin : ∀ x ∈ toc ++ [next], x < fb.length / ps + 1 := by
                intro x hx
                simp at hx
                rcases hx with hx | hx
                · exact inv.inFile x hx
                · omega
              have hmod : ps * next % ps = 0 := Nat.mul_mod_right ps next
              refine ih _ _ _ _ _ ⟨?_, by omega, hnd, hin⟩ h
              rw [Nat.mul_mod, hps]; simp
            · cases h
        · have hlt : pos % ps < ps := Nat.mod_lt _ (by omega)
          have hroom := inv.room
          have hstep : (pos + 2) % ps = pos % ps + 2 := by
            rw [Nat.add_mod, Nat.mod_eq_of_lt (show 2 < ps by omega)]
            exact Nat.mod_eq_of_lt (by omega)
          have heven : (pos % ps) % 2 = 0 := by
            have := inv.even
            obtain ⟨j, hj⟩ : ∃ j, ps = 2 * j := ⟨ps / 2, by omega⟩
            have h2 : ps * (pos / ps) % 2 = 0 := by
              rw [hj, Nat.mul_assoc]; exact Nat.mul_mod_right 2 _
            have h3 : ps * (pos / ps) ≤ pos := Nat.mul_div_le pos ps
            have := Nat.div_add_mod pos ps
            omega
          refine ih _ _ _ _ _ ⟨by have := inv.even; omega, ?_, inv.nodup, inv.inFile⟩ h
          rw [hstep]
          omega

/-! ## The bindings -/

/-- A binding: a name, the description of its type, where its value is, and
where the binding itself is in the file. -/
structure Binding where
  name : Bytes
  type : Bytes
  offset : Nat
  boffset : Nat
  deriving DecidableEq, Repr

/-- `readEnvironmentRecord`: where the value is, the name, the type. A name
or a type longer than what is left of the file is refused before it is read
(`ensureLengthInFile`). -/
def readEnvRecord (fb : Bytes) (pos : Nat) : Except Err (Binding × Nat) :=
  match readNum fb pos 8 with
  | .error _ => .error .eof
  | .ok (offset, p1) =>
    match readStr fb p1 with
    | .error _ => .error .eof
    | .ok (name, p2) =>
      match readStr fb p2 with
      | .error _ => .error .eof
      | .ok (type, p3) => .ok (⟨name, type, offset, pos⟩, p3)

/-- The loop of `readEnvironmentPage`: bindings one after another, until one
ends where the page table says the used part of its page ends. It gives the
bindings and the place after the last. `pages[tpage]` is only asked for with
the proof that the table has that page (`ensurePageInTable`). -/
def readEnvPage (fb : Bytes) (ps : Nat) (pages : List Nat) :
    Nat → Nat → List Binding → Except Err (List Binding × Nat)
  | 0, _, _ => .error .fuel
  | fuel + 1, pos, acc =>
    match readEnvRecord fb pos with
    | .error e => .error e
    | .ok (b, pos') =>
      if h : (pos' - 1) / ps < pages.length then
        if (pos' - 1) % ps + 1 = ps - availBytes (pages[(pos' - 1) / ps]'h) then
          .ok (acc ++ [b], pos')
        else readEnvPage fb ps pages fuel pos' (acc ++ [b])
      else .error .pageIndex

/-- `pageCount`. -/
def pageCount (ps sz : Nat) : Nat := sz / ps + (if sz % ps > 0 then 1 else 0)

/-- The loop at the end of `readFile`: each page the table marks as holding
bindings is read, and the pages its bindings ran on into are passed over. -/
def readEnv (fb : Bytes) (ps : Nat) (pages : List Nat) :
    Nat → Nat → List Binding → Except Err (List Binding)
  | 0, _, _ => .error .fuel
  | fuel + 1, p, acc =>
    if h : p < pages.length then
      if ptype (pages[p]'h) = 2 then
        match readEnvPage fb ps pages (fb.length + 1) (ps * p) [] with
        | .error e => .error e
        | .ok (bs, endPos) =>
          readEnv fb ps pages fuel (p + pageCount ps (endPos - ps * p) - 1 + 1) (acc ++ bs)
      else readEnv fb ps pages fuel (p + 1) acc
    else .ok acc

/-- What `readFile` leaves in an `imagefile`. -/
structure Image where
  pageSize : Nat
  version : Nat
  pages : List Nat
  tocpages : List Nat
  bindings : List Binding
  deriving DecidableEq, Repr

/-- `readFile`. The file's size is the number of its bytes. -/
def readFile (fb : Bytes) (minVersion maxVersion : Nat) : Except Err Image :=
  match readNum fb 0 4, readNum fb 4 2, readNum fb 6 2 with
  | .ok (magic, _), .ok (ps, _), .ok (version, _) =>
    if magic ≠ 0x10a1db0d then .error .magic
    else if version < minVersion ∨ version > maxVersion then .error .version
    else if ps < 256 ∨ ps > 16384 ∨ ps % 2 ≠ 0 then .error .pageSize
    else
      match readNum fb 8 2 with
      | .error _ => .error .eof
      | .ok (pd, _) =>
        match readPageData fb ps (fb.length + ps) 10 [pd] [0] with
        | .error e => .error e
        | .ok (pages, toc) =>
          match readEnv fb ps pages (pages.length + 1) 0 [] with
          | .error e => .error e
          | .ok bs => .ok ⟨ps, version, pages, toc, bs⟩
  | _, _, _ => .error .eof

/-! ## The bindings are read in a bounded number of steps -/

open TypeCodec (readNum_ok readStr_ok) in
theorem readEnvRecord_ok {fb : Bytes} {pos : Nat} {b : Binding} {pos' : Nat}
    (h : readEnvRecord fb pos = .ok (b, pos')) : pos + 24 ≤ pos' ∧ pos' ≤ fb.length := by
  unfold readEnvRecord at h
  split at h
  · cases h
  · rename_i h1
    split at h
    · cases h
    · rename_i h2
      split at h
      · cases h
      · rename_i h3
        injection h with h; injection h with _ h'; subst h'
        have a := readNum_ok h1
        have b := readStr_ok h2
        have c := readStr_ok h3
        omega

theorem readEnvRecord_err {fb : Bytes} {pos : Nat} {e : Err}
    (h : readEnvRecord fb pos = .error e) : e = .eof := by
  unfold readEnvRecord at h
  repeat' split at h
  all_goals first
    | (injection h with h; exact h.symm)
    | cases h

/-- Each binding takes at least twenty-four bytes of the file, so the loop
over them goes round no more times than the file has bytes for. -/
theorem readEnvPage_ends (fb : Bytes) (ps : Nat) (pages : List Nat) :
    ∀ (fuel pos : Nat) (acc : List Binding), fb.length < pos + 24 * (fuel + 1) →
      readEnvPage fb ps pages (fuel + 1) pos acc ≠ .error .fuel := by
  intro fuel
  induction fuel with
  | zero =>
    intro pos acc h
    unfold readEnvPage
    split
    · rename_i e he
      have := readEnvRecord_err he
      subst this; simp
    · rename_i b pos' hb
      have := readEnvRecord_ok hb
      omega
  | succ fuel ih =>
    intro pos acc h
    unfold readEnvPage
    split
    · rename_i e he
      have := readEnvRecord_err he
      subst this; simp
    · rename_i b pos' hb
      have := readEnvRecord_ok hb
      split
      · split
        · simp
        · exact ih _ _ (by omega)
      · simp

/-- The loop over a page's bindings ends at least one binding on from where
it started. -/
theorem readEnvPage_ok (fb : Bytes) (ps : Nat) (pages : List Nat) :
    ∀ (fuel pos : Nat) (acc bs : List Binding) (endPos : Nat),
      readEnvPage fb ps pages fuel pos acc = .ok (bs, endPos) → pos + 24 ≤ endPos := by
  intro fuel
  induction fuel with
  | zero => intro pos acc bs endPos h; cases h
  | succ fuel ih =>
    intro pos acc bs endPos h
    unfold readEnvPage at h
    split at h
    · cases h
    · rename_i b pos' hb
      have := readEnvRecord_ok hb
      split at h
      · split at h
        · injection h with h; injection h with _ h2; subst h2; omega
        · have := ih _ _ _ _ h; omega
      · cases h

theorem pageCount_pos (ps sz : Nat) (h : 0 < sz) : 1 ≤ pageCount ps sz := by
  unfold pageCount
  split
  · exact Nat.le_add_left 1 _
  · rename_i hz
    have hm : sz % ps = 0 := by omega
    have hps : 0 < ps := by
      cases ps with
      | zero => simp at hm; omega
      | succ k => omega
    have : 1 ≤ sz / ps := by
      rw [Nat.le_div_iff_mul_le hps]
      have := Nat.div_add_mod sz ps
      have hle := Nat.le_of_dvd h (Nat.dvd_of_mod_eq_zero hm)
      omega
    omega

/-- Each page of bindings read moves on by at least a page, so the loop over
the page table goes round no more times than the table has pages. -/
theorem readEnv_ends (fb : Bytes) (ps : Nat) (pages : List Nat) :
    ∀ (fuel p : Nat) (acc : List Binding), pages.length < p + (fuel + 1) →
      readEnv fb ps pages (fuel + 1) p acc ≠ .error .fuel := by
  intro fuel
  induction fuel with
  | zero =>
    intro p acc h
    unfold readEnv
    split
    · omega
    · simp
  | succ fuel ih =>
    intro p acc h
    unfold readEnv
    split
    · split
      · split
        · rename_i e he
          intro hc; injection hc with hc; subst hc
          exact readEnvPage_ends fb ps pages fb.length (ps * p) [] (by omega) he
        · rename_i bs endPos hpage
          have h24 := readEnvPage_ok fb ps pages _ _ _ _ _ hpage
          have := pageCount_pos ps (endPos - ps * p) (by omega)
          exact ih _ _ (by omega)
      · exact ih _ _ (by omega)
    · simp

/-- **Reading a file's page table and bindings ends**, whatever the file
holds. The model's loops are given a number of times they may go round, and
`Err.fuel` is what they say when it runs out. It never does: the table is
read in fewer steps than the file has bytes, since its chain of pages cannot
come back to a page it has been in, and the bindings in fewer steps than a
twenty-fourth of that. -/
theorem readFile_ends (fb : Bytes) (minVersion maxVersion : Nat) :
    readFile fb minVersion maxVersion ≠ .error .fuel := by
  unfold readFile
  split
  · rename_i magic _ ps _ version _ _ _ _
    split
    · simp
    · split
      · simp
      · split
        · simp
        · rename_i hps
          have hps' : 256 ≤ ps ∧ ps ≤ 16384 ∧ ps % 2 = 0 := by omega
          split
          · simp
          · rename_i pd _ _
            split
            · rename_i e he
              intro hc; injection hc with hc; subst hc
              have hmod : 10 % ps = 10 := Nat.mod_eq_of_lt (by omega)
              have inv : Inv fb ps 10 [0] :=
                ⟨by decide, by omega, by simp, by intro x hx; simp at hx; subst hx; exact Nat.succ_pos _⟩
              refine readPageData_ends fb ps hps'.2.2 hps'.1 _ 10 [pd] [0] inv ?_ he
              unfold measure
              have := Nat.div_mul_le_self fb.length ps
              simp [hmod]
              omega
            · rename_i pages toc _
              split
              · rename_i e he
                intro hc; injection hc with hc; subst hc
                exact readEnv_ends fb ps pages pages.length 0 [] (by omega) he
              · simp
  · simp

/-- **The page table is a chain of different pages of the file.** In a file
that is read, the pages the table was read from are all different, and each
but the first is a whole page inside the file. -/
theorem readFile_tocpages (fb : Bytes) (minVersion maxVersion : Nat) (img : Image)
    (h : readFile fb minVersion maxVersion = .ok img) :
    img.tocpages.Nodup ∧ ∀ x ∈ img.tocpages, x ≤ fb.length / img.pageSize := by
  unfold readFile at h
  split at h
  · rename_i magic _ ps _ version _ _ _ _
    split at h
    · cases h
    · split at h
      · cases h
      · split at h
        · cases h
        · rename_i hps
          have hps' : 256 ≤ ps ∧ ps ≤ 16384 ∧ ps % 2 = 0 := by omega
          split at h
          · cases h
          · rename_i pd _ _
            split at h
            · cases h
            · rename_i pages toc hpd
              split at h
              · cases h
              · injection h with h; subst h
                have hmod : 10 % ps = 10 := Nat.mod_eq_of_lt (by omega)
                have inv : Inv fb ps 10 [0] :=
                  ⟨by decide, by omega, by simp, by intro x hx; simp at hx; subst hx; exact Nat.succ_pos _⟩
                have := readPageData_pages fb ps hps'.2.2 hps'.1 _ 10 [pd] [0] _ _ inv hpd
                exact ⟨this.1, fun x hx => by have := this.2 x hx; simp; omega⟩
  · cases h

/-! ## Where a value is

A binding says where in the file its value is, and a value says where the
values it refers to are: every one an offset or a count read from the file.
Before any is used it goes through one of three checks. The numbers of the
C++ are `size_t`, which wrap at `word`; these are the checks, and what
passing one gives the code after it. -/

/-- One more than the largest `size_t`. -/
def word : Nat := 2 ^ 64

/-- `ensureDataInFile`, against the size the file has: `sz` bytes at
`fpos`. -/
def dataInFile (fileSize fpos sz : Nat) : Bool :=
  fpos ≤ fileSize && sz ≤ fileSize - fpos

/-- `ensureCountInFile`: `n` values of `esz` bytes at `dataPos`. Values of
no size are held to one for each byte of the file, in a file open to be
read. -/
def countInFile (readonly : Bool) (fileSize dataPos esz n : Nat) : Bool :=
  if esz = 0 ∧ readonly = false then true
  else
    let start := if esz = 0 then 0 else dataPos
    let each := if esz = 0 then 1 else esz
    start ≤ fileSize && n ≤ (fileSize - start) / each

/-- `ensureLinksEndInFile`: `steps` along a chain of nodes of `nodeSize`
bytes. -/
def linksEndInFile (fileSize steps nodeSize : Nat) : Bool :=
  steps ≤ 1 + fileSize / nodeSize

/-- **Data that passes is inside the file.** The check subtracts where a
sum could wrap, so it is this and nothing weaker. -/
theorem dataInFile_iff (fileSize fpos sz : Nat) :
    dataInFile fileSize fpos sz = true ↔ fpos + sz ≤ fileSize := by
  simp only [dataInFile, Bool.and_eq_true, decide_eq_true_eq]
  omega

/-- For data that passes, the sum `fpos + sz` that `mapFileData` goes on to
compute does not wrap, and the pages it maps are in order and no later than
the file's last. -/
theorem dataInFile_maps (fileSize fpos sz pageSize : Nat)
    (h : dataInFile fileSize fpos sz = true) (hf : fileSize < word) :
    (fpos + sz) % word = fpos + sz ∧
    fpos / pageSize ≤ (fpos + sz) / pageSize ∧
    (fpos + sz) / pageSize ≤ fileSize / pageSize := by
  have h := (dataInFile_iff _ _ _).mp h
  exact ⟨Nat.mod_eq_of_lt (by omega), Nat.div_le_div_right (by omega), Nat.div_le_div_right h⟩

/-- **A count that passes has all its values inside the file**, and the
product `n * esz` that the code after it computes does not wrap: a count
near `word`, whose product would wrap to something small, does not pass. -/
theorem countInFile_data (readonly : Bool) (fileSize dataPos esz n : Nat)
    (h : countInFile readonly fileSize dataPos esz n = true) (he : 0 < esz)
    (hf : fileSize < word) :
    dataInFile fileSize dataPos (n * esz) = true ∧ (n * esz) % word = n * esz := by
  have he' : esz ≠ 0 := by omega
  simp only [countInFile, he', false_and, if_false, Bool.and_eq_true, decide_eq_true_eq] at h
  have h2 : n * esz ≤ fileSize - dataPos :=
    Nat.le_trans (Nat.mul_le_mul_right _ h.2) (Nat.div_mul_le_self _ _)
  refine ⟨(dataInFile_iff _ _ _).mpr (by omega), Nat.mod_eq_of_lt (by omega)⟩

/-- A count of values of no size, in a file open to be read, is no more
than the file has bytes: a loop over them ends in that many turns. -/
theorem countInFile_empty (fileSize dataPos n : Nat)
    (h : countInFile true fileSize dataPos 0 n = true) : n ≤ fileSize := by
  simpa [countInFile] using h

/-- Nodes of `k` bytes that are inside a file and do not overlap, in the
order they lie in it, are no more than the file has room for. -/
theorem nodes_bound (fileSize k : Nat) : ∀ (os : List Nat) (lo : Nat),
    os.Pairwise (fun a b => a + k ≤ b) → (∀ o ∈ os, lo ≤ o ∧ o + k ≤ fileSize) →
    lo + os.length * k ≤ max lo fileSize
  | [], lo, _, _ => by simp; omega
  | o :: os, lo, hp, hin => by
    rw [List.pairwise_cons] at hp
    have ho := hin o (by simp)
    have := nodes_bound fileSize k os (o + k) hp.2
      (fun x hx => ⟨hp.1 x hx, (hin x (by simp [hx])).2⟩)
    simp only [List.length_cons, Nat.add_mul, Nat.one_mul]
    omega

/-- **A walk that visits each node once is never refused.** A chain of
nodes that are inside the file and do not overlap has no more nodes than
`ensureLinksEndInFile` allows steps, so the only walks it stops are those
that come back to a node or leave the file. -/
theorem linksEndInFile_of_nodes (fileSize k : Nat) (os : List Nat) (hk : 0 < k)
    (hp : os.Pairwise (fun a b => a + k ≤ b)) (hin : ∀ o ∈ os, o + k ≤ fileSize) :
    linksEndInFile fileSize os.length k = true := by
  have := nodes_bound fileSize k os 0 hp (fun o ho => ⟨Nat.zero_le _, hin o ho⟩)
  simp only [linksEndInFile, decide_eq_true_eq]
  have h2 : os.length ≤ fileSize / k := by
    rw [Nat.le_div_iff_mul_le hk]
    omega
  omega

/-- A walk that is not refused has taken no more steps than the file has
bytes, and one. -/
theorem linksEndInFile_bound (fileSize steps nodeSize : Nat)
    (h : linksEndInFile fileSize steps nodeSize = true) : steps ≤ 1 + fileSize := by
  simp only [linksEndInFile, decide_eq_true_eq] at h
  have := Nat.div_le_self fileSize nodeSize
  omega

end HobbesCore.FRegion
