.. This page is generated from lean/ by lean/gen-doc.sh. Do not edit it.

Typing Rules
************

This page states the typing rules for the core of the language, and how the
terms of that core evaluate. It is generated from the Lean model in ``lean/``,
where the rules are proved sound: a closed, well-typed term never reaches a
state the rules give no meaning to. The failures the types do not rule out
are listed under "Failures the types allow".

The model covers part of the language. Type classes and every other
constraint, type inference, assignment to anything but an array element or a
record member, and polymorphic top-level definitions are outside it; ``lean/README.md`` lists what is covered and how the model's
terms relate to the syntax you write.

The rules describe a program after the compiler has resolved its overloaded
names. Where you write ``1 + 2``, the rules see the built-in operator the
``Add`` instance for ``int`` stands for, applied to two constants.

Reading the rules
=================

A rule says that the judgment under the line holds when every judgment over
it does. ``Γ ⊢ e : T`` reads "in context ``Γ``, the term ``e`` has type
``T``"; a context lists the types of the variables in scope, and ``·`` is
the empty one. ``e ⟶ e'`` reads "``e`` evaluates to ``e'`` in one step".

Arrays and records can be written to, and Hobbes passes them and variants
around by reference. So they live in a store, ``μ``, and a term refers to one
by its address, ``#l``. ``μ(#l) = array cs`` says that the object at ``#l`` is
an array with the cells ``cs``, ``μ(#l) = fixed cs`` that it is a
fixed-length array with them, ``μ(#l) = record ls cs`` that it is a record
whose members have the labels ``ls`` and the cells ``cs``, and
``μ(#l) = |l = v|`` that it is a variant made with constructor ``l`` and
payload ``v``. ``cs(n) = v`` says that cell ``n`` holds ``v``; a cell of a new
array is unwritten until something is assigned to it, and is written ``_``. A
step that reads or changes the store is written ``μ | e ⟶ μ' | e'``, with the
store before and after; a step written without one leaves the store as it
was. ``μ, o`` is ``μ`` with one more object, whose address is ``#next(μ)``,
``μ[#l := o]`` is ``μ`` with the object at ``#l`` replaced, and
``μ[#l.k := c]`` is ``μ`` with cell ``k`` of that object replaced. In a typing
rule, ``S`` gives the type of the object at each address; a program as you
write it has no addresses in it.

The model has no variable names: a variable is the number of binders between
it and the one that binds it. The page writes ``x`` for the variable the
nearest binder introduces and ``f`` for the next one out, and ``t`` for the
type variable that ``^t.T`` and ``exists t.T`` bind. ``e[v/x]`` is ``e`` with
``v`` in place of ``x``, and ``T[W/t]`` is ``T`` with ``W`` in place of
``t``.

The model builds records and arrays one member at a time and takes variants
apart one constructor at a time. ``{l = e, ..r}`` is the record ``r`` with
member ``l`` added in front, ``(l = e, ..r)`` is the same for the arguments of
a call, which a function takes as one record, ``[e, ..a]`` is the array ``a`` with ``e`` added
in front, and ``case e of |l = x| b else x. r`` runs ``b`` when ``e`` was
built with ``l`` and otherwise runs ``r`` with ``x`` bound to ``e``. The
record, array and ``case`` forms you write are nestings of these.

``c`` is a constant of a primitive type and ``typeof(c)`` is that type. ``o``
is a built-in operator on constants: arithmetic and comparison at each of
``char``, ``byte``, ``short``, ``int``, ``long``, ``int128``, ``float`` and
``double`` (division at every one of those but ``char`` and ``byte``, and
remainder at ``short``, ``int``, ``long`` and ``int128``), the bitwise
operators and shifts at ``byte``, ``int``, ``long`` and ``int128``, negation, ``not``, and the conversions between
primitive types. ``o : p -> r`` gives an operator's argument and result types,
and ``o(c) = c'`` what it computes. An operator is *undefined* at some
constants: dividing an integer by zero, or the least integer of a type by -1,
and shifting by a distance that is negative or not less than the width of the
type.

Typing
======

``var``

.. code-block:: text

   Γ(x) = A
   ---------
   Γ ⊢ x : A

``lit``

.. code-block:: text

   -----------------
   Γ ⊢ c : typeof(c)

``op1``

A built-in operator takes and returns the primitive types of its signature.

.. code-block:: text

   o : p -> r     Γ ⊢ a : p
   ------------------------
   Γ ⊢ o(a) : r

``op2``

.. code-block:: text

   o : (p * p) -> r     Γ ⊢ a : p     Γ ⊢ b : p
   --------------------------------------------
   Γ ⊢ o(a, b) : r

``ite``

.. code-block:: text

   Γ ⊢ c : bool     Γ ⊢ t : A     Γ ⊢ e : A
   ----------------------------------------
   Γ ⊢ if c then t else e : A

``lam``

.. code-block:: text

   Γ, x : A ⊢ b : B
   -----------------
   Γ ⊢ \x.b : A -> B

``fixfn``

Inside its own body a recursive function has the type it is given.

.. code-block:: text

   Γ, f : A -> B, x : A ⊢ b : B
   ----------------------------
   Γ ⊢ fix f.\x.b : A -> B

``app``

.. code-block:: text

   Γ ⊢ f : A -> B     Γ ⊢ a : A
   ----------------------------
   Γ ⊢ f(a) : B

``let_``

``let`` does not generalise: the bound variable has one type in the body.

.. code-block:: text

   Γ ⊢ e : A     Γ, x : A ⊢ b : B
   ------------------------------
   Γ ⊢ let x = e in b : B

``recNil``

.. code-block:: text

   -----------
   Γ ⊢ {} : {}

``recCons``

.. code-block:: text

   Γ ⊢ e : A     Γ ⊢ r : {R}
   ---------------------------
   Γ ⊢ {l = e, ..r} : {l:A, R}

``argCons``

.. code-block:: text

   Γ ⊢ e : A     Γ ⊢ r : {R}
   ---------------------------
   Γ ⊢ (l = e, ..r) : {l:A, R}

``proj``

.. code-block:: text

   Γ ⊢ e : {R}     (l:A) in R
   --------------------------
   Γ ⊢ e.l : A

``rtail``

A record without its first member is a record of the rest. A tuple's members are numbered from zero again.

.. code-block:: text

   R is a list of members     Γ ⊢ e : {l:A, R}
   -------------------------------------------
   Γ ⊢ recordTail(e) : {tail(l:A, R)}

``rset``

A member is written with a value of the member's type.

.. code-block:: text

   Γ ⊢ e : {R}     (l:A) in R     Γ ⊢ v : A
   ----------------------------------------
   Γ ⊢ e.l <- v : ()

``inj``

A variant value has any variant type that gives its constructor its payload type.

.. code-block:: text

   Γ ⊢ e : A     (l:A) in R
   ------------------------
   Γ ⊢ |l = e| : |R|

``vcase``

The branch for ``l`` sees the payload; the fallback sees the same variant with ``l`` struck off.

.. code-block:: text

   Γ ⊢ e : |l:A, R|     Γ, x : A ⊢ b : T     Γ, x : |R| ⊢ r : T
   ------------------------------------------------------------
   Γ ⊢ case e of |l = x| b else x. r : T

``absurd``

.. code-block:: text

   Γ ⊢ e : ||
   -------------------------
   Γ ⊢ case e of nothing : T

``arrNil``

.. code-block:: text

   ------------
   Γ ⊢ [] : [A]

``arrCons``

.. code-block:: text

   Γ ⊢ e : A     Γ ⊢ a : [A]
   -------------------------
   Γ ⊢ [e, ..a] : [A]

``aidx``

.. code-block:: text

   Γ ⊢ a : [A]     Γ ⊢ i : long
   ----------------------------
   Γ ⊢ a[i] : A

``alen``

An array's length is a ``long``, whatever its elements are.

.. code-block:: text

   Γ ⊢ a : [A]
   --------------------
   Γ ⊢ length(a) : long

``anew``

A new array can be of any element type; nothing is in it yet.

.. code-block:: text

   Γ ⊢ n : long
   ---------------------
   Γ ⊢ newArray(n) : [A]

``anewz``

A new zeroed array is of a primitive element type, and holds that type's zero.

.. code-block:: text

   Γ ⊢ n : long
   ----------------------
   Γ ⊢ newArrayZ(n) : [p]

``acell``

An element of an array of records, as the record to write a member of.

.. code-block:: text

   R is a list of members     ls are the labels of R     Γ ⊢ a : [{R}]     Γ ⊢ i : long
   ------------------------------------------------------------------------------------
   Γ ⊢ a[i] : {R}

``aset``

.. code-block:: text

   Γ ⊢ a : [A]     Γ ⊢ i : long     Γ ⊢ v : A
   ------------------------------------------
   Γ ⊢ a[i] <- v : ()

``acut``

``unsafeSetLength``: an array of any element type and a ``long``.

.. code-block:: text

   Γ ⊢ a : [A]     Γ ⊢ n : long
   ------------------------------
   Γ ⊢ unsafeSetLength(a, n) : ()

``fnew``

A new fixed-length array can be of any element type; nothing is in it yet.

.. code-block:: text

   -----------------------
   Γ ⊢ newPrim() : [:A|n:]

``fnewz``

A new zeroed fixed-length array is of a primitive element type.

.. code-block:: text

   ------------------------
   Γ ⊢ newPrimZ() : [:p|n:]

``rnew``

A new record can be of any record type with those members; none is written yet.

.. code-block:: text

   R is a list of members     ls are the labels of R
   -------------------------------------------------
   Γ ⊢ newPrim() : {R}

``flen``

.. code-block:: text

   Γ ⊢ a : [:A|n:]
   ----------------------
   Γ ⊢ salength(a) : long

``fidx``

.. code-block:: text

   Γ ⊢ a : [:A|n:]     Γ ⊢ i : long
   --------------------------------
   Γ ⊢ saelem(a, i) : A

``fset``

.. code-block:: text

   Γ ⊢ a : [:A|n:]     Γ ⊢ i : long     Γ ⊢ v : A
   ----------------------------------------------
   Γ ⊢ saelem(a, i) <- v : ()

``fcopy``

``saacopy``: the two arrays have the same element type, and the count is a ``long``.

.. code-block:: text

   Γ ⊢ a : [:A|n:]     Γ ⊢ s : [A]     Γ ⊢ c : long
   ------------------------------------------------
   Γ ⊢ saacopy(a, s, c) : ()

``locFarr``

.. code-block:: text

   S(l) = [:A|n:]
   ----------------
   Γ ⊢ #l : [:A|n:]

``locArr``

The store typing ``S`` gives the type of the array or record at each address.

.. code-block:: text

   S(l) = [A]
   ------------
   Γ ⊢ #l : [A]

``locRec``

.. code-block:: text

   S(l) = {R}
   ------------
   Γ ⊢ #l : {R}

``locVar``

For a variant, ``S`` gives the type with the one constructor it was made with. It has any variant type that gives that constructor its payload type.

.. code-block:: text

   S(p) = |l:A|     (l:A) in R
   ---------------------------
   Γ ⊢ #p : |R|

``roll``

.. code-block:: text

   Γ ⊢ e : T[^t.T/t]
   ------------------
   Γ ⊢ roll(e) : ^t.T

``unroll``

.. code-block:: text

   Γ ⊢ e : ^t.T
   -------------------------
   Γ ⊢ unroll(e) : T[^t.T/t]

``vlift``

A variant is a variant of any constructors that include its own, each with the payload type it had (``variantLiftTail``).

.. code-block:: text

   every member of R is in R'     Γ ⊢ e : |R|
   ------------------------------------------
   Γ ⊢ variantLiftTail(e) : |R'|

``pack``

``W`` is the hidden witness type.

.. code-block:: text

   Γ ⊢ e : T[W/t]
   -----------------------
   Γ ⊢ pack e : exists t.T

``unpack``

The body is checked with the witness as a fresh type variable, which the result type ``B`` cannot mention.

.. code-block:: text

   Γ ⊢ e : exists t.T     Γ, x : T ⊢ b : B
   ---------------------------------------
   Γ ⊢ unpack x = e in b : B

Values
======

A value is a term that is fully evaluated.

``lit``

.. code-block:: text

   ------------
   c is a value

``lam``

.. code-block:: text

   ---------------
   \x.b is a value

``fixfn``

.. code-block:: text

   ---------------------
   fix f.\x.b is a value

``loc``

.. code-block:: text

   -------------
   #l is a value

``roll``

.. code-block:: text

   e is a value
   ------------------
   roll(e) is a value

``pack``

.. code-block:: text

   e is a value
   -----------------
   pack e is a value

``rtail``

A record from a later member on is a reference to that record.

.. code-block:: text

   e is a value
   ------------------------
   recordTail(e) is a value

Storing a value
===============

A record, a variant or a fixed-length array that is put in an array, a record
or a variant is stored there by value: what is stored is a copy. Compiled code keeps such a
member inside the object it is a member of. Here the member is an object of
its own that only that one cell refers to, which comes to the same thing.
Everything else is *shared*: it is stored as it is.

``ds <- ss ⟶ rs`` reads "storing the values ``ss`` in cells that hold ``ds``
leaves them holding ``rs``". A cell that already holds a record has the new
record written over it member by member, so a reference to that member taken
earlier sees what was stored. A cell that holds a variant keeps its variant
when the one stored has the same constructor.

``lit``

.. code-block:: text

   -----------
   c is shared

``lam``

.. code-block:: text

   --------------
   \x.b is shared

``fixfn``

.. code-block:: text

   --------------------
   fix f.\x.b is shared

``roll``

.. code-block:: text

   -----------------
   roll(e) is shared

``pack``

.. code-block:: text

   ----------------
   pack e is shared

``arr``

.. code-block:: text

   μ(#l) = array cs
   ----------------
   #l is shared

``nil``

.. code-block:: text

   ---------------
   [] <- []  ⟶  []

``unwritten``

Nothing was written to the source cell: nothing is in the copy.

.. code-block:: text

   μ | ds <- ss  ⟶  μ' | rs
   ---------------------------------------------
   μ | [d, ..ds] <- [_, ..ss]  ⟶  μ' | [_, ..rs]

``shared``

.. code-block:: text

   v is shared     μ | ds <- ss  ⟶  μ' | rs
   ---------------------------------------------
   μ | [d, ..ds] <- [v, ..ss]  ⟶  μ' | [v, ..rs]

``recNew``

A record stored in an unwritten cell is copied to a new record: the members the reference is to, where it is to a record from a later member on.

.. code-block:: text

   v is #s from member k on     μ(#s) = record ls cs     μ | unwritten(cs from k) <- cs from k  ⟶  μ1 | cs1     μ1, record ls from k cs1 | ds <- ss  ⟶  μ' | rs
   ------------------------------------------------------------------------------------------------------------------------------------------------------------
   μ | [_, ..ds] <- [v, ..ss]  ⟶  μ' | [#next(μ1), ..rs]

``recInto``

A record stored in a cell that holds one is copied over it: over the members the cell's reference is to.

.. code-block:: text

   v is #s from member k on     d is #c from member j on     μ(#s) = record ls cs     μ(#c) = record ls0 cs0     μ | cs0 from j <- cs from k  ⟶  μ1 | cs1     μ1[#c := record ls0 cs0 up to j ++ cs1] | ds <- ss  ⟶  μ' | rs
   -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
   μ | [d, ..ds] <- [v, ..ss]  ⟶  μ' | [d, ..rs]

``farrNew``

A fixed-length array stored in an unwritten cell is copied to a new one.

.. code-block:: text

   μ(#s) = fixed cs     μ | unwritten(cs) <- cs  ⟶  μ1 | cs1     μ1, fixed cs1 | ds <- ss  ⟶  μ' | rs
   --------------------------------------------------------------------------------------------------
   μ | [_, ..ds] <- [#s, ..ss]  ⟶  μ' | [#next(μ1), ..rs]

``farrInto``

A fixed-length array stored in a cell that holds one is copied over it.

.. code-block:: text

   μ(#s) = fixed cs     μ(#c) = fixed cs0     μ | cs0 <- cs  ⟶  μ1 | cs1     μ1[#c := fixed cs1] | ds <- ss  ⟶  μ' | rs
   --------------------------------------------------------------------------------------------------------------------
   μ | [#c, ..ds] <- [#s, ..ss]  ⟶  μ' | [#c, ..rs]

``varNew``

A variant stored in an unwritten cell is copied to a new variant.

.. code-block:: text

   μ(#s) = |l = v|     μ | [_] <- [v]  ⟶  μ1 | [v1]     μ1, |l = v1| | ds <- ss  ⟶  μ' | rs
   ----------------------------------------------------------------------------------------
   μ | [_, ..ds] <- [#s, ..ss]  ⟶  μ' | [#next(μ1), ..rs]

``varInto``

A variant stored in a cell that holds one with the same constructor is copied over it.

.. code-block:: text

   μ(#s) = |l = v|     μ(#c) = |l = v0|     μ | [v0] <- [v]  ⟶  μ1 | [v1]     μ1[#c := |l = v1|] | ds <- ss  ⟶  μ' | rs
   --------------------------------------------------------------------------------------------------------------------
   μ | [#c, ..ds] <- [#s, ..ss]  ⟶  μ' | [#c, ..rs]

``varOver``

A variant stored in a cell that holds one with another constructor is copied to a new variant.

.. code-block:: text

   μ(#s) = |l = v|     μ(#c) = |l0 = v0|     l0 ≠ l     μ | [_] <- [v]  ⟶  μ1 | [v1]     μ1, |l = v1| | ds <- ss  ⟶  μ' | rs
   -------------------------------------------------------------------------------------------------------------------------
   μ | [#c, ..ds] <- [#s, ..ss]  ⟶  μ' | [#next(μ1), ..rs]

Evaluation
==========

Evaluation is call-by-value and left to right.

Computation
-----------

``op1Eval``

.. code-block:: text

   o(c) = c'
   -----------
   o(c)  ⟶  c'

``op2Eval``

.. code-block:: text

   o(c1, c2) = c'
   ----------------
   o(c1, c2)  ⟶  c'

``iteTrue``

.. code-block:: text

   ---------------------------
   if true then t else e  ⟶  t

``iteFalse``

.. code-block:: text

   ----------------------------
   if false then t else e  ⟶  e

``beta``

.. code-block:: text

   v is a value
   --------------------
   (\x.b)(v)  ⟶  b[v/x]

``betaFix``

.. code-block:: text

   v is a value
   ----------------------------------------
   (fix f.\x.b)(v)  ⟶  b[v/x, fix f.\x.b/f]

``letV``

.. code-block:: text

   v is a value
   -------------------------
   let x = v in b  ⟶  b[v/x]

``mkRecNil``

The empty record is a new record with no members.

.. code-block:: text

   -------------------------------------
   μ | {}  ⟶  μ, record [] [] | #next(μ)

``mkRecCons``

Putting a member in front of a record makes a new record, with a copy of the member and of each member the record had.

.. code-block:: text

   v is a value     rv is #r from member j on     μ(#r) = record ls cs     μ | [_, ..unwritten(cs from j)] <- [v, ..cs from j]  ⟶  μ' | cs'
   ----------------------------------------------------------------------------------------------------------------------------------------
   μ | {l = v, ..rv}  ⟶  μ', record [l, ..ls from j] cs' | #next(μ')

``mkArgCons``

An argument is passed as it is: a record or a variant by reference.

.. code-block:: text

   v is a value     rv is #r from member j on     μ(#r) = record ls cs
   ----------------------------------------------------------------------------
   μ | (l = v, ..rv)  ⟶  μ, record [l, ..ls from j] [v, ..cs from j] | #next(μ)

``projRead``

A member that is a record or a variant is read as a reference to it: writing through what was read changes the member. A member of a record from a later member on is a member of that record.

.. code-block:: text

   rv is #r from member j on     μ(#r) = record ls cs     l is member k of ls from j     cs(k + j) = v
   ---------------------------------------------------------------------------------------------------
   rv.l  ⟶  v

``projWrite``

Writing a member changes the store, and every reference to the record sees it.

.. code-block:: text

   v is a value     rv is #r from member j on     μ(#r) = record ls cs     l is member k of ls from j     cs(k + j) = d     μ | [d] <- [v]  ⟶  μ' | [c]
   ----------------------------------------------------------------------------------------------------------------------------------------------------
   μ | rv.l <- v  ⟶  μ'[#r.k + j := c] | ()

``mkInj``

A variant value is a new variant, with a copy of its payload.

.. code-block:: text

   v is a value     μ | [_] <- [v]  ⟶  μ' | [v']
   ---------------------------------------------
   μ | |l = v|  ⟶  μ', |l = v'| | #next(μ')

``caseHere``

A payload that is a record or a variant is seen as a reference to it.

.. code-block:: text

   μ(#p) = |l = v|
   -----------------------------------------
   case #p of |l = x| b else x. r  ⟶  b[v/x]

``caseThere``

.. code-block:: text

   μ(#p) = |l' = v|     l' ≠ l
   ------------------------------------------
   case #p of |l = x| b else x. r  ⟶  r[#p/x]

``mkNil``

The empty array is a new array with no cells.

.. code-block:: text

   ---------------------------------
   μ | []  ⟶  μ, array [] | #next(μ)

``mkCons``

Putting an element in front of an array makes a new array, with a copy of the element and of each element the array had. An array's length is a ``long``, so there is no array of 2^63 elements to make: see ``Fault.consFull``.

.. code-block:: text

   v is a value     μ(#l) = array cs     μ | [_, ..unwritten(cs)] <- [v, ..cs]  ⟶  μ' | cs'     List.length cs + 1 < 2 ^ 63
   ------------------------------------------------------------------------------------------------------------------------
   μ | [v, ..#l]  ⟶  μ', array cs' | #next(μ')

``newArray``

A new array of ``n`` elements has ``n`` cells, none of them written.

.. code-block:: text

   0 <= n
   -----------------------------------------------------
   μ | newArray(n)  ⟶  μ, array [n unwritten] | #next(μ)

``cell``

The record of a cell that has been written, to write a member of.

.. code-block:: text

   μ(#l) = array cs     0 <= n     cs(n) = v
   -----------------------------------------
   #l[n]  ⟶  v

``cellNew``

A cell of an array of records that nothing has been written to is memory for a record all the same, and a member of it can be written. The cell is given a new record with none of its members written.

.. code-block:: text

   μ(#l) = array cs     0 <= n     cs(n) is unwritten
   ------------------------------------------------------------------------------
   μ | #l[n]  ⟶  μ, record ls [length(ls) unwritten][#l.n := #next(μ)] | #next(μ)

``read``

Reading a cell that has been written gives what was written. An element that is a record or a variant is read as a reference to it.

.. code-block:: text

   μ(#l) = array cs     0 <= n     cs(n) = v
   -----------------------------------------
   #l[n]  ⟶  v

``length``

.. code-block:: text

   μ(#l) = array cs
   -------------------------
   length(#l)  ⟶  length(cs)

``write``

Writing a cell changes the store, and every reference to the array sees it.

.. code-block:: text

   v is a value     μ(#l) = array cs     0 <= n     cs(n) = d     μ | [d] <- [v]  ⟶  μ' | [c]
   ------------------------------------------------------------------------------------------
   μ | #l[n] <- v  ⟶  μ'[#l.n := c] | ()

``newFarray``

A new fixed-length array of ``n`` elements has ``n`` cells, none of them written.

.. code-block:: text

   ---------------------------------------------------
   μ | newPrim()  ⟶  μ, fixed [n unwritten] | #next(μ)

``newRecord``

A new record has a cell for each member, none of them written.

.. code-block:: text

   ----------------------------------------------------------------
   μ | newPrim()  ⟶  μ, record ls [length(ls) unwritten] | #next(μ)

``fread``

As for an array: an element that is a record, a variant or a fixed-length array is read as a reference to it.

.. code-block:: text

   μ(#l) = fixed cs     0 <= n     cs(n) = v
   -----------------------------------------
   saelem(#l, n)  ⟶  v

``flength``

.. code-block:: text

   μ(#l) = fixed cs
   ---------------------------
   salength(#l)  ⟶  length(cs)

``fwrite``

.. code-block:: text

   v is a value     μ(#l) = fixed cs     0 <= n     cs(n) = d     μ | [d] <- [v]  ⟶  μ' | [c]
   ------------------------------------------------------------------------------------------
   μ | saelem(#l, n) <- v  ⟶  μ'[#l.n := c] | ()

``fcopy``

``saacopy(a, s, n)``, where neither array has fewer than ``n`` elements: the count is compared once, and then each element is read from ``s`` and written to ``a``, as an assignment to an element writes it (a record, a variant or a fixed-length array by value). An element of ``s`` that was never written stops the copy where it is read.

.. code-block:: text

   μ(#l) = fixed ds     μ(#r) = array ss     0 <= n     n <= length(ds)     n <= length(ss)
   ----------------------------------------------------------------------------------------
   saacopy(#l, #r, n)  ⟶  saelem(#l, 0) <- #r[0]; ...; saelem(#l, n - 1) <- #r[n - 1]

``unrollRoll``

.. code-block:: text

   v is a value
   ---------------------
   unroll(roll(v))  ⟶  v

``vliftV``

A variant taken as one of more constructors is the variant it was.

.. code-block:: text

   v is a value
   ------------------------
   variantLiftTail(v)  ⟶  v

``unpackPack``

.. code-block:: text

   v is a value
   ---------------------------------
   unpack x = pack v in b  ⟶  b[v/x]

Evaluation inside a term
------------------------

``newArrayZ``

A new zeroed array of ``n`` elements has ``n`` cells, each the zero of its type.

.. code-block:: text

   0 <= n
   ------------------------------------------------------
   μ | newArrayZ(n)  ⟶  μ, array [n unwritten] | #next(μ)

``cut``

``unsafeSetLength(a, n)`` for an ``n`` that is no more than the array has: the array keeps its first ``n`` cells, and every reference to it sees it that long. For any other ``n`` see ``Fault.cutLength``.

.. code-block:: text

   μ(#l) = array cs     0 <= n     n <= length(cs)
   -------------------------------------------------------------
   μ | unsafeSetLength(#l, n)  ⟶  μ[#l := array cs up to n] | ()

``newFarrayZ``

A new zeroed fixed-length array of ``n`` elements has ``n`` cells, each the zero of its type.

.. code-block:: text

   ----------------------------------------------------
   μ | newPrimZ()  ⟶  μ, fixed [n unwritten] | #next(μ)

``op1``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   -----------------------
   μ | o(a)  ⟶  μ' | o(a')

``op2L``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   -----------------------------
   μ | o(a, b)  ⟶  μ' | o(a', b)

``op2R``

.. code-block:: text

   a is a value     μ | b  ⟶  μ' | b'
   ----------------------------------
   μ | o(a, b)  ⟶  μ' | o(a, b')

``ite``

.. code-block:: text

   μ | c  ⟶  μ' | c'
   ---------------------------------------------------
   μ | if c then t else e  ⟶  μ' | if c' then t else e

``appL``

.. code-block:: text

   μ | f  ⟶  μ' | f'
   -----------------------
   μ | f(a)  ⟶  μ' | f'(a)

``appR``

.. code-block:: text

   f is a value     μ | a  ⟶  μ' | a'
   ----------------------------------
   μ | f(a)  ⟶  μ' | f(a')

``let_``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -------------------------------------------
   μ | let x = e in b  ⟶  μ' | let x = e' in b

``recConsL``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   ---------------------------------------
   μ | {l = e, ..r}  ⟶  μ' | {l = e', ..r}

``recConsR``

.. code-block:: text

   e is a value     μ | r  ⟶  μ' | r'
   ---------------------------------------
   μ | {l = e, ..r}  ⟶  μ' | {l = e, ..r'}

``argConsL``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   ---------------------------------------
   μ | (l = e, ..r)  ⟶  μ' | (l = e', ..r)

``argConsR``

.. code-block:: text

   e is a value     μ | r  ⟶  μ' | r'
   ---------------------------------------
   μ | (l = e, ..r)  ⟶  μ' | (l = e, ..r')

``proj``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   ---------------------
   μ | e.l  ⟶  μ' | e'.l

``rsetE``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -------------------------------
   μ | e.l <- v  ⟶  μ' | e'.l <- v

``rsetV``

.. code-block:: text

   e is a value     μ | v  ⟶  μ' | v'
   ----------------------------------
   μ | e.l <- v  ⟶  μ' | e.l <- v'

``inj``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -----------------------------
   μ | |l = e|  ⟶  μ' | |l = e'|

``vcase``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -------------------------------------------------------------------------
   μ | case e of |l = x| b else x. r  ⟶  μ' | case e' of |l = x| b else x. r

``absurd``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -------------------------------------------------
   μ | case e of nothing  ⟶  μ' | case e' of nothing

``arrConsL``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -------------------------------
   μ | [e, ..a]  ⟶  μ' | [e', ..a]

``arrConsR``

.. code-block:: text

   e is a value     μ | a  ⟶  μ' | a'
   ----------------------------------
   μ | [e, ..a]  ⟶  μ' | [e, ..a']

``aidxL``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   -----------------------
   μ | a[i]  ⟶  μ' | a'[i]

``aidxR``

.. code-block:: text

   a is a value     μ | i  ⟶  μ' | i'
   ----------------------------------
   μ | a[i]  ⟶  μ' | a[i']

``alen``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   ---------------------------------
   μ | length(a)  ⟶  μ' | length(a')

``anew``

.. code-block:: text

   μ | n  ⟶  μ' | n'
   -------------------------------------
   μ | newArray(n)  ⟶  μ' | newArray(n')

``anewz``

.. code-block:: text

   μ | n  ⟶  μ' | n'
   ---------------------------------------
   μ | newArrayZ(n)  ⟶  μ' | newArrayZ(n')

``acellL``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   -----------------------
   μ | a[i]  ⟶  μ' | a'[i]

``acellR``

.. code-block:: text

   a is a value     μ | i  ⟶  μ' | i'
   ----------------------------------
   μ | a[i]  ⟶  μ' | a[i']

``asetA``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   ---------------------------------
   μ | a[i] <- v  ⟶  μ' | a'[i] <- v

``asetI``

.. code-block:: text

   a is a value     μ | i  ⟶  μ' | i'
   ----------------------------------
   μ | a[i] <- v  ⟶  μ' | a[i'] <- v

``asetV``

.. code-block:: text

   a is a value     i is a value     μ | v  ⟶  μ' | v'
   ---------------------------------------------------
   μ | a[i] <- v  ⟶  μ' | a[i] <- v'

``acutA``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   ---------------------------------------------------------
   μ | unsafeSetLength(a, n)  ⟶  μ' | unsafeSetLength(a', n)

``acutN``

.. code-block:: text

   a is a value     μ | n  ⟶  μ' | n'
   ---------------------------------------------------------
   μ | unsafeSetLength(a, n)  ⟶  μ' | unsafeSetLength(a, n')

``fidxL``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   ---------------------------------------
   μ | saelem(a, i)  ⟶  μ' | saelem(a', i)

``fidxR``

.. code-block:: text

   a is a value     μ | i  ⟶  μ' | i'
   ---------------------------------------
   μ | saelem(a, i)  ⟶  μ' | saelem(a, i')

``flen``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   -------------------------------------
   μ | salength(a)  ⟶  μ' | salength(a')

``fsetA``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   -------------------------------------------------
   μ | saelem(a, i) <- v  ⟶  μ' | saelem(a', i) <- v

``fsetI``

.. code-block:: text

   a is a value     μ | i  ⟶  μ' | i'
   -------------------------------------------------
   μ | saelem(a, i) <- v  ⟶  μ' | saelem(a, i') <- v

``fsetV``

.. code-block:: text

   a is a value     i is a value     μ | v  ⟶  μ' | v'
   ---------------------------------------------------
   μ | saelem(a, i) <- v  ⟶  μ' | saelem(a, i) <- v'

``fcopyA``

.. code-block:: text

   μ | a  ⟶  μ' | a'
   -----------------------------------------------
   μ | saacopy(a, s, n)  ⟶  μ' | saacopy(a', s, n)

``fcopyS``

.. code-block:: text

   a is a value     μ | s  ⟶  μ' | s'
   -----------------------------------------------
   μ | saacopy(a, s, n)  ⟶  μ' | saacopy(a, s', n)

``fcopyN``

.. code-block:: text

   a is a value     s is a value     μ | n  ⟶  μ' | n'
   ---------------------------------------------------
   μ | saacopy(a, s, n)  ⟶  μ' | saacopy(a, s, n')

``roll``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -----------------------------
   μ | roll(e)  ⟶  μ' | roll(e')

``unroll``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   ---------------------------------
   μ | unroll(e)  ⟶  μ' | unroll(e')

``vlift``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   ---------------------------------------------------
   μ | variantLiftTail(e)  ⟶  μ' | variantLiftTail(e')

``rtail``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -----------------------------------------
   μ | recordTail(e)  ⟶  μ' | recordTail(e')

``pack``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   ---------------------------
   μ | pack e  ⟶  μ' | pack e'

``unpack``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   -------------------------------------------------
   μ | unpack x = e in b  ⟶  μ' | unpack x = e' in b

Failures the types allow
========================

A term fails when the next thing it would do is one of these.

An index that is outside its array is the first. Hobbes compares the index of
``a[i]`` and of ``a[i] <- v`` with the length of ``a`` and stops the program
with an error. A compiler that was told to leave the comparison out
(``cc::checkArrayBounds``) does not: the index is then *unchecked*, and the
compiled code reads or writes memory that is not the array's. The model has
both kinds of index, with the same typing and evaluation rules.

The length of a fixed-length array, ``[:a|n:]``, is part of its type, and
that is what the index of ``saelem(a, i)`` and of ``saelem(a, i) <- v`` is
compared with, under the same setting.

Hobbes also stops a program that asks for an array of negative length, and
one that uses an operator where it is undefined: the compiled code tests the
divisor and the shift distance first (unless ``cc::checkArithmetic`` told the
compiler to leave the tests out). It does not check for a read of a new
array's element before anything was written to it; what the compiled code
does then is not defined.

``readIndex``

.. code-block:: text

   μ(#l) = array cs     n < 0 or length(cs) <= n
   ---------------------------------------------
   #l[n] is outside the array

``readUnwritten``

.. code-block:: text

   μ(#l) = array cs     0 <= n     cs(n) is unwritten
   --------------------------------------------------
   #l[n] reads what was never written

``writeIndex``

.. code-block:: text

   v is a value     μ(#l) = array cs     n < 0 or length(cs) <= n
   --------------------------------------------------------------
   #l[n] <- v is outside the array

``cutLength``

``unsafeSetLength`` to a negative length, or to more than the array has: nothing is compared, and the array then says it has elements that are not its memory.

.. code-block:: text

   μ(#l) = array cs     n < 0 or length(cs) < n
   --------------------------------------------
   unsafeSetLength(#l, n) fails

``freadIndex``

.. code-block:: text

   μ(#l) = fixed cs     n < 0 or length(cs) <= n
   ---------------------------------------------
   saelem(#l, n) is outside the array

``freadUnwritten``

.. code-block:: text

   μ(#l) = fixed cs     0 <= n     cs(n) is unwritten
   --------------------------------------------------
   saelem(#l, n) reads what was never written

``fwriteIndex``

.. code-block:: text

   v is a value     μ(#l) = fixed cs     n < 0 or length(cs) <= n
   --------------------------------------------------------------
   saelem(#l, n) <- v is outside the array

``fcopyCount``

``saacopy`` of more elements than one of the arrays has, or of a negative number: Hobbes compares the count with both lengths and stops with an error (``failArrayCount``); where nothing is compared the copy reads or writes past the end of an array.

.. code-block:: text

   μ(#l) = fixed ds     μ(#r) = array ss     n < 0 or length(ds) < n or length(ss) < n
   -----------------------------------------------------------------------------------
   saacopy(#l, #r, n) is outside the array

``projUnwritten``

.. code-block:: text

   rv is #r from member j on     μ(#r) = record ls cs     l is member k of ls from j     cs(k + j) is unwritten
   ------------------------------------------------------------------------------------------------------------
   rv.l reads what was never written

``newNegative``

.. code-block:: text

   n < 0
   -------------------------------
   newArray(n) stops with an error

``newNegativeZ``

.. code-block:: text

   n < 0
   --------------------------------
   newArrayZ(n) stops with an error

``cellIndex``

.. code-block:: text

   μ(#l) = array cs     n < 0 or length(cs) <= n
   ---------------------------------------------
   #l[n] is outside the array

``consFull``

An array of 2^63 elements cannot be made: no machine has the memory, and its length would not be a ``long``. So every array has a length that is one.

.. code-block:: text

   v is a value     μ(#l) = array cs     2 ^ 63 <= List.length cs + 1
   ------------------------------------------------------------------
   [v, ..#l] stops with an error

``op2Undefined``

.. code-block:: text

   o(c1, c2) is undefined
   -----------------------------
   o(c1, c2) stops with an error

``op1``

.. code-block:: text

   a fails
   ----------
   o(a) fails

``op2L``

.. code-block:: text

   a fails
   -------------
   o(a, b) fails

``op2R``

.. code-block:: text

   a is a value     b fails
   ------------------------
   o(a, b) fails

``ite``

.. code-block:: text

   c fails
   ------------------------
   if c then t else e fails

``appL``

.. code-block:: text

   f fails
   ----------
   f(a) fails

``appR``

.. code-block:: text

   f is a value     a fails
   ------------------------
   f(a) fails

``let_``

.. code-block:: text

   e fails
   --------------------
   let x = e in b fails

``recConsL``

.. code-block:: text

   e fails
   ------------------
   {l = e, ..r} fails

``recConsR``

.. code-block:: text

   e is a value     r fails
   ------------------------
   {l = e, ..r} fails

``argConsL``

.. code-block:: text

   e fails
   ------------------
   (l = e, ..r) fails

``argConsR``

.. code-block:: text

   e is a value     r fails
   ------------------------
   (l = e, ..r) fails

``proj``

.. code-block:: text

   e fails
   ---------
   e.l fails

``rsetE``

.. code-block:: text

   e fails
   --------------
   e.l <- v fails

``rsetV``

.. code-block:: text

   e is a value     v fails
   ------------------------
   e.l <- v fails

``inj``

.. code-block:: text

   e fails
   -------------
   |l = e| fails

``vcase``

.. code-block:: text

   e fails
   -----------------------------------
   case e of |l = x| b else x. r fails

``absurd``

.. code-block:: text

   e fails
   -----------------------
   case e of nothing fails

``arrConsL``

.. code-block:: text

   e fails
   --------------
   [e, ..a] fails

``arrConsR``

.. code-block:: text

   e is a value     a fails
   ------------------------
   [e, ..a] fails

``aidxL``

.. code-block:: text

   a fails
   ----------
   a[i] fails

``aidxR``

.. code-block:: text

   a is a value     i fails
   ------------------------
   a[i] fails

``alen``

.. code-block:: text

   a fails
   ---------------
   length(a) fails

``anew``

.. code-block:: text

   n fails
   -----------------
   newArray(n) fails

``anewz``

.. code-block:: text

   n fails
   ------------------
   newArrayZ(n) fails

``acellL``

.. code-block:: text

   a fails
   ----------
   a[i] fails

``acellR``

.. code-block:: text

   a is a value     i fails
   ------------------------
   a[i] fails

``asetA``

.. code-block:: text

   a fails
   ---------------
   a[i] <- v fails

``asetI``

.. code-block:: text

   a is a value     i fails
   ------------------------
   a[i] <- v fails

``asetV``

.. code-block:: text

   a is a value     i is a value     v fails
   -----------------------------------------
   a[i] <- v fails

``acutA``

.. code-block:: text

   a fails
   ---------------------------
   unsafeSetLength(a, n) fails

``acutN``

.. code-block:: text

   a is a value     n fails
   ---------------------------
   unsafeSetLength(a, n) fails

``fidxL``

.. code-block:: text

   a fails
   ------------------
   saelem(a, i) fails

``fidxR``

.. code-block:: text

   a is a value     i fails
   ------------------------
   saelem(a, i) fails

``flen``

.. code-block:: text

   a fails
   -----------------
   salength(a) fails

``fsetA``

.. code-block:: text

   a fails
   -----------------------
   saelem(a, i) <- v fails

``fsetI``

.. code-block:: text

   a is a value     i fails
   ------------------------
   saelem(a, i) <- v fails

``fsetV``

.. code-block:: text

   a is a value     i is a value     v fails
   -----------------------------------------
   saelem(a, i) <- v fails

``fcopyA``

.. code-block:: text

   a fails
   ----------------------
   saacopy(a, s, n) fails

``fcopyS``

.. code-block:: text

   a is a value     s fails
   ------------------------
   saacopy(a, s, n) fails

``fcopyN``

.. code-block:: text

   a is a value     s is a value     n fails
   -----------------------------------------
   saacopy(a, s, n) fails

``roll``

.. code-block:: text

   e fails
   -------------
   roll(e) fails

``unroll``

.. code-block:: text

   e fails
   ---------------
   unroll(e) fails

``vlift``

.. code-block:: text

   e fails
   ------------------------
   variantLiftTail(e) fails

``rtail``

.. code-block:: text

   e fails
   -------------------
   recordTail(e) fails

``pack``

.. code-block:: text

   e fails
   ------------
   pack e fails

``unpack``

.. code-block:: text

   e fails
   -----------------------
   unpack x = e in b fails

What is proved
==============

A store *agrees with* ``S`` when it has an object at every address ``S`` gives
a type to, and the object is what the type says: an array whose written cells
hold values of its element type, a record with a member of the right type for
each member of its type, or a variant with a payload of its constructor's
type.

**Progress.** If ``· ⊢ e : T`` and the store agrees with ``S``, then ``e`` is
a value, or takes a step, or fails.

**Preservation.** If ``· ⊢ e : T``, the store agrees with ``S``, and ``e``
takes a step, then the result has type ``T`` and the new store agrees with
``S`` extended by the types of the objects the step made.

**Type safety.** If ``· ⊢ e : T`` and ``e``, starting with an empty store,
evaluates to ``e'`` in any number of steps, then ``e'`` is a value, or takes
another step, or fails.

**No index outside an array.** If every index in ``e`` is checked and ``e``,
starting with an empty store, evaluates to ``e'`` in any number of steps, then
``e'`` is not about to read or write an array at an index the array does not
have: where an index is outside its array, the program stops with an error.
This needs no typing of ``e``.
