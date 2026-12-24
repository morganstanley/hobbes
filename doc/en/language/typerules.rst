.. This page is generated from lean/ by lean/gen-doc.sh. Do not edit it.

Typing Rules
************

This page states the typing rules for the core of the language, and how the
terms of that core evaluate. It is generated from the Lean model in ``lean/``,
where the rules are proved sound: a closed, well-typed term never reaches a
state the rules give no meaning to. The failures the types do not rule out
are listed under "Failures the types allow": they are about arrays, whose
indices are not checked.

The model covers part of the language. Type classes and every other
constraint, type inference, assignment to anything but an array element, and
polymorphic top-level definitions are outside it; ``lean/README.md`` lists what is covered and how the model's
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

Arrays can be written to, so they live in a store, ``μ``, and a term refers
to one by its address, ``#l``. ``μ(#l) = cs`` says that the array at ``#l``
has the cells ``cs``, and ``cs(n) = v`` that cell ``n`` holds ``v``; a cell of
a new array is unwritten until something is assigned to it. A step that reads
or changes the store is written ``μ | e ⟶ μ' | e'``, with the store before and
after; a step written without one leaves the store as it was. ``μ, cs`` is
``μ`` with one more array, whose address is ``#next(μ)``, and
``μ[#l := cs]`` is ``μ`` with the array at ``#l`` replaced. In a typing rule,
``S`` gives the element type of the array at each address; a program as you
write it has no addresses in it.

The model has no variable names: a variable is the number of binders between
it and the one that binds it. The page writes ``x`` for the variable the
nearest binder introduces and ``f`` for the next one out, and ``t`` for the
type variable that ``^t.T`` and ``exists t.T`` bind. ``e[v/x]`` is ``e`` with
``v`` in place of ``x``, and ``T[W/t]`` is ``T`` with ``W`` in place of
``t``.

The model builds records and arrays one member at a time and takes variants
apart one constructor at a time. ``{l = e, ..r}`` is the record ``r`` with
member ``l`` added in front, ``[e, ..a]`` is the array ``a`` with ``e`` added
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

``proj``

.. code-block:: text

   Γ ⊢ e : {R}     (l:A) in R
   --------------------------
   Γ ⊢ e.l : A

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

``aset``

.. code-block:: text

   Γ ⊢ a : [A]     Γ ⊢ i : long     Γ ⊢ v : A
   ------------------------------------------
   Γ ⊢ a[i] <- v : ()

``loc``

The store typing ``S`` gives the element type of the array at each address.

.. code-block:: text

   S(l) = A
   ------------
   Γ ⊢ #l : [A]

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

``recNil``

.. code-block:: text

   -------------
   {} is a value

``recCons``

.. code-block:: text

   e is a value     r is a value
   -----------------------------
   {l = e, ..r} is a value

``inj``

.. code-block:: text

   e is a value
   ------------------
   |l = e| is a value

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

``projHere``

.. code-block:: text

   v is a value     r is a value
   -----------------------------
   {l = v, ..r}.l  ⟶  v

``projThere``

.. code-block:: text

   l ≠ l'     v is a value     r is a value
   ----------------------------------------
   {l' = v, ..r}.l  ⟶  r.l

``caseHere``

.. code-block:: text

   v is a value
   ----------------------------------------------
   case |l = v| of |l = x| b else x. r  ⟶  b[v/x]

``caseThere``

.. code-block:: text

   l' ≠ l     v is a value
   ------------------------------------------------------
   case |l' = v| of |l = x| b else x. r  ⟶  r[|l' = v|/x]

``mkNil``

The empty array is a new array with no cells.

.. code-block:: text

   ---------------------------
   μ | []  ⟶  μ, [] | #next(μ)

``mkCons``

Putting an element in front of an array makes a new array.

.. code-block:: text

   v is a value     μ(#l) = cs
   -----------------------------------------
   μ | [v, ..#l]  ⟶  μ, [v, ..cs] | #next(μ)

``newArray``

A new array of ``n`` elements has ``n`` cells, none of them written.

.. code-block:: text

   0 <= n
   -----------------------------------------------
   μ | newArray(n)  ⟶  μ, [n unwritten] | #next(μ)

``read``

Reading a cell that has been written gives what was written.

.. code-block:: text

   μ(#l) = cs     0 <= n     cs(n) = v
   -----------------------------------
   #l[n]  ⟶  v

``length``

.. code-block:: text

   μ(#l) = cs
   -------------------------
   length(#l)  ⟶  length(cs)

``write``

Writing a cell changes the store, and every reference to the array sees it.

.. code-block:: text

   v is a value     μ(#l) = cs     0 <= n     n < length(cs)
   ---------------------------------------------------------
   μ | #l[n] <- v  ⟶  μ[#l := cs[n := v]] | ()

``unrollRoll``

.. code-block:: text

   v is a value
   ---------------------
   unroll(roll(v))  ⟶  v

``unpackPack``

.. code-block:: text

   v is a value
   ---------------------------------
   unpack x = pack v in b  ⟶  b[v/x]

Evaluation inside a term
------------------------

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

``proj``

.. code-block:: text

   μ | e  ⟶  μ' | e'
   ---------------------
   μ | e.l  ⟶  μ' | e'.l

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

Hobbes also stops a program that asks for an array of negative length. It
does not check for a read of a new array's element before anything was
written to it, or for an operator that is undefined at its arguments; what
the compiled code does then is not defined.

``readIndex``

.. code-block:: text

   μ(#l) = cs     n < 0 or length(cs) <= n
   ---------------------------------------
   #l[n] is outside the array

``readUnwritten``

.. code-block:: text

   μ(#l) = cs     0 <= n     cs(n) is unwritten
   --------------------------------------------
   #l[n] reads what was never written

``writeIndex``

.. code-block:: text

   v is a value     μ(#l) = cs     n < 0 or length(cs) <= n
   --------------------------------------------------------
   #l[n] <- v is outside the array

``newNegative``

.. code-block:: text

   n < 0
   -------------------------------
   newArray(n) stops with an error

``op2Undefined``

.. code-block:: text

   o(c1, c2) is undefined
   ----------------------
   o(c1, c2) is undefined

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

``proj``

.. code-block:: text

   e fails
   ---------
   e.l fails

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

A store *agrees with* ``S`` when it has an array at every address ``S`` gives
a type to, and every cell that has been written holds a value of its array's
element type.

**Progress.** If ``· ⊢ e : T`` and the store agrees with ``S``, then ``e`` is
a value, or takes a step, or fails.

**Preservation.** If ``· ⊢ e : T``, the store agrees with ``S``, and ``e``
takes a step, then the result has type ``T`` and the new store agrees with
``S`` extended by the types of the arrays the step made.

**Type safety.** If ``· ⊢ e : T`` and ``e``, starting with an empty store,
evaluates to ``e'`` in any number of steps, then ``e'`` is a value, or takes
another step, or fails.

**No index outside an array.** If every index in ``e`` is checked and ``e``,
starting with an empty store, evaluates to ``e'`` in any number of steps, then
``e'`` is not about to read or write an array at an index the array does not
have: where an index is outside its array, the program stops with an error.
This needs no typing of ``e``.
