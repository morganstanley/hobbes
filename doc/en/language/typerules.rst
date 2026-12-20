.. This page is generated from lean/ by lean/gen-doc.sh. Do not edit it.

Typing Rules
************

This page states the typing rules for the core of the language, and how the
terms of that core evaluate. It is generated from the Lean model in ``lean/``,
where the rules are proved sound: a closed, well-typed term never reaches a
state the rules give no meaning to. The one failure the types do not rule out
is reading an array out of bounds, because array indices are not checked.

The model covers part of the language. Type classes and every other
constraint, type inference, assignment, and polymorphic top-level definitions
are outside it; ``lean/README.md`` lists what is covered and how the model's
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
``char``, ``byte``, ``short``, ``int``, ``long``, ``float`` and ``double``
(division at ``float`` and ``double`` only), negation, ``not``, and the
conversions between primitive types. ``o : p -> r`` gives an operator's
argument and result types, and ``o(c) = c'`` what it computes.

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

``arrNil``

.. code-block:: text

   -------------
   [] is a value

``arrCons``

.. code-block:: text

   e is a value     a is a value
   -----------------------------
   [e, ..a] is a value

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

``idxHere``

.. code-block:: text

   n = 0     v is a value     a is a value
   ---------------------------------------
   [v, ..a][n]  ⟶  v

``idxThere``

.. code-block:: text

   0 < n     v is a value     a is a value
   ---------------------------------------
   [v, ..a][n]  ⟶  a[n - 1]

``lenNil``

.. code-block:: text

   ----------------
   length([])  ⟶  0

``lenCons``

An array is one longer than the array after its first element.

.. code-block:: text

   v is a value     a is a value
   ----------------------------------
   length([v, ..a])  ⟶  1 + length(a)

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

   a  ⟶  a'
   --------------
   o(a)  ⟶  o(a')

``op2L``

.. code-block:: text

   a  ⟶  a'
   --------------------
   o(a, b)  ⟶  o(a', b)

``op2R``

.. code-block:: text

   a is a value     b  ⟶  b'
   -------------------------
   o(a, b)  ⟶  o(a, b')

``ite``

.. code-block:: text

   c  ⟶  c'
   ------------------------------------------
   if c then t else e  ⟶  if c' then t else e

``appL``

.. code-block:: text

   f  ⟶  f'
   --------------
   f(a)  ⟶  f'(a)

``appR``

.. code-block:: text

   f is a value     a  ⟶  a'
   -------------------------
   f(a)  ⟶  f(a')

``let_``

.. code-block:: text

   e  ⟶  e'
   ----------------------------------
   let x = e in b  ⟶  let x = e' in b

``recConsL``

.. code-block:: text

   e  ⟶  e'
   ------------------------------
   {l = e, ..r}  ⟶  {l = e', ..r}

``recConsR``

.. code-block:: text

   e is a value     r  ⟶  r'
   ------------------------------
   {l = e, ..r}  ⟶  {l = e, ..r'}

``proj``

.. code-block:: text

   e  ⟶  e'
   ------------
   e.l  ⟶  e'.l

``inj``

.. code-block:: text

   e  ⟶  e'
   --------------------
   |l = e|  ⟶  |l = e'|

``vcase``

.. code-block:: text

   e  ⟶  e'
   ----------------------------------------------------------------
   case e of |l = x| b else x. r  ⟶  case e' of |l = x| b else x. r

``absurd``

.. code-block:: text

   e  ⟶  e'
   ----------------------------------------
   case e of nothing  ⟶  case e' of nothing

``arrConsL``

.. code-block:: text

   e  ⟶  e'
   ----------------------
   [e, ..a]  ⟶  [e', ..a]

``arrConsR``

.. code-block:: text

   e is a value     a  ⟶  a'
   -------------------------
   [e, ..a]  ⟶  [e, ..a']

``aidxL``

.. code-block:: text

   a  ⟶  a'
   --------------
   a[i]  ⟶  a'[i]

``aidxR``

.. code-block:: text

   a is a value     i  ⟶  i'
   -------------------------
   a[i]  ⟶  a[i']

``alen``

.. code-block:: text

   a  ⟶  a'
   ------------------------
   length(a)  ⟶  length(a')

``roll``

.. code-block:: text

   e  ⟶  e'
   --------------------
   roll(e)  ⟶  roll(e')

``unroll``

.. code-block:: text

   e  ⟶  e'
   ------------------------
   unroll(e)  ⟶  unroll(e')

``pack``

.. code-block:: text

   e  ⟶  e'
   ------------------
   pack e  ⟶  pack e'

``unpack``

.. code-block:: text

   e  ⟶  e'
   ----------------------------------------
   unpack x = e in b  ⟶  unpack x = e' in b

Out-of-bounds reads
===================

A term is out of bounds when the next thing it would do is read an array at
an index the array does not have.

``nil``

.. code-block:: text

   ----------------------
   [][n] is out of bounds

``neg``

.. code-block:: text

   n < 0     v is a value     a is a value
   ---------------------------------------
   [v, ..a][n] is out of bounds

``op1``

.. code-block:: text

   a is out of bounds
   ---------------------
   o(a) is out of bounds

``op2L``

.. code-block:: text

   a is out of bounds
   ------------------------
   o(a, b) is out of bounds

``op2R``

.. code-block:: text

   a is a value     b is out of bounds
   -----------------------------------
   o(a, b) is out of bounds

``ite``

.. code-block:: text

   c is out of bounds
   -----------------------------------
   if c then t else e is out of bounds

``appL``

.. code-block:: text

   f is out of bounds
   ---------------------
   f(a) is out of bounds

``appR``

.. code-block:: text

   f is a value     a is out of bounds
   -----------------------------------
   f(a) is out of bounds

``let_``

.. code-block:: text

   e is out of bounds
   -------------------------------
   let x = e in b is out of bounds

``recConsL``

.. code-block:: text

   e is out of bounds
   -----------------------------
   {l = e, ..r} is out of bounds

``recConsR``

.. code-block:: text

   e is a value     r is out of bounds
   -----------------------------------
   {l = e, ..r} is out of bounds

``proj``

.. code-block:: text

   e is out of bounds
   --------------------
   e.l is out of bounds

``inj``

.. code-block:: text

   e is out of bounds
   ------------------------
   |l = e| is out of bounds

``vcase``

.. code-block:: text

   e is out of bounds
   ----------------------------------------------
   case e of |l = x| b else x. r is out of bounds

``absurd``

.. code-block:: text

   e is out of bounds
   ----------------------------------
   case e of nothing is out of bounds

``arrConsL``

.. code-block:: text

   e is out of bounds
   -------------------------
   [e, ..a] is out of bounds

``arrConsR``

.. code-block:: text

   e is a value     a is out of bounds
   -----------------------------------
   [e, ..a] is out of bounds

``aidxL``

.. code-block:: text

   a is out of bounds
   ---------------------
   a[i] is out of bounds

``aidxR``

.. code-block:: text

   a is a value     i is out of bounds
   -----------------------------------
   a[i] is out of bounds

``alen``

.. code-block:: text

   a is out of bounds
   --------------------------
   length(a) is out of bounds

``roll``

.. code-block:: text

   e is out of bounds
   ------------------------
   roll(e) is out of bounds

``unroll``

.. code-block:: text

   e is out of bounds
   --------------------------
   unroll(e) is out of bounds

``pack``

.. code-block:: text

   e is out of bounds
   -----------------------
   pack e is out of bounds

``unpack``

.. code-block:: text

   e is out of bounds
   ----------------------------------
   unpack x = e in b is out of bounds

What is proved
==============

**Progress.** If ``· ⊢ e : T`` then ``e`` is a value, or ``e ⟶ e'`` for some
``e'``, or ``e`` is out of bounds.

**Preservation.** If ``Γ ⊢ e : T`` and ``e ⟶ e'`` then ``Γ ⊢ e' : T``.

**Type safety.** If ``· ⊢ e : T`` and ``e`` evaluates to ``e'`` in any number
of steps, then ``e'`` is a value, or takes another step, or is out of bounds.
