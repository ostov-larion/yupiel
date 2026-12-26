# The Yupiel type system: dependent types, HoTT-style binders, affine/linear usage

Yupiel keeps Maude's order-sorted rewriting kernel, but operator
signatures are read with a richer type discipline. A signature is
checked as a dependent telescope: binders introduce names that later
types in the same signature may refer to, type families are applied
to index arguments, and every argument carries a usage annotation
(unrestricted, affine, or linear). Legacy signatures — plain sorts
and `[kind]` types, including legacy parameterized sorts such as
`Set{X}` — are checked exactly as before.

Plain sorts stay what they always were: primitive atomic (nullary)
types, declared with `sort`. Dependent families — and with them the
HoTT and affine type machinery — are introduced only through
`type` declarations.

The elaborator lives in `src/Mixfix/yupielTypeSystem.{hh,cc}` and is
wired into `SyntacticPreModule` (`process.cc`, `ops.cc`), the grammar
(`src/Mixfix/modules.yy`, `src/Mixfix/lexer.ll`), and the sort/op
storage (`src/Core/sort.hh`, `src/Core/opDeclaration.hh`,
`src/Core/sortTable.hh`). Usages are stored per argument on
`OpDeclaration` (`YupielUsage`: `YUP_UNRESTRICTED`, `YUP_AFFINE`,
`YUP_LINEAR`).

See `examples/dependent-affine.ypl` for a runnable tour, and the
standard library modules `src/Main/vector.ypl`,
`src/Main/unicode-string.ypl`, and `src/Main/matrix.ypl`.

## Type families

```text
type Vec : Type Nat -> Type .
```

declares a dependent family `Vec : Type -> Nat -> Type0`: `Vec{A, n}`
is the type of length-`n` vectors over the element type `A`. A
`sort Nat .` declaration, by contrast, just introduces the primitive
atom `Nat`; there is no `sort Name : ... -> Type` form. Applications
are written as single sort tokens: `Vec{Nat, 0}`, `Vec{Char, n}`,
`Vec{Nat, n+1}`.

A family head gets a carrier `Sort` in the kernel (its signature is
recorded on the sort via `setFamilyInfo`, so importing modules can
check applications too), and each application interns its own
carrier sort (named by the application token, e.g. `Vec{Nat, n}`),
before the sort set is closed. Carriers sit in a lattice: a ground
carrier is a subsort of every schematic carrier covering it —
`Vec{Nat, 0} < Vec{Nat, n}`, `Vec{Nat, 1} < Vec{Nat, n+1}` — while
schematic carriers over different binder names are incomparable.
This is what lets ground terms parse through length-generic
operators, exactly as `NeList{X} < List{X}` does in the prelude.

The built-in HoTT identity family is always available (unless a
module declares its own `Id`):

```text
Id : (A : Type) -> A -> A -> Type
```

written `Id{A,a,b}`. The cubical path family is built in the
same way:

```text
Path : (A : Type) -> A -> A -> Type
```

written `Path{A,a,b}` --- paths in `A` from `a` to `b`. The
endpoints are checked against `A` and compared by conversion
(`Path{Nat, 0, 1}` is `Path{Nat, zero, 1}`). Universes are
`Type`, `Type1`, ... with `Type_n : Type_{n+1}` (no `Type : Type`).

## Operator signatures as telescopes

```text
op cons : (n : Nat) Nat Vec{Nat, n} -> Vec{Nat, n+1} [ctor] .
op sumLin : (n : Nat) !Vec{Nat, n} -> Nat .
```

Each domain entry is a type. A `(x : A)` entry is a binder: it
introduces `x` for the remaining entries and the result. Binders
are type-level only — like the parameters of `LIST{X}` in the
prelude, they contribute no term argument, so `cons` is the
two-argument constructor `cons(5, nil)` at term level. Later
entries may use `x` as an index (`Vec{Nat, x}`) or as a plain type
(`(a : A)` reusing an earlier sort-valued binder `A : Type`).

Checking a signature works left to right in an environment `Γ` of
binders:

* indices of a family application are checked against the family's
  parameter types — a single-word index that names a binder or a
  sort must have exactly the declared parameter head type, and a
  universe-parameter index must name a declared sort, a declared
  family, or a universe binder in scope;
* duplicate binders are rejected;
* the result type is checked in the full environment, which is
  where dependence lives (e.g. `-> Vec{Nat, n+1}`).

Pi and Sigma types may appear as argument types:

```text
op applyMap : (f : Nat) => Nat (n : Nat) Vec{Nat, n} -> Vec{Nat, n} .
op unSigma : (x : Nat) {Vec{Nat, x}} -> Nat .
```

`(x : A) => B` is a Pi type and `(x : A) {B}` a Sigma type; both
introduce `x` in `B` only. They lower to interned carrier sorts
(`Pi_...` / `Sigma_...` mangled names).

A Pi-valued telescope binder is data, not an erased index: in

```text
op transp : (A : (i : Bool) => Type) A{false} -> A{true} .
```

the binder `A` contributes a term argument (lowered to the Pi
carrier of its type), while universe and sort binders
(`(A : Type)`, `(n : Nat)`) stay erased and are solved from the
remaining arguments during elaboration. Writing `A{x}` applies
the binder as a function: the elaborator beta-reduces through
its Pi type, substituting the arguments for the Pi binders in
the codomain, and checks and lowers the reduced type.
`A{false}` and `A{true}` for `A : (i : Bool) => Type` reduce to
`Type`; `A{r}` for `A : (i : Bool) => Vec{B, i}` reduces to
`Vec{B, r}`. Arguments are checked against the successive Pi
domains, and conversion beta-reduces binder-headed applications
on either side before comparing, so a statement whose sides
differ only after beta-reduction is still diagnosed. Applying
a non-Pi binder, or a Pi binder to an argument of the wrong
type or to too many arguments, is an error.

With `Bool` as the interval (its two constructors are the
endpoints), this gives the cubical operations as ordinary
dependent operators --- `comp` (composition along a line of
types, from a tube `(i : Bool) => A{i}` at a point `r`),
`transp` (transport along a line from `false` to `true`),
`Glue` (the glued type along an equivalence, at an endpoint),
and `ua : Equiv{A, B} -> Path{Type, A, B}` --- whose
computational rules are equations of the module,
`transp(constFam, u) = u`, `Glue(B, false, A, e) = A`,
`Glue(B, true, A, e) = B`, `ua(A, A, reflEquiv(A)) = refl`:
the elaborator checks them against the dependent signatures
(including the beta-reduced types), and the rewriting kernel
executes them on the lowered carriers, so univalence computes
(`tests/Misc/cubicalLib`). The same pattern gives `fill`
(computing to the constant tube on a constant line), `comp`
on a constant tube, and path concatenation `trans` with
`trans(refl(X), P) = P` by computation.


## Usage discipline

Every argument may carry a prefix:

* `!A` — linear: the binder/argument is used **exactly once** in
  the rest of the signature (later types and the result);
* `?A` — affine: used **at most once**;
* no prefix — unrestricted (the default; `*A` is also accepted by
  the elaborator).

For binders the uses are the occurrences in later domain types and
in the result type. Wrong use counts are warnings and mark the
module bad, e.g. an affine binder used twice or a linear binder
used zero times.

The per-argument usage is stored on the operator declaration, so
the kernel and meta-level can inspect it
(`OpDeclaration::getArgUsage(i)`).

## Standard library

* `vector.ypl` (`VECTOR`) — the `Vec` family. The constructors
  `nil`/`cons` and the operations `head`, `tail`, `append` and
  `length` are element-generic (`Vec{A, n}`, the element
  argument ranging over the universe `Type0`), so one
  declaration serves every element type; `sum`, `sumLin` and
  the ground constructors `one` and `pair` are the Nat
  instance operations over `Vec{Nat, n}`.
* `unicode-string.ypl` (`UNICODE-STRING`) — a Unicode string
  of length `n` is
  literally `Vec{Char, n}`: `unil`, `ucons`, `uhead`, `utail`,
  `uappend`, `ulength`, and `toString` converting to the
  legacy flat `String` sort.
* `matrix.ypl` (`MATRIX`) — the `Mat{A, r, c}` family with the
  Nat instance, 2x2 constructors `mk22`, `entry`, and
  matrix-times-vector `applyVec` over `Vec{Nat, 2}`, plus
  `trace2` and `det`.

## Legacy compatibility

* Plain and `[kind]` types, and legacy parameterized sorts whose
  head is not a declared dependent family, take the legacy path
  unchanged (same warnings, same sort declaration behaviour,
  including poly arguments not declaring their sorts).
* `subsort A < B` declarations are still inserted into the kernel
  sort lattice (statement parsing and term sort inference need
  them), but the dependent checker does **not** use them as
  subsumption: they are recorded as coercion declarations
  (`YupielTypeSystem::noteCoercion`) for the kernel's carrier
  sorts. In the type discipline there is no subsumption judgment
  between distinct ground applications: types are compared by
  conversion (`convertType`, with `equalType` as the context-free
  entry point) --- congruence on family applications and Pi/Sigma
  types, alpha-equivalence under binders, universe levels, and
  conversion of index terms: the arithmetic fragment normalizes
  (`1+1` and `2`, `zero` and `0`, `n+2` and `n+1+1`, `1+n` and
  `n+1` are convertible), while compound forms outside it
  (`succ n`, applications) keep textual identity. Lowering interns
  carriers by canonical (conversion-normalized) form, binders
  alpha-renamed away, so convertible type expressions share one
  carrier sort. Index arguments are also typed where the family
  decides them: a `Nat` parameter takes a Nat term (a `Bool`
  binder there is an error), a dependent `Id` parameter takes a
  term of the element type, and a universe parameter checks the
  argument's level. (The carrier lattice above is a
  parsing/inference device for schematic indices, in the same
  spirit as `NeList{X} < List{X}`.)

Equations and rules are also elaborated at the term level
(`checkStatementTypes`): for operators declared in the module
with dependent signatures, the type system retains the
signature's type expressions and, as each statement is parsed,
infers the types of both sides --- variables from their `vars`
declarations, applications by unifying argument types against
the signature telescope, which solves the erased binders
(`(n : Nat)`, `(A : Type)`) from the arguments, including
linear index arithmetic (`n+2` against `2` solves `n := 0`) ---
and compares them by conversion. A mismatch is an elaboration
error naming both inferred types. Terms whose operators have
no retained signature (legacy signatures, operators imported
from other modules, polymorphism) make inference give up
silently, and the statement keeps the legacy kernel behaviour.

## Scope and limitations

Checking is at the sort/operator-signature level, inside
`SyntacticPreModule::checkOpTypes`, before `closeSortSet()` so
carrier sorts can be interned. It deliberately does not include:

* the affine/linear usage discipline inside equation/rule
  bodies: statement types are elaborated (above), but binder
  usage counts are still only checked within operator
  signatures;
* retained signatures for imported operators: statement
  elaboration currently covers operators declared in the same
  module; extending it across imports is future work;
* arithmetic beyond the linear fragment: conversion normalizes
  sums of literals and binder variables (`n+1+1` is `n+2`), but
  carriers' inclusion is still decided by fragment shape (`n`,
  `n+1`, `n+m`, ground numerals), and nonlinear or compound
  indices (`n*n`, `succ n`) are opaque;
* ground terms through the `=>` Pi-form of fully generic
  element-type operators: `cons : (x : A) => Vec{A, n} ->
  Vec{A, n + 1}` lowers the bound element to a Pi-sort term
  argument, so nested ground terms do not reduce; write the
  erasure-equivalent `(n : Nat) A Vec{A, n} -> Vec{A, n + 1}`
  instead, whose element argument lowers to the universe sort
  Type0 (special in `leq()` only, with no sort-graph edges) and
  accepts ground terms of any element type;
* term-level introduction/elimination for Pi and Sigma types:
  they currently lower to carrier sorts over which no ground
  terms are constructed;
* `type` family declarations must come before equations in a
  module: after an equation, the surface lexer does not
  recognize the `type` keyword (`sort` declarations are
  unaffected);
* Pi types in `vars` declarations: the `vars` grammar takes a
  single sort token, so values of Pi type are introduced by
  operators instead;
* line identity in statement elaboration: a Pi-valued binder
  is solved wholesale from the type of its argument, so
  `A{false}` beta-reduces through the solved Pi type, but the
  argument term itself (the particular line) is not
  substituted into dependent positions; equations such as
  `transp(constFam, u) = u` are therefore kernel equations
  whose elaboration gives up silently (legacy behaviour),
  while their signatures are fully checked;
* schematic carrier matching: a subterm whose sort is a
  schematic carrier (say `Equiv{A, A}`) matches a variable of
  a more general schematic carrier (`Equiv{A, B}`) only when
  a ground carrier (say `Equiv{Nat, Nat}`) connects the two
  in the sort lattice, since the inserted edges are
  ground-below-schematic. Ground bridging operators are the
  idiomatic workaround (see `cubicalLib`).

## Grammar note

`depType` in `modules.yy` has one deliberate shift/reduce conflict
(declared with `%expect 1` in `top.yy`): after a binder
`(x : A)`, a following `=>` begins the Pi continuation. The parser
resolves the conflict by shifting, which is the intended parse;
the alternative (reducing the binder and reading `=>` as the next
sort name) is only possible because legacy `sortToken` admits
`KW_ARROW2` as a pathological sort name.
