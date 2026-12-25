# The Yupiel type system: dependent sorts, HoTT-style binders, affine/linear usage

Yupiel keeps Maude's order-sorted rewriting kernel, but operator
signatures are read with a richer type discipline. A signature is
checked as a dependent telescope: binders introduce names that later
types in the same signature may refer to, sort families are applied
to index terms, and every argument carries a usage annotation
(unrestricted, affine, or linear). Legacy signatures — plain sorts
and `[kind]` types, including legacy parameterized sorts such as
`Set{X}` — are checked exactly as before.

The elaborator lives in `src/Mixfix/yupielTypeSystem.{hh,cc}` and is
wired into `SyntacticPreModule` (`process.cc`, `ops.cc`), the grammar
(`src/Mixfix/modules.yy`), and the sort/op storage
(`src/Core/sort.hh`, `src/Core/opDeclaration.hh`,
`src/Core/sortTable.hh`). Usages are stored per argument on
`OpDeclaration` (`YupielUsage`: `YUP_UNRESTRICTED`, `YUP_AFFINE`,
`YUP_LINEAR`).

See `examples/dependent-affine.ypl` for a runnable tour.

## Sort families

```text
sort Vec : Nat -> Type .
```

declares a dependent family `Vec : Nat -> Type0`. Plain
`sort Nat .` declares a nullary family. Applications are written as
single sort tokens: `Vec{zero}`, `Vec{n}`, `Vec{succ}`.

A family head gets a carrier `Sort` in the kernel (its signature is
recorded on the sort via `setFamilyInfo`), and each application
interns its own carrier sort (named by the application token, e.g.
`Vec{n}`), before the sort set is closed. Equality of applications
is syntactic: `Vec{n}` is never a subtype of `Vec{succ}` — there is
no subsumption between distinct carrier sorts.

The built-in HoTT identity family is always available (unless a
module declares its own `Id`):

```text
Id : (A : Type) -> A -> A -> Type
```

written `Id{A,a,b}`.

Universes are `Type`, `Type1`, ... with `Type_n : Type_{n+1}`
(no `Type : Type`).

## Operator signatures as telescopes

```text
op cons : (n : Nat) Vec{n} -> Vec{succ} .
op sumVec : (n : Nat) !Vec{n} -> Nat .
```

Each domain entry is a type. A `(x : A)` entry is a binder: it
introduces `x` for the remaining entries and the result, and it is
also an explicit argument of the operator. Later entries may use
`x` as an index (`Vec{x}`) or as a plain type (`(a : A)` reusing an
earlier sort-valued binder `A : Type`).

Checking a signature works left to right in an environment `Γ` of
binders:

* indices of a family application are checked against the family's
  parameter types — a single-word index that names a binder or a
  sort must have exactly the declared parameter head type;
* duplicate binders are rejected;
* the result type is checked in the full environment, which is
  where dependence lives (e.g. `-> Vec{n}`).

Pi and Sigma types may appear as argument types:

```text
op applyMap : (f : Nat) => Nat (n : Nat) Vec{n} -> Vec{n} .
op unSigma : (x : Nat) {Vec{x}} -> Nat .
```

`(x : A) => B` is a Pi type and `(x : A) {B}` a Sigma type; both
introduce `x` in `B` only. They lower to interned carrier sorts
(`Pi_...` / `Sigma_...` mangled names).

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
  sorts. In the type discipline there is no subsumption judgment:
  `equalType` is equality of family applications.

## Scope and limitations

Checking is at the sort/operator-signature level, inside
`SyntacticPreModule::checkOpTypes`, before `closeSortSet()` so
carrier sorts can be interned. It deliberately does not include:

* usage checking inside equation/rule bodies (statement-level
  discipline is future work);
* typing of compound index terms (an application index is a
  single sort token; compound indices are carried unchecked);
* dependent unification of carrier sorts at term level: carriers
  are compared as the literal sorts the signature mentions.

## Grammar note

`depType` in `modules.yy` has one deliberate shift/reduce conflict
(declared with `%expect 1` in `top.yy`): after a binder
`(x : A)`, a following `=>` begins the Pi continuation. The parser
resolves the conflict by shifting, which is the intended parse;
the alternative (reducing the binder and reading `=>` as the next
sort name) is only possible because legacy `sortToken` admits
`KW_ARROW2` as a pathological sort name.
