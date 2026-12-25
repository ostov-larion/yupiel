This project contains the Yupiel interpreter source tree.

## Yupiel Overview

Yupiel is a high-performance reflective language and system supporting both
equational and rewriting logic specification and programming for a wide range
of applications. Yupiel has been influenced in important ways by the OBJ3
language, which can be regarded as an equational logic sublanguage. Besides
supporting equational specification and programming, Yupiel also supports
rewriting logic computation: specifications are executed by equational term
rewriting, exactly as in the language this project derives from.

Rewriting logic is a logic of concurrent change that can naturally deal with
state and with concurrent computations. It has good properties as a general
semantic framework for giving executable semantics to a wide range of
languages and models of concurrency. In particular, it supports very well
concurrent object-oriented computation. The same reasons making rewriting
logic a good semantic framework make it also a good logical framework, that
is, a metalogic in which many other logics can be naturally represented and
executed.

Yupiel supports in a systematic and efficient way logical reflection. This
makes Yupiel remarkably extensible and powerful, supports an extensible
algebra of module composition operations, and allows many advanced
metaprogramming and metalanguage applications.

## Type system: dependent (HoTT) + affine types for `sort` and `op`

Yupiel replaces the order-sorted type system with a dependent type system
in the style of homotopy type theory (identity types, Pi/Sigma types,
cumulatively stratified universes `Type`, `Type1`, ...) combined with
affine/linear usage tracking on operator arguments. The replacement is
scoped to the `sort` and `op` declarations:

* `sort` still declares just primitive atomic sorts; dependent families
  are declared with `type` (`type Vec : Type Nat -> Type .`).
* `op` signatures may use dependent family applications (`Vec{Nat, n}`),
  telescope binders (`(n : Nat) Nat Vec{Nat, n} -> Vec{Nat, n+1}`), Pi/Sigma
  types, identity types (`Id{Nat, a, b}`), and per-argument usage annotations
  (`!` linear = exactly once, `?` affine = at most once, `*` unrestricted).
  The standard library ships `VECTOR`, `UNICODE-STRING` (a string of length
  `n` is `Vec{Char, n}`), and `MATRIX` modules built on these types.

Equational rewriting semantics is unchanged: dependent/affine checking
happens while `sort`/`op` declarations are elaborated, before any equation
or rule is inserted. See [TYPESYSTEM.md](TYPESYSTEM.md) for the full design,
syntax, legacy compatibility, and limitations. A runnable example is
in [examples/dependent-affine.ypl](examples/dependent-affine.ypl).

Source files use the `.ypl` extension (formerly `.maude`), and the
interpreter binary is called `yupiel`.

## Building

Instructions on how to build Yupiel from source can be found in the
[INSTALL](INSTALL) file.

## Copyright

Copyright 1997-2026 SRI International, Menlo Park, CA 94025, USA.

The Yupiel interpreter is free software. See the file [COPYING](COPYING) for
copying permission.
