This project contains the Yupiel interpreter source tree.

## About Yupiel

Yupiel is a fork of the Maude 3.5 interpreter (SRI International). It keeps Maude's
equational rewriting semantics (`eq`, `ceq`, `rl`, `crl`, equational matching and
rewriting) and replaces its order-sorted type system with a dependent type system
in the style of Homotopy Type Theory (dependent function types, identity types, universes,
univalence and higher inductive types). Source files use the `.ypl` extension.

**Status:** the type-system replacement is in progress. The sort/operator
declaration syntax and the type checker are not finished, so this tree does not yet
implement the new type system.

## Origin

Yupiel is derived from Maude. The original Maude sources are copyright SRI International
and are distributed under the GNU General Public License (see [COPYING](COPYING)).
Maude's own documentation, releases and bug reports are at the upstream project:

* releases: https://github.com/maude-lang/Maude/releases
* manual (PDF): https://maude.cs.illinois.edu/manual.pdf
* manual (HTML): https://maude.lcc.uma.es/maude-manual/
* Maude web site: https://maude.cs.illinois.edu

Build instructions are in the [INSTALL](INSTALL) file.

## Copyright

Copyright 1997-2026 SRI International, Menlo Park, CA 94025, USA.

The Yupiel interpreter is free software. See the file [COPYING](COPYING) for copying permission.
