/*

    This file is part of the Maude 3 interpreter.

    Copyright 1997-2026 SRI International, Menlo Park, CA 94025, USA.

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program; if not, write to the Free Software
    Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA 02111-1307, USA.

*/

//
//	Identity type: Id_A(a, b) - the type of paths from a to b in A
//
//	In HoTT, identity types are interpreted as path spaces in topology.
//	The key features:
//	- refl : Id_A(a, a) - reflexivity (constant path)
//	- sym : Id_A(a, b) -> Id_A(b, a) - path reversal
//	- trans : Id_A(a, b) -> Id_A(b, c) -> Id_A(a, c) - path concatenation
//	- transport : Id_A(a, b) -> P(a) -> P(b) - transport along paths
//	- ap : (f : A -> B) -> Id_A(a, b) -> Id_B(f(a), f(b)) - map paths
//
#ifndef _idType_hh_
#define _idType_hh_
#include "hottType.hh"

class IdType : public HoTTType
{
  NO_COPYING(IdType);

public:
  //
  //	Constructor for identity type Id_A(a, b)
  //	baseType is A, leftEndpoint is a, rightEndpoint is b
  //
  IdType(int id, HoTTType* baseType, int leftEndpoint, int rightEndpoint);

  HoTTType* getBaseType() const;
  int getLeftEndpoint() const;
  int getRightEndpoint() const;

  //
  //	Type formation: if A : Type_i and a, b : A,
  //	then Id_A(a, b) : Type_i
  //
  int computeUniverseLevel() const;
  bool isWellFormed() const override;

  //
  //	Reflexivity: refl_a : Id_A(a, a)
  //	An identity type Id_A(a, b) is inhabited only if a and b are
  //	definitionally equal (in the intensional interpretation)
  //
  bool isReflexive() const;

  //
  //	Path operations
  //
  bool hasReflexivity() const;
  bool hasSymmetry() const;
  bool hasTransitivity() const;

  //
  //	Univalence: for equivalence e : A ≃ B,
  //	ua(e) : Id_{Type}(A, B)
  //	This is the univalence axiom
  //
  static bool supportsUnivalence();

  //
  //	Two identity types are convertible if their base types and
  //	endpoints are convertible
  //
  bool isConvertibleTo(const HoTTType* other) const override;

  //
  //	Transport: given P : A -> Type and p : Id_A(a, b),
  //	transport^P(p) : P(a) -> P(b)
  //
  //	This implements path induction (J-rule)
  //
  HoTTType* computeTransportResult(HoTTType* familyType, int sourcePoint) const;

#ifdef DUMP
  void dump(ostream& s) override;
#endif

private:
  HoTTType* baseType_;      // The type A in Id_A(a, b)
  int leftEndpoint_;        // Variable index for a
  int rightEndpoint_;       // Variable index for b
};

inline HoTTType*
IdType::getBaseType() const
{
  return baseType_;
}

inline int
IdType::getLeftEndpoint() const
{
  return leftEndpoint_;
}

inline int
IdType::getRightEndpoint() const
{
  return rightEndpoint_;
}

inline bool
IdType::isReflexive() const
{
  return leftEndpoint_ == rightEndpoint_;
}

inline bool
IdType::hasReflexivity() const
{
  return true;  // All identity types support reflexivity
}

inline bool
IdType::hasSymmetry() const
{
  return true;  // All identity types support symmetry
}

inline bool
IdType::hasTransitivity() const
{
  return true;  // All identity types support transitivity
}

inline bool
IdType::supportsUnivalence()
{
  return true;  // HoTT supports univalence
}

#endif
