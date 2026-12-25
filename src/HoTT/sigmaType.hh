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
//	Dependent pair type: Σ(x:A).B(x)
//
#ifndef _sigmaType_hh_
#define _sigmaType_hh_
#include "hottType.hh"

class SigmaType : public HoTTType
{
  NO_COPYING(SigmaType);

public:
  //
  //	Constructor for dependent pair type Σ(x:first).second(x)
  //
  SigmaType(int id, HoTTType* firstType, HoTTType* secondType);

  //
  //	For non-dependent pair type A × B (second component doesn't depend on first)
  //
  SigmaType(int id, HoTTType* firstType, HoTTType* secondType, bool dependent);

  HoTTType* getFirstType() const;
  HoTTType* getSecondType() const;
  bool isDependent() const;

  //
  //	Type formation rules for Σ-types:
  //	If A : Type_i and B(x) : Type_j for x : A,
  //	then Σ(x:A).B(x) : Type_max(i,j)
  //
  int computeUniverseLevel() const;
  bool isWellFormed() const override;

  //
  //	Two Σ-types are convertible if their first and second components are
  //	(convertible)
  //
  bool isConvertibleTo(const HoTTType* other) const override;

  //
  //	Pair introduction: given a : A and b : B(a),
  //	(a, b) : Σ(x:A).B(x)
  //
  //	Projection: given p : Σ(x:A).B(x),
  //	fst(p) : A and snd(p) : B(fst(p))
  //
  HoTTType* getFirstProjectionType() const;
  HoTTType* getSecondProjectionType() const;

#ifdef DUMP
  void dump(ostream& s) override;
#endif

private:
  HoTTType* firstComponentType;
  HoTTType* secondComponentType;
  bool dependent;
};

inline HoTTType*
SigmaType::getFirstType() const
{
  return firstComponentType;
}

inline HoTTType*
SigmaType::getSecondType() const
{
  return secondComponentType;
}

inline bool
SigmaType::isDependent() const
{
  return dependent;
}

inline HoTTType*
SigmaType::getFirstProjectionType() const
{
  return firstComponentType;
}

#endif
