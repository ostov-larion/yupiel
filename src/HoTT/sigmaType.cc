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
//	Implementation for dependent pair types (Σ-types)
//

#include "macros.hh"
#include "vector.hh"
#include "sigmaType.hh"

SigmaType::SigmaType(int id, HoTTType* firstType, HoTTType* secondType)
  : HoTTType(id, SIGMA_TYPE)
{
  firstComponentType = firstType;
  secondComponentType = secondType;
  dependent = true;  // Default: assume dependent
  setUniverseLevel(computeUniverseLevel());
  markTypeFormed();
}

SigmaType::SigmaType(int id, HoTTType* firstType, HoTTType* secondType, bool dep)
  : HoTTType(id, dep ? SIGMA_TYPE : PRODUCT_TYPE)
{
  firstComponentType = firstType;
  secondComponentType = secondType;
  dependent = dep;
  setUniverseLevel(computeUniverseLevel());
  markTypeFormed();
}

int
SigmaType::computeUniverseLevel() const
{
  //
  //	Universe level rule for Σ-types:
  //	If A : Type_i and B(x) : Type_j for x : A,
  //	then Σ(x:A).B(x) : Type_max(i,j)
  //
  if (firstComponentType == nullptr || secondComponentType == nullptr)
    return 0;
  
  int firstLevel = firstComponentType->getUniverseLevel();
  int secondLevel = secondComponentType->getUniverseLevel();
  
  return (firstLevel > secondLevel) ? firstLevel : secondLevel;
}

bool
SigmaType::isWellFormed() const
{
  //
  //	A Σ-type is well-formed if:
  //	1. The first component type is well-formed
  //	2. The second component type is well-formed (when considered in context x:first)
  //
  if (firstComponentType == nullptr || secondComponentType == nullptr)
    return false;
  
  return firstComponentType->isWellFormed() && secondComponentType->isWellFormed();
}

bool
SigmaType::isConvertibleTo(const HoTTType* other) const
{
  if (this == other)
    return true;
  
  //
  //	Two Σ-types are convertible if their first and second components are
  //	(convertible under the same variable binding)
  //
  const SigmaType* otherSigma = dynamic_cast<const SigmaType*>(other);
  if (otherSigma == nullptr)
    {
      // Fall back to base convertibility
      return HoTTType::isConvertibleTo(other);
    }
  
  // First components must be convertible
  if (!firstComponentType->isConvertibleTo(otherSigma->firstComponentType))
    return false;
  
  // Second components must be convertible (in context x:first)
  return secondComponentType->isConvertibleTo(otherSigma->secondComponentType);
}

HoTTType*
SigmaType::getSecondProjectionType() const
{
  //
  //	For p : Σ(x:A).B(x), the second projection snd(p) has type B(fst(p))
  //
  //	For non-dependent pairs A × B, the second projection always has type B
  //
  if (!dependent)
    return secondComponentType;
  
  //
  //	For dependent pairs, we need to substitute the first projection
  //	into the second component type. This requires a proper substitution
  //	mechanism at the term level. Here we return the second component
  //	as an approximation.
  //
  //	TODO: Implement proper substitution for dependent projection
  //
  return secondComponentType;
}

#ifdef DUMP
void
SigmaType::dump(ostream& s)
{
  if (dependent)
    {
      s << "Sigma(";
      if (firstComponentType)
	s << firstComponentType;
      s << ").";
      if (secondComponentType)
	s << secondComponentType;
    }
  else
    {
      if (firstComponentType)
	s << firstComponentType;
      s << " x ";
      if (secondComponentType)
	s << secondComponentType;
    }
  s << "\t(universe level = " << getUniverseLevel() << ")" << endl;
}
#endif
