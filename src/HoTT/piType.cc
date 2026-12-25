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
//	Implementation for dependent function types (Π-types)
//

#include "macros.hh"
#include "vector.hh"
#include "piType.hh"

PiType::PiType(int id, HoTTType* domain, HoTTType* codomain)
  : HoTTType(id, PI_TYPE)
{
  domainType = domain;
  codomainType = codomain;
  dependent = true;  // Default: assume dependent
  setUniverseLevel(computeUniverseLevel());
  markTypeFormed();
}

PiType::PiType(int id, HoTTType* domain, HoTTType* codomain, bool dep)
  : HoTTType(id, dep ? PI_TYPE : FUNCTION_TYPE)
{
  domainType = domain;
  codomainType = codomain;
  dependent = dep;
  setUniverseLevel(computeUniverseLevel());
  markTypeFormed();
}

int
PiType::computeUniverseLevel() const
{
  //
  //	Universe level rule for Π-types:
  //	If A : Type_i and B(x) : Type_j for x : A,
  //	then Π(x:A).B(x) : Type_max(i,j)
  //
  if (domainType == nullptr || codomainType == nullptr)
    return 0;
  
  int domLevel = domainType->getUniverseLevel();
  int codLevel = codomainType->getUniverseLevel();
  
  return (domLevel > codLevel) ? domLevel : codLevel;
}

bool
PiType::isWellFormed() const
{
  //
  //	A Π-type is well-formed if:
  //	1. The domain is well-formed
  //	2. The codomain is well-formed (when considered in context x:A)
  //
  if (domainType == nullptr || codomainType == nullptr)
    return false;
  
  return domainType->isWellFormed() && codomainType->isWellFormed();
}

bool
PiType::isConvertibleTo(const HoTTType* other) const
{
  if (this == other)
    return true;
  
  //
  //	Two Π-types are convertible if their domains and codomains are
  //	(convertible under the same variable binding)
  //
  const PiType* otherPi = dynamic_cast<const PiType*>(other);
  if (otherPi == nullptr)
    {
      // Fall back to base convertibility
      return HoTTType::isConvertibleTo(other);
    }
  
  // Domains must be convertible
  if (!domainType->isConvertibleTo(otherPi->domainType))
    return false;
  
  // Codomains must be convertible (in context x:domain)
  return codomainType->isConvertibleTo(otherPi->codomainType);
}

HoTTType*
PiType::applyType(HoTTType* /* argType */) const
{
  //
  //	When applying f : Π(x:A).B(x) to argument a : A,
  //	the result type is B(a)
  //
  //	For non-dependent functions A → B, the result is always B
  //
  if (!dependent)
    return codomainType;
  
  //
  //	For dependent functions, we need to substitute the argument
  //	type into the codomain. This requires a proper substitution
  //	mechanism at the term level. Here we return the codomain
  //	as an approximation.
  //
  //	TODO: Implement proper substitution for dependent application
  //
  return codomainType;
}

#ifdef DUMP
void
PiType::dump(ostream& s)
{
  if (dependent)
    {
      s << "Pi(";
      if (domainType)
	s << domainType;
      s << ").";
      if (codomainType)
	s << codomainType;
    }
  else
    {
      if (domainType)
	s << domainType;
      s << " -> ";
      if (codomainType)
	s << codomainType;
    }
  s << "\t(universe level = " << getUniverseLevel() << ")" << endl;
}
#endif
