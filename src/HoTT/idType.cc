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
//	Implementation for identity types (path types)
//

#include "macros.hh"
#include "vector.hh"
#include "idType.hh"

IdType::IdType(int id, HoTTType* baseType, int leftEndpoint, int rightEndpoint)
  : HoTTType(id, ID_TYPE)
{
  baseType_ = baseType;
  leftEndpoint_ = leftEndpoint;
  rightEndpoint_ = rightEndpoint;
  setUniverseLevel(computeUniverseLevel());
  markTypeFormed();
}

int
IdType::computeUniverseLevel() const
{
  //
  //	Universe level rule for identity types:
  //	If A : Type_i and a, b : A,
  //	then Id_A(a, b) : Type_i
  //
  if (baseType_ == nullptr)
    return 0;
  
  return baseType_->getUniverseLevel();
}

bool
IdType::isWellFormed() const
{
  //
  //	An identity type Id_A(a, b) is well-formed if:
  //	1. The base type A is well-formed
  //	2. Both endpoints are valid variable indices
  //
  if (baseType_ == nullptr)
    return false;
  
  if (leftEndpoint_ < 0 || rightEndpoint_ < 0)
    return false;
  
  return baseType_->isWellFormed();
}

bool
IdType::isConvertibleTo(const HoTTType* other) const
{
  if (this == other)
    return true;
  
  //
  //	Two identity types are convertible if their base types and
  //	endpoints are convertible
  //
  const IdType* otherId = dynamic_cast<const IdType*>(other);
  if (otherId == nullptr)
    {
      // Fall back to base convertibility
      return HoTTType::isConvertibleTo(other);
    }
  
  // Base types must be convertible
  if (!baseType_->isConvertibleTo(otherId->baseType_))
    return false;
  
  // Endpoints must match
  return (leftEndpoint_ == otherId->leftEndpoint_) &&
         (rightEndpoint_ == otherId->rightEndpoint_);
}

HoTTType*
IdType::computeTransportResult(HoTTType* familyType, int sourcePoint) const
{
  //
  //	Transport: given P : A -> Type and p : Id_A(a, b),
  //	transport^P(p) : P(a) -> P(b)
  //
  //	This implements the J-rule (path induction):
  //	J : (P : Π(x:A).Id_A(a,x) -> Type) ->
  //	    (Π(x:A).Π(p:Id_A(a,x)).P(x,p)) ->
  //	    Π(x:A).Π(p:Id_A(a,x)).P(x,p)
  //
  //	For the transport operation specifically:
  //	given p : Id_A(a, b) and u : P(a),
  //	transport^P(p, u) : P(b)
  //
  //	The result type is P(b), i.e., the family evaluated at the
  //	right endpoint
  //
  
  //
  //	TODO: Implement proper dependent transport with substitution
  //	For now, return the family type as an approximation
  //
  return familyType;
}

#ifdef DUMP
void
IdType::dump(ostream& s)
{
  s << "Id(";
  if (baseType_)
    s << baseType_;
  s << ", " << leftEndpoint_ << ", " << rightEndpoint_ << ")";
  s << "\t(universe level = " << getUniverseLevel() << ")" << endl;
  
  if (isReflexive())
    s << "\t(reflexive path at variable " << leftEndpoint_ << ")" << endl;
}
#endif
