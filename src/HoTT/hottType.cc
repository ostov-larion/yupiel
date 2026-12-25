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
//	Implementation for HoTT type base class
//

#include "macros.hh"
#include "vector.hh"
#include "hottType.hh"

HoTTType::HoTTType(int id, TypeKind kind)
  : NamedEntity(id)
{
  typeKind = kind;
  universeLevel = 0;
  typeFormed = false;
}

HoTTType::~HoTTType()
{
}

void
HoTTType::insertSubtype(HoTTType* subtype)
{
  subtypes.append(subtype);
  subtype->supertypes.append(this);
}

bool
HoTTType::isWellFormed() const
{
  // Base implementation: a type is well-formed if it has been properly formed
  return typeFormed;
}

bool
HoTTType::isConvertibleTo(const HoTTType* other) const
{
  // Base convertibility: check if this is a subtype of other
  // In HoTT, this would involve checking definitional equality
  // and univalence
  if (this == other)
    return true;
  
  // Check subtype relation
  for (HoTTType* sup : supertypes)
    {
      if (sup == other || sup->isConvertibleTo(other))
	return true;
    }
  
  // Universe cumulativity: Type_i ≤ Type_j for i ≤ j
  if (typeKind == UNIVERSE && other->typeKind == UNIVERSE)
    return universeLevel <= other->universeLevel;
  
  return false;
}

bool
HoTTType::isProp() const
{
  return typeKind == UNIVERSE && universeLevel == -1;
}

bool
HoTTType::isSet() const
{
  // A type is a set if all its identity types are propositions
  // For base types, we assume they are sets
  return typeKind == BASE_TYPE;
}

#ifdef DUMP
void
HoTTType::dump(ostream& s)
{
  s << "HoTT Type: ";
  switch (typeKind)
    {
    case UNIVERSE:
      s << "Type_" << universeLevel;
      break;
    case PI_TYPE:
      s << "Pi";
      break;
    case SIGMA_TYPE:
      s << "Sigma";
      break;
    case ID_TYPE:
      s << "Id";
      break;
    case BASE_TYPE:
      s << "Base";
      break;
    case FUNCTION_TYPE:
      s << "Function";
      break;
    case PRODUCT_TYPE:
      s << "Product";
      break;
    }
  s << " (id=" << getIndexWithinModule() << ")" << endl;
}
#endif

ostream&
operator<<(ostream& s, const HoTTType* type)
{
  if (type == 0)
    s << "null";
  else
    {
      // Use NamedEntity output (requires library-provided operator<<)
      s << static_cast<const NamedEntity*>(type);
    }
  return s;
}
