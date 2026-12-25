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
//	Base class for HoTT types (replaces order-sorted Sort system)
//
#ifndef _hottType_hh_
#define _hottType_hh_

// Forward declarations (must be before moduleItem.hh)
class Module;

#include "interface.hh"
#include "namedEntity.hh"
#include "lineNumber.hh"
#include "moduleItem.hh"
#include "natSet.hh"
#include "vector.hh"

class HoTTType : public NamedEntity, public LineNumber, public ModuleItem
{
  NO_COPYING(HoTTType);

public:
  enum TypeKind
  {
    UNIVERSE,       // Type_i (universe at level i)
    PI_TYPE,        // Π(x:A).B(x) (dependent function type)
    SIGMA_TYPE,     // Σ(x:A).B(x) (dependent pair type)
    ID_TYPE,        // Id_A(a,b) (identity type)
    BASE_TYPE,      // Basic type (atomic)
    FUNCTION_TYPE,  // A → B (non-dependent function, special case of Π)
    PRODUCT_TYPE    // A × B (non-dependent product, special case of Σ)
  };

  HoTTType(int id, TypeKind kind);
  virtual ~HoTTType();

  TypeKind getKind() const;
  int getUniverseLevel() const;
  void setUniverseLevel(int level);

  // Type formation
  bool isTypeFormed() const;
  void markTypeFormed();

  // Subtype relation (replaces subsort relation)
  void insertSubtype(HoTTType* subtype);
  const Vector<HoTTType*>& getSubtypes() const;
  const Vector<HoTTType*>& getSupertypes() const;

  // Type checking
  virtual bool isWellFormed() const;
  virtual bool isConvertibleTo(const HoTTType* other) const;

  // For universe types
  bool isUniverse() const;
  bool isProp() const;  // Type_{-1} or Prop
  bool isSet() const;   // h-level 0

  // Debugging
#ifdef DUMP
  virtual void dump(ostream& s);
#endif

protected:
  TypeKind typeKind;
  int universeLevel;  // For universe types: which Type_i
  bool typeFormed;
  Vector<HoTTType*> subtypes;
  Vector<HoTTType*> supertypes;
};

inline HoTTType::TypeKind
HoTTType::getKind() const
{
  return typeKind;
}

inline int
HoTTType::getUniverseLevel() const
{
  return universeLevel;
}

inline void
HoTTType::setUniverseLevel(int level)
{
  universeLevel = level;
}

inline bool
HoTTType::isTypeFormed() const
{
  return typeFormed;
}

inline void
HoTTType::markTypeFormed()
{
  typeFormed = true;
}

inline const Vector<HoTTType*>&
HoTTType::getSubtypes() const
{
  return subtypes;
}

inline const Vector<HoTTType*>&
HoTTType::getSupertypes() const
{
  return supertypes;
}

inline bool
HoTTType::isUniverse() const
{
  return typeKind == UNIVERSE;
}

ostream& operator<<(ostream& s, const HoTTType* type);

#endif
