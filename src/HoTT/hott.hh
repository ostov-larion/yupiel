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
//	Main header for Homotopy Type Theory (HoTT) type system
//
//	This replaces the order-sorted algebra type system with HoTT:
//	- Universe hierarchy (Prop, Type₀, Type₁, Type₂, ...)
//	- Dependent function types (Π-types)
//	- Dependent pair types (Σ-types)
//	- Identity types (path types)
//	- Higher inductive types (HITs)
//	- Univalence axiom
//
#ifndef _hott_hh_
#define _hott_hh_

//
//	Core HoTT type classes
//
#include "hottType.hh"
#include "universe.hh"
#include "piType.hh"
#include "sigmaType.hh"
#include "idType.hh"
#include "hottContext.hh"
#include "higherInductiveType.hh"

//
//	HoTT type system configuration
//
namespace HoTT
{
  //
  //	Enable/disable univalence axiom
  //	When enabled, equivalences are equalities (ua : (A ≃ B) ≃ (A = B))
  //
  inline bool univalenceEnabled()
  {
    return Universe::univalenceEnabled();
  }

  inline void setUnivalenceEnabled(bool enabled)
  {
    Universe::setUnivalenceEnabled(enabled);
  }

  //
  //	Maximum universe level (for termination checking)
  //
  const int MAX_UNIVERSE_LEVEL = 100;

  //
  //	HoTT-specific type operations
  //
  
  //
  //	Check if a type is a proposition (h-level -1)
  //	A type is a proposition if any two of its elements are equal
  //
  inline bool isProposition(const HoTTType* type)
  {
    return type->isProp();
  }

  //
  //	Check if a type is a set (h-level 0)
  //	A type is a set if all its identity types are propositions
  //
  inline bool isSet(const HoTTType* type)
  {
    return type->isSet();
  }

  //
  //	Check if a type is a groupoid (h-level 1)
  //	A type is a groupoid if all its identity types are sets
  //
  //	TODO: Implement groupoid checking
  //
  inline bool isGroupoid(const HoTTType* /* type */)
  {
    return false;
  }

  //
  //	Check if a type is an n-type (h-level n)
  //
  //	TODO: Implement general n-type checking
  //
  inline bool isNType(const HoTTType* /* type */, int /* n */)
  {
    return false;
  }
}

#endif
