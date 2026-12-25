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
//	Dependent function type: Π(x:A).B(x)
//
#ifndef _piType_hh_
#define _piType_hh_
#include "hottType.hh"

class PiType : public HoTTType
{
  NO_COPYING(PiType);

public:
  //
  //	Constructor for dependent function type Π(x:domain).codomain(x)
  //
  PiType(int id, HoTTType* domain, HoTTType* codomain);

  //
  //	For non-dependent function type A → B (codomain doesn't depend on x)
  //
  PiType(int id, HoTTType* domain, HoTTType* codomain, bool dependent);

  HoTTType* getDomain() const;
  HoTTType* getCodomain() const;
  bool isDependent() const;

  //
  //	Type formation rules for Π-types:
  //	If A : Type_i and B(x) : Type_j for x : A,
  //	then Π(x:A).B(x) : Type_max(i,j)
  //
  int computeUniverseLevel() const;
  bool isWellFormed() const override;

  //
  //	Two Π-types are convertible if their domains and codomains are
  //	(convertible)
  //
  bool isConvertibleTo(const HoTTType* other) const override;

  //
  //	Lambda abstraction: given f : Π(x:A).B(x) and a : A,
  //	application f(a) : B(a)
  //
  //	This is handled by the term-level computation, but we provide
  //	a method to compute the result type
  //
  HoTTType* applyType(HoTTType* argType) const;

#ifdef DUMP
  void dump(ostream& s) override;
#endif

private:
  HoTTType* domainType;
  HoTTType* codomainType;
  bool dependent;
};

inline HoTTType*
PiType::getDomain() const
{
  return domainType;
}

inline HoTTType*
PiType::getCodomain() const
{
  return codomainType;
}

inline bool
PiType::isDependent() const
{
  return dependent;
}

#endif
