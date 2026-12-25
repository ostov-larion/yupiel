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
//	Typing context for dependent type checking
//
//	A context Γ is a sequence of type assignments:
//	Γ = x₁:A₁, x₂:A₂, ..., xₙ:Aₙ
//	where each Aᵢ may depend on x₁, ..., xᵢ₋₁
//
#ifndef _hottContext_hh_
#define _hottContext_hh_
#include "hottType.hh"
#include "vector.hh"

class HoTTContext
{
public:
  HoTTContext();
  ~HoTTContext();

  //
  //	Context extension: Γ,x:A
  //
  void extend(int varIndex, HoTTType* type);

  //
  //	Look up the type of a variable in the context
  //
  HoTTType* lookup(int varIndex) const;

  //
  //	Get the current depth of the context
  //
  int depth() const;

  //
  //	Convertibility checking in context
  //
  bool areConvertible(int var1, int var2) const;
  bool isWellTyped(int varIndex) const;

  //
  //	Substitution: given a substitution σ, apply it to all types in context
  //
  void applySubstitution(const Vector<int>& substitution);

  //
  //	Weakening: if Γ ⊢ A type, then Γ, x:B ⊢ A type
  //	(assuming x doesn't appear free in A)
  //
  bool isWeakenable(int varIndex, HoTTType* type) const;

  //
  //	Universe management: track which universe each type belongs to
  //
  int getUniverseLevel(int varIndex) const;

#ifdef DUMP
  void dump(ostream& s) const;
#endif

private:
  struct ContextEntry
  {
    int varIndex;
    HoTTType* type;
  };
  
  Vector<ContextEntry> entries;
};

inline int
HoTTContext::depth() const
{
  return entries.length();
}

#endif
