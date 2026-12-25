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
//	Universe hierarchy for HoTT: Prop, Type_0, Type_1, Type_2, ...
//
#ifndef _universe_hh_
#define _universe_hh_
#include "hottType.hh"
#include "vector.hh"

class Universe : public HoTTType
{
  NO_COPYING(Universe);

public:
  //
  //	Special universe levels
  //
  enum UniverseLevel
  {
    PROP_UNIVERSE = -1,   // Propositions (h-level -1)
    SET_UNIVERSE = 0,     // Sets (h-level 0, Type_0)
    MIN_USER_UNIVERSE = 0 // First user-accessible universe
  };

  Universe(int id, int level);

  int level() const;
  const Universe* getSuccessor() const;
  void setSuccessor(Universe* succ);

  // Cumulativity: A : Type_i implies A : Type_j for j >= i
  bool isCumulativeOver(const Universe* other) const;

  // Check if a type belongs to this universe
  bool containsType(const HoTTType* type) const;

  // Univalence: equivalence implies equality
  // (implemented as a rule, not a property of universes themselves)
  static bool univalenceEnabled();
  static void setUnivalenceEnabled(bool enabled);

  bool isWellFormed() const override;

#ifdef DUMP
  void dump(ostream& s) override;
#endif

private:
  int universeLevel;
  Universe* successor;  // Type_i -> Type_{i+1}

  static bool univalenceFlag;
};

inline int
Universe::level() const
{
  return universeLevel;
}

inline const Universe*
Universe::getSuccessor() const
{
  return successor;
}

inline void
Universe::setSuccessor(Universe* succ)
{
  successor = succ;
}

inline bool
Universe::isCumulativeOver(const Universe* other) const
{
  return universeLevel <= other->universeLevel;
}

inline bool
Universe::univalenceEnabled()
{
  return univalenceFlag;
}

inline void
Universe::setUnivalenceEnabled(bool enabled)
{
  univalenceFlag = enabled;
}

#endif
