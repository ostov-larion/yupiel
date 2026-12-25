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
//	Implementation for Universe hierarchy
//

#include "macros.hh"
#include "vector.hh"
#include "universe.hh"

bool Universe::univalenceFlag = true;

Universe::Universe(int id, int level)
  : HoTTType(id, UNIVERSE)
{
  universeLevel = level;
  successor = nullptr;
  setUniverseLevel(level);
  markTypeFormed();
}

bool
Universe::containsType(const HoTTType* type) const
{
  if (type == nullptr)
    return false;

  // A type belongs to a universe if its own universe level is <= this level
  // (due to cumulativity)
  int typeLevel = type->getUniverseLevel();
  return typeLevel <= universeLevel;
}

bool
Universe::isWellFormed() const
{
  // Universe types are always well-formed
  return true;
}

#ifdef DUMP
void
Universe::dump(ostream& s)
{
  if (universeLevel == PROP_UNIVERSE)
    s << "Prop";
  else
    s << "Type_" << universeLevel;
  s << "\t(universe level = " << universeLevel << ")" << endl;
}
#endif
