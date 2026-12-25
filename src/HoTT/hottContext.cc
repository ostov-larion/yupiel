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
//	Implementation for HoTT typing context
//

#include "macros.hh"
#include "vector.hh"
#include "hottContext.hh"

HoTTContext::HoTTContext()
{
}

HoTTContext::~HoTTContext()
{
}

void
HoTTContext::extend(int varIndex, HoTTType* type)
{
  //
  //	Extend the context: Γ, x:A
  //	The type A must be well-formed in the current context
  //
  ContextEntry entry;
  entry.varIndex = varIndex;
  entry.type = type;
  entries.append(entry);
}

HoTTType*
HoTTContext::lookup(int varIndex) const
{
  //
  //	Look up the type of variable varIndex in the context
  //	Search from the end (most recent binding) to the beginning
  //
  for (int i = entries.length() - 1; i >= 0; i--)
    {
      if (entries[i].varIndex == varIndex)
	return entries[i].type;
    }
  return nullptr;  // Variable not in context
}

bool
HoTTContext::areConvertible(int var1, int var2) const
{
  //
  //	Check if two variables in context have convertible types
  //
  HoTTType* type1 = lookup(var1);
  HoTTType* type2 = lookup(var2);
  
  if (type1 == nullptr || type2 == nullptr)
    return false;
  
  return type1->isConvertibleTo(type2);
}

bool
HoTTContext::isWellTyped(int varIndex) const
{
  //
  //	Check if a variable is well-typed in the current context
  //	A variable is well-typed if it appears in the context
  //	and its type is well-formed
  //
  HoTTType* type = lookup(varIndex);
  if (type == nullptr)
    return false;
  
  return type->isWellFormed();
}

void
HoTTContext::applySubstitution(const Vector<int>& /* substitution */)
{
  //
  //	Apply a substitution to all types in the context
  //	This requires substituting variable indices in types
  //
  //	TODO: Implement proper substitution in HoTT types
  //	This is complex because types can contain variable references
  //
}

bool
HoTTContext::isWeakenable(int varIndex, HoTTType* type) const
{
  //
  //	Check if we can weaken the context by adding x:B
  //	where x is a fresh variable not appearing in the context
  //
  //	In HoTT, this is always valid as long as B is well-formed
  //	in the current context and varIndex is fresh
  //
  if (type == nullptr)
    return false;
  
  // Check that varIndex doesn't already appear in context
  if (lookup(varIndex) != nullptr)
    return false;
  
  // Type must be well-formed in current context
  return type->isWellFormed();
}

int
HoTTContext::getUniverseLevel(int varIndex) const
{
  //
  //	Get the universe level of a variable's type
  //
  HoTTType* type = lookup(varIndex);
  if (type == nullptr)
    return 0;
  
  return type->getUniverseLevel();
}

#ifdef DUMP
void
HoTTContext::dump(ostream& s) const
{
  s << "HoTT Context (depth = " << depth() << "):" << endl;
  for (int i = 0; i < entries.length(); i++)
    {
      s << "  " << entries[i].varIndex << " : ";
      if (entries[i].type)
	s << entries[i].type;
      else
	s << "(null)";
      s << endl;
    }
}
#endif
