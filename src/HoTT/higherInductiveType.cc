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
//	Implementation for Higher Inductive Types
//

#include "macros.hh"
#include "vector.hh"
#include "higherInductiveType.hh"

HigherInductiveType::HigherInductiveType(int id, int uLevel)
  : HoTTType(id, BASE_TYPE)  // HITs are base types with extra structure
{
  setUniverseLevel(uLevel);
  truncationLevel = -1;  // Not truncated by default
  markTypeFormed();
}

HigherInductiveType::~HigherInductiveType()
{
}

void
HigherInductiveType::addPointConstructor(int name, const Vector<int>& args)
{
  Constructor ctor;
  ctor.kind = POINT_CTOR;
  ctor.name = name;
  ctor.args = args;
  ctor.sourceVar = -1;
  ctor.targetVar = -1;
  ctor.dimension = 0;
  constructors.append(ctor);
}

void
HigherInductiveType::addPathConstructor(int name, int sourceVar, int targetVar)
{
  Constructor ctor;
  ctor.kind = PATH_CTOR;
  ctor.name = name;
  ctor.sourceVar = sourceVar;
  ctor.targetVar = targetVar;
  ctor.dimension = 1;
  constructors.append(ctor);
}

void
HigherInductiveType::addSurfaceConstructor(int name, int /* sourcePath */, int /* targetPath */)
{
  Constructor ctor;
  ctor.kind = SURFACE_CTOR;
  ctor.name = name;
  ctor.sourceVar = -1;
  ctor.targetVar = -1;
  ctor.dimension = 2;
  constructors.append(ctor);
}

void
HigherInductiveType::addTruncationConstructor(int name, int tLevel)
{
  Constructor ctor;
  ctor.kind = TRUNCATION_CTOR;
  ctor.name = name;
  ctor.sourceVar = -1;
  ctor.targetVar = -1;
  ctor.dimension = tLevel + 1;
  constructors.append(ctor);
  truncationLevel = tLevel;
}

int
HigherInductiveType::nrPointConstructors() const
{
  int count = 0;
  for (const Constructor& ctor : constructors)
    {
      if (ctor.kind == POINT_CTOR)
	count++;
    }
  return count;
}

int
HigherInductiveType::nrPathConstructors() const
{
  int count = 0;
  for (const Constructor& ctor : constructors)
    {
      if (ctor.kind == PATH_CTOR)
	count++;
    }
  return count;
}

bool
HigherInductiveType::hasEliminator() const
{
  //
  //	Every HIT has an eliminator (induction principle)
  //
  return !constructors.isNull();
}

HoTTType*
HigherInductiveType::computeEliminatorType() const
{
  //
  //	The eliminator for a HIT is a dependent function type:
  //
  //	For circle S¹:
  //	elim : Π(P : S¹ -> Type).
  //	       Π(b : P(base)).
  //	       Π(l : transport^P(loop, b) = b).
  //	       Π(x : S¹).P(x)
  //
  //	For interval I:
  //	elim : Π(P : I -> Type).
  //	       Π(z : P(zero)).
  //	       Π(o : P(one)).
  //	       Π(s : transport^P(seg, z) = o).
  //	       Π(x : I).P(x)
  //
  //	Computing the full eliminator type requires building Π-types
  //	for the motive P, methods for each constructor, and the conclusion
  //
  //	TODO: Implement full eliminator type computation
  //
  return nullptr;
}

bool
HigherInductiveType::isCircle() const
{
  //
  //	Circle: 1 point constructor (base), 1 path constructor (loop : base = base)
  //
  return nrPointConstructors() == 1 && nrPathConstructors() == 1;
}

bool
HigherInductiveType::isInterval() const
{
  //
  //	Interval: 2 point constructors (zero, one), 1 path constructor (seg : zero = one)
  //
  return nrPointConstructors() == 2 && nrPathConstructors() == 1;
}

bool
HigherInductiveType::isTorus() const
{
  //
  //	Torus: 1 point constructor (base), 2 path constructors (p, q : base = base),
  //	       1 surface constructor (t : p ∙ q = q ∙ p)
  //
  int surfaceCount = 0;
  for (const Constructor& ctor : constructors)
    {
      if (ctor.kind == SURFACE_CTOR)
	surfaceCount++;
    }
  return nrPointConstructors() == 1 && nrPathConstructors() == 2 && surfaceCount == 1;
}

bool
HigherInductiveType::isTruncation() const
{
  return truncationLevel >= 0;
}

bool
HigherInductiveType::isWellFormed() const
{
  //
  //	A HIT is well-formed if it has at least one point constructor
  //	(every type must have at least one inhabitant)
  //
  return nrPointConstructors() >= 1;
}

#ifdef DUMP
void
HigherInductiveType::dump(ostream& s)
{
  s << "Higher Inductive Type (universe level = " << getUniverseLevel() << "):" << endl;
  s << "  Point constructors: " << nrPointConstructors() << endl;
  s << "  Path constructors: " << nrPathConstructors() << endl;
  
  for (int i = 0; i < constructors.length(); i++)
    {
      const Constructor& ctor = constructors[i];
      s << "  Constructor " << ctor.name << ": ";
      switch (ctor.kind)
	{
	case POINT_CTOR:
	  s << "point (dim 0)";
	  break;
	case PATH_CTOR:
	  s << "path (dim 1) from " << ctor.sourceVar << " to " << ctor.targetVar;
	  break;
	case SURFACE_CTOR:
	  s << "surface (dim 2)";
	  break;
	case TRUNCATION_CTOR:
	  s << "truncation (level " << truncationLevel << ")";
	  break;
	}
      s << endl;
    }
  
  if (isCircle())
    s << "  (This is the circle S¹)" << endl;
  else if (isInterval())
    s << "  (This is the interval I)" << endl;
  else if (isTorus())
    s << "  (This is the torus T²)" << endl;
}
#endif
