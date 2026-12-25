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
//	Higher Inductive Types (HITs)
//
//	HITs generalize inductive types by allowing constructors that produce
//	not only points but also paths (and higher paths).
//
//	Examples:
//	- Circle S¹: point constructors base, path constructor loop : base = base
//	- Interval I: point constructors zero, one, path constructor seg : zero = one
//	- Truncation ||A||: point constructor |·| : A -> ||A||,
//	                    path constructor squash : Π(x,y:||A||).x = y
//	- Quotient A/R: point constructor [_] : A -> A/R,
//	                path constructor eq : Π(a,b:A).R(a,b) -> [a] = [b]
//
#ifndef _higherInductiveType_hh_
#define _higherInductiveType_hh_
#include "hottType.hh"
#include "vector.hh"

class HigherInductiveType : public HoTTType
{
  NO_COPYING(HigherInductiveType);

public:
  //
  //	Constructor kinds for HITs
  //
  enum ConstructorKind
  {
    POINT_CTOR,    // Constructs a point (0-dimensional)
    PATH_CTOR,     // Constructs a path (1-dimensional)
    SURFACE_CTOR,  // Constructs a surface (2-dimensional)
    TRUNCATION_CTOR // Truncation constructor (makes type into n-type)
  };

  //
  //	Constructor specification
  //
  struct Constructor
  {
    ConstructorKind kind;
    int name;           // Identifier for this constructor
    Vector<int> args;   // Argument variable indices (for point ctors)
    int sourceVar;      // Source endpoint (for path ctors)
    int targetVar;      // Target endpoint (for path ctors)
    int dimension;      // Dimension of the constructor
  };

  HigherInductiveType(int id, int universeLevel);
  ~HigherInductiveType();

  //
  //	Add constructors to the HIT
  //
  void addPointConstructor(int name, const Vector<int>& args);
  void addPathConstructor(int name, int sourceVar, int targetVar);
  void addSurfaceConstructor(int name, int sourcePath, int targetPath);
  void addTruncationConstructor(int name, int truncationLevel);

  //
  //	Get constructors
  //
  const Vector<Constructor>& getConstructors() const;
  int nrConstructors() const;
  int nrPointConstructors() const;
  int nrPathConstructors() const;

  //
  //	Recursor and eliminator
  //	The eliminator (induction principle) for a HIT is generated
  //	automatically from the constructors
  //
  bool hasEliminator() const;
  HoTTType* computeEliminatorType() const;

  //
  //	Check if this HIT represents a specific known HIT
  //
  bool isCircle() const;        // S¹
  bool isInterval() const;      // I
  bool isTorus() const;         // T²
  bool isSuspension() const;    // ΣA
  bool isPushout() const;       // A ∪_C B
  bool isTruncation() const;    // ||A||_n
  bool isQuotient() const;      // A/R

  bool isWellFormed() const override;

#ifdef DUMP
  void dump(ostream& s) override;
#endif

private:
  Vector<Constructor> constructors;
  int truncationLevel;  // -1 = not truncated
};

// Typedef for convenience
typedef HigherInductiveType HIT;

inline const Vector<HigherInductiveType::Constructor>&
HigherInductiveType::getConstructors() const
{
  return constructors;
}

inline int
HigherInductiveType::nrConstructors() const
{
  return constructors.length();
}

#endif
