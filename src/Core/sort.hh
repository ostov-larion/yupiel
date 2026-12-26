/*

    This file is part of the Yupiel interpreter.

    Copyright 1997-2003 SRI International, Menlo Park, CA 94025, USA.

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
//	Class for sorts
//
#ifndef _sort_hh_
#define _sort_hh_
#include "namedEntity.hh"
#include "lineNumber.hh"
#include "moduleItem.hh"
#include "natSet.hh"
#include "connectedComponent.hh"
#include "fullCompiler.hh"

class Sort : public NamedEntity, public LineNumber, public ModuleItem
{
  NO_COPYING(Sort);

public:
  enum SpecialSorts
    {
      KIND = 0,
      ERROR_SORT = 0,
      FIRST_USER_SORT = 1,
      SORT_UNKNOWN = -1
    };

  Sort(int id);

  void insertSubsort(Sort* subsort);
  //
  //	Yupiel dependent type system: a sort declared as a dependent
  //	family (`sort Vec : Nat -> Type .`) records its signature here
  //	so that other modules importing this sort can still type check
  //	family applications like `Vec{n}`. Plain sorts are nullary
  //	families (no parameters, living in Type0) and need no info.
  //	paramTypeHead codes: a sort name code for simple parameters,
  //	-2 for a universe parameter, -3 for a complex (Pi/Sigma) one.
  //
  void setFamilyInfo(const Vector<int>& paramTypeHeads,
		     const Vector<int>& paramLevels, int resultLevel);
  bool isSortFamily() const;
  bool isUniverseTop() const;
  void setUniverseTop();
  int familyArity() const;
  int familyParamTypeHead(int i) const;
  int familyParamLevel(int i) const;
  int familyResultLevel() const;
  int index() const;
  ConnectedComponent* component() const;
  const Vector<Sort*>& getSubsorts() const;
  const Vector<Sort*>& getSupersorts() const;
  const NatSet& getLeqSorts() const;
  bool errorFreeMaximal() const;

  bool fastGeq(int index) const;
  bool fastGeqSufficient() const;

#ifdef COMPILER
  void generateSortVector(CompilationContext& context);
#endif

#ifdef DUMP
  void dump(ostream& s);
#endif

  //
  //	for use by ConnectedComponent only
  //
  void registerConnectedSorts(ConnectedComponent* component);
  void processSubsorts();
  void computeLeqSorts();

  friend bool leq(const Sort* sort1, const Sort* sort2);
  friend bool leq(int index1, const Sort* sort2);
  friend bool leq(const Sort* sort1, int index2);

private:
  union
  {
    int sortIndex;
    int nrUnresolvedSupersorts;		// only used in calculating sortIndex
  };
  int fastTest;
  ConnectedComponent* sortComponent;
  Vector<Sort*> subsorts;
  Vector<Sort*> supersorts;
  NatSet leqSorts;
  //
  //	Dependent family signature (empty for plain sorts).
  //
  Vector<int> familyParamHeads;
  Vector<int> familyParamLevels;
  int familyResultLevel_;
  //
  //	Universe carrier sort (Type0, Type1, ...): marked when
  //	lowered as the sort of a type-variable element argument.
  //	Every sort counts as below it by convention (see leq()
  //	and Sort::fastGeq() above); the sort graph itself is
  //	untouched, so connected components stay as declared and
  //	component based overload discrimination keeps working.
  //
  bool universeTop_;
};

inline void
Sort::setFamilyInfo(const Vector<int>& paramTypeHeads,
		    const Vector<int>& paramLevels, int resultLevel)
{
  familyParamHeads = paramTypeHeads;  // deep copy
  familyParamLevels = paramLevels;  // deep copy
  familyResultLevel_ = resultLevel;
}

inline bool
Sort::isSortFamily() const
{
  return !(familyParamHeads.empty());
}

inline int
Sort::familyArity() const
{
  return familyParamHeads.length();
}

inline int
Sort::familyParamTypeHead(int i) const
{
  return familyParamHeads[i];
}

inline int
Sort::familyParamLevel(int i) const
{
  return familyParamLevels[i];
}

inline int
Sort::familyResultLevel() const
{
  return familyResultLevel_;
}

inline bool
Sort::isUniverseTop() const
{
  return universeTop_;
}

inline void
Sort::setUniverseTop()
{
  universeTop_ = true;
}

inline int
Sort::index() const
{
  return sortIndex;
}

inline ConnectedComponent*
Sort::component() const
{
  return sortComponent;
}

inline const Vector<Sort*>&
Sort::getSubsorts() const
{
  return subsorts;
}

inline const Vector<Sort*>&
Sort::getSupersorts() const
{
  return supersorts;
}

inline const NatSet&
Sort::getLeqSorts() const
{
  return leqSorts;
}

inline bool
Sort::errorFreeMaximal() const
{
  return sortIndex == 1 && sortComponent->nrMaximalSorts() == 1 && sortComponent->errorFree();
}

inline bool
Sort::fastGeq(int index) const
{
  //
  //	This function avoids pulling in general NatSet code but only returns the correct
  //	result if (fastTest - 1) <= NatSet::smallIntBound
  //
  Assert(index != Sort::SORT_UNKNOWN, "unknown sort");
  if (universeTop_)
    return true;  // Yupiel: every sort is <= a universe sort (see leq() below)
  return (index >= fastTest) ? true : leqSorts.containsSmall(index);
}

inline bool
Sort::fastGeqSufficient() const
{
  return (fastTest - 1) <= NatSet::smallIntBound;
}

inline bool
leq(const Sort* sort1, const Sort* sort2)
{
  if (sort2->isUniverseTop())
    return true;  // Yupiel: every sort is <= a universe sort
  return sort2->leqSorts.contains(sort1->sortIndex);
}

inline bool
leq(int index1, const Sort* sort2)
{
  Assert(index1 != Sort::SORT_UNKNOWN, "unknown sort");
  if (sort2->isUniverseTop())
    return true;  // Yupiel: every sort is <= a universe sort
  if (index1 >= sort2->fastTest)
    return true;
  return sort2->leqSorts.contains(index1);
}


inline bool
leq(const Sort* sort1, int index2)
{
  return leq(sort1->sortIndex, sort1->sortComponent->sort(index2));
}

//
//      Output function for Sort must be defined by library user.
//
ostream& operator<<(ostream& s, const Sort* sort);

#endif
