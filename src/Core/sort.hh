/*

    This file is part of the Maude 3 interpreter.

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
//	Class for sorts (now integrated with HoTT type system)
//
//	In the HoTT interpretation:
//	- Sorts correspond to types in a universe
//	- The subsort relation corresponds to type coercions
//	- Connected components represent types that can be compared
//
#ifndef _sort_hh_
#define _sort_hh_
#include "namedEntity.hh"
#include "lineNumber.hh"
#include "moduleItem.hh"
#include "natSet.hh"
#include "connectedComponent.hh"
#include "fullCompiler.hh"

// Forward declaration for HoTT integration
class HoTTType;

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

  //
  //	HoTT integration: link to HoTT type
  //
  void setHoTTType(HoTTType* hottType);
  HoTTType* getHoTTType() const;
  bool hasHoTTType() const;

  //
  //	Universe level (for HoTT type system)
  //
  int getUniverseLevel() const;
  void setUniverseLevel(int level);

  void insertSubsort(Sort* subsort);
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
  //	HoTT type system integration
  //
  HoTTType* hottType_;  // Corresponding HoTT type (may be null)
  int universeLevel_;   // Universe level for this sort (default 0)
};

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
  return sort2->leqSorts.contains(sort1->sortIndex);
}

inline bool
leq(int index1, const Sort* sort2)
{
  Assert(index1 != Sort::SORT_UNKNOWN, "unknown sort");
  if (index1 >= sort2->fastTest)
    return true;
  return sort2->leqSorts.contains(index1);
}


inline bool
leq(const Sort* sort1, int index2)
{
  return leq(sort1->sortIndex, sort1->sortComponent->sort(index2));
}

inline void
Sort::setHoTTType(HoTTType* hottType)
{
  hottType_ = hottType;
}

inline HoTTType*
Sort::getHoTTType() const
{
  return hottType_;
}

inline bool
Sort::hasHoTTType() const
{
  return hottType_ != nullptr;
}

inline int
Sort::getUniverseLevel() const
{
  return universeLevel_;
}

inline void
Sort::setUniverseLevel(int level)
{
  universeLevel_ = level;
}

//
//      Output function for Sort must be defined by library user.
//
ostream& operator<<(ostream& s, const Sort* sort);

#endif
