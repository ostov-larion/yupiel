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
//	Class for operator declarations.
//
#ifndef _opDeclaration_hh_
#define _opDeclaration_hh_

//
//	Yupiel dependent/affine type system: per-argument usage of an
//	operator declaration. Unrestricted (the default for legacy
//	declarations) imposes no constraint; Affine means the argument
//	value may be used at most once; Linear means exactly once.
//	These are plain ints so this header stays free of Mixfix types;
//	the elaborator in src/Mixfix/yupielTypeSystem.hh owns the syntax.
//
enum YupielUsage
  {
    YUP_UNRESTRICTED = 0,
    YUP_AFFINE = 1,
    YUP_LINEAR = 2
  };

class OpDeclaration
{
public:
  void setInfo(const Vector<Sort*>& domainAndRange, bool constructorFlag);
  void setInfo(const Vector<Sort*>& domainAndRange, bool constructorFlag,
	       const Vector<int>& argUsages);
  const Vector<Sort*>& getDomainAndRange() const;
  bool isConstructor() const;
  //
  //	Usage annotation for argument argNr (0-based over the domain;
  //	the range has no usage). Returns YUP_UNRESTRICTED when the
  //	declaration carries no usage information (legacy declarations).
  //
  int getArgUsage(int argNr) const;
  const Vector<int>& getArgUsages() const;

private:
  Vector<Sort*> sortInfo;
  Vector<int> usageInfo;
  bool ctorFlag;
};

inline void
OpDeclaration::setInfo(const Vector<Sort*>& domainAndRange,
	       bool constructorFlag)
{
  sortInfo = domainAndRange;  // deep copy
  usageInfo.clear();
  ctorFlag = constructorFlag;
}

inline void
OpDeclaration::setInfo(const Vector<Sort*>& domainAndRange,
	       bool constructorFlag,
	       const Vector<int>& argUsages)
{
  sortInfo = domainAndRange;  // deep copy
  usageInfo = argUsages;  // deep copy
  ctorFlag = constructorFlag;
}

inline int
OpDeclaration::getArgUsage(int argNr) const
{
  if (argNr < 0 || argNr >= usageInfo.length())
    return YUP_UNRESTRICTED;
  return usageInfo[argNr];
}

inline const Vector<int>&
OpDeclaration::getArgUsages() const
{
  return usageInfo;
}

inline const Vector<Sort*>& 
OpDeclaration::getDomainAndRange() const
{
  return sortInfo;
}

inline bool
OpDeclaration::isConstructor() const
{
  return ctorFlag;
}

#endif
