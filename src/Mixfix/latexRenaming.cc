/*

    This file is part of the Yupiel 3 interpreter.

    Copyright 2023-2024 SRI International, Menlo Park, CA 94025, USA.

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
//      Code for generating LaTeX for renamings.
//

string
Renaming::latexRenamingType(const set<int>& sorts, const Module* module)
{
  string result = "\\yupielLeftBracket";
  const char* sep = "";
  for (int i : sorts)
   {
     result += sep;
     result += MixfixModule::latexSort(i, module);
     sep = "\\yupielComma";
    }
  result += "\\yupielRightBracket";
  return result;
}

string
Renaming::latexRenaming(const char* sep,
			const char* sep2,
			const Module* fromModule,
			const Module* toModule,
			bool showProcessed) const
{
  //
  //	Problem situations that pretty op printing needs to handle.
  //
  const int fromOpProblems = Token::EXPOSED_COLON | Token::EXPOSED_TO; // colons and "to" in from operators names are always a problem
  int toOpProblems = (typeid(*this) == typeid(Renaming)) ?
    (Token::EXPOSED_COMMA | Token::EXPOSED_LEFT_BRACKET) :  // commas and left brackets in target operator names are a problem for renamings
    (Token::EXPOSED_TERM | Token::EXPOSED_DOT);  // "term" and dots in target operator names are a problem for views
  //
  //	If we are printing the unprocessing renaming, include class mappings.
  //
  string result;
  if (!showProcessed)
    {
      for (const auto& c : classMap)
	{
	  result += sep;
	  result += "\\yupielKeyword{class}\\yupielSpace";
	  result += MixfixModule::latexSort(c.fromClass.code(), fromModule);
	  result += "\\yupielSpace\\yupielKeyword{to}\\yupielSpace";
	  result += MixfixModule::latexSort(c.toClass.code(), toModule);
	  sep = sep2;
	}
      for (const auto& a : attrMap)
	{
	  result += sep;
	  result += "\\yupielKeyword{attr}\\yupielSpace";
	  result += Token::latexIdentifier(a.fromAttr.code());
	  if (!(a.type.empty()))
	    {
	      result += "\\yupielHasSort";
	      result += latexRenamingType(a.type, fromModule);
	    }
	  result += "\\yupielSpace\\yupielKeyword{to}\\yupielSpace";
	  result += Token::latexIdentifier(a.toAttr.code());
	  sep = sep2;
	}
    }
  //
  //	If we are printing the processed renaming, include generated sort mappings.
  //
  Index nrSortMappings = (nrUserSortMappings == NONE || showProcessed) ? sortMapIndex.size() : nrUserSortMappings;
  for (Index i = 0; i < nrSortMappings; ++i)
    {
      auto sm = sortMapIndex[i];
      result += sep;
      result += "\\yupielKeyword{sort}\\yupielSpace";
      result += MixfixModule::latexSort(sm->first, fromModule);
      result += "\\yupielSpace\\yupielKeyword{to}\\yupielSpace";
      result += MixfixModule::latexSort(sm->second, toModule);
      sep = sep2;
    }
  //
  //	If we are printing the processed renaming, include generated op mappings.
  //
  Index nrOpMappings = (nrUserOpMappings == NONE || showProcessed) ? opMapIndex.size() : nrUserOpMappings;
  for (Index i = 0; i < nrOpMappings; ++i)
    {
      auto om = opMapIndex[i];
      result += sep;
      result += "\\yupielKeyword{";
      result += (!showProcessed && om->second.mappingType == MappingType::MSG) ? "msg" : "op";
      result += "}\\yupielSpace";
      int id = om->first;
      if (om->second.types.size() == 1)
	result += MixfixModule::latexConstant(id, fromModule, fromOpProblems);  // could be parameterized
      else
	result += MixfixModule::latexPrettyOpName(id, fromOpProblems);
      if (!om->second.types.empty())
	{
	  result += "\\yupielHasSort";
	  Index nrDomainTypes = om->second.types.size() - 1;
	  for (Index i = 0; i < nrDomainTypes; ++i)
	    {
	      if (i != 0)
		result += "\\yupielSpace";
	      result += latexRenamingType(om->second.types[i], fromModule);
	    }
	  result += "\\yupielFunction";
	  result += latexRenamingType(om->second.types[nrDomainTypes], fromModule);
	}
      result += "\\yupielSpace\\yupielKeyword{to}\\yupielSpace";
      int target = om->second.name;
     if (om->second.types.size() == 1)
       result += MixfixModule::latexConstant(target, toModule, toOpProblems);
     else
       result += MixfixModule::latexPrettyOpName(target, toOpProblems);
     //
     //	If we have any attributes in target, print them inside []s.
     //
     if (om->second.prec >= MixfixModule::MIN_PREC ||
	 !om->second.gather.empty() ||
	 !om->second.format.empty() ||
	 om->second.latexMacro != NONE ||
	 om->second.rpo != NONE)
       {
	 sep = "\\yupielSpace\\yupielLeftBracket";
	 if (om->second.prec >= MixfixModule::MIN_PREC)
	   {
	     result += sep;
	     result += "\\yupielKeyword{prec}\\yupielSpace\\yupielNumber{";
	     result += to_string(om->second.prec);
	     result += "}";
	     sep = "\\yupielSpace";
	   }
	 const Vector<int>& gather = om->second.gather;
	 if (!gather.empty())
	   {
	     result += sep;
	     result += "\\yupielKeyword{gather}\\yupielSpace\\yupielLeftParen";
	     Index gatherLength = gather.size();
	     for (Index i = 0; i < gatherLength; ++i)
	       {
		 if (i != 0)
		   result += "\\yupielSpace";
		 switch (gather[i])
		   {
		   case MixfixModule::GATHER_e:
		     result += "\\yupielNormal{e}";
		     break;
		   case MixfixModule::GATHER_E:
		     result += "\\yupielNormal{E}";
		     break;
		   case MixfixModule::GATHER_AMP:
		     result += "\\yupielNormal{\\&}";
		     break;
		   }
	       }
	     result += "\\yupielRightParen";
	     sep = "\\yupielSpace";
	   }
	 const Vector<int>& format = om->second.format;
	 if (!format.empty())
	   {
	     result += sep;
	     result += "\\yupielKeyword{format}\\yupielSpace\\yupielLeftParen";
	     Index formatLength = format.size();
	     for (Index i = 0; i < formatLength; ++i)
	       {
		 if (i != 0)
		   result += "\\yupielSpace";
		 result += "\\yupielNormal{";
		 result += Token::name(format[i]);
		 result += "}";
	       }
	     result += "\\yupielRightParen";
	     sep = "\\yupielSpace";
	   }
	 if (om->second.latexMacro != NONE)
	    {
	      result += sep;
	      result += "\\yupielKeyword{latex}\\yupielSpace\\yupielLeftParen\\yupielSymbolic{";
	      result += Token::latexName(om->second.latexMacro);
	      result += "}\\yupielRightParen";
	      sep = "\\yupielSpace";
	    }
	 if (om->second.rpo != NONE)
	    {
	      result += sep;
	      result += "\\yupielKeyword{rpo}\\yupielSpace\\yupielNumber{";
	      result += to_string(om->second.rpo);
	      result += "}";
	      sep = "\\yupielSpace";
	    }
	 result += "\\yupielRightBracket";
       }
     sep = sep2;
    }
  for (auto lm : labelMapIndex)
    {
      result += sep;
      result += "\\yupielKeyword{label}\\yupielSpace\\yupielLabel{";
      result += Token::latexName(lm->first);
      result += "}\\yupielSpace\\yupielKeyword{to}\\yupielSpace\\yupielLabel{";
      result += Token::latexName(lm->second);
      result += "}";
      sep = sep2;
    }
  for (auto sm : stratMapIndex)
    {
      result += sep;
      result += "\\yupielKeyword{strat}\\yupielSpace";
      result += Token::latexIdentifier(sm->first);
      if (!sm->second.types.empty())
	{
	  result += "\\yupielHasSort";
	  for (const IdSet& t : sm->second.types)
	    {
	      result += latexRenamingType(t, fromModule);
	      result += "\\yupielSpace";
	    }
	}
      else
	result += "\\yupielSpace";
      Assert(sm->second.name != NONE && sm->second.expr == 0, "renamings with strat->expr mappings are not printable");
      result += "\\yupielKeyword{to}\\yupielSpace";
      result += Token::latexIdentifier(sm->second.name);
      sep = sep2;
    }
  return result;
}
