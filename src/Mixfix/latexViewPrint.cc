/*

    This file is part of the Yupiel 3 interpreter.

    Copyright 2023 SRI International, Menlo Park, CA 94025, USA.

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
//	LaTeX pretty printer for views.
//

string
SyntacticView::latexType(const Type& type, const Module* module)
{
  if (type.kind)
    {
      string result = "\\yupielLeftBracket";
      const char* sep = "";
      for (auto& t : type.tokens)
	{
	  result += sep;
	  result += MixfixModule::latexSort(t.code(), module);
	  sep = "\\yupielComma";
	}
      return result + "\\yupielRightBracket";
    }
  return MixfixModule::latexSort(type.tokens[0].code(), module);
}

void
SyntacticView::latexShowView(ostream& s)
{
  //
  //	Generate header.
  //
  s << "\\par\\yupielKeyword{view}\\yupielSpace\\yupielView{" << Token::latexName(id()) << "}";
  int nrParameters = getNrParameters();
  if (nrParameters > 0)
    {
      s << "$\\yupielLeftBrace\\yupielParameter{" << Token::latexName(getParameterName(0)) << "}\\yupielParameterColon";
      getParameterTheoryExpression(0)->latexPrint(s);
      for (int i = 1; i < nrParameters; ++i)
	{
	  s << "\\yupielComma\\yupielSpace\\yupielParameter{" << Token::latexName(getParameterName(i)) << "}\\yupielParameterColon";
	  getParameterTheoryExpression(i)->latexPrint(s);
	}
      s << "\\yupielRightBrace$";
    }
  s << "\\yupielSpace\\yupielKeyword{from}\\yupielSpace";
  getFrom()->latexPrint(s);
  s << "\\yupielSpace\\yupielKeyword{to}\\yupielSpace";
  ImportModule* toModule = getToModule();
  getTo()->latexPrint(s, toModule);  // the target must have the same set of parameters as the view
  s << "\\yupielSpace\\yupielKeyword{is}\n";
  //
  //	Generate sort/op/class mappings.
  //
  ImportModule* fromTheory = getFromTheory();
  if (getNrSortMappings() + getNrOpMappings() + getNrClassMappings() > 0)
    {
      string renaming = latexRenaming("\\par\\yupielIndent $",
				      "$\\yupielEndStatement\n\\par\\yupielIndent $",
				      fromTheory,
				      toModule,
				      false);
      s << renaming << "$\\yupielEndStatement\n";
    }
  //
  //	Generate variable declarations.
  //
  if (!varDecls.empty())
    {
      bool startNew = true;
      TypeList::const_iterator j = varDefs.begin();
      for (const VarDecl& i : varDecls)
	{
	  if (startNew)
	    {
	      s << "\\par\\yupielIndent" << (i.lastWithCurrentDef ? "\\yupielKeyword{var}$" : "\\yupielKeyword{vars}$");
	      startNew = false;
	    }
	  s << "\\yupielSpace" << Token::latexIdentifier(i.varName.code());
	  if (i.lastWithCurrentDef)
	    {
	      s << "\\yupielHasSort" << latexType(*j, fromTheory) << "$\\yupielEndStatement\n";
	      ++j;
	      startNew = true;
	    }
	}
    }
  //
  //	We generate op->term and  msg->term mappings as unparsed bubbles.
  //
  for (const auto& i : opTermList)
    {
      s << "\\par$\\yupielIndent\\yupielKeyword{" << (i.msg ? "msg" : "op") << "}\\yupielSpace" <<
	MixfixModule::latexTokenVector(i.fromBubble, 0, i.fromBubble.size() - 1) <<
	"\\yupielSpace\\yupielKeyword{to}\\yupielSpace\\yupielKeyword{term}\\yupielSpace" <<
	MixfixModule::latexTokenVector(i.toBubble, 1, i.toBubble.size() - 1) << "$\\yupielEndStatement\n";
    }
  //
  //	We generate strat->expr mappings as unparsed bubbles.
  //
  for (const auto& i : stratExprList)
    {
      s << "\\par$\\yupielIndent\\yupielKeyword{strat}\\yupielSpace" <<
	MixfixModule::latexTokenVector(i.fromBubble, 0, i.fromBubble.size() - 1) <<
	"\\yupielSpace\\yupielKeyword{to}\\yupielSpace\\yupielKeyword{expr}\\yupielSpace" <<
	MixfixModule::latexTokenVector(i.toBubble, 1, i.toBubble.size() - 1) << "$\\yupielEndStatement\n";
    }
  s << "\\par\\yupielKeyword{endv}\n";
}

void
SyntacticView::latexShowProcessedView(ostream& s)
{
  s << "\\par\\yupielKeyword{view}\\yupielSpace\\yupielView{" << Token::latexName(id()) << "}";
  int nrParameters = getNrParameters();
  if (nrParameters > 0)
    {
      s << "$\\yupielLeftBrace\\yupielParameter{" << Token::latexName(getParameterName(0)) <<
	"}\\yupielParameterColon" << getParameterTheory(0)->latexModuleExpression();
      for (int i = 1; i < nrParameters; ++i)
	{
	  s << "\\yupielComma\\yupielSpace\\yupielParameter{" << Token::latexName(getParameterName(i)) <<
	    "}\\yupielParameterColon" << getParameterTheory(i)->latexModuleExpression();
	}
      s << "\\yupielRightBrace$";
    }
  ImportModule* fromTheory = getFromTheory();
  ImportModule* toModule = getToModule();
  s << "\\yupielSpace\\yupielKeyword{from}\\yupielSpace" << fromTheory->latexModuleExpression();
  s << "\\yupielSpace\\yupielKeyword{to}\\yupielSpace" << toModule->latexModuleExpression();
  s << "\\yupielSpace\\yupielKeyword{is}\n";
  if (getNrSortMappings() + getNrOpMappings() > 0)
    {
      string renaming = latexRenaming("\\par\\yupielIndent $",
				      "$\\yupielEndStatement\n\\par\\yupielIndent $",
				      fromTheory,
				      toModule,
				      true);
      s << renaming << "$\\yupielEndStatement\n";
    }
  for (auto& p : fromTheoryVariableAliases)
    {
      s << "\\par\\yupielIndent\\yupielKeyword{var}$\\yupielSpace" << Token::latexIdentifier(p.first) <<
	"\\yupielHasSort" << MixfixModule::latexType(p.second) << "$\\yupielEndStatement\n";
    }
  //
  //	We need to swap in our own aliases, even if they're empty
  //	if only to get rid of the modules' own aliases.
  //
  MixfixParser* savedFromTheoryParser = 0;
  fromTheory->swapVariableAliasMap(fromTheoryVariableAliases, savedFromTheoryParser);
  MixfixParser* savedToModuleParser = 0;
  toModule->swapVariableAliasMap(toModuleVariableAliases, savedToModuleParser);

  for (const auto& i : getOpTermMap())
    {
      s << "\\par\\yupielIndent\\yupielKeyword{op}$\\yupielSpace";
      MixfixModule::latexPrettyPrint(s, i.second.first);
      s << "\\yupielSpace\\yupielKeyword{to}\\yupielSpace\\yupielKeyword{term}\\yupielSpace";
      MixfixModule::latexPrettyPrint(s, i.second.second);
      s << "$\\yupielEndStatement\n";
    }
  for (const auto& j : getStratExprMap())
    {
      const VisibleModule* vm = safeCastNonNull<const VisibleModule*>(toModule);
      s << "\\par\\yupielIndent\\yupielKeyword{strat} $";
      vm->latexPrintStrategy(s, j.second.call);
      s << "\\yupielSpace\\yupielKeyword{to expr}\\yupielSpace";
      vm->latexPrintStrategy(s, j.second.value);
      s << "$\\yupielEndStatement\n";
    }
  s << "\\par\\yupielKeyword{endv}\n";
  //
  //	Restore original variable aliases. Check that we didn't generate parsers.
  //
  fromTheory->swapVariableAliasMap(fromTheoryVariableAliases, savedFromTheoryParser);
  Assert(savedFromTheoryParser == 0, "unexpected new from-theory parser");
  toModule->swapVariableAliasMap(toModuleVariableAliases, savedToModuleParser);
  Assert(savedToModuleParser == 0, "unexpected new to module-parser");
}
