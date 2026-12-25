/*

    This file is part of the Yupiel 3 interpreter.

    Copyright 2023-2026 SRI International, Menlo Park, CA 94025, USA.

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
//	LaTeX pretty printer for PreModules.
//

void
SyntacticPreModule::latexSortTokenVector(ostream& s, const Vector<Token>& sorts)
{
  for (const Token& t : sorts)
    {
      int code = t.code();
      s << "\\yupielSpace";
      if (code == lessThan)
	s << "\\yupielLessThan";
      else
	s << MixfixModule::latexSort(code, flatModule);
    }
}

void
SyntacticPreModule::latexType(ostream& s, const Type& type)
{
  if (type.kind)
    {
      const char* sep = "\\yupielLeftBracket";
      for (const Token& t : type.tokens)
	{
	  s << sep << MixfixModule::latexSort(t.code(), flatModule);
	  sep = "\\yupielComma";
	}
      s << "\\yupielRightBracket";
    }
  else
    s << MixfixModule::latexSort(type.tokens[0].code(), flatModule);
}

void
SyntacticPreModule::latexShowModule(ostream& s)
{
  MixfixModule::ModuleType type = getModuleType();
  s << "\\par\\yupielKeyword{" << MixfixModule::moduleTypeString(type) << "}\\yupielSpace";
  s << "\\yupielModule{" << Token::latexName(id()) << "}";
  Index nrParameters = getNrParameters();
  if (nrParameters > 0)
    {
      s << "$\\yupielLeftBrace\\yupielParameter{" << Token::latexName(getParameterName(0)) << "}\\yupielParameterColon";
      getParameter(0)->latexPrint(s);
      for (Index i = 1; i < nrParameters; ++i)
	{
	  s << "\\yupielComma\\yupielParameter{" << Token::latexName(getParameterName(i)) << "}\\yupielParameterColon";
	  getParameter(i)->latexPrint(s);
	}
      s << "\\yupielRightBrace$";
    }
  s << "\\yupielSpace\\yupielKeyword{is}\n";

  Index nrImports = getNrImports();
  for (Index i = 0; i < nrImports; ++i)
    {
      s << "\\par$\\yupielIndent";
      if (type != MixfixModule::MAKE_STATEMENT)
	s << "\\yupielKeyword{" << ImportModule::importModeString(getImportMode(i)) << "}\\yupielSpace";
      getImport(i)->latexPrint(s, flatModule);
      s << ((type == MixfixModule::MAKE_STATEMENT) ? "$\n" : "$\\yupielEndStatement\n");
    }

  for (const Vector<Token>& sorts : sortDecls)
    {
      s << "\\par$\\yupielIndent\\yupielKeyword{sort" << pluralize(sorts.size()) << "}";
      latexSortTokenVector(s, sorts);
      s << "$\\yupielEndStatement\n";
    }

  for (const Vector<Token>& subsorts : subsortDecls)
    {
      s << "\\par$\\yupielIndent\\yupielKeyword{subsort" << pluralize(subsorts.size() - 2) << "}";
      latexSortTokenVector(s, subsorts);
      s << "$\\yupielEndStatement\n";
    }

  for (const ClassDecl& classDecl : classDecls)
    {
      s << "\\par$\\yupielIndent\\yupielKeyword{class}\\yupielSpace" << MixfixModule::latexSort(classDecl.name.code(), flatModule);
      const char* sep = "\\yupielPipe";
      for (const AttributePair& p : classDecl.attributes)
	{
	  s << sep << Token::latexIdentifier(p.attributeName.code()) << ":";
	  latexType(s, p.type);
	  sep = "\\yupielComma";
	}
      s << "$\\yupielEndStatement\n";
    }

  for (const Vector<Token>& subclass : subclassDecls)
    {
      s << "\\par$\\yupielIndent\\yupielKeyword{" << ((subclass.size() <= 3) ? "subclass" : "subclasses") << "}";
      latexSortTokenVector(s, subclass);
      s << "$\\yupielEndStatement\n";
    }

  bool follow = false;
  Index nrOpDecls = opDecls.size();
  for (Index i = 0; i < nrOpDecls; ++i)
    {
      const OpDecl& opDecl = opDecls[i];
      Index defIndex = opDecl.defIndex;
      bool newFollow = (i + 1 < nrOpDecls) && (opDecls[i + 1].defIndex == defIndex);
      const OpDef& opDef = opDefs[defIndex];
      SymbolType st = opDef.symbolType;
      int basicType = st.getBasicType();
      //
      //	If we not a follow-on declaration, start a new line.
      //
      if (!follow)
	{
	  s << "\\par$\\yupielIndent\\yupielKeyword{";
	  if (basicType == SymbolType::VARIABLE)
	    s << "var";
	  else if (st.hasFlag(SymbolType::MSG_STATEMENT))
	    s << "msg";
	  else
	    s << "op";
	  s << (newFollow ? "s}" : "}");
	  s << "\\yupielSpace";
	}
      //
      //	Deal with variable/message/operator name.
      //
      int id = opDecl.prefixName.code();
      if (basicType == SymbolType::VARIABLE)
	{
	  //
	  //	We don't prettify variable names - they must remain single tokens.
	  //
	  s << Token::latexIdentifier(id);
	}
      else
	{
	  //
	  //	Check if we're on an ops/msgs line and need parens for multiple token op names.
	  //
	  bool multiDecl = follow || newFollow;
	  if (opDef.types.size() == 1 && (Token::auxProperty(id) == Token::AUX_STRUCTURED_SORT))
	    {
	      //
	      //	Not a variable, no arguments, and looks like a parameterized constant or constant message.
	      //
	      if (multiDecl)
		s << "\\yupielLeftParen";
	      s << flatModule->latexStructuredConstant(id);
	      if (multiDecl)
		s << "\\yupielRightParen";
	    }
	  else
	    {
	      //
	      //	Prettify op name, pass flags to detect an exposed colon, and for ops/msgs, multiple tokens.
	      //
	      s << MixfixModule::latexPrettyOpName(id, multiDecl ? (Token::EXPOSED_COLON | Token::MULTIPLE_TOKENS) : Token::EXPOSED_COLON);
	    }
	}
      follow = newFollow;
      if (follow)
	s << "\\yupielSpace";
      else
	{
	  latexOpDef(s, opDef);
	  s << "$\\yupielEndStatement\n";
	}
    }
  
  for (const StratDecl& sd : stratDecls)
    latexStratDecl(s, sd);
  
  for (const Vector<Token>& tokens : statements)
    {
      s << "\\par$\\yupielIndent\\yupielKeyword{" << tokens[0] << "}\\yupielSpace" <<
	MixfixModule::latexTokenVector(tokens, 1, tokens.size() - 1) << "$\\yupielEndStatement\n";
    }

  s << "\\par\\yupielKeyword{" << MixfixModule::moduleEndString(type) << "}\n";
}

void
SyntacticPreModule::latexOpDef(ostream&s, const OpDef& opDef)
{
  if (opDef.symbolType.getBasicType() == SymbolType::VARIABLE)
    {
      s << "\\yupielHasSort";
      latexType(s, opDef.types[0]);
    }
  else
    {
      Index nrArgs = opDef.types.size() - 1;
      if (nrArgs == 0)
	s << "\\yupielConstantDecl";
      else
	{
	  s << "\\yupielHasSort";
	  for (Index i = 0; i < nrArgs; ++i)
	    {
	      if (i > 0)
		s << "\\yupielSpace";
	      latexType(s, opDef.types[i]);
	    }
	  s << "\\yupielFunction";
	}
      latexType(s, opDef.types[nrArgs]);
      latexAttributes(s, opDef);
    }
}

void
SyntacticPreModule::latexAttributes(ostream& s, const OpDef& opDef)
{
  SymbolType st = opDef.symbolType;
  if (st.hasFlag(SymbolType::MSG_STATEMENT))
    {
      //
      //	msg statement implies msg and ctor so we don't want to print these attributes.
      //
      st.clearFlags(SymbolType::MESSAGE | SymbolType::CTOR);
    }
  if (!(st.hasFlag(SymbolType::ATTRIBUTES | SymbolType::CTOR | SymbolType::POLY | SymbolType::DITTO)) &&
      opDef.special.empty() && opDef.metadata == NONE)
    return;

  const char* space = "";
  s << "\\yupielSpace\\yupielLeftBracket";
  if (st.hasFlag(SymbolType::POLY))
    {
      s << "\\yupielKeyword{poly}\\yupielSpace\\yupielLeftParen";
      for (int i : opDef.polyArgs)
	{
	  if  (i != 0)
	    {
	      s << space << "\\yupielNumber{" << i << "}";
	      space = "\\yupielSpace";
	    }
	}
      if (opDef.polyArgs.contains(0))
	s << space << "\\yupielNumber{0}";
      s << "\\yupielRightParen";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::CTOR))
    {
      s << space << "\\yupielKeyword{ctor}";
      space = "\\yupielSpace";
    }
  //
  //	Theory attributes.
  //
  if (st.hasFlag(SymbolType::ASSOC))
    {
      s << space << "\\yupielKeyword{assoc}";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::COMM))
    {
      s << space << "\\yupielKeyword{comm}";
      space = "\\yupielSpace";
    }
  //
  //	Collapse axioms.
  //
  if (st.hasFlag(SymbolType::LEFT_ID | SymbolType::RIGHT_ID))
    {
      s << space;
      space = "\\yupielSpace";
      if (!(st.hasFlag(SymbolType::LEFT_ID)))
	s << "\\yupielKeyword{right}\\yupielSpace";
      else if (!(st.hasFlag(SymbolType::RIGHT_ID)))
	s << "\\yupielKeyword{left}\\yupielSpace";
      s << "\\yupielKeyword{id:}\\yupielSpace" << MixfixModule::latexTokenVector(opDef.identity, 0, opDef.identity.size() - 1);
    }
  if (st.hasFlag(SymbolType::IDEM))
    {
      s << space << "\\yupielKeyword{idem}";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::ITER))
    {
      s << space << "\\yupielKeyword{iter}";
      space = "\\yupielSpace";
    }
  //
  //	Module system attribute.
  //
  if (st.hasFlag(SymbolType::PCONST))
    {
      s << space << "\\yupielKeyword{pconst}";
      space = "\\yupielSpace";
    }
  //
  //	Object-oriented attributes.
  //
  if (st.hasFlag(SymbolType::OBJECT))
    {
      s << space << "\\yupielKeyword{obj}";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::MESSAGE))
    {
      s << space << "\\yupielKeyword{msg}";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::PORTAL))
    {
      s << space << "\\yupielKeyword{portal}";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::CONFIG))
    {
      s << space << "\\yupielKeyword{config}";
      space = "\\yupielSpace";
    }
  //
  //	Semantic attributes.
  //
  if (st.hasFlag(SymbolType::STRAT))
    {
      s << space << "\\yupielKeyword{strat}\\yupielSpace\\yupielLeftParen";
      space = "\\yupielSpace";
      const char* sep = "";
      for (int i : opDef.strategy)
	{
	  s << sep << "\\yupielNumber{" << i << "}";
	  sep = "\\yupielSpace";
	}
      s << "\\yupielRightParen";
    }
  if (st.hasFlag(SymbolType::MEMO))
    {
      s << space << "\\yupielKeyword{memo}";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::FROZEN))
    {
      s << space << "\\yupielKeyword{frozen}";
      space = "\\yupielSpace";
      if (!(opDef.frozen.empty()))
	{
	  s << "\\yupielSpace\\yupielLeftParen";
	  const char* sep = "";
	  for (int i : opDef.frozen)
	    {
	      s << sep << "\\yupielNumber{" << i << "}";
	      sep = "\\yupielSpace";
	    }
	  s << "\\yupielRightParen";
	}
    }
  //
  //	Syntactic attributes.
  //
  if (st.hasFlag(SymbolType::PREC))
    {
      s << space << "\\yupielKeyword{prec}\\yupielSpace\\yupielNumber{" << opDef.prec << "}";
      space = "\\yupielSpace";
    }
  if (st.hasFlag(SymbolType::GATHER))
    {
      s << space;
      space = "\\yupielSpace";
      MixfixModule::latexPrintGather(s, opDef.gather);
    }
  if (st.hasFlag(SymbolType::FORMAT))
    {
      s << space;
      space = "\\yupielSpace";
      MixfixModule::latexPrintFormat(s, opDef.format);
    }
  if (st.hasFlag(SymbolType::LATEX))
    {
      s << space;
      space = "\\yupielSpace";
      MixfixModule::latexPrintLatexMacro(s, opDef.latexMacro);
    }
  if (st.hasFlag(SymbolType::RPO))
    {
      s << space << "\\yupielKeyword{rpo}\\yupielSpace\\yupielNumber{" << opDef.rpo << "}";
      space = "\\yupielSpace";
    }
  if (opDef.metadata != NONE)
    {
      s << space << "\\yupielKeyword{metadata}\\yupielSpace" << MixfixModule::latexString(opDef.metadata);
      space = "\\yupielSpace";
    }
  if (!(opDef.special.empty()))
    {
      s << space << "\\yupielKeyword{special}\\yupielSpace\\yupielLeftParen";
      space = "\\yupielSpace";
      if (getOwner()->getPrintFlag(Interpreter::PRINT_HOOKS))
	{
	  for (const Hook& h : opDef.special)
	    {
	      static const char* hookTypes[] = {"id-hook", "op-hook", "term-hook"};
	      s << "\\newline\\yupielKeyword{" << hookTypes[h.type] << "}\\yupielSpace\\yupielSymbolic{" << Token::latexName(h.name) << "}";
	      if (!(h.details.empty()))
		{
		  s << "\\yupielSpace\\yupielLeftParen" <<
		    MixfixModule::latexTokenVector(h.details, 0, h.details.size() - 1) <<
		    "\\yupielRightParen";
		}
	    }
	}
      else
	s << "\\yupielEllipsis";
      s << "\\yupielRightParen";
    }
  //
  //	Misc attributes.
  //
  if (st.hasFlag(SymbolType::DITTO))
    s << space << "\\yupielKeyword{ditto}";
  s << "\\yupielRightBracket";
}

void
SyntacticPreModule::latexStratDecl(ostream& s, const StratDecl& stratDecl)
{
  s << "\\par$\\yupielIndent\\yupielKeyword{strat" << pluralize(stratDecl.names.size()) << "}";
  for (const Token& t : stratDecl.names)
    s << "\\yupielSpace" << Token::latexIdentifier(t.code());
  Index arity = stratDecl.types.size() - 1;
  if (arity > 0)
    {
      s << "\\yupielHasSort";
      for (Index i = 0; i < arity; ++i)
	{
	  s << (i == 0 ? "" : "\\yupielSpace");
	  latexType(s, stratDecl.types[i]);
	}
    }
  s << "\\yupielStratAt";
  latexType(s, stratDecl.types[arity]);
  
  if (stratDecl.metadata != NONE)
    {
      s << "\\yupielSpace\\yupielLeftBracket\\yupielKeyword{metadata}\\yupielSpace" <<
	MixfixModule::latexString(stratDecl.metadata) << "\\yupielRightBracket";
    }
  s << "$\\yupielEndStatement\n";
}
