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
//	LaTeX pretty printer for modules and parts thereof.
//

void
VisibleModule::latexPrintConditionFragment(ostream& s, const ConditionFragment* c)
{
  if (const EqualityConditionFragment* e = dynamic_cast<const EqualityConditionFragment*>(c))
    {
      latexPrettyPrint(s, e->getLhs());
      s << "\n\\yupielEquals\n";
      latexPrettyPrint(s, e->getRhs(), true);  // assume lhs established the kind
    }
  else if (const SortTestConditionFragment* t = dynamic_cast<const SortTestConditionFragment*>(c))
    {
      latexPrettyPrint(s, t->getLhs(), true);  // assume sort will establish the kind
      s << "\n\\yupielHasSort\n" << latexType(t->getSort());
    }
  else if(const AssignmentConditionFragment* a = dynamic_cast<const AssignmentConditionFragment*>(c))
    {
      latexPrettyPrint(s, a->getLhs());
      s << "\n\\yupielAssign\n";
      latexPrettyPrint(s, a->getRhs(), true);  // assume lhs established the kind
    }
  else if(const RewriteConditionFragment* r = dynamic_cast<const RewriteConditionFragment*>(c))
    {
      latexPrettyPrint(s, r->getLhs());
      s << "\n\\yupielRewritesTo\n";
      latexPrettyPrint(s, r->getRhs(), true);  // assume lhs established the kind
    }
  else
    CantHappen("bad condition fragment");
}

void
VisibleModule::latexPrintCondition(ostream& s, const Vector<ConditionFragment*>& condition)
{
  int nrFragments = condition.length();
  for (int i = 0; i < nrFragments; )
    {
      latexPrintConditionFragment(s, condition[i]);
      ++i;
      if (i < nrFragments)
	s << "\\yupielConjunction\n";
    }
}

void
VisibleModule::latexPrintCondition(ostream& s, const PreEquation* pe)
{
  s << "\n\\yupielSpace\\yupielKeyword{if}\\yupielSpace";
  latexPrintCondition(s, pe->getCondition());
}

void
VisibleModule::latexPrintAttributes(ostream& s,
				    const PreEquation* pe,
				    int metadata,
				    const PrintAttribute* printAttribute,
				    bool owise,
				    bool variant,
				    bool narrowing,
				    bool extension) const
{
  //
  //	For statement attributes.
  //
  int label = owner->getPrintFlag(Interpreter::PRINT_LABEL_ATTRIBUTE) ? pe->getLabel().id() : NONE;
  bool nonexec = pe->isNonexec();
  if (!nonexec && !owise && !variant && !narrowing && label == NONE && metadata == NONE && printAttribute == 0)
    return;

  s << "\\yupielSpace\\yupielLeftBracket";
  const char* space = "";
  if (nonexec)
    {
      s << "\\yupielKeyword{nonexec}";
      space = "\\yupielSpace";
    }
  if (owise)
    {
      s << space << "\\yupielKeyword{owise}";
      space = "\\yupielSpace";
    }
  if (variant)
    {
      s << space << "\\yupielKeyword{variant}";
      space = "\\yupielSpace";
    }
  if (narrowing)
    {
      s << space << "\\yupielKeyword{narrowing}";
      space = "\\yupielSpace";
    }
  if (extension)
    {
      s << space << "\\yupielKeyword{extension}";
      space = "\\yupielSpace";
    }
  if (label != NONE)
    {
      s << space << "\\yupielKeyword{label}\\yupielSpace\\yupielLabel{" << Token::latexName(label) << "}";
      space = "\\yupielSpace";
    }
  if (metadata != NONE)
    {
      s << space << "\\yupielKeyword{metadata}\\yupielSpace" << latexString(metadata);
      space = "\\yupielSpace";
    }
  if (printAttribute != 0)
    {
      s << space;
      printAttribute->latexPrint(s, *pe);
    }
  s << "\\yupielRightBracket";
}

void
VisibleModule::latexPrintMembershipAxiom(ostream& s, const char* indent, const SortConstraint* mb) const
{
  s << "\\par$" << indent <<  (mb->hasCondition() ? "\\yupielKeyword{cmb}" : "\\yupielKeyword{mb}");
  s << "\\yupielSpace";
  int label = owner->getPrintFlag(Interpreter::PRINT_LABEL_ATTRIBUTE) ? NONE : mb->getLabel().id();
  if (label != NONE)
    s << "\\yupielPrefixLabel{" << Token::latexName(label) << "}\\yupielSpace";
  latexPrettyPrint(s, mb->getLhs(), true);  // we assume the sort will provide the lhs kind
  s << "\\yupielHasSort" << latexType(mb->getSort());
  if (mb->hasCondition())
    latexPrintCondition(s, mb);
  latexPrintAttributes(s,
		       mb,
		       getMetadata(MetadataStore::MEMB_AX, mb),
		       getPrintAttribute(MetadataStore::MEMB_AX, mb),
		       false,
		       false,
		       false,
		       false);
  s << "$\\yupielEndStatement\n";
}

void
VisibleModule::latexShowMbs(ostream& s, const char* indent, bool all) const
{
  const Vector<SortConstraint*>& mbs = getSortConstraints();
  Index nrMbs = all ? mbs.size() : getNrOriginalMembershipAxioms();
  for (Index i = 0; i < nrMbs; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      latexPrintMembershipAxiom(s, indent, mbs[i]);
    }
}

void
VisibleModule::latexPrintEquation(ostream& s, const char* indent, const Equation* eq) const
{
  s << "\\par$" << indent <<  (eq->hasCondition() ? "\\yupielKeyword{ceq}" : "\\yupielKeyword{eq}");
  s << "\\yupielSpace";
  int label = owner->getPrintFlag(Interpreter::PRINT_LABEL_ATTRIBUTE) ? NONE : eq->getLabel().id();
  if (label != NONE)
    s << "\\yupielPrefixLabel{" << Token::latexName(label) << "}\\yupielSpace";
  latexPrettyPrint(s, eq->getLhs());
  s << "\\yupielEquals";
  latexPrettyPrint(s, eq->getRhs(), true);  // we assume lhs is disambiguated and provides the rhs kind
  if (eq->hasCondition())
    latexPrintCondition(s, eq);
  latexPrintAttributes(s,
		       eq,
		       getMetadata(MetadataStore::EQUATION, eq),
		       getPrintAttribute(MetadataStore::EQUATION, eq),
		       eq->isOwise(),
		       eq->isVariant(),
		       false,
		       eq->isExtension());
  s << "$\\yupielEndStatement\n";
}

void
VisibleModule::latexShowEqs(ostream& s, const char* indent, bool all) const
{
  const Vector<Equation*>& equations = getEquations();
  Index nrEquations = all ? equations.size() : getNrOriginalEquations();
  for (Index i = 0; i < nrEquations; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      latexPrintEquation(s, indent, equations[i]);
    }
}

void
VisibleModule::latexPrintRule(ostream& s, const char* indent, const Rule* rl) const
{
  if (indent)
    s << "\\par$" << indent;
  s <<  (rl->hasCondition() ? "\\yupielKeyword{crl}" : "\\yupielKeyword{rl}");
  s << "\\yupielSpace";
  int label = owner->getPrintFlag(Interpreter::PRINT_LABEL_ATTRIBUTE) ? NONE : rl->getLabel().id();
  if (label != NONE)
    s << "\\yupielPrefixLabel{" << Token::latexName(label) << "}\\yupielSpace";
  latexPrettyPrint(s, rl->getLhs());
  s << "\\yupielRewritesTo";
  latexPrettyPrint(s, rl->getRhs(), true);  // we assume lhs is disambiguated and provides the rhs kind
  if (rl->hasCondition())
    latexPrintCondition(s, rl);
  latexPrintAttributes(s,
		       rl,
		       getMetadata(MetadataStore::RULE, rl),
		       getPrintAttribute(MetadataStore::RULE, rl),
		       false,
		       false,
		       rl->isNarrowing(),
		       rl->isExtension());
  if (indent)
    s << "$";
  s << "\\yupielEndStatement\n";
}

void
VisibleModule::latexShowRls(ostream& s, const char* indent, bool all) const
{
  const Vector<Rule*>& rules = getRules();
  Index nrRules = all ? rules.size() : getNrOriginalRules();
  for (Index i = 0; i < nrRules; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      latexPrintRule(s, indent, rules[i]);
    }
}

void
VisibleModule::latexPrintStrategyDecl(ostream& s, const char* indent, const RewriteStrategy* rs) const
{
  if (indent)
    s << "\\par$" << indent;
  s << "\\yupielKeyword{strat}\\yupielSpace" << Token::latexIdentifier(rs->id());
  const Vector<Sort*>& domain = rs->getDomain();
  int arity = rs->arity();
  if (arity > 0)
    {
      s << "\\yupielHasSort";
      for (Index i = 0; i < arity; ++i)
	s << (i == 0 ? "" : "\\yupielSpace") <<  latexType(domain[i]) << ' ';
    }
  s << "\\yupielStratAt" << latexType(rs->getSubjectSort());
  int metadata = getMetadata(MixfixModule::STRAT_DECL, rs);
  if (metadata != NONE)
    {
      s << "\\yupielSpace\\yupielLeftBracket\\yupielKeyword{metadata}\\yupielSpace" <<
	latexString(metadata) << "\\yupielRightBracket";
    }
  if (indent)
    s << "$";
  s << "\\yupielEndStatement\n";
}

void
VisibleModule::latexShowStrats(ostream& s, const char* indent, bool all)
{
  const Vector<RewriteStrategy*>& strategies = getStrategies();
  Index nrStrategies = strategies.size();
  Index start = all ? 0 : getNrImportedStrategies();
  for (Index i = start; i < nrStrategies; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
       return;
      latexPrintStrategyDecl(s, indent, strategies[i]);
    }
}

void
VisibleModule::latexPrintStrategyDefinition(ostream& s, const char* indent, const StrategyDefinition* e) const
{
  s << "\\par$" << indent << (e->hasCondition() ? "\\yupielKeyword{csd}" : "\\yupielKeyword{sd}") << "\\yupielSpace";
  latexPrintStrategyTerm(s, e->getStrategy(), e->getLhs());
  s << "\\yupielAssign";
  latexPrintStrategy(s, e->getRhs());
  if (e->hasCondition())
    latexPrintCondition(s, e);
  latexPrintAttributes(s, e, getMetadata(MetadataStore::STRAT_DEF, e), 0);
  s << "$\\yupielEndStatement\n";
}

void
VisibleModule::latexShowSds(ostream& s, const char* indent, bool all)
{
  const Vector<StrategyDefinition*>& defs = getStrategyDefinitions();
  Index nrDefs = all ? defs.size() : getNrOriginalStrategyDefinitions();
  for (Index i = 0; i < nrDefs; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      latexPrintStrategyDefinition(s, indent, defs[i]);
    }
}

void
VisibleModule::latexShowImports(ostream& s) const
{
  int nrImports = getNrImports();
  for (int i = 0; i < nrImports; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      s << "\\par$\\yupielIndent\\yupielKeyword{"<< importModeString(getImportMode(i)) << "}\\yupielSpace" <<
	getImportedModule(i)->latexModuleExpression() <<"$\\yupielEndStatement\n";
    }
}

void
VisibleModule::latexShowSorts(ostream& s, bool all) const
{
  if (UserLevelRewritingContext::interrupted())
    return;
  Index begin = all ? 0 : getNrImportedSorts();
  Index end =  getNrUserSorts();
  Index nrSorts = end - begin;
  if (nrSorts > 0)
    {
      const Vector<Sort*>& sorts = getSorts();
      s << "\\par$\\yupielIndent\\yupielKeyword{sort" << pluralize(nrSorts) << "}"; 
       for (Index i = begin; i < end; ++i)
	 s << "\\yupielSpace" << latexType(sorts[i]);
      s << "$\\yupielEndStatement\n";
    }
}

void
VisibleModule::latexShowSubsorts(ostream& s, bool all) const
{
  const Vector<Sort*>& sorts = getSorts();
  Index nrUserSorts =  getNrUserSorts();
  for (Index i = 0; i < nrUserSorts; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      Index begin = all ? 0 : getNrImportedSubsorts(i);
      const Sort* sort = sorts[i];
      const Vector<Sort*>& subsorts = sort->getSubsorts();
      Index end = subsorts.size();
      Index nrSubsorts = end - begin;
      if (nrSubsorts > 0)
	{
	  s << "\\par$\\yupielIndent\\yupielKeyword{subsort" << pluralize(nrSubsorts) << "}";
	  for (Index j = begin; j < end; ++j)
	    s << "\\yupielSpace" << latexType(subsorts[j]);
	  s << "\\yupielSpace\\yupielLessThan\\yupielSpace" << latexType(sort) << "$\\yupielEndStatement\n";
	}
    }
}

void
VisibleModule::latexShowVars(ostream& s, const char* indent) const
{
  const AliasMap& variableAliases = getVariableAliases();
  if (owner->getPrintFlag(Interpreter::PRINT_COMBINE_VARS))
    {
      map<int, Vector<int>> reverseMap;
      for (const auto& p : variableAliases)
	reverseMap[p.second->getIndexWithinModule()].push_back(p.first);

      const Vector<Sort*>& sorts = getSorts();
      for (const auto& p : reverseMap)
	{
	  s << "\\par$" << indent << "\\yupielKeyword{var" << pluralize(p.second.size()) << "}";
	  for (int v : p.second)
	    s << "\\yupielSpace" << Token::latexIdentifier(v);
	  s << "\\yupielHasSort" << latexType(sorts[p.first]) << "$\\yupielEndStatement\n";
	}
    }
  else
    {
      for (const auto& p : variableAliases)
	{
	  if (UserLevelRewritingContext::interrupted())
	    return;
	  s << "\\par$" << indent << "\\yupielKeyword{var}\\yupielSpace" << Token::latexIdentifier(p.first) << "\\yupielHasSort" <<
	    latexType(p.second) << "$\\yupielEndStatement\n";
	}
    }
}

void
VisibleModule::latexShowDecls(ostream& s, const char* indent, Index index, bool all)
{
  //
  //	Show all the declarations for symbol indexed by index.
  //
  Symbol* symbol = getSymbols()[index];
  int id = symbol->id();
  Index begin = all ? 0 : getNrImportedDeclarations(index);
  Index end = getNrUserDeclarations(index);
  Assert(end > 0, "op " << symbol << " has no declarations");
  const Vector<OpDeclaration>& opDecls = symbol->getOpDeclarations();

  int nrArgs = symbol->arity();
  for (Index i = begin; i < end; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      const Vector<Sort*>& dec = opDecls[i].getDomainAndRange();
      s << "\\par$" << indent << "\\yupielKeyword{op}\\yupielSpace";
      if (nrArgs == 0)
	{
	  s << ((Token::auxProperty(id) == Token::AUX_STRUCTURED_SORT) ? latexStructuredConstant(id) :
		latexPrettyOpName(id, Token::EXPOSED_COLON)) << "\\yupielConstantDecl";
	}
      else
	{
	  s << latexPrettyOpName(id, Token::EXPOSED_COLON) << "\\yupielHasSort";
	  for (Index j = 0; j < nrArgs; ++j)
	    s << (j == 0 ? "" : "\\yupielSpace") << latexType(dec[j]);
	  s << "\\yupielFunction";
	}
       s << latexType(dec[nrArgs]);
      latexShowAttributes(s, symbol, i);
      s << "$\\yupielEndStatement\n";
    }
}

void
VisibleModule::latexShowOps(ostream& s, const char* indent, bool all)
{
  Index end = getNrUserSymbols();
  for (Index i = 0; i < end; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      latexShowDecls(s, indent, i, all);
    }
}

void
VisibleModule::latexShowPolymorphDecl(ostream& s, const char* indent, Index index)
{
  s << "\\par$" << indent << "\\yupielKeyword{op}\\yupielSpace";
  const Vector<Sort*>& domainAndRange = getPolymorphDomainAndRange(index);
  int nrArgs = domainAndRange.length() - 1;
  int id = getPolymorphName(index).code();
  if (nrArgs == 0)
    {
      s << ((Token::auxProperty(id) == Token::AUX_STRUCTURED_SORT) ? latexStructuredConstant(id) :
	    latexPrettyOpName(id, Token::EXPOSED_COLON)) << "\\yupielConstantDecl";
    }
  else
    {
      s << latexPrettyOpName(id, Token::EXPOSED_COLON) << "\\yupielHasSort";
      for (int i = 0; i < nrArgs; ++i)
	{
	  s << (i == 0 ? "" : "\\yupielSpace");
	  if (Sort* sort = domainAndRange[i])
	    s << latexType(sort);
	  else
	    s << "\\yupielSort{Universal}";
	}
      s << "\\yupielFunction";
    }
  if (Sort* sort = domainAndRange[nrArgs])
    s << latexType(sort);
  else
    s << "\\yupielSort{Universal}";
  
  s << "\\yupielSpace\\yupielLeftBracket\\yupielKeyword{poly}\\yupielSpace\\yupielLeftParen";
  const char* sep = "";
  for (int i = 0; i < nrArgs; ++i)
    {
      if (domainAndRange[i] == 0)
	{
	  s << sep << "\\yupielNumber{" << i + 1 << "}";
	  sep = "\\yupielSpace";
	}
    }
  if (domainAndRange[nrArgs] == 0)
    s << sep << "\\yupielNumber{0}";
  s << "\\yupielRightParen";
  latexShowPolymorphAttributes(s, index);
  s << "\\yupielRightBracket$\\yupielEndStatement\n";
}

void
VisibleModule::latexShowPolymorphs(ostream& s, const char* indent, bool all)
{
  Index nrPolymorphs = getNrPolymorphs();
  Index begin = all ? 0 : getNrImportedPolymorphs();
  for (Index i = begin; i < nrPolymorphs; ++i)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      latexShowPolymorphDecl(s, indent, i);
    }
}

void
VisibleModule::latexShowModule(ostream& s, bool all)
{
  s << "\\par\\yupielKeyword{" << moduleTypeString(getModuleType()) << "}\\yupielSpace" <<
   "\\yupielModule{" << Token::latexName(id()) << "}";
  int nrParameters = getNrParameters();
  if (nrParameters > 0)
    {
      s << "$\\yupielLeftBrace\\yupielParameter{" << Token::latexName(getParameterName(0)) << "}\\yupielParameterColon" <<
	getParameterTheory(0)->latexModuleExpression();
      for (int i = 1; i < nrParameters; ++i)
	{
	  s << "\\yupielComma\\yupielParameter{" << Token::latexName(getParameterName(i)) << "}\\yupielParameterColon" <<
	    getParameterTheory(i)->latexModuleExpression();
	}
      s << "\\yupielRightBrace$";
    }
  s << "\\yupielSpace\\yupielKeyword{is}\n";
  if (!all)
    latexShowImports(s);
  
  latexShowSorts(s, all);
  latexShowSubsorts(s, all);
  latexShowPolymorphs(s, "\\yupielIndent", all);
  latexShowOps(s, "\\yupielIndent", all);
  latexShowVars(s, "\\yupielIndent");
  latexShowMbs(s, "\\yupielIndent", all);
  latexShowEqs(s, "\\yupielIndent", all);
  latexShowRls(s, "\\yupielIndent", all);
  latexShowStrats(s, "\\yupielIndent", all);
  latexShowSds(s, "\\yupielIndent", all);
  if (UserLevelRewritingContext::interrupted())
    return;
  s << "\\par\\yupielKeyword{" << moduleEndString(getModuleType()) << "}\n";
}

void
VisibleModule::latexShowSortsAndSubsorts(ostream& s) const
{
  const Vector<Sort*>& sorts = getSorts();
  Index nrUserSorts =  getNrUserSorts();
  if (nrUserSorts == 0)
    return;
  //
  //	This makes wrapped lines ugly but hanging indentation confuses the tabto package causing overstriking
  //	so we have to disable it. Alternatives such as longtable just truncate lines.
  //
  s << "\\hangindent=0pt\n";
  //
  //	Choose some tab positions.
  //
  s << "\\TabPositions{8ex,16ex,24ex,32ex,40ex,48ex}\n";
  for (Index i = 0; i < nrUserSorts; i++)
    {
      if (UserLevelRewritingContext::interrupted())
	return;
      const Sort* sort = sorts[i];
      s << "\\par\\yupielKeyword{sort} " << latexType(sort) << "\\yupielEndStatement\\ \\ \\tab";
      
      Index index = sort->index();
      const ConnectedComponent* c = sort->component();
      Index nrComponentSorts = c->nrSorts();
      Index nrSupersorts = 0;
      for (Index j = 1; j < index; ++j)
	{
	  if (leq(sort, j))
	    ++nrSupersorts;
	}
      Index nrSubsorts = 0;
      for (Index j = index + 1; j < nrComponentSorts; ++j)
	{
	  if (leq(j, sort))
	    ++nrSubsorts;
	}

      Index nrComparableSorts = nrSubsorts + nrSupersorts;
      if (nrComparableSorts > 0)
	{
	  s << "$\\yupielKeyword{subsort" << pluralize(nrComparableSorts) << "}";
	  if (nrSubsorts > 0)
	    {
	      for (Index j = nrComponentSorts - 1; j > index ; --j)
		{
		  const Sort* sort2 = c->sort(j);
		  if (leq(sort2, sort))
		    s << "\\yupielSpace" << latexType(sort2);
		}
	      s << "\\yupielSpace\\yupielLessThan";
	    }
	  s << "\\yupielSpace\\color{magenta}" << latexType(sort) << "\\color{black}";
	  if (nrSupersorts > 0)
	    {
	      s << "\\yupielSpace\\yupielLessThan";
	      for (Index j = index - 1; j > 0; --j)
		{
		  const Sort* sort2 = c->sort(j);
		  if (leq(sort, sort2))
		    s << "\\yupielSpace" << latexType(sort2);
		}
	    }
	  s << "$\\yupielEndStatement";
	}
      s << "\\\\\n";
    }
}

void
VisibleModule::latexShowAttributes(ostream& s, Symbol* symbol, Index opDeclIndex)
{
  Vector<int> gather;
  getGather(symbol, gather);  // there will be a gather whenever there is mixfix syntax and args
  Index gatherLength = gather.size();
  SymbolType st = getSymbolType(symbol);
  const OpDeclaration& decl = symbol->getOpDeclarations()[opDeclIndex];
  bool ctor = decl.isConstructor();
  int metadata = getMetadata(symbol, opDeclIndex);

  if (gatherLength == 0 &&
      st.getBasicType() == SymbolType::STANDARD &&
      !(st.hasFlag(SymbolType::ATTRIBUTES)) &&
      !ctor &&
      metadata == NONE)
    return;  // no attributes;

  s << "\\yupielSpace\\yupielLeftBracket";
  const char* space = "";
  if (ctor)
    {
      s << "\\yupielKeyword{ctor}";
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
  if (st.hasFlag(SymbolType::LEFT_ID | SymbolType::RIGHT_ID))
    {
      s << space;
      space = "\\yupielSpace";
      if (!(st.hasFlag(SymbolType::LEFT_ID | SymbolType::COMM)))
	s << "\\yupielKeyword{right}\\yupielSpace";
      else if (!(st.hasFlag(SymbolType::RIGHT_ID | SymbolType::COMM)))
	s << "\\yupielKeyword{left}\\yupielSpace";
      s << "\\yupielKeyword{id:}\\yupielSpace";
      Term* id = safeCast(BinarySymbol*, symbol)->getIdentity();
      if (id != 0)
	latexPrettyPrint(s, id, true);  // we assume range kind is known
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
  const Vector<int>& strat = symbol->getStrategy();
  Index stratLen = strat.size();
  if (stratLen > 0)
    {
      s << space << "\\yupielKeyword{strat}\\yupielSpace\\yupielLeftParen";
      space = "\\yupielSpace";
      for (int k = 0; k < stratLen; ++k)
	{
	  s << "\\yupielNumber{" << strat[k] << "}";
	  if (k + 1 < stratLen)
	    s << "\\yupielSpace";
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
      s << space << "\\yupielKeyword{frozen}\\yupielSpace\\yupielLeftParen";
      space = "\\yupielSpace";
      const NatSet& frozen = symbol->getFrozen();
      const NatSet::const_iterator e = frozen.end();
      for (NatSet::const_iterator i = frozen.begin();;)
	{
	  s << "\\yupielNumber{" << *i + 1 << "}";
	  if (++i == e)
	    break;
	  s << "\\yupielSpace";
	}
      s << "\\yupielRightParen";
    }
  //
  //	Syntactic attributes.
  //
  if (st.hasFlag(SymbolType::PREC | SymbolType::GATHER) || gatherLength > 0)
    {
      s << space << "\\yupielKeyword{prec}\\yupielSpace\\yupielNumber{" << getPrec(symbol) << "}";
      space = "\\yupielSpace";
      if (gatherLength > 0)
	{
	  s << space;
	  latexPrintGather(s, gather);
	}
    }
  if (st.hasFlag(SymbolType::FORMAT))
    {
      s << space;
      space = "\\yupielSpace";
      latexPrintFormat(s, getFormat(symbol));
    }
  if (st.hasFlag(SymbolType::LATEX))
    {
      s << space;
      space = "\\yupielSpace";
      MixfixModule::latexPrintLatexMacro(s, getLatexMacro(symbol));
    }
  if (st.hasFlag(SymbolType::RPO))
    {
      s << space << "\\yupielKeyword{rpo}\\yupielSpace\\yupielNumber{" << getRpo(symbol) << "}";
      space = "\\yupielSpace";
    }
  if (metadata != NONE)
    {
      s << space << "\\yupielKeyword{metadata}\\yupielSpace" << latexString(metadata);
      space = "\\yupielSpace";
    }
  if (st.hasSpecial())
    {
      s << space << "\\yupielKeyword{special}\\yupielSpace\\yupielLeftParen";
      if (owner->getPrintFlag(Interpreter::PRINT_HOOKS))
	{
	  Vector<const char*> purposes;
	  {
	    //
	    //	id-hooks
	//
	    Vector<Vector<const char*> > data;
	    getDataAttachments(symbol, decl.getDomainAndRange(), purposes, data);
	    Index nrHooks = purposes.size();
	    for (Index i = 0; i < nrHooks; ++i)
	      {
		s << "\\newline\\yupielKeyword{id-hook}\\yupielSpace" << "\\yupielSymbolic{" <<
		  Token::latexName(purposes[i]) << "}";
		const Vector<const char*>& items = data[i];
		Index nrItems = items.size();
		if (nrItems > 0)
		  {
		    for (Index j = 0; j < nrItems; ++j)
		      s << ((j == 0) ? "\\yupielSpace\\yupielLeftParen" : "\\yupielSpace") <<
			"\\yupielSymbolic{" << Token::latexName(items[j]) << "}";
		    s << "\\yupielRightParen";
		  }
		s << "\n";
	      }
	  }
	  purposes.clear();
	  {
	    //
	    //	op-hooks
	    //
	    Vector<Symbol*> symbols;
	    getSymbolAttachments(symbol, purposes, symbols);
	    Index nrHooks = purposes.size();
	    for (Index i = 0; i < nrHooks; ++i)
	      {
		Symbol* op = symbols[i];
		int id = op->id();
		const Vector<Sort*>& domainAndRange = op->getOpDeclarations()[0].getDomainAndRange();
		Index nrSorts = domainAndRange.size() - 1;
		s << "\\newline\\yupielKeyword{op-hook}\\yupielSpace" << "\\yupielSymbolic{" <<
		  Token::latexName(purposes[i]) << "}\\yupielSpace\\yupielLeftParen" <<
		  (nrSorts == 0 ? latexConstant(id, this, Token::BARE_COLON) : latexPrettyOpName(id, Token::BARE_COLON)) <<
		  "\\yupielSpace\\yupielHasSort\\yupielSpace";
		for (Index j = 0; j < nrSorts; ++j)
		  {
		    Sort* sort = domainAndRange[j];
		    if (sort->index() == Sort::KIND)
		      sort = sort->component()->sort(1);
		    s << "\\yupielSort{" << Token::latexName(sort->id()) << "}\\yupielSpace";
		  }
		Sort* sort = domainAndRange[nrSorts];
		if (sort->index() == Sort::KIND)
		  sort = sort->component()->sort(1);
		s << "\\yupielPartialFunction\\yupielSpace\\yupielSort{" << Token::name(sort->id()) <<
		  "}\\yupielRightParen\n";
	      }
	  }
	  purposes.clear();
	  {
	    //
	    //	term hooks
	    //
	    Vector<Term*> terms;
	    getTermAttachments(symbol, purposes, terms);
	    Index nrHooks = purposes.size();
	    for (Index i = 0; i < nrHooks; ++i)
	      {
		s << "\\newline\\yupielKeyword{term-hook}\\yupielSpace" << "\\yupielSymbolic{" <<
		  Token::latexName(purposes[i]) << "}\\yupielSpace\\yupielLeftParen";
		latexPrettyPrint(s, terms[i]);
		s << "\\yupielRightParen\n";
	      }
	  }
	}
      else
	s << "\\yupielEllipsis";
      s << "\\yupielRightParen";
    }
  s << "\\yupielRightBracket";
}

void
VisibleModule::latexShowPolymorphAttributes(ostream& s, int index)
{
  SymbolType st = getPolymorphType(index);
  if (st.hasFlag(SymbolType::CTOR))
    s << "\\yupielSpace\\yupielKeyword{ctor}";
  //
  //	Theory attributes.
  //
  if (st.hasFlag(SymbolType::ASSOC))
    s << "\\yupielSpace\\yupielKeyword{assoc}";
  if (st.hasFlag(SymbolType::COMM))
    s << "\\yupielSpace\\yupielKeyword{comm}";
  if (st.hasFlag(SymbolType::LEFT_ID | SymbolType::RIGHT_ID))
    {
      s << "\\yupielSpace";
      if (!(st.hasFlag(SymbolType::LEFT_ID | SymbolType::COMM)))
	s << "\\yupielKeyword{right}\\yupielSpace";
      else if (!(st.hasFlag(SymbolType::RIGHT_ID | SymbolType::COMM)))
	s << "\\yupielKeyword{left}\\yupielSpace";
      s << "\\yupielKeyword{id:}\\yupielSpace";
      Term* id = getPolymorphIdentity(index);
      if (id != 0)
	latexPrettyPrint(s, id, true);  // we assume range kind is known
    }
  if (st.hasFlag(SymbolType::IDEM))
    s << "\\yupielSpace\\yupielKeyword{idem}";
  if (st.hasFlag(SymbolType::ITER))
    s << "\\yupielSpace\\yupielKeyword{iter}";
  if (st.hasFlag(SymbolType::PCONST))
    s << "\\yupielSpace\\yupielKeyword{pconst}";
  //
  //	Object-oriented attributes.
  //
  if (st.hasFlag(SymbolType::OBJECT))
    s << "\\yupielSpace\\yupielKeyword{obj}";
  if (st.hasFlag(SymbolType::MESSAGE))
    s << "\\yupielSpace\\yupielKeyword{msg}";
  if (st.hasFlag(SymbolType::PORTAL))
    s << "\\yupielSpace\\yupielKeyword{portal}";
  if (st.hasFlag(SymbolType::CONFIG))
    s << "\\yupielSpace\\yupielKeyword{config}";
  //
  //	Semantic attributes.
  //
  const Vector<int>& strat = getPolymorphStrategy(index);
  Index stratLen = strat.size();
  if (stratLen > 0)
    {
      s << "\\yupielSpace\\yupielKeyword{strat}\\yupielSpace\\yupielLeftParen";
      for (int k = 0; k < stratLen; ++k)
	{
	  s << "\\yupielNumber{" << strat[k] << "}";
	  if (k + 1 < stratLen)
	    s << "\\yupielSpace";
	}
      s << "\\yupielRightParen";
    }
  if (st.hasFlag(SymbolType::MEMO))
    s << "\\yupielSpace\\yupielKeyword{memo}";
  if (st.hasFlag(SymbolType::FROZEN))
    {
      s << "\\yupielSpace\\yupielKeyword{frozen}\\yupielSpace\\yupielLeftParen";
      const NatSet& frozen = getPolymorphFrozen(index);
      const NatSet::const_iterator e = frozen.end();
      for (NatSet::const_iterator i = frozen.begin();;)
	{
	  s << "\\yupielNumber{" << *i + 1 << "}";
	  if (++i == e)
	    break;
	  s << "\\yupielSpace";
	}
      s << "\\yupielRightParen";
    }
  //
  //	Syntactic attributes.
  //
  Vector<int> gather;
  getPolymorphGather(index, gather);
  int gatherLength = gather.length();
  if (st.hasFlag(SymbolType::PREC | SymbolType::GATHER) || gatherLength > 0)
    {
      s << "\\yupielSpace\\yupielKeyword{prec}\\yupielSpace\\yupielNumber{" << getPolymorphPrec(index) << "}";
      if (gatherLength > 0)
	{
	  s << "\\yupielSpace";
	  latexPrintGather(s, gather);
	}
    }
  if (st.hasFlag(SymbolType::FORMAT))
    {
      s << "\\yupielSpace";
      latexPrintFormat(s, getPolymorphFormat(index));
    }
  if (st.hasFlag(SymbolType::LATEX))
    {
      s << "\\yupielSpace";
      latexPrintLatexMacro(s, getPolymorphLatexMacro(index));
    }
  if (st.hasFlag(SymbolType::RPO))
    s << "\\yupielSpace\\yupielKeyword{rpo}\\yupielSpace\\yupielNumber{" << getPolymorphRpo(index) << "}";
  int metadata = getPolymorphMetadata(index);
  if (metadata != NONE)
    s << "\\yupielSpace\\yupielKeyword{metadata}\\yupielSpace" << latexString(metadata);

  if (st.hasSpecial())
    {
      s << "\\yupielSpace\\yupielKeyword{special}\\yupielSpace\\yupielLeftParen";
      if (owner->getPrintFlag(Interpreter::PRINT_HOOKS))
	{
	  int purpose;
	  {
	    //
	    //	id-hooks
	    //
	    Vector<int> items;
	    for (int i = 0; getPolymorphDataAttachment(index, i, purpose, items); ++i)
	      {
		s << "\\newline\\yupielKeyword{id-hook}\\yupielSpace" << "\\yupielSymbolic{" <<
		  Token::latexName(purpose) << "}";
		Index nrItems = items.size();
		if (nrItems > 0)
		  {
		    for (Index j = 0; j < nrItems; ++j)
		      {
			s << ((j == 0) ? "\\yupielSpace\\yupielLeftParen" : "\\yupielSpace") << "\\yupielSymbolic{"
			  << Token::latexName(items[j]) << "}";
		      }
		    s << "\\yupielRightParen";
		  }
		s << "\n";
	      }
	  }
	  {
	    //
	    //	op-hooks
	    //
	    Symbol* op;
	    for (int i = 0; getPolymorphSymbolAttachment(index, i, purpose, op); ++i)
	      {
		int id = op->id();
		const Vector<Sort*>& domainAndRange = op->getOpDeclarations()[0].getDomainAndRange();
		int nrSorts = domainAndRange.length() - 1;
		s << "\\newline\\yupielKeyword{op-hook}\\yupielSpace\\yupielSymbolic{" <<
		  Token::latexName(purpose) << "}\\yupielSpace\\yupielLeftParen" <<
		  (nrSorts == 0 ? latexConstant(id, this, Token::BARE_COLON) : latexPrettyOpName(id, Token::BARE_COLON)) <<
		  "\\yupielSpace\\yupielHasSort\\yupielSpace";
		for (Index j = 0; j < nrSorts; ++j)
		  {
		    Sort* sort = domainAndRange[j];
		    if (sort->index() == Sort::KIND)
		      sort = sort->component()->sort(1);
		    s << "\\yupielSort{" << Token::latexName(sort->id()) << "}\\yupielSpace";
		  }
		Sort* sort = domainAndRange[nrSorts];
		if (sort->index() == Sort::KIND)
		  sort = sort->component()->sort(1);
		s << "\\yupielPartialFunction\\yupielSpace\\yupielSort{" << Token::name(sort->id()) <<
		  "}\\yupielRightParen\n";
	      }
	  }
	  {
	    //
	    //	term-hooks
	    //
	    Term* term;
	    for (int i = 0; getPolymorphTermAttachment(index, i, purpose, term); i++)
	      {
		s << "\\newline\\yupielKeyword{term-hook}\\yupielSpace" << "\\yupielSymbolic{" <<
		  Token::latexName(purpose) << "}\\yupielSpace\\yupielLeftParen";
		latexPrettyPrint(s, term);
		s << "\\yupielRightParen\n";
	      }
	  }
	}
      else
	s << "\\yupielEllipsis";
      s << "\\yupielRightParen";
    }
}

void
VisibleModule::latexShowKinds(ostream& s) const
{
  const char* sep = "";
  s << "\\LTpre=0em\\LTpost=0em\n";
  for (const ConnectedComponent* c : getConnectedComponents())
    {
      s << sep << "\\par\\begin{longtable}[l]{rl}\n\\multicolumn{2}{@{}l}{" << latexType(c->sort(Sort::KIND));
      sep = "\\vspace{1.5ex}\n";
      if (c->errorFree())
	s << "\\yupielSpace\\yupielNormal{(error free)}";
      s << "\\yupielPunctuation{:}}";
      int nrSorts = c->nrSorts();
      for (int j = 1; j < nrSorts; ++j)
	s << "\\\\\n\\yupielBigIndent\\yupielNumber{" << j << "} & " << latexSort(c->sort(j)) << "";
      s << "\n\\end{longtable}\n";
    }
}

void
VisibleModule::latexShowSummary(ostream& s)
{
  int nrNonterminals;
  int nrTerminals;
  int nrProductions;
  getParserStats(nrNonterminals, nrTerminals, nrProductions);

  s << "\\par\\yupielResponse{Grammar:}\n" <<
    "\\par\\yupielBigIndent\\yupielNormal{nonterminals: }\\yupielNumber{" << nrNonterminals <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{terminals: }\\yupielNumber{" << nrTerminals <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{productions: }\\yupielNumber{" << nrProductions <<
    "}\\linebreak\n";

  Index nrKinds = getConnectedComponents().size();

  s << "\\par\\yupielResponse{Term rewriting system:}\n" <<
    "\\par\\yupielBigIndent\\yupielNormal{kinds: }\\yupielNumber{" << nrKinds <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{sorts: }\\yupielNumber{" << getSorts().size() - nrKinds <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{user symbols: }\\yupielNumber{" << getNrUserSymbols() <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{total symbols: }\\yupielNumber{" << getSymbols().size() <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{polymorphic operators: }\\yupielNumber{" << getNrPolymorphs() <<
    
    "}\n\\par\\yupielBigIndent\\yupielNormal{membership axioms: }\\yupielNumber{" << getSortConstraints().size() <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{equations: }\\yupielNumber{" << getEquations().size() <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{rules: }\\yupielNumber{" << getRules().size() <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{strategies: }\\yupielNumber{" << getStrategies().size()  <<
    "}\n\\par\\yupielBigIndent\\yupielNormal{strategy definitions: }\\yupielNumber{" << getStrategyDefinitions().size() <<
    "}\n";
}
