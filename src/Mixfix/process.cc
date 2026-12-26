/*

    This file is part of the Yupiel interpreter.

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
//	Code for constructing an VisibleModule from the tokenized user input.
//

void
SyntacticPreModule::process()
{
  flatModule = new VisibleModule(id(), getModuleType(), ImportModule::TEXT, getOwner());
  flatModule->addUser(this);
  flatModule->setLineNumber(getLineNumber());
#ifdef QUANTIFY_PROCESSING
  quantify_start_recording_data();
#endif
  //
  //	Handle import declarations.
  //
  processImports();
  if (flatModule->isBad())
    {
      //
      //	At least one of our imports failed in someway so we're going bail to avoid 
      //	cascading warnings.
      //
      //	This is a bit of a hack; getFlatSignature() uses Module::getStatus() != Module::OPEN
      //	as a proxy for all imports done, to avoid cyclic importation. Closing the sort set
      //	moves us from Module::OPEN to Module::SORT_SET_CLOSED, avoiding the confusion.
      //	This module is toast so we don't worry about closing the sort set before we insert
      //	its sorts.
      //	
      flatModule->closeSortSet();

      IssueWarning(*flatModule <<
		   ": this module contains one or more errors that could not \
be patched up and thus it cannot be used or imported.");
      flatModule->resetImports();
      return;
    }
  //
  //	Hande sorts and subsorts.
  //
  flatModule->importSorts();  // could markAsBad()
  processSorts();  // might add missing sorts; could markAsBad()
  processSubsorts();  // might add missing sorts; could markAsBad()
  checkOpTypes();  // might add missing sorts; could markAsBad()

  if (MixfixModule::isObjectOriented(getModuleType()))
    {
      processClassSorts();  // could markAsBad()
      checkAttributeTypes();  // might add missing sorts; could markAsBad()
    }

  flatModule->closeSortSet();  // computes connectedComponents; could markAsBad()
  if (flatModule->isBad())
    {
      IssueWarning(*flatModule <<
		   ": this module contains one or more errors that could not \
be patched up and thus it cannot be used or imported.");
      flatModule->resetImports();
      return;
    }
  //
  //	Handle ops and vars.
  //
  flatModule->importOps();
  computeOpTypes();
  processOps();
  if (flatModule->isBad())
    {
      IssueWarning(*flatModule <<
		   ": this module contains one or more errors that could not \
be patched up and thus it cannot be used or imported.");
      flatModule->resetImports();
      return;
    }
  if (MixfixModule::isObjectOriented(getModuleType()))
    {
      computeAttributeTypes();
      processClassOps();
      checkAttributes();
      purgeImpureClasses();
    }

  flatModule->closeSignature();
  computeStrategyTypes();
  flatModule->importStrategies();
  processStrategies();
  flatModule->insertPotentialLabels(potentialLabels);
  flatModule->insertPotentialRuleLabels(potentialRuleLabels);
  flatModule->importRuleLabels();
  flatModule->fixUpImportedOps();
  fixUpSymbols();  // this set bad flag for some reason
  if (flatModule->isBad())
    {
      IssueWarning(*flatModule <<
		   ": this module contains one or more errors that could not \
be patched up and thus it cannot be used or imported.");
      flatModule->resetImports();
      return;
    }
  flatModule->closeFixUps();
  //
  //	Handle mbs, eqs, rls and sds.
  //
  if (MixfixModule::isObjectOriented(getModuleType()))
    {
      //
      //	Install ourself as a statement transformer so we get to modify statements
      //	fresh from the parser, before they are inserted into the module.
      //
      flatModule->installStatementTransformer(this);
    }
  processStatements();
  flatModule->processingComplete();
  flatModule->localStatementsComplete();
  //
  //	Reset phase counter in each imported module
  //
  flatModule->resetImports();
  if (MixfixModule::isObjectOriented(getModuleType()))
    {
      //
      //	Clear object-oriented processing data in case we need to re-examine this PreModule.
      //
      classIdSort = 0;
      attributeSort = 0;
      classNames.clear();
      attributeSymbols.clear();
      localClasses.clear();
    }
#ifdef QUANTIFY_PROCESSING
  quantify_stop_recording_data();
#endif
}

void
SyntacticPreModule::processSorts()
{
  for (const Vector<Token>& sortDecl : sortDecls)
    {
      for (const Token& token : sortDecl)
	{
	  int code = token.code();
	  Sort* sort = flatModule->findSort(code);
	  if (sort == 0)
	    {
	      if (!Token::isValidSortName(code))
		{
		  IssueWarning(LineNumber(token.lineNumber()) << ": " << QUOTE(token) <<
			       " is not a valid sort name.");
		  flatModule->markAsBad();  // mostly to deny meta-imports
		}
	      sort = flatModule->addSort(code);
	      sort->setLineNumber(token.lineNumber());
	    }
	  else
	    {
	      IssueWarning(LineNumber(token.lineNumber()) <<
			   ": redeclaration of sort " << QUOTE(sort) << '.');
	    }
	}
    }
  //
  //	Dependent sort families (`sort Vec : Nat -> Type .`) in the
  //	Yupiel type system. The family head gets a carrier Sort (so
  //	the rewriting kernel and importing modules can refer to it,
  //	and its signature is stored on that Sort), while the checker
  //	owns the family signature itself.
  //
  for (const SortFamilyDecl& decl : sortFamilyDecls)
    {
      int code = decl.name.code();
      if (!Token::isValidSortName(code))
	{
	  IssueWarning(LineNumber(decl.name.lineNumber()) << ": " << QUOTE(decl.name) <<
		       " is not a valid sort name.");
	  flatModule->markAsBad();
	}
      Sort* sort = flatModule->findSort(code);
      if (sort == 0)
	{
	  sort = flatModule->addSort(code);
	  sort->setLineNumber(decl.name.lineNumber());
	}
      else
	{
	  IssueWarning(LineNumber(decl.name.lineNumber()) <<
		       ": redeclaration of sort " << QUOTE(sort) << '.');
	}
      if (!typeSystem.declareSortFamily(code, decl.name.lineNumber(),
					decl.params, decl.universe.code(),
					flatModule))
	flatModule->markAsBad();
    }
}

void
SyntacticPreModule::processSubsorts()
{
  Vector<Sort*> smaller;
  Vector<Sort*> bigger;
  for (const Vector<Token>& subsortDecl : subsortDecls)
    {
      for (const Token& token : subsortDecl)
	{
	  if (token.code() == lessThan)
	    {
	      insertSubsorts(smaller, bigger);
	      smaller.swap(bigger);
	      bigger.clear();
	    }
	  else
	    {
	      //
	      //	We allow this to be the declaration of the sort
	      //	if it hasn't been declared.
	      //
	      bigger.append(getSort(token, true));
	    }
	}
      insertSubsorts(smaller, bigger);
      smaller.clear();
      bigger.clear();
    }
}

void
SyntacticPreModule::insertSubsorts(const Vector<Sort*> smaller, Vector<Sort*> bigger)
{
  for (Sort* ss : smaller)
    {
      for (Sort* bs : bigger)
	{
	  //
	  //	The Yupiel type system has no subsumption judgment:
	  //	`A < B` is recorded as a coercion declaration for the
	  //	rewriting kernel's carrier sorts. The subsort edge
	  //	itself is still inserted so that statement parsing and
	  //	term sort inference in the kernel keep working.
	  //
	  typeSystem.noteCoercion(ss->id(), bs->id());
	  bs->insertSubsort(ss);
	}
    }
}

Sort*
SyntacticPreModule::getSort(Token token, bool allowUndeclared)
{
  //
  //	Check that token corresponds to an actual sort.
  //	If it doesn't, we assume the user just forgot to declare it,
  //	and add it so we can press on. If allowUndeclared is true we
  //	don't print a warning.
  //
  int code = token.code();
  Sort* sort = flatModule->findSort(code);
  if (sort == 0)
    {
      if (!Token::isValidSortName(code))
	{
	  IssueWarning(LineNumber(token.lineNumber()) << ": " << QUOTE(token) <<
		       " is not a valid sort name.");
	  flatModule->markAsBad();  // mostly to deny meta-imports
	}
      sort = flatModule->addSort(code);
      sort->setLineNumber(token.lineNumber());
      WarningCheck(allowUndeclared, LineNumber(token.lineNumber()) <<
		   ": undeclared sort " << QUOTE(sort) << '.');
    }
  return sort;
}

void
SyntacticPreModule::checkType(const Type& type)
{
  //
  //	Check that all the tokens appearing in a type name correspond
  //	to actual sorts.
  //
  for (const Token& t : type.tokens)
    (void) getSort(t);
}

void
SyntacticPreModule::checkOpTypes()
{
  //
  //	Check that all the Tokens in the types of operator definitions
  //	correspond to actually sorts. This is a sanity check for undeclared
  //	sort names; we don't have the notion of connected components at
  //	this point.
  //
  //
  //	Each operator signature is additionally checked as a whole by
  //	the Yupiel dependent/affine type system: binder scoping,
  //	sort family applications (Vec{n}), Pi/Sigma types, universes
  //	and linear/affine binder usage. The checker also interns the
  //	carrier sorts for dependent type instances, which must happen
  //	now, before the sort set is closed. Legacy plain/kind types
  //	take exactly the old path and are unaffected.
  //
  for (const OpDef& def : opDefs)
    {
      Index nrTypes = def.types.size();
      //
      //	In a dependent signature, a segment that is just the name
      //	of a telescope binder (the A in
      //	cons : (A : Type) (n : Nat) A Vec{A, n} -> Vec{A, n+1})
      //	is a type variable, not a sort name: the legacy checker
      //	must neither warn about nor declare a sort called A.
      //	Collect this signature's binder names so the per-segment
      //	legacy check below can skip them; genuine sort tokens in
      //	the same signature keep the exact legacy treatment.
      //
      Vector<int> binderCodes;
      Vector<YupielTypeSystem::TypeInput> inputs;
      for (const Type& type : def.types)
	{
	  YupielTypeSystem::TypeInput input;
	  input.tokens = type.tokens;
	  input.kind = type.kind;
	  inputs.append(input);
	  if (!typeSystem.isLegacyType(type.tokens, type.kind, flatModule))
	    {
	      auto expr = typeSystem.parseType(type.tokens, type.kind);
	      if (expr->kind == YupielTypeExpr::BINDER)
		binderCodes.append(expr->binder);
	    }
	}
      //
      //	Free sort names in a dependent module's signature are
      //	implicit type variables (the A in Vec{A, n+1} -> A, or
      //	in vars X : A): seeded as universe binders by the
      //	checker and by computeOpTypes, so the legacy check
      //	must skip them here as well.
      //
      for (int code : typeSystem.implicitTypeVarCodes(inputs, flatModule))
	binderCodes.append(code);
      for (Index i = 0; i < nrTypes; ++i)
	{
	  Index argPosition = i + 1;
	  if (argPosition == nrTypes)  // range is argPosition 0
	    argPosition = 0;
	  if (!(def.polyArgs.contains(argPosition)) &&
	      typeSystem.isLegacyType(def.types[i].tokens, def.types[i].kind, flatModule))
	    {
	      for (const Token& t : def.types[i].tokens)
		{
		  bool isBinder = false;
		  for (int bc : binderCodes)
		    if (bc == t.code())
		      { isBinder = true; break; }
		  if (!isBinder)
		    {
		      //
		      //	A binder-headed application token (A{true} for
		      //	A : (i : Bool) => Type): its head is a
		      //	telescope binder, not a sort name; the
		      //	dependent checker and lowerer handle the
		      //	whole token by beta-reduction.
		      //
		      const char* tn = Token::name(t.code());
		      const char* brace = strchr(tn, '{');
		      if (brace != 0)
			{
			  std::string headName(tn, brace - tn);
			  while (!(headName.empty()) && headName.back() == '`')
			    headName.pop_back();
			  int headCode = Token::encode(headName.c_str());
			  for (int bc : binderCodes)
			    if (bc == headCode)
			      { isBinder = true; break; }
			}
		    }
		  if (!isBinder)
		    (void) getSort(t);
		}
	    }
	}
      if (nrTypes > 0)
	{
	  int lineNr = def.types[0].tokens.empty() ? getLineNumber() :
	    def.types[0].tokens[0].lineNumber();
	  if (!typeSystem.checkOpSignature(inputs, flatModule, lineNr))
	    flatModule->markAsBad();
	}
    }

  // Also checks strategy types
  for (const StratDecl& decl : stratDecls)
    for (const Type& type : decl.types)
      {
	if (typeSystem.isLegacyType(type.tokens, type.kind, flatModule))
	  checkType(type);
	else
	  {
	    Vector<YupielTypeSystem::BinderInfo> emptyCtx;
	    auto expr = typeSystem.parseType(type.tokens, type.kind);
	    int lineNr = type.tokens.empty() ? getLineNumber() :
	      type.tokens[0].lineNumber();
	    (void) typeSystem.checkType(*expr, emptyCtx, flatModule, lineNr);
	    (void) typeSystem.lowerType(*expr, emptyCtx, flatModule, lineNr);
	  }
      }
  //
  //	Read the dependent carrier lattice into the sort graph:
  //	every ground carrier (Vec{Nat, 0}) becomes a subsort of the
  //	schematic carriers covering it (Vec{Nat, n}, Vec{Nat, n+1}),
  //	which is what lets ground terms parse through
  //	length-generic operators. Must happen now, before the sort
  //	set is closed.
  //
  for (const auto& edge : typeSystem.carrierSubsorts())
    {
      bool duplicate = false;
      for (Sort* s : edge.first->getSupersorts())
	if (s == edge.second)
	  { duplicate = true; break; }
      if (!duplicate)
	edge.second->insertSubsort(edge.first);
    }
  //
  //	No universe-top subsort edges are ever inserted into the
  //	sort graph: Type<lvl> sits above every sort by the leq()
  //	convention only (see Sort::isUniverseTop()), so connected
  //	components stay as declared and component based overload
  //	discrimination (clash detection, import translation,
  //	parsing) keeps working. See SortTable::diagramSortIndex()
  //	for the sort diagram side.
  //
}

void
SyntacticPreModule::computeOpTypes()
{
  for (OpDef& def : opDefs)
    {
      Index nrTypes = def.types.size();
      def.domainAndRange.resize(nrTypes);
      def.usages.clear();
      //
      //	Dependent signatures are lowered left to right, carrying
      //	the telescope binders along, so a bare universe binder
      //	(the A in Vec{A, n}) lowers to the universe sort in every
      //	segment, exactly as during checking.
      //
      //
      //	Telescope binders are type-level only: like the parameters
      //	of LIST{X} in the prelude, they contribute no term
      //	argument, so cons : (n : Nat) Nat Vec{Nat, n} ->
      //	Vec{Nat, n+1} lowers to the two-argument operator
      //	cons : Nat Vec{Nat, n} -> Vec{Nat, n+1} and ground terms
      //	cons(5, nil) parse. Binders are still recorded (in order)
      //	so later segments lower against the full context.
      //
      Vector<YupielTypeSystem::BinderInfo> ctx;
      std::vector<std::unique_ptr<YupielTypeExpr> > keepAlive;
      //
      //	Seed implicit type variables (free sort names in this
      //	signature) as universe binders, so bare uses -- the A in
      //	-> A, or in vars X : A -- lower to the universe sort
      //	exactly as during checking.
      //
      {
	Vector<YupielTypeSystem::TypeInput> inputs;
	for (const Type& type : def.types)
	  {
	    YupielTypeSystem::TypeInput input;
	    input.tokens = type.tokens;
	    input.kind = type.kind;
	    inputs.append(input);
	  }
	for (int code : typeSystem.implicitTypeVarCodes(inputs, flatModule))
	  {
	    auto expr = std::make_unique<YupielTypeExpr>();
	    expr->kind = YupielTypeExpr::UNIVERSE;
	    expr->universe = 0;
	    YupielTypeSystem::BinderInfo info;
	    info.code = code;
	    info.type = expr.get();
	    info.usage = YUP_UNRESTRICTED;
	    info.level = 1;
	    ctx.append(info);
	    keepAlive.push_back(std::move(expr));
	  }
      }
      def.domainAndRange.clear();
      for (Index i = 0; i < nrTypes; ++i)
	{
	  Index argPosition = i + 1;
	  if (argPosition == nrTypes)
	    argPosition = 0;
	  auto expr = typeSystem.parseType(def.types[i].tokens,
					   def.types[i].kind);
	  bool binder = argPosition != 0 &&
	    expr->kind == YupielTypeExpr::BINDER;
	  //
	  //	A Pi-valued telescope binder is data (a type line
	  //	(A : (i : Bool) => Type)), not an erased index: it
	  //	contributes a domain argument lowered to its Pi
	  //	carrier, like an ordinary Pi-typed segment, and
	  //	term elaboration consumes an argument for it.
	  //	Universe/sort binders stay erased, as before.
	  //
	  bool piBinder = binder && expr->domain &&
	    expr->domain->kind == YupielTypeExpr::PI;
	  bool poly = def.polyArgs.contains(argPosition);
	  if (binder)
	    {
	      YupielTypeSystem::BinderInfo info;
	      info.code = expr->binder;
	      info.type = expr->domain.get();
	      info.usage = expr->usage;
	      info.level = 0;	// lowering reads the type, not the level
	      ctx.append(info);
	    }
	  if (!binder || piBinder)
	    {
	      def.domainAndRange.append(poly ? 0 :
				computeType(def.types[i], ctx));
	      if (argPosition != 0)  // usages are per domain argument
		def.usages.append(poly ? YUP_UNRESTRICTED :
				  typeSystem.inferredUsage(def.types[i].tokens,
							   def.types[i].kind));
	    }
	  keepAlive.push_back(std::move(expr));
	}
    }
}

void
SyntacticPreModule::computeStrategyTypes()
{
  Vector<YupielTypeSystem::BinderInfo> emptyCtx;
  for (StratDecl& decl : stratDecls)
    {
      int nrTypes = decl.types.length();
      decl.domainAndSubject.expandTo(nrTypes);

      for (int i = 0; i < nrTypes; i++)
	decl.domainAndSubject[i] = computeType(decl.types[i], emptyCtx);
    }
}

Sort*
SyntacticPreModule::computeType(const Type& type,
				const Vector<YupielTypeSystem::BinderInfo>& ctx)
{
  //
  //	Dependent/affine types (family applications, Pi/Sigma types,
  //	universes, binder and usage annotated types) are lowered by
  //	the Yupiel type system to their interned carrier sorts. Plain
  //	sorts and [kind] types keep the legacy lowering below.
  //
  //
  //	A bare universe binder (explicit telescope binder or
  //	implicit type variable) used as a type -- the A in
  //	vars X : A or -> A -- lowers through the type system even
  //	though the single token looks like a legacy plain sort.
  //
  if (typeSystem.isBareUniverseBinder(type.tokens, type.kind, ctx) ||
      typeSystem.isBinderHeadedApp(type.tokens, type.kind, ctx))
    {
      auto expr = typeSystem.parseType(type.tokens, type.kind);
      int lineNr = type.tokens.empty() ? getLineNumber() :
	type.tokens[0].lineNumber();
      return typeSystem.lowerType(*expr, ctx, flatModule, lineNr);
    }
  if (!typeSystem.isLegacyType(type.tokens, type.kind, flatModule))
    {
      auto expr = typeSystem.parseType(type.tokens, type.kind);
      int lineNr = type.tokens.empty() ? getLineNumber() :
	type.tokens[0].lineNumber();
      return typeSystem.lowerType(*expr, ctx, flatModule, lineNr);
    }
  if (type.kind)
    {
      Index nrTokens = type.tokens.length();
      Sort* s = flatModule->findSort(type.tokens[0].code());
      Assert(s != 0, "missing sort");
      ConnectedComponent* c = s->component();
      for (Index i = 1; i < nrTokens; ++i)
	{
	  Sort* t = flatModule->findSort(type.tokens[i].code());
	  Assert(t != 0, "missing sort");
	  WarningCheck(t->component() == c,
		       LineNumber(type.tokens[i].lineNumber()) <<
		       ": sorts " << QUOTE(s) << " and " << QUOTE(t) <<
		       " are in different components.");
	}
      return c->sort(Sort::KIND);
    }
  else
    {
      Assert(type.tokens.size() == 1, "bad number of tokens " << type.tokens.length());
      Sort* s = flatModule->findSort(type.tokens[0].code());
      Assert(s != 0, "missing sort");
      return s;
    }
}

void
SyntacticPreModule::processOps()
{
  //
  //	Process opDecls.
  //
  for (OpDecl& opDecl : opDecls)
    {
      OpDef& opDef = opDefs[opDecl.defIndex];
      //
      //	Must clear MSG_STATEMENT attribute before passing it to flatModule otherwise we
      //	could have operators that should subsort polymorphic overload but fail because one
      //	was declared by a message statement while the other was declared with a message
      //	attribute.
      //
      SymbolType symbolType = opDef.symbolType;
      symbolType.clearFlags(SymbolType::MSG_STATEMENT);
      if (symbolType.hasFlag(SymbolType::POLY))
	{
	  opDecl.polymorphIndex = flatModule->addPolymorph(opDecl.prefixName,
							   opDef.domainAndRange,
							   symbolType,
							   opDef.strategy,
							   opDef.frozen,
							   opDef.prec,
							   opDef.gather,
							   opDef.format,
							   opDef.latexMacro,
							   opDef.rpo,
							   opDef.metadata);
	  opDecl.originator = true;  // HACK
	}
      else if (symbolType.getBasicType() == SymbolType::VARIABLE)
	{
	  flatModule->addVariableAlias(opDecl.prefixName, opDef.domainAndRange[0]);
	  opDecl.symbol = 0;
	  opDecl.originator = false;  // HACK
	}
      else
	{
	  opDecl.symbol = flatModule->addOpDeclaration(opDecl.prefixName,
						       opDef.domainAndRange,
						       symbolType,
						       opDef.strategy,
						       opDef.frozen,
						       opDef.prec,
						       opDef.gather,
						       opDef.format,
						       opDef.latexMacro,
						       opDef.rpo,
						       opDef.metadata,
						       opDecl.originator,
						       opDef.usages);
	  //
	  //	Retain the dependent signature (when there is one) for
	  //	statement-level term elaboration in processStatements.
	  //
	  {
	    Vector<YupielTypeSystem::TypeInput> sigInputs;
	    for (const Type& type : opDef.types)
	      {
		YupielTypeSystem::TypeInput input;
		input.tokens = type.tokens;
		input.kind = type.kind;
		sigInputs.append(input);
	      }
	    typeSystem.registerOpSignature(opDecl.symbol, sigInputs, flatModule);
	  }
	  if (flatModule->parameterDeclared(opDecl.symbol))
	    {
	      IssueWarning(LineNumber(opDecl.prefixName.lineNumber())  <<
			   ": operator declaration for operation " << QUOTE(opDecl.prefixName) <<
			   " subsort overloads an operator of the same name from a parameter.");
	      flatModule->markAsBad();
	      return;
	    }

	  if (symbolType.getBasicType() == SymbolType::BUBBLE)
	    {
	      int h = findHook(opDef.special, ID_HOOK, bubble);
	      Vector<Token>& details = opDef.special[h].details;
	      int min = 1;
	      int max = -1;
	      int left = NONE;
	      int right = NONE;
	      Vector<int> excluded;
	      int nrDetails = details.length();
	      if (nrDetails > 0)
		{
		  min = atoi(details[0].name());
		  if (nrDetails > 1)
		    {
		      max = atoi(details[1].name());
		      if (nrDetails > 3)
			{
			  left = details[2].code();
			  right = details[3].code();
			}
		    }
		}
	      h = findHook(opDef.special, ID_HOOK, exclude);
	      if (h != NONE)
		{
		  Vector<Token>& details = opDef.special[h].details;
		  int nrExcluded = details.length();
		  excluded.expandTo(nrExcluded);
		  for (int j = 0; j < nrExcluded; j++)
		    excluded[j] = details[j].code();
		}
	      opDecl.bubbleSpecIndex =
		flatModule->addBubbleSpec(opDecl.symbol, min, max, left, right, excluded);
	    }
	}
    }
}

void
SyntacticPreModule::processStrategies()
{
  // The user may have written strategy declarations in a non-strategy module,
  // we already warned about this but we explicitely ignore them
  if (!MixfixModule::isStrategic(getModuleType()))
    return;

  for (StratDecl& decl : stratDecls)
    {
      int nrNames = decl.names.length();
      int nrArgs = decl.domainAndSubject.length() - 1;

      Assert(nrNames > 0, "strategy declaration without label");

      // The subject sort is removed from the domain vector
      Sort* subjectSort = decl.domainAndSubject[nrArgs];
      decl.domainAndSubject.contractTo(nrArgs);

      // Inserts the strategies in the module
      for (int j = 0; j < nrNames; j++)
	flatModule->addStrategy(decl.names[j], decl.domainAndSubject, subjectSort, decl.metadata);
    }
}

void
SyntacticPreModule::processStatements()
{
  //
  //	Variable type expressions from the vars declarations, for
  //	statement-level term elaboration by the type system:
  //	each equation/rule statement is checked (lhs type against
  //	rhs type, by conversion) right after it is parsed, when
  //	dependent signatures were retained for its operators.
  //	Statements whose types cannot be inferred keep the exact
  //	legacy kernel behaviour.
  //
  std::map<int, const YupielTypeExpr*> varTypes;
  std::vector<std::unique_ptr<YupielTypeExpr> > varTypeKeepAlive;
  for (const OpDecl& opDecl : opDecls)
    {
      const OpDef& def = opDefs[opDecl.defIndex];
      if (def.symbolType.getBasicType() == SymbolType::VARIABLE &&
	  def.types.length() == 1 &&
	  varTypes.find(opDecl.prefixName.code()) == varTypes.end())
	{
	  auto expr = typeSystem.parseType(def.types[0].tokens,
					   def.types[0].kind);
	  varTypes[opDecl.prefixName.code()] = expr.get();
	  varTypeKeepAlive.push_back(std::move(expr));
	}
    }
  for (const Vector<Token>& statement : statements)
    {
      int beforeEqs = flatModule->getEquations().length();
      int beforeRls = flatModule->getRules().length();
      flatModule->parseStatement(statement);
      for (int i = beforeEqs; i < flatModule->getEquations().length(); ++i)
	{
	  Equation* eqn = flatModule->getEquations()[i];
	  Term* lhs = eqn->getLhs();
	  if (lhs != 0 && eqn->getRhs() != 0 &&
	      !typeSystem.checkStatementTypes(lhs, eqn->getRhs(), varTypes,
					      flatModule, lhs->getLineNumber()))
	    flatModule->markAsBad();
	}
      for (int i = beforeRls; i < flatModule->getRules().length(); ++i)
	{
	  Rule* rl = flatModule->getRules()[i];
	  Term* lhs = rl->getLhs();
	  if (lhs != 0 && rl->getRhs() != 0 &&
	      !typeSystem.checkStatementTypes(lhs, rl->getRhs(), varTypes,
					      flatModule, lhs->getLineNumber()))
	    flatModule->markAsBad();
	}
    }
}

void
SyntacticPreModule::processImports()
{
  processParameters(flatModule);
  if (flatModule->isBad())
    {
      //
      //	We give up early to avoid cascading warnings about missing parameters.
      //
      return;
    }
  //
  //	Automatic imports (will be empty for theories).
  //
  for (const auto& i : autoImports)
    {
      if (ImportModule* fm = getOwner()->getModuleOrIssueWarning(i.first, *this))
	{
	  if (fm->hasFreeParameters())
	    {
	      IssueWarning(*this << ": cannot automatically import module " << fm <<
			   " because it has free parameters.");
	      //
	      //	Mark the module as bad to avoid cascading warnings and potential
	      //	internal errors. But press ahead with remaining imports since
	      //	they should be independent and we might find other errors.
	      //
	      flatModule->markAsBad();
	    }
	  else
	    flatModule->addImport(fm, i.second, *this);
	}
      else
	{
	  //
	  //	Mark the module as bad to avoid cascading warnings and potential
	  //	internal errors. But press ahead with imports since they should
	  //	be independent and we might find other errors.
	  //
	  flatModule->markAsBad();
	}
    }
  processExplicitImports(flatModule);
}
