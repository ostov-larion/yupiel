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
//	Implementation of the Yupiel dependent/affine type system for
//	`sort` and `op` declarations. This file is #included by
//	syntacticPreModule.cc (the usual Mixfix fragment convention),
//	so the Mixfix/Utility/Core headers are already included there.
//
//	Judgments (Gamma is a context of type binders):
//
//	  Gamma |- T : Type_n                      (well formed, level n)
//	  |- sort family F : A1 -> ... -> Ak -> Type_n
//	  Gamma |- op f : (x1 : A1) ... (xk : Ak) -> B
//	     with usage(x_i) respected by B and the A_j (j > i):
//	     linear binders occur exactly once, affine at most once.
//
//	No judgment consults a subsort relation. Two dependent types
//	are compatible only when they are convertible (convertType):
//	same family/Pi/Sigma head, alpha-equivalent binders, equal
//	universe levels, and index terms equal up to the arithmetic
//	conversion (1+1 = 2, zero = 0, n+2 = n+1+1). Convertible type
//	expressions intern to one carrier sort at lowering.
//
//	Lowering: each distinct type expression is interned as a Sort
//	(the rewriting kernel's carrier), so `op head : (n : Nat)
//	(xs : Vec{n}) -> Nat` gets domain sorts Nat and Vec{n} and
//	range sort Nat, and equational rewriting proceeds unchanged.
//
#include <algorithm>
#include <cctype>
#include <cstdlib>
#include <cstring>


YupielTypeExpr::YupielTypeExpr()
  : kind(ERROR), head(0), fullCode(0), universe(0), binder(-1),
    usage(YUP_UNRESTRICTED)
{
}

YupielTypeExpr::~YupielTypeExpr()
{
}

YupielTypeSystem::YupielTypeSystem()
{
}

bool
YupielTypeSystem::isUniverseCode(int code, int& level)
{
  const char* name = Token::name(code);
  if (strcmp(name, "Type") == 0)
    {
      level = 0;
      return true;
    }
  size_t len = strlen(name);
  if (len > 4 && strncmp(name, "Type", 4) == 0)
    {
      for (size_t i = 4; i < len; ++i)
	{
	  if (!isdigit(static_cast<unsigned char>(name[i])))
	    return false;
	}
      level = atoi(name + 4);
      return true;
    }
  return false;
}

bool
YupielTypeSystem::isLegacyType(const Vector<Token>& tokens, bool kindFlag)
{
  if (kindFlag)
    return true;
  if (tokens.length() != 1)
    return false;
  int code = tokens[0].code();
  int level;
  if (isUniverseCode(code, level))
    return false;
  const char* name = Token::name(code);
  return strchr(name, '{') == 0;	// family applications are new-style
}

bool
YupielTypeSystem::isLegacyType(const Vector<Token>& tokens, bool kindFlag,
		       MixfixModule* module)
{
  //
  //	A universe-shaped name (Type, Type1, ...) that the module
  //	itself declares as an ordinary sort -- META-TERM's
  //	`sorts Sort Kind Type .` -- is a plain legacy sort there,
  //	not a universe expression: lowering it through the type
  //	system would invent a phantom Type0 carrier in place of
  //	the declared Type sort and break the module's equations.
  //	Universe carriers interned by internUniverseSort() are
  //	flagged Sort::isUniverseTop() and stay on the dependent
  //	path; a module with no such declared sort (VECTOR, say)
  //	finds nothing here and takes the universe path as before.
  //
  if (!kindFlag && tokens.length() == 1 && module != 0)
    {
      int lvl;
      if (isUniverseCode(tokens[0].code(), lvl))
	{
	  Sort* declared = module->findSort(tokens[0].code());
	  if (declared != 0 && !declared->isUniverseTop())
	    return true;
	}
    }
  if (isLegacyType(tokens, kindFlag))
    return true;
  if (kindFlag || tokens.length() != 1)
    return false;
  //
  //	A single-token parameterized application Foo{X}: legacy
  //	pseudo-parameter sort unless Foo is a declared dependent
  //	sort family (in which case it is a new-style application).
  //
  auto expr = parseType(tokens, false);
  if (expr->kind != YupielTypeExpr::SORT_APP)
    return false;
  Family fam;
  return !lookupFamily(module, expr->head, fam);
}

namespace
{
  std::string trim(const std::string& s)
  {
    size_t b = s.find_first_not_of(" \t");
    if (b == std::string::npos)
      return "";
    size_t e = s.find_last_not_of(" \t");
    return s.substr(b, e - b + 1);
  }

  std::vector<std::string> splitTopLevel(const std::string& s, char delim)
  {
    std::vector<std::string> parts;
    int depth = 0;
    size_t start = 0;
    for (size_t i = 0; i < s.size(); ++i)
      {
	if (s[i] == '{' || s[i] == '(' || s[i] == '[')
	  ++depth;
	else if (s[i] == '}' || s[i] == ')' || s[i] == ']')
	  --depth;
	else if (s[i] == delim && depth == 0)
	  {
	    parts.push_back(trim(s.substr(start, i - start)));
	    start = i + 1;
	  }
      }
    parts.push_back(trim(s.substr(start)));
    return parts;
  }

  bool wordEqualsBinder(const std::string& arg, const std::string& binderName)
  {
    size_t i = 0;
    while (i < arg.size())
      {
	while (i < arg.size() &&
	       !(isalpha(static_cast<unsigned char>(arg[i])) ||
		 arg[i] == '_' || arg[i] == '\''))
	  ++i;
	size_t j = i;
	while (j < arg.size() &&
	       (isalnum(static_cast<unsigned char>(arg[j])) ||
		arg[j] == '_' || arg[j] == '\''))
	  ++j;
	if (j > i && arg.substr(i, j - i) == binderName)
	  return true;
	i = j;
      }
    return false;
  }
}

std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::makeSortApp(const Token& token)
{
  auto expr = std::make_unique<YupielTypeExpr>();
  int code = token.code();
  expr->fullCode = code;
  expr->head = code;
  const char* name = Token::name(code);
  //
  //	A usage prefix glued to the sort token (!Vec{n} lexes as one
  //	bubble token) is peeled off here; the spaced form (! Vec{n})
  //	arrives as a separate '!' token and is handled in parseTypeRange.
  //
  if ((name[0] == '!' || name[0] == '?' || name[0] == '*') &&
      (std::isalpha(static_cast<unsigned char>(name[1])) || name[1] == '_'))
    {
      expr->usage = (name[0] == '!') ? YUP_LINEAR :
	(name[0] == '?') ? YUP_AFFINE : YUP_UNRESTRICTED;
      ++name;
      //
      //	The carrier of !Vec{n} is the carrier of Vec{n}: the
      //	usage prefix must not leak into the interned sort name.
      //
      expr->fullCode = Token::encode(name);
    }
  int level;
  if (isUniverseCode(code, level))
    {
      expr->kind = YupielTypeExpr::UNIVERSE;
      expr->universe = level;
      return expr;
    }
  expr->kind = YupielTypeExpr::SORT_APP;
  const char* brace = strchr(name, '{');
  if (brace != 0)
    {
      //	Bubble-joined sort tokens look like Vec`{zero`} (backquote
      //	before the special characters); strip trailing backquotes
      //	from the head so it matches the declared family name code.
      std::string headName(name, brace - name);
      while (!(headName.empty()) && headName.back() == '`')
	headName.pop_back();
      expr->head = Token::encode(headName.c_str());
      const char* close = strrchr(name, '}');
      if (close != 0 && close > brace)
	{
	  std::string inner(brace + 1, close - (brace + 1));
	  while (!(inner.empty()) && inner.back() == '`')
	    inner.pop_back();
	  if (!trim(inner).empty())
	    expr->indexArgs = splitTopLevel(inner, ',');
	}
    }
  else if (name != Token::name(code))
    {
      expr->head = Token::encode(name);
    }
  return expr;
}

std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::parseType(const Vector<Token>& tokens, bool kindFlag)
{
  auto expr = std::make_unique<YupielTypeExpr>();
  if (kindFlag)
    {
      expr->kind = YupielTypeExpr::KIND;
      for (int i = 0; i < tokens.length(); ++i)
	expr->kindSorts.append(tokens[i].code());
      return expr;
    }
  return parseTypeRange(tokens, 0, tokens.length());
}

std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::parseTypeRange(const Vector<Token>& tokens, int lo, int hi)
{
  auto expr = std::make_unique<YupielTypeExpr>();
  if (lo >= hi)
    {
      expr->kind = YupielTypeExpr::ERROR;
      return expr;
    }
  int firstCode = tokens[lo].code();
  const char* first = Token::name(firstCode);
  //
  //	Usage prefixes: ! linear, ? affine, * unrestricted.
  //
  if (strcmp(first, "!") == 0 || strcmp(first, "?") == 0 || strcmp(first, "*") == 0)
    {
      auto sub = parseTypeRange(tokens, lo + 1, hi);
      sub->usage = (strcmp(first, "!") == 0) ? YUP_LINEAR :
	(strcmp(first, "?") == 0) ? YUP_AFFINE : YUP_UNRESTRICTED;
      return sub;
    }
  //
  //	Binder forms: (x : A), (x : A) => B, (x : A) * B, (x : A) -> B.
  //
  if (strcmp(first, "(") == 0)
    {
      if (lo + 2 >= hi || strcmp(Token::name(tokens[lo + 2].code()), ":") != 0)
	{
	  IssueWarning(LineNumber(tokens[lo].lineNumber()) <<
		       ": malformed dependent type, expected " << QUOTE("(x : A)") << '.');
	  expr->kind = YupielTypeExpr::ERROR;
	  return expr;
	}
      int close = -1;
      int depth = 0;
      for (int i = lo; i < hi; ++i)
	{
	  const char* n = Token::name(tokens[i].code());
	  if (strcmp(n, "(") == 0)
	    ++depth;
	  else if (strcmp(n, ")") == 0 && --depth == 0)
	    {
	      close = i;
	      break;
	    }
	}
      if (close < 0)
	{
	  IssueWarning(LineNumber(tokens[lo].lineNumber()) <<
		       ": unbalanced parentheses in dependent type.");
	  expr->kind = YupielTypeExpr::ERROR;
	  return expr;
	}
      expr->binder = tokens[lo + 1].code();
      expr->domain = parseTypeRange(tokens, lo + 3, close);
      if (close == hi - 1)
	{
	  expr->kind = YupielTypeExpr::BINDER;
	  return expr;
	}
      const char* sep = Token::name(tokens[close + 1].code());
      if (strcmp(sep, "=>") == 0 || strcmp(sep, "->") == 0)
	{
	  expr->kind = YupielTypeExpr::PI;
	  expr->codomain = parseTypeRange(tokens, close + 2, hi);
	  return expr;
	}
      if (strcmp(sep, "*") == 0 || strcmp(sep, "{") == 0)
	{
	  //	Sigma: (x : A) * B (parser only) or (x : A) {B} (grammar).
	  int codEnd = hi;
	  if (strcmp(sep, "{") == 0 && codEnd > close + 2 &&
	      strcmp(Token::name(tokens[codEnd - 1].code()), "}") == 0)
	    --codEnd;
	  expr->kind = YupielTypeExpr::SIGMA;
	  expr->codomain = parseTypeRange(tokens, close + 2, codEnd);
	  return expr;
	}
      IssueWarning(LineNumber(tokens[close + 1].lineNumber()) <<
		   ": malformed dependent type, expected " <<
		   QUOTE("=>") << " or " << QUOTE("*") << '.');
      expr->kind = YupielTypeExpr::ERROR;
      return expr;
    }
  //
  //	Legacy bracketed kind type: [A B ...] as a single type.
  //
  if (strcmp(first, "[") == 0)
    {
      expr->kind = YupielTypeExpr::KIND;
      for (int i = lo + 1; i < hi; ++i)
	{
	  if (strcmp(Token::name(tokens[i].code()), "]") != 0)
	    expr->kindSorts.append(tokens[i].code());
	}
      return expr;
    }
  if (hi - lo != 1)
    {
      IssueWarning(LineNumber(tokens[lo].lineNumber()) <<
		   ": malformed type starting at " << QUOTE(tokens[lo]) << '.');
    }
  return makeSortApp(tokens[lo]);
}

int
YupielTypeSystem::inferredUsage(const Vector<Token>& tokens, bool kindFlag)
{
  if (kindFlag)
    return YUP_UNRESTRICTED;
  auto expr = parseType(tokens, false);
  return expr->usage;
}

const YupielTypeSystem::BinderInfo*
YupielTypeSystem::findBinder(const Vector<BinderInfo>& ctx, int code) const
{
  for (int i = 0; i < ctx.length(); ++i)
    {
      if (ctx[i].code == code)
	return &ctx[i];
    }
  return 0;
}

bool
YupielTypeSystem::lookupFamily(MixfixModule* module, int headCode, Family& out)
{
  std::map<int, Family>::const_iterator it = localFamilies.find(headCode);
  if (it != localFamilies.end())
    {
      out = it->second;
      return true;
    }
  if (module != 0)
    {
      Sort* sort = module->findSort(headCode);
      if (sort != 0 && sort->isSortFamily())
	{
	  out = Family();
	  for (int i = 0; i < sort->familyArity(); ++i)
	    {
	      out.paramHeads.append(sort->familyParamTypeHead(i));
	      out.paramLevels.append(sort->familyParamLevel(i));
	      out.paramBinderCodes.append(-1);
	    }
	  out.resultLevel = sort->familyResultLevel();
	  return true;
	}
    }
  //
  //	Built-in HoTT identity type family: Id : (A : Type) -> A -> A -> Type.
  //
  if (strcmp(Token::name(headCode), "Id") == 0 &&
      (module == 0 || module->findSort(headCode) == 0))
    {
      out = Family();
      out.paramHeads.append(-2);	// A : Type0
      out.paramHeads.append(-4);	// a : A
      out.paramHeads.append(-4);	// b : A
      out.paramLevels.append(0);
      out.paramLevels.append(0);
      out.paramLevels.append(0);
      out.paramBinderCodes.append(-1);
      out.paramBinderCodes.append(-1);
      out.paramBinderCodes.append(-1);
      out.resultLevel = 0;
      return true;
    }
  //
  //	Built-in cubical path type family: Path : (A : Type) -> A -> A -> Type.
  //	Path{A, a, b} is the type of paths (interval-indexed terms) in
  //	A from a to b; the endpoints are index terms checked against
  //	the element type A exactly like Id's, and compared by
  //	conversion (Path{Nat, 0, 1} is Path{Nat, zero, 1}).
  //
  if (strcmp(Token::name(headCode), "Path") == 0 &&
      (module == 0 || module->findSort(headCode) == 0))
    {
      out = Family();
      out.paramHeads.append(-2);	// A : Type0
      out.paramHeads.append(-4);	// a : A (left endpoint)
      out.paramHeads.append(-4);	// b : A (right endpoint)
      out.paramLevels.append(0);
      out.paramLevels.append(0);
      out.paramLevels.append(0);
      out.paramBinderCodes.append(-1);
      out.paramBinderCodes.append(-1);
      out.paramBinderCodes.append(-1);
      out.resultLevel = 0;
      return true;
    }
  return false;
}

bool
YupielTypeSystem::isFamilyHead(MixfixModule* module, int headCode)
{
  Family fam;
  return lookupFamily(module, headCode, fam);
}

int
YupielTypeSystem::countUsesInArgs(const YupielTypeExpr& expr,
				  const std::string& binderName)
{
  int uses = 0;
  for (const std::string& arg : expr.indexArgs)
    {
      if (wordEqualsBinder(arg, binderName))
	++uses;
    }
  return uses;
}

int
YupielTypeSystem::countBinderUses(const YupielTypeExpr& expr, int binderCode)
{
  std::string binderName = Token::name(binderCode);
  switch (expr.kind)
    {
    case YupielTypeExpr::SORT_APP:
      {
	int uses = countUsesInArgs(expr, binderName);
	if (expr.head == binderCode)
	  ++uses;	// binder-headed application A{i}
	return uses;
      }
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      {
	int uses = countBinderUses(*expr.domain, binderCode);
	if (expr.binder != binderCode)
	  uses += countBinderUses(*expr.codomain, binderCode);
	return uses;
      }
    case YupielTypeExpr::BINDER:
      return countBinderUses(*expr.domain, binderCode);
    default:
      return 0;
    }
}

bool
YupielTypeSystem::equalType(const YupielTypeExpr& a, const YupielTypeExpr& b)
{
  //
  //  Definitional equality is conversion (below); equalType is
  //  kept as the context-free entry point.
  //
  Vector<BinderInfo> emptyCtx;
  return convertType(a, b, emptyCtx, emptyCtx, 0);
}

std::string
YupielTypeSystem::exprToString(const YupielTypeExpr& expr)
{
  switch (expr.kind)
    {
    case YupielTypeExpr::SORT_APP:
      {
	std::string s = Token::name(expr.head);
	if (!(expr.indexArgs.empty()))
	  {
	    s += "{";
	    for (size_t i = 0; i < expr.indexArgs.size(); ++i)
	      {
		if (i > 0)
		  s += ",";
		s += expr.indexArgs[i];
	      }
	    s += "}";
	  }
	return s;
      }
    case YupielTypeExpr::UNIVERSE:
      return expr.universe == 0 ? std::string("Type") :
	std::string("Type") + std::to_string(expr.universe);
    case YupielTypeExpr::PI:
      return std::string("(") + Token::name(expr.binder) + " : " +
	exprToString(*expr.domain) + ") => " + exprToString(*expr.codomain);
    case YupielTypeExpr::SIGMA:
      return std::string("(") + Token::name(expr.binder) + " : " +
	exprToString(*expr.domain) + ") {" + exprToString(*expr.codomain) + "}";
    case YupielTypeExpr::BINDER:
      return std::string("(") + Token::name(expr.binder) + " : " +
	exprToString(*expr.domain) + ")";
    case YupielTypeExpr::KIND:
      {
	std::string s = "[";
	for (int i = 0; i < expr.kindSorts.length(); ++i)
	  {
	    if (i > 0)
	      s += " ";
	    s += Token::name(expr.kindSorts[i]);
	  }
	s += "]";
	return s;
      }
    default:
      return "error";
    }
}

int
YupielTypeSystem::checkSortApp(YupielTypeExpr& expr,
			       const Vector<BinderInfo>& ctx,
			       MixfixModule* module, int lineNr)
{
  //
  //	A binder used as a type must itself be a universe binder,
  //	e.g. the A in (A : Type) -> (x : A) -> Id{A, x, x}.
  //
  if (const BinderInfo* binder = findBinder(ctx, expr.head))
    {
      if (expr.indexArgs.empty())
	{
	  if (binder->type->kind != YupielTypeExpr::UNIVERSE)
	    {
	      IssueWarning(LineNumber(lineNr) << ": binder " <<
			   QUOTE(Token::name(binder->code)) <<
			   " is used as a type but is not a universe binder.");
	      return -1;
	    }
	  return binder->type->universe;
	}
      //
      //	Binder-headed application A{x,...}: beta-reduce
      //	through the binder's Pi type, checking each argument
      //	against the corresponding domain, and check the
      //	reduced type, which is the type of the application.
      //	E.g. A{false} for A : (i : Bool) => Type has type
      //	Type, and A{r} for A : (i : Bool) => Vec{B, i} is
      //	Vec{B, r}.
      //
      std::unique_ptr<YupielTypeExpr> reduced = betaReduceApp(expr, ctx);
      if (!reduced)
	{
	  IssueWarning(LineNumber(lineNr) << ": binder " <<
		       QUOTE(Token::name(binder->code)) <<
		       " is not a Pi binder, but it is applied to " <<
		       expr.indexArgs.size() << " argument(s) in type " <<
		       exprToString(expr) << '.');
	  return -1;
	}
      {
	const YupielTypeExpr* cur = binder->type;
	if (cur->kind == YupielTypeExpr::BINDER)
	  cur = cur->domain.get();
	for (size_t i = 0; i < expr.indexArgs.size(); ++i)
	  {
	    //	betaReduceApp succeeded, so cur is a Pi type here.
	    if (!checkIndexTermAgainst(parseTermArg(expr.indexArgs[i]),
				       *cur->domain, ctx, module))
	      {
		std::string shownArg = trim(expr.indexArgs[i]);
		while (!(shownArg.empty()) && shownArg.back() == '`')
		  shownArg.pop_back();
		IssueWarning(LineNumber(lineNr) << ": argument " << shownArg <<
			     " of binder " << QUOTE(Token::name(binder->code)) <<
			     " does not have the expected type " <<
			     exprToString(*cur->domain) << '.');
		return -1;
	      }
	    cur = cur->codomain.get();
	    if (cur->kind == YupielTypeExpr::BINDER)
	      cur = cur->domain.get();
	  }
      }
      return checkType(*reduced, ctx, module, lineNr);
    }

  Family fam;
  if (lookupFamily(module, expr.head, fam))
    {
      int arity = fam.arity();
      if (static_cast<int>(expr.indexArgs.size()) != arity)
	{
	  IssueWarning(LineNumber(lineNr) << ": sort family " <<
		       QUOTE(Token::name(expr.head)) << " expects " << arity <<
		       " index argument(s) but got " << expr.indexArgs.size() <<
		       " in type " << exprToString(expr) << '.');
	  return -1;
	}

	  //
	  //	Element type named by the first index argument, for the
	  //	dependent parameters (Id): later arguments must have it.
	  //
	  std::unique_ptr<YupielTypeExpr> elemType;
	  if (arity > 0)
	    elemType = parseTypeWordOrApp(expr.indexArgs[0]);
      for (int i = 0; i < arity; ++i)
	{
	  const std::string& arg = expr.indexArgs[i];
	  int paramHead = fam.paramHeads[i];
	  if (paramHead == -2)
	    {
	      //
	      //	A universe parameter expects a sort: a sort declared
	      //	in this module, a declared family head, a universe
	      //	name, or a universe binder in scope.
	      //
	      std::string word = trim(arg);
	      while (!(word.empty()) && word.back() == '`')
		word.pop_back();	// bubble artifact, cf. makeSortApp
	      bool singleWord = !(word.empty()) &&
		word.find_first_of(" \t({[`") == std::string::npos;
	      if (singleWord)
		{
		  int argCode = Token::encode(word.c_str());
		  const BinderInfo* binder = findBinder(ctx, argCode);
		  if (binder != 0)
		    {
		      if (binder->type->kind != YupielTypeExpr::UNIVERSE)
			{
			  IssueWarning(LineNumber(lineNr) <<
			    ": index argument " << word << " has type " <<
			    exprToString(*binder->type) << " but sort family " <<
			    QUOTE(Token::name(expr.head)) <<
			    " expects a sort (Type) argument.");
			  return -1;
			}
		      if (fam.paramLevels[i] > 0 &&
			  binder->type->universe != fam.paramLevels[i] - 1)
			{
			  int expected = fam.paramLevels[i] - 1;
			  IssueWarning(LineNumber(lineNr) <<
			    ": index argument " << word <<
			    " has universe level " << binder->type->universe <<
			    ", but sort family " <<
			    QUOTE(Token::name(expr.head)) <<
			    " expects a " <<
			    (expected == 0 ? std::string("Type") :
			     std::string("Type") + std::to_string(expected)) <<
			    " argument.");
			  return -1;
			}
		    }
		  else if (module != 0 && module->findSort(argCode) == 0)
		    {
		      int lvl;
		      Family argFam;
		      if (isUniverseCode(argCode, lvl))
			{
			  if (fam.paramLevels[i] > 0 && lvl != fam.paramLevels[i] - 1)
			    {
			      int expected = fam.paramLevels[i] - 1;
			      IssueWarning(LineNumber(lineNr) <<
				": index argument " << word <<
				" has universe level " << lvl << ", but sort family " <<
				QUOTE(Token::name(expr.head)) << " expects a " <<
				(expected == 0 ? std::string("Type") :
				 std::string("Type") + std::to_string(expected)) <<
				" argument.");
			      return -1;
			    }
			}
		      else if (!lookupFamily(module, argCode, argFam))
			{
			  IssueWarning(LineNumber(lineNr) <<
			    ": index argument " << word <<
			    " is not a declared sort, but sort family " <<
			    QUOTE(Token::name(expr.head)) <<
			    " expects a sort (Type) argument.");
			}
		    }
		}
	      continue;
	    }
	  if (paramHead == -4)
	    {
	      //
	      //	Dependent parameter (Id): the argument must have the
	      //	element type named by the first index argument.
	      //
	      if (elemType &&
		  !checkIndexTermAgainst(parseTermArg(arg), *elemType, ctx, module))
		{
		  std::string shownArg = trim(arg);
		  while (!(shownArg.empty()) && shownArg.back() == '`')
		    shownArg.pop_back();
		  IssueWarning(LineNumber(lineNr) <<
		    ": index argument " << shownArg <<
		    " does not have the element type " <<
		    exprToString(*elemType) << " expected by sort family " <<
		    QUOTE(Token::name(expr.head)) << '.');
		  return -1;
		}
	      continue;
	    }
	  if (paramHead == Token::encode("Nat"))
	    {
	      //
	      //	A Nat parameter takes a Nat term: literals, Nat-typed
	      //	binder variables and sums are checked precisely,
	      //	compound terms included; opaque forms stay loose.
	      //
	      if (!checkIndexTermNat(parseTermArg(arg), ctx, module))
		{
		  std::string shownArg = trim(arg);
		  while (!(shownArg.empty()) && shownArg.back() == '`')
		    shownArg.pop_back();
		  IssueWarning(LineNumber(lineNr) <<
		    ": index argument " << shownArg <<
		    " is not a Nat index, but sort family " <<
		    QUOTE(Token::name(expr.head)) <<
		    " expects an argument of type " << QUOTE("Nat") << '.');
		  return -1;
		}
	      continue;
	    }
	  if (paramHead < 0)
	    continue;	// complex parameter: loose check
	  //
	  //	Remaining parameter sorts: single-word indices are
	  //	checked precisely (a binder name must have the declared
	  //	parameter type, and a sort name must be that type).
	  //	(Nat parameters, dependent parameters and universe
	  //	parameters were handled above, compound terms included.)
	  //
	  //
	  std::string word = trim(arg);
	  bool singleWord = !(word.empty()) &&
	    word.find_first_of(" \t({[`") == std::string::npos;
	  if (!singleWord)
	    continue;
	  const BinderInfo* binder = findBinder(ctx, Token::encode(word.c_str()));
	  if (binder != 0)
	    {
	      YupielTypeExpr* bt = binder->type;
	      if (bt->kind == YupielTypeExpr::SORT_APP && bt->head != paramHead)
		{
		  IssueWarning(LineNumber(lineNr) <<
			       ": index argument " << word << " has type " <<
			       exprToString(*bt) << " but sort family " <<
			       QUOTE(Token::name(expr.head)) <<
			       " expects an argument of type " <<
			       QUOTE(Token::name(paramHead)) << '.');
		  return -1;
		}
	      continue;
	    }
	  int argCode = Token::encode(word.c_str());
	  if (module != 0 && module->findSort(argCode) != 0 && argCode != paramHead)
	    {
	      IssueWarning(LineNumber(lineNr) <<
			   ": index argument " << word <<
			   " is a sort, but sort family " <<
			   QUOTE(Token::name(expr.head)) <<
			   " expects an argument of type " <<
			   QUOTE(Token::name(paramHead)) << '.');
	      return -1;
	    }
	}
      return fam.resultLevel;
    }

  //
  //	No family known in this module: a legacy parameterized sort
  //	(Set{X}), a plain sort, or an application of an undeclared
  //	family. All of these keep the exact legacy behaviour (the
  //	legacy checkType in SyntacticPreModule warns about and
  //	declares such sorts), so there is nothing to report here.
  //
  return 0;
}

int
YupielTypeSystem::checkType(YupielTypeExpr& expr,
			    const Vector<BinderInfo>& ctx,
			    MixfixModule* module, int lineNr)
{
  switch (expr.kind)
    {
    case YupielTypeExpr::ERROR:
      return -1;
    case YupielTypeExpr::UNIVERSE:
      return expr.universe + 1;	// Type_n : Type_{n+1} (no Type : Type)
    case YupielTypeExpr::SORT_APP:
      return checkSortApp(expr, ctx, module, lineNr);
    case YupielTypeExpr::KIND:
      return 0;	// legacy bracketed type lives in Type0
    case YupielTypeExpr::BINDER:
      return checkType(*expr.domain, ctx, module, lineNr);
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      {
	int domainLevel = checkType(*expr.domain, ctx, module, lineNr);
	if (domainLevel < 0)
	  return -1;
	if (findBinder(ctx, expr.binder) != 0)
	  {
	    IssueWarning(LineNumber(lineNr) << ": duplicate binder " <<
			 QUOTE(Token::name(expr.binder)) << " in type " <<
			 exprToString(expr) << '.');
	    return -1;
	  }
	Vector<BinderInfo> innerCtx = ctx;
	BinderInfo info;
	info.code = expr.binder;
	info.type = expr.domain.get();
	info.usage = expr.usage;
	info.level = domainLevel;
	innerCtx.append(info);
	int codomainLevel = checkType(*expr.codomain, innerCtx, module, lineNr);
	if (codomainLevel < 0)
	  return -1;
	int uses = countBinderUses(*expr.codomain, expr.binder);
	if (expr.usage == YUP_LINEAR && uses != 1)
	  {
	    IssueWarning(LineNumber(lineNr) << ": linear binder " <<
			 QUOTE(Token::name(expr.binder)) << " is used " << uses <<
			 " time(s) in " << exprToString(expr) <<
			 ", but a linear binder must be used exactly once.");
	    return -1;
	  }
	if (expr.usage == YUP_AFFINE && uses > 1)
	  {
	    IssueWarning(LineNumber(lineNr) << ": affine binder " <<
			 QUOTE(Token::name(expr.binder)) << " is used " << uses <<
			 " times in " << exprToString(expr) <<
			 ", but an affine binder may be used at most once.");
	    return -1;
	  }
	return std::max(domainLevel, codomainLevel);
    }
    }
  return -1;
}

bool
YupielTypeSystem::declareSortFamily(int nameCode, int lineNr,
				    const Vector<Token>& paramTokens,
				    int universeCode, MixfixModule* module)
{
  int resultLevel;
  if (!isUniverseCode(universeCode, resultLevel))
    {
      IssueWarning(LineNumber(lineNr) << ": dependent sort family " <<
		   QUOTE(Token::name(nameCode)) <<
		   " must end in a universe such as " << QUOTE("Type") <<
		   ", not " << QUOTE(Token::name(universeCode)) << '.');
      return false;
    }
  if (localFamilies.find(nameCode) != localFamilies.end())
    {
      IssueWarning(LineNumber(lineNr) << ": redeclaration of sort family " <<
		   QUOTE(Token::name(nameCode)) << '.');
      return false;
    }
  //
  //	Split the flattened parameter encoding on top-level commas.
  //
  Vector<Vector<Token> > groups;
  Vector<Token> current;
  int depth = 0;
  for (int i = 0; i < paramTokens.length(); ++i)
    {
      const char* n = Token::name(paramTokens[i].code());
      if (strcmp(n, "(") == 0 || strcmp(n, "[") == 0)
	++depth;
      else if (strcmp(n, ")") == 0 || strcmp(n, "]") == 0)
	--depth;
      if (depth == 0 && strcmp(n, ",") == 0)
	{
	  if (!(current.empty()))
	    groups.append(current);
	  current.clear();
	}
      else
	current.append(paramTokens[i]);
    }
  if (!(current.empty()))
    groups.append(current);

  Family fam;
  fam.resultLevel = resultLevel;
  std::vector<std::unique_ptr<YupielTypeExpr> > keepAlive;
  Vector<BinderInfo> ctx;
  bool ok = true;
  for (int g = 0; g < groups.length(); ++g)
    {
      auto expr = parseType(groups[g], false);
      int binderCode = -1;
      YupielTypeExpr* paramType = expr.get();
      if (expr->kind == YupielTypeExpr::BINDER)
	{
	  binderCode = expr->binder;
	  paramType = expr->domain.get();
	  if (findBinder(ctx, binderCode) != 0)
	    {
	      IssueWarning(LineNumber(lineNr) << ": duplicate parameter binder " <<
			   QUOTE(Token::name(binderCode)) << " in declaration of sort family " <<
			   QUOTE(Token::name(nameCode)) << '.');
	      ok = false;
	    }
	}
      int level = checkType(*paramType, ctx, module, lineNr);
      if (level < 0)
	ok = false;
      int paramHead;
      switch (paramType->kind)
	{
	case YupielTypeExpr::SORT_APP:
	  paramHead = paramType->head;
	  break;
	case YupielTypeExpr::UNIVERSE:
	  paramHead = -2;
	  break;
	default:
	  paramHead = -3;
	  break;
	}
      fam.paramHeads.append(paramHead);
      fam.paramLevels.append(level < 0 ? 0 : level);
      fam.paramBinderCodes.append(binderCode);
      if (binderCode >= 0)
	{
	  BinderInfo info;
	  info.code = binderCode;
	  info.type = paramType;
	  info.usage = expr->usage;
	  info.level = level;
	  ctx.append(info);
	}
      keepAlive.push_back(std::move(expr));
    }
  localFamilies[nameCode] = fam;
  //
  //	Record the signature on the carrier Sort so modules that
  //	import this sort can still check family applications.
  //
  if (module != 0)
    {
      if (Sort* sort = module->findSort(nameCode))
	sort->setFamilyInfo(fam.paramHeads, fam.paramLevels, fam.resultLevel);
    }
  return ok;
}

Sort*
YupielTypeSystem::internNamedSort(MixfixModule* module, int code, int lineNr)
{
  Sort* sort = module->findSort(code);
  if (sort == 0)
    {
      sort = module->addSort(code);
      sort->setLineNumber(lineNr);
    }
  return sort;
}

//
//	Intern the carrier sort of universe Type<level>, named
//	Type0, Type1, ... (not Type, which is META-TERM's sort in
//	the prelude), and record it as a top of this module's sort
//	grapgh: SyntacticPreModule inserts a subsort edge from
//	every sort of the module to each universe sort before the
//	sort set is closed.
//
Sort*
YupielTypeSystem::internUniverseSort(MixfixModule* module, int level, int lineNr,
				     bool carrierUse)
{
  std::string name = std::string("Type") + std::to_string(level);
  Sort* sort = internNamedSort(module, Token::encode(name.c_str()), lineNr);
  //
  //	Only a carrier use (a type variable appearing as an
  //	element type, e.g. the A in Vec{A, n}) flags the sort as
  //	a graph top. A binder domain such as (T : Type) -- where
  //	Type may be a genuine module sort, as in META-TERM --
  //	must not: that phantom Type0 stays an ordinary sort.
  //
  if (carrierUse)
    sort->setUniverseTop();
  return sort;
}

bool
YupielTypeSystem::hasDependentFamilies(MixfixModule* module)
{
  if (module == 0)
    return false;
  if (!(localFamilies.empty()))
    return true;
  for (Sort* s : module->getSorts())
    if (s->isSortFamily())
      return true;
  return false;
}

static bool
codeInVector(const Vector<int>& v, int code)
{
  for (int c : v)
    if (c == code)
      return true;
  return false;
}

static void
collectBoundNames(YupielTypeExpr& expr, Vector<int>& bound)
{
  switch (expr.kind)
    {
    case YupielTypeExpr::BINDER:
      bound.append(expr.binder);
      collectBoundNames(*expr.domain, bound);
      break;
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      bound.append(expr.binder);
      collectBoundNames(*expr.domain, bound);
      collectBoundNames(*expr.codomain, bound);
      break;
    default:
      break;
    }
}

static bool
isIdentifierWord(const std::string& word)
{
  if (word.empty())
    return false;
  unsigned char first = static_cast<unsigned char>(word[0]);
  if (!(std::isalpha(first) || first == '_'))
    return false;
  for (char ch : word)
    {
      unsigned char u = static_cast<unsigned char>(ch);
      if (!(std::isalnum(u) || ch == '_' || ch == '\''))
	return false;
    }
  return true;
}


//
//  Index-argument terms: parsing, normalization, conversion.
//
//  parseTermArg reads one index argument string. Atoms are
//  numerals, binder/sort words and zero; '+' builds flattened
//  sums. Anything outside that fragment (spaces, parentheses,
//  succ n, applications) is OPAQUE and keeps loose checking and
//  textual identity, exactly as before. normalizeTerm folds
//  closed arithmetic and linearizes sums: variables sorted by
//  token code, then one literal. So 1+1 and 2, zero and 0,
//  1+n and n+1, n+1+1 and n+2 all have the same normal form.
//

YupielTermExpr
YupielTypeSystem::parseTermArg(const std::string& arg)
{
  YupielTermExpr term;
  std::string cleaned;
  for (char c : trim(arg))
    {
      if (c != '`')
	cleaned += c;
    }
  term.opaque = cleaned;
  if (cleaned.empty() ||
      cleaned.find_first_of(" \t({[") != std::string::npos)
    return term;
  std::vector<std::string> atoms;
  size_t start = 0;
  for (size_t i = 0; i <= cleaned.size(); ++i)
    {
      if (i == cleaned.size() || cleaned[i] == '+')
	{
	  atoms.push_back(cleaned.substr(start, i - start));
	  start = i + 1;
	}
    }
  std::vector<YupielTermExpr> parts;
  for (const std::string& atom : atoms)
    {
      if (atom.empty())
	return term;
      bool numeral = true;
      for (char c : atom)
	if (!(c >= '0' && c <= '9'))
	  numeral = false;
      YupielTermExpr part;
      if (numeral)
	{
	  part.kind = YupielTermExpr::LIT;
	  part.lit = strtol(atom.c_str(), 0, 10);
	}
      else if (atom == "zero")
	{
	  part.kind = YupielTermExpr::LIT;
	  part.lit = 0;
	}
      else if (isIdentifierWord(atom))
	{
	  part.kind = YupielTermExpr::VAR;
	  part.var = Token::encode(atom.c_str());
	}
      else
	return term;
      parts.push_back(part);
    }
  if (parts.size() == 1)
    return parts[0];
  term.kind = YupielTermExpr::ADD;
  term.args = parts;
  return term;
}

YupielTermExpr
YupielTypeSystem::normalizeTerm(const YupielTermExpr& term)
{
  std::map<int, int> rename;
  return normalizeTerm(term, rename);
}

YupielTermExpr
YupielTypeSystem::normalizeTerm(const YupielTermExpr& term,
				const std::map<int, int>& rename)
{
  switch (term.kind)
    {
    case YupielTermExpr::LIT:
    case YupielTermExpr::OPAQUE:
      return term;
    case YupielTermExpr::VAR:
      {
	YupielTermExpr t = term;
	std::map<int, int>::const_iterator it = rename.find(t.var);
	if (it != rename.end())
	  t.var = it->second;
	return t;
      }
    case YupielTermExpr::ADD:
      {
	std::map<int, long> vars;
	long constant = 0;
	std::vector<YupielTermExpr> stack = term.args;
	while (!(stack.empty()))
	  {
	    YupielTermExpr t = normalizeTerm(stack.back(), rename);
	    stack.pop_back();
	    if (t.kind == YupielTermExpr::LIT)
	      constant += t.lit;
	    else if (t.kind == YupielTermExpr::VAR)
	      ++vars[t.var];
	    else if (t.kind == YupielTermExpr::ADD)
	      for (const YupielTermExpr& x : t.args)
		stack.push_back(x);
	    else
	      return term;
	  }
	std::vector<YupielTermExpr> parts;
	for (const auto& kv : vars)
	  {
	    for (long i = 0; i < kv.second; ++i)
	      {
		YupielTermExpr v;
		v.kind = YupielTermExpr::VAR;
		v.var = kv.first;
		parts.push_back(v);
	      }
	  }
	if (constant != 0 || parts.empty())
	  {
	    YupielTermExpr l;
	    l.kind = YupielTermExpr::LIT;
	    l.lit = constant;
	    parts.push_back(l);
	  }
	if (parts.size() == 1)
	  return parts[0];
	YupielTermExpr result;
	result.kind = YupielTermExpr::ADD;
	result.args = parts;
	return result;
      }
    }
  return term;
}

std::string
YupielTypeSystem::termToString(const YupielTermExpr& term)
{
  switch (term.kind)
    {
    case YupielTermExpr::LIT:
      return std::to_string(term.lit);
    case YupielTermExpr::VAR:
      return Token::name(term.var);
    case YupielTermExpr::ADD:
      {
	std::string s;
	for (size_t i = 0; i < term.args.size(); ++i)
	  {
	    if (i > 0)
	      s += "+";
	    s += termToString(term.args[i]);
	  }
	return s;
      }
    default:
      return term.opaque;
    }
}

static bool
termStructEqual(const YupielTermExpr& a, const YupielTermExpr& b)
{
  if (a.kind != b.kind)
    return false;
  switch (a.kind)
    {
    case YupielTermExpr::LIT:
      return a.lit == b.lit;
    case YupielTermExpr::VAR:
      return a.var == b.var;
    case YupielTermExpr::ADD:
      if (a.args.size() != b.args.size())
	return false;
      for (size_t i = 0; i < a.args.size(); ++i)
	if (!termStructEqual(a.args[i], b.args[i]))
	  return false;
      return true;
    default:
      return a.opaque == b.opaque;
    }
}

bool
YupielTypeSystem::convertTerm(const YupielTermExpr& a, const YupielTermExpr& b,
			      const std::map<int, int>& rename)
{
  return termStructEqual(normalizeTerm(a, rename), normalizeTerm(b));
}

std::string
YupielTypeSystem::substituteWords(const std::string& text,
				  const std::map<int, int>& rename)
{
  if (rename.empty())
    return text;
  std::string out;
  size_t i = 0;
  while (i < text.size())
    {
      unsigned char c = static_cast<unsigned char>(text[i]);
      if (std::isalpha(c) || c == '_')
	{
	  size_t j = i;
	  while (j < text.size() &&
		 (std::isalnum(static_cast<unsigned char>(text[j])) ||
		  text[j] == '_' || text[j] == '\''))
	    ++j;
	  int code = Token::encode(text.substr(i, j - i).c_str());
	  std::map<int, int>::const_iterator it = rename.find(code);
	  out += (it == rename.end()) ? text.substr(i, j - i)
	    : Token::name(it->second);
	  i = j;
	}
      else
	{
	  out += text[i];
	  ++i;
	}
    }
  return out;
}

std::string
YupielTypeSystem::normalizeArgString(const std::string& arg)
{
  return termToString(normalizeTerm(parseTermArg(arg)));
}

std::string
YupielTypeSystem::canonicalArgString(const std::string& arg,
				     const std::map<int, int>& rename)
{
  return termToString(normalizeTerm(parseTermArg(arg), rename));
}

bool
YupielTypeSystem::convertUniverseArg(const std::string& a, const std::string& b,
				     const Vector<BinderInfo>& ctxA,
				     const Vector<BinderInfo>& ctxB,
				     const std::map<int, int>& rename)
{
  std::string wa = trim(a);
  std::string wb = trim(b);
  while (!(wa.empty()) && wa.back() == '`')
    wa.pop_back();
  while (!(wb.empty()) && wb.back() == '`')
    wb.pop_back();
  auto singleWord = [](const std::string& w) {
    return !(w.empty()) &&
      w.find_first_of(" \t({[`") == std::string::npos;
  };
  if (singleWord(wa) && singleWord(wb))
    {
      int codeA = Token::encode(wa.c_str());
      int codeB = Token::encode(wb.c_str());
      std::map<int, int>::const_iterator it = rename.find(codeA);
      if (it != rename.end())
	codeA = it->second;
      if (codeA != codeB)
	return false;
      const BinderInfo* ba = findBinder(ctxA, Token::encode(wa.c_str()));
      const BinderInfo* bb = findBinder(ctxB, codeB);
      if (ba != 0 && bb != 0)
	{
	  if (ba->type->kind == YupielTypeExpr::UNIVERSE &&
	      bb->type->kind == YupielTypeExpr::UNIVERSE)
	    return ba->type->universe == bb->type->universe;
	  return ba->type->kind == bb->type->kind;
	}
      return ba == bb;
    }
  return substituteWords(wa, rename) == wb;
}

bool
YupielTypeSystem::convertType(const YupielTypeExpr& a, const YupielTypeExpr& b,
			      const Vector<BinderInfo>& ctxA,
			      const Vector<BinderInfo>& ctxB,
			      MixfixModule* module)
{
  std::map<int, int> rename;
  return convertTypeRec(a, b, ctxA, ctxB, rename, module);
}

bool
YupielTypeSystem::convertTypeRec(const YupielTypeExpr& a, const YupielTypeExpr& b,
				 const Vector<BinderInfo>& ctxA,
				 const Vector<BinderInfo>& ctxB,
				 std::map<int, int>& rename,
				 MixfixModule* module)
{
  if (a.kind == YupielTypeExpr::ERROR || b.kind == YupielTypeExpr::ERROR)
    return a.kind == b.kind;
  if (a.kind != b.kind)
    return false;
  switch (a.kind)
    {
    case YupielTypeExpr::SORT_APP:
      {
	//
	//	Beta-reduce binder-headed applications first: A{false}
	//	for A : (i : Bool) => Type converts with Type, and
	//	A{r} with Vec{B, r} for A : (i : Bool) => Vec{B, i}.
	//	(The head guard keeps a degenerate A{i} ~> A{i} type
	//	from looping.)
	//
	if (!(a.indexArgs.empty()))
	  {
	    std::unique_ptr<YupielTypeExpr> red = betaReduceApp(a, ctxA);
	    if (red && !(red->kind == YupielTypeExpr::SORT_APP &&
			 red->head == a.head))
	      return convertTypeRec(*red, b, ctxA, ctxB, rename, module);
	  }
	if (!(b.indexArgs.empty()))
	  {
	    std::unique_ptr<YupielTypeExpr> red = betaReduceApp(b, ctxB);
	    if (red && !(red->kind == YupielTypeExpr::SORT_APP &&
			 red->head == b.head))
	      return convertTypeRec(a, *red, ctxA, ctxB, rename, module);
	  }
	const BinderInfo* ba = findBinder(ctxA, a.head);
	std::map<int, int>::const_iterator it = rename.find(a.head);
	int ahead = (it == rename.end()) ? a.head : it->second;
	if (ahead != b.head)
	  return false;
	const BinderInfo* bb = findBinder(ctxB, b.head);
	if (ba != 0 || bb != 0)
	  {
	    if (ba == 0 || bb == 0)
	      return false;
	    if (!(a.indexArgs.empty()) || !(b.indexArgs.empty()))
	      return false;
	    if (ba->type->kind == YupielTypeExpr::UNIVERSE &&
		bb->type->kind == YupielTypeExpr::UNIVERSE)
	      return ba->type->universe == bb->type->universe;
	    return convertTypeRec(*ba->type, *bb->type, ctxA, ctxB, rename, module);
	  }
	if (a.indexArgs.size() != b.indexArgs.size())
	  return false;
	Family fam;
	bool haveFam = lookupFamily(module, a.head, fam);
	for (size_t i = 0; i < a.indexArgs.size(); ++i)
	  {
	    int paramHead = (haveFam && i < static_cast<size_t>(fam.arity()))
	      ? fam.paramHeads[i] : -3;
	    if (paramHead == -2)
	      {
		if (!convertUniverseArg(a.indexArgs[i], b.indexArgs[i],
					ctxA, ctxB, rename))
		  return false;
	      }
	    else if (!convertTerm(parseTermArg(a.indexArgs[i]),
				  parseTermArg(b.indexArgs[i]), rename))
	      return false;
	  }
	return true;
      }
    case YupielTypeExpr::UNIVERSE:
      return a.universe == b.universe;
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      {
	if (!convertTypeRec(*a.domain, *b.domain, ctxA, ctxB, rename, module))
	  return false;
	Vector<BinderInfo> ctxA2;
	Vector<BinderInfo> ctxB2;
	for (int i = 0; i < ctxA.length(); ++i)
	  if (ctxA[i].code != a.binder)
	    ctxA2.append(ctxA[i]);
	for (int i = 0; i < ctxB.length(); ++i)
	  if (ctxB[i].code != b.binder)
	    ctxB2.append(ctxB[i]);
	BinderInfo ia;
	ia.code = a.binder;
	ia.type = a.domain.get();
	ia.usage = a.usage;
	ia.level = 0;
	ctxA2.append(ia);
	BinderInfo ib;
	ib.code = b.binder;
	ib.type = b.domain.get();
	ib.usage = b.usage;
	ib.level = 0;
	ctxB2.append(ib);
	std::map<int, int>::iterator old = rename.find(a.binder);
	bool hadOld = (old != rename.end());
	int oldVal = hadOld ? old->second : -1;
	rename[a.binder] = b.binder;
	bool r = convertTypeRec(*a.codomain, *b.codomain, ctxA2, ctxB2, rename, module);
	if (hadOld)
	  rename[a.binder] = oldVal;
	else
	  rename.erase(a.binder);
	return r;
      }
    case YupielTypeExpr::BINDER:
      return convertTypeRec(*a.domain, *b.domain, ctxA, ctxB, rename, module);
    case YupielTypeExpr::KIND:
      return a.kindSorts == b.kindSorts;
    default:
      return false;
    }
}

//
//  Canonical string of a type expression, for carrier interning:
//  index arguments normalized (see term conversion) and Pi/Sigma
//  binders alpha-renamed to v0, v1, ... in encounter order, so
//  convertible types have the same canonical string. The map
//  rename carries binder code -> canonical name in scope.
//
std::string
YupielTypeSystem::canonicalTypeString(const YupielTypeExpr& expr,
				      std::map<int, std::string>& rename,
				      int& fresh)
{
  switch (expr.kind)
    {
    case YupielTypeExpr::SORT_APP:
      {
	std::map<int, std::string>::const_iterator rit = rename.find(expr.head);
	std::string s = (rit == rename.end())
	  ? Token::name(expr.head) : rit->second;
	if (!(expr.indexArgs.empty()))
	  {
	    std::map<int, int> codeRename;
	    for (const auto& kv : rename)
	      codeRename[kv.first] = Token::encode(kv.second.c_str());
	    s += "{";
	    for (size_t i = 0; i < expr.indexArgs.size(); ++i)
	      {
		if (i > 0)
		  s += ",";
		s += canonicalArgString(expr.indexArgs[i], codeRename);
	      }
	    s += "}";
	  }
	return s;
      }
    case YupielTypeExpr::UNIVERSE:
      return expr.universe == 0 ? std::string("Type") :
	std::string("Type") + std::to_string(expr.universe);
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      {
	std::string freshName = std::string("v") + std::to_string(fresh++);
	std::map<int, std::string>::iterator old = rename.find(expr.binder);
	bool hadOld = (old != rename.end());
	std::string oldVal = hadOld ? old->second : std::string();
	rename[expr.binder] = freshName;
	std::string dom = canonicalTypeString(*expr.domain, rename, fresh);
	std::string cod = canonicalTypeString(*expr.codomain, rename, fresh);
	if (hadOld)
	  rename[expr.binder] = oldVal;
	else
	  rename.erase(expr.binder);
	if (expr.kind == YupielTypeExpr::PI)
	  return "(" + freshName + " : " + dom + ") => " + cod;
	return "(" + freshName + " : " + dom + ") {" + cod + "}";
      }
    case YupielTypeExpr::BINDER:
      {
	std::string freshName = std::string("v") + std::to_string(fresh++);
	std::map<int, std::string>::iterator old = rename.find(expr.binder);
	bool hadOld = (old != rename.end());
	std::string oldVal = hadOld ? old->second : std::string();
	rename[expr.binder] = freshName;
	std::string dom = canonicalTypeString(*expr.domain, rename, fresh);
	if (hadOld)
	  rename[expr.binder] = oldVal;
	else
	  rename.erase(expr.binder);
	return "(" + freshName + " : " + dom + ")";
      }
    case YupielTypeExpr::KIND:
      {
	std::string s = "[";
	for (int i = 0; i < expr.kindSorts.length(); ++i)
	  {
	    if (i > 0)
	      s += " ";
	    s += Token::name(expr.kindSorts[i]);
	  }
	return s + "]";
      }
    default:
      return "error";
    }
}

//
//  Index-term typing for family parameters. For a Nat parameter
//  every atom must be a Nat term: a literal, a sum of Nat terms,
//  a binder whose type converts to Nat, or a schematic word.
//  Opaque compound forms stay loose, as before. For a dependent
//  parameter (Id) atoms must have the element type named by the
//  family's first index argument, again only where a binder is
//  known precisely enough to decide.
//
bool
YupielTypeSystem::checkIndexTermNat(const YupielTermExpr& term,
				    const Vector<BinderInfo>& ctx,
				    MixfixModule* module)
{
  switch (term.kind)
    {
    case YupielTermExpr::LIT:
    case YupielTermExpr::OPAQUE:
      return true;
    case YupielTermExpr::VAR:
      {
	const BinderInfo* binder = findBinder(ctx, term.var);
	if (binder != 0)
	  {
	    YupielTypeExpr natApp;
	    natApp.kind = YupielTypeExpr::SORT_APP;
	    natApp.head = Token::encode("Nat");
	    natApp.fullCode = natApp.head;
	    return convertType(*binder->type, natApp, ctx, ctx, module);
	  }
	if (module != 0 && module->findSort(term.var) != 0)
	  return term.var == Token::encode("Nat");
	return true;
      }
    case YupielTermExpr::ADD:
      for (const YupielTermExpr& part : term.args)
	if (!checkIndexTermNat(part, ctx, module))
	  return false;
      return true;
    }
  return true;
}

bool
YupielTypeSystem::checkIndexTermAgainst(const YupielTermExpr& term,
					const YupielTypeExpr& elemType,
					const Vector<BinderInfo>& ctx,
					MixfixModule* module)
{
  switch (term.kind)
    {
    case YupielTermExpr::LIT:
      return elemType.kind == YupielTypeExpr::SORT_APP &&
	elemType.head == Token::encode("Nat");
    case YupielTermExpr::OPAQUE:
      return true;
    case YupielTermExpr::VAR:
      {
	const BinderInfo* binder = findBinder(ctx, term.var);
	if (binder != 0)
	  return convertType(*binder->type, elemType, ctx, ctx, module);
	return true;
      }
    case YupielTermExpr::ADD:
      for (const YupielTermExpr& part : term.args)
	if (!checkIndexTermAgainst(part, elemType, ctx, module))
	  return false;
      return true;
    }
  return true;
}

//
//  Beta-reduction (see the header): substitute the application
//  arguments for the Pi binders of the head binder's type in
//  its codomain. The instantiation arguments are index strings,
//  substituted textually inside nested index arguments (and
//  nowhere else), which is exactly the fragment of type
//  expressions that can mention the Pi binders.
//
std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::betaReduceApp(const YupielTypeExpr& expr,
				const Vector<BinderInfo>& ctx)
{
  if (expr.kind != YupielTypeExpr::SORT_APP || expr.indexArgs.empty())
    return nullptr;
  const BinderInfo* binder = findBinder(ctx, expr.head);
  if (binder == 0 || binder->type == 0)
    return nullptr;
  const YupielTypeExpr* btype = binder->type;
  if (btype->kind == YupielTypeExpr::BINDER)
    btype = btype->domain.get();
  if (btype == 0 || btype->kind != YupielTypeExpr::PI)
    return nullptr;
  std::unique_ptr<YupielTypeExpr> cur = cloneExpr(*btype);
  for (const std::string& arg : expr.indexArgs)
    {
      if (cur->kind != YupielTypeExpr::PI || cur->codomain == 0)
	return nullptr;
      TypeSubst subst;
      subst.text[cur->binder] = arg;
      std::set<int> shadowed;
      cur = applySubst(*cur->codomain, subst, shadowed);
    }
  return cur;
}

//
//  Parse an index argument that names a type (single word, or a
//  glued family application like Vec{Nat, n}) into a type
//  expression, for dependent-parameter checking. Returns null
//  for anything more compound (checks stay loose there).
//
std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::parseTypeWordOrApp(const std::string& text)
{
  std::string s;
  for (char c : trim(text))
    {
      if (c != '`')
	s += c;
    }
  if (s.empty())
    return 0;
  auto expr = std::make_unique<YupielTypeExpr>();
  expr->kind = YupielTypeExpr::SORT_APP;
  size_t brace = s.find('{');
  if (brace != std::string::npos && brace > 0 &&
      s.back() == '}' && s.find_first_of(" \t") == std::string::npos)
    {
      expr->head = Token::encode(s.substr(0, brace).c_str());
      expr->fullCode = expr->head;
      std::string inner = s.substr(brace + 1, s.size() - brace - 2);
      if (!(trim(inner).empty()))
	expr->indexArgs = splitTopLevel(inner, ',');
      return expr;
    }
  if (s.find_first_of(" \t({[") == std::string::npos)
    {
      int code = Token::encode(s.c_str());
      int lvl;
      if (isUniverseCode(code, lvl))
	{
	  //
	  //	A universe name (the Type in Path{Type, A, B}) is
	  //	the universe type itself, so endpoint binders of
	  //	universe type convert with it.
	  //
	  expr->kind = YupielTypeExpr::UNIVERSE;
	  expr->universe = lvl;
	  expr->head = code;
	  expr->fullCode = code;
	  return expr;
	}
      expr->head = code;
      expr->fullCode = code;
      return expr;
    }
  return 0;
}

void
YupielTypeSystem::considerTypeVar(int code, MixfixModule* module,
				  const Vector<int>& bound, Vector<int>& out)
{
  if (codeInVector(bound, code) || codeInVector(out, code))
    return;
  if (module->findSort(code) != 0)
    return;
  int lvl;
  Family fam;
  if (isUniverseCode(code, lvl))
    return;
  if (lookupFamily(module, code, fam))
    return;
  if (code == Token::encode("Id"))
    return;	// the built-in identity family
  out.append(code);
}

void
YupielTypeSystem::collectCandidates(YupielTypeExpr& expr, MixfixModule* module,
				    const Vector<int>& bound, Vector<int>& out)
{
  switch (expr.kind)
    {
    case YupielTypeExpr::SORT_APP:
      if (expr.indexArgs.empty())
	considerTypeVar(expr.head, module, bound, out);
      //
      //	Arguments of a binder-headed application are terms
      //	(the false in A{false} for A : (i : Bool) => Type),
      //	never type-variable positions.
      //
      if (codeInVector(bound, expr.head))
	break;
      {
	Family fam;
	bool haveFam = lookupFamily(module, expr.head, fam);
	for (std::size_t ai = 0; ai < expr.indexArgs.size(); ++ai)
	  {
	    const std::string& arg = expr.indexArgs[ai];
	    //
	    //	Only an argument filling a universe-typed parameter
	    //	of the family is a type variable (the A in
	    //	Vec{A, n}). Value indices (n, zero, ...) are not:
	    //	seeding `zero` as a binder would misclassify the
	    //	ground length 0 of Vec{A, zero} as a named schematic
	    //	fragment and drop the Vec{A, zero} < Vec{A, n}
	    //	carrier edge that lets nil fill a Vec{A, n} slot.
	    //
	    if (haveFam && ai < fam.paramHeads.length() && fam.paramHeads[ai] != -2)
	      continue;
	    std::string word = trim(arg);
	    while (!(word.empty()) && word.back() == '`')
	      word.pop_back();	// bubble artifact, cf. makeSortApp
	    if (isIdentifierWord(word))
	      considerTypeVar(Token::encode(word.c_str()), module, bound, out);
	  }
      }
      break;
    case YupielTypeExpr::BINDER:
      collectCandidates(*expr.domain, module, bound, out);
      break;
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      collectCandidates(*expr.domain, module, bound, out);
      collectCandidates(*expr.codomain, module, bound, out);
      break;
    default:
      break;
    }
}

Vector<int>
YupielTypeSystem::implicitTypeVarCodes(const Vector<TypeInput>& types,
				       MixfixModule* module)
{
  Vector<int> result;
  if (module == 0 || !hasDependentFamilies(module))
    return result;
  std::vector<std::unique_ptr<YupielTypeExpr> > exprs;
  for (const TypeInput& type : types)
    exprs.push_back(parseType(type.tokens, type.kind));
  Vector<int> bound;
  for (auto& expr : exprs)
    collectBoundNames(*expr, bound);
  for (auto& expr : exprs)
    collectCandidates(*expr, module, bound, result);
  return result;
}

bool
YupielTypeSystem::isBareUniverseBinder(const Vector<Token>& tokens, bool kindFlag,
				       const Vector<BinderInfo>& ctx)
{
  if (kindFlag || tokens.length() != 1)
    return false;
  const BinderInfo* binder = findBinder(ctx, tokens[0].code());
  return binder != 0 && binder->type->kind == YupielTypeExpr::UNIVERSE;
}

bool
YupielTypeSystem::isBinderHeadedApp(const Vector<Token>& tokens, bool kindFlag,
				    const Vector<BinderInfo>& ctx)
{
  if (kindFlag || tokens.length() != 1)
    return false;
  auto expr = parseType(tokens, false);
  return expr->kind == YupielTypeExpr::SORT_APP &&
    !(expr->indexArgs.empty()) && findBinder(ctx, expr->head) != 0;
}

Sort*
YupielTypeSystem::lowerType(YupielTypeExpr& expr, const Vector<BinderInfo>& ctx,
			    MixfixModule* module, int lineNr)
{
  switch (expr.kind)
    {
    case YupielTypeExpr::SORT_APP:
      {
      //
      //	Binder-headed application A{x,...}: beta-reduce
      //	through the binder's Pi type and lower the result
      //	(A{false} for A : (i : Bool) => Type lowers to the
      //	universe carrier; A{r} for A : (i : Bool) => Vec{B, i}
      //	to the Vec{B, r} carrier).
      //
      if (!(expr.indexArgs.empty()))
	{
	  std::unique_ptr<YupielTypeExpr> reduced = betaReduceApp(expr, ctx);
	  if (reduced)
	    return lowerType(*reduced, ctx, module, lineNr);
	}
      if (expr.indexArgs.empty())
	{
	  //
	  //	A bare universe binder used as a type, e.g. the A in
	  //	cons : (A : Type) (n : Nat) A Vec{A, n} -> Vec{A, n+1},
	  //	lowers to the universe sort it ranges over.
	  //
	  if (const BinderInfo* binder = findBinder(ctx, expr.head))
	    {
	      if (binder->type->kind == YupielTypeExpr::UNIVERSE)
		return internUniverseSort(module, binder->type->universe, lineNr, true);
	    }
	  return internNamedSort(module, expr.head, lineNr);
	}
	      //
	      //	Intern by canonical (conversion-normalized) form:
	      //	convertible types such as Vec{Nat, 1+1} and
	      //	Vec{Nat, 2} share one carrier sort. The sort keeps
	      //	the name of the first-seen spelling.
	      //
	      std::map<int, std::string> rename;
	      int fresh = 0;
	      std::string canon = "A:" + canonicalTypeString(expr, rename, fresh);
	      std::map<std::string, Sort*>::const_iterator cit = internedSorts.find(canon);
	      if (cit != internedSorts.end())
		{
		  registerCarrier(cit->second, expr, ctx, module);
		  return cit->second;
		}
	      Sort* carrier = internNamedSort(module, expr.fullCode, lineNr);
	      internedSorts[canon] = carrier;
	      registerCarrier(carrier, expr, ctx, module);
      return carrier;
      }
    case YupielTypeExpr::UNIVERSE:
      return internUniverseSort(module, expr.universe, lineNr, false);
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      {
	std::map<int, std::string> rename;
	int fresh = 0;
	std::string raw = canonicalTypeString(expr, rename, fresh);
	std::string mangled = (expr.kind == YupielTypeExpr::PI) ? "Pi_" : "Sigma_";
	for (char c : raw)
	  {
	    unsigned char u = static_cast<unsigned char>(c);
	    if (isalnum(u) || c == '_' || c == '{' || c == '}' || c == ',')
	      mangled += c;
	    else
	      mangled += '_';
	  }
	std::map<std::string, Sort*>::const_iterator it = internedSorts.find(mangled);
	if (it != internedSorts.end())
	  return it->second;
	Sort* sort = internNamedSort(module, Token::encode(mangled.c_str()), lineNr);
	internedSorts[mangled] = sort;
	return sort;
      }
    case YupielTypeExpr::BINDER:
      return lowerType(*expr.domain, ctx, module, lineNr);
    case YupielTypeExpr::KIND:
      {
	//
	//	Before the sort set is closed a kind type has no KIND
	//	sort yet; intern the member sorts and let the legacy
	//	lowering (SyntacticPreModule::computeType) resolve the
	//	component kind after closing.
	//
	if (expr.kindSorts.empty())
	  return internNamedSort(module, Token::encode("Error"), lineNr);
	Sort* sort = 0;
	for (int i = 0; i < expr.kindSorts.length(); ++i)
	  {
	    Sort* s = internNamedSort(module, expr.kindSorts[i], lineNr);
	    if (i == 0)
	      sort = s;
	  }
	return sort;
      }
    default:
      return internNamedSort(module, Token::encode("Error"), lineNr);
    }
}

//
//	A fragment is a numeral when it consists only of decimal
//	digits; it denotes a length >= 1 when some digit is non-zero
//	(the empty string and all-zero strings denote 0).
//
static bool
isNumeralFragment(const std::string& word, bool& atLeastOne)
{
  atLeastOne = false;
  if (word.empty())
    return false;
  for (char c : word)
    {
      if (!(c >= '0' && c <= '9'))
	return false;
      if (c != '0')
	atLeastOne = true;
    }
  return true;
}

YupielTypeSystem::CarrierFragment
YupielTypeSystem::classifyFragment(const std::string& raw,
				   const Vector<BinderInfo>& ctx,
				   MixfixModule* module)
{
  CarrierFragment frag;
  frag.kind = CarrierFragment::GROUND;
  frag.text = normalizeArgString(raw);
  if (frag.text.empty())
    return frag;
  //
  //  Term-based classification first, on the normalized term:
  //  literals are ground, a binder variable is schematic,
  //  binder+1 is VARP1. (binder+k for k >= 2 keeps the legacy
  //  unnamed-schematic treatment in the textual fallback below,
  //  so the carrier lattice is unchanged for existing forms.)
  //
  YupielTermExpr term = normalizeTerm(parseTermArg(raw));
  if (term.kind == YupielTermExpr::LIT)
    return frag;
  if (term.kind == YupielTermExpr::VAR &&
      findBinder(ctx, term.var) != 0)
    {
      frag.kind = CarrierFragment::VAR;
      frag.binder = frag.text;
      return frag;
    }
  if (term.kind == YupielTermExpr::ADD)
    {
      int varCount = 0;
      int varCode = -1;
      long constant = 0;
      bool linear = true;
      for (const YupielTermExpr& part : term.args)
	{
	  if (part.kind == YupielTermExpr::VAR)
	    {
	      ++varCount;
	      varCode = part.var;
	    }
	  else if (part.kind == YupielTermExpr::LIT)
	    constant += part.lit;
	  else
	    linear = false;
	}
      if (linear && varCount == 1 && constant == 1 &&
	  findBinder(ctx, varCode) != 0)
	{
	  frag.kind = CarrierFragment::VARP1;
	  frag.binder = Token::name(varCode);
	  return frag;
	}
    }
  //
  //  Legacy textual fallback on the normalized fragment text.
  //
  const std::string& word = frag.text;
  int code = Token::encode(word.c_str());
  if (word.size() > 2 && word.compare(word.size() - 2, 2, "+1") == 0)
    {
      std::string base = word.substr(0, word.size() - 2);
      if (findBinder(ctx, Token::encode(base.c_str())) != 0)
	{
	  frag.kind = CarrierFragment::VARP1;
	  frag.binder = base;
	  return frag;
	}
    }
  for (int i = 0; i < ctx.length(); ++i)
    {
      std::string name = Token::name(ctx[i].code);
      if (word.find(name) != std::string::npos)
	{
	  frag.kind = CarrierFragment::VAR;
	  frag.binder = "";
	  return frag;
	}
    }
  bool atLeastOne;
  bool singleWord = word.find_first_of(" \t({[`") == std::string::npos;
  if (singleWord && word != "zero" && !isNumeralFragment(word, atLeastOne))
    {
      //
      //  An undeclared single word in index position is a
      //  schematic fragment (the `vars XS : Vec{n}` idiom),
      //  not a value.
      //
      int lvl;
      Family fam;
      if (module != 0 && module->findSort(code) == 0 &&
	  !isUniverseCode(code, lvl) && !lookupFamily(module, code, fam))
	{
	  frag.kind = CarrierFragment::VAR;
	  frag.binder = "";
	}
    }
  return frag;
}



void
YupielTypeSystem::registerCarrier(Sort* sort, YupielTypeExpr& expr,
				  const Vector<BinderInfo>& ctx, MixfixModule* module)
{
  if (carriers.find(sort) != carriers.end())
    {
      //
      //	The same carrier may first be interned in a context
      //	without its binders (e.g. `vars YS : Vec{Nat, m}` is
      //	checked before the operator that binds m); upgrade
      //	unnamed schematic fragments to named ones when a
      //	binder-aware context shows up later.
      //
      CarrierInfo& info = carriers.find(sort)->second;
      if (info.frags.size() == expr.indexArgs.size())
	{
	  for (std::size_t i = 0; i < info.frags.size(); ++i)
	    {
	      CarrierFragment& f = info.frags[i];
	      if (f.kind == CarrierFragment::VAR && f.binder.empty())
		{
		  CarrierFragment nf = classifyFragment(expr.indexArgs[i], ctx, module);
		  if (nf.kind != CarrierFragment::GROUND && !(nf.binder.empty()))
		    f = nf;
		}
	    }
	}
      return;
    }
  CarrierInfo info;
  info.head = expr.head;
  for (const std::string& arg : expr.indexArgs)
    info.frags.push_back(classifyFragment(arg, ctx, module));
  carriers.insert(std::make_pair(sort, info));
}

std::vector<std::pair<Sort*, Sort*> >
YupielTypeSystem::carrierSubsorts()
{
  //
  //	Fragment inclusion: a ground fragment is covered by every
  //	schematic fragment; binder+1 is covered by binder+1 and by
  //	binder, and covers ground lengths >= 1; schematic fragments
  //	of different binders are incomparable (this keeps the
  //	resulting order acyclic: ground < VARP1 < VAR per binder).
  //
  auto fragmentLeq = [](const CarrierFragment& a,
			const CarrierFragment& b) -> bool
    {
      if (a.text == b.text)
	return true;
      switch (b.kind)
	{
	case CarrierFragment::VAR:
	  if (a.kind == CarrierFragment::GROUND)
	    return true;
	  if (a.kind == CarrierFragment::VARP1)
	    return b.binder.empty() || a.binder == b.binder;
	  //
	  //	VAR <= VAR: an unnamed schematic fragment (n + m) sits
	  //	below every named binder fragment (n), and a named
	  //	fragment is below only itself. Distinct unnamed
	  //	fragments are incomparable. Ranking unnamed below
	  //	named keeps the order acyclic.
	  //
	  if (a.binder.empty() && b.binder.empty())
	    return false;	// textual equality handled above
	  if (a.binder.empty())
	    return true;
	  return a.binder == b.binder;
	case CarrierFragment::VARP1:
	  if (a.kind == CarrierFragment::VARP1)
	    return a.binder == b.binder;
	  if (a.kind == CarrierFragment::GROUND)
	    {
	      bool atLeastOne;
	      return isNumeralFragment(a.text, atLeastOne) && atLeastOne;
	    }
	  return false;
	default:
	  return false;
	}
    };
  auto carrierLeq = [&](const CarrierInfo& a, const CarrierInfo& b) -> bool
    {
      if (a.head != b.head || a.frags.size() != b.frags.size())
	return false;
      for (std::size_t i = 0; i < a.frags.size(); ++i)
	if (!fragmentLeq(a.frags[i], b.frags[i]))
	  return false;
      return true;
    };
  std::vector<std::pair<Sort*, Sort*> > edges;
  for (const auto& xi : carriers)
    for (const auto& yi : carriers)
      {
	if (xi.first != yi.first && carrierLeq(xi.second, yi.second))
	  edges.push_back(std::make_pair(xi.first, yi.first));
      }
  return edges;
}

bool
YupielTypeSystem::checkOpSignature(const Vector<TypeInput>& types,
				   MixfixModule* module, int lineNr)
{
  int nrTypes = types.length();
  if (nrTypes == 0)
    return true;
  std::vector<std::unique_ptr<YupielTypeExpr> > exprs;
  for (int i = 0; i < nrTypes; ++i)
    exprs.push_back(parseType(types[i].tokens, types[i].kind));

  bool ok = true;
  Vector<BinderInfo> ctx;
  //
  //	Seed implicit type variables: free sort names in this
  //	signature (the A in Vec{A, n+1} -> A) are universe binders
  //	quantified over the whole signature.
  //
  std::vector<std::unique_ptr<YupielTypeExpr> > implicitExprs;
  for (int code : implicitTypeVarCodes(types, module))
    {
      auto expr = std::make_unique<YupielTypeExpr>();
      expr->kind = YupielTypeExpr::UNIVERSE;
      expr->universe = 0;
      BinderInfo info;
      info.code = code;
      info.type = expr.get();
      info.usage = YUP_UNRESTRICTED;
      info.level = 1;	// Type : Type1
      ctx.append(info);
      implicitExprs.push_back(std::move(expr));
    }
  //
  //	Domain types, left to right: each may introduce a binder
  //	((x : A)) or refer to binders introduced earlier ((y : Vec{x})).
  //
  for (int i = 0; i < nrTypes - 1; ++i)
    {
      YupielTypeExpr& expr = *exprs[i];
      if (expr.kind == YupielTypeExpr::BINDER)
	{
	  if (findBinder(ctx, expr.binder) != 0)
	    {
	      IssueWarning(LineNumber(lineNr) << ": duplicate binder " <<
			   QUOTE(Token::name(expr.binder)) <<
			   " in operator signature.");
	      ok = false;
	    }
	  int level = checkType(*expr.domain, ctx, module, lineNr);
	  if (level < 0)
	    ok = false;
	  BinderInfo info;
	  info.code = expr.binder;
	  info.type = expr.domain.get();
	  info.usage = expr.usage;
	  info.level = level < 0 ? 0 : level;
	  ctx.append(info);
	}
      else if (checkType(expr, ctx, module, lineNr) < 0)
	ok = false;
      //
      //	Only dependent types get carrier sorts interned here.
      //	Legacy plain/kind types keep the exact legacy semantics
      //	(including: poly arguments do not declare their sorts).
      //
      if (!isLegacyType(types[i].tokens, types[i].kind, module) ||
	  isBareUniverseBinder(types[i].tokens, types[i].kind, ctx) ||
	  isBinderHeadedApp(types[i].tokens, types[i].kind, ctx))
	(void) lowerType(expr, ctx, module, lineNr);	// intern pre-closeSortSet
    }
  //
  //	Range type, checked in the full binder context: this is
  //	where dependence lives, e.g. Vec{succ n}.
  //
  int rangeLevel = checkType(*exprs[nrTypes - 1], ctx, module, lineNr);
  if (rangeLevel < 0)
    ok = false;
  if (!isLegacyType(types[nrTypes - 1].tokens, types[nrTypes - 1].kind, module) ||
      isBareUniverseBinder(types[nrTypes - 1].tokens, types[nrTypes - 1].kind, ctx) ||
      isBinderHeadedApp(types[nrTypes - 1].tokens, types[nrTypes - 1].kind, ctx))
    (void) lowerType(*exprs[nrTypes - 1], ctx, module, lineNr);

  //
  //	Affine/linear usage of the signature binders: a binder's
  //	uses are its occurrences in later domain types and in the
  //	range type. (Uses inside equation/rule bodies are a
  //	statement-level discipline, outside the sort/op scope.)
  //
  for (int c = 0; c < ctx.length(); ++c)
    {
      int binderCode = ctx[c].code;
      int uses = 0;
      for (int i = 0; i < nrTypes - 1; ++i)
	{
	  if (exprs[i]->kind == YupielTypeExpr::BINDER &&
	      exprs[i]->binder == binderCode)
	    continue;	// its own introduction does not count as a use
	  uses += countBinderUses(*exprs[i], binderCode);
	}
      uses += countBinderUses(*exprs[nrTypes - 1], binderCode);
      if (ctx[c].usage == YUP_LINEAR && uses != 1)
	{
	  IssueWarning(LineNumber(lineNr) << ": linear binder " <<
		       QUOTE(Token::name(binderCode)) << " is used " << uses <<
		       " time(s) in the result of this operator, but a linear " <<
		       "binder must be used exactly once.");
	  ok = false;
	}
      if (ctx[c].usage == YUP_AFFINE && uses > 1)
	{
	  IssueWarning(LineNumber(lineNr) << ": affine binder " <<
		       QUOTE(Token::name(binderCode)) << " is used " << uses <<
		       " times in the result of this operator, but an affine " <<
		       "binder may be used at most once.");
	  ok = false;
	}
    }
  return ok;
}

void
YupielTypeSystem::noteCoercion(int smallerCode, int biggerCode)
{
  coercionDecls.append(std::make_pair(smallerCode, biggerCode));
}

//
//	Term-level elaboration: retained operator signatures,
//	inference of term types by unification against the
//	signature telescope, and checking of equation/rule
//	statements by conversion. Only operators declared in
//	this module with dependent signatures are retained;
//	everything else makes inference fail and the statement
//	keeps the legacy kernel behaviour.
//
std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::cloneExpr(const YupielTypeExpr& expr)
{
  auto out = std::make_unique<YupielTypeExpr>();
  out->kind = expr.kind;
  out->head = expr.head;
  out->fullCode = expr.fullCode;
  out->indexArgs = expr.indexArgs;
  out->universe = expr.universe;
  out->binder = expr.binder;
  out->usage = expr.usage;
  out->kindSorts = expr.kindSorts;
  if (expr.domain)
    out->domain = cloneExpr(*expr.domain);
  if (expr.codomain)
    out->codomain = cloneExpr(*expr.codomain);
  return out;
}

static std::string
substituteWordsText(const std::string& text,
		    const std::map<int, std::string>& subst)
{
  if (subst.empty())
    return text;
  std::string out;
  size_t i = 0;
  while (i < text.size())
    {
      unsigned char c = static_cast<unsigned char>(text[i]);
      if (std::isalpha(c) || c == '_')
	{
	  size_t j = i;
	  while (j < text.size() &&
		 (std::isalnum(static_cast<unsigned char>(text[j])) ||
		  text[j] == '_' || text[j] == '\''))
	    ++j;
	  int code = Token::encode(text.substr(i, j - i).c_str());
	  std::map<int, std::string>::const_iterator it = subst.find(code);
	  out += (it == subst.end()) ? text.substr(i, j - i) : it->second;
	  i = j;
	}
      else
	{
	  out += text[i];
	  ++i;
	}
    }
  return out;
}

std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::applySubst(const YupielTypeExpr& expr,
			     const TypeSubst& subst,
			     const std::set<int>& shadowed)
{
  auto out = std::make_unique<YupielTypeExpr>();
  out->usage = expr.usage;
  out->head = expr.head;
  out->fullCode = expr.fullCode;
  switch (expr.kind)
    {
    case YupielTypeExpr::SORT_APP:
      {
	out->kind = YupielTypeExpr::SORT_APP;
	out->binder = expr.binder;
	if (!shadowed.count(expr.head))
	  {
	    std::map<int, std::unique_ptr<YupielTypeExpr> >::const_iterator it =
	      subst.types.find(expr.head);
	    if (it != subst.types.end())
	      {
		if (expr.indexArgs.empty())
		  return cloneExpr(*it->second);
		//
		//	Beta-reduce: the head binder was solved to a
		//	Pi type; push the arguments through its
		//	binders. Fewer arguments than Pi binders is a
		//	partial application (still a Pi type); more is
		//	not an application of this binder at all, and
		//	the textual elaboration below is kept.
		//
		std::map<int, std::string> effHead;
		for (const auto& kv : subst.text)
		  if (!shadowed.count(kv.first))
		    effHead[kv.first] = kv.second;
		std::unique_ptr<YupielTypeExpr> cur = cloneExpr(*it->second);
		bool applied = true;
		for (const std::string& arg : expr.indexArgs)
		  {
		    if (cur->kind != YupielTypeExpr::PI || !(cur->codomain))
		      { applied = false; break; }
		    TypeSubst step;
		    step.text[cur->binder] =
		      normalizeArgString(substituteWordsText(arg, effHead));
		    std::set<int> noShadowStep;
		    cur = applySubst(*cur->codomain, step, noShadowStep);
		  }
		if (applied)
		  return cur;
	      }
	  }
	std::map<int, std::string> eff;
	for (const auto& kv : subst.text)
	  if (!shadowed.count(kv.first))
	    eff[kv.first] = kv.second;
	for (const std::string& arg : expr.indexArgs)
	  out->indexArgs.push_back(
	    normalizeArgString(substituteWordsText(arg, eff)));
	return out;
      }
    case YupielTypeExpr::UNIVERSE:
      out->kind = YupielTypeExpr::UNIVERSE;
      out->universe = expr.universe;
      out->binder = expr.binder;
      return out;
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      {
	out->kind = expr.kind;
	out->binder = expr.binder;
	if (expr.domain)
	  out->domain = applySubst(*expr.domain, subst, shadowed);
	if (expr.codomain)
	  {
	    std::set<int> sh2 = shadowed;
	    sh2.insert(expr.binder);
	    out->codomain = applySubst(*expr.codomain, subst, sh2);
	  }
	return out;
      }
    case YupielTypeExpr::BINDER:
      out->kind = YupielTypeExpr::BINDER;
      out->binder = expr.binder;
      if (expr.domain)
	out->domain = applySubst(*expr.domain, subst, shadowed);
      return out;
    case YupielTypeExpr::KIND:
      out->kind = YupielTypeExpr::KIND;
      out->kindSorts = expr.kindSorts;
      out->binder = expr.binder;
      return out;
    default:
      out->kind = YupielTypeExpr::ERROR;
      out->binder = expr.binder;
      return out;
    }
}

//
//\	Decompose a normalized index term into bindable variables,
//\	rigid variables and a constant. Returns false for opaque
//	or non-linear shapes (caller falls back to text equality).
//
static bool
linearizeTerm(const YupielTermExpr& term, const std::set<int>& bindable,
	      std::map<int, int>& bindVars, std::map<int, int>& rigidVars,
	      long& constant)
{
  bindVars.clear();
  rigidVars.clear();
  constant = 0;
  std::vector<YupielTermExpr> stack(1, term);
  while (!(stack.empty()))
    {
      YupielTermExpr t = stack.back();
      stack.pop_back();
      if (t.kind == YupielTermExpr::LIT)
	constant += t.lit;
      else if (t.kind == YupielTermExpr::VAR)
	{
	  if (bindable.count(t.var))
	    ++bindVars[t.var];
	  else
	    ++rigidVars[t.var];
	}
      else if (t.kind == YupielTermExpr::ADD)
	for (const YupielTermExpr& x : t.args)
	  stack.push_back(x);
      else
	return false;
    }
  return true;
}

bool
YupielTypeSystem::unifyIndexArg(const std::string& paramArg,
				const std::string& argArg,
				TypeSubst& subst)
{
  YupielTermExpr pt = normalizeTerm(parseTermArg(paramArg));
  YupielTermExpr at = normalizeTerm(parseTermArg(argArg));
  std::set<int> bindable;
  for (int b : subst.binders)
    if (!subst.text.count(b) && !subst.types.count(b))
      bindable.insert(b);
  std::map<int, int> pB, pR, aB, aR;
  long pC = 0, aC = 0;
  bool pLin = linearizeTerm(pt, bindable, pB, pR, pC);
  bool aLin = linearizeTerm(at, std::set<int>(), aB, aR, aC);
  if (!pLin || !aLin)
    return termToString(pt) == termToString(at);
  if (pB.empty())
    return pR == aR && pC == aC;
  if (pB.size() != 1)
    return false;	// underdetermined; inference gives up
  int v = pB.begin()->first;
  long k = pB.begin()->second;
  if (pR == aR)
    {
      long diff = aC - pC;
      if (diff < 0 || diff % k != 0)
	return false;
      subst.text[v] = std::to_string(diff / k);
      return true;
    }
  if (k == 1 && pR.empty())
    {
      //
      //	v + pC = aRigidVars + aC, so v is the rigid part plus
      //	the constant difference: n =?= m+2 binds n to m+2.
      //
      long diff = aC - pC;
      if (diff < 0)
	return false;
      std::string text;
      bool first = true;
      for (const auto& rc : aR)
	for (int i = 0; i < rc.second; ++i)
	  {
	    if (!first)
	      text += "+";
	    first = false;
	    text += Token::name(rc.first);
	  }
      if (diff > 0)
	{
	  if (!first)
	    text += "+";
	  text += std::to_string(diff);
	}
      subst.text[v] = text.empty() ? std::string("0") : text;
      return true;
    }
  return false;
}

bool
YupielTypeSystem::unifyTypes(const YupielTypeExpr& param,
			     const YupielTypeExpr& arg,
			     TypeSubst& subst, MixfixModule* module)
{
  std::set<int> noShadow;
  std::unique_ptr<YupielTypeExpr> p = applySubst(param, subst, noShadow);
  //
  //	A bare signature binder as the whole parameter type takes
  //	the argument type wholesale (A in cons : A Vec{A, n}).
  //
  if (p->kind == YupielTypeExpr::SORT_APP && p->indexArgs.empty() &&
      subst.binders.count(p->head) && !subst.types.count(p->head))
    {
      subst.types[p->head] = cloneExpr(arg);
      subst.text[p->head] = exprToString(arg);
      return true;
    }
  if (p->kind != arg.kind)
    return false;
  switch (p->kind)
    {
    case YupielTypeExpr::SORT_APP:
      {
	if (p->head != arg.head)
	  return false;
	if (p->indexArgs.size() != arg.indexArgs.size())
	  return false;
	for (size_t i = 0; i < p->indexArgs.size(); ++i)
	  if (!unifyIndexArg(p->indexArgs[i], arg.indexArgs[i], subst))
	    return false;
	return true;
      }
    case YupielTypeExpr::UNIVERSE:
      return p->universe == arg.universe;
    case YupielTypeExpr::PI:
    case YupielTypeExpr::SIGMA:
      {
	if (!unifyTypes(*p->domain, *arg.domain, subst, module))
	  return false;
	//
	//	Corresponding binders: rewrite the parameter binder
	//	to the argument binder name inside the codomain,
	//	scoped to this call.
	//
	int pb = p->binder;
	std::map<int, std::string>::iterator old = subst.text.find(pb);
	bool hadOld = (old != subst.text.end());
	std::string oldVal = hadOld ? old->second : std::string();
	subst.text[pb] = Token::name(arg.binder);
	bool r = unifyTypes(*p->codomain, *arg.codomain, subst, module);
	if (hadOld)
	  subst.text[pb] = oldVal;
	else
	  subst.text.erase(pb);
	return r;
      }
    case YupielTypeExpr::BINDER:
      return unifyTypes(*p->domain, *arg.domain, subst, module);
    case YupielTypeExpr::KIND:
      return p->kindSorts == arg.kindSorts;
    default:
      return false;
    }
}

std::unique_ptr<YupielTypeExpr>
YupielTypeSystem::inferTermType(
  Term* term, const std::map<int, const YupielTypeExpr*>& varTypes,
  MixfixModule* module)
{
  if (VariableTerm* vt = dynamic_cast<VariableTerm*>(term))
    {
      std::map<int, const YupielTypeExpr*>::const_iterator it =
	varTypes.find(vt->id());
      if (it == varTypes.end())
	return nullptr;
      TypeSubst noSubst;
      std::set<int> noShadow;
      return applySubst(*it->second, noSubst, noShadow);
    }
  std::map<Symbol*, OpSigExprs>::iterator sit =
    opSignatures.find(term->symbol());
  if (sit == opSignatures.end())
    return nullptr;	// no retained signature: not checkable
  OpSigExprs& sig = sit->second;
  Vector<Term*> args;
  RawArgumentIterator* it = term->arguments();
  if (it != 0)	// null means a nullary application (FreeTerm)
    {
      for (; it->valid(); it->next())
	args.append(it->argument());
      delete it;
    }
  TypeSubst subst;
  subst.binders = sig.binders;
  size_t argIdx = 0;
  for (auto& d : sig.domain)
    {
      if (d->kind == YupielTypeExpr::BINDER)
	{
	  //
	  //	A Pi-valued telescope binder (a type line such as
	  //	(A : (i : Bool) => Type)) is an explicit term
	  //	argument, solved wholesale below so that later
	  //	binder-headed applications A{r} beta-reduce through
	  //	it. Universe/sort binders are erased here and solved
	  //	from the remaining arguments, as before.
	  //
	  if (!(d->domain && d->domain->kind == YupielTypeExpr::PI))
	    continue;
	}
      if (argIdx >= static_cast<size_t>(args.length()))
	return nullptr;
      std::unique_ptr<YupielTypeExpr> argType =
	inferTermType(args[argIdx++], varTypes, module);
      if (!argType)
	return nullptr;
      //
      //	A Pi-valued binder segment unifies through its
      //	domain (the Pi type), not through the BINDER wrapper.
      //
      const YupielTypeExpr* paramType = d->domain.get();
      if (d->kind != YupielTypeExpr::BINDER)
	paramType = d.get();
      if (!unifyTypes(*paramType, *argType, subst, module))
	return nullptr;
      if (d->kind == YupielTypeExpr::BINDER)
	{
	  subst.types[d->binder] = cloneExpr(*argType);
	  subst.text[d->binder] = exprToString(*argType);
	}
    }
  if (argIdx != static_cast<size_t>(args.length()))
    return nullptr;
  std::set<int> noShadow;
  return applySubst(*sig.range, subst, noShadow);
}

void
YupielTypeSystem::registerOpSignature(Symbol* symbol,
				      const Vector<TypeInput>& types,
				      MixfixModule* module)
{
  if (symbol == 0 || types.length() == 0)
    return;
  std::vector<std::unique_ptr<YupielTypeExpr> > exprs;
  bool dependent = false;
  for (int i = 0; i < types.length(); ++i)
    {
      exprs.push_back(parseType(types[i].tokens, types[i].kind));
      if (!isLegacyType(types[i].tokens, types[i].kind, module) ||
	  exprs.back()->kind == YupielTypeExpr::BINDER)
	dependent = true;
    }
  if (!dependent)
    return;	// legacy signature: statement checking stays legacy
  OpSigExprs sig;
  for (size_t i = 0; i + 1 < exprs.size(); ++i)
    {
      if (exprs[i]->kind == YupielTypeExpr::BINDER)
	sig.binders.insert(exprs[i]->binder);
      sig.domain.push_back(std::move(exprs[i]));
    }
  sig.range = std::move(exprs.back());
  for (int code : implicitTypeVarCodes(types, module))
    sig.binders.insert(code);
  opSignatures[symbol] = std::move(sig);
}

bool
YupielTypeSystem::checkStatementTypes(
  Term* lhs, Term* rhs,
  const std::map<int, const YupielTypeExpr*>& varTypes,
  MixfixModule* module, int lineNr)
{
  std::unique_ptr<YupielTypeExpr> lt = inferTermType(lhs, varTypes, module);
  if (!lt)
    return true;	// not inferable: legacy behaviour
  std::unique_ptr<YupielTypeExpr> rt = inferTermType(rhs, varTypes, module);
  if (!rt)
    return true;
  if (lt->kind == YupielTypeExpr::ERROR || lt->kind == YupielTypeExpr::KIND ||
      rt->kind == YupielTypeExpr::ERROR || rt->kind == YupielTypeExpr::KIND)
    return true;
  Vector<BinderInfo> emptyCtx;
  if (convertType(*lt, *rt, emptyCtx, emptyCtx, module))
    return true;
  //
  //	Only report mismatches the elaborator can judge: at least
  //	one side must be headed by a declared sort or family. Two
  //	free-variable-headed types differing only in binder naming
  //	accidents of separate signatures are left alone.
  //
  auto significant = [&](const YupielTypeExpr& e) {
    if (e.kind != YupielTypeExpr::SORT_APP)
      return true;
    if (module != 0 && module->findSort(e.head) != 0)
      return true;
    Family fam;
    return lookupFamily(module, e.head, fam);
  };
  if (!significant(*lt) && !significant(*rt))
    return true;
  IssueWarning(LineNumber(lineNr) <<
    ": statement type mismatch: the left-hand side has type " <<
    exprToString(*lt) << " but the right-hand side has type " <<
    exprToString(*rt) << ".");
  return false;
}
