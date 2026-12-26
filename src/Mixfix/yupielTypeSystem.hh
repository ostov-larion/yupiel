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
//	Yupiel type system: dependent (HoTT-style) types with affine/linear
//	usage tracking, scoped to `sort` and `op` declarations.
//
//	This replaces the order-sorted reading of sort/operator
//	declarations: a `sort` is now a type family
//	(`sort Vec : Nat -> Type .` declares Vec : Nat -> Type0, and a
//	plain `sort Nat .` is the nullary family Nat : Type0), and an
//	`op` signature is a dependent product whose binders may be
//	annotated with usages (! linear, ? affine, * unrestricted).
//	See TYPESYSTEM.md for syntax and semantics.
//
//	Type expressions travel through the existing parser as token
//	sequences (SyntaxContainer::Type); this class parses those token
//	sequences into YupielTypeExpr trees, checks them (universes,
//	family applications, binder scoping, usage counts) and lowers
//	them to the Sort objects the rewriting kernel operates on:
//	every distinct dependent type instance (Vec{0}, Vec{succ 0},
//	a Pi type, ...) is interned as its own Sort. Equational
//	rewriting itself is unchanged.
//
//	Implementation lives in yupielTypeSystem.cc, which (following
//	the local convention for Mixfix fragments) is #included by
//	syntacticPreModule.cc rather than compiled separately.
//
#ifndef _yupielTypeSystem_hh_
#define _yupielTypeSystem_hh_
#include <map>
#include <memory>
#include <set>
#include <string>
#include <vector>
#include "token.hh"
#include "vector.hh"

class MixfixModule;
class Sort;
class Symbol;
class Term;

struct YupielTypeExpr
{
  enum Kind
    {
      SORT_APP,		// Vec, Vec{n}, Nat, Id{Nat, a, b}
      UNIVERSE,		// Type, Type1, ...
      PI,		// (x : A) => B
      SIGMA,		// (x : A) * B
      KIND,		// legacy [A B] bracketed type
      BINDER,		// bare (x : A) in dependent position (op domain)
      ERROR
    };

  YupielTypeExpr();
  ~YupielTypeExpr();

  Kind kind;
  int head;		// SORT_APP: family/sort name code
  int fullCode;		// SORT_APP: original token code, e.g. Vec{n}
  std::vector<std::string> indexArgs;	// SORT_APP index arguments
  int universe;		// UNIVERSE: level
  int binder;		// PI/SIGMA/BINDER: binder name code, else -1
  int usage;		// YUP_<usage>: binder usage for PI/SIGMA/BINDER,
			// argument usage when prefixed with ! ? *
  Vector<int> kindSorts;	// KIND: sort name codes
  std::unique_ptr<YupielTypeExpr> domain;		// PI/SIGMA/BINDER
  std::unique_ptr<YupielTypeExpr> codomain;	// PI/SIGMA
};

//
//	Index arguments of family applications are terms: the n in
//	Vec{A, n}, a in Id{A, a, b}, 1+1, zero. parseTermArg reads an
//	argument string into this small term language: literals,
//	binder/sort variables, flattened sums, and an opaque fallback
//	for compound forms outside the arithmetic fragment (succ n,
//	f(n), spaced forms), which keep the loose legacy checking.
//
struct YupielTermExpr
{
  enum Kind { LIT, VAR, ADD, OPAQUE };

  YupielTermExpr() : kind(OPAQUE), lit(0), var(-1) {}

  Kind kind;
  long lit;			// LIT: value (zero parses to 0)
  int var;			// VAR: token code of the variable/sort
  std::string opaque;		// OPAQUE: trimmed source text
  std::vector<YupielTermExpr> args;	// ADD: flattened operands
};

class YupielTypeSystem
{
public:
  //
  //	Signature of a sort family: Vec : Nat -> Type is
  //	arity 1, paramHeads = {code(Nat)}, resultLevel 0.
  //	paramHeads codes: a sort name code for simple parameters,
  //	-2 for a universe parameter, -3 for a complex parameter,
  //	-4 for a parameter depending on an earlier binder (Id).
  //
  struct Family
  {
    Family() : resultLevel(0) {}
    Vector<int> paramHeads;
    Vector<int> paramLevels;
    Vector<int> paramBinderCodes;	// binder name code or -1
    int resultLevel;
    int arity() const { return paramHeads.length(); }
  };

  struct BinderInfo
  {
    int code;
    YupielTypeExpr* type;	// not owned
    int usage;
    int level;
  };

  struct TypeInput
  {
    Vector<Token> tokens;
    bool kind;
    TypeInput() : kind(false) {}
  };

  YupielTypeSystem();

  //
  //	Parsing token sequences into type expressions.
  //
  std::unique_ptr<YupielTypeExpr> parseType(const Vector<Token>& tokens, bool kindFlag);
  std::unique_ptr<YupielTypeExpr> parseTypeRange(const Vector<Token>& tokens,
						 int lo, int hi);
  static bool isUniverseCode(int code, int& level);
  //
  //	True when a type has no HoTT/affine markers and should keep
  //	the legacy lowering: a plain sort name or a [kind] type.
  //
  static bool isLegacyType(const Vector<Token>& tokens, bool kindFlag);
  bool isLegacyType(const Vector<Token>& tokens, bool kindFlag,
		    MixfixModule* module);
  //
  //	Top-level usage prefix/binder usage of a type, YUP_ value.
  //
  int inferredUsage(const Vector<Token>& tokens, bool kindFlag);

  //
  //	Register a dependent sort family declared with
  //	`sort Name : params -> TypeN .`. paramTokens is the flattened
  //	token encoding produced by the grammar (comma separated).
  //	Returns false (after warning) on error.
  //
  bool declareSortFamily(int nameCode, int lineNr,
			 const Vector<Token>& paramTokens, int universeCode,
			 MixfixModule* module);

  //
  //	Validate a full operator signature (domain types followed by
  //	the range type) in the dependent/affine system: binder
  //	scoping, family arity, universe levels and usage counts.
  //	Also interns carrier Sorts for dependent type instances;
  //	this must run before the module closes its sort set, which
  //	is exactly where SyntacticPreModule::checkOpTypes() runs.
  //	Returns false if the signature is ill typed.
  //
  bool checkOpSignature(const Vector<TypeInput>& types,
			MixfixModule* module, int lineNr);

  //
  //	Universe level of a type in context, or -1 on error.
  //
  int checkType(YupielTypeExpr& expr, const Vector<BinderInfo>& ctx,
		MixfixModule* module, int lineNr);
  int countBinderUses(const YupielTypeExpr& expr, int binderCode);
  bool equalType(const YupielTypeExpr& a, const YupielTypeExpr& b);
  //
  //	Index-argument terms and conversion. normalizeTerm
  //	evaluates and linearizes the arithmetic fragment: closed
  //	sums fold to literals (1+1 becomes 2, zero becomes 0) and
  //	a variable plus a numeral (n+1, n+1+1 becomes n+2) is the
  //	normal form. convertType decides definitional equality of
  //	types in binder contexts: congruence on family applications
  //	and Pi/Sigma types (alpha-equivalence under binders via a
  //	rename map), universe levels, binder-headed types, and
  //	conversion of index terms. equalType is convertType with
  //	empty contexts. Lowering interns carriers by canonical
  //	(convertible) form, so convertible type expressions share
  //	one carrier sort.
  //
  YupielTermExpr parseTermArg(const std::string& arg);
  YupielTermExpr normalizeTerm(const YupielTermExpr& term);
  YupielTermExpr normalizeTerm(const YupielTermExpr& term,
			       const std::map<int, int>& rename);
  std::string termToString(const YupielTermExpr& term);
  bool convertTerm(const YupielTermExpr& a, const YupielTermExpr& b,
		   const std::map<int, int>& rename);
  bool convertType(const YupielTypeExpr& a, const YupielTypeExpr& b,
		   const Vector<BinderInfo>& ctxA,
		   const Vector<BinderInfo>& ctxB,
		   MixfixModule* module);
  std::string exprToString(const YupielTypeExpr& expr);

  //
  //	Lower a checked type to its carrier Sort, interning a new
  //	sort for dependent instances when necessary.
  //
  Sort* lowerType(YupielTypeExpr& expr, const Vector<BinderInfo>& ctx,
		MixfixModule* module, int lineNr);

  //
  //	Statement-level term elaboration. When an operator with a
  //	dependent signature is declared (processOps registers its
  //	signature here, keyed by its Symbol), terms built from it
  //	can be typed during statement processing:
  //	inferTermType walks a Term, unifies argument types against
  //	the signature telescope (solving erased binders from the
  //	arguments), and checkStatementTypes compares the inferred
  //	types of an equation/rule lhs and rhs by conversion.
  //	Operators without a retained signature (legacy or imported
  //	ops) make inferences fail silently: the statement keeps
  //	the exact legacy kernel behaviour.
  //
  void registerOpSignature(Symbol* symbol,
			   const Vector<TypeInput>& types,
			   MixfixModule* module);
  bool checkStatementTypes(Term* lhs, Term* rhs,
			   const std::map<int, const YupielTypeExpr*>& varTypes,
			   MixfixModule* module, int lineNr);

  //
  //	Subsort edges between interned dependent carriers: every
  //	ground carrier is a subsort of the schematic carriers that
  //	subsume it (Vec{Nat, 0} < Vec{Nat, n}, Vec{Nat, 1} <
  //	Vec{Nat, n+1}). Returned as (smaller, bigger) pairs for
  //	SyntacticPreModule to insert before the sort set is closed;
  //	this is what lets ground terms parse through length-generic
  //	operators such as cons : Nat Vec{Nat, n} -> Vec{Nat, n+1}.
  //
  std::vector<std::pair<Sort*, Sort*> > carrierSubsorts();

  //
  //	Free sort names in a signature of a dependent module are
  //	implicit type variables (the A in Vec{A, n+1} -> A, or in
  //	vars X : A): they are seeded as universe binders during
  //	checking and lowering, exactly like explicit (A : Type)
  //	telescope binders. These helpers collect them, test bare
  //	universe-binder types, and report whether the module uses
  //	dependent families at all (the gate that keeps every
  //	implicit-variable behaviour out of legacy modules).
  //
  Vector<int> implicitTypeVarCodes(const Vector<TypeInput>& types,
				   MixfixModule* module);
  bool isBareUniverseBinder(const Vector<Token>& tokens, bool kindFlag,
			    const Vector<BinderInfo>& ctx);
  //
  //	True when the type is a binder-headed application A{x,...}
  //	with the head a binder in scope: like a bare universe
  //	binder it looks like a plain legacy sort token but must be
  //	lowered through beta-reduction.
  //
  bool isBinderHeadedApp(const Vector<Token>& tokens, bool kindFlag,
			 const Vector<BinderInfo>& ctx);
  bool hasDependentFamilies(MixfixModule* module);

  //
  //	Universe carrier sorts (flagged Sort::isUniverseTop()) are
  //	above every sort by the leq() convention -- without any
  //	subsort edges in the sort graph -- which is what lets a
  //	ground element term (true : Bool) fill the element
  //	argument of a fully generic operator while connected
  //	components stay as declared.
  //
  bool isFamilyHead(MixfixModule* module, int headCode);

  //
  //	Legacy `subsort` declarations are recorded here as coercion
  //	declarations for the rewriting kernel's carrier sorts. The
  //	type checker itself no longer consults any subsort relation:
  //	dependent types are compared by family application, never by
  //	subsumption.
  //
  void noteCoercion(int smallerCode, int biggerCode);
  const Vector<std::pair<int, int> >& coercions() const { return coercionDecls; }

private:
  bool lookupFamily(MixfixModule* module, int headCode, Family& out);
  Sort* internNamedSort(MixfixModule* module, int code, int lineNr);
  std::unique_ptr<YupielTypeExpr> makeSortApp(const Token& token);
  int checkSortApp(YupielTypeExpr& expr, const Vector<BinderInfo>& ctx,
		   MixfixModule* module, int lineNr);
  const BinderInfo* findBinder(const Vector<BinderInfo>& ctx, int code) const;
  int countUsesInArgs(const YupielTypeExpr& expr, const std::string& binderName);
  bool convertTypeRec(const YupielTypeExpr& a, const YupielTypeExpr& b,
		      const Vector<BinderInfo>& ctxA,
		      const Vector<BinderInfo>& ctxB,
		      std::map<int, int>& rename,
		      MixfixModule* module);
  bool convertUniverseArg(const std::string& a, const std::string& b,
			  const Vector<BinderInfo>& ctxA,
			  const Vector<BinderInfo>& ctxB,
			  const std::map<int, int>& rename);
  std::string substituteWords(const std::string& text,
			      const std::map<int, int>& rename);
  std::string normalizeArgString(const std::string& arg);
  std::string canonicalArgString(const std::string& arg,
				 const std::map<int, int>& rename);
  std::string canonicalTypeString(const YupielTypeExpr& expr,
				  std::map<int, std::string>& rename,
				  int& fresh);
  bool checkIndexTermNat(const YupielTermExpr& term,
			 const Vector<BinderInfo>& ctx,
			 MixfixModule* module);
  bool checkIndexTermAgainst(const YupielTermExpr& term,
			     const YupielTypeExpr& elemType,
			     const Vector<BinderInfo>& ctx,
			     MixfixModule* module);
  std::unique_ptr<YupielTypeExpr> parseTypeWordOrApp(const std::string& text);
  //
  //	Beta-reduction of a binder-headed type application
  //	A{x,...}: when the head binder's type is a Pi type,
  //	substitute the arguments for its binders in the codomain
  //	(repeatedly for chained Pi binders). Returns nullptr when
  //	the application is not one (non-Pi binder, no arguments).
  //
  std::unique_ptr<YupielTypeExpr> betaReduceApp(const YupielTypeExpr& expr,
						const Vector<BinderInfo>& ctx);

  //
  //	Term inference substitutions: signature binders solved
  //	during unification. text maps a binder to its replacement
  //	text (an index term, or the printed form of a type);
  //	types maps a universe/sort-valued binder to the type
  //	expression it was unified with; binders is the set of all
  //	bindable signature binders (telescope binders plus the
  //	implicit type variables of the signature).
  //
  struct TypeSubst
  {
    std::map<int, std::string> text;
    std::map<int, std::unique_ptr<YupielTypeExpr> > types;
    std::set<int> binders;
  };
  static std::unique_ptr<YupielTypeExpr> cloneExpr(const YupielTypeExpr& expr);
  std::unique_ptr<YupielTypeExpr> applySubst(const YupielTypeExpr& expr,
					     const TypeSubst& subst,
					     const std::set<int>& shadowed);
  bool unifyTypes(const YupielTypeExpr& param, const YupielTypeExpr& arg,
		  TypeSubst& subst, MixfixModule* module);
  bool unifyIndexArg(const std::string& paramArg, const std::string& argArg,
		     TypeSubst& subst);
  std::unique_ptr<YupielTypeExpr> inferTermType(
    Term* term, const std::map<int, const YupielTypeExpr*>& varTypes,
    MixfixModule* module);

  //
  //	One index fragment of an interned carrier (Nat, 0, n, n+1,
  //	n+m, ...), classified against the binder context in which
  //	the carrier was interned: GROUND fragments are values,
  //	VAR fragments are schematic (a binder, or an undeclared
  //	single word as in `vars XS : Vec{n}`), VARP1 is binder+1.
  //
  struct CarrierFragment
  {
    enum Kind { GROUND, VAR, VARP1 };
    Kind kind;
    std::string text;
    std::string binder;	// VAR/VARP1: the binder name, else empty
  };
  struct CarrierInfo
  {
    int head;			// family head sort code
    std::vector<CarrierFragment> frags;
  };
  CarrierFragment classifyFragment(const std::string& raw,
				   const Vector<BinderInfo>& ctx,
				   MixfixModule* module);
  void registerCarrier(Sort* sort, YupielTypeExpr& expr,
		       const Vector<BinderInfo>& ctx, MixfixModule* module);
  Sort* internUniverseSort(MixfixModule* module, int level, int lineNr,
			       bool carrierUse);
  void considerTypeVar(int code, MixfixModule* module,
		       const Vector<int>& bound, Vector<int>& out);
  void collectCandidates(YupielTypeExpr& expr, MixfixModule* module,
			 const Vector<int>& bound, Vector<int>& out);

  //
  //	Retained dependent signature of a declared operator:
  //	domain type expressions (telescope entries, binders
  //	included), the range type expression, and the bindable
  //	binder codes. Keyed by the operator's kernel Symbol.
  //
  struct OpSigExprs
  {
    std::vector<std::unique_ptr<YupielTypeExpr> > domain;
    std::unique_ptr<YupielTypeExpr> range;
    std::set<int> binders;
  };
  std::map<Symbol*, OpSigExprs> opSignatures;

  std::map<int, Family> localFamilies;
  std::map<std::string, Sort*> internedSorts;
  std::map<Sort*, CarrierInfo> carriers;
  Vector<std::pair<int, int> > coercionDecls;
};

#endif
