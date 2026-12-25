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

void
YupielLatexBuffer::generateModifiers(Module* module, int64_t  number, int64_t  number2)
{
  if (number != NONE || number2 != NONE)
    {
      output << "\\yupielPunctuation{[}";
      if (number != NONE)
	output << "\\yupielNumber{" << number << "}";
      if (number2 != NONE)
	output << "\\yupielPunctuation{,}\\yupielSpace\\yupielNumber{" << number2 << "}";
      output << "\\yupielPunctuation{]}\\yupielSpace";
    }
  output << "\\yupielKeyword{in}\\yupielSpace\\yupielModule{" << Token::latexName(module->id()) <<
    "}\\yupielSpace\\yupielPunctuation{:}\\yupielSpace\n";
}


void
YupielLatexBuffer::generateGetVariants(bool showCommand,
				      bool irredundant,
				      DagNode* dag,
				      Vector<Term*> constraint,
				      int64_t limit,
				      bool debug)
{
  Module* module = dag->symbol()->getModule();
  string command = debug ? "debug get " : "get ";
  if (irredundant)
    command += "irredundant ";
  command += "variants";
  //
  //	Print comment.
  //
  startComment();
  output << command << " ";
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output, limit);
  commentDagNode(dag);
  if (!constraint.empty())
    {
      output << " such that ";
      const char* sep = "";
      for (Term* t : constraint)
	{
	  output << sep;
	  commentTerm(t);
	  sep = ", ";
	}
      output << " irreducible" << endl;
    }
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModifiers(module, limit);
      MixfixModule::latexPrintDagNode(output, dag);
      if (!constraint.empty())
	{
	  output << "\n\\yupielSpace\\yupielKeyword{such that}\\yupielSpace";
	  const char* sep = "";
	  for (Term* t : constraint)
	    {
	      output << sep;
	      sep = "\\yupielPunctuation{,}";
	      MixfixModule::latexPrettyPrint(output, t);
	    }
	  output << "\\yupielSpace\\yupielKeyword{irreducible}";
	}
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;
  pendingCloseStack.push("\\end{yupielResultParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateVariantMatch(bool showCommand,
				       Vector<Term*> lhs,
				       Vector<Term*> rhs,
				       Vector<Term*> constraint,
				       int64_t limit,
				       bool debug)
{
  Index nrPairs = lhs.size();
  Module* module = lhs[0]->symbol()->getModule();
  string command = debug ? "debug " : "";
  command += "variant match";
  //
  //	Print comment.
  //
  startComment();
  output << command << " ";
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output, limit);
  for (Index i = 0; i < nrPairs; ++i)
    {
      commentTerm(lhs[i]);
      output << " <=? ";
      commentTerm(rhs[i]);
      output << ((i == nrPairs - 1) ? "" : " /\\ ");
    }
  if (!constraint.empty())
    {
      output << " such that ";
      const char* sep = "";
      for (Term* t : constraint)
	{
	  output << sep;
	  commentTerm(t);
	  sep = ", ";
	}
      output << " irreducible" << endl;
    }
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModifiers(module, limit);
      for (Index i = 0; i < nrPairs; ++i)
	{
	  MixfixModule::latexPrettyPrint(output, lhs[i]);
	  output << "\\yupielMatch";
	  MixfixModule::latexPrettyPrint(output, rhs[i]);
	  if (i < nrPairs - 1)
	    output << "\\yupielConjunction\n";
	}
      if (!constraint.empty())
	{
	  output << "\n\\yupielSpace\\yupielKeyword{such that}";
	  const char* sep = "\\yupielSpace";
	  for (Term* t : constraint)
	    {
	      output << sep;
	      sep = "\\yupielPunctuation{,}";
	      MixfixModule::latexPrettyPrint(output, t);
	    }
	  output << "\\yupielSpace\\yupielKeyword{irreducible}";
	}
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;
  pendingCloseStack.push("\\end{yupielResultParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateVariantUnify(bool showCommand,
				       bool filtered,
				       Vector<Term*> lhs,
				       Vector<Term*> rhs,
				       Vector<Term*> constraint,
				       int64_t limit,
				       bool debug)
{
  Index nrPairs = lhs.size();
  Module* module = lhs[0]->symbol()->getModule();
  string command = debug ? "debug " : "";
  if (filtered)
    command += "filtered ";
  command += "variant unify";
  //
  //	Print comment.
  //
  startComment();
  output << command << " ";
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output, limit);
  for (Index i = 0; i < nrPairs; ++i)
    {
      commentTerm(lhs[i]);
      output << " =? ";
      commentTerm(rhs[i]);
      output << ((i == nrPairs - 1) ? "" : " /\\ ");
    }
  if (!constraint.empty())
    {
      output << " such that ";
      const char* sep = "";
      for (Term* t : constraint)
	{
	  output << sep;
	  commentTerm(t);
	  sep = ", ";
	}
      output << " irreducible" << endl;
    }
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModifiers(module, limit);
      for (Index i = 0; i < nrPairs; ++i)
	{
	  MixfixModule::latexPrettyPrint(output, lhs[i]);
	  output << "\\yupielUnify";
	  MixfixModule::latexPrettyPrint(output, rhs[i]);
	  if (i < nrPairs - 1)
	    output << "\\yupielConjunction\n";
	}
      if (!constraint.empty())
	{
	  output << "\n\\yupielSpace\\yupielKeyword{such that}";
	  const char* sep = "\\yupielSpace";
	  for (Term* t : constraint)
	    {
	      output << sep;
	      sep = "\\yupielPunctuation{,}";
	      MixfixModule::latexPrettyPrint(output, t);
	    }
	  output << "\\yupielSpace\\yupielKeyword{irreducible}";
	}
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;
  pendingCloseStack.push("\\end{yupielResultParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateUnify(bool showCommand,
				bool irredundant,
			        Vector<Term*> lhs,
				Vector<Term*> rhs,
				int64_t limit)
{
  Index nrPairs = lhs.size();
  Module* module = lhs[0]->symbol()->getModule();
  const char* command = irredundant ? "irredundant unify" : "unify";
  //
  //	Print comment.
  //
  startComment();
  output << command << " ";
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output, limit);
  for (Index i = 0; i < nrPairs; ++i)
    {
      commentTerm(lhs[i]);
      output << " =? ";
      commentTerm(rhs[i]);
      output << ((i == nrPairs - 1) ? "" : " /\\ ");
    }
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModifiers(module, limit);
      for (Index i = 0; i < nrPairs; ++i)
	{
	  MixfixModule::latexPrettyPrint(output, lhs[i]);
	  output << "\\yupielUnify";
	  MixfixModule::latexPrettyPrint(output, rhs[i]);
	  if (i < nrPairs - 1)
	    output << "\\yupielConjunction";
	}
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;
  pendingCloseStack.push(string("\\end{yupielResultParagraph}\n%\n%  End of ") + command + "\n%\n");
}

void
YupielLatexBuffer::generateMatch(bool showCommand,
				bool withExtension,
			        Term* pattern,
				DagNode* subject,
				const Vector<ConditionFragment*>& condition,
				int64_t limit)
{
  Module* module = subject->symbol()->getModule();
  const char* command = withExtension ? "xmatch" : "match";
  //
  //	Print comment.
  //
  startComment();
  output << command << " ";
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output, limit);
  commentTerm(pattern);
  output << " <=? ";
  commentDagNode(subject);
  if (!condition.empty())
    {
      output << " such that ";
      MixfixModule::printCondition(output, condition, commentSettings);
    }
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModifiers(module, limit);
      MixfixModule::latexPrettyPrint(output, pattern);
      output << "\\yupielMatch";
      MixfixModule::latexPrintDagNode(output, subject);
      if (!condition.empty())
	{
	  output << "\\yupielSpace\\yupielKeyword{such that}\\yupielSpace";
	  VisibleModule::latexPrintCondition(output, condition);
	}
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;
  pendingCloseStack.push(string("\\end{yupielResultParagraph}\n%\n%  End of ") + command + "\n%\n");
}

void
YupielLatexBuffer::generateSearch(bool showCommand,
				 Interpreter::SearchKind searchKind,
				 const Vector<DagNode*>& subjects,
				 int searchType,
				 Term* target,
				 const Vector<ConditionFragment*>& condition,
				 StrategyExpression* strategy,
				 set<int>& opaques,
				 int variantFlags,
				 int64_t limit,
				 int64_t depth,
				 bool debug)
{
  //
  //	These commands are for the form:
  //	  <command and options> in <module> : <subjects> <searchType> <target> .
  //
  static const char* searchKindName[] = { "search", "narrow", "xg-narrow", "smt-search", "vu-narrow", "fvu-narrow"};
  static const char* searchTypeSymbol[] = { "=>1", "=>+", "=>*", "=>!", "=>#" };
  static const char* searchTypeLatex[] = { "\\yupielOneStep", "\\yupielAtLeastOneStep", "\\yupielAnySteps", "\\yupielToNormalForm", "\\yupielToBranch"};

  Module* module = subjects[0]->symbol()->getModule();
  //
  //	Print comment.
  //
  startComment();
  if (debug)
    output << "debug ";
  if (variantFlags & (NarrowingSequenceSearch3::FOLD | NarrowingSequenceSearch3::VFOLD | NarrowingSequenceSearch3::KEEP_PATHS))
    {
      const char* sep = ", ";
      if (variantFlags & NarrowingSequenceSearch3::FOLD)
	output << "{fold";
      else if (variantFlags & NarrowingSequenceSearch3::VFOLD)
	output << "{vfold";
      else
	sep = "{";
      if (variantFlags & NarrowingSequenceSearch3::KEEP_PATHS)
	output << sep << "path";
      output << "} ";
    }
  if (variantFlags & NarrowingSequenceSearch3::FOLD)
    output << "{fold} ";
  output << searchKindName[searchKind] << ' ';
  if (variantFlags & (VariantSearch::IRREDUNDANT_MODE | VariantUnificationProblem::FILTER_VARIANT_UNIFIERS))
    {
      output << '{';
      const char* sep = "";
      if (variantFlags & VariantSearch::IRREDUNDANT_MODE)
	{
	  output << "delay";
	  sep = ", ";
	}
      if (variantFlags & VariantUnificationProblem::FILTER_VARIANT_UNIFIERS)
	output << sep << "filter";
      output << "} ";
    }
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output, limit, depth);
  {
    const char* sep = "";
    for (DagNode* d : subjects)
      {
	output << sep << d;
	sep = " \\/ ";
      }
  }
  output << ' ' << searchTypeSymbol[searchType] << ' ';
  commentTerm(target);
  if (!condition.empty())
    {
      output << " such that ";
      MixfixModule::printCondition(output, condition, commentSettings);
    }
  if (strategy != nullptr)
    {
      output << " using " << strategy;
      if (!opaques.empty())
	{
	  output << " such that ";
	  const char* sep = "";
	  for (int id : opaques)
	    {
	      output << sep << Token::name(id);
	      sep = ", ";
	    }
	  output << " opaque";
	}
    }
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$";
      if (debug)
	output << "\\yupielKeyword{debug}\\yupielSpace";
      if (variantFlags & (NarrowingSequenceSearch3::FOLD | NarrowingSequenceSearch3::VFOLD | NarrowingSequenceSearch3::KEEP_PATHS))
	{
	  const char* sep = "\\yupielPunctuation{,}\\yupielSpace";
	  if (variantFlags & NarrowingSequenceSearch3::FOLD)
	    output << "\\yupielLeftBrace\\yupielKeyword{fold}";
	  else if (variantFlags & NarrowingSequenceSearch3::VFOLD)
	    output << "\\yupielLeftBrace\\yupielKeyword{vfold}";
	  else
	    sep = "\\yupielLeftBrace";
	  if (variantFlags & NarrowingSequenceSearch3::KEEP_PATHS)
	    output << sep << "\\yupielKeyword{path}";
	  output << "\\yupielRightBrace\\yupielSpace";
	}

      output << "\\yupielKeyword{" << searchKindName[searchKind] << "}\\yupielSpace";

      if (variantFlags & (VariantSearch::IRREDUNDANT_MODE | VariantUnificationProblem::FILTER_VARIANT_UNIFIERS))
	{
	  output << "\\yupielLeftBrace";
	  const char* sep = "";
	  if (variantFlags & VariantSearch::IRREDUNDANT_MODE)
	    {
	      output << "\\yupielKeyword{delay}";
	      sep = "\\yupielPunctuation{,}\\yupielSpace";
	    }
	  if (variantFlags & VariantUnificationProblem::FILTER_VARIANT_UNIFIERS)
	    output << sep << "\\yupielKeyword{filter}";
	  output << "\\yupielRightBrace\\yupielSpace";
	}
      generateModifiers(module, limit, depth);
      {
	const char* sep = "";
	for (DagNode* d : subjects)
	  {
	    output << sep;
	    MixfixModule::latexPrintDagNode(output, d);
	    sep = "\\yupielDisjunction";
	  }
      }
      output << searchTypeLatex[searchType];
      MixfixModule::latexPrettyPrint(output, target);

      if (!condition.empty())
	{
	  output << "\\yupielSpace\\yupielKeyword{such that}\\yupielSpace";
	  VisibleModule::latexPrintCondition(output, condition);
	}
      if (strategy != nullptr)
        {
	  output << "\\yupielSpace\\yupielKeyword{using}\\yupielSpace";
          safeCastNonNull<const VisibleModule*>(module)->latexPrintStrategy(output, strategy);
	  if (!opaques.empty())
	    {
	      output << "\\yupielSpace\\yupielKeyword{such that}\\yupielSpace";
	      const char* sep = "";
	      for (int id : opaques)
		{
		  output << sep << "\\yupielIdentifier{" << Token::name(id) << "}";
		  sep = "\\yupielPunctuation{,}\\yupielSpace";
		}
	      output << "\\yupielSpace\\yupielKeyword{opaque}";
	    }
	}
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;
  pendingCloseStack.push(string("\\end{yupielResultParagraph}\n%\n%  End of ") + searchKindName[searchKind] + "\n%\n");
}

void
YupielLatexBuffer::generateLoopTokens(bool showCommand, const Vector<Token>& tokens)
{
  //
  //	Print comment.
  //
  output << "%  loop tokens: (";
  int nrTokens = tokens.size();  // might be 0 so must be signed
  Token::printTokenVector(output, tokens, 0, nrTokens - 1, true);
  output << ")\n%\n";
  //
  //	Print latex version.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{\\yupielLeftParen}" <<
	MixfixModule::latexTokenVector(tokens, 0, nrTokens - 1) <<
	"\\yupielKeyword{\\yupielRightParen}$\n";
    }
  pendingCloseStack.push("\\end{yupielResultParagraph}\n%\n%  End of loop execution\n%\n");
}

void
YupielLatexBuffer::generateCommand(bool showCommand, const string& command, Term* subject)
{
  Module* module = subject->symbol()->getModule();
  //
  //	Print comment.
  //
  startComment();
  output << command << " ";
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output);
  commentTerm(subject);
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModifiers(module);
      MixfixModule::latexPrettyPrint(output, subject);
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;  // for results that need a newline after the command
  pendingCloseStack.push("\\end{yupielResultParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateCommand(bool showCommand,
				  const string& command,
				  DagNode* subject,
				  Int64 number,
				  Int64 number2,
				  StrategyExpression* strategy)
{
  Module* module = subject->symbol()->getModule();
  //
  //	Print comment.
  //
  startComment();
  output << command << " ";
  safeCastNonNull<MixfixModule*>(module)->printModifiers(output, number, number2);
  commentDagNode(subject);
  if (strategy != nullptr)
    {
      output << " using ";
      MixfixModule::prettyPrint(output, strategy, UNBOUNDED, commentSettings);
    }
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    {
      output << "$\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModifiers(module, number, number2);
      MixfixModule::latexPrintDagNode(output, subject);
      if (strategy != nullptr)
	{
	  output << "\\yupielSpace\\yupielKeyword{using}\\yupielSpace";
	  safeCastNonNull<const VisibleModule*>(subject->symbol()->getModule())->latexPrintStrategy(output, strategy);
	}
      output << "$\\yupielEndCommand\n";
    }
  needNewline = showCommand;  // for results that need a newline after the command
  pendingCloseStack.push("\\end{yupielResultParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateContinue(bool showCommand, Int64 limit, bool debug)
{
  string command = debug ? "debug continue" : "continue";
  startComment();
  output << command << " " << limit;
  endComment();
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\yupielKeyword{" << command << "} \\yupielNumber{" << limit << "}\\yupielEndCommand\n";
  //
  //	We might be continuing a command that separates solutions by a blank line.
  //
  needNewline = showCommand;
  pendingCloseStack.push("\\end{yupielResultParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateShow(bool showCommand, const string& command, NamedEntity* module)
{
  startComment();
  output << command << " " << module;
  endComment();
  output << "\\begin{yupielShowParagraph}";
  if (showCommand)
    {
      output << "\\yupielKeyword{" << command << "}\\yupielSpace";
      generateModuleName(module);
      output << "\\yupielEndCommand\\yupielShowSpace\n";
    }
  pendingCloseStack.push("\\end{yupielShowParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateShow(bool showCommand, const string& command, View* view)
{
  startComment();
  output << command << " " << view;
  endComment();
  output << "\\begin{yupielShowParagraph}";
  if (showCommand)
    output << "\\yupielKeyword{" << command << "}\\yupielSpace\\yupielView{" << view << "}\\yupielEndCommand\\yupielShowSpace\n";
  pendingCloseStack.push("\\end{yupielShowParagraph}\n%\n%  End of " + command + "\n%\n");
}

void
YupielLatexBuffer::generateShow(bool showCommand, const string& command)
{
  startComment();
  output << command;
  endComment();
  output << "\\begin{yupielShowParagraph}";
  if (showCommand)
    output << "\\yupielKeyword{" << command << "}\\yupielEndCommand\\yupielShowSpace\n";
  pendingCloseStack.push("\\end{yupielShowParagraph}\n%\n%  End of " + command + "\n%\n");
}
