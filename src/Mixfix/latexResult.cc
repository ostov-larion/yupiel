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
//      Code for printing results.
//
void
YupielLatexBuffer::generateDecisionTime(int64_t cpuTime, int64_t realTime)
{
  output << "\\par\\yupielResponse{Decision time:} \\yupielNumber{" << cpuTime / 1000 <<
    "} \\yupielResponse{ms cpu} \\yupielPunctuation{(}\\yupielNumber{" <<
    realTime / 1000 << "} \\yupielResponse{ms real}\\yupielPunctuation{)}";
}

void
YupielLatexBuffer::generateNonResult(const string& message)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{" << message << "}\n";
  needNewline = false;
}

void
YupielLatexBuffer::generateResult(const string& message, int64_t solutionNr)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{" << message << "}\\yupielSpace\\yupielNumber{" << solutionNr << "}\n";
  needNewline = true;
}

void
YupielLatexBuffer::generateMatchResult(MatchSearchState* state, int64_t matchNr)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{Matcher}\\yupielSpace\\yupielNumber{" << matchNr << "}\n";
  needNewline = true;
  ExtensionInfo* extensionInfo = state->getExtensionInfo();
  if (extensionInfo != 0)
    {
      output << "\\par\\yupielResponse{Matched portion =}\\yupielSpace";
      if (extensionInfo->matchedWhole())
	output << "\\yupielMisc{(whole)}\n";
      else
	{
	  output << "$";
	  MixfixModule::latexPrintDagNode(output, extensionInfo->buildMatchedPortion());
	  output << "$\n";
	}
    }
}

void
YupielLatexBuffer::generateStats(RewritingContext& context,
				int64_t cpuTime,
				int64_t realTime,
				bool showTiming,
				bool showBreakdown,
				int64_t nrStates)
{
  //
  //	Rewrites.
  //
  Int64 nrRewrites = context.getTotalCount();
  output << "\\par";
  if (nrStates != NONE)
    output << "\\yupielResponse{states:} \\yupielNumber{" << nrStates << "}\\yupielSpace\\yupielSpace";
  output << "\\yupielResponse{rewrites:} \\yupielNumber{" << nrRewrites << "}\n";
  //
  //	Timing.
  //
  if (showTiming)
    {
      output << " \\yupielResponse{in} \\yupielNumber{" << cpuTime / 1000 <<
	"} \\yupielResponse{ms cpu} \\yupielPunctuation{(}\\yupielNumber{" <<
	realTime / 1000 << "} \\yupielResponse{ms real}\\yupielPunctuation{)} \\yupielPunctuation{(}\\yupielNumber{";
      if (cpuTime > 0)
	output << (1000000 * nrRewrites) / cpuTime;
      else
	output << "\\textasciitilde";
      output << "} \\yupielResponse{rewrites/second}\\yupielPunctuation{)}\n";
    }
  //
  //	Break down of rewrites.
  //
  if (showBreakdown)
    {
      output << "\\par\\yupielResponse{mb applications:} \\yupielNumber{" << context.getMbCount() << "}\n" <<
	"\\hspace{0.5em}\\yupielResponse{equational rewrites:} \\yupielNumber{" << context.getEqCount() << "}\n" <<
	"\\hspace{0.5em}\\yupielResponse{rule rewrites:} \\yupielNumber{" << context.getRlCount() << "}\n" <<
	"\\hspace{0.5em}\\yupielResponse{variant narrowing steps:} \\yupielNumber{" << context.getVariantNarrowingCount() << "}\n" <<
	"\\hspace{0.5em}\\yupielResponse{narrowing steps:} \\yupielNumber{" << context.getNarrowingCount() << "}\n";
    }
}

void
YupielLatexBuffer::generateNonResult(RewritingContext& context,
				    const string& message,
				    int64_t cpuTime,
				    int64_t realTime,
				    bool showStats,
				    bool showTiming,
				    bool showBreakdown)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{" << message << "}\n";
  if (showStats)
    generateStats(context, cpuTime, realTime, showTiming, showBreakdown);
  needNewline = false;
}

void
YupielLatexBuffer::generateResult(RewritingContext& context,
				 DagNode* result,
				 int64_t cpuTime,
				 int64_t realTime,
				 bool showStats,
				 bool showTiming,
				 bool showBreakdown)
{
  if (showStats)
    generateStats(context, cpuTime, realTime, showTiming, showBreakdown);
  output << "\\par\\yupielResponse{result}\n";
  generateType(result->getSort());
  output << "\\yupielPunctuation{:}$\\yupielSpace\n";
  MixfixModule::latexPrintDagNode(output, result);
  output << "$\n";
}

void
YupielLatexBuffer::generateResult(Term* result)
{
  output << "\\par";
  generateType(result->getSort());
  output << "\\yupielPunctuation{:}$\\yupielSpace\n";
  MixfixModule::latexPrettyPrint(output, result);
  output << "$\n";
}

void
YupielLatexBuffer::generateResult(const string& message, DagNode* result)
{
  output << "\\par\\yupielResponse{" << message << "}\n";
  generateType(result->getSort());
  output << "\\yupielPunctuation{:}$\\yupielSpace\n";
  MixfixModule::latexPrintDagNode(output, result);
  output << "$\n";
}

void
YupielLatexBuffer::generateBubbleResult(const Vector<int>& bubble)
{
  if (!bubble.empty())
    {
      output << "\\par$";
      MixfixModule::latexPrintBubble(output, bubble);
      output << "$\n";
    }
}

void
YupielLatexBuffer::generateSearchNonResult(RewriteSequenceSearch* state,
					  const string& message,
					  int64_t cpuTime,
					  int64_t realTime,
					  bool showStats,
					  bool showTiming,
					  bool showBreakdown)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{" << message << "}\n";
  if (showStats)
    generateStats(*(state->getContext()), cpuTime, realTime, showTiming, showBreakdown, state->getNrStates());
  needNewline = false;
}

void
YupielLatexBuffer::generateSmtResult(SMT_RewriteSequenceSearch* state,
				    int64_t solutionNr,
				    int64_t cpuTime,
				    int64_t realTime,
				    bool showStats,
				    bool showTiming,
				    bool showBreakdown)
{
  generateSolutionNr(solutionNr);
  if (showStats)
    generateStats(*(state->getContext()), cpuTime, realTime, showTiming, showBreakdown);
  int stateNr = state->getCurrentStateNumber();
  DagNode* d = state->getState(stateNr);

  output << "\\par\\yupielResponse{state:}\n";
  MixfixModule::latexPrintDagNode(output, d);

  generateSubstitution(*(state->getSubstitution()),
		       *state,
		       state->getSMT_VarIndices());

  output << "\\par\\yupielResponse{where}\n";
  MixfixModule::latexPrintDagNode(output, state->getFinalConstraint());
}

void
YupielLatexBuffer::generateSearchResult(RewriteSequenceSearch* state,
				       int64_t solutionNr,
				       int64_t cpuTime,
				       int64_t realTime,
				       bool showStats,
				       bool showTiming,
				       bool showBreakdown)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{Solution}\\yupielSpace\\yupielNumber{" << solutionNr <<
    "}\\yupielSpace\\yupielPunctuation{(}\\yupielResponse{state}\\yupielSpace\\yupielNumber{" <<
    state->getStateNr() << "}\\yupielPunctuation{)}\n";
  if (showStats)
    generateStats(*(state->getContext()), cpuTime, realTime, showTiming, showBreakdown, state->getNrStates());
  needNewline = true;
}

void
YupielLatexBuffer::generateSearchNonResult(StrategySequenceSearch* state,
					  const string& message,
					  int64_t cpuTime,
					  int64_t realTime,
					  bool showStats,
					  bool showTiming,
					  bool showBreakdown)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{" << message << "}\n";
  if (showStats)
    generateStats(*(state->getContext()), cpuTime, realTime, showTiming, showBreakdown, state->getNrStates());
  needNewline = false;
}

void
YupielLatexBuffer::generateSearchResult(StrategySequenceSearch* state,
				       int64_t solutionNr,
				       int64_t cpuTime,
				       int64_t realTime,
				       bool showStats,
				       bool showTiming,
				       bool showBreakdown)
{
  if (needNewline)
    output << "\\newline";
  output << "\\par\\yupielResponse{Solution}\\yupielSpace\\yupielNumber{" << solutionNr <<
    "}\\yupielSpace\\yupielPunctuation{(}\\yupielResponse{state}\\yupielSpace\\yupielNumber{" <<
    state->getStateNr() << "}\\yupielPunctuation{)}\n";
  if (showStats)
    generateStats(*(state->getContext()), cpuTime, realTime, showTiming, showBreakdown, state->getNrStates());
  needNewline = true;
}

void
YupielLatexBuffer::generateSearchPath(const RewriteSequenceSearch* graph,
				     const Vector<int>& steps,
				     int stateNr,
				     bool showCommand,
				     bool showRule)
{
  const char* command = (showRule ? "show path" : "show path state" );
  //
  //	Print comment.
  //
  startComment();
  output << command << " " << stateNr;
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{" << command << "}\\yupielSpace\\yupielNumber{" << stateNr << "}\\yupielEndCommand\\newline\n";
  //
  //	Print latex version of path.
  //
  const VisibleModule* m = safeCastNonNull<VisibleModule*>(graph->getStateDag(0)->symbol()->getModule());
  for (Index i = steps.size() - 1; i >= 0; --i)
    {
      int sn = steps[i];
      if (sn != 0)  // is this the initial state?
	{
	  Rule* rule = graph->getStateRule(sn);
	  if (showRule)
	    {
	      output << "\\par$\\yupielPathLeft";
	      m->latexPrintRule(output, nullptr, rule);
	      output << "\\yupielPathRight$\n";
	    }
	  else
	    {
	      int label = rule->getLabel().id();
	      if (label != NONE)
		output <<"\\par$\\yupielPathWithLabel{\\yupielLabel{" << Token::latexName(label) << "}}$\n";
	      else
		output <<"\\par$\\yupielPathWithoutLabel$\n";
	    }
	}
      DagNode* d = graph->getStateDag(sn);
      output << "\\par\\yupielResponse{state}\\yupielSpace\\yupielNumber{" << sn << "}\\yupielPunctuation{,}\\yupielSpace";
      generateType(d->getSort());
      output << "\\yupielPunctuation{:}$\\yupielSpace\n";
      MixfixModule::latexPrintDagNode(output, d);
      output << "$\n";
    }
  output <<"\\end{yupielResultParagraph}\n%\n%  End of show path\n%\n";    
}

void
YupielLatexBuffer::generateStateSet(bool showCommand,
				   const char* command,
				   const Vector<DagNode*>& firstPart,
				   bool highlight,
				   const Vector<DagNode*>& secondPart,
				   const char* emptyMessage)
{
  //
  //	Print comment.
  //
  startComment();
  output << command;
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{" << command << "}\\yupielEndCommand\\newline\n";
  //
  //	Print state set.
  //
  const char* sep = "";
  for (DagNode* d : firstPart)
    {
      output << sep << "\\par$";
      if (highlight)
	output << "\\color{red}";
      MixfixModule::latexPrintDagNode(output, d);
      if (highlight)
	output << "\\color{black}";
      sep = "\\yupielSpace\\yupielDisjunction$\n";
    }
  for (DagNode* d : secondPart)
    {
      output << sep << "\\par$";
      MixfixModule::latexPrintDagNode(output, d);
      sep = "\\yupielSpace\\yupielDisjunction$\n";
    }
  if (*sep == '\0')
    {
      if (emptyMessage != nullptr)
	output << "\\par" << emptyMessage;
    }
  else
    output << "$";
  output << "\n\\end{yupielResultParagraph}\n%\n%  End of " << command << "\n%\n";   
}

void
YupielLatexBuffer::generateStrategySearchPath(const StrategySequenceSearch* graph,
				             const Vector<int>& steps,
				             int stateNr,
				             bool showCommand,
				             bool showRule)
{
  const char* command = (showRule ? "show path" : "show path state" );
  //
  //	Print comment.
  //
  startComment();
  output << command << " " << stateNr;
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{" << command << "}\\yupielSpace\\yupielNumber{" << stateNr << "}\\yupielEndCommand\\newline\n";
  //
  //	Print latex version of path.
  //
  const VisibleModule* m = safeCastNonNull<VisibleModule*>(graph->getStateDag(0)->symbol()->getModule());
  for (Index i = steps.size() - 1; i >= 0; --i)
    {
      int sn = steps[i];
      if (sn != 0)  // is this the initial state?
	{
	  const StrategyTransitionGraph::Transition& trans = graph->getStateTransition(sn);
	  if (showRule)
	    {
	      output << "\\par$\\yupielPathLeft";
	      switch (trans.getType())
		{
		  case StrategyTransitionGraph::RULE_APPLICATION:
		    m->latexPrintRule(output, nullptr, trans.getRule());
		    break;
		  case StrategyTransitionGraph::OPAQUE_STRATEGY:
		    m->latexPrintStrategyDecl(output, nullptr, trans.getStrategy());
		    break;
		  default:
		    CantHappen("bad transition type for search");
		}
	      output << "\\yupielPathRight$\n";
	    }
	  else
	    {
	      int label = trans.getType() == StrategyTransitionGraph::RULE_APPLICATION
	                ? trans.getRule()->getLabel().id() : trans.getStrategy()->id();
	      if (label != NONE)
	      output <<"\\par$\\yupielPathWithLabel{\\yupielLabel{" << Token::latexName(label) << "}}$\n";
	      else
	      output <<"\\par$\\yupielPathWithoutLabel$\n";
	    }
	  }
      DagNode* d = graph->getStateDag(sn);
      output << "\\par\\yupielResponse{state}\\yupielSpace\\yupielNumber{" << sn << "}\\yupielPunctuation{,}\\yupielSpace";
      generateType(d->getSort());
      output << "\\yupielPunctuation{:}$\\yupielSpace\n";
      MixfixModule::latexPrintDagNode(output, d);
      output << "$\n";
    }
  output <<"\\end{yupielResultParagraph}\n%\n%  End of show path\n%\n";
}

void
YupielLatexBuffer::generateNarrowingSearchPath(const NarrowingSequenceSearch3* state,
					      const Vector<int>& steps,
					      int stateNr,
					      bool showCommand,
					      bool showRule)
{
  const char* command = (showRule ? "show path" : "show path state" );
  //
  //	Print comment.
  //
  startComment();
  output << command << " " << stateNr;
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{" << command << "}\\yupielSpace\\yupielNumber{" << stateNr << "}\\yupielEndCommand\\newline\n";
  //
  //	Print latex version of path.
  //
  for (Index i = steps.size() - 1; i >= 0; --i)
    {
      int index = steps[i];
      DagNode* root;
      DagNode* position;
      Rule* rule;
      const Substitution* unifier;
      const NarrowingVariableInfo* unifierVariableInfo;
      int variableFamily;
      DagNode* newDag;
      const Substitution* accumulatedSubstitution;
      int parentIndex;
      state->getHistory(index,
					 root,
					 position,
					 rule,
					 unifier,
					 unifierVariableInfo,
					 variableFamily,
					 newDag,
					 accumulatedSubstitution,
					 parentIndex);
      if (parentIndex != NONE)
	{
	  if (showRule)
	    {
	      output << "\\par$\\yupielPathLeft";
	      safeCastNonNull<VisibleModule*>(rule->getModule())->latexPrintRule(output, nullptr, rule);
	      output << "\\yupielPathRight$\n";
	      generateHeading("variant unifier:");
	      generateCompoundSubstitution(*unifier, *rule, *unifierVariableInfo, rule->getModule());
	    }
	  else
	    {
	      int label = rule->getLabel().id();
	      if (label != NONE)
		output <<"\\par$\\yupielPathWithLabel{\\yupielLabel{" << Token::latexName(label) << "}}$\n";
	      else
		output <<"\\par$\\yupielPathWithoutLabel$\n";
	    }
	}
      output << "\\par\\yupielResponse{state}\\yupielSpace\\yupielNumber{" << index << "}\\yupielPunctuation{,}\\yupielSpace";
      generateType(newDag->getSort());
      output << "\\yupielPunctuation{:}$\\yupielSpace\n";
      MixfixModule::latexPrintDagNode(output, newDag);
      output << "$\n";
      generateHeading("accumulated substitution:");
      generateSubstitution(*accumulatedSubstitution, state->getInitialVariableInfo());
    }
  output << "\\end{yupielResultParagraph}\n%\n%  End of show path\n%\n";    
}

void
YupielLatexBuffer::generateSearchPathLabels(const RewriteSequenceSearch* graph,
					   const Vector<int>& steps,
					   int stateNr,
					   bool showCommand)
{
  //
  //	Print comment.
  //
  startComment();
  output << "show path labels " << stateNr;
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{show path labels}\\yupielSpace\\yupielNumber{" << stateNr << "}\\yupielEndCommand\\newline\n";
  //
  //	Print latex version of labels.
  //
  Index nrStates = steps.size();
  if (nrStates < 2)
    output << "\\par\\yupielResponse{Empty path.}\n";
  else
    {
      for (Index i = nrStates - 2; i >= 0; --i)  // skip the initial state
	{
	  const int label = graph->getStateRule(steps[i])->getLabel().id();
	  if (label == NONE)
	    output << "\\par\\yupielMisc{(unlabeled rule)}\n";
	  else
	    output << "\\par\\yupielLabel{" << Token::latexName(label) << "}\n";
	}
    }
  output <<"\\end{yupielResultParagraph}\n%\n%  End of show path labels\n%\n";    
}

void
YupielLatexBuffer::generateStrategySearchPathLabels(const StrategySequenceSearch* graph,
						   const Vector<int>& steps,
						   int stateNr,
						   bool showCommand)
{
  //
  //	Print comment.
  //
  startComment();
  output << "show path labels " << stateNr;
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{show path labels}\\yupielSpace\\yupielNumber{" << stateNr << "}\\yupielEndCommand\\newline\n";
  //
  //	Print latex version of labels.
  //
  Index nrStates = steps.size();
  if (nrStates < 2)
    output << "\\par\\yupielResponse{Empty path.}\n";
  else
    {
      for (Index i = nrStates - 2; i >= 0; --i)  // skip the initial state
	{
	  const StrategyTransitionGraph::Transition& trans = graph->getStateTransition(steps[i]);
	  Assert(trans.getType() != StrategyTransitionGraph::SOLUTION, "no solution transitions in search");
	  const int label = trans.getType() == StrategyTransitionGraph::RULE_APPLICATION
	                  ? trans.getRule()->getLabel().id() : trans.getStrategy()->id();
	  if (label == NONE)
	    output << "\\par\\yupielMisc{(unlabeled rule)}\n";
	  else
	    output << "\\par\\yupielLabel{" << Token::latexName(label) << "}\n";
	}
    }
  output <<"\\end{yupielResultParagraph}\n%\n%  End of show path labels\n%\n";
}

void
YupielLatexBuffer::generateSearchGraph(const RewriteSequenceSearch* graph, bool showCommand)
{
  //
  //	Print comment.
  //
  startComment();
  output << "show graph";
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{show graph}\\yupielEndCommand\\newline\n";
  //
  //	Print latex version of graph.
  //
  const VisibleModule* m = safeCastNonNull<VisibleModule*>(graph->getStateDag(0)->symbol()->getModule());
  int nrStates = graph->getNrStates();
  for (int i = 0; i < nrStates; ++i)
    {
      if (i != 0)
	output << "\\newline\n";
      DagNode* d = graph->getStateDag(i);
      output << "\\par\\yupielResponse{state}\\yupielSpace\\yupielNumber{" << i << "}\\yupielPunctuation{,}\\yupielSpace";
	generateType(d->getSort());
      output << "\\yupielPunctuation{:}$\\yupielSpace\n";
      MixfixModule::latexPrintDagNode(output, d);
      output << "$\n";
      
      int arcNr = 0;
      for (auto& j : graph->getStateFwdArcs(i))
	{
	  output << "\\par$\\yupielResponse{arc}\\yupielSpace\\yupielNumber{" << arcNr <<
	    "}\\yupielArcArrow\\yupielResponse{state}\\yupielSpace\\yupielNumber{" << j.first << "}$\n";
	  for (Rule* k : j.second)
	    {
	      output << "$\\yupielSpace\\yupielLeftParen";
	      m->latexPrintRule(output, nullptr, k);
	      output << "\\yupielRightParen$\n";
	    }
	  ++arcNr;
	}
    }
  output <<"\\end{yupielResultParagraph}\n%\n%  End of show graph\n%\n";    
}

void
YupielLatexBuffer::generateStrategySearchGraph(const StrategySequenceSearch* graph, bool showCommand)
{
  // Almost identical to generateSearchGraph, they could be merged

  //
  //	Print comment.
  //
  startComment();
  output << "show graph";
  endComment();
  //
  //	Print latex version of command.
  //
  output << "\\begin{yupielResultParagraph}\n";
  if (showCommand)
    output << "\\par\\yupielKeyword{show graph}\\yupielEndCommand\\newline\n";
  //
  //	Print latex version of graph.
  //
  const VisibleModule* m = safeCastNonNull<VisibleModule*>(graph->getStateDag(0)->symbol()->getModule());
  int nrStates = graph->getNrStates();
  for (int i = 0; i < nrStates; ++i)
    {
      if (!graph->validState(i))
	continue;
      if (i != 0)
	output << "\\newline\n";
      DagNode* d = graph->getStateDag(i);
      output << "\\par\\yupielResponse{state}\\yupielSpace\\yupielNumber{" << i << "}\\yupielPunctuation{,}\\yupielSpace";
	generateType(d->getSort());
      output << "\\yupielPunctuation{:}$\\yupielSpace\n";
      MixfixModule::latexPrintDagNode(output, d);
      output << "$\n";
      StrategyExpression* continuation = graph->getStrategyContinuation(i);
      if (continuation != nullptr)
	{
	  output << "\\par\\yupielResponse{next strategy}\\yupielPunctuation{:}\\yupielSpace ";
	  m->latexPrintStrategy(output, continuation);
	  output << '\n';
	}

      int arcNr = 0;
      for (auto& arc : graph->getStateFwdArcs(i))
	{
	  int nextState = graph->getRealStateNr(arc.first);
	  if (!graph->validState(nextState))
	    continue;

	  output << "\\par$\\yupielResponse{arc}\\yupielSpace\\yupielNumber{" << arcNr <<
	    "}\\yupielArcArrow\\yupielResponse{state}\\yupielSpace\\yupielNumber{" << nextState << "}$\n";
	  for (const auto &tr : arc.second)
	    {
	      output << "$\\yupielSpace\\yupielLeftParen";
	      switch (tr.getType())
		{
		  case StrategyTransitionGraph::RULE_APPLICATION:
		    m->latexPrintRule(output, nullptr, tr.getRule());
		    break;
		  case StrategyTransitionGraph::OPAQUE_STRATEGY:
		    m->latexPrintStrategyDecl(output, nullptr, tr.getStrategy());
		    break;
		  default:
		    break;
		}
	      output << "\\yupielRightParen$\n";
	    }
	  ++arcNr;
	}
    }
  output <<"\\end{yupielResultParagraph}\n%\n%  End of show graph\n%\n";
}
