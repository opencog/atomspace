/*
 * NextSearchMixin.cc
 *
 * Copyright (C) 2008,2009,2011,2014,2015,2020 Linas Vepstas
 *
 * Author: Linas Vepstas <linasvepstas@gmail.com>  February 2008
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License v3 as
 * published by the Free Software Foundation and including the exceptions
 * at http://opencog.org/wiki/Licenses
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program; if not, write to:
 * Free Software Foundation, Inc.,
 * 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.
 */

#include <opencog/util/oc_assert.h>
#include <opencog/atomspace/AtomSpace.h>
#include <opencog/atoms/free/FindUtils.h>

#include "InitiateSearchMixin.h"
#include "PatternMatchEngine.h"

// #define QDEBUG 1
#ifdef QDEBUG
#define DO_LOG(STUFF) STUFF
#else
#define DO_LOG(STUFF)
#endif

using namespace opencog;

/* ======================================================== */

void InitiateSearchMixin::push(void)
{
	_issued_stack.push(_issued);
}

void InitiateSearchMixin::pop(void)
{
	_issued = std::move(_issued_stack.top());
	_issued_stack.pop();
}

/**
 * Search for the next untried, (thus ungrounded, unsolved) clause.
 *
 * The "issued" set contains those clauses which are currently in play,
 * i.e. those for which a grounding is currently being explored. Both
 * grounded, and as-yet-ungrounded clauses may be in this set.  The
 * sole reason of this set is to avoid infinite recursion, i.e. of
 * re-identifying the same clause over and over as unsolved.
 *
 * The words "solved" and "grounded" are used as synonyms through out
 * the code.
 *
 * Additional complications are introduced by the presence of
 * evaluatable terms, black-box terms, and optional clauses. An
 * evaluatable term is any term that needs to be evaluated to determine
 * if it matches: such terms typically do not exist in the atomspace;
 * they are "virtual", and "exist" only when the evaluation returns
 * "true". Thus, these can only be grounded after all other possible
 * clauses are grounded; thus these are saved for last.  It is always
 * possible to save these for last, because earlier stages have
 * guaranteed that all of the non-virtual clauses are connected.
 * Anyway, evaluatables come in two forms: those that can be evaluated
 * quickly, and those that require a "black-box" evaluation of some
 * scheme or python code. Of the two, we save "black-box" for last.
 *
 * Then, after grounding all of the mandatory clauses (virtual or not),
 * we look for optional clauses, if any. Again, these might be virtual,
 * and they might be black...
 *
 * Thus, we use a helper function to broaden the search in each case.
 */
bool InitiateSearchMixin::get_next_clause(PatternTermPtr& clause,
                                          PatternTermPtr& joint)
{
	if (0 == _next_choices.size())
	{
		if (0 < _choice_stack.size())
		{
			_next_choices = std::move(_choice_stack.top());
			_choice_stack.pop();
		}
		return false;
	}

	const Choice& ch(_next_choices.back());
	clause = ch.clause;
	joint = ch.start_term;
	_next_choices.pop_back();

	_issued.insert(clause);
	return true;
}

void InitiateSearchMixin::next_connections(const GroundingMap& var_grounding)
{
	_choice_stack.push(_next_choices);
	_next_choices.clear();

	// First, try to ground all the mandatory clauses, only.
	// no virtuals, no black boxes, no absents.
	if (get_next_thinnest_clause(var_grounding, false, false)) return;

	// Don't bother looking for evaluatables if they are not there.
	if (_pattern->have_evaluatables)
	{
		if (get_next_thinnest_clause(var_grounding, true, false)) return;
	}

	// Try again, this time, considering the absent clauses.
	if (not _pattern->absents.empty())
	{
		if (get_next_thinnest_clause(var_grounding, false, true)) return;
		if (_pattern->have_evaluatables)
		{
			if (get_next_thinnest_clause(var_grounding, true, true)) return;
		}
	}

	// Now loop over all for-all clauses.
	// All variables must necessarily be grounded at this point.
	for (const PatternTermPtr& root : _pattern->always)
	{
		if (_issued.end() != _issued.find(root)) continue;
		for (const Handle &v : _variables->varset)
		{
			if (is_free_in_tree(root->getHandle(), v))
			{
				Choice ch;
				ch.clause = root;
				ch.start_term = term_of_handle(v, root);
				_next_choices.emplace_back(ch);
				return;
			}
		}
		throw RuntimeException(TRACE_INFO, "BUG! Somethings wrong!!");
	}

	// Make sure all clauses have been grounded.
	// Skip constraint-only ExclusiveLinks (those with 2+ variables) -
	// their constraints are enforced via propagate_exclusive().
	// ExclusiveLinks with constants still need to be issued and evaluated.
	for (const PatternTermPtr& root : _pattern->pmandatory)
	{
		// Skip ExclusiveLinks that are in the exclusives list (constraint-only)
		bool is_constraint_excl = false;
		for (const PatternTermPtr& excl : _pattern->exclusives)
		{
			if (excl == root) { is_constraint_excl = true; break; }
		}
		if (is_constraint_excl)
			continue;

		if (_issued.end() == _issued.find(root))
		{
			throw RuntimeException(TRACE_INFO,
				"BUG! Still have ungrounded clauses!!");
		}
	}
}

// Count the number of ungrounded variables in a clause.
//
// This is used to search for the "thinnest" ungrounded clause:
// the one with the fewest ungrounded variables in it. Thus, if
// there is just one variable that needs to be grounded, then this
// can be done in a direct fashion; it resembles the concept of
// "unit propagation" in the DPLL algorithm.
//
// XXX TODO ... Rather than counting the number of variables, we
// should instead look for one with the smallest incoming set.
// That is because the very next thing that we do will be to
// iterate over the incoming set of "pursue" ... so it could be
// a huge pay-off to minimize this.
//
// If there are two ungrounded variables in a clause, then the
// "thickness" is the *product* of the sizes of the two incoming
// sets. Thus, the fewer ungrounded variables, the better.
//
// Danger: this assumes a suitable dataset, as otherwise, the cost
// of this "optimization" can add un-necessarily to the overhead.
//
unsigned int InitiateSearchMixin::thickness(const PatternTermPtr& clause,
                                            const HandleSet& live)
{
	// If there are only zero or one ungrounded vars, then any clause
	// will do. Blow this pop stand.
	if (live.size() < 2) return 1;

	const Handle& hclause = clause->getHandle();
	unsigned int count = 0;
	for (const Handle& v : live)
	{
		if (is_unquoted_in_tree(hclause, v)) count++;
	}
	return count;
}

/// get_glob_embedding() -- given glob node, return term that it grounds.
///
/// If a GlobNode has a grounding, then there is always some
/// corresponding term which contains that grounded GlobNode and is
/// grounded. If that term appears in two (or more) clauses, then
/// return it, so that it is used as the pivot point to the next
/// ungrounded clause.  If there is no such term, then just  return the
/// glob.
Handle InitiateSearchMixin::get_glob_embedding(const GroundingMap& var_grounding,
                                               const Handle& glob)
{
	// If the glob is in only one clause, there is no connectivity map.
	if (0 == _pattern->connectivity_map.count(glob)) return glob;

	// Find some clause, any clause at all, containing the glob,
	// that has not been grounded so far. We need to do this because
	// the glob might appear in three clauses, with two of them
	// grounded by a common term, and the third ungrounded
	// with no common term.
	const auto& clauses =  _pattern->connectivity_map.equal_range(glob);
	auto clpr = clauses.first;
	for (; clpr != clauses.second; clpr++)
	{
		if (_issued.end() == _issued.find(clpr->second)) break;
	}

	// Glob is not in any ungrounded clauses.
	if (clpr == clauses.second) return glob;

	std::pair<Handle, PatternTermPtr> glbt({glob, clpr->second});
	auto ptms = _pattern->connected_terms_map.find(glbt);
	if (ptms == _pattern->connected_terms_map.end() or ptms->second.empty())
	{
		// No connectivity information for this (glob, clause) pair;
		// per the doc comment above, fall back to the glob itself.
		return glob;
	}
	const PatternTermPtr& ptm = ptms->second[0];

	// Here, ptm is the glob itself. It will almost surely
	// be in some term. The test for nullptr will surely never
	// trigger.
	const PatternTermPtr& parent = ptm->getParent();
	if (nullptr == parent) return glob;

	// If this term appears in more than one clause, then it
	// can be used as a pivot.
	const Handle& embed = parent->getHandle();
	if ((var_grounding.end() != var_grounding.find(embed)) and
	    (1 < _pattern->connectivity_map.count(embed)))
		return embed;

	return glob;
}

/// Work-horse for `next_connections`. Locates the actual clause
/// to run next. Takes two boolean flags: When the boolean is not set,
/// then only those clauses satsifying the criterion are considered,
/// else all clauses are considered.
///
/// Return true if we found the next ungrounded clause.
///
/// Terminology:
/// Joint is a (variable) node that's shared between several clauses,
/// where one of the clauses has been grounded, and another has not.
/// Traversal continues upwards from this node, searching for the top
/// of the ungrounded clause.
bool InitiateSearchMixin::get_next_thinnest_clause(const GroundingMap& var_grounding,
                                                   bool search_eval,
                                                   bool search_absents)
{
	// Make a list of the as-yet ungrounded variables.
	HandleSet ungrounded_vars;

	// Grounded variables ordered by the size of their grounding
	// incoming set. Ideally, we should look only at the incoming
	// set that matches the type of the parent term. But for now,
	// this simpler code is good enough. XXX FIXME someday?
	std::multimap<std::size_t, Handle> thick_vars;

	for (const Handle &v : _variables->varset)
	{
		const auto& gnd = var_grounding.find(v);
		if (gnd != var_grounding.end())
		{
			// We cannot use GlobNode's directly as joiners, because
			// we don't know how they fit. Instead, we have to fish
			// out a term that contains a grounded glob, and use
			// that term as the joiner.
			if (GLOB_NODE == v->get_type())
			{
				Handle embed = get_glob_embedding(var_grounding, v);
				auto eg = var_grounding.find(embed);
				if (eg == var_grounding.end()) continue;
				std::size_t incoming_set_size = eg->second->getIncomingSetSize();
				thick_vars.insert(std::make_pair(incoming_set_size, embed));
			}
			else
			{
				std::size_t incoming_set_size = gnd->second->getIncomingSetSize();
				thick_vars.insert(std::make_pair(incoming_set_size, v));
			}
		}
		else ungrounded_vars.insert(v);
	}

	// Search for an as-yet ungrounded clause. Search for required
	// clauses first; then, only if none of those are left, move on
	// to the optional clauses.  We can find ungrounded clauses by
	// looking at the grounded vars, looking up the root, to see if
	// the root is grounded.  If its not, start working on that.
	Handle joint(Handle::UNDEFINED);
	PatternTermPtr unsolved_clause(PatternTerm::UNDEFINED);
	size_t thinnest_joint = 0;
	size_t thinnest_clause = 0;
	bool unsolved = false;

	// We are looking for a joining atom, one that is shared in common
	// with the a fully grounded clause, and an as-yet ungrounded clause.
	// The joint is called "pursue", and the unsolved clause that it
	// joins will become our next untried clause. We choose joining atom
	// with smallest size of its incoming set. If there are many such
	// atoms we choose one from clauses with minimal number of ungrounded
	// yet variables.

	// Track variables reachable through ExclusiveLinks for second pass
	HandleSet reachable_via_exclusive;

	for (const auto& tckvar : thick_vars)
	{
		std::size_t pursue_thickness = tckvar.first;
		const Handle& pursue = tckvar.second;

		if (unsolved and pursue_thickness > thinnest_joint) break;

		const auto& root_list = _pattern->connectivity_map.equal_range(pursue);
		for (auto it = root_list.first; it != root_list.second; it++)
		{
			const PatternTermPtr& root = it->second;
			bool already_issued = (_issued.end() != _issued.find(root));
			bool has_eval = root->hasAnyEvaluatable();
			bool is_absent = root->isAbsent();

			// Check if this is a constraint-only ExclusiveLink (in _pattern->exclusives)
			// These have 2+ variables and are used for constraint propagation.
			// ExclusiveLinks with constants should still be issued and evaluated.
			bool is_constraint_excl = false;
			for (const PatternTermPtr& excl : _pattern->exclusives)
			{
				if (excl == root) { is_constraint_excl = true; break; }
			}

			// Skip constraint-only ExclusiveLinks as clauses to explore.
			// But use them as connectivity bridges by finding all their variables.
			if (is_constraint_excl)
			{
				// Find all ungrounded variables in this ExclusiveLink
				const auto& clause_vars = _pattern->clause_variables.find(root);
				if (clause_vars != _pattern->clause_variables.end())
				{
					for (const Handle& var : clause_vars->second)
					{
						if (ungrounded_vars.find(var) != ungrounded_vars.end())
							reachable_via_exclusive.insert(var);
					}
				}
				continue;
			}

			bool ok = !already_issued and
			          (search_eval or !has_eval) and (search_absents or !is_absent);
			if (ok)
			{
				unsigned int root_thickness = thickness(root, ungrounded_vars);
				if (not unsolved or root_thickness < thinnest_clause)
				{
					thinnest_clause = root_thickness;
					thinnest_joint = pursue_thickness;
					unsolved_clause = root;
					joint = pursue;
					unsolved = true;
				}
			}
		}
	}

	// Second pass: look for non-ExclusiveLink clauses connected to
	// variables reachable through ExclusiveLinks
	if (not unsolved and reachable_via_exclusive.size() > 0)
	{
		for (const Handle& reachable : reachable_via_exclusive)
		{
			const auto& root_list = _pattern->connectivity_map.equal_range(reachable);
			for (auto it = root_list.first; it != root_list.second; it++)
			{
				const PatternTermPtr& root = it->second;
				bool already_issued = (_issued.end() != _issued.find(root));
				bool has_eval = root->hasAnyEvaluatable();
				bool is_absent = root->isAbsent();

				// Skip constraint-only ExclusiveLinks (in _pattern->exclusives)
				bool is_constraint_excl = false;
				for (const PatternTermPtr& excl : _pattern->exclusives)
				{
					if (excl == root) { is_constraint_excl = true; break; }
				}
				if (is_constraint_excl) continue;

				bool ok = !already_issued and
				          (search_eval or !has_eval) and (search_absents or !is_absent);
				if (ok)
				{
					// For second-pass clauses, we need to find a CONSTANT
					// in the clause since the reachable variable is ungrounded.
					// Find a constant using find_starter.
					size_t depth = 0, width = 0;
					PatternTermPtr start_term;
					Handle starter = find_starter(root, depth, start_term, width);
					if (starter)
					{
						unsigned int root_thickness = thickness(root, ungrounded_vars);
						if (not unsolved or root_thickness < thinnest_clause)
						{
							thinnest_clause = root_thickness;
							thinnest_joint = width; // Use incoming set size
							unsolved_clause = root;
							joint = starter;  // Use the CONSTANT as joint
							unsolved = true;
						}
					}
				}
			}
		}
	}

	// Some clauses have no variables in them, and so the above loops
	// will not find them. Try these now. This means that the
	// variable-free clauses run last. If the user wants to run them
	// earlier, they can always use a SequentialAndLink.
	if (not unsolved and search_eval)
	{
		for (const PatternTermPtr& root : _pattern->pmandatory)
		{
			if (_issued.end() != _issued.find(root)) continue;

			// Clauses with no variables are (by definition)
			// evaluatable. So we don't check if they're evaluatable.
			const HandleSeq& varseq = _pattern->clause_variables.at(root);
			if (0 == varseq.size())
			{
				Choice ch;
				ch.clause = root;
				ch.start_term = root;
				_next_choices.emplace_back(ch);
				return true;
			}
		}
	}

	// Did not find anything.
	if (not unsolved or PatternTerm::UNDEFINED == unsolved_clause) return false;

	// Return what we found.
	if (unsolved_clause->isChoice())
	{
		for (const PatternTermPtr& alt : unsolved_clause->getOutgoingSet())
		{
			Choice ch;
			ch.clause = unsolved_clause;
			ch.start_term = term_of_handle(joint, alt);
			_next_choices.emplace_back(ch);
		}

		// Special case.
		_issued.insert(unsolved_clause);
	}
	else
	{
		PatternTermSeq stseq = term_choices_of_handle(joint, unsolved_clause);
		for (const PatternTermPtr& stm : stseq)
		{
			Choice ch;
			ch.clause = unsolved_clause;
			ch.start_term = stm;
			_next_choices.emplace_back(ch);
		}
	}
	return true;
}

/* ===================== END OF FILE ===================== */
