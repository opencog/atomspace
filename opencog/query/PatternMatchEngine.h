/*
 * PatternMatchEngine.h
 *
 * Author: Linas Vepstas February 2008
 *
 * Copyright (C) 2008,2009 Linas Vepstas <linasvepstas@gmail.com>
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

#ifndef _OPENCOG_PATTERN_MATCH_ENGINE_H
#define _OPENCOG_PATTERN_MATCH_ENGINE_H

#include <chrono>
#include <cstdint>
#include <map>
#include <set>
#include <stack>
#include <vector>

#include <opencog/atoms/atom_types/NameServer.h>
#include <opencog/atoms/pattern/Pattern.h>
#include <opencog/query/ConstraintDomain.h>
#include <opencog/query/PatternMatchCallback.h>

namespace opencog {

class AtomSpace;

class PatternMatchEngine
{
	// -------------------------------------------
	// Callback to whom the results are reported.
	PatternMatchCallback &_pmc;
	NameServer& _nameserver;

	// Private, locally scoped typedefs, not used outside of this class.

private:
	// -------------------------------------------
	// The pattern holds a collection of clauses that are to be
	// grounded. The variables are what are being directly grounded.

	// These are pointers; maybe they could be (should be?) references.
	const Variables* _variables;
	const Pattern* _pat;

	// -------------------------------------------
	// Recursive redex support. These are stacks of the clauses
	// above, that are being searched.
	std::stack<const Variables*>  _stack_variables;
	std::stack<const Pattern*>    _stack_pattern;

	void push_redex(void);
	void pop_redex(void);

	// --------------------------------------------
	// Current clause traversal state. These hold the state needed
	// to traverse a single clause, and find groundings for it.
	// Note, though, that these are cumulative: so e.g. the
	// var_grounding map accumulates variable groundings for this
	// clause, and all previous clauses so far.

	// Map of current groundings of variables to their grounds
	// Also contains grounds of subclauses (not sure why, this seems
	// to be needed)
	GroundingMap var_grounding;
	// Map of clauses to their current groundings
	GroundingMap clause_grounding;

	// All writes to var_grounding and clause_grounding go through the
	// helpers below, so that grounding-map manipulation is isolated in
	// a single place.  Each real change appends an undo record to
	// _undo_log; solution_push() and clause_stacks_push() record a mark
	// (the log length) instead of copying the whole map, and the matching
	// pops rewind the log to the mark, undoing only what changed.
	struct GroundingUndo
	{
		Handle key;        // the grounding key that changed
		Handle old_value;  // previous value; valid only when existed
		bool existed;      // key was present in the map before the change
		bool in_clause;    // change was to clause_grounding, not var_grounding
	};

	std::vector<GroundingUndo> _undo_log;
	std::vector<size_t> _undo_marks; // log length at each outstanding push

	inline void log_undo(const Handle& key, const Handle& old_value,
	                     bool existed, bool in_clause)
	{
		_undo_log.push_back(GroundingUndo{key, old_value, existed, in_clause});
	}

	inline void set_grounding(const Handle& key, const Handle& value)
	{
		auto it = var_grounding.find(key);
		if (it != var_grounding.end())
		{
			if (it->second == value) return; // no change; nothing to undo
			log_undo(key, it->second, true, false);
			it->second = value;
		}
		else
		{
			log_undo(key, Handle(), false, false);
			var_grounding.emplace(key, value);
		}
	}

	inline void set_clause_grounding(const Handle& key, const Handle& value)
	{
		auto it = clause_grounding.find(key);
		if (it != clause_grounding.end())
		{
			if (it->second == value) return;
			log_undo(key, it->second, true, true);
			it->second = value;
		}
		else
		{
			log_undo(key, Handle(), false, true);
			clause_grounding.emplace(key, value);
		}
	}

	// Read the grounding for key.  The call sites used to read these with
	// var_grounding[key], which inserts an undefined value when the key is
	// missing; keep that behavior, and log the insertion so it can be undone.
	inline const Handle& get_grounding(const Handle& key)
	{
		auto it = var_grounding.find(key);
		if (it != var_grounding.end()) return it->second;
		log_undo(key, Handle(), false, false);
		return var_grounding[key];
	}

	// Insert association between pattern ptm and its grounding hg into
	// var_grounding.
	//
	// Takes quotation into account, that is only insert unquoted
	// pattern, and if it is quoted, attempt to restore the unquoted
	// pattern (as the quote is hidden inside the PatternTerm). This is
	// especially useful for recording subclause patterns, which turn
	// out to be useful during instantiation.
	void record_grounding(const PatternTermPtr& ptm, const Handle& hg);

	void clear_current_state(void);  // clear the stuff above

	// -------------------------------------------
	// ChoiceLink state management
	// Similar to permutation state management.
	typedef std::map<PatternTermPtr, size_t> ChoiceState;

	ChoiceState _choice_state;
	bool _need_choice_push;

	size_t curr_choice(const PatternTermPtr&, const Handle&);
	bool have_choice(const PatternTermPtr&, const Handle&);

	// Iteration control for choice links. Branchpoint advances
	// whenever _choose_next is set to true.
	bool _choose_next;

	// -------------------------------------------
	// Unordered Link support
	// Similar to ChoiceLink state management.
	typedef PatternTermSeq Permutation;
	typedef std::map<PatternTermPtr, Permutation> PermState; // alt: ChoiceState
	typedef std::map<PatternTermPtr, int> PermCount;
	typedef std::map<PatternTermPtr, bool> PermOdo;
	typedef std::map<PatternTermPtr, PermOdo> PermOdoState;

	PermState _perm_state;
	Permutation curr_perm(const PatternTermPtr&);
	bool have_perm(const PatternTermPtr&);

	// Iteration control for unordered links. Branchpoint advances
	// whenever take_step is set to true.
	bool _perm_take_step;
	bool _perm_have_more;
	bool _perm_go_around;
	PatternTermPtr _perm_to_step;
	std::stack<PatternTermPtr> _perm_step_saver;
	PatternTermPtr _perm_breakout;

	PermOdo _perm_odo;
	PermOdo _perm_podo;
	PermOdoState _perm_odo_state;

	std::stack<bool> _perm_take_stack;
	std::stack<bool> _perm_more_stack;
	std::stack<PatternTermPtr> _perm_stepper_stack;
	std::stack<PatternTermPtr> _perm_breakout_stack;
	std::stack<PermOdoState> _perm_odo_stack;

	std::stack<PermState> _perm_stack;
	PermCount _perm_count;
	std::stack<PermCount> _perm_count_stack;

	void perm_push(void);
	void perm_pop(void);

	// --------------------------------------------
	// Glob state management

	// Record where the globs are (branchpoints)
	typedef std::pair<PatternTermPtr, std::pair<size_t, size_t>> GlobPos;
	typedef std::stack<GlobPos> GlobPosStack;

	// Record how many atoms have been grounded to the globs
	typedef std::map<PatternTermPtr, size_t> GlobGrd;
	typedef std::pair<GlobGrd, GlobPosStack> GlobState;

	// GlobState can be defined as either std::map (aka std::_Rb_tree)
	// or as std::unordered_map (aka std::_Hashtable). I looked for a
	// performance difference between these two, but could not find one,
	// at least with the `guile -l nano-en.scm` benchmark.
	// (As of Dec 2019, using gcc-8.3.0 and glibc-2.28)
	std::map<PatternTermSeq, GlobState> _glob_state;
	// std::unordered_map<PatternTermSeq, GlobState> _glob_state;

	// --------------------------------------------
	// Sparse matching state management
	// Similar to choice, unordered and glob state management.
	typedef std::vector<int> Rotors;
	typedef std::map<PatternTermPtr, Rotors> SparseState;
	typedef std::map<PatternTermPtr, Handle> SparseGlob;
	typedef std::map<PatternTermPtr, PatternTermSeq> SparseTerm;

	SparseState _sparse_state;
	SparseGlob _sparse_glob;
	SparseTerm _sparse_term;
	bool _sparse_take_step;

	bool setup_rotors(const PatternTermPtr&, const Handle&);
	bool have_more_rotors(const PatternTermPtr&);
	bool record_sparse(const PatternTermPtr&, const Handle&);

	// --------------------------------------------
	// Constraint propagation for ExclusiveLink
	// Used to prune permutation search in unordered links.
	ConstraintDomain _constraint_domain;
	bool _use_constraint_domain;
	void init_constraint_domains(void);
	bool propagate_exclusive(const Handle& var, const Handle& value);

	// --------------------------------------------
	// Methods and state that select the next clause to be grounded.
	bool do_next_clause(void);
	bool clause_accepted;

	// --------------------------------------------
	// State that manages the next PresentLink subterm to be grounded.
	// Similar to the next-clause, above, and someday should be unified
	// with it. XXX Needs to move to the Mixin class... XXX FIXME.

	bool next_untried_present(const PatternTermPtr&,
	                          const PatternTermPtr&,
	                          PatternTermPtr&, PatternTermPtr&,
	                          Handle&);
	typedef std::set<PatternTermPtr> IssuedSet;
	IssuedSet issued_present;

	// -------------------------------------------
	// Methods that help avoid pointless searches
	bool is_clause_grounded(const PatternTermPtr&) const;
	HandleSeq clause_grounding_key(const Handle&,
	                               const HandleSeq&) const;

	// Positive and negative caches of clauses.
	// Pointer-hashed (PtrSeqHash): keys hash element-wise by atom
	// pointer, no dereference; equality is element-wise pointer equality.
	std::unordered_map<HandleSeq, Handle, PtrSeqHash> _gnd_cache;
	std::unordered_set<HandleSeq, PtrSeqHash> _nack_cache;

	// -------------------------------------------
	// Stack used to store current traversal state for a single
	// clause. These are pushed when a clause is fully grounded,
	// and a new clause is about to be started. These are popped
	// in order to get back to the original clause, and resume
	// traversal of that clause, where it was last left off.
	void solution_push(void);
	void solution_pop(void);
	void solution_drop(void);

	// Undo all grounding changes logged after the given log mark.
	void undo_to(size_t mark);

	// (The partial-grounding stacks used to live here.  The grounding maps
	// are now saved and restored with the undo log declared above.)

	std::stack<ChoiceState> choice_stack;

	// push, pop and clear these states.
	void clause_stacks_push(void);
	void clause_stacks_pop(void);
	void clause_stacks_clear(void);
	unsigned int _clause_stack_depth;

	// -------------------------------------------
	// Methods that run when all clauses have been grounded.

	std::vector<GroundingMap> _var_ground_cache;
	std::vector<GroundingMap> _term_ground_cache;
	bool _forall_state = true;
	bool _did_check_forall;

	// Report a fully grounded pattern to the callback.
	bool report_grounding(const GroundingMap &var_soln,
	                      const GroundingMap &term_soln);
	bool report_forall(void);

	// -------------------------------------------
	// Time-budget guard against runaway combinatorial searches.
	// Enabled only for patterns that contain unordered links -- their
	// permutation spaces are the runaway risk (see set_pattern).  For
	// such patterns, unorder_compare() counts each permutation step and
	// checks the wall clock roughly once per second (every 2^22 steps,
	// see TIME_CHECK_MASK in PatternMatchEngine.cc).  When the budget
	// is exceeded, _time_budget_exceeded is set (and logged once), and
	// the search TERMINATES gracefully: the permutation loop bails out
	// and unwinds through the normal backtracking paths.  Default
	// budget: one hour.  Patterns without unordered links leave the
	// guard dormant at zero cost.
	std::chrono::steady_clock::time_point _search_start;
	std::chrono::nanoseconds _time_budget = std::chrono::hours(1);
	uint64_t _step_counter = 0;
	bool _time_budget_exceeded = false;
	bool _time_guard_enabled = false;

	// -------------------------------------------
	// Recursive tree comparison algorithm.
	unsigned int depth; // Recursion depth for tree_compare.

	typedef enum {
		CALL_ORDER,
		CALL_GLOB,
		CALL_SPARSE,
		CALL_UNORDER,
		CALL_PRESENT,
		CALL_CHOICE,
		CALL_CACHE,
		CALL_SOLN
	} Caller;   // debug-print call-tracing.

	bool tree_compare(const PatternTermPtr&, const Handle&, Caller);

	bool variable_compare(const Handle&, const Handle&);
	bool self_compare(const PatternTermPtr&);
	bool node_compare(const Handle&, const Handle&);
	bool present_compare(const PatternTermPtr&, const Handle&);
	bool choice_compare(const PatternTermPtr&, const Handle&);
	bool ordered_compare(const PatternTermPtr&, const Handle&);
	bool unorder_compare(const PatternTermPtr&, const Handle&);
	bool sparse_compare(const PatternTermPtr&, const Handle&);
	bool glob_compare(const PatternTermSeq&, const HandleSeq&);

	// -------------------------------------------
	// Upwards-walking and grounding of a single clause.
	// See PatternMatchEngine.cc for descriptions
	bool explore_clause(const PatternTermPtr&, const Handle&,
	                    const PatternTermPtr&);
	bool explore_clause_direct(const PatternTermPtr&, const Handle&,
	                           const PatternTermPtr&);
	bool explore_clause_evaluatable(const PatternTermPtr&, const Handle&,
	                                const PatternTermPtr&);
	bool explore_clause_identical(const PatternTermPtr&, const Handle&,
	                              const PatternTermPtr&);
	bool explore_clause_cacheable(const PatternTermPtr&, const Handle&,
	                              const PatternTermPtr&);
	bool explore_term_branches(const PatternTermPtr&, const Handle&,
	                           const PatternTermPtr&);
	bool explore_up_branches(const PatternTermPtr&, const Handle&,
	                         const PatternTermPtr&);
	bool explore_upord_branches(const PatternTermPtr&, const Handle&,
	                            const PatternTermPtr&);
	bool explore_upund_branches(const PatternTermPtr&, const Handle&,
	                            const PatternTermPtr&);
	bool explore_upspar_branches(const PatternTermPtr&, const Handle&,
	                             const PatternTermPtr&);
	bool explore_upglob_branches(const PatternTermPtr&, const Handle&,
	                             const PatternTermPtr&);
	bool explore_glob_branches(const PatternTermPtr&, const Handle&,
	                           const PatternTermPtr&);
	bool explore_sparse_branches(const PatternTermPtr&, const Handle&,
	                             const PatternTermPtr&);
	bool explore_type_branches(const PatternTermPtr&, const Handle&,
	                           const PatternTermPtr&);
	bool explore_odometer(const PatternTermPtr&, const Handle&,
	                      const PatternTermPtr&);
	bool explore_unordered_branches(const PatternTermPtr&, const Handle&,
	                                const PatternTermPtr&);
	bool explore_choice_branches(const PatternTermPtr&, const Handle&,
	                             const PatternTermPtr&);
	bool explore_present_branches(const PatternTermPtr&, const Handle&,
	                              const PatternTermPtr&);
	bool explore_single_branch(const PatternTermPtr&, const Handle&,
	                           const PatternTermPtr&);
	bool do_term_up(const PatternTermPtr&, const Handle&,
	                const PatternTermPtr&);
	bool clause_accept(const PatternTermPtr&, const Handle&);

public:
	PatternMatchEngine(PatternMatchCallback&);
	void set_pattern(const Variables&, const Pattern&);

	// Set the wall-clock budget for this search.  Once the budget is
	// exceeded the search terminates gracefully (and logs that it was
	// terminated).  Default: one hour.  A zero budget terminates the
	// search at the first clock check (~2^22 permutation steps in).
	// Only patterns containing unordered links engage the guard; for
	// others this is a no-op.
	void set_time_budget(std::chrono::nanoseconds budget)
	{
		_time_budget = budget;
	}

	// True once the time budget has been exceeded and the search
	// terminated because of it.
	bool time_budget_exceeded(void) const { return _time_budget_exceeded; }

	// Examine the locally connected neighborhood for possible
	// matches.
	bool explore_neighborhood(const PatternTermPtr&, const Handle&,
	                          const PatternTermPtr&);

	// Evaluate constant evaluatable and ground it via the
	// PatternMatchCallback. It is assumed that all clauses are
	// connected by an AndLink.
	bool explore_constant_evaluatables(const PatternTermSeq& clauses);

	// Handy-dandy utilities
	static void print_solution(const GroundingMap &vars,
	                           const GroundingMap &clauses);
	static void log_solution(const GroundingMap &vars,
	                         const GroundingMap &clauses);

	static void log_term(const HandleSet &vars,
	                     const HandleSeq &clauses);
};

} // namespace opencog

#endif // _OPENCOG_PATTERN_MATCH_ENGINE_H
