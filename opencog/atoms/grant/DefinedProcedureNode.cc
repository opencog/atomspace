/*
 * opencog/atoms/grant/DefinedProcedureNode.cc
 *
 * Copyright (C) 2009, 2013-2015, 2020, 2024, 2025 Linas Vepstas
 * SPDX-License-Identifier: AGPL-3.0-or-later
 * All Rights Reserved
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

#include <opencog/atoms/grant/DefinedProcedureNode.h>
#include <opencog/atoms/grant/DefineLink.h>
#include <opencog/atomspace/AtomSpace.h>

#include <unordered_map>

using namespace opencog;

namespace {
	// Per-thread, per-atom recursion tracking for the tail-recursion
	// trampoline in DefinedProcedureNode::execute(). A single per-atom
	// flag would collide when two threads execute the same atom; this
	// gives each thread its own flag for each atom. An entry is created
	// when an atom starts executing on this thread, and erased when it
	// finishes, so the map does not accumulate entries.
	thread_local std::unordered_map<DefinedProcedureNode*, bool> t_recursing;
}

/// DefinedProcedureNode
/// Look up the definition, and execute it, when called.
/// This enables direct calls, such as
/// (cog-execute! (DefinedProcedure "foo"))

DefinedProcedureNode::DefinedProcedureNode(std::string&& str) :
	Node(DEFINED_PROCEDURE_NODE, std::move(str))
{
}

DefinedProcedureNode::DefinedProcedureNode(Type t, std::string&& str) :
	Node(t, std::move(str))
{
	if (not is_type(DEFINED_PROCEDURE_NODE))
	{
		const std::string& tname = nameserver().getTypeName(t);
		throw InvalidParamException(TRACE_INFO,
			"Expecting a DefinedProcedureNode, got %s", tname.c_str());
	}
}

ValuePtr DefinedProcedureNode::execute(AtomSpace* as,
                                       bool silent)
{
	// Implement a fake tail-recursive stunt. Its not quite correct,
	// for several reasons.
	//
	// First, we don't check for the recursion happening at the tail;
	// wherever it happens, that's it; anything after the recursive
	// call is dropped on the floor, and is never executed. So
	// strictly speaking "that's a bug". However, practical usage of
	// Atomese means that effectively no one at all will do this and
	// expect anything different.
	//
	// The recursion flag is per-thread (t_recursing above), so two
	// threads executing this same Node do not collide with one another.
	//
	// This is one of two tail-recursion handlers in the code base.
	// The other is in EvaluatableLink::bevaluate(), which loops a
	// SequentialAnd / SequentialOr whose tail refers back to itself
	// (see is_tail_rec() there); that one covers DefinedPredicate
	// self-recursion. This trampoline covers a DefinedProcedure
	// re-entering itself. The two are independent.

	// If this thread is already executing this atom, then this is a
	// recursive re-entry (a tail call): clear the flag to signal the
	// trampoline below to re-run the body, and return null. That is
	// how a tail-recursive procedure can loop forever without growing
	// the C++ stack.
	auto it = t_recursing.find(this);
	if (t_recursing.end() != it)
	{
		it->second = false;
		return nullptr;
	}

	// Definitions might be located in an AtomSpace that is
	// a child of the AtomSpace holding this DefinedProcedureNode.
	const AtomSpace* search_as = as ? as : getAtomSpace();
	Handle defn(DefineLink::get_definition(get_handle(), search_as));
	if (nullptr == defn)
		throw RuntimeException(TRACE_INFO,
			"DefinedProcedureNode \"%s\" is not defined", get_name().c_str());

	if (not defn->is_executable()) return defn;

	// Not a re-entry: this is the outermost execution of this atom on
	// this thread. Mark it, and erase the mark on every exit path,
	// including exceptions, so the flag can never get stuck: a throwing
	// execution must not make the NEXT execute() of this atom return
	// null (BUG-09), and the map does not accumulate entries.
	t_recursing[this] = false;
	struct RecursionFlagReset {
		DefinedProcedureNode* atom;
		~RecursionFlagReset() { t_recursing.erase(atom); }
	} flag_reset{this};

	// Trampoline: re-run the body whenever a recursive re-entry
	// clears the flag.
	ValuePtr val;
	while (not t_recursing[this])
	{
		t_recursing[this] = true;
		val = defn->execute(defn->getAtomSpace(), silent);
	}
	return val;
}

/// Evaluate a defined predicate by evaluating its definition.
/// The definition may itself be a chain of defined predicates; resolve
/// the chain, and guard against definition cycles, the same way
/// EvaluationLink does.
bool DefinedProcedureNode::bevaluate(AtomSpace* as, bool silent)
{
	if (DEFINED_PREDICATE_NODE != get_type())
		throw RuntimeException(TRACE_INFO,
			"DefinedProcedureNode \"%s\" is not evaluatable",
			get_name().c_str());

	Handle h(get_handle());
	Type t = DEFINED_PREDICATE_NODE;
	HandleSet seen;
	seen.insert(h);
	while (DEFINED_PREDICATE_NODE == t)
	{
		h = DefineLink::get_definition(h);
		t = h->get_type();
		if (not seen.insert(h).second)
			throw RuntimeException(TRACE_INFO,
				"DefinedProcedureNode: cyclic definition chain at %s",
				h->to_short_string().c_str());
	}

	if (not h->is_evaluatable())
		throw RuntimeException(TRACE_INFO,
			"Expecting EvaluatableLink, got %s\n",
			h->to_string().c_str());

	return h->bevaluate(as, silent);
}

DEFINE_NODE_FACTORY(DefinedProcedureNode, DEFINED_PROCEDURE_NODE)
