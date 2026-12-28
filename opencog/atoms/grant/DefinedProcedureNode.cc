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

using namespace opencog;

/// DefinedProcedureNode
/// Look up the definition, and execute it, when called.
/// This enables direct calls, such as
/// (cog-execute! (DefinedProcedure "foo"))

DefinedProcedureNode::DefinedProcedureNode(std::string&& str) :
	Node(DEFINED_PROCEDURE_NODE, std::move(str)),
	_recursing(false)
{
}

DefinedProcedureNode::DefinedProcedureNode(Type t, std::string&& str) :
	Node(t, std::move(str)),
	_recursing(false)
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
	// wherever it happens, that's it; anything after the recrsive
	// call is dropped on the floor, and is never executed. So
	// strictly speaking "that's a bug". However, practical usage of
	// Atomese means that effectively no one at all will do this and
	// expect anything different.
	//
	// The other problem is that the _recursing flag should be
	// per-thread i.e. thread-local. As well as instance-local.
	// That way, two different threads executing this exact same
	// Node will not collide with one-another. But again, the chances
	// that anyone using Atomese will actuallly do something like
	// this is nil, and so we punt.
	if (_recursing)
	{
		// Recursive re-entry: clear the flag and return null. That is
		// the signal for the trampoline below to run the body again,
		// and this is how a tail-recursive procedure can loop forever
		// without growing the C++ stack.
		_recursing = false;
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

	// Trampoline: re-run the body whenever a recursive re-entry
	// clears the flag. This lets a tail-recursive procedure loop
	// forever without growing the C++ stack. The RAII guard clears
	// the flag on every exit path, including exceptions, so the flag
	// can never get stuck: a throwing execution must not make the
	// NEXT execute() of this atom return null (BUG-09).
	struct RecursionFlagReset {
		bool& flag;
		~RecursionFlagReset() { flag = false; }
	} flag_reset{_recursing};
	ValuePtr val;
	while (not _recursing)
	{
		_recursing = true;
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
