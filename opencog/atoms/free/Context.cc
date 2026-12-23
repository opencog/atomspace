/*
 * opencog/atoms/scope/Context.cc
 *
 * Copyright (C) 2017 OpenCog Foundation
 * All Rights Reserved
 *
 * Written by Nil Geisweiller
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

#include "Context.h"

#include <opencog/util/Logger.h>
#include <opencog/atoms/base/Atom.h>
#include <opencog/atoms/scope/Variables.h>
#include <opencog/atoms/scope/ScopeLink.h>

#include <sstream>

namespace opencog {

Context::Context(const Quotation& q,
                 const HandleSet& s,
                 bool i, const VariablesStack& v)
	: quotation(q), shadow(s), store_scope_variables(i), scope_variables(v) {}

Context::Context(bool s) : store_scope_variables(s) {}

void Context::update(const Handle& h)
{
	Type t = h->get_type();

	// Update shadow
	if (quotation.is_unquoted() and nameserver().isA(t, SCOPE_LINK))
	{
		const ScopeLinkPtr& slp(ScopeLinkCast(h));

		// Insert the new shadowing variables from the scope link
		const Variables& variables = slp->get_variables();
		shadow.insert(variables.varset.begin(), variables.varset.end());

		// Also insert terms that contain shadowing variables...
		const HandleSet& scoped_terms = slp->get_shadow_terms();
		shadow_terms.insert(scoped_terms.begin(), scoped_terms.end());

		// Push the variables to scope_variables
		if (store_scope_variables)
			scope_variables.push_front(variables);
	}

	// Update quotation
	quotation.update(t);
}

bool Context::is_quoted() const
{
	return quotation.is_quoted();
}

bool Context::is_unquoted() const
{
	return quotation.is_unquoted();
}

bool Context::consumable(Type t) const
{
	return quotation.consumable(t);
}

bool Context::is_free_variable(const Handle& h) const
{
	Type t = h->get_type();
	return (t == VARIABLE_NODE or t == GLOB_NODE)
		and quotation.is_unquoted()
		and not content_contains(HandleSeq(shadow.begin(), shadow.end()), h);
}

bool Context::operator==(const Context& other) const
{
	return (quotation == other.quotation)
		and ohs_content_eq(shadow, other.shadow)
		// The store flag is part of identity: a context that records
		// scope variables is not equal to one that does not, even when
		// the rest matches.  Scope variables are compared only when both
		// store them, since a non-storing context's stack is empty by
		// omission rather than by content.  Including the flag keeps ==
		// a proper equivalence relation; without it, == is non-transitive.
		and store_scope_variables == other.store_scope_variables
		and (not store_scope_variables
		     or scope_variables == other.scope_variables);
}

bool Context::operator<(const Context& other) const
{
	// Lexicographic order over (quotation, shadow, store flag,
	// scope_variables), kept consistent with operator== above. The store
	// flag is part of the order, so contexts that differ in whether they
	// store scope variables are never equivalent. Scope variables are
	// compared only when both store them, since a non-storing context's
	// stack is empty by omission rather than by content. This keeps
	// operator< a strict weak ordering, and operator== is exactly the
	// equivalence relation it induces.
	if (quotation < other.quotation)
		return true;
	if (other.quotation < quotation)
		return false;

	// Quotations are equivalent.
	if (shadow < other.shadow)
		return true;
	if (other.shadow < shadow)
		return false;

	// Quotation and shadow are equivalent. Order by the store flag
	// (false sorts before true) so that mixed-flag contexts are never
	// equivalent.
	if (store_scope_variables != other.store_scope_variables)
		return not store_scope_variables;

	// Same store flag. Compare scope variables only when both store them.
	if (store_scope_variables)
		return scope_variables < other.scope_variables;

	return false;
}

bool ohs_content_eq(const HandleSet& lhs, const HandleSet& rhs)
{
	if (lhs.size() != rhs.size())
		return false;

	auto lit = lhs.begin();
	auto rit = rhs.begin();
	while (lit != lhs.end()) {
		if (not content_eq(*lit, *rit))
			return false;
		++lit; ++rit;
	}
	return true;
}

std::string oc_to_string(const Context::VariablesStack& scope_variables,
                         const std::string& indent)
{
	std::stringstream ss;
	ss << indent << "size = " << scope_variables.size();
	int i = 0;
	for (const Variables& variables : scope_variables) {
		ss << std::endl << indent << "variables[" << i++ << "]:" << std::endl
		   << variables.to_string(indent + OC_TO_STRING_INDENT);
	}
	return ss.str();
}

std::string oc_to_string(const Context& c, const std::string& indent)
{
	std::stringstream ss;
	if (c == Context()) {
		ss << indent << "none";
	} else {
		ss << indent << "quotation: " << oc_to_string(c.quotation) << std::endl
		   << indent << "shadow:" << std::endl
		   << oc_to_string(c.shadow, indent + OC_TO_STRING_INDENT) << std::endl
		   << indent << "scope_variables:" << std::endl;
		if (c.store_scope_variables)
			ss << oc_to_string(c.scope_variables, indent + OC_TO_STRING_INDENT);
		else
			ss << indent + OC_TO_STRING_INDENT << "ignored";
	}
	return ss.str();
}

} // namespace opencog
