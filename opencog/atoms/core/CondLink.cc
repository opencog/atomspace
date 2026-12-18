/*
 * opencog/atoms/core/CondLink.cc
 *
 * Copyright (C) 2019 Kasim Ebrahim
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License v3 as
 * published by the Free Software Foundation and including the
 * exceptions at http://opencog.org/wiki/Licenses
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public
 * License along with this program; if not, write to:
 * Free Software Foundation, Inc.,
 * 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.
 */

#include "CondLink.h"

using namespace opencog;

void CondLink::init(void)
{
	if (0 == _outgoing.size())
		throw SyntaxException(TRACE_INFO,
		                      "CondLink is expected to be arity greater-than 0!");

	if (1 == _outgoing.size()) {
		default_exp = _outgoing[0];
		return;
	}

	// A CondLink is either fully wrapped -- every condition/expression
	// pair inside a LIST_LINK -- or fully flat -- conditions and
	// expressions in alternating even/odd positions. The two formats
	// must not be mixed, regardless of element order.
	bool saw_wrapped = false;
	bool saw_flat = false;

	for (unsigned i = 0; i < _outgoing.size(); ++i) {
		// If the conditions and expressions are wrapped in list_link
		if (LIST_LINK == _outgoing[i]->get_type() and
			2 == _outgoing[i]->size())
		{
			// The first item in the list_link holds the condition,
			// and the second holds the expression.
			if (saw_flat)
				throw SyntaxException(TRACE_INFO,
				                      "CondLink is expected to wrap expressions in LIST_LINK.");
			saw_wrapped = true;
			conds.push_back(_outgoing[i]->getOutgoingSet()[0]);
			exps.push_back(_outgoing[i]->getOutgoingSet()[1]);
			continue;
		}

		// If a wrapped pair appeared before this element, then the
		// formats are mixed and this element is out of place. Checking
		// only the immediately previous element would miss the
		// flat-then-wrapped order; the two formats must be rejected
		// order-independently.
		if (saw_wrapped)
			throw SyntaxException(TRACE_INFO,
			                      "CondLink is expected to wrap expressions in LIST_LINK.");

		saw_flat = true;

		// If the conditions and expressions are flattened in even and odd
		// positions respectively.
		if (i % 2 == 0) {
			if (i == _outgoing.size() - 1) {
				default_exp = _outgoing[i];
				return;
			}
			conds.push_back(_outgoing[i]);
		} else {
			exps.push_back(_outgoing[i]);
		}
	}

	// Hmm. Not sure what to do if no default was specified. For right
	// now, it seems like creating a FalseLink is a good idea ...!?
	if (nullptr == default_exp)
		default_exp = createLink(FALSE_LINK);
}

CondLink::CondLink(HandleSeq&& oset, Type t)
	: FunctionLink(std::move(oset), t)
{
	if (not nameserver().isA(t, COND_LINK)) {
		const std::string &tname = nameserver().getTypeName(t);
		throw SyntaxException(TRACE_INFO,
		                      "Expecting a CondLink, got %s", tname.c_str());
	}

	// Derived types have a different initialization sequence.
	if (COND_LINK != t) return;
	init();
}

ValuePtr CondLink::execute(AtomSpace *scratch, bool silent)
{
	for (unsigned i = 0; i < conds.size(); ++i)
	{
		if (conds[i]->bevaluate(scratch, silent))
		{
			if (exps[i]->is_executable())
				return exps[i]->execute(scratch, silent);

			return exps[i];
		}
	}

	if (default_exp->is_executable())
		return default_exp->execute(scratch, silent);

	return default_exp;
}

DEFINE_LINK_FACTORY(CondLink, COND_LINK)
