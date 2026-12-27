/*
 * opencog/atoms/grant/StateOfLink.cc
 *
 * Copyright (C) 2026 Linas Vepstas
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
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

#include <opencog/atoms/grant/StateOfLink.h>
#include <opencog/atoms/grant/StateLink.h>
#include <opencog/atomspace/AtomSpace.h>

using namespace opencog;

StateOfLink::StateOfLink(HandleSeq&& oset, Type t)
	: FunctionLink(std::move(oset), t)
{
	if (not nameserver().isA(t, STATE_OF_LINK))
	{
		const std::string& tname = nameserver().getTypeName(t);
		throw InvalidParamException(TRACE_INFO,
			"Expecting an StateOfLink, got %s", tname.c_str());
	}
}

// ---------------------------------------------------------------

/// When executed, this will return the state associated with the
/// alias, which is the first argument.
ValuePtr StateOfLink::execute(AtomSpace* as, bool silent)
{
	return StateLink::get_state(_outgoing[0], as);
}

DEFINE_LINK_FACTORY(StateOfLink, STATE_OF_LINK)

/* ===================== END OF FILE ===================== */