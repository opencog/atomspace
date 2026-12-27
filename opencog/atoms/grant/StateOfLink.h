/*
 * opencog/atoms/grant/StateOfLink.h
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

#ifndef _OPENCOG_STATE_OF_LINK_H
#define _OPENCOG_STATE_OF_LINK_H

#include <opencog/atoms/core/FunctionLink.h>

namespace opencog
{
/** \addtogroup grp_atomspace
 *  @{
 */

/// The StateOfLink returns the state associated with an alias, as
/// maintained by a StateLink.  Uniqueness applies only to closed
/// terms; the variable-containing StateLinks that exist for search
/// patterns are ignored.  That is, (StateOf room-state) returns the
/// current state of room-state, even if a State template with
/// variables is also present in the AtomSpace.
///
class StateOfLink : public FunctionLink
{
public:
	StateOfLink(HandleSeq&&, Type = STATE_OF_LINK);

	StateOfLink(const StateOfLink&) = delete;
	StateOfLink& operator=(const StateOfLink&) = delete;

	// Return the state associated with the alias.
	virtual ValuePtr execute(AtomSpace*, bool);

	static Handle factory(const Handle&);
};

LINK_PTR_DECL(StateOfLink)
#define createStateOfLink CREATE_DECL(StateOfLink)

/** @}*/
}

#endif // _OPENCOG_STATE_OF_LINK_H