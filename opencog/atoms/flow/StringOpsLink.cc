/*
 * StringOpsLink.cc
 *
 * Copyright (C) 2026 Linas Vepstas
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
 */

#include <opencog/atomspace/AtomSpace.h>
#include <opencog/atoms/value/StringValue.h>

#include "StringOpsLink.h"

using namespace opencog;

static const std::vector<std::string> whitespace_delims =
	{" ", "\t", "\r", "\n", "\v"};

/// Unpack a delimiter atom into the list of delimiters: a Node
/// contributes its name; a List or Set of Nodes contributes one per
/// member.  Throws if `delim` is neither.
std::vector<std::string> StringOpsLink::unpack_delims(const Handle& delim)
{
	if (delim->is_node())
		return {delim->get_name()};

	if (not (delim->is_type(LIST_LINK) or delim->is_type(SET_LINK)))
		throw InvalidParamException(TRACE_INFO,
			"the delimiter must be a Node, a List or Set of Nodes, got %s",
			delim->to_string().c_str());

	std::vector<std::string> delims;
	for (const Handle& dhm : delim->getOutgoingSet())
		delims.emplace_back(dhm->get_name());
	return delims;
}

// ==============================================================

StringOpsLink::StringOpsLink(HandleSeq&& oset, Type t)
	: CollectionOfLink(std::move(oset), t)
{
	if (not nameserver().isA(t, STRING_OPS_LINK))
	{
		const std::string& tname = nameserver().getTypeName(t);
		throw InvalidParamException(TRACE_INFO,
			"Expecting a StringOpsLink, got %s", tname.c_str());
	}
}

// ==============================================================

const std::vector<std::string>& StringOpsLink::resolve_delims(AtomSpace* as, bool silent) const
{
	if (nullptr == _hdelim)
		return whitespace_delims;

	// Non-executable delimiters were unpacked at construction.
	if (not _hdelim->is_executable())
		return _delims;

	// An executable delimiter is resolved now; each execution may
	// produce a different collection, so nothing is cached.
	ValuePtr vp = _hdelim->execute(as, silent);
	if (nullptr == vp)
		throw RuntimeException(TRACE_INFO,
			"the delimiter produced no value");

	// Thread-local, so that concurrent executions do not race on the
	// run-time result.
	static thread_local std::vector<std::string> runtime_delims;

	if (vp->is_type(STRING_VALUE))
		runtime_delims = StringValueCast(vp)->value();
	else if (vp->is_atom())
		runtime_delims = unpack_delims(HandleCast(vp));
	else
		throw RuntimeException(TRACE_INFO,
			"the delimiter must produce a StringValue, a Node, or a "
			"List or Set of Nodes, got %s",
			vp->to_string().c_str());

	return runtime_delims;
}

// ==============================================================

DEFINE_LINK_FACTORY(StringOpsLink, STRING_OPS_LINK)

/* ===================== END OF FILE ===================== */
