/*
 * PasteLink.cc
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

#include "PasteLink.h"

using namespace opencog;

PasteLink::PasteLink(HandleSeq&& oset, Type t)
	: StringOpsLink(std::move(oset), t)
{
	if (not nameserver().isA(t, PASTE_LINK))
	{
		const std::string& tname = nameserver().getTypeName(t);
		throw InvalidParamException(TRACE_INFO,
			"Expecting a PasteLink, got %s", tname.c_str());
	}

	// (Paste X) or (Paste (Type T) X).
	const size_t nargs = _outgoing.size();
	if (_have_typespec)
	{
		if (2 != nargs)
			throw InvalidParamException(TRACE_INFO,
				"Unexpected arguments; got %s", to_string().c_str());
	}
	else
	{
		if (1 != nargs)
			throw InvalidParamException(TRACE_INFO,
				"Unexpected arguments; got %s", to_string().c_str());
	}
}

// ---------------------------------------------------------------

ValuePtr PasteLink::rewrap_h(AtomSpace* as, const Handle& base)
{
	// Only StringValue input is handled at this stage.
	throw RuntimeException(TRACE_INFO,
		"PasteLink: not implemented for atom input");
}

// ---------------------------------------------------------------

ValuePtr PasteLink::rewrap_v(AtomSpace* as, const ValuePtr& vp)
{
	if (not vp->is_type(STRING_VALUE))
		throw RuntimeException(TRACE_INFO,
			"Expecting StringValue, got %s", vp->to_string().c_str());

	// Concatenate the components of the StringValue into one string.
	StringValuePtr svp(StringValueCast(vp));
	const std::vector<std::string>& comps = svp->value();

	std::string glued;
	for (const std::string& comp : comps)
		glued += comp;

	return createStringValue(glued);
}

// ---------------------------------------------------------------

DEFINE_LINK_FACTORY(PasteLink, PASTE_LINK)

/* ===================== END OF FILE ===================== */
