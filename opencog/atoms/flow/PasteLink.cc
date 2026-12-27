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

	// The base class's check_typespec() has inspected a leading
	// TypeNode and set _have_typespec and _out_type. Check PasteLink's
	// own argument count, and record whether a delimiter is present.
	const size_t nargs = _outgoing.size();
	if (_have_typespec)
	{
		// (Paste (Type T) X) or (Paste (Type T) X delim)
		if (3 == nargs) _hdelim = _outgoing[2];
		else if (2 != nargs)
			throw InvalidParamException(TRACE_INFO,
				"Unexpected arguments; got %s", to_string().c_str());
	}
	else
	{
		// (Paste X) or (Paste X delim)
		if (2 == nargs) _hdelim = _outgoing[1];
		else if (1 != nargs)
			throw InvalidParamException(TRACE_INFO,
				"Unexpected arguments; got %s", to_string().c_str());
	}

	// PasteLink's default delimiter is the empty string, so that
	// pasting with no delimiter simply concatenates the parts.
	_default_delims = {""};

	// If the delimiter is a non-executable Atom, unpack it now: the
	// delimiter list is fixed, so it need not be unpacked again on
	// every execution.  An executable delimiter is resolved at run time.
	if (nullptr != _hdelim and not _hdelim->is_executable())
		_delims = unpack_delims(_hdelim);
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

	// Interleave the components of the StringValue with the delimiters.
	// The delimiters are used in turn, cycling back to the first once
	// the end is reached; there is no trailing delimiter.
	const std::vector<std::string>& delims = resolve_delims(as, true);
	StringValuePtr svp(StringValueCast(vp));
	const std::vector<std::string>& comps = svp->value();

	std::string glued;
	const size_t ndelims = delims.size();
	for (size_t i = 0; i < comps.size(); i++)
	{
		if (0 < i and 0 < ndelims)
			glued += delims[(i - 1) % ndelims];
		glued += comps[i];
	}

	return createStringValue(glued);
}

// ---------------------------------------------------------------

DEFINE_LINK_FACTORY(PasteLink, PASTE_LINK)

/* ===================== END OF FILE ===================== */
