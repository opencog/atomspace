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
#include <opencog/atoms/value/Float32Value.h>
#include <opencog/atoms/value/FloatValue.h>
#include <opencog/atoms/value/LinkValue.h>
#include <opencog/atoms/value/StringValue.h>

#include <cstdio>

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
	// Flatten the atom into its string parts, and glue them together.
	std::vector<std::string> parts;
	flatten_h(base, parts);

	const std::vector<std::string>& delims = resolve_delims(as, true);
	return createStringValue(interleave(parts, delims));
}

// ---------------------------------------------------------------

ValuePtr PasteLink::rewrap_v(AtomSpace* as, const ValuePtr& vp)
{
	// Flatten the value into its string parts, and glue them together.
	std::vector<std::string> parts;
	flatten_v(vp, parts);

	const std::vector<std::string>& delims = resolve_delims(as, true);
	return createStringValue(interleave(parts, delims));
}

// ---------------------------------------------------------------

void PasteLink::flatten_h(const Handle& h, std::vector<std::string>& parts) const
{
	if (h->is_node())
	{
		parts.emplace_back(h->get_name());
		return;
	}

	if (h->is_type(LIST_LINK) or h->is_type(SET_LINK))
	{
		for (const Handle& hm : h->getOutgoingSet())
			flatten_h(hm, parts);
		return;
	}

	throw RuntimeException(TRACE_INFO,
		"PasteLink: cannot paste %s", h->to_string().c_str());
}

// ---------------------------------------------------------------

void PasteLink::flatten_v(const ValuePtr& vp, std::vector<std::string>& parts) const
{
	// Atoms occur inside LinkValues as well; flatten them as atoms.
	if (vp->is_atom())
	{
		flatten_h(HandleCast(vp), parts);
		return;
	}

	if (vp->is_type(STRING_VALUE))
	{
		StringValuePtr svp(StringValueCast(vp));
		for (const std::string& s : svp->value())
			parts.emplace_back(s);
		return;
	}

	if (vp->is_type(LINK_VALUE))
	{
		LinkValuePtr lvp(LinkValueCast(vp));
		for (const ValuePtr& ev : lvp->value())
			flatten_v(ev, parts);
		return;
	}

	if (vp->is_type(FLOAT_VALUE))
	{
		FloatValuePtr fvp(FloatValueCast(vp));
		for (double d : fvp->value())
		{
			char buf[40];
			snprintf(buf, 40, "%.16g", d);
			parts.emplace_back(buf);
		}
		return;
	}

	if (vp->is_type(FLOAT32_VALUE))
	{
		Float32ValuePtr f32vp(Float32ValueCast(vp));
		for (float f : f32vp->value())
		{
			char buf[40];
			// 32-bit floats have about 7.2 decimal digits of precision.
			snprintf(buf, 40, "%.8g", f);
			parts.emplace_back(buf);
		}
		return;
	}

	throw RuntimeException(TRACE_INFO,
		"PasteLink: cannot paste a value of type %s",
		nameserver().getTypeName(vp->get_type()).c_str());
}

// ---------------------------------------------------------------

std::string PasteLink::interleave(const std::vector<std::string>& parts,
	const std::vector<std::string>& delims)
{
	// The delimiters are used in turn, cycling back to the first once
	// the end is reached; there is no trailing delimiter.
	std::string glued;
	const size_t ndelims = delims.size();
	for (size_t i = 0; i < parts.size(); i++)
	{
		if (0 < i and 0 < ndelims)
			glued += delims[(i - 1) % ndelims];
		glued += parts[i];
	}
	return glued;
}

// ---------------------------------------------------------------

DEFINE_LINK_FACTORY(PasteLink, PASTE_LINK)

/* ===================== END OF FILE ===================== */
