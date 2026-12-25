/*
 * SplitLink.cc
 *
 * Copyright (C) 2015, 2022, 2024 Linas Vepstas
 *
 * Author: Linas Vepstas <linasvepstas@gmail.com>  January 2009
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

#include <opencog/atomspace/AtomSpace.h>
#include <opencog/atoms/value/LinkValue.h>
#include <opencog/atoms/value/StringValue.h>
#include <opencog/atoms/value/ValueFactory.h>

#include "SplitLink.h"

using namespace opencog;

static const std::vector<std::string> whitespace_delims =
	{" ", "\t", "\r", "\n", "\v"};

/// Unpack a delimiter atom into the list of delimiters: a Node
/// contributes its name; a List or Set of Nodes contributes one per
/// member.  Throws if `delim` is neither.
static std::vector<std::string> unpack_delims(const Handle& delim)
{
	if (delim->is_node())
		return {delim->get_name()};

	const Type t = delim->get_type();
	if (not (nameserver().isA(t, LIST_LINK) or nameserver().isA(t, SET_LINK)))
		throw InvalidParamException(TRACE_INFO,
			"SplitLink: the delimiter must be a Node, a List or Set of Nodes, got %s",
			delim->to_string().c_str());

	std::vector<std::string> delims;
	for (const Handle& dhm : delim->getOutgoingSet())
		delims.emplace_back(dhm->get_name());
	return delims;
}

SplitLink::SplitLink(HandleSeq&& oset, Type t)
	: CollectionOfLink(std::move(oset), t)
{
	if (not nameserver().isA(t, SPLIT_LINK))
	{
		const std::string& tname = nameserver().getTypeName(t);
		throw InvalidParamException(TRACE_INFO,
			"Expecting an SplitLink, got %s", tname.c_str());
	}

	// The base class's check_typespec() has inspected a leading
	// TypeNode and set _have_typespec and _out_type. Check SplitLink's
	// own argument count, and record whether a delimiter is present.
	const size_t nargs = _outgoing.size();
	if (_have_typespec)
	{
		// (Split (Type T) X) or (Split (Type T) X delim)
		if (3 == nargs) _hdelim = _outgoing[2];
	}
	else
	{
		// (Split X) or (Split X delim)
		_out_type = LINK_VALUE;
		_out_is_link = false;

		if (2 == nargs) _hdelim = _outgoing[1];
	}

	if (3 < nargs)
		throw InvalidParamException(TRACE_INFO,
			"Unexpected arguments; got %s",
			to_string().c_str());

	// If the delimiter is a non-executable Atom, unpack it now: the
	// delimiter list is fixed, so it need not be unpacked again on
	// every execution.  An executable delimiter is resolved at run time.
	if (nullptr != _hdelim and not _hdelim->is_executable())
		_delims = unpack_delims(_hdelim);
}

// ---------------------------------------------------------------

/// Resolve the delimiter argument into the list of delimiters.
/// A non-executable delimiter was unpacked in the constructor and is
/// returned by reference.  An executable delimiter is resolved now,
/// because each execution may produce a different collection: it may
/// yield a StringValue (one delimiter per component), a Node (its
/// name), or a List or Set of Nodes (one per member).  The run-time
/// result is kept in thread-local storage, so that concurrent
/// executions do not race; the caller uses it immediately.
const std::vector<std::string>& SplitLink::resolve_delims(AtomSpace* as, bool silent) const
{
	if (nullptr == _hdelim)
		return whitespace_delims;

	// Non-executable delimiters were unpacked in the constructor.
	if (not _hdelim->is_executable())
		return _delims;

	// An executable delimiter is resolved now; each execution may
	// produce a different collection, so nothing is cached.
	ValuePtr vp = _hdelim->execute(as, silent);
	if (nullptr == vp)
		throw RuntimeException(TRACE_INFO,
			"SplitLink: the delimiter produced no value");

	// Thread-local, so that concurrent executions of the same Split
	// do not race on the run-time result.
	static thread_local std::vector<std::string> runtime_delims;

	if (vp->is_type(STRING_VALUE))
		runtime_delims = StringValueCast(vp)->value();
	else if (vp->is_atom())
		runtime_delims = unpack_delims(HandleCast(vp));
	else
		throw RuntimeException(TRACE_INFO,
			"SplitLink: the delimiter must produce a StringValue, a "
			"Node, or a List or Set of Nodes, got %s",
			vp->to_string().c_str());

	return runtime_delims;
}

// ---------------------------------------------------------------

/// Split one string on any of the delimiters, returning the parts.
/// Delimiters are matched as substrings, non-overlapping, from left
/// to right; if several match at the same place, the longest wins.
/// Empty runs are not emitted.
std::vector<std::string> SplitLink::split_on(const std::string& text,
	const std::vector<std::string>& delims) const
{
	std::vector<std::string> parts;
	size_t pos = 0;
	while (pos < text.size())
	{
		// Find the earliest delimiter occurrence at or after pos.
		size_t best = std::string::npos;
		size_t best_len = 0;
		for (const std::string& delim : delims)
		{
			if (delim.empty()) continue;
			size_t at = text.find(delim, pos);
			if (std::string::npos == at) continue;
			if (std::string::npos == best or at < best or
				(at == best and best_len < delim.size()))
			{
				best = at;
				best_len = delim.size();
			}
		}

		if (std::string::npos == best)
		{
			// No more delimiters: the rest of the string is a part.
			parts.emplace_back(text.substr(pos));
			break;
		}

		// The text before the delimiter is a part, unless it is empty.
		if (pos < best)
			parts.emplace_back(text.substr(pos, best - pos));

		// Step over the delimiter; it is consumed.
		pos = best + best_len;
	}
	return parts;
}

// ---------------------------------------------------------------

ValuePtr SplitLink::rewrap_h(AtomSpace* as, const Handle& base)
{
	// We could flatten lists of Nodes, and then tokenize those,
	// but right now, I'm feeling lazy.
	if (not base->is_node())
		throw RuntimeException(TRACE_INFO, "Not implemented!");

	const std::vector<std::string>& delims = resolve_delims(as, true);

	Type ntype = base->get_type();
	HandleSeq hsq;

	for (const std::string& part : split_on(base->get_name(), delims))
		hsq.emplace_back(as->add_node(ntype, std::string(part)));

	if (_out_is_link)
		return as->add_link(_out_type, std::move(hsq));
	return valueserver().create(_out_type, std::move(hsq));
}

// ---------------------------------------------------------------

ValuePtr SplitLink::rewrap_v(AtomSpace* as, const ValuePtr& vp)
{
	if (vp->is_type(LINK_VALUE))
	{
		LinkValuePtr lvp(LinkValueCast(vp));
		const ValueSeq& lvsq(lvp->value());
		if (lvsq.size() == 1)
			return rewrap_v(as, lvsq[0]);

		ValueSeq vsq;
		for (const ValuePtr& lvo : lvsq)
			vsq.push_back(rewrap_v(as, lvo));

		return valueserver().create(_out_type, std::move(vsq));
	}

	if (not vp->is_type(STRING_VALUE))
		throw RuntimeException(TRACE_INFO,
			"Expecting StringValue, got %s", vp->to_string().c_str());

	const std::vector<std::string>& delims = resolve_delims(as, true);

	// StringValues hold vectors of strings.  Batch splitting: each
	// component of the input is split independently.
	StringValuePtr svp(StringValueCast(vp));
	const std::vector<std::string>& comps = svp->value();

	ValueSeq vsq;
	for (const std::string& comp : comps)
		vsq.push_back(createStringValue(split_on(comp, delims)));

	// A single input component is a scalar split: return the bare
	// StringValue of the parts, with no LinkValue wrapper.  Several
	// components return a LinkValue holding one StringValue per
	// component.
	if (1 == vsq.size())
		return vsq[0];

	return valueserver().create(_out_type, std::move(vsq));
}

// ---------------------------------------------------------------

DEFINE_LINK_FACTORY(SplitLink, SPLIT_LINK)

/* ===================== END OF FILE ===================== */
