/*
 * opencog/atoms/flow/StringOpsLink.h
 *
 * Copyright (C) 2026 Linas Vepstas
 * All Rights Reserved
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

#ifndef _OPENCOG_STRING_OPS_LINK_H
#define _OPENCOG_STRING_OPS_LINK_H

#include <string>
#include <vector>
#include <opencog/atoms/flow/CollectionOfLink.h>

namespace opencog
{
/** \addtogroup grp_atomspace
 *  @{
 */

/// StringOpsLink is a base class for the string-processing links, in
/// particular SplitLink and PasteLink.  It carries the delimiter
/// handling machinery that they share: the delimiter argument, the
/// delimiters unpacked from it, and the run-time resolution of the
/// delimiter.  A subclass parses its own arguments and records the
/// delimiter in _hdelim; resolve_delims() returns the delimiters to
/// be used at execution time.
///
class StringOpsLink : public CollectionOfLink
{
protected:
	Handle _hdelim;
	// Delimiters unpacked from a non-executable _hdelim at construction.
	std::vector<std::string> _delims;
	// The default delimiters used when no delimiter argument is given.
	// Left unset here; each subclass assigns it in its constructor.
	std::vector<std::string> _default_delims;

	/// Unpack a delimiter atom into the list of delimiters: a Node
	/// contributes its name; a List or Set of Nodes contributes one
	/// per member.  Throws if `delim` is neither.
	static std::vector<std::string> unpack_delims(const Handle&);

	/// Resolve the delimiter argument into the list of delimiters.
	/// A null delimiter yields the default delimiters (_default_delims).  A
	/// non-executable delimiter was unpacked at construction and is
	/// returned by reference.  An executable delimiter is resolved
	/// now, because each execution may produce a different collection:
	/// it may yield a StringValue (one delimiter per component), a Node
	/// (its name), or a List or Set of Nodes (one per member).  The
	/// run-time result is kept in thread-local storage, so that
	/// concurrent executions do not race; the caller uses it
	/// immediately.
	const std::vector<std::string>& resolve_delims(AtomSpace*, bool silent=true) const;

public:
	StringOpsLink(HandleSeq&&, Type = STRING_OPS_LINK);
	StringOpsLink(const StringOpsLink&) = delete;
	StringOpsLink& operator=(const StringOpsLink&) = delete;

	static Handle factory(const Handle&);
};

LINK_PTR_DECL(StringOpsLink)
#define createStringOpsLink CREATE_DECL(StringOpsLink)

/** @}*/
}

#endif // _OPENCOG_STRING_OPS_LINK_H
