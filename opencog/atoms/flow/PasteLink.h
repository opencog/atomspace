/*
 * opencog/atoms/flow/PasteLink.h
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

#ifndef _OPENCOG_PASTE_LINK_H
#define _OPENCOG_PASTE_LINK_H

#include <opencog/atoms/flow/StringOpsLink.h>

namespace opencog
{
/** \addtogroup grp_atomspace
 *  @{
 */

/// The PasteLink glues a collection of strings into a single string.
/// It is the inverse of SplitLink. The input is flattened fully
/// recursively into a flat list of parts: a Node contributes its name,
/// a StringValue its strings, a LinkValue is flattened recursively,
/// and a number contributes its text form. An optional delimiter, or
/// a cycling vector of delimiters, is inserted between the parts. With
/// no delimiter (the empty string), the parts are simply concatenated.
///
class PasteLink : public StringOpsLink
{
protected:
	virtual ValuePtr rewrap_h(AtomSpace*, const Handle&);
	virtual ValuePtr rewrap_v(AtomSpace*, const ValuePtr&);

	/// Flatten an atom into a flat list of string parts: a Node
	/// contributes its name; a List or a Set is flattened recursively.
	/// Any other atom throws.
	void flatten_h(const Handle&, std::vector<std::string>&) const;

	/// Flatten a value into a flat list of string parts: a StringValue
	/// contributes its strings; a LinkValue is flattened recursively,
	/// its members being atoms or values; a FloatValue or a
	/// Float32Value contributes its numbers, in text form. Any other
	/// value throws.
	void flatten_v(const ValuePtr&, std::vector<std::string>&) const;

	/// Glue the parts into a single string, inserting the delimiters
	/// between them. The delimiters are used in turn, cycling back to
	/// the first once the end is reached; there is no trailing
	/// delimiter.
	static std::string interleave(const std::vector<std::string>&,
		const std::vector<std::string>&);

public:
	PasteLink(HandleSeq&&, Type = PASTE_LINK);
	PasteLink(const PasteLink&) = delete;
	PasteLink& operator=(const PasteLink&) = delete;

	static Handle factory(const Handle&);
};

LINK_PTR_DECL(PasteLink)
#define createPasteLink CREATE_DECL(PasteLink)

/** @}*/
}

#endif // _OPENCOG_PASTE_LINK_H
