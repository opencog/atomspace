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
/// It is the inverse of SplitLink. A StringValue holding several
/// strings is joined into one string; an optional delimiter, or a
/// cycling vector of delimiters, is inserted between the parts. With
/// no delimiter (the empty string), the parts are simply concatenated.
///
class PasteLink : public StringOpsLink
{
protected:
	virtual ValuePtr rewrap_h(AtomSpace*, const Handle&);
	virtual ValuePtr rewrap_v(AtomSpace*, const ValuePtr&);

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
