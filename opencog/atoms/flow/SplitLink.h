/*
 * opencog/atoms/flow/SplitLink.h
 *
 * Copyright (C) 2015, 2022, 2024 Linas Vepstas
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
 * along with this program; if not, write to:
 * Free Software Foundation, Inc.,
 * 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.
 */

#ifndef _OPENCOG_SPLIT_LINK_H
#define _OPENCOG_SPLIT_LINK_H

#include <string>
#include <vector>
#include <opencog/atoms/flow/CollectionOfLink.h>

namespace opencog
{
/** \addtogroup grp_atomspace
 *  @{
 */

/// The SplitLink splits StringValues (or Node names) according
/// to whitespace. A StringValue holding several strings is split
/// "in batch": each component is split independently, and the parts
/// are returned as a LinkValue holding one StringValue per component.
/// A single-component StringValue is a scalar split: the parts are
/// returned as a bare StringValue, with no LinkValue wrapper.
///
class SplitLink : public CollectionOfLink
{
protected:
	Handle _hdelim;
	// Delimiters unpacked from a non-executable _hdelim at construction.
	std::vector<std::string> _delims;

	virtual ValuePtr rewrap_h(AtomSpace*, const Handle&);
	virtual ValuePtr rewrap_v(AtomSpace*, const ValuePtr&);

	/// Split one string on any of the delimiters, returning the parts.
	std::vector<std::string> split_on(const std::string&,
		const std::vector<std::string>&) const;

	/// Resolve the delimiter argument into the list of delimiters.
	const std::vector<std::string>& resolve_delims(AtomSpace*, bool=true) const;

public:
	SplitLink(HandleSeq&&, Type = SPLIT_LINK);
	SplitLink(const SplitLink&) = delete;
	SplitLink& operator=(const SplitLink&) = delete;

	static Handle factory(const Handle&);
};

LINK_PTR_DECL(SplitLink)
#define createSplitLink CREATE_DECL(SplitLink)

/** @}*/
}

#endif // _OPENCOG_SPLIT_LINK_H
