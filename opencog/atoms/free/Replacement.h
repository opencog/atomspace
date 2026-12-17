/*
 * opencog/atoms/free/Replacement.h
 *
 * Copyright (C) 2015 Linas Vepstas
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

#ifndef _OPENCOG_REPLACEMENT_H
#define _OPENCOG_REPLACEMENT_H

#include <map>

#include <opencog/atoms/base/Handle.h>
#include <opencog/atoms/base/Atom.h>

namespace opencog
{
class Context;
/** \addtogroup grp_atomspace
 *  @{
 */

/// Given a tree, replace one Atom by another in that tree, respecting
/// quotation (QuoteLink) and scoping (ScopeLink). The newly-created
/// tree is NOT inserted into any AtomSpace. No type-checking is
/// performed; other than quotation and scoping, if a given Atom appears
/// in the original tree, it will be replaced.
///
/// See also `Variables::substitute()` which performs a replacement,
/// but performs type-checking before doing so. (It just calls this
/// class to do the actual work, if type-checks pass.)
///
/// If the `do_exec` flag is set, and the grounding Atom is executable,
/// while the wrapping Link is not, then the groudning Atom is executed,
/// with the resulting Atom used for the substitution. This allows
/// streams to be terminated in ordinary non-executable Links.
///
struct Replacement
{
	typedef std::map<Handle, unsigned int> IndexMap;

	/// Walk the tree given in the first argument, and replace
	/// any atoms that occur in the map by their mapped value.
	/// It has the name "nocheck" because no type-checking is
	/// performed before replacement.
	///
	/// The map may be any associative container of Handle->Handle
	/// (ordered std::map, unordered std::unordered_map, GroundingMap,
	/// ...); the substitution only iterates it, so ordering does not
	/// matter.
	template<typename MapT>
	static Handle replace_nocheck(const Handle& term, const MapT& vm,
	                              bool do_exec = false)
	{
		HandleSeq to_insert;
		IndexMap insert_index;
		size_t idx = 0;
		for (const auto& pr : vm)
		{
			to_insert.push_back(pr.second);
			insert_index.insert({pr.first, idx});
			idx++;
		}
		return substitute_indexed(term, to_insert, insert_index, do_exec);
	}

protected:
	static Handle substitute_scoped(Handle, const HandleSeq&,
	                                const IndexMap&,
	                                bool do_exec,
	                                const Context&);

	// The Context type is incomplete in this header, so the
	// substitution call that needs a Context is done out-of-line,
	// in the .cc file.
	static Handle substitute_indexed(Handle, const HandleSeq&,
	                                 const IndexMap&, bool do_exec);

	static bool must_alpha_convert(const Handle& scope, const HandleSeq& args);
};

/** @}*/
}

#endif // _OPENCOG_REPLACEMENT_H
