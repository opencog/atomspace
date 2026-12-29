/*
 * opencog/atoms/constrain/StrEqualLink.cc
 *
 * Copyright (C) 2026 Linas Vepstas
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
 */

#include <opencog/atoms/atom_types/atom_types.h>
#include <opencog/atoms/base/ClassServer.h>
#include <opencog/atoms/value/StringValue.h>
#include <opencog/atomspace/AtomSpace.h>
#include "StrEqualLink.h"

using namespace opencog;

StrEqualLink::StrEqualLink(HandleSeq&& oset, Type t)
    : EqualLink(std::move(oset), t)
{
	if (not nameserver().isA(t, STR_EQUAL_LINK))
		throw InvalidParamException(TRACE_INFO, "Expecting a StrEqualLink");
}

/* ================================================================= */

/// Compare string contents of Values; ignore differing types.
bool StrEqualLink::equal(const ValuePtr& a, const ValuePtr& b)
{
	if (a->is_node())
	{
		const std::string& na = HandleCast(a)->get_name();
		if (b->is_node())
			return na == HandleCast(b)->get_name();
		if (b->is_type(STRING_VALUE))
		{
			const std::vector<std::string>& vb = StringValueCast(b)->value();
			return 1 == vb.size() and na == vb[0];
		}
		return false;
	}

	if (b->is_node())
	{
		if (a->is_type(STRING_VALUE))
		{
			const std::vector<std::string>& va = StringValueCast(a)->value();
			return 1 == va.size() and HandleCast(b)->get_name() == va[0];
		}
		return false;
	}

	// Both must be StringValues; compare them as vectors.
	if (not (a->is_type(STRING_VALUE) and b->is_type(STRING_VALUE)))
		return false;

	return StringValueCast(a)->value() == StringValueCast(b)->value();
}

DEFINE_LINK_FACTORY(StrEqualLink, STR_EQUAL_LINK);

/* ===================== END OF FILE ===================== */