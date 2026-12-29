/*
 * opencog/atoms/constrain/StrEqualLink.h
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

#ifndef _OPENCOG_STR_EQUAL_LINK_H
#define _OPENCOG_STR_EQUAL_LINK_H

#include <opencog/atoms/constrain/EqualLink.h>

namespace opencog
{
/** \addtogroup grp_atomspace
 *  @{
 */

/**
 * The StrEqualLink implements string equality.  It resembles the
 * EqualLink: the contents are equal if, after execution, they all
 * evaluate to the same Atom or Value.  The difference is that, if
 * either argument evaluates to a Node or to a StringValue, then the
 * node names or the string values are compared as strings, ignoring
 * the atom type.  Thus, (StrEqual (Item "aa") (Concept "aa")) is true,
 * whereas (StrEqual (Item "aa") (Concept "bb")) is false.  Node names
 * are scalars, so a Node only matches a StringValue that holds a
 * single string; two StringValues are compared as vectors of strings,
 * and must have the same length.
 */
class StrEqualLink : public EqualLink
{
protected:
	virtual bool equal(const ValuePtr&, const ValuePtr&);
public:
	StrEqualLink(HandleSeq&&, Type=STR_EQUAL_LINK);
	StrEqualLink(const StrEqualLink&) = delete;
	StrEqualLink& operator=(const StrEqualLink&) = delete;

	static Handle factory(const Handle&);
};

LINK_PTR_DECL(StrEqualLink)
#define createStrEqualLink CREATE_DECL(StrEqualLink)

/** @}*/
}

#endif // _OPENCOG_STR_EQUAL_LINK_H