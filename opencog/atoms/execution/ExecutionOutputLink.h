/*
 * opencog/atoms/execution/ExecutionOutputLink.h
 *
 * Copyright (C) 2013,2015 Linas Vepstas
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

#ifndef _OPENCOG_EXECUTION_OUTPUT_LINK_H
#define _OPENCOG_EXECUTION_OUTPUT_LINK_H

#include <stdlib.h>
#include <opencog/atomspace/AtomSpace.h>
#include <opencog/atoms/core/FunctionLink.h>

namespace opencog
{
/** \addtogroup grp_atomspace
 *  @{
 */

class ExecutionOutputLink : public FunctionLink
{
private:
	ValuePtr execute_once(AtomSpace* as, AtomSpace* scratch, bool silent=false);
	void cache_reduction(void);

	// The beta-reduced form of the schema, cached at construction for
	// LAMBDA schemas; UNDEFINED otherwise. Write-once, hence thread-safe
	// to read, and not part of the content hash.
	Handle _reduced_expr;

protected:
	void check_schema(const Handle& schema) const;

public:
	ExecutionOutputLink(HandleSeq&&, Type=EXECUTION_OUTPUT_LINK);
	ExecutionOutputLink(const Handle& schema, const Handle& args);
	ExecutionOutputLink(const ExecutionOutputLink&) = delete;
	ExecutionOutputLink& operator=(const ExecutionOutputLink&) = delete;

	virtual bool is_executable() const { return true; }
	virtual ValuePtr execute(AtomSpace* as, bool silent=false);
	virtual bool bevaluate(AtomSpace* as, bool silent=false);

	Handle get_schema(void) const { return getOutgoingAtom(0); }
	Handle get_args(void) const { return getOutgoingAtom(1); }

	static Handle factory(const Handle&);
};

LINK_PTR_DECL(ExecutionOutputLink)
#define createExecutionOutputLink CREATE_DECL(ExecutionOutputLink)

/** @}*/
}

#endif // _OPENCOG_EXECUTION_OUTPUT_LINK_H
