/*
 * opencog/atomspace/ScratchSpacePool.h
 *
 * Copyright (C) 2026 Linas Vepstas <linas@linas.org>
 * All Rights Reserved.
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
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

#ifndef _OPENCOG_SCRATCH_SPACE_POOL_H
#define _OPENCOG_SCRATCH_SPACE_POOL_H

#include <opencog/atomspace/AtomSpace.h>

namespace opencog
{
/** \addtogroup grp_atomspace
 *  @{
 */

/**
 * A pool of per-thread, per-parent hot scratch AtomSpaces.
 *
 * Scratch spaces -- transient AtomSpaces used to hold temporary
 * results during evaluation and inference -- are expensive to create:
 * every AtomSpace carries a full type-index pool. Creating one per
 * call (as ExecutionOutputLink::execute() used to do) makes that
 * creation cost dominate short-lived spaces. This pool caches the
 * scratch space per (thread, parent): each thread gets its own space
 * overlaying the given parent, created on first use and reused
 * thereafter.
 *
 * The structure follows EvaluatorPool (opencog/eval/EvaluatorPool.h):
 * a thread-local issued-map keyed on the parent, plus a thread-local
 * destructor that cleans up when the thread exits. The class itself
 * cannot be reused as-is: the evaluator pool constructs its items
 * with the default ctor and rebinds them via set_atomspace(), neither
 * of which exists for AtomSpace (the parent is baked in at
 * construction), and its cross-parent recycle stack would hand a
 * space to a caller whose parent does not match.
 *
 * Unlike the evaluator pool, there is no "don't dtor" workaround:
 * SchemeEval cannot be destroyed at thread exit because the TLS
 * destructors have already run and passed through the GC, but
 * AtomSpace has no such entanglement, so the cached spaces are simply
 * destroyed when the thread exits.
 *
 * The returned space is transient: copy-on-write over the parent, and
 * flagged as scratch in its type index. get() clears the space before
 * returning it, so the caller always receives a guaranteed-empty space
 * and need not clear it before use. A caller that adds atoms which must
 * not be visible to a later graph walk within the same execution is
 * still responsible for clearing after its use (see
 * JoinLink::principals); otherwise the next get() clears it anyway.
 */
class ScratchSpacePool
{
public:
	/// Return this thread's scratch AtomSpace overlaying `parent`,
	/// creating it on first use. The space is cached for the lifetime
	/// of the thread, per parent. The returned space is guaranteed
	/// empty: get() clears it before returning it. Not thread-safe
	/// across threads: each thread gets its own space; do not share the
	/// returned pointer across threads.
	static AtomSpacePtr get(const AtomSpacePtr& parent);

	/// Raw-pointer form of get(). A null `parent` yields a parentless
	/// scratch space, matching what createAtomSpace(nullptr, true)
	/// does. A non-null `parent` must be shared_ptr-managed, exactly
	/// as EvaluatorPool assumes.
	static AtomSpacePtr get(AtomSpace* parent);
};

/** @}*/
} // namespace opencog

#endif // _OPENCOG_SCRATCH_SPACE_POOL_H