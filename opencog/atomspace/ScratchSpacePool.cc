/*
 * opencog/atomspace/ScratchSpacePool.cc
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

#include "ScratchSpacePool.h"

#include <map>

using namespace opencog;

AtomSpacePtr ScratchSpacePool::get(const AtomSpacePtr& parent)
{
	// The issued map is thread-local: each thread has its own set of
	// scratch spaces, keyed on the parent they overlay. The map holds
	// the parents alive, exactly as EvaluatorPool does.
	static thread_local std::map<AtomSpacePtr, AtomSpacePtr> issued;

	// The scratch_dtor runs when this thread is destroyed; it releases
	// the spaces held by this thread. AtomSpace has no GC
	// entanglement (unlike SchemeEval), so destruction at thread exit
	// is safe, and the spaces are simply destroyed, not recycled.
	// The dtor is declared after `issued`, so it runs before `issued`
	// is destroyed.
	class scratch_dtor
	{
	public:
		~scratch_dtor() { issued.clear(); }
	};
	static thread_local scratch_dtor killer;

	auto it = issued.find(parent);
	AtomSpacePtr scratch;
	if (it != issued.end())
		scratch = it->second;
	else
	{
		// First use on this thread for this parent: create the transient
		// scratch space. Transient means copy-on-write over the parent, and
		// the type index is flagged as scratch (its clear() skips the BFL
		// lock barrier).
		scratch = createAtomSpace(parent.get(), true);
		issued[parent] = scratch;
	}

	// Guaranteed-empty handout: clear out anything a previous use left
	// behind, so the caller always receives a clean space. Callers do
	// not need to clear before use. A caller that adds atoms which must
	// not be visible to a later graph walk within the same execution is
	// still responsible for clearing after its use (see
	// JoinLink::principals); otherwise the next get() clears it anyway.
	scratch->clear();
	return scratch;
}

AtomSpacePtr ScratchSpacePool::get(AtomSpace* parent)
{
	// Null-safe: a null parent yields a parentless scratch space, as
	// createAtomSpace(nullptr, true) does. A non-null parent is wrapped
	// for the issued-map key, which requires it to be managed by a
	// shared_ptr, exactly as EvaluatorPool assumes.
	AtomSpacePtr p;
	if (nullptr != parent) p = AtomSpaceCast(parent);
	return get(p);
}

/* ===================== END OF FILE ===================== */
