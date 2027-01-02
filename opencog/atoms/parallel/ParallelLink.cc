/*
 * opencog/atoms/parallel/ParallelLink.cc
 *
 * Copyright (C) 2009, 2013, 2014, 2015, 2020 Linas Vepstas
 * SPDX-License-Identifier: AGPL-3.0-or-later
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

#include <cstdlib>
#include <mutex>
#include <thread>
#include <vector>

#include <opencog/util/platform.h>
#include <opencog/atoms/parallel/ParallelLink.h>
#include <opencog/atoms/value/VoidValue.h>
#include <opencog/atomspace/AtomSpace.h>
#include <opencog/eval/FrameStack.h>

using namespace opencog;

ParallelLink::ParallelLink(HandleSeq&& oset, Type t)
    : UnorderedLink(std::move(oset), t)
{
}

static void thread_eval(AtomSpace* as,
                        const Handle& evelnk,
                        bool silent)
{
	set_thread_name("atoms:parallel");
	if (not evelnk->is_executable()) return;

	set_frame(AtomSpaceCast(as));
	try
	{
		ValuePtr pap(evelnk->execute(as, silent));
		if (pap and pap->is_atom())
			as->add_atom(HandleCast(pap));
	}
	catch (const std::exception& ex)
	{
		logger().warn("Caught exception in thread:\n%s", ex.what());
	}
}

// --------------------------------------------------------------------
// The workers are fire-and-forget: execute() returns immediately.
// However, they must not still be running when the process is exiting:
// teardown finalizes guile and destroys static state while the workers
// are still using it, which crashes them or silently kills them before
// they do any work.  examples/query/query.scm hit this when run as a
// batch script: the exit raced with the workers.
//
// So the workers are kept in a registry, and an atexit handler
// registered at first use joins them all at process exit.  atexit runs
// in reverse registration order, so the join happens before the
// finalizers that were registered earlier (guile, libsmob, ...).
// Finished workers are not reaped during execution; a long-running
// process triggering ParallelLink repeatedly retains their resources
// until exit.
//
// A worker that never finishes will block process exit forever.
// That is deliberate: the process is waiting for its own threads.

namespace {
	std::mutex _workers_mtx;
	std::vector<std::thread> _workers;

	void join_all_workers()
	{
		std::vector<std::thread> workers;
		{
			std::lock_guard<std::mutex> lock(_workers_mtx);
			workers.swap(_workers);
		}
		for (auto& worker : workers)
			if (worker.joinable()) worker.join();
	}

	void register_exit_join()
	{
		static std::once_flag flag;
		std::call_once(flag, []() { std::atexit(join_all_workers); });
	}
}

ValuePtr ParallelLink::execute(AtomSpace* as,
                               bool silent)
{
	// Create the worker threads; return immediately.
	register_exit_join();

	for (const Handle& h : _outgoing)
	{
		std::lock_guard<std::mutex> lock(_workers_mtx);
		_workers.emplace_back(thread_eval, as, h, silent);
	}

	return createVoidValue();
}

DEFINE_LINK_FACTORY(ParallelLink, PARALLEL_LINK)
