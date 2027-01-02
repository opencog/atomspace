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

#include <chrono>
#include <cstdlib>
#include <future>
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
// Finished workers are reaped on each execute(), so the registry
// does not grow without bound in long-running processes.
//
// A worker that never finishes will block process exit forever.
// That is deliberate: the process is waiting for its own threads.

namespace {
	std::mutex _reg_mtx;
	std::vector<std::future<void>> _reg;

	void join_all_workers()
	{
		std::vector<std::future<void>> workers;
		{
			std::lock_guard<std::mutex> lock(_reg_mtx);
			workers.swap(_reg);
		}
		for (auto& worker : workers)
		{
			// thread_eval catches exceptions internally, but a future
			// rethrows whatever escaped, and throwing from an atexit
			// handler would terminate the process.
			try
			{
				worker.wait();
			}
			catch (const std::exception& ex)
			{
				logger().warn("Caught exception in parallel worker:\n%s",
					ex.what());
			}
			catch (...)
			{
				logger().warn("Caught unknown exception in parallel worker");
			}
		}
	}

	void register_exit_join()
	{
		static std::once_flag flag;
		std::call_once(flag, []() { std::atexit(join_all_workers); });
	}

	void reap_finished()
	{
		std::lock_guard<std::mutex> lock(_reg_mtx);
		std::vector<std::future<void>> unfinished;
		unfinished.reserve(_reg.size());
		for (auto& worker : _reg)
		{
			if (worker.wait_for(std::chrono::seconds(0))
				!= std::future_status::ready)
				unfinished.push_back(std::move(worker));
		}
		_reg.swap(unfinished);
	}
}

ValuePtr ParallelLink::execute(AtomSpace* as,
                               bool silent)
{
	// Create the worker threads; return immediately.
	register_exit_join();
	reap_finished();

	for (const Handle& h : _outgoing)
	{
		std::future<void> worker =
			std::async(std::launch::async, thread_eval, as, h, silent);
		std::lock_guard<std::mutex> lock(_reg_mtx);
		_reg.push_back(std::move(worker));
	}

	return createVoidValue();
}

DEFINE_LINK_FACTORY(ParallelLink, PARALLEL_LINK)
