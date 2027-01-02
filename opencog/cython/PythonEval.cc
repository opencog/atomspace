/*
 * @file opencog/cython/PythonEval.cc
 * @author Zhenhua Cai <czhedu@gmail.com>
 *         Ramin Barati <rekino@gmail.com>
 *         Keyvan Mir Mohammad Sadeghi <keyvan@opencog.org>
 *         Curtis Faith <curtis.m.faith@gmail.com>
 *         Alexey Potapov <alexey@singularitynet.io>
 * @date 2011-09-20
 *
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

#include <opencog/util/exceptions.h>
#include <opencog/util/Logger.h>
#include <opencog/util/misc.h>
#include <opencog/util/oc_assert.h>

#include <opencog/atoms/base/Atom.h>
#include <opencog/atoms/value/BoolValue.h>
#include <opencog/atomspace/AtomSpace.h>
#include <opencog/eval/FrameStack.h>
#include <opencog/eval/EvaluatorPool.h>
#include "PythonEval.h"
#include "PyGILGuard.h"
#include <signal.h>  // for SIG_DFL

#include <algorithm> // for std::count
#include <chrono>    // for std::chrono_literals
#include <utility>   // for std::forward

// A simple callback wrapper to do RAII when coing out of scope,
// capable of handling exceptions. Boost provides this (in the form of
// BOOST_SCOPE_EXIT macros), but we want to avoid the overkill of boost.
// Some future C++ will provide this, but gcc does not, as of mid-2025.
// Anyway, this is so simple, it seems best to avoid the dependencies.
// Just do it ourselves.
template <typename Callback>
class scope_exit
{
	private:
		Callback _callback;
	public:
		explicit scope_exit(Callback&& callback)
			: _callback(std::forward<Callback>(callback)) {}

		~scope_exit() { _callback(); }
};

using namespace opencog;
using namespace std::chrono_literals;

// RAII guard to save and restore the current AtomSpace.
struct ASGuard
{
	AtomSpacePtr _saved;
	ASGuard(AtomSpace* as)
		: _saved(get_frame())
	{ set_frame(AtomSpaceCast(as)); }
	ASGuard(const AtomSpacePtr& asp)
		: _saved(get_frame())
	{ set_frame(asp); }
	~ASGuard() { set_frame(_saved); }
	ASGuard(const ASGuard&) = delete;
	ASGuard& operator=(const ASGuard&) = delete;
};

/*
 * NOTE: The Python C API reference counting is very tricky and the
 * API inconsistently handles PyObject* object ownership.
 * DO NOT change the reference count calls below using Py_INCREF
 * and the corresponding Py_DECREF until you completely understand
 * the Python API concepts of "borrowed" and "stolen" references.
 * Make absolutely NO assumptions about the type of reference the API
 * will return. Instead, verify if it returns a "new" or "borrowed"
 * reference. When you pass PyObject* objects to the API, don't assume
 * you still need to decrement the reference count until you verify
 * that the exact API call you are making does not "steal" the
 * reference: SEE:
 *   https://docs.python.org/2/c-api/intro.html?highlight=steals#reference-count-details
 * Remember to look to verify the behavior of each and every Py_ API call.
 */

PythonEval::PythonEval(void) :
	_atomspace(nullptr)
{
	_eval_done = true;
	_paren_count = 0;
	global_python_initialize();
	initialize_python_objects_and_imports();
}

PythonEval::~PythonEval()
{
    GILGuard gil;
    Py_DECREF(_pyRootModule);
}

void PythonEval::set_atomspace(const AtomSpacePtr& asp)
{
	_atomspace = asp;
}

AtomSpacePtr PythonEval::get_atomspace(void)
{
	return _atomspace;
}

PythonEval* PythonEval::get_python_evaluator(const AtomSpacePtr& asp)
{
	return EvaluatorPool<PythonEval>::get_evaluator(asp);
}

PythonEval* PythonEval::get_python_evaluator(AtomSpace* as)
{
	return EvaluatorPool<PythonEval>::get_evaluator(as);
}

// ===========================================================
// Calling functions and applying functions to arguments
// Most of these are part of the public API.

/**
 * Get the user defined function.
 * On error throws an exception.
 */
PyObject* PythonEval::do_call_user_function(const std::string& moduleFunction,
                                            PyObject* pyArguments)
{
    // Get a reference to the user function.
    PyObject* pyUserFunc = get_function(moduleFunction);

    // Make sure the function is callable.
    if (!PyCallable_Check(pyUserFunc))
    {
        Py_DECREF(pyUserFunc);
        throw RuntimeException(TRACE_INFO,
            "Python function '%s' not callable!", moduleFunction.c_str());
    }

    // Execute the user function and store its return value.
    PyObject* pyReturnValue = PyObject_CallObject(pyUserFunc, pyArguments);

    Py_DECREF(pyUserFunc);
    Py_DECREF(pyArguments);

    // Check for errors and throw with proper exception type preserved
    if (PyErr_Occurred())
    {
        if (pyReturnValue) Py_DECREF(pyReturnValue);
        throw_python_exception(moduleFunction);
    }

    return pyReturnValue;
}


/**
 * Apply the user function to the arguments passed in varargs and
 * return the extracted Value.
 */
ValuePtr PythonEval::apply_v(AtomSpace* as,
                             const std::string& func,
                             Handle args)
{
    // Get the actual argument count, passed in the ListLink.
    if (args->get_type() != LIST_LINK)
        throw RuntimeException(TRACE_INFO,
            "Expecting arguments to be a ListLink!");

    ASGuard asg(as);
    GILGuard gil;

    // Get the python value object returned by this user function.
    ValuePtr vptr = call_user_function(func, args->getOutgoingSet());

    // Check if we got a valid ValuePtr
    if (not vptr)
    {
        throw RuntimeException(TRACE_INFO,
            "Python function '%s' did not return Atomese!",
            func.c_str());
    }

    return vptr;
}

// ===================================================================
// Private Execution helper functions

/**
 * Execute the python string at the __main__ module context.
 *
 * This replaces a call to PyRun_SimpleString which clears errors so
 * that a subsequent call to Py_Error() returns false. This version
 * does everything that PyRun_SimpleString does except it does not
 * call PyErr_Print() and PyErr_Clear().
 */
std::string PythonEval::execute_string(const char* command)
{
    // Try the block as a single expression first, so that expression
    // statements such as 2+2 echo their value, the way a Python REPL
    // does.  If the block is not a single expression - an assignment,
    // a compound statement, ... - compiling it in expression mode
    // fails with a SyntaxError, and the block is run as code instead.
    // Py_single_input is not used: it spews errors on blank lines.
    // Runtime errors (1/0, NameError, ...) are deliberately not
    // caught here: falling back would re-run the expression and
    // repeat its side effects.
    PyObject* pyRootDictionary = PyModule_GetDict(_pyRootModule);
    PyObject* pyResult = PyRun_StringFlags(command,
            Py_eval_input, pyRootDictionary, pyRootDictionary,
            nullptr);
    if (nullptr == pyResult and PyErr_ExceptionMatches(PyExc_SyntaxError))
    {
        PyErr_Clear();
        pyResult = PyRun_StringFlags(command,
                Py_file_input, pyRootDictionary, pyRootDictionary,
                nullptr);
    }

    // Check for error before collecting the result.
    check_for_error();

    std::string retval;
    if (pyResult)
    {
        PyObject* obrep = PyObject_Repr(pyResult);
        PyObject* pyStr = nullptr;
        if (not PyBytes_Check(obrep))
        {
            pyStr = PyUnicode_AsEncodedString(obrep, "UTF-8", "strict");
            Py_DECREF(obrep);
            obrep = pyStr;
        }
        retval = PyBytes_AS_STRING(obrep);
        Py_DECREF(obrep);
        Py_DECREF(pyResult);
    }

    // Flush Python's sys.stdout internal buffer.
    PyObject *f = PySys_GetObject("stdout");
    if (f) {
        // fsync() only flushes file system buffers; not Python's
        // internal buffer. So this naive fsync doesn't work.
        // fsync(PyObject_AsFileDescriptor(f));
        PyObject* flush_result = PyObject_CallMethod(f, "flush", NULL);
        if (flush_result) Py_DECREF(flush_result);
        PyErr_Clear();  // Clear any errors from flush
    }

    return retval;
}


/// Exactly the same as execute_string, but the GIL lock is taken.
std::string PythonEval::execute_script(const std::string& script)
{
    OC_ASSERT(nullptr != _atomspace, "PythonEval AtomSpace not set!");
    ASGuard asg(_atomspace);

    GILGuard gil;
    check_for_error();
    std::string rc = execute_string(script.c_str());
    check_for_error();
    return rc;
}

/// Run the script, capturing what python prints to stdout, and return
/// the result. The capture redirects sys.stdout to a StringIO, so that
/// only python's own output is collected. (An earlier version dup2'd a
/// pipe onto fd 1 process-wide; that also captured unrelated stdio --
/// log lines, startup banners from other threads -- and delivered them
/// to the session.)
///
/// The GIL is held across the whole redirect/run/restore, so concurrent
/// python evaluations serialize and cannot race on sys.stdout.
std::string PythonEval::exec_wrap_stdout(const std::string& expr)
{
    GILGuard gil;

    // Redirect sys.stdout to a StringIO for the duration of the script.
    // fd 1 is left alone, so unrelated process stdio is not captured.
    // If the redirect cannot be set up, the script simply runs without
    // capture.
    PyObject* sysmod = PyImport_ImportModule("sys");
    PyObject* old_stdout = nullptr;
    PyObject* stringio = nullptr;
    if (nullptr != sysmod)
    {
        old_stdout = PyObject_GetAttrString(sysmod, "stdout");
        PyObject* iomod = PyImport_ImportModule("io");
        if (nullptr != iomod)
        {
            PyObject* cls = PyObject_GetAttrString(iomod, "StringIO");
            if (nullptr != cls)
            {
                stringio = PyObject_CallFunction(cls, nullptr);
                Py_DECREF(cls);
            }
            else PyErr_Clear();
            Py_DECREF(iomod);
        }
        else PyErr_Clear();

        if (nullptr != stringio)
            PyObject_SetAttrString(sysmod, "stdout", stringio);
    }
    else PyErr_Clear();

    // Collect the captured output and restore sys.stdout. This runs
    // even if the script throws.
    scope_exit restore([&](void)
    {
        if (nullptr != stringio)
        {
            PyObject* val = PyObject_CallMethod(stringio, "getvalue", nullptr);
            if (nullptr != val)
            {
                const char* utf8 = PyUnicode_AsUTF8(val);
                if (nullptr != utf8) _capture_stdout.append(utf8);
                Py_DECREF(val);
            }
            else PyErr_Clear();

            if (nullptr != old_stdout)
                PyObject_SetAttrString(sysmod, "stdout", old_stdout);
            Py_DECREF(stringio);
        }
        if (nullptr != old_stdout) Py_DECREF(old_stdout);
        if (nullptr != sysmod) Py_DECREF(sysmod);
    });

    // Record this thread as the one running python for this evaluator,
    // so interrupt() can aim the KeyboardInterrupt at it. Clear any
    // stale async interrupt first, so that a Ctrl-C landing after the
    // previous evaluation finished cannot poison this one.
    _py_thread_id.store(PyThread_get_thread_ident());
    PyThreadState_SetAsyncExc(_py_thread_id.load(), nullptr);
    scope_exit clear_py_thread([&](void) { _py_thread_id.store(0); });

    // python's signal module (imported by subprocess, multiprocessing,
    // asyncio, or user code) installs a handler that swallows SIGINT, so in
    // any binary linked to the libPythonEval.so library a Ctrl-C at the shell
    // stops killing the process, and the flag the handler trips fires as a
    // spurious KeyboardInterrupt on the next py-eval. Restore the default
    // disposition when the evaluation ends.
    scope_exit restore_sigint([](void) { PyOS_setsig(SIGINT, SIG_DFL); });

    std::string res;
    try {
        res = execute_script(expr);
    } catch (const SilentException&) {
        res = _error_string;
    }
    return res;
}

void PythonEval::eval_expr_line(const std::string& partial_expr)
{
    // Trim whitespace, and comments before doing anything,
    // Otherwise, the various checks below fail.
    std::string part = partial_expr.substr(0,
                     partial_expr.find_last_not_of(" \t\n\r") + 1);

    // Declared here, before the gotos below jump over it.
    std::string res;

    size_t cmnt = part.find('#');
    if (std::string::npos != cmnt)
        part = part.substr(0, cmnt);

    // If we get a newline by itself, just ignore it.
    // Ignore leading comments; don't ignore empty line.
    int c = 0;
    size_t part_size = part.size();
    if (0 == part_size and 0 < partial_expr.size()) goto wait_for_more;

    if (0 < part_size) c = part[0];

    logger().debug("[PythonEval] get line:\n%s\n", partial_expr.c_str());
    // Check if there are open parentheses. If so, then we must
    // assume there will be more input that closes them off.
    {
        size_t open = std::count(part.begin(), part.end(), '(');
        size_t close = std::count(part.begin(), part.end(), ')');
        _paren_count += open - close;
        if (0 < _paren_count) goto wait_for_more;
    }

    // If the line starts with whitespace (tab or space) then assume
    // that it is standard indentation, and wait for the first
    // unindented line (or end-of-file).
    if (' ' == c or '\t' == c) goto wait_for_more;

    // If the line ends with a colon, its not a complete expression,
    // and we must wait for more input, i.e. more input is pending.
    if (0 < part_size and part.find_last_of(":\\") + 1 == part_size)
        goto wait_for_more;

    // The trailing empty line of eval_expr() flushes whatever has been
    // accumulated. If nothing was accumulated and this line adds
    // nothing, there is nothing to evaluate; do not clobber the pending
    // result with its "None".
    if (part.empty() and _input_line.empty())
    {
        {
            std::lock_guard<std::mutex> lck(_poll_mtx);
            _eval_done = true;
        }
        _wait_done.notify_all();
        return;
    }

    _input_line += part;
    _input_line += '\n';  // we stripped this off, above
    logger().debug("[PythonEval] eval_expr length=%zu:\n%s",
                  _input_line.length(), _input_line.c_str());

    res = exec_wrap_stdout(_input_line);

    _input_line = "";
    _paren_count = 0;

    // Publish the result under _poll_mtx, so poll_result() reads it
    // as a unit and cannot see a stale or half-written state.
    {
        std::lock_guard<std::mutex> lck(_poll_mtx);
        _result = res;
        _pending_input = false;
        _eval_done = true;
    }
    logger().debug("[PythonEval] eval_expr result length=%zu:\n%s",
                  res.length(), res.c_str());
    _wait_done.notify_all();
    return;

wait_for_more:
    // Add this expression to our evaluation buffer.
    _input_line += part;
    _input_line += '\n';  // we stripped this off, above

    {
        std::lock_guard<std::mutex> lck(_poll_mtx);
        _caught_error = false;
        _error_string = "";
        _pending_input = true;
        _result = "";
        _eval_done = true;
    }
    _wait_done.notify_all();
}

// ===================================================================
// Public Execution API

void PythonEval::begin_eval()
{
    std::lock_guard<std::mutex> lck(_poll_mtx);
    _eval_done = false;
    _caught_error = false;
    _pending_input = false;
    _result = "";
    _capture_stdout = "";
}

// Note that begin_eval() deliberately does not reset the paren count:
// it is called once per queued line, and multi-line input legitimately
// accumulates across lines. The paren count is reset by clear_pending()
// (at shell start, at pool return, and on user interrupt) and by the
// successful-eval path in eval_expr_line().
void PythonEval::clear_pending(void)
{
    GenericEval::clear_pending();
    _paren_count = 0;
}

void PythonEval::eval_expr(const std::string& partial_expr)
{
    // XXX FIXME this does a lot of wasteful string copying.
    std::string expr = partial_expr;
    size_t nl = expr.find_first_of("\n\r");
    while (std::string::npos != nl)
    {
        if ('\r' == expr[nl]) nl++;
        if ('\n' == expr[nl]) nl++;
        std::string part = expr.substr(0, nl);
        eval_expr_line(part);
        expr = expr.substr(nl);
        nl = expr.find_first_of("\n\r");
    }
    eval_expr_line(expr);
}

std::string PythonEval::poll_result()
{
    // Block until the eval is done, then take the result. The mutex
    // guards the result state: the eval thread publishes the result
    // and the done flag under it, so what is read here is always a
    // complete, current state, never stale or torn.
    std::unique_lock<std::mutex> lck(_poll_mtx);
    while (not _eval_done)
    {
        _wait_done.wait_for(lck, 100ms);
    }

    if (0 == _result.compare("None")) _result.clear();
    std::string r = _capture_stdout + _result;

    // Add the missing newline
    if (0 < _result.size()) r += "\n";

    // Report the error string too, but only the first time.
    // Except this is already reported, when the exception is caught ...
    // if (_caught_error and 0 < _result.size()) r += _error_string + "\n";

    _result.clear();
    _capture_stdout.clear();
    return r;
}

void PythonEval::interrupt(void)
{
    // Stop whatever is running in the PyRun(), up above, in the
    // execute_string() method: the user asked for it to stop (Ctrl-C),
    // and we do that the way a terminal Ctrl-C stops a Python REPL.
    // CPython checks for an asynchronous exception at its next eval
    // breaker, raises it in the frame that is running, and the frame
    // unwinds with a KeyboardInterrupt, which the error path then
    // reports to the user as usual.
    //
    // The interrupt is aimed at the thread that is running this
    // evaluator's python: that thread records its thread id while it
    // runs (in exec_wrap_stdout), and PyThreadState_SetAsyncExc()
    // raises the exception in that thread's state alone, so concurrent
    // evaluations on other threads are not disturbed.
    //
    // Note that the interrupt lands at the next eval breaker: a busy
    // loop stops immediately, while a loop that is sleeping stops when
    // the sleep returns.
    unsigned long tid = _py_thread_id.load();
    if (0 == tid)
    {
        // No python of this evaluator is running; there is nothing to
        // interrupt. The shell still shows its abort prompt and resets
        // its own state.
        logger().debug("[PythonEval] interrupt requested, but nothing is running");
        return;
    }

    // PyThreadState_SetAsyncExc() must be called with the GIL held, and
    // it takes ownership of the exception reference, so pass a new one.
    GILGuard gil;
    Py_INCREF(PyExc_KeyboardInterrupt);
    int n = PyThreadState_SetAsyncExc(tid, PyExc_KeyboardInterrupt);
    if (0 == n)
    {
        // The thread went away between recording its id and here;
        // nothing to interrupt. Harmless race.
        logger().debug("[PythonEval] interrupt target thread %lu is gone", tid);
    }
    else
    {
        logger().debug("[PythonEval] interrupt aimed at python thread %lu", tid);
    }
}

extern "C" {
// Thin wrapper for easy dlopen/dlsym dynamic loading
opencog::PythonEval* get_python_evaluator(opencog::AtomSpace* as)
{
	return opencog::PythonEval::get_python_evaluator(as);
}

};

// =========== END OF FILE =========
