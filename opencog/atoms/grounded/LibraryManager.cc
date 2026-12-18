/*
 * opencog/atoms/execution/LibraryManager.cc
 *
 * Copyright (C) 2018 OpenCog Foundation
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

#include <dlfcn.h>

#include <mutex>

#include "LibraryManager.h"

using namespace opencog;

std::unordered_map<std::string, void*> LibraryManager::_librarys;
std::unordered_map<std::string, void*> LibraryManager::_functions;

// Mutex guarding the two static maps above: concurrent GroundedSchemaNode
// construction from multiple threads would race on them without it.
// It is never held across dlopen()/dlsym(): a library being loaded may
// call back into setLocalSchema() from its constructor, and std::mutex
// is not recursive.
static std::mutex _lib_mutex;

void LibraryManager::setLocalFunc(std::string libName, std::string funcName, void* func)
{
	std::lock_guard<std::mutex> lock(_lib_mutex);
	if (_librarys.count(libName) == 0) {
		_librarys[libName] = NULL;
	}
	std::string funcID = libName + "\\" + funcName;
	_functions[funcID] = func;
}

void* LibraryManager::getFunc(std::string libName, std::string funcName)
{
	std::string funcID = libName + "\\" + funcName;

	// Check the function cache first; locally registered functions
	// need no library handle at all.
	{
		std::lock_guard<std::mutex> lock(_lib_mutex);
		auto fit = _functions.find(funcID);
		if (_functions.end() != fit) return fit->second;
	}

	// Find the library handle. A missing entry means the library is
	// unknown; a NULL entry marks a library registered by
	// setLocalFunc() without a real library behind it.
	bool known = false;
	void* libHandle = nullptr;
	{
		std::lock_guard<std::mutex> lock(_lib_mutex);
		auto it = _librarys.find(libName);
		if (_librarys.end() != it)
		{
			known = true;
			libHandle = it->second;
		}
	}

	if (not known)
	{
		// Try and load the library and function. dlopen() is
		// thread-safe, and is called without the lock held, so that a
		// library constructor may call back into setLocalSchema().
		// Two threads may load the same library concurrently; that is
		// harmless, and the handle stored first wins.
		void* handle = dlopen(libName.c_str(), RTLD_LAZY);
		if (nullptr == handle)
			throw RuntimeException(TRACE_INFO,
			                       "Cannot open library: %s - %s", libName.c_str(), dlerror());

		std::lock_guard<std::mutex> lock(_lib_mutex);
		auto it = _librarys.find(libName);
		if (_librarys.end() != it) libHandle = it->second;
		else
		{
			_librarys[libName] = handle;
			libHandle = handle;
		}
	}

	// dlsym(NULL, ...) is undefined; a NULL handle marks a locally
	// registered library, so only locally registered functions
	// may be served for it.
	if (nullptr == libHandle)
		throw RuntimeException(TRACE_INFO,
		                       "Library is not loaded: %s", libName.c_str());

	void* sym = dlsym(libHandle, funcName.c_str());
	if (nullptr == sym)
		throw RuntimeException(TRACE_INFO,
		                       "Cannot find symbol %s in library: %s - %s",
		                       funcName.c_str(), libName.c_str(), dlerror());

	{
		std::lock_guard<std::mutex> lock(_lib_mutex);
		// Another thread may have cached it while we were looking.
		auto it = _functions.find(funcID);
		if (_functions.end() == it) _functions[funcID] = sym;
	}

	return sym;
}

void LibraryManager::parse_schema(const std::string& schema,
                                  std::string& lang,
                                  std::string& lib,
                                  std::string& fun)
{
	std::string::size_type pos = schema.find(":");
	if (pos == std::string::npos)
		return;

	lang = schema.substr(0, pos);

	// Move past the colon and strip leading white-space
	do { pos++; } while (' ' == schema[pos]);

	if (lang == "lib") {
		// Get the name of the Library and Function. They should be
		// separated by '\'. If no library the separator may be omitted.
		std::size_t seppos = schema.find("\\");
		if (seppos == std::string::npos) { // No library
			lib = "";
			fun = schema.substr(pos);
		} else {                  // Possible library
			lib = schema.substr(pos, seppos - pos);
			fun = schema.substr(seppos + 1);
		}
	} else
		fun = schema.substr(pos);
}

void opencog::setLocalSchema(std::string funcName,
                             ValuePtr* (*func)(AtomSpace *, Handle*))
{
	LibraryManager::setLocalFunc("", funcName, reinterpret_cast<void*>(func));
}
