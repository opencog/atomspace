/*
 * opencog/atoms/value/ContainerValue.cc
 *
 * Copyright (C) 2020, 2025 Linas Vepstas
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

#include <opencog/atoms/value/ContainerValue.h>

#include <sstream>

using namespace opencog;

// ==============================================================

std::string ContainerValue::to_string(const std::string& indent) const
{
	// The default printer for ContainerValue is LinkValue ...
	// with only one small problem: containers can block under certain
	// conditions.  This provides a non-blocking printer.
	//
	// The BLOCKING_SIG containers will hang if the container is open,
	// and the STREAMING_SIG containers will hang if the container is
	// empty.
	//
	// XXX FIXME, below is correct only for BLOCKING_SIG ...
	if (is_closed()) return LinkValue::to_string(indent);

	return indent + "(" + nameserver().getTypeName(get_type()) +
	   ") ;; open for writing";
}

// ==============================================================

bool ContainerValue::operator==(const Value& other) const
{
	if (this == &other) return true;

	if (not is_closed()) return false;
	if (other.is_type(CONTAINER_VALUE))
	{
		const ContainerValue* cvp = (const ContainerValue*) &other;
		if (not cvp->is_closed()) return false;
		// Why call update()? See comment below.
		cvp->update();
	}

	// The LinkValue::operator==() will fail unless data has been moved
	// from the container to the _value. The update() will do this
	// movement. Its safe to do now, too, since the container is closed.
	update();
	return LinkValue::operator==(other);
}

// ==============================================================

/// Ordering for containers: kind-first.
///
/// An open container's content is still changing, so open containers
/// order by address among themselves; closed containers order by
/// content (type name, size, lexicographic children).
///
/// The two kinds must never be mixed via raw addresses: that is not
/// a strict weak ordering -- a three-cycle is constructible (open <
/// closed by address, closed < closed by content, closed < open by
/// address) -- and std::set/concurrent_set over such a comparator
/// corrupts (BUG-10). A non-container value counts as "closed" for
/// the kind test, so an open container sorts after every closed
/// container and every non-container; closed containers and
/// non-containers keep ordering among themselves by type name and
/// content.
///
/// Note this is still not a stable ordering for open containers:
/// their address order can change between runs. That is inherent to
/// ordering values whose content is not yet fixed.
bool ContainerValue::operator<(const Value& other) const
{
	if (this == &other) return false;

	const bool my_closed = is_closed();
	bool other_closed = true;
	if (other.is_type(CONTAINER_VALUE))
		other_closed = ((const ContainerValue*) &other)->is_closed();

	if (my_closed != other_closed)
		return my_closed;   // closed < open

	if (not my_closed)
		return this < (const ContainerValue*) &other; // both open: address

	return LinkValue::operator<(other); // both closed: content
}

// ==============================================================
