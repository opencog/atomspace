/*
 * opencog/atoms/value/FlatStream.cc
 *
 * Copyright (C) 2020, 2022 Linas Vepstas
 * Copyright (C) 2025 BrainyBlaze Dynamics, Inc.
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
#include <opencog/atoms/value/FlatStream.h>
#include <opencog/atoms/value/ValueFactory.h>
#include <opencog/atoms/base/Atom.h>
#include <opencog/atomspace/AtomSpace.h>

using namespace opencog;

// ==============================================================

FlatStream::FlatStream(const Handle& h) :
	LinkValue(FLAT_STREAM)
{
	if (h->is_executable())
		init(h->execute());
	else
		init(h);
}

FlatStream::FlatStream(const ValuePtr& vp) :
	LinkValue(FLAT_STREAM)
{
	init(vp);
}

FlatStream::FlatStream(const HandleSeq& hs) :
	LinkValue(FLAT_STREAM)
{
	ValueSeq vsq;
	for (const Handle& h : hs)
		vsq.push_back(h);
	init(createLinkValue(vsq));
}

// Set up all finite streams here. Finite streams get copied into
// the collection once and once only, and that's it.
void FlatStream::init(const ValuePtr& vp)
{
	_index = 0;
	_collection = nullptr;
	_source = nullptr;

	// Copy Link contents into the collection.
	if (vp->is_type(LINK))
	{
		ValueSeq vsq;
		for (const Handle& h: HandleCast(vp)->getOutgoingSet())
			vsq.push_back(h);
		_collection = createLinkValue(vsq);
		return;
	}

	// Everything else is just a collection of size one.
	// Possible future extensions:
	// If _source is an ObjectNode, then send *-read-* message ???
	// If source is a FloatStream or StringStream ... ???
	if (not vp->is_type(LINK_VALUE))
	{
		_collection = createLinkValue(ValueSeq{vp});
		return;
	}

	// One-shot, non-streaming finite LinkValue
	if (not vp->is_type(CONTAINER_VALUE))
	{
		_collection = LinkValueCast(vp);
		return;
	}

	// Streaming source.
	_source = LinkValueCast(vp);
}

// ==============================================================

void FlatStream::update() const
{
	// Are we done yet?
	if (_collection and 0 < _index and 0 == _value.size()) return;

	// Flatten
	if (_collection and _index < _collection->_value.size())
	{
		const ValuePtr& vp = _collection->_value[_index];

		// End-of-stream marker.
		if (0 == vp->size())
		{
			_value.clear(); // Set sequence size to zero...
			_index++;
			return;
		}

		ValueSeq vsq({vp});
		_value.swap(vsq);
		_index++;
		return;
	}

	// (Re-)Start at the begining.
	_index = 0;

	// End-file-file condition.
	if (nullptr == _source or VOID_VALUE == _source->get_type())
	{
		_value.clear(); // Set sequence size to zero...
		return;
	}

	// Streams that are not ContainerValues can just be referenced diretly.
	// Note: the source is deliberately not cleared here, in contrast to
	// the closed-container path below ("Clear it, so we don't accidentally
	// loop around"). A non-container source is a streaming source: each
	// time the collected sample is exhausted, a fresh sample is taken from
	// it, so the stream behaves as an infinite re-sampling stream. That is
	// the intended semantics: init() only assigns _source for streaming
	// sources (finite inputs are copied into _collection once, and never
	// re-sampled), and the wrap-around behavior is tested explicitly in
	// tests/atoms/value/flat-stream-test.scm ("setvalue-wrap-first":
	// FlatStream "treats itself as an infinite stream"). Closed containers
	// are the finite, one-shot exception: they are cleared after being
	// drained so they cannot loop around.
	if (not _source->is_type(CONTAINER_VALUE))
	{
		// Reference and copy. An empty sample from a non-container
		// source is the end-of-stream marker; deliver it and return.
		// Recursing here would build an empty collection, and updating
		// from an empty collection would recurse forever.
		ValueSeq vsq = _source->value();
		if (vsq.empty())
		{
			_value.clear(); // Set sequence size to zero...
			return;
		}

		_collection = createLinkValue(vsq);
		update();
		return;
	}

	// If we are here, then we've got a container to deal with.
	ContainerValuePtr cvp = ContainerValueCast(_source);

	// If the container is closed, just grab everything, and we
	// are done. Clear it, so we don't accidentally loop around.
	if (cvp->is_closed())
	{
		// End-of-stream.
		if  (0 == cvp->size())
		{
			_value.clear(); // Set sequence size to zero...
			_index++;
			return;
		}

		_collection = createLinkValue(cvp->value());
		cvp->clear();
		update();
		return;
	}

	// If we are here, the container is open. Get items one at
	// a time. If we block, we block.
	ValuePtr item = cvp->remove();

	// End-of-stream marker. Note VoidValue and empty LinkValue
	// both have size zero.
	if (0 == item->size())
	{
		_value.clear(); // Set sequence size to zero...
		_index++;
		return;
	}

	ValueSeq vsq({item});
	_value.swap(vsq);
	_index++;
}

// ==============================================================

std::string FlatStream::to_string(const std::string& indent) const
{
	std::string rv = indent + "(" + nameserver().getTypeName(_type);
	rv += "\n";
	if (_source)
		rv += _source->to_short_string(indent + "   ");
	else if (_collection)
		rv += _collection->to_short_string(indent + "   ");
	rv += ")\n";
	rv += indent + "; Currently:\n";
	rv += LinkValue::to_string(indent + "; ", LINK_VALUE);
	return rv;
}

// ==============================================================

// Adds factory when library is loaded.
DEFINE_VALUE_FACTORY(FLAT_STREAM, createFlatStream, const Handle&)
DEFINE_VALUE_FACTORY(FLAT_STREAM, createFlatStream, const ValuePtr&)
DEFINE_VALUE_FACTORY(FLAT_STREAM, createFlatStream, const HandleSeq&)
