/*
 * opencog/atoms/value/GroupByValue.cc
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
 * You should have received a copy of the GNU Affero General Public License
 * along with this program; if not, see <https://www.gnu.org/licenses/>.
 */

#include <opencog/atoms/value/GroupByValue.h>
#include <opencog/atoms/value/ValueFactory.h>
#include <opencog/atoms/value/VoidValue.h>
#include <opencog/atomspace/AtomSpace.h>
#include <opencog/atomspace/ScratchSpacePool.h>
#include <opencog/util/exceptions.h>

#include <stdexcept>
#include <utility>

using namespace opencog;

// Shorthand for the bucket map type.
typedef concurrent_map<ValuePtr, UnisetValuePtr,
                       GroupByValue::ValueHash, GroupByValue::ValueEqual> BucketMap;

// ==============================================================
// Hashing and equality of the grouping keys.

/// Hash one grouping key via the polymorphic Value::content_hash()
/// interface: atoms hash by their cached content hash (O(1); Atom
/// overrides content_hash() to return get_hash()), and plain Values
/// hash by content.
///
/// Note: FloatValue equality is ULP-based, so two floats that are
/// "equal" within a few ULPs but differ in bits will hash differently
/// and land in different buckets. This cannot arise from deterministic
/// evaluation, and is accepted.
std::size_t GroupByValue::ValueHash::operator()(const ValuePtr& vp) const
{
	if (nullptr == vp) return 0;
	return vp->content_hash();
}

/// Two keys are equal iff the Values are equal (Value::operator==).
/// This restores correctness on hash collisions: bucket membership is
/// determined solely by key equality.
bool GroupByValue::ValueEqual::operator()(const ValuePtr& lhs,
                                          const ValuePtr& rhs) const
{
	if ((nullptr == lhs) or (nullptr == rhs))
		return (lhs == rhs);
	return (*lhs == *rhs);
}

// ==============================================================

GroupByValue::GroupByValue(const Handle& h)
	: GroupByValue(GROUP_BY_VALUE, h)
{
}

GroupByValue::GroupByValue(Type t, const Handle& schema)
	: UnisetValue(t), _schema(schema)
{
	init_schema();
}

GroupByValue::~GroupByValue()
{
	// Can't leave the scratch space hanging around...
	_schema->getAtomSpace()->remove_atom(HandleCast(_scratch), true);
}

// ==============================================================

// Set up the key-evaluation machinery by wrapping the given schema in
// an ExecutionOutputLink, fed by a single ValueShim that passes the
// item Value into the schema. This is the unary analog of
// RelationalValue::init_schema(): the key function takes one argument.
void GroupByValue::init_schema(void)
{
	// ValueShim for the key function's argument.
	_shim = createValueShimLink();

	// The ExecutionOutputLink provides us with general machinery
	// that can run the schema on the item. The gotcha is the same as
	// for RelationalValue: the shim cannot be placed in any AtomSpace,
	// and thus the _exout can't be, either. And the schema can't be
	// applied without beta-reduction, which is ... annoying. But that's
	// the best we can do with the current architecture. For now.
	_exout =
		createLink(HandleSeq({
			_schema,
			createLink(HandleSeq({
				HandleCast(_shim)}),
				LIST_LINK)}),
			EXECUTION_OUTPUT_LINK);

	// Scratch space in which temporaries are evaluated. It overlays
	// the AtomSpace in which the schema lives, and thus the schema has
	// access to this, to use as context. Taken from the pool: it may
	// hold temporaries from an earlier use on this thread, and eval_key()
	// clears it before use.
	_scratch = ScratchSpacePool::get(_schema->getAtomSpace());
}

// ==============================================================

// Evaluate the key function on the given item. Returns the resulting
// key Value. Throws on evaluation failure; the caller catches and
// skips the item.
ValuePtr GroupByValue::eval_key(const ValuePtr& item)
{
	// Set the item into the shim; the schema is applied to the shim.
	_shim->set_value(item);

	// Clear the transient before each use. That way, the base
	// AtomSpace always provides accurate context for the schema.
	_scratch->clear();

	// Evaluate the schema on the item. Set silent=true to catch
	// SilentException inside the evaluation.
	//
	// Key lifetime: if the key is an atom, the evaluation machinery
	// places a copy of it in _scratch; the bucket map holds a
	// shared_ptr to the key, which keeps it alive after the next
	// _scratch->clear(). (Atoms are shared_ptr-managed; the AtomSpace
	// holds only one of the references.) Non-atom keys are likewise
	// reference-counted Values.
	return _exout->execute(_scratch.get(), true);
}

// ==============================================================

void GroupByValue::add(const ValuePtr& vp)
{
	add(ValuePtr(vp));
}

/// Add one item to the stream. The item is placed into the bucket for
/// its grouping key; if no such bucket exists, a new one is created.
/// If the item is a VoidValue or an empty LinkValue, the stream closes.
void GroupByValue::add(ValuePtr&& vp)
{
	// VoidValue or empty LinkValue signals end-of-stream.
	if ((vp->get_type() == VOID_VALUE) or
	    (vp->is_type(LINK_VALUE) and 0 == vp->size()))
	{
		// Close all open buckets before closing the stream.
		close();
		return;
	}

	// Evaluate the grouping key for this item. The key evaluation can
	// fail when the place to get data from does not exist. Although
	// such a case "should not happen", and "it's the user's fault", in
	// practice the reasons seem to be benign, and we shouldn't tank the
	// pipeline because of this. The most reasonable thing is just not
	// to add this element; that is, if there is no key, then pretend
	// the item does not exist. So, catch the exception, and skip the
	// item. The failure modes are: SilentException (a silent eval
	// failure), SyntaxException (a null or malformed result), and
	// std::out_of_range (index-based extraction, e.g. ElementOf, on
	// data that is too short). Other exceptions are real and are not
	// guarded against. (Same policy as RelationalValue.)
	ValuePtr key;
	try
	{
		key = eval_key(vp);
	}
	catch (const SilentException& ex)
	{
		return;
	}
	catch (const SyntaxException& ex)
	{
		return;
	}
	catch (const std::out_of_range& ex)
	{
		return;
	}

	// No key, or an empty key: nothing usable; skip the item.
	if ((nullptr == key) or (0 == key->size()))
		return;

	// Find or create the bucket for this key, and add the item to it.
	// The try_insert is atomic: two threads adding the same new key
	// share one bucket; a lost race discards the extra bucket.
	UnisetValuePtr bucket =
	    _buckets.try_insert(key, []{ return createUnisetValue(); });
	bucket->add(std::move(vp));
}

// ==============================================================

/// Remove one bucket from the container, blocking until one is
/// available. The bucket is erased from the container, so a later item
/// with the same key makes a new bucket.
///
/// A blocking take throws Canceled as soon as the container is closed,
/// even if buckets remain; so, upon Canceled, drain the remainder with
/// try_get() (which works on a closed map), and return VoidValue only
/// when the map is truly exhausted.
ValuePtr GroupByValue::remove(void)
{
	std::pair<ValuePtr, UnisetValuePtr> entry;
	try
	{
		_buckets.get(entry);
	}
	catch (const BucketMap::Canceled& ex)
	{
		// The map is closed: drain any remaining buckets.
		if (_buckets.try_get(entry))
			return entry.second;

		// Truly exhausted: this is the end-of-stream marker.
		return createVoidValue();
	}

	return entry.second;
}

/// Return one bucket from the container, without removing it.
/// Returns nullptr if the container is empty.
ValuePtr GroupByValue::peek(void) const
{
	auto item = _buckets.peek();
	if (not item.has_value()) return nullptr;
	return item.value();
}

size_t GroupByValue::size(void) const
{
	if (is_closed())
		return _value.size() + _buckets.size();
	return _buckets.size();
}

// ==============================================================

void GroupByValue::open(void)
{
	if (not is_closed()) return;
	_buckets.open();
}

void GroupByValue::close(void)
{
	if (is_closed()) return;

	// Close all open buckets before closing the stream, so that every
	// delivered bucket is complete and closed. (Buckets that have
	// already been removed are owned by the consumer, and are not
	// closed here.)
	for (const auto& entry : _buckets.snapshot())
		entry.second->close();
	_buckets.close();
}

bool GroupByValue::is_closed(void) const
{
	return _buckets.is_closed();
}

void GroupByValue::clear(void)
{
	// Reset contents
	_value.clear();

	if (_buckets.is_closed())
	{
		_buckets.wait_and_take_all();
		return;
	}

	// Close all the buckets, drain the map, and re-open it.
	for (const auto& entry : _buckets.snapshot())
		entry.second->close();
	_buckets.close();
	_buckets.wait_and_take_all();
	_buckets.open();
}

// ==============================================================

// This will clear the return value, and then block until the
// writer closes the container. Only then does this return. Upon
// return, all of the buckets that were ever created are in the list
// of values.
void GroupByValue::update() const
{
	// Do nothing if closed; we don't want to clobber the _value
	if (is_closed() and 0 == _buckets.size()) return;

	// Reset, to start with.
	_value.clear();

	// Loop forever, as long as the map is open.
	try
	{
		while (true)
		{
			std::pair<ValuePtr, UnisetValuePtr> entry;
			const_cast<GroupByValue*>(this)->_buckets.get(entry);
			_value.emplace_back(entry.second);
		}
	}
	catch (const BucketMap::Canceled& ex)
	{}

	// If we are here, the map closed up.
	// Drain any remaining buckets.
	auto rem(const_cast<GroupByValue*>(this)->_buckets.try_get(SIZE_MAX));
	for (const UnisetValuePtr& bucket : rem)
		_value.emplace_back(bucket);
}

// ==============================================================

// Adds factory when library is loaded.
DEFINE_VALUE_FACTORY(GROUP_BY_VALUE, createGroupByValue, const Handle&)
