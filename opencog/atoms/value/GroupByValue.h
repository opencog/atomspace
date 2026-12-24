/*
 * opencog/atoms/value/GroupByValue.h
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

#ifndef _OPENCOG_GROUP_BY_VALUE_H
#define _OPENCOG_GROUP_BY_VALUE_H

#include <opencog/util/concurrent_map.h>
#include <opencog/atoms/atom_types/atom_types.h>
#include <opencog/atoms/value/UnisetValue.h>
#include <opencog/atoms/flow/ValueShimLink.h>
#include <opencog/atomspace/AtomSpace.h>

namespace opencog
{

/** \addtogroup grp_atomspace
 *  @{
 */

/**
 * A ContainerValue that groups items into buckets according to a
 * unary key function. The key function is any Atomese function that,
 * given an item, evaluates to any Value: the "grouping key". Items
 * whose keys are equal (via Value::operator==) share a bucket.
 *
 * The canonical form of the key function is as a LambdaLink:
 *
 *   (Lambda
 *      (VariableList (Variable $A))
 *      (Some expr that fishes a Value out of $A))
 *
 * Bucket membership is determined solely by equality of the returned
 * key values; no pairwise relation is evaluated. The induced relation
 * (key equality) is automatically a valid equivalence relation; the
 * user's contract is to pick a key function whose equality matches
 * the intended grouping (the same promise SQL GROUP BY makes).
 *
 * The buckets are UnisetValues, stored in a cogutil concurrent_map
 * keyed by the grouping key; this gives O(1) bucket lookup, rather
 * than the O(number-of-buckets) scan that EquivalenceValue performs.
 *
 * Usage patterns are as for generic ContainerValues: items may be
 * added at any time. The container is created open, and items can be
 * added up until it is closed. Buckets are streamed out with remove();
 * each bucket is delivered complete when the container (or its
 * end-of-stream marker) has closed it.
 *
 * Threading: add() must be called from a single thread, or otherwise
 * serialized: key evaluation uses per-object shared state (the shim
 * and the scratch space), so concurrent add() calls would interleave
 * and can compute wrong keys. The container itself is thread-safe:
 * the buckets live in a concurrent_map, and remove() and the other
 * readers may run concurrently with the producer.
 */
class GroupByValue
	: public UnisetValue
{
public:
	/// Hash functor for the grouping key: the polymorphic
	/// Value::content_hash(). Atoms hash by their cached content hash;
	/// plain Values hash by content. The hash is an internal
	/// implementation detail: bucket membership is determined by
	/// ValueEqual (Value::operator==), which restores correctness on
	/// hash collisions.
	struct ValueHash
	{
		std::size_t operator()(const ValuePtr& vp) const;
	};

	/// Equality functor for the grouping key: Value::operator==.
	struct ValueEqual
	{
		bool operator()(const ValuePtr& lhs, const ValuePtr& rhs) const;
	};

protected:
	// Schema and its evaluation machinery (unary: one shim)
	Handle _schema;
	ValueShimLinkPtr _shim;
	Handle _exout;
	AtomSpacePtr _scratch;

	// The buckets, keyed by the grouping key. Taking an entry erases
	// it, so a later item with the same key makes a new bucket.
	//
	// Key lifetime: atom-valued keys are copies that live in _scratch
	// during evaluation; the map holds a shared_ptr to each key, which
	// keeps it alive after the scratch is cleared for the next
	// evaluation. (Atoms are shared_ptr-managed; the AtomSpace holds
	// only one of the references.) Non-atom keys are likewise
	// reference-counted Values.
	concurrent_map<ValuePtr, UnisetValuePtr, ValueHash, ValueEqual> _buckets;

	void init_schema(void);
	ValuePtr eval_key(const ValuePtr& item);

	GroupByValue(Type t, const Handle& schema);
	virtual void update() const override;

public:
	GroupByValue(const Handle&);
	virtual ~GroupByValue();

	virtual void open(void) override;
	virtual void close(void) override;
	virtual bool is_closed(void) const override;

	virtual void add(const ValuePtr&) override;
	virtual void add(ValuePtr&&) override;
	virtual ValuePtr remove(void) override;
	virtual ValuePtr peek(void) const override;
	virtual size_t size(void) const override;
	virtual void clear(void) override;
};

VALUE_PTR_DECL(GroupByValue);
CREATE_VALUE_DECL(GroupByValue);

/** @}*/
} // namespace opencog

#endif // _OPENCOG_GROUP_BY_VALUE_H
