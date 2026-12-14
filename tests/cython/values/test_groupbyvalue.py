import unittest

from opencog.atomspace import *


class GroupByValueTest(unittest.TestCase):

    def setUp(self):
        self.space = AtomSpace()

    def tearDown(self):
        del self.space

    def _size_key_schema(self):
        # Items are grouped by their size.
        var_a = Variable("$A")
        return Lambda(VariableList(var_a), SizeOf(var_a))

    def _constant_key_schema(self):
        # The key is always the same atom, regardless of the item.
        return Lambda(VariableList(Variable("$A")), NumberNode(1))

    def _identity_key_schema(self):
        # The key is the item itself.
        return Lambda(VariableList(Variable("$A")), Variable("$A"))

    def _drain_buckets(self, value):
        # Pull buckets out of the GroupByValue until the end-of-stream
        # marker (a VoidValue) shows up.
        buckets = []
        while True:
            bucket = value.remove()
            if bucket.is_a(types.VoidValue):
                break
            buckets.append(bucket)
        return buckets

    def test_create_group_by_value(self):
        value = GroupByValue(self._size_key_schema())
        self.assertTrue(value is not None)
        self.assertEqual(types.GroupByValue, value.type)
        self.assertEqual('GroupByValue', value.type_name)
        self.assertTrue(value.is_a(types.Value))
        self.assertTrue(value.is_a(types.UnisetValue))
        self.assertTrue(isinstance(value, UnisetValue))

    def test_create_group_by_value_function(self):
        value = createGroupByValue(self._size_key_schema())
        self.assertTrue(isinstance(value, GroupByValue))
        self.assertEqual(types.GroupByValue, value.type)

    def test_invalid_schema_type(self):
        with self.assertRaises(TypeError):
            GroupByValue("not an atom")
        with self.assertRaises(TypeError):
            GroupByValue(None)
        with self.assertRaises(TypeError):
            GroupByValue([ConceptNode("foo")])
        with self.assertRaises(TypeError):
            createGroupByValue("not an atom")

    def test_group_by_size(self):
        value = GroupByValue(self._size_key_schema())

        # Create items of different sizes.
        size1_a = Item("a")
        size1_b = Item("b")
        size2_a = List(Item("x"), Item("y"))
        size2_b = List(Item("p"), Item("q"))
        size3 = List(Item("1"), Item("2"), Item("3"))

        value.add(size1_a)
        value.add(size2_a)
        value.add(size1_b)   # Goes into the size-1 bucket.
        value.add(size3)
        value.add(size2_b)   # Goes into the size-2 bucket.

        value.close()

        buckets = self._drain_buckets(value)

        # Should have 3 buckets: size-1, size-2, size-3
        self.assertEqual(3, len(buckets))
        bucket_sizes = sorted([len(bucket) for bucket in buckets])
        self.assertEqual([1, 2, 2], bucket_sizes)

    def test_single_bucket(self):
        # The key is constant: all items share one bucket.
        value = GroupByValue(self._constant_key_schema())
        value.add(Item("a"))
        value.add(Item("b"))
        value.add(Item("c"))
        value.close()

        buckets = self._drain_buckets(value)

        self.assertEqual(1, len(buckets))
        self.assertEqual(3, len(buckets[0]))

    def test_all_different(self):
        # The identity key: every item gets its own bucket.
        value = GroupByValue(self._identity_key_schema())
        value.add(Item("a"))
        value.add(Item("b"))
        value.add(Item("c"))
        value.close()

        buckets = self._drain_buckets(value)

        self.assertEqual(3, len(buckets))
        for bucket in buckets:
            self.assertEqual(1, len(bucket))

    def test_empty_group_by_value(self):
        value = GroupByValue(self._size_key_schema())
        value.close()
        self.assertTrue(value.is_closed())

        # Removing from a closed, empty GroupByValue returns VoidValue.
        end = value.remove()
        self.assertTrue(end.is_a(types.VoidValue))

    def test_add_void_value_closes(self):
        # Adding a VoidValue signals end-of-stream: the GroupByValue
        # and all of its buckets get closed.
        value = GroupByValue(self._constant_key_schema())
        value.add(Item("a"))
        value.add(Item("b"))
        value.add(VoidValue())

        self.assertTrue(value.is_closed())

        # The single bucket should have been closed as well.
        buckets = self._drain_buckets(value)
        self.assertEqual(1, len(buckets))
        self.assertEqual(2, len(buckets[0]))
        self.assertTrue(buckets[0].is_closed())

    def test_atomspace_roundtrip(self):
        # A GroupByValue stored in an AtomSpace must come back as a
        # GroupByValue.
        anchor = Anchor("group-anchor")
        key = PredicateNode("group-value-key")
        value = GroupByValue(self._constant_key_schema())
        anchor = self.space.set_value(anchor, key, value)

        retrieved = anchor.get_value(key)
        self.assertTrue(isinstance(retrieved, GroupByValue))
        self.assertTrue(retrieved.is_a(types.GroupByValue))


if __name__ == '__main__':
    unittest.main()
