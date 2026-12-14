import unittest

from opencog.atomspace import *


class EquivalenceValueTest(unittest.TestCase):

    def setUp(self):
        self.space = AtomSpace()

    def tearDown(self):
        del self.space

    def _size_schema(self):
        # Two items are equivalent when they have the same size.
        var_a = Variable("$A")
        var_b = Variable("$B")
        return Lambda(VariableList(var_a, var_b),
                      Equal(SizeOf(var_a), SizeOf(var_b)))

    def _always_equivalent_schema(self):
        # Always returns True, since 1 > 0.
        return Lambda(VariableList(Variable("$A"), Variable("$B")),
                      GreaterThan(NumberNode(1), NumberNode(0)))

    def _never_equivalent_schema(self):
        # Always returns False, since 0 > 1 is False.
        return Lambda(VariableList(Variable("$A"), Variable("$B")),
                      GreaterThan(NumberNode(0), NumberNode(1)))

    def _drain_buckets(self, value):
        # Pull buckets out of the EquivalenceValue until the end-of-stream
        # marker (a VoidValue) shows up.
        buckets = []
        while True:
            bucket = value.remove()
            if bucket.is_a(types.VoidValue):
                break
            buckets.append(bucket)
        return buckets

    def test_create_equivalence_value(self):
        value = EquivalenceValue(self._size_schema())
        self.assertTrue(value is not None)
        self.assertEqual(types.EquivalenceValue, value.type)
        self.assertEqual('EquivalenceValue', value.type_name)
        self.assertTrue(value.is_a(types.Value))
        self.assertTrue(value.is_a(types.UnisetValue))
        self.assertTrue(value.is_a(types.RelationalValue))
        self.assertTrue(isinstance(value, UnisetValue))

    def test_create_equivalence_value_function(self):
        value = createEquivalenceValue(self._size_schema())
        self.assertTrue(isinstance(value, EquivalenceValue))
        self.assertEqual(types.EquivalenceValue, value.type)

    def test_invalid_schema_type(self):
        with self.assertRaises(TypeError):
            EquivalenceValue("not an atom")
        with self.assertRaises(TypeError):
            EquivalenceValue(None)
        with self.assertRaises(TypeError):
            EquivalenceValue([ConceptNode("foo")])
        with self.assertRaises(TypeError):
            createEquivalenceValue("not an atom")

    def test_group_by_size(self):
        value = EquivalenceValue(self._size_schema())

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
        # All items are considered equivalent by the schema.
        value = EquivalenceValue(self._always_equivalent_schema())
        value.add(Item("a"))
        value.add(Item("b"))
        value.add(Item("c"))
        value.close()

        buckets = self._drain_buckets(value)

        # Should have only 1 bucket containing all items.
        self.assertEqual(1, len(buckets))
        self.assertEqual(3, len(buckets[0]))

    def test_all_different(self):
        # No items are considered equivalent by the schema.
        value = EquivalenceValue(self._never_equivalent_schema())
        value.add(Item("a"))
        value.add(Item("b"))
        value.add(Item("c"))
        value.close()

        buckets = self._drain_buckets(value)

        # Should have 3 buckets, one for each item.
        self.assertEqual(3, len(buckets))
        for bucket in buckets:
            self.assertEqual(1, len(bucket))

    def test_empty_equivalence_value(self):
        value = EquivalenceValue(self._size_schema())
        value.close()
        self.assertTrue(value.is_closed())

        # Removing from a closed, empty EquivalenceValue returns VoidValue.
        end = value.remove()
        self.assertTrue(end.is_a(types.VoidValue))

    def test_add_void_value_closes(self):
        # Adding a VoidValue signals end-of-stream: the EquivalenceValue
        # and all of its buckets get closed.
        value = EquivalenceValue(self._always_equivalent_schema())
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
        # A EquivalenceValue stored in an AtomSpace must come back as a
        # EquivalenceValue.
        anchor = Anchor("group-anchor")
        key = PredicateNode("group-value-key")
        value = EquivalenceValue(self._always_equivalent_schema())
        anchor = self.space.set_value(anchor, key, value)

        retrieved = anchor.get_value(key)
        self.assertTrue(isinstance(retrieved, EquivalenceValue))
        self.assertTrue(retrieved.is_a(types.EquivalenceValue))


if __name__ == '__main__':
    unittest.main()
