import unittest

from opencog.atomspace import *


class SortedValueTest(unittest.TestCase):

    def setUp(self):
        self.space = AtomSpace()

    def tearDown(self):
        del self.space

    def _descending_schema(self):
        # Sort with GreaterThan: the biggest item comes first.
        var_a = Variable("$A")
        var_b = Variable("$B")
        return Lambda(VariableList(var_a, var_b),
                      GreaterThan(var_a, var_b))

    def _drain_items(self, value):
        # Pull items out of the SortedValue until the end-of-stream
        # marker (a VoidValue) shows up.
        items = []
        while True:
            item = value.remove()
            if item.is_a(types.VoidValue):
                break
            items.append(item)
        return items

    def test_create_sorted_value(self):
        value = SortedValue(self._descending_schema())
        self.assertTrue(value is not None)
        self.assertEqual(types.SortedValue, value.type)
        self.assertEqual('SortedValue', value.type_name)
        self.assertTrue(value.is_a(types.Value))
        self.assertTrue(value.is_a(types.UnisetValue))
        self.assertTrue(value.is_a(types.RelationalValue))
        self.assertTrue(isinstance(value, UnisetValue))

    def test_create_sorted_value_function(self):
        value = createSortedValue(self._descending_schema())
        self.assertTrue(isinstance(value, SortedValue))
        self.assertEqual(types.SortedValue, value.type)

    def test_invalid_argument_type(self):
        with self.assertRaises(TypeError):
            SortedValue("not an atom")
        with self.assertRaises(TypeError):
            SortedValue(None)
        with self.assertRaises(TypeError):
            SortedValue([ConceptNode("foo")])
        with self.assertRaises(TypeError):
            SortedValue([self._descending_schema(), "not an atom"])
        with self.assertRaises(TypeError):
            createSortedValue(42)

    def test_sorted_order(self):
        # Perform a numerical compare. The default sort order built
        # into the Values would sort smallest first; GreaterThan
        # flips the order, so the biggest comes out first.
        value = SortedValue(self._descending_schema())

        # Add numbers in unsorted order: 3, 2, 4
        num3 = NumberNode("3 3 3")
        num2 = NumberNode("2 2")
        num4 = NumberNode("4 4 4 4")

        value.add(num3)
        value.add(num2)
        value.add(num4)

        value.close()

        items = self._drain_items(value)

        # Verify the sorted order is 4, 3, 2 (descending)
        self.assertEqual(3, len(items))
        self.assertEqual(num4, items[0])
        self.assertEqual(num3, items[1])
        self.assertEqual(num2, items[2])

    def test_bare_greater_than(self):
        # Use a bare GreaterThan as the schema, without the Lambda.
        value = SortedValue(GreaterThan())

        num3 = NumberNode("3 3 3")
        num2 = NumberNode("2 2")
        num4 = NumberNode("4 4 4 4")

        value.add(num3)
        value.add(num2)
        value.add(num4)

        value.close()

        items = self._drain_items(value)

        # Verify the sorted order is 4, 3, 2 (descending)
        self.assertEqual(3, len(items))
        self.assertEqual(num4, items[0])
        self.assertEqual(num3, items[1])
        self.assertEqual(num2, items[2])

    def test_deduplication(self):
        # Deduplication works just like it does for UnisetValue.
        value = SortedValue(GreaterThan())

        num2 = NumberNode("2 2")
        num3 = NumberNode("3 3 3")
        num4 = NumberNode("4 4 4 4")

        value.add(num4)
        value.add(num2)
        value.add(num3)
        value.add(num3)  # duplicate
        value.add(num2)  # duplicate
        value.add(num4)  # duplicate

        value.close()

        items = self._drain_items(value)

        # Should have only 3 unique items ...
        self.assertEqual(3, len(items))
        # ... sorted in descending order.
        self.assertEqual(num4, items[0])
        self.assertEqual(num3, items[1])
        self.assertEqual(num2, items[2])

    def test_source_form(self):
        # SortedValue([schema, source]) fills the container from the
        # given source; here, a finite ListLink of numbers.
        num1 = NumberNode("1 1")
        num3 = NumberNode("3 3")
        num2 = NumberNode("2 2")
        source = List(num1, num3, num2)

        value = SortedValue([self._descending_schema(), source])

        # The source has been drained into the container, which is
        # now closed; the items come out in sorted order.
        self.assertTrue(value.is_closed())
        items = self._drain_items(value)

        self.assertEqual(3, len(items))
        self.assertEqual(num3, items[0])
        self.assertEqual(num2, items[1])
        self.assertEqual(num1, items[2])

    def test_atomspace_roundtrip(self):
        # A SortedValue stored in an AtomSpace must come back as a
        # SortedValue.
        anchor = Anchor("sorted-anchor")
        key = PredicateNode("sorted-value-key")
        value = SortedValue(self._descending_schema())
        anchor = self.space.set_value(anchor, key, value)

        retrieved = anchor.get_value(key)
        self.assertTrue(isinstance(retrieved, SortedValue))
        self.assertTrue(retrieved.is_a(types.SortedValue))


if __name__ == '__main__':
    unittest.main()
