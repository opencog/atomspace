import unittest
from unittest import TestCase

from opencog.atomspace import Atom, tvkey

from opencog.atomspace import types, is_a, get_type, get_type_name

from opencog.atomspace import *
from opencog.atomspace import set_thread_atomspace

from time import sleep

class AtomTest(TestCase):

    def setUp(self):
        self.space = AtomSpace()
        set_thread_atomspace(self.space)

    def test_get_value(self):
        atom = Concept('foo')
        key = Predicate('bar')
        value = FloatValue([1.0, 2.0, 3.0])
        atom = self.space.set_value(atom, key, value)
        self.assertEqual(value, atom.get_value(key))

    def test_get_keys(self):
        atom = Concept('foo')
        keys = atom.get_keys()
        self.assertEqual(0, len(keys))

        tv = FloatValue([0.7, 0.7])
        atom = self.space.set_value(atom, tvkey, tv)
        keys = atom.get_keys()
        self.assertEqual(1, len(keys))
        # Check that the value it refers to is the same.
        self.assertEqual(tv, atom.get_value(keys[0]))

        key = Predicate('bar')
        value = FloatValue([1.0, 2.0, 3.0])
        atom = self.space.set_value(atom, key, value)
        keys = atom.get_keys()
        self.assertEqual(2, len(keys))
        self.assertIn(key, keys)

    def test_execute(self):
        atom = Concept('foo')
        self.assertEqual(False, atom.is_executable())
        self.assertEqual(atom, atom.execute())

        getall = MeetLink(VariableNode('x'))
        self.assertEqual(True, getall.is_executable())
        lissy = list(getall.execute())
        # No guarantee of the order in which Atoms are returned.
        # self.assertEqual(lissy, [atom, getall])
        # self.assertEqual(lissy, [getall, atom])
        # Filter out internal marker atoms like *-IsKeyFlag-*
        marker = Predicate("*-IsKeyFlag-*")
        setty = set(a for a in getall.execute() if a != marker)
        self.assertEqual(setty, set([atom, getall]))

    def test_get_out(self):

        with self.assertRaises(TypeError):
            atom = ListLink('list', Concept('a'), Concept('b'))

        atom = ListLink(Concept('a'), Concept('b'))
        out = atom.out

        self.assertEqual(out, [Concept('a'), Concept('b')])

    def test_get_input(self):
        atom = Concept('node')
        a = ListLink(atom, Concept('x'))
        b = ListLink(atom, Concept('y'))

        incoming = atom.incoming

        self.assertEqual(set(incoming), {a, b})

    def test_invalid_key(self):
        string_node = Concept("String")
        error_str = "Argument 'key' has incorrect type"
        with self.assertRaisesRegex(TypeError, error_str):
            self.space.set_value(string_node, "bad key", StringValue("Hello, World!"))

    def test_grounded_cond(self):
        grounded_cond = CondLink(
                    Evaluation (
                        GroundedPredicate ("py:grounded_cond1"),
                        ListLink ()),
                    Number('1'),
                        Evaluation(
                            GroundedPredicate("py:grounded_cond2"),
                            ListLink()),
                    Number('2'))
        result = self.space.execute(grounded_cond)
        baz = Number("2")
        print("got %s", result)
        print("expected %s\n", baz)
        self.assertTrue(result == baz)

    def test_name_surrogateescape(self):
        # Names that are not valid UTF-8 are stored using the
        # surrogateescape encoding (see add_node in type_ctors.pyx);
        # the name property must decode them back losslessly.
        name = 'foo\udce6\udc80'  # surrogate form of the bytes b'foo\xe6\x80'
        atom = ItemNode(name)
        self.assertEqual(name, atom.name)
        # Re-encoding the name recovers the original bytes exactly.
        self.assertEqual(b'foo\xe6\x80',
                atom.name.encode('UTF-8', 'surrogateescape'))
        # Recreating an atom from the read-back name gives the same atom.
        self.assertEqual(atom, ItemNode(atom.name))


def grounded_cond1(*args):
    print(args)
    return False

def grounded_cond2(*args):
    print(args)
    return True

import __main__

__main__.grounded_cond1 = grounded_cond1
__main__.grounded_cond2 = grounded_cond2


if __name__ == '__main__':
    unittest.main()

