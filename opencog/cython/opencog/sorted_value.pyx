# sorted_value.pyx
#
# Python bindings for SortedValue.
#
# A SortedValue is a thread-safe container that maintains its Values in
# sorted order. The sort order is provided by the schema, an executable
# Atomese schema that takes a pair of Values and returns a crisp
# True/False, indicating the order.
#
from libcpp.memory cimport shared_ptr
from libcpp.vector cimport vector


def createSortedValue(arg):
    """Create a SortedValue.

    Args:
        arg: Either an Atom giving the sort schema, or a list of two
            atoms, [schema, source], in which case the container is
            filled from the given source.

    Returns:
        A new SortedValue.
    """
    cdef shared_ptr[cSortedValue] c_ptr = _create_sorted(arg)
    cdef SortedValue instance = SortedValue.__new__(SortedValue)
    instance.shared_ptr = <cValuePtr&>(c_ptr, c_ptr.get())
    return instance


cdef shared_ptr[cSortedValue] _create_sorted(arg):
    cdef vector[cHandle] handles

    # Single-atom form: the argument is the sort schema.
    if isinstance(arg, Atom):
        return c_createSortedValue_handle(<cHandle&>(<Atom>arg).shared_ptr)

    # Two-atom form: [schema, source].
    if isinstance(arg, list):
        if 2 != len(arg):
            raise TypeError(
                "The SortedValue list argument must contain exactly two "
                "atoms, got {0} instead".format(len(arg)))
        handles = atom_list_to_vector(arg)
        return c_createSortedValue_handleseq(handles)

    raise TypeError(
        "The SortedValue argument must be an Atom, or a list of two "
        "atoms, got {0} instead".format(type(arg).__name__))


cdef class SortedValue(UnisetValue):
    """A thread-safe container maintaining its Values in sorted order.

    The sort order is determined by the schema, an executable Atom
    schema that takes two Values and returns a crisp True/False.
    Optionally, a data source may be supplied as the second argument,
    in which case the container is filled from that source.

    Usage is as for UnisetValue: add() items, close() when done, and
    remove() to pull the sorted items out of the container.
    """

    def __init__(self, arg):
        """Create a SortedValue from a schema, or [schema, source]."""
        cdef shared_ptr[cSortedValue] c_ptr = _create_sorted(arg)
        self.shared_ptr = <cValuePtr&>(c_ptr, c_ptr.get())
