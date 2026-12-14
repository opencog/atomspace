# equivalence_value.pyx
#
# Python bindings for EquivalenceValue.
#
# A EquivalenceValue is a thread-safe container that groups Values into
# buckets. Two Values end up in the same bucket if they are equivalent
# according to the schema supplied at construction time. Each bucket
# is itself a UnisetValue.
#
from libcpp.memory cimport shared_ptr


def createEquivalenceValue(schema):
    """Create a EquivalenceValue using the given equivalence-relation schema.

    The schema must be an Atom, typically a LambdaLink of two arguments
    that evaluates to True when the two given Values are equivalent.

    Args:
        schema: An Atom specifying the equivalence relation.

    Returns:
        A new EquivalenceValue.
    """
    cdef shared_ptr[cEquivalenceValue] c_ptr
    c_ptr = c_createEquivalenceValue(_schema_handle(schema))
    cdef EquivalenceValue instance = EquivalenceValue.__new__(EquivalenceValue)
    instance.shared_ptr = <cValuePtr&>(c_ptr, c_ptr.get())
    return instance


cdef cHandle _schema_handle(schema):
    """Return the C++ Handle corresponding to a Python Atom schema."""
    if not isinstance(schema, Atom):
        raise TypeError(
            "The EquivalenceValue schema must be an Atom, got {0} instead"
            .format(type(schema).__name__))
    return <cHandle&>(<Atom>schema).shared_ptr


cdef class EquivalenceValue(UnisetValue):
    """A thread-safe container grouping Values into equivalence buckets.

    Items that are equivalent under the schema are collected into the
    same bucket; each bucket is a UnisetValue. Adding a VoidValue or an
    empty LinkValue closes the container and all of its buckets.

    Usage is as for UnisetValue: add() items, close() when done, and
    remove() to pull the buckets out of the container.
    """

    def __init__(self, schema):
        """Create a EquivalenceValue with the given equivalence-relation schema."""
        cdef shared_ptr[cEquivalenceValue] c_ptr
        c_ptr = c_createEquivalenceValue(_schema_handle(schema))
        self.shared_ptr = <cValuePtr&>(c_ptr, c_ptr.get())
