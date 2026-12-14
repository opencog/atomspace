# group_by_value.pyx
#
# Python bindings for GroupByValue.
#
# A GroupByValue is a thread-safe container that groups Values into
# buckets according to a unary key function. Two Values end up in the
# same bucket if the Values returned by the key function for them are
# equal. Each bucket is itself a UnisetValue.
#
from libcpp.memory cimport shared_ptr


def createGroupByValue(schema):
    """Create a GroupByValue using the given key-function schema.

    The schema must be an Atom, typically a LambdaLink of one argument
    that evaluates to the grouping key Value for a given item.

    Args:
        schema: An Atom specifying the unary key function.

    Returns:
        A new GroupByValue.
    """
    cdef shared_ptr[cGroupByValue] c_ptr
    c_ptr = c_createGroupByValue(_groupby_schema_handle(schema))
    cdef GroupByValue instance = GroupByValue.__new__(GroupByValue)
    instance.shared_ptr = <cValuePtr&>(c_ptr, c_ptr.get())
    return instance


cdef cHandle _groupby_schema_handle(schema):
    """Return the C++ Handle corresponding to a Python Atom schema."""
    if not isinstance(schema, Atom):
        raise TypeError(
            "The GroupByValue schema must be an Atom, got {0} instead"
            .format(type(schema).__name__))
    return <cHandle&>(<Atom>schema).shared_ptr


cdef class GroupByValue(UnisetValue):
    """A thread-safe container grouping Values into key buckets.

    Items are collected into the bucket for the Value returned by the
    key schema; items with equal keys share a bucket. Each bucket is
    a UnisetValue. Adding a VoidValue or an empty LinkValue closes the
    container and all of its buckets.

    Usage is as for UnisetValue: add() items, close() when done, and
    remove() to pull the buckets out of the container.
    """

    def __init__(self, schema):
        """Create a GroupByValue with the given key-function schema."""
        cdef shared_ptr[cGroupByValue] c_ptr
        c_ptr = c_createGroupByValue(_groupby_schema_handle(schema))
        self.shared_ptr = <cValuePtr&>(c_ptr, c_ptr.get())
