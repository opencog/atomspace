cdef class BoolValue(Value):
    @staticmethod
    cdef vector[bool] list_of_bool_to_vector(list python_list)

    @staticmethod
    cdef list vector_of_bool_to_list(const vector[bool]* cpp_vector)


cdef class FloatValue(Value):
    @staticmethod
    cdef vector[double] list_of_doubles_to_vector(list python_list)

    @staticmethod
    cdef list vector_of_doubles_to_list(const vector[double]* cpp_vector)


cdef class StringValue(Value):
    @staticmethod
    cdef vector[string] list_of_strings_to_vector(list python_list)

    @staticmethod
    cdef list vector_of_strings_to_list(const vector[string]* cpp_vector)


cdef class LinkValue(Value):
    @staticmethod
    cdef vector[cValuePtr] list_of_values_to_vector(list python_list)

    @staticmethod
    cdef list vector_of_values_to_list(const vector[cValuePtr]* cpp_vector)


cdef class QueueValue(Value):
    @staticmethod
    cdef vector[cValuePtr] list_of_values_to_vector(list python_list)

    @staticmethod
    cdef list vector_of_values_to_list(const vector[cValuePtr]* cpp_vector)


cdef class UnisetValue(Value):
    @staticmethod
    cdef vector[cValuePtr] list_of_values_to_vector(list python_list)

    @staticmethod
    cdef list vector_of_values_to_list(const vector[cValuePtr]* cpp_vector)


cdef class EquivalenceValue(UnisetValue):
    pass


cdef class GroupByValue(UnisetValue):
    pass


cdef class SortedValue(UnisetValue):
    pass


cdef class VoidValue(Value):
    pass
