import tests.Harness
import Rich.Inspect

/-! Parity cases for `Rich.Inspect` (Python: tests/gen/inspect_cases.py).

The object descriptions below were printed by `python inspect_cases.py --lean` from the Python
objects of the test (what `dir()`, `getattr`, `inspect.signature` and `__doc__` give).
Attributes that the cases never show are described as `.value .none`, and the reprs that are
never shown have their addresses replaced by `0x0`. -/

namespace Tests.Parity.Inspect
open Rich

def objPoint : InspectObject := {
  title := "<class '__main__.Point'>"
  value := some (.raw "Point(x=1, y=2)")
  doc := some "A point in 2D space.\n\nPoints can be added and scaled.\n\n    Indented third paragraph        with a tab.\n"
  attributes := #[
    ("Inner", .callable { signature := .sig "(a, b=2)", kind := .class_, doc := some "Nested class.", repr := "<class '__main__.Point.Inner'>", qualname := "" }),
    ("__class__", .callable { signature := .sig "(x, y)", kind := .class_, doc := some "A point in 2D space.\n\nPoints can be added and scaled.\n\n    Indented third paragraph        with a tab.\n", repr := "<class '__main__.Point'>", qualname := "" }),
    ("__delattr__", .callable { signature := .sig "(name, /)", kind := .function, doc := some "Implement delattr(self, name).", repr := "<method-wrapper '__delattr__' of Point object at 0x0>", qualname := "" }),
    ("__dict__", .value (.dict #[(.str "x", .int (1)), (.str "y", .int (2)), (.str "label", .str "pppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppp"), (.str "tags", .list #[.int (0), .int (1), .int (2), .int (3), .int (4), .int (5), .int (6), .int (7), .int (8), .int (9), .int (10), .int (11), .int (12), .int (13), .int (14)]), (.str "weird", .raw "<Weird callable>")])),
    ("__dir__", .callable { signature := .sig "()", kind := .function, doc := some "Default dir() implementation.", repr := "<built-in method __dir__ of Point object at 0x0>", qualname := "" }),
    ("__doc__", .value (.str "A point in 2D space.\n\nPoints can be added and scaled.\n\n    Indented third paragraph        with a tab.\n")),
    ("__eq__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self==value.", repr := "<method-wrapper '__eq__' of Point object at 0x0>", qualname := "" }),
    ("__firstlineno__", .value (.int (17))),
    ("__format__", .callable { signature := .sig "(format_spec, /)", kind := .function, doc := some "Default object formatter.\n\nReturn str(self) if format_spec is empty. Raise TypeError otherwise.", repr := "<built-in method __format__ of Point object at 0x0>", qualname := "" }),
    ("__ge__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self>=value.", repr := "<method-wrapper '__ge__' of Point object at 0x0>", qualname := "" }),
    ("__getattribute__", .callable { signature := .sig "(name, /)", kind := .function, doc := some "Return getattr(self, name).", repr := "<method-wrapper '__getattribute__' of Point object at 0x0>", qualname := "" }),
    ("__getstate__", .callable { signature := .sig "()", kind := .function, doc := some "Helper for pickle.", repr := "<built-in method __getstate__ of Point object at 0x0>", qualname := "" }),
    ("__gt__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self>value.", repr := "<method-wrapper '__gt__' of Point object at 0x0>", qualname := "" }),
    ("__hash__", .callable { signature := .sig "()", kind := .function, doc := some "Return hash(self).", repr := "<method-wrapper '__hash__' of Point object at 0x0>", qualname := "" }),
    ("__init__", .callable { signature := .sig "(x, y)", kind := .function, doc := some "Initialize self.  See help(type(self)) for accurate signature.", repr := "<bound method Point.__init__ of Point(x=1, y=2)>", qualname := "" }),
    ("__init_subclass__", .callable { signature := .sig "()", kind := .function, doc := some "This method is called when a class is subclassed.\n\nThe default implementation does nothing. It may be\noverridden to extend subclasses.\n", repr := "<built-in method __init_subclass__ of type object at 0x0>", qualname := "" }),
    ("__le__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self<=value.", repr := "<method-wrapper '__le__' of Point object at 0x0>", qualname := "" }),
    ("__lt__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self<value.", repr := "<method-wrapper '__lt__' of Point object at 0x0>", qualname := "" }),
    ("__module__", .value (.str "__main__")),
    ("__ne__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self!=value.", repr := "<method-wrapper '__ne__' of Point object at 0x0>", qualname := "" }),
    ("__new__", .callable { signature := .sig "(*args, **kwargs)", kind := .function, doc := some "Create and return a new object.  See help(type) for accurate signature.", repr := "<built-in method __new__ of type object at 0x0>", qualname := "" }),
    ("__reduce__", .callable { signature := .sig "()", kind := .function, doc := some "Helper for pickle.", repr := "<built-in method __reduce__ of Point object at 0x0>", qualname := "" }),
    ("__reduce_ex__", .callable { signature := .sig "(protocol, /)", kind := .function, doc := some "Helper for pickle.", repr := "<built-in method __reduce_ex__ of Point object at 0x0>", qualname := "" }),
    ("__repr__", .callable { signature := .sig "()", kind := .function, doc := some "Return repr(self).", repr := "<bound method Point.__repr__ of Point(x=1, y=2)>", qualname := "" }),
    ("__setattr__", .callable { signature := .sig "(name, value, /)", kind := .function, doc := some "Implement setattr(self, name, value).", repr := "<method-wrapper '__setattr__' of Point object at 0x0>", qualname := "" }),
    ("__sizeof__", .callable { signature := .sig "()", kind := .function, doc := some "Size of object in memory, in bytes.", repr := "<built-in method __sizeof__ of Point object at 0x0>", qualname := "" }),
    ("__static_attributes__", .value (.tuple #[.str "label", .str "tags", .str "x", .str "y"])),
    ("__str__", .callable { signature := .sig "()", kind := .function, doc := some "Return str(self).", repr := "<method-wrapper '__str__' of Point object at 0x0>", qualname := "" }),
    ("__subclasshook__", .callable { signature := .sig "(object, /)", kind := .function, doc := some "Abstract classes can override this to customize issubclass().\n\nThis is invoked early on by abc.ABCMeta.__subclasscheck__().\nIt should return True, False or NotImplemented.  If it returns\nNotImplemented, the normal algorithm is used.  Otherwise, it\noverrides the normal algorithm (and the outcome is cached).\n", repr := "<built-in method __subclasshook__ of type object at 0x0>", qualname := "" }),
    ("__weakref__", .value (.none)),
    ("_helper", .callable { signature := .sig "()", kind := .function, doc := none, repr := "<bound method Point._helper of Point(x=1, y=2)>", qualname := "" }),
    ("_origin", .value (.tuple #[.int (0), .int (0)])),
    ("broken", .error "AttributeError('broken property')"),
    ("dims", .value (.int (2))),
    ("fetch", .callable { signature := .sig "(url: str, timeout=None)", kind := .asyncFunction, doc := some "Fetch something\nover two lines.", repr := "<bound method Point.fetch of Point(x=1, y=2)>", qualname := "" }),
    ("label", .value (.str "pppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppppp")),
    ("norm", .callable { signature := .sig "() -> float", kind := .function, doc := some "Distance from the origin.", repr := "<bound method Point.norm of Point(x=1, y=2)>", qualname := "" }),
    ("scale", .callable { signature := .sig "(factor: float = 1.0, *, inplace: bool = False) -> 'Point'", kind := .function, doc := some "Scale the point.\n\nReturns a new point unless inplace is set.\nLine two of paragraph two.", repr := "<bound method Point.scale of Point(x=1, y=2)>", qualname := "" }),
    ("tags", .value (.list #[.int (0), .int (1), .int (2), .int (3), .int (4), .int (5), .int (6), .int (7), .int (8), .int (9), .int (10), .int (11), .int (12), .int (13), .int (14)])),
    ("weird", .callable { signature := .unsupported, kind := .function, doc := some "A callable without a signature.", repr := "<Weird callable>", qualname := "" }),
    ("x", .value (.int (1))),
    ("y", .value (.int (2)))] }

def objShapeInstance : InspectObject := {
  title := "<class '__main__.Shape'>"
  value := some (.raw "Shape('sq')")
  doc := some "Shapes.\x07"
  attributes := #[
    ("__class__", .value .none),
    ("__delattr__", .value .none),
    ("__dict__", .value .none),
    ("__dir__", .value .none),
    ("__doc__", .value .none),
    ("__eq__", .value .none),
    ("__firstlineno__", .value .none),
    ("__format__", .value .none),
    ("__ge__", .value .none),
    ("__getattribute__", .value .none),
    ("__getstate__", .value .none),
    ("__gt__", .value .none),
    ("__hash__", .value .none),
    ("__init__", .value .none),
    ("__init_subclass__", .value .none),
    ("__le__", .value .none),
    ("__lt__", .value .none),
    ("__module__", .value .none),
    ("__ne__", .value .none),
    ("__new__", .value .none),
    ("__reduce__", .value .none),
    ("__reduce_ex__", .value .none),
    ("__repr__", .value .none),
    ("__setattr__", .value .none),
    ("__sizeof__", .value .none),
    ("__static_attributes__", .value .none),
    ("__str__", .value .none),
    ("__subclasshook__", .value .none),
    ("__weakref__", .value .none),
    ("area", .callable { signature := .sig "()", kind := .function, doc := none, repr := "<bound method Shape.area of Shape('sq')>", qualname := "" }),
    ("name", .value (.str "sq")),
    ("sides", .value (.int (0)))] }

def objShapeClass : InspectObject := {
  title := "<class '__main__.Shape'>"
  callable := some { signature := .sig "(name: str)", kind := .class_, doc := some "Shapes.\x07", repr := "<class '__main__.Shape'>", qualname := "Shape" }
  doc := some "Shapes.\x07"
  attributes := #[
    ("__class__", .value .none),
    ("__delattr__", .value .none),
    ("__dict__", .value .none),
    ("__dir__", .value .none),
    ("__doc__", .value .none),
    ("__eq__", .value .none),
    ("__firstlineno__", .value .none),
    ("__format__", .value .none),
    ("__ge__", .value .none),
    ("__getattribute__", .value .none),
    ("__getstate__", .value .none),
    ("__gt__", .value .none),
    ("__hash__", .value .none),
    ("__init__", .value .none),
    ("__init_subclass__", .value .none),
    ("__le__", .value .none),
    ("__lt__", .value .none),
    ("__module__", .value .none),
    ("__ne__", .value .none),
    ("__new__", .value .none),
    ("__reduce__", .value .none),
    ("__reduce_ex__", .value .none),
    ("__repr__", .value .none),
    ("__setattr__", .value .none),
    ("__sizeof__", .value .none),
    ("__static_attributes__", .value .none),
    ("__str__", .value .none),
    ("__subclasshook__", .value .none),
    ("__weakref__", .value .none),
    ("area", .callable { signature := .sig "(self)", kind := .function, doc := none, repr := "<function Shape.area at 0x0>", qualname := "" }),
    ("sides", .value (.int (0)))] }

def objFunction : InspectObject := {
  title := "<function describe_me at 0x0>"
  callable := some { signature := .sig "(a, b: int = 2, *args, c, **kwargs) -> None", kind := .function, doc := some "Module-level function.\n\nWith details.", repr := "<function describe_me at 0x0>", qualname := "describe_me" }
  doc := some "Module-level function.\n\nWith details."
  attributes := #[
    ("__annotate__", .value .none),
    ("__annotations__", .value .none),
    ("__builtins__", .value .none),
    ("__call__", .value .none),
    ("__class__", .value .none),
    ("__closure__", .value .none),
    ("__code__", .value .none),
    ("__defaults__", .value .none),
    ("__delattr__", .value .none),
    ("__dict__", .value .none),
    ("__dir__", .value .none),
    ("__doc__", .value .none),
    ("__eq__", .value .none),
    ("__format__", .value .none),
    ("__ge__", .value .none),
    ("__get__", .value .none),
    ("__getattribute__", .value .none),
    ("__getstate__", .value .none),
    ("__globals__", .value .none),
    ("__gt__", .value .none),
    ("__hash__", .value .none),
    ("__init__", .value .none),
    ("__init_subclass__", .value .none),
    ("__kwdefaults__", .value .none),
    ("__le__", .value .none),
    ("__lt__", .value .none),
    ("__module__", .value .none),
    ("__name__", .value .none),
    ("__ne__", .value .none),
    ("__new__", .value .none),
    ("__qualname__", .value .none),
    ("__reduce__", .value .none),
    ("__reduce_ex__", .value .none),
    ("__repr__", .value .none),
    ("__setattr__", .value .none),
    ("__sizeof__", .value .none),
    ("__str__", .value .none),
    ("__subclasshook__", .value .none),
    ("__type_params__", .value .none)] }

def objAsyncFunction : InspectObject := {
  title := "<function fetch_it at 0x0>"
  callable := some { signature := .sig "(url)", kind := .asyncFunction, doc := some "Async function.", repr := "<function fetch_it at 0x0>", qualname := "fetch_it" }
  doc := some "Async function."
  attributes := #[
    ("__annotate__", .value .none),
    ("__annotations__", .value .none),
    ("__builtins__", .value .none),
    ("__call__", .value .none),
    ("__class__", .value .none),
    ("__closure__", .value .none),
    ("__code__", .value .none),
    ("__defaults__", .value .none),
    ("__delattr__", .value .none),
    ("__dict__", .value .none),
    ("__dir__", .value .none),
    ("__doc__", .value .none),
    ("__eq__", .value .none),
    ("__format__", .value .none),
    ("__ge__", .value .none),
    ("__get__", .value .none),
    ("__getattribute__", .value .none),
    ("__getstate__", .value .none),
    ("__globals__", .value .none),
    ("__gt__", .value .none),
    ("__hash__", .value .none),
    ("__init__", .value .none),
    ("__init_subclass__", .value .none),
    ("__kwdefaults__", .value .none),
    ("__le__", .value .none),
    ("__lt__", .value .none),
    ("__module__", .value .none),
    ("__name__", .value .none),
    ("__ne__", .value .none),
    ("__new__", .value .none),
    ("__qualname__", .value .none),
    ("__reduce__", .value .none),
    ("__reduce_ex__", .value .none),
    ("__repr__", .value .none),
    ("__setattr__", .value .none),
    ("__sizeof__", .value .none),
    ("__str__", .value .none),
    ("__subclasshook__", .value .none),
    ("__type_params__", .value .none)] }

def objRange : InspectObject := {
  title := "<class 'range'>"
  callable := some { signature := .unknown, kind := .class_, doc := some "range(stop) -> range object\nrange(start, stop[, step]) -> range object\n\nReturn an object that produces a sequence of integers from start (inclusive)\nto stop (exclusive) by step.  range(i, j) produces i, i+1, i+2, ..., j-1.\nstart defaults to 0, and stop is omitted!  range(4) produces 0, 1, 2, 3.\nThese are exactly the valid indices for a list of 4 elements.\nWhen step is given, it specifies the increment (or decrement).", repr := "<class 'range'>", qualname := "range" }
  doc := some "range(stop) -> range object\nrange(start, stop[, step]) -> range object\n\nReturn an object that produces a sequence of integers from start (inclusive)\nto stop (exclusive) by step.  range(i, j) produces i, i+1, i+2, ..., j-1.\nstart defaults to 0, and stop is omitted!  range(4) produces 0, 1, 2, 3.\nThese are exactly the valid indices for a list of 4 elements.\nWhen step is given, it specifies the increment (or decrement)."
  attributes := #[
    ("__bool__", .value .none),
    ("__class__", .value .none),
    ("__contains__", .value .none),
    ("__delattr__", .value .none),
    ("__dir__", .value .none),
    ("__doc__", .value .none),
    ("__eq__", .value .none),
    ("__format__", .value .none),
    ("__ge__", .value .none),
    ("__getattribute__", .value .none),
    ("__getitem__", .value .none),
    ("__getstate__", .value .none),
    ("__gt__", .value .none),
    ("__hash__", .value .none),
    ("__init__", .value .none),
    ("__init_subclass__", .value .none),
    ("__iter__", .value .none),
    ("__le__", .value .none),
    ("__len__", .value .none),
    ("__lt__", .value .none),
    ("__ne__", .value .none),
    ("__new__", .value .none),
    ("__reduce__", .value .none),
    ("__reduce_ex__", .value .none),
    ("__repr__", .value .none),
    ("__reversed__", .value .none),
    ("__setattr__", .value .none),
    ("__sizeof__", .value .none),
    ("__str__", .value .none),
    ("__subclasshook__", .value .none),
    ("count", .callable { signature := .sig "(self, object, /)", kind := .function, doc := some "rangeobject.count(value) -> integer -- return number of occurrences of value", repr := "<method 'count' of 'range' objects>", qualname := "" }),
    ("index", .callable { signature := .sig "(self, object, /)", kind := .function, doc := some "rangeobject.index(value) -> integer -- return index of value.\nRaise ValueError if the value is not present.", repr := "<method 'index' of 'range' objects>", qualname := "" }),
    ("start", .value (.raw "<member 'start' of 'range' objects>")),
    ("step", .value (.raw "<member 'step' of 'range' objects>")),
    ("stop", .value (.raw "<member 'stop' of 'range' objects>"))] }

def objInt : InspectObject := {
  title := "<class 'int'>"
  value := some (.int (42))
  doc := some "int([x]) -> integer\nint(x, base=10) -> integer\n\nConvert a number or string to an integer, or return 0 if no arguments\nare given.  If x is a number, return x.__int__().  For floating-point\nnumbers, this truncates towards zero.\n\nIf x is not a number or if base is given, then x must be a string,\nbytes, or bytearray instance representing an integer literal in the\ngiven base.  The literal can be preceded by '+' or '-' and be surrounded\nby whitespace.  The base defaults to 10.  Valid bases are 0 and 2-36.\nBase 0 means to interpret the base from the string as an integer\niteral.\n>>> int('0b100', base=0)\n4"
  attributes := #[
    ("__abs__", .value .none),
    ("__add__", .value .none),
    ("__and__", .value .none),
    ("__bool__", .value .none),
    ("__ceil__", .value .none),
    ("__class__", .value .none),
    ("__delattr__", .value .none),
    ("__dir__", .value .none),
    ("__divmod__", .value .none),
    ("__doc__", .value .none),
    ("__eq__", .value .none),
    ("__float__", .value .none),
    ("__floor__", .value .none),
    ("__floordiv__", .value .none),
    ("__format__", .value .none),
    ("__ge__", .value .none),
    ("__getattribute__", .value .none),
    ("__getnewargs__", .value .none),
    ("__getstate__", .value .none),
    ("__gt__", .value .none),
    ("__hash__", .value .none),
    ("__index__", .value .none),
    ("__init__", .value .none),
    ("__init_subclass__", .value .none),
    ("__int__", .value .none),
    ("__invert__", .value .none),
    ("__le__", .value .none),
    ("__lshift__", .value .none),
    ("__lt__", .value .none),
    ("__mod__", .value .none),
    ("__mul__", .value .none),
    ("__ne__", .value .none),
    ("__neg__", .value .none),
    ("__new__", .value .none),
    ("__or__", .value .none),
    ("__pos__", .value .none),
    ("__pow__", .value .none),
    ("__radd__", .value .none),
    ("__rand__", .value .none),
    ("__rdivmod__", .value .none),
    ("__reduce__", .value .none),
    ("__reduce_ex__", .value .none),
    ("__repr__", .value .none),
    ("__rfloordiv__", .value .none),
    ("__rlshift__", .value .none),
    ("__rmod__", .value .none),
    ("__rmul__", .value .none),
    ("__ror__", .value .none),
    ("__round__", .value .none),
    ("__rpow__", .value .none),
    ("__rrshift__", .value .none),
    ("__rshift__", .value .none),
    ("__rsub__", .value .none),
    ("__rtruediv__", .value .none),
    ("__rxor__", .value .none),
    ("__setattr__", .value .none),
    ("__sizeof__", .value .none),
    ("__str__", .value .none),
    ("__sub__", .value .none),
    ("__subclasshook__", .value .none),
    ("__truediv__", .value .none),
    ("__trunc__", .value .none),
    ("__xor__", .value .none),
    ("as_integer_ratio", .callable { signature := .sig "()", kind := .function, doc := some "Return a pair of integers, whose ratio is equal to the original int.\n\nThe ratio is in lowest terms and has a positive denominator.\n\n>>> (10).as_integer_ratio()\n(10, 1)\n>>> (-10).as_integer_ratio()\n(-10, 1)\n>>> (0).as_integer_ratio()\n(0, 1)", repr := "<built-in method as_integer_ratio of int object at 0x0>", qualname := "" }),
    ("bit_count", .callable { signature := .sig "()", kind := .function, doc := some "Number of ones in the binary representation of the absolute value of self.\n\nAlso known as the population count.\n\n>>> bin(13)\n'0b1101'\n>>> (13).bit_count()\n3", repr := "<built-in method bit_count of int object at 0x0>", qualname := "" }),
    ("bit_length", .callable { signature := .sig "()", kind := .function, doc := some "Number of bits necessary to represent self in binary.\n\n>>> bin(37)\n'0b100101'\n>>> (37).bit_length()\n6", repr := "<built-in method bit_length of int object at 0x0>", qualname := "" }),
    ("conjugate", .callable { signature := .sig "()", kind := .function, doc := some "Returns self, the complex conjugate of any int.", repr := "<built-in method conjugate of int object at 0x0>", qualname := "" }),
    ("denominator", .value (.int (1))),
    ("from_bytes", .callable { signature := .sig "(bytes, byteorder='big', *, signed=False)", kind := .function, doc := some "Return the integer represented by the given array of bytes.\n\n  bytes\n    Holds the array of bytes to convert.  The argument must either\n    support the buffer protocol or be an iterable object producing\n    bytes.  Bytes and bytearray are examples of built-in objects that\n    support the buffer protocol.\n  byteorder\n    The byte order used to represent the integer.  If byteorder is\n    'big', the most significant byte is at the beginning of the byte\n    array.  If byteorder is 'little', the most significant byte is at\n    the end of the byte array.  To request the native byte order of\n    the host system, use sys.byteorder as the byte order value.\n    Default is to use 'big'.\n  signed\n    Indicates whether two's complement is used to represent the\n    integer.", repr := "<built-in method from_bytes of type object at 0x0>", qualname := "" }),
    ("imag", .value (.int (0))),
    ("is_integer", .callable { signature := .sig "()", kind := .function, doc := some "Returns True. Exists for duck type compatibility with float.is_integer.", repr := "<built-in method is_integer of int object at 0x0>", qualname := "" }),
    ("numerator", .value (.int (42))),
    ("real", .value (.int (42))),
    ("to_bytes", .callable { signature := .sig "(length=1, byteorder='big', *, signed=False)", kind := .function, doc := some "Return an array of bytes representing an integer.\n\n  length\n    Length of bytes object to use.  An OverflowError is raised if\n    the integer is not representable with the given number of bytes.\n    Default is length 1.\n  byteorder\n    The byte order used to represent the integer.  If byteorder is\n    'big', the most significant byte is at the beginning of the byte\n    array.  If byteorder is 'little', the most significant byte is at\n    the end of the byte array.  To request the native byte order of\n    the host system, use sys.byteorder as the byte order value.\n    Default is to use 'big'.\n  signed\n    Determines whether two's complement is used to represent the\n    integer.  If signed is False and a negative integer is given,\n    an OverflowError is raised.", repr := "<built-in method to_bytes of int object at 0x0>", qualname := "" })] }

def objEmpty : InspectObject := {
  title := "<class '__main__.Empty'>"
  value := some (.raw "Empty()")
  doc := none
  attributes := #[
    ("__class__", .callable { signature := .sig "()", kind := .class_, doc := none, repr := "<class '__main__.Empty'>", qualname := "" }),
    ("__delattr__", .callable { signature := .sig "(name, /)", kind := .function, doc := some "Implement delattr(self, name).", repr := "<method-wrapper '__delattr__' of Empty object at 0x0>", qualname := "" }),
    ("__dir__", .callable { signature := .sig "()", kind := .function, doc := some "Default dir() implementation.", repr := "<built-in method __dir__ of Empty object at 0x0>", qualname := "" }),
    ("__doc__", .value (.none)),
    ("__eq__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self==value.", repr := "<method-wrapper '__eq__' of Empty object at 0x0>", qualname := "" }),
    ("__firstlineno__", .value (.int (92))),
    ("__format__", .callable { signature := .sig "(format_spec, /)", kind := .function, doc := some "Default object formatter.\n\nReturn str(self) if format_spec is empty. Raise TypeError otherwise.", repr := "<built-in method __format__ of Empty object at 0x0>", qualname := "" }),
    ("__ge__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self>=value.", repr := "<method-wrapper '__ge__' of Empty object at 0x0>", qualname := "" }),
    ("__getattribute__", .callable { signature := .sig "(name, /)", kind := .function, doc := some "Return getattr(self, name).", repr := "<method-wrapper '__getattribute__' of Empty object at 0x0>", qualname := "" }),
    ("__getstate__", .callable { signature := .sig "()", kind := .function, doc := some "Helper for pickle.", repr := "<built-in method __getstate__ of Empty object at 0x0>", qualname := "" }),
    ("__gt__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self>value.", repr := "<method-wrapper '__gt__' of Empty object at 0x0>", qualname := "" }),
    ("__hash__", .callable { signature := .sig "()", kind := .function, doc := some "Return hash(self).", repr := "<method-wrapper '__hash__' of Empty object at 0x0>", qualname := "" }),
    ("__init__", .callable { signature := .sig "(*args, **kwargs)", kind := .function, doc := some "Initialize self.  See help(type(self)) for accurate signature.", repr := "<method-wrapper '__init__' of Empty object at 0x0>", qualname := "" }),
    ("__init_subclass__", .callable { signature := .sig "()", kind := .function, doc := some "This method is called when a class is subclassed.\n\nThe default implementation does nothing. It may be\noverridden to extend subclasses.\n", repr := "<built-in method __init_subclass__ of type object at 0x0>", qualname := "" }),
    ("__le__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self<=value.", repr := "<method-wrapper '__le__' of Empty object at 0x0>", qualname := "" }),
    ("__lt__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self<value.", repr := "<method-wrapper '__lt__' of Empty object at 0x0>", qualname := "" }),
    ("__module__", .value (.str "__main__")),
    ("__ne__", .callable { signature := .sig "(value, /)", kind := .function, doc := some "Return self!=value.", repr := "<method-wrapper '__ne__' of Empty object at 0x0>", qualname := "" }),
    ("__new__", .callable { signature := .sig "(*args, **kwargs)", kind := .function, doc := some "Create and return a new object.  See help(type) for accurate signature.", repr := "<built-in method __new__ of type object at 0x0>", qualname := "" }),
    ("__reduce__", .callable { signature := .sig "()", kind := .function, doc := some "Helper for pickle.", repr := "<built-in method __reduce__ of Empty object at 0x0>", qualname := "" }),
    ("__reduce_ex__", .callable { signature := .sig "(protocol, /)", kind := .function, doc := some "Helper for pickle.", repr := "<built-in method __reduce_ex__ of Empty object at 0x0>", qualname := "" }),
    ("__repr__", .callable { signature := .sig "()", kind := .function, doc := some "Return repr(self).", repr := "<bound method Empty.__repr__ of Empty()>", qualname := "" }),
    ("__setattr__", .callable { signature := .sig "(name, value, /)", kind := .function, doc := some "Implement setattr(self, name, value).", repr := "<method-wrapper '__setattr__' of Empty object at 0x0>", qualname := "" }),
    ("__sizeof__", .callable { signature := .sig "()", kind := .function, doc := some "Size of object in memory, in bytes.", repr := "<built-in method __sizeof__ of Empty object at 0x0>", qualname := "" }),
    ("__slots__", .value (.tuple #[])),
    ("__static_attributes__", .value (.tuple #[])),
    ("__str__", .callable { signature := .sig "()", kind := .function, doc := some "Return str(self).", repr := "<method-wrapper '__str__' of Empty object at 0x0>", qualname := "" }),
    ("__subclasshook__", .callable { signature := .sig "(object, /)", kind := .function, doc := some "Abstract classes can override this to customize issubclass().\n\nThis is invoked early on by abc.ABCMeta.__subclasscheck__().\nIt should return True, False or NotImplemented.  If it returns\nNotImplemented, the normal algorithm is used.  Otherwise, it\noverrides the normal algorithm (and the outcome is cached).\n", repr := "<built-in method __subclasshook__ of type object at 0x0>", qualname := "" })] }

def objNone : InspectObject := {
  title := "<class 'NoneType'>"
  value := some (.none)
  doc := some "The type of the None singleton."
  attributes := #[
    ("__bool__", .value .none),
    ("__class__", .value .none),
    ("__delattr__", .value .none),
    ("__dir__", .value .none),
    ("__doc__", .value .none),
    ("__eq__", .value .none),
    ("__format__", .value .none),
    ("__ge__", .value .none),
    ("__getattribute__", .value .none),
    ("__getstate__", .value .none),
    ("__gt__", .value .none),
    ("__hash__", .value .none),
    ("__init__", .value .none),
    ("__init_subclass__", .value .none),
    ("__le__", .value .none),
    ("__lt__", .value .none),
    ("__ne__", .value .none),
    ("__new__", .value .none),
    ("__reduce__", .value .none),
    ("__reduce_ex__", .value .none),
    ("__repr__", .value .none),
    ("__setattr__", .value .none),
    ("__sizeof__", .value .none),
    ("__str__", .value .none),
    ("__subclasshook__", .value .none)] }

def cases : Array Case := #[
  { name := "inspect_instance_default", width := 100, run := fun c => do
      c.print (Inspect.new objPoint (all := false)) },
  { name := "inspect_methods", width := 100, run := fun c => do
      c.print (Inspect.new objPoint (all := false) (methods := true)) },
  { name := "inspect_private", width := 100, run := fun c => do
      c.print (Inspect.new objPoint (all := false) (private_ := true)) },
  { name := "inspect_all", width := 110, run := fun c => do
      c.print (Inspect.new objPoint) },
  { name := "inspect_help", width := 100, run := fun c => do
      c.print (Inspect.new objPoint (all := false) (help := true) (methods := true)) },
  { name := "inspect_no_docs", width := 100, run := fun c => do
      c.print (Inspect.new objPoint (all := false) (docs := false) (methods := true) (value := false)) },
  { name := "inspect_no_sort", width := 100, run := fun c => do
      c.print (Inspect.new objPoint (all := false) (sort := false) (methods := true) (private_ := true)) },
  { name := "inspect_title", width := 100, run := fun c => do
      c.print (Inspect.new objPoint (all := false) (title := some "[bold magenta]Custom[/] title"))
      c.print (Inspect.new objShapeInstance (all := false) (title := some "")) },
  { name := "inspect_class", width := 100, run := fun c => do
      c.print (Inspect.new objShapeClass (all := false) (methods := true))
      c.print (Inspect.new objShapeClass (all := false)) },
  { name := "inspect_function", width := 100, run := fun c => do
      c.print (Inspect.new objFunction (all := false) (title := some "describe_me"))
      c.print (Inspect.new objFunction (all := false) (title := some "describe_me") (help := true))
      c.print (Inspect.new objAsyncFunction (all := false) (title := some "fetch_it")) },
  { name := "inspect_builtin", width := 100, run := fun c => do
      c.print (Inspect.new objRange (all := false) (methods := true))
      c.print (Inspect.new objInt (all := false)) },
  { name := "inspect_empty", width := 60, run := fun c => do
      c.print (Inspect.new objEmpty (all := false))
      c.print (Inspect.new objEmpty (all := false) (dunder := true) (methods := true))
      c.print (Inspect.new objNone (all := false) (docs := false)) },
  { name := "inspect_narrow", width := 50, run := fun c => do
      Rich.inspect objPoint (console := some c) (methods := true) (help := true) }
]

end Tests.Parity.Inspect
