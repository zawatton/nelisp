"""Call the library of test/embed-lib.el with ctypes.  Argument: the .so file."""
import ctypes as c
import sys


class Union(c.Union):
    _fields_ = [("integer", c.c_int64), ("real", c.c_double)]


class Value(c.Structure):
    _fields_ = [("type", c.c_int64), ("u", Union), ("data", c.c_void_p), ("size", c.c_size_t)]


lib = c.CDLL(sys.argv[1])
lib.emb_call.argtypes = [c.c_char_p, c.POINTER(Value), c.c_size_t, c.POINTER(Value)]
lib.emb_last_error.restype = c.c_char_p
CALLBACK = c.CFUNCTYPE(c.c_int, c.c_void_p, c.POINTER(Value), c.c_size_t, c.POINTER(Value))


def call(name, *args):
    array, result = (Value * len(args))(*args), Value()
    status = lib.emb_call(name.encode(), array, len(args), c.byref(result))
    if status:
        return status, lib.emb_last_error().decode()
    if result.type == 4:
        answer = c.string_at(result.data, result.size).decode()
    elif result.type == 3:
        answer = result.u.real
    else:
        answer = result.u.integer
    lib.emb_free(c.byref(result))
    return answer


def integer(i):
    return Value(2, Union(integer=i))


@CALLBACK
def triple(user, args, count, result):
    result[0] = integer(3 * args[0].u.integer)
    return 0


assert lib.emb_init(None) == 0, lib.emb_last_error()
assert call("emb-add", integer(40), integer(2)) == 42
text = c.create_string_buffer("wörld".encode())
assert call("emb-greet", Value(4, Union(), c.cast(text, c.c_void_p), len(text.value))) == "héllo, wörld"
assert call("emb-half", Value(3, Union(real=5.0))) == 2.5
assert call("emb-wrong")[0] == 1
function = Value(8, Union(integer=c.cast(triple, c.c_void_p).value))
assert call("emb-apply", function, integer(5)) == 16
assert call("emb-environment", Value(4, Union(), c.cast(c.create_string_buffer(b"HOME"), c.c_void_p), 4))
assert lib.emb_shutdown() == 0
print("ctypes test: 0 failures")
