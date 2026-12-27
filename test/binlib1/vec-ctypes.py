"""Use the libraries of linux-make-library.sh through dlopen."""
import ctypes
from ctypes import c_double, c_int32, c_int64, c_uint8, c_uint64, c_void_p

vec = ctypes.CDLL("out/lib/libvec.so")
vec.sum_bytes.argtypes, vec.sum_bytes.restype = [c_void_p, c_uint64], c_uint64
vec.fill_bytes.argtypes, vec.fill_bytes.restype = [c_void_p, c_uint64, c_uint8], c_uint64
vec.scale.argtypes, vec.scale.restype = [c_int32], c_int64
vec.answer.restype = c_int64
for function in (vec.root, vec.half):
    function.argtypes, function.restype = [c_double], c_double
vec.via_callback.argtypes, vec.via_callback.restype = [c_void_p, c_int64], c_int64

data = bytes(range(256)) * 5
assert vec.sum_bytes(data, len(data)) == sum(data)
buffer = ctypes.create_string_buffer(64)
assert vec.fill_bytes(buffer, 64, 0x1C3) == 64 and buffer.raw == b"\xc3" * 64
assert vec.scale(-(2 ** 31)) == -3 * 2 ** 31
assert vec.answer() == 42
assert vec.root(2.0) == 2.0 ** 0.5 and vec.half(3.0) == 1.5
callback = ctypes.CFUNCTYPE(c_int64, c_int64)(lambda value: value * value)
assert vec.via_callback(ctypes.cast(callback, c_void_p), -9) == 81

# Two libraries, each with its own code and data.
one, two = ctypes.CDLL("one/lib/libone.so.3"), ctypes.CDLL("two/lib/libtwo.so.3")
assert (one.which(), two.which(), one.which()) == (1, 2, 1)

names = ctypes.CDLL("names/lib/libnames.so")
assert [getattr(names, f"entry_{i}")() for i in range(60)] == [7 * i for i in range(60)]


def refused(exception, text, action):
    try:
        action()
    except exception as error:
        assert text in str(error), error
    else:
        raise AssertionError(f"not refused: {text}")


for hidden in ("sum-bytes", "calls", "entry_60", "factor"):
    refused(AttributeError, "undefined symbol", lambda: getattr(vec, hidden))
refused(OSError, "undefined symbol: no_such_function", lambda: ctypes.CDLL("absent/lib/libabsent.so"))
refused(OSError, "truncated.so", lambda: ctypes.CDLL("./truncated.so"))

libc = ctypes.CDLL(None)
libc.dlvsym.argtypes, libc.dlvsym.restype = [c_void_p, ctypes.c_char_p, ctypes.c_char_p], c_void_p
assert libc.dlvsym(vec._handle, b"half", b"VEC_1")
assert not libc.dlvsym(vec._handle, b"half", b"VEC_2")
