"""PE32+ subsystem and resource metadata for prebuilt Win64 application runtimes."""

import struct


def _align(value, alignment):
    return (value + alignment - 1) & -alignment


def _version_block(name, value, children=(), text=False):
    header = struct.pack("<HHH", 0, len(value) // 2 if text else len(value), int(text))
    block = header + (name + "\0").encode("utf-16le")
    if value:
        block += bytes(-len(block) % 4) + value
    for child in children:
        block += bytes(-len(block) % 4) + child
    return struct.pack("<H", len(block)) + block[2:]


def _version_info(name, version):
    parts = [int(value) for value in version.split(".")]
    if len(parts) != 3 or any(not 0 <= value <= 65535 for value in parts):
        raise ValueError("Windows version must have three components between 0 and 65535")
    major, minor, patch = parts
    fixed = struct.pack("<13I", 0xFEEF04BD, 0x10000, major << 16 | minor, patch << 16,
                        major << 16 | minor, patch << 16, 0x3F, 0, 0x40004, 1, 0, 0, 0)
    fields = [_version_block(key, (value + "\0").encode("utf-16le"), text=True)
              for key, value in (("FileVersion", version), ("ProductName", name),
                                 ("ProductVersion", version))]
    table = _version_block("040904b0", b"", fields, text=True)
    strings = _version_block("StringFileInfo", b"", [table], text=True)
    translation = _version_block("Translation", struct.pack("<HH", 0x409, 1200))
    variables = _version_block("VarFileInfo", b"", [translation], text=True)
    return _version_block("VS_VERSION_INFO", fixed, [strings, variables])


def _icon_resources(icon):
    if len(icon) < 6:
        raise ValueError("truncated ICO header")
    reserved, kind, count = struct.unpack_from("<HHH", icon)
    end = 6 + 16 * count
    if reserved or kind != 1 or count == 0 or end > len(icon):
        raise ValueError("invalid ICO header")
    group = bytearray(icon[:6])
    images = {}
    for index in range(count):
        offset = 6 + 16 * index
        size, start = struct.unpack_from("<II", icon, offset + 8)
        if size == 0 or start < end or start + size > len(icon):
            raise ValueError("invalid ICO image range")
        number = index + 1
        group.extend(icon[offset:offset + 12] + struct.pack("<H", number))
        images[number] = icon[start:start + size]
    return {3: images, 14: {1: bytes(group)}}


def _resource_directory(resources, rva):
    section = bytearray()

    def directory(items):
        start = len(section)
        section.extend(struct.pack("<IIHHHH", 0, 0, 0, 0, 0, len(items)))
        table = len(section)
        section.extend(bytes(8 * len(items)))
        for index, (number, value) in enumerate(sorted(items.items())):
            pointer = 0x80000000 | directory(value) if isinstance(value, dict) else leaf(value)
            struct.pack_into("<II", section, table + 8 * index, number, pointer)
        return start

    def leaf(data):
        section.extend(bytes(-len(section) % 4))
        offset = len(section)
        section.extend(struct.pack("<IIII", rva + offset + 16, len(data), 0, 0))
        section.extend(data)
        section.extend(bytes(-len(section) % 4))
        return offset

    directory({kind: {number: {0x409: data} for number, data in entries.items()}
               for kind, entries in resources.items()})
    return section


def windows_metadata(runtime, subsystem, name, version, icon=None):
    """Return a PE with one new read-only resource section and adjusted headers."""
    if len(runtime) < 64 or runtime[:2] != b"MZ":
        raise ValueError("application runtime is not a Windows executable")
    pe, = struct.unpack_from("<I", runtime, 60)
    if pe < 64 or pe + 24 > len(runtime) or runtime[pe:pe + 4] != b"PE\0\0":
        raise ValueError("invalid PE signature")
    machine, count = struct.unpack_from("<HH", runtime, pe + 4)
    optional_size, flags = struct.unpack_from("<HH", runtime, pe + 20)
    optional = pe + 24
    sections = optional + optional_size
    new_header = sections + 40 * count
    if (machine != 0x8664 or not flags & 2 or flags & 0x2000 or not count
            or optional_size < 152 or new_header + 40 > len(runtime)
            or struct.unpack_from("<H", runtime, optional)[0] != 0x20B):
        raise ValueError("application runtime must be an AMD64 PE32+ executable")
    section_align, file_align = struct.unpack_from("<II", runtime, optional + 32)
    image_size, headers_size = struct.unpack_from("<II", runtime, optional + 56)
    directories, = struct.unpack_from("<I", runtime, optional + 108)
    resource_dir = optional + 112 + 8 * 2
    certificate_dir = optional + 112 + 8 * 4
    if (directories < 5 or section_align == 0 or section_align & (section_align - 1)
            or file_align == 0 or file_align & (file_align - 1)
            or new_header + 40 > headers_size or headers_size > len(runtime)
            or any(runtime[new_header:new_header + 40])):
        raise ValueError("PE headers have no room for an application resource section")
    if any(runtime[resource_dir:resource_dir + 8]) or any(runtime[certificate_dir:certificate_dir + 8]):
        raise ValueError("Windows application runtime must be unsigned and have an empty resource directory")
    image_end = image_size
    for index in range(count):
        size, rva, raw_size, raw = struct.unpack_from("<IIII", runtime, sections + 40 * index + 8)
        if raw_size and (raw < headers_size or raw + raw_size > len(runtime)):
            raise ValueError("invalid PE section range")
        image_end = max(image_end, rva + max(size, raw_size))
    resources = {16: {1: _version_info(name, version)}}
    if icon is not None:
        resources.update(_icon_resources(icon))
    rva = _align(image_end, section_align)
    data = _resource_directory(resources, rva)
    raw = _align(len(runtime), file_align)
    raw_size = _align(len(data), file_align)
    patched = bytearray(runtime)
    struct.pack_into("<H", patched, pe + 6, count + 1)
    initialized_size, = struct.unpack_from("<I", runtime, optional + 8)
    struct.pack_into("<I", patched, optional + 8, initialized_size + raw_size)
    struct.pack_into("<I", patched, optional + 56, _align(rva + len(data), section_align))
    struct.pack_into("<I", patched, optional + 64, 0)  # Stale optional PE checksum.
    struct.pack_into("<H", patched, optional + 68, {"console": 3, "gui": 2}[subsystem])
    struct.pack_into("<II", patched, resource_dir, rva, len(data))
    struct.pack_into("<8sIIIIIIHHI", patched, new_header, b".rsrc", len(data),
                     rva, raw_size, raw, 0, 0, 0, 0, 0x40000040)
    patched.extend(bytes(raw - len(patched)))
    patched.extend(data)
    patched.extend(bytes(raw_size - len(data)))
    return bytes(patched)
