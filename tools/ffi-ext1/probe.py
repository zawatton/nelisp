#!/usr/bin/env python3
"""Run F0 probes from the repository root with two standalone readers."""

import argparse
import base64
import hashlib
import os
from pathlib import Path
import re
import subprocess
import tempfile
from xml.sax.saxutils import escape

CASES = {
    "xml": (
        "libxml2.so",
        "xmlReadMemory htmlReadMemory xmlDocGetRootElement xmlFreeDoc xmlCleanupParser",
    ),
    "tls": (
        "libgnutls.so",
        "gnutls_check_version gnutls_global_init gnutls_global_deinit gnutls_init gnutls_deinit "
        "gnutls_handshake gnutls_record_recv gnutls_record_send "
        "gnutls_certificate_allocate_credentials gnutls_certificate_free_credentials "
        "gnutls_credentials_set gnutls_priority_set_direct gnutls_global_set_log_function "
        "gnutls_global_set_audit_log_function",
    ),
    "svg": (
        "librsvg-2.so",
        "rsvg_handle_new rsvg_handle_write rsvg_handle_close rsvg_handle_set_dpi_x_y "
        "rsvg_handle_get_intrinsic_size_in_pixels rsvg_handle_new_from_stream_sync "
        "rsvg_handle_get_geometry_for_layer rsvg_handle_get_intrinsic_dimensions "
        "rsvg_handle_get_pixbuf g_object_unref",
    ),
    "png": (
        "libpng16.so",
        "png_sig_cmp png_get_libpng_ver png_get_io_ptr png_get_IHDR png_create_read_struct "
        "png_create_info_struct png_destroy_read_struct png_set_read_fn png_read_info png_read_image "
        "png_set_gamma png_set_longjmp_fn",
    ),
    "jpeg": (
        "libjpeg.so",
        "jpeg_std_error jpeg_CreateDecompress jpeg_mem_src jpeg_read_header jpeg_start_decompress "
        "jpeg_read_scanlines jpeg_finish_decompress jpeg_destroy_decompress jpeg_resync_to_restart",
    ),
    "webp": (
        "libwebp.so",
        "WebPGetInfo WebPDecodeRGBAInto WebPGetFeaturesInternal WebPDecodeRGBA WebPFree",
    ),
    "webp-demux": (
        "libwebpdemux.so",
        "WebPDemuxInternal WebPDemuxGetI WebPDemuxGetFrame WebPDemuxReleaseIterator WebPDemuxDelete "
        "WebPAnimDecoderNewInternal WebPAnimDecoderGetInfo WebPAnimDecoderGetNext "
        "WebPAnimDecoderDelete",
    ),
    "gif": (
        "libgif.so",
        "DGifOpen DGifOpenFileName DGifSlurp DGifCloseFile DGifSavedExtensionToGCB",
    ),
    "zlib": (
        "libz.so",
        "zlibVersion inflateInit2_ inflate inflateEnd",
    ),
    "sqlite": (
        "libsqlite3.so",
        "sqlite3_open_v2 sqlite3_prepare_v2 sqlite3_bind_double sqlite3_column_double sqlite3_step "
        "sqlite3_finalize sqlite3_close sqlite3_exec sqlite3_mprintf",
    ),
    "tree-sitter": (
        "libtree-sitter.so",
        "ts_parser_new ts_parser_set_language ts_parser_parse ts_parser_delete ts_tree_root_node "
        "ts_node_child ts_node_start_point ts_query_new ts_query_cursor_exec",
    ),
    "harfbuzz": (
        "libharfbuzz.so",
        "hb_buffer_create hb_buffer_add_utf8 hb_buffer_guess_segment_properties "
        "hb_buffer_get_glyph_infos hb_buffer_destroy hb_font_get_empty hb_shape "
        "hb_ft_font_create_referenced hb_font_set_variations hb_shape_full "
        "hb_buffer_get_glyph_positions hb_unicode_funcs_set_script_func hb_blob_create_from_file hb_blob_destroy "
        "hb_face_create hb_face_destroy hb_font_create hb_font_destroy hb_ot_font_set_funcs",
    ),
    "fontconfig": (
        "libfontconfig.so",
        "FcNameParse FcPatternGetString FcPatternDestroy FcFontMatch FcPatternAddDouble "
        "FcPatternBuild FcFontList FcConfigSubstitute FcDefaultSubstitute",
    ),
    "freetype": (
        "libfreetype.so",
        "FT_Init_FreeType FT_New_Face FT_Get_Char_Index FT_Set_Pixel_Sizes FT_Load_Glyph "
        "FT_Get_Advance FT_Done_Face FT_Done_FreeType",
    ),
}


def quoted(text):
    return '"' + str(text).replace("\\", "\\\\").replace('"', '\\"') + '"'


def run(binary, case, library, symbols, directory, paths):
    source = directory / f"{binary.name}-{case}.el"
    source.write_text(
        "(setq f0-case " + quoted(case) + " f0-library " + quoted(library)
        + " f0-symbols '(" + " ".join(map(quoted, symbols.split())) + ")"
        + " f0-input " + quoted(paths.get(case, ""))
        + " f0-control " + quoted(paths["control"])
        + " f0-jpeg [" + " ".join(map(str, paths["jpeg"])) + "])\n"
        + '(load "tools/ffi-ext1/probe.el")\n'
    )
    with (directory / f"{binary.name}-{case}.log").open("wb") as log:
        try:
            result = subprocess.run(
                [binary, "--load", source], stdout=log, stderr=subprocess.STDOUT,
                env={**os.environ, "FONTCONFIG_FILE": str(paths["fonts"])},
                timeout=120, check=False,
            )
            status = result.returncode
        except subprocess.TimeoutExpired:
            status = "timeout"
    output = Path(log.name).read_text(errors="replace")
    print(f"{binary.name} {case} exit={status}", flush=True)
    for line in output.splitlines():
        if line.startswith("F0 "):
            print(line, flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("readers", nargs="+", type=lambda p: Path(p).resolve())
    parser.add_argument("--out", type=Path, default=Path("target"))
    options = parser.parse_args()
    options.out.mkdir(parents=True, exist_ok=True)
    directory = Path(tempfile.mkdtemp(prefix="ffi-ext1-", dir=options.out.resolve()))
    print(f"Raw logs and generated input in {directory}", flush=True)
    libs = {}
    for line in subprocess.check_output(["ldconfig", "-p"], text=True).splitlines():
        match = re.fullmatch(r"\s*(\S+) \(.*x86-64.*\) => (.*)", line)
        if match:
            soname, path = match.groups()
            libs.setdefault(soname, path)
    control = directory / "control.so"
    callback = directory / "callback.so"
    subprocess.run(
        ["cc", "-shared", "-fPIC", "-nostdlib", "-Wl,-z,pack-relative-relocs",
         "-o", control, "tools/ffi-ext1/control.c"],
        check=True,
    )
    packed = subprocess.check_output(["readelf", "-Wd", control], text=True)
    if "(RELR)" not in packed:
        raise RuntimeError("control.so has no standard DT_RELR tag")
    subprocess.run(
        ["cc", "-shared", "-fPIC", "-nostdlib", "-o", callback,
         "packages/nl-ffi/test/fixtures/nelisp-eln-callback-context.c"],
        check=True,
    )
    gif = bytes.fromhex(
        "47494638396101000100800000000000ffffff21f90401000000002c00000000010001000002024401003b"
    )
    # One grayscale pixel with value 57, encoded as a baseline JPEG.
    jpeg = base64.b64decode(
        "/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAAMCAgMCAgMDAwMEAwMEBQgFBQQEBQoHBwYIDAoM"
        "DAsKCwsNDhIQDQ4RDgsLEBYQERMUFRUVDA8XGBYUGBIUFRT/wAALCAABAAEBAREA/8QAFAAB"
        "AAAAAAAAAAAAAAAAAAAACP/EABQQAQAAAAAAAAAAAAAAAAAAAAD/2gAIAQEAAD8AIT//2Q=="
    )
    paths = {
        "control": control, "gif": directory / "one.gif", "jpeg": jpeg,
        "fonts": directory / "fonts.conf",
    }
    paths["gif"].write_bytes(gif)
    # Start Fontconfig with a fixture-owned cache and no user configuration.
    paths["fonts"].write_text(
        '<?xml version="1.0"?><!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">\n'
        '<fontconfig><dir>/usr/share/fonts/truetype/dejavu</dir>'
        f'<cachedir>{escape(str(directory / "font-cache"))}</cachedir></fontconfig>\n'
    )
    for binary in options.readers:
        with binary.open('rb') as executable:
            digest = hashlib.file_digest(executable, 'sha256').hexdigest()
        print(f"{binary} sha256={digest}", flush=True)
        for case, (stem, symbols) in CASES.items():
            candidates = [name for name in libs if name.startswith(stem + ".")]
            path = libs.get(sorted(candidates)[0]) if candidates else libs.get(stem)
            if path is None:
                print(f"{binary.name} {case} SKIP {stem} absent from ldconfig cache", flush=True)
                continue
            real = Path(path).resolve()
            print(f"{case} {real}", flush=True)
            with (directory / f"{case}-elf.log").open("w") as metadata:
                for command in (["ldd", path], ["readelf", "-W", "-l", "-d", "-r", path]):
                    subprocess.run(command, stdout=metadata, stderr=subprocess.STDOUT, check=True)
            run(binary, case, real, symbols, directory, paths)
        run(binary, "control", control,
            "f0_float_arg f0_float_return f0_double4 f0_double5 f0_double6 f0_seven "
            "f0_pair f0_varargs f0_increment f0_callback f0_relr_value", directory, paths)
        run(binary, "gateway", callback,
            "nelisp_p5_callback_context_push nelisp_p5_callback_context_status "
            "nelisp_p5_callback_context_pop nelisp_eln_random_callback", directory, paths)


if __name__ == "__main__":
    main()
