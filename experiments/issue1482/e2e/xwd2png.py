"""XWD (снимок `xwd -root`) -> PNG без сторонних библиотек (#1482).

xwd -root -silent | python -I xwd2png.py out.png
Поддерживается ZPixmap 24/32 бита на пиксель (Xvfb -screen 0 WxHx24).
"""
import struct
import sys
import zlib


def read_xwd(data):
    """Ширина, высота и строки RGB снимка."""
    fields = struct.unpack('>25I', data[:100])
    header_size, _, pixmap_format = fields[0], fields[1], fields[2]
    width, height, byte_order = fields[4], fields[5], fields[7]
    bits_per_pixel, bytes_per_line = fields[11], fields[12]
    masks, ncolors = fields[14:17], fields[19]
    if pixmap_format != 2 or bits_per_pixel not in (24, 32):
        raise ValueError(f'unsupported XWD: format {pixmap_format}, {bits_per_pixel} bpp')
    offset = header_size + ncolors * 12
    step = bits_per_pixel // 8
    shifts = [(mask & -mask).bit_length() - 1 for mask in masks]
    rows = []
    for y in range(height):
        line = data[offset + y * bytes_per_line:offset + y * bytes_per_line + width * step]
        row = bytearray()
        for x in range(0, width * step, step):
            pixel = int.from_bytes(line[x:x + step], 'little' if byte_order == 0 else 'big')
            row += bytes((pixel & mask) >> shift for mask, shift in zip(masks, shifts))
        rows.append(bytes(row))
    return width, height, rows


def write_png(path, width, height, rows):
    """PNG RGB 8 бит без фильтров."""
    def chunk(kind, body):
        return (struct.pack('>I', len(body)) + kind + body
                + struct.pack('>I', zlib.crc32(kind + body) & 0xffffffff))
    raw = b''.join(b'\0' + row for row in rows)
    with open(path, 'wb') as stream:
        stream.write(b'\x89PNG\r\n\x1a\n')
        stream.write(chunk(b'IHDR', struct.pack('>IIBBBBB', width, height, 8, 2, 0, 0, 0)))
        stream.write(chunk(b'IDAT', zlib.compress(raw, 9)))
        stream.write(chunk(b'IEND', b''))


def main():
    """Точка входа: XWD из stdin, PNG в файл."""
    width, height, rows = read_xwd(sys.stdin.buffer.read())
    write_png(sys.argv[1], width, height, rows)
    return 0


if __name__ == '__main__':
    sys.exit(main())
