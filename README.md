# sml-gzip

[![CI](https://github.com/sjqtentacles/sml-gzip/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-gzip/actions/workflows/ci.yml)

The gzip container format (RFC 1952) for Standard ML: wrap and unwrap a gzip
stream around raw DEFLATE, with a verified CRC-32 / ISIZE trailer.

Built on [`sml-inflate`](https://github.com/sjqtentacles/sml-inflate) (the
byte-vector DEFLATE decoder) and [`sml-codec`](https://github.com/sjqtentacles/sml-codec)
(CRC-32), both vendored under `lib/`. `compress` emits the body as RFC 1951
*stored* (uncompressed) blocks — a valid DEFLATE encoding accepted by every
conforming inflater, including the system `gzip` — so the library never
reimplements the DEFLATE compressor. Pure Standard ML over the Basis library.

Verified on **MLton** and **Poly/ML**, with bidirectional interop against the
system `gzip(1)` CLI.

## Module

| Structure | Spec | Purpose |
| --- | --- | --- |
| `Gzip` | RFC 1952 | `compress` / `decompress` a gzip stream; CRC-32 + ISIZE verified |

## API

```sml
structure Gzip : sig
  exception Gzip of string

  datatype os = OSUnix | OSUnknown | OSOther of int
  type header = { mtime : int, os : os, filename : string option }
  val defaultHeader : header
  val mtimeSeconds  : header -> IntInf.int

  val compress      : Word8Vector.vector -> Word8Vector.vector
  val compressWith  : header -> Word8Vector.vector -> Word8Vector.vector
  val decompress    : Word8Vector.vector -> Word8Vector.vector
  val decompressTo  : Word8Vector.vector -> header * Word8Vector.vector
end
```

`decompress` rejects a bad magic, an unsupported compression method, reserved
flag bits, truncation, a CRC-32 / ISIZE trailer mismatch, or trailing data that
is not another member by raising `Gzip`. A file of several members (`cat a.gz
b.gz`) decompresses to their data joined together, and `decompressTo` returns
the first header. `mtimeSeconds` gives the modification time on every compiler. The
`mtime` field gives the same number, except that a time from 2038 onwards does
not fit MLton's 32-bit `int` and is read there as that time - 2^32.

### Example

```sml
val data = Byte.stringToBytes "the quick brown fox\n"
val gz   = Gzip.compress data          (* a valid .gz stream *)
val back = Gzip.decompress gz          (* = data, CRC verified *)

(* read a gzip's original filename, if present *)
val (hdr, body) = Gzip.decompressTo gz
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
round-trips a byte string through `compress`/`decompress`, replays it with a
custom header, and triggers the `Gzip` exception on a corrupted stream (output
is byte-identical under MLton and Poly/ML):

```
Input:  44 bytes
Compressed (default header): 67 bytes
Round-trip matches input:    true

Custom header (Unix OS, filename, zero mtime):
  os       = Unix
  mtime    = 0
  filename = fox.txt
  body matches input: true

Corrupted stream (magic byte zeroed):
  Gzip "bad magic: not a gzip stream"
```

## Build & test

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-gzip
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-gzip/sml-gzip.mlb` from your own
`.mlb`, or feed `sources.mlb` to `tools/polybuild` (Poly/ML). The `sml-codec`,
`sml-inflate`, and `sml-deflate` dependencies are vendored under `lib/` and
committed, so builds need no network.

## Tests

51 deterministic checks: round-trips over empty, single-byte, ASCII,
highly-compressible, pseudo-random, and block-boundary (65535/65536/65537-byte)
inputs; header-byte assertions (magic `1f 8b`, CM `08`); error cases (bad magic,
unsupported CM, truncated trailer, corrupted CRC, empty input); the optional
header API (filename round-trip); multi-member streams, trailing data and
truncation; header field limits (MTIME, reserved flags, NUL in a filename); and — when `gzip(1)` is on `PATH` —
bidirectional interop with the system `gzip` (decode its output, and feed it
ours). The interop checks skip gracefully if `gzip` is unavailable. Run
`make all-tests`.

## License

MIT. See [LICENSE](LICENSE).
