(* gzip.sig

   The gzip container format (RFC 1952): a 10-byte header (magic 0x1f 0x8b,
   compression method 8 = DEFLATE, flags, MTIME, XFL, OS), a raw DEFLATE body,
   and an 8-byte trailer (CRC-32 of the uncompressed data, then ISIZE = the
   uncompressed length mod 2^32), both little-endian.

   This library wraps the existing raw DEFLATE/INFLATE engines; it does not
   implement DEFLATE itself. Compression emits RFC 1951 stored (uncompressed)
   blocks for the body, which any conforming inflater — including the system
   `gzip` — accepts. Decompression validates the header, inflates the body via
   the vendored sml-inflate, and verifies the CRC-32 and ISIZE trailer. A
   stream of several members decompresses to their data joined together. *)

signature GZIP =
sig
  (* Raised on any malformed, truncated, or checksum-mismatched stream. *)
  exception Gzip of string

  (* Operating-system identifier byte for the header OS field (RFC 1952 2.3.1).
     `OSUnknown` (255) is the portable default. *)
  datatype os = OSUnix | OSUnknown | OSOther of int

  (* A decoded / to-be-encoded gzip header. `mtime` is the modification time in
     Unix seconds (0 = "no timestamp"); `filename` is the optional original
     name (FNAME). MTIME is an unsigned 32-bit field and `int` may have only 32
     bits, so a time of 2^31 or more (2038 onwards) is read as `mtime` - 2^32 on
     every compiler; `Word32.fromInt mtime` is the exact field, and writing the
     negative value back gives the same bytes. *)
  type header = { mtime : int, os : os, filename : string option }

  (* The default header used by `compress`: no timestamp, OS = unknown, no
     filename. *)
  val defaultHeader : header

  (* Compress with the default header. Produces a complete, valid gzip stream. *)
  val compress : Word8Vector.vector -> Word8Vector.vector

  (* Compress with a caller-supplied header. Raises `Gzip` if `filename`
     contains a NUL, which would end the field early, or if `mtime` is below
     -2^31 or above 2^32 - 1. *)
  val compressWith : header -> Word8Vector.vector -> Word8Vector.vector

  (* Decompress a gzip stream to the original bytes. Raises `Gzip` on a bad
     magic, unsupported compression method, reserved flag bits, truncation, a
     CRC-32 / ISIZE trailer mismatch, or bytes after a member that do not start
     another one. *)
  val decompress : Word8Vector.vector -> Word8Vector.vector

  (* Like `decompress`, but also returns the parsed header (the first one, if
     there are several members). *)
  val decompressTo : Word8Vector.vector -> header * Word8Vector.vector
end
