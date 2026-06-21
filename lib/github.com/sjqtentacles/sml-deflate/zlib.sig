(* zlib.sig

   RFC 1950 (zlib) and RFC 1952 (gzip) container wrappers around raw DEFLATE.
   Decompression only (encode is future work). Each strips the container
   header, inflates the body, and verifies the trailer checksum/length.

   `Adler32` is exposed because zlib's trailer uses it (sml-codec provides
   CRC-32 for gzip, but not Adler-32). *)

signature ZLIB =
sig
  (* zlib (RFC 1950): 2-byte header, DEFLATE body, 4-byte Adler-32 trailer. *)
  val inflateZlib : string -> string option
  (* gzip (RFC 1952): 10+ byte header, DEFLATE body, CRC-32 + ISIZE trailer. *)
  val inflateGzip : string -> string option

  (* Adler-32 checksum (RFC 1950 9). Exposed for reuse/testing. *)
  val adler32 : string -> Word32.word
end
