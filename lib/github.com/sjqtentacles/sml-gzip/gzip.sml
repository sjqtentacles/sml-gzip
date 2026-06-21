(* gzip.sml -- RFC 1952 gzip container around raw DEFLATE/INFLATE.

   Compression emits the body as RFC 1951 *stored* (uncompressed) blocks: a
   valid DEFLATE encoding that needs no Huffman/LZ77 encoder and is accepted by
   every conforming inflater (the vendored sml-inflate and the system `gzip`).
   We do not reimplement DEFLATE compression here.

   Decompression delegates the body to the vendored `Inflate.inflate`
   (sml-inflate, byte-vector based) and the checksum to `Crc32` (sml-codec). *)

structure Gzip :> GZIP =
struct
  structure W8  = Word8
  structure W8V = Word8Vector
  structure W32 = Word32

  exception Gzip of string

  datatype os = OSUnix | OSUnknown | OSOther of int

  type header = { mtime : int, os : os, filename : string option }

  val defaultHeader : header = { mtime = 0, os = OSUnknown, filename = NONE }

  (* ---------- small byte helpers ---------- *)

  fun b (n : int) : W8.word = W8.fromInt n
  fun ub (w : W8.word) : int = W8.toInt w

  fun osToByte OSUnix       = 0x03
    | osToByte OSUnknown    = 0xFF
    | osToByte (OSOther n)  = n mod 256

  fun byteToOs 0x03 = OSUnix
    | byteToOs 0xFF = OSUnknown
    | byteToOs n    = OSOther n

  (* Little-endian 32-bit split into four bytes. *)
  fun le32Bytes (w : W32.word) : W8.word list =
    let
      fun byteAt sh = W8.fromLarge (W32.toLarge (W32.andb (W32.>> (w, sh), 0wxFF)))
    in
      [byteAt 0w0, byteAt 0w8, byteAt 0w16, byteAt 0w24]
    end

  (* CRC-32 over a byte vector, via sml-codec's string-based Crc32. Bytes map
     one-to-one onto chars 0..255, so the conversion is lossless. *)
  fun crc32Vec (v : W8V.vector) : W32.word =
    Crc32.crc (Byte.bytesToString v)

  (* ---------- compression ---------- *)

  (* Encode `data` as a sequence of RFC 1951 stored blocks. Each block holds at
     most 0xFFFF bytes; the final block sets BFINAL. Empty input still emits one
     final (empty) block so the result is a well-formed DEFLATE stream. *)
  fun storedBlocks (data : W8V.vector) : W8.word list =
    let
      val n = W8V.length data
      val maxLen = 0xFFFF
      (* one stored-block header: BFINAL/BTYPE byte, LEN (LE), NLEN (LE) *)
      fun blockHeader (isLast, len) =
        let
          val bfinal = if isLast then b 0x01 else b 0x00  (* BTYPE 00 = stored *)
          val lenLo = b (len mod 256)
          val lenHi = b (len div 256)
          val nlen = Word.andb (Word.notb (Word.fromInt len), 0wxFFFF)
          val nlenLo = b (Word.toInt (Word.andb (nlen, 0wxFF)))
          val nlenHi = b (Word.toInt (Word.andb (Word.>> (nlen, 0w8), 0wxFF)))
        in
          [bfinal, lenLo, lenHi, nlenLo, nlenHi]
        end
      (* build (reversed) block list, then reverse at the end *)
      fun emit (pos, acc) =
        if pos >= n then List.rev acc
        else
          let
            val len = Int.min (maxLen, n - pos)
            val isLast = (pos + len) >= n
            fun pushData (i, a) =
              if i >= len then a
              else pushData (i + 1, W8V.sub (data, pos + i) :: a)
            val acc' = pushData (0, List.revAppend (blockHeader (isLast, len), acc))
          in
            emit (pos + len, acc')
          end
    in
      if n = 0 then blockHeader (true, 0)   (* single final empty stored block *)
      else emit (0, [])
    end

  fun compressWith (h : header) (data : W8V.vector) : W8V.vector =
    let
      val { mtime, os, filename } = h
      val mtimeW = W32.fromInt mtime
      val fnameBytes =
        case filename of
            NONE => []
          | SOME s => List.tabulate (size s, fn i => b (Char.ord (String.sub (s, i)))) @ [b 0x00]
      val flg = case filename of NONE => 0x00 | SOME _ => 0x08  (* FNAME *)
      val headerBytes =
        [ b 0x1f, b 0x8b, b 0x08, b flg ]            (* magic, CM=8, FLG *)
        @ le32Bytes mtimeW                            (* MTIME, little-endian *)
        @ [ b 0x00, b (osToByte os) ]                 (* XFL, OS *)
        @ fnameBytes
      val body = storedBlocks data
      val crc = crc32Vec data
      val isize = W32.fromInt (W8V.length data)
      val trailer = le32Bytes crc @ le32Bytes isize
    in
      W8V.fromList (headerBytes @ body @ trailer)
    end

  fun compress data = compressWith defaultHeader data

  (* ---------- decompression ---------- *)

  fun decompressTo (v : W8V.vector) : header * W8V.vector =
    let
      val n = W8V.length v
      fun sub i = ub (W8V.sub (v, i))
      val () = if n < 18 then raise Gzip "truncated: stream shorter than minimum gzip size" else ()
      val () = if sub 0 <> 0x1f orelse sub 1 <> 0x8b
               then raise Gzip "bad magic: not a gzip stream" else ()
      val () = if sub 2 <> 0x08
               then raise Gzip "unsupported compression method (CM <> 8)" else ()
      val flg = sub 3
      val mtime =
        sub 4 + sub 5 * 0x100 + sub 6 * 0x10000 + sub 7 * 0x1000000
      val os = byteToOs (sub 9)

      val fextra   = (flg div 4)  mod 2
      val fname    = (flg div 8)  mod 2
      val fcomment = (flg div 16) mod 2
      val fhcrc    = (flg div 2)  mod 2

      fun need pos = if pos > n then raise Gzip "truncated: header field runs past end" else ()

      val () = need 10
      (* FEXTRA: 2-byte XLEN then XLEN bytes *)
      val pExtra =
        if fextra = 0 then 10
        else
          let val () = need 12
              val xlen = sub 10 + sub 11 * 0x100
          in need (12 + xlen); 12 + xlen end
      (* zero-terminated string scan *)
      fun scanZ pos =
        if pos >= n then raise Gzip "truncated: unterminated header string"
        else if sub pos = 0 then pos + 1
        else scanZ (pos + 1)
      val (pName, fnameStr) =
        if fname = 0 then (pExtra, NONE)
        else
          let val stop = scanZ pExtra
              val raw = String.implode
                          (List.tabulate (stop - 1 - pExtra,
                             fn i => Char.chr (sub (pExtra + i))))
          in (stop, SOME raw) end
      val pComment = if fcomment = 0 then pName else scanZ pName
      val bodyStart = if fhcrc = 1 then (need (pComment + 2); pComment + 2) else pComment

      val bodyLen = n - bodyStart - 8
      val () = if bodyLen < 0 then raise Gzip "truncated: no room for body and trailer" else ()

      val body = W8V.tabulate (bodyLen, fn i => W8V.sub (v, bodyStart + i))
      val out =
        Inflate.inflate body
        handle Inflate.Inflate msg => raise Gzip ("inflate failed: " ^ msg)

      (* trailer: CRC-32 then ISIZE, both little-endian *)
      val tpos = n - 8
      fun le32 base =
        W32.orb
          (W32.fromInt (sub base),
           W32.orb
             (W32.<< (W32.fromInt (sub (base+1)), 0w8),
              W32.orb
                (W32.<< (W32.fromInt (sub (base+2)), 0w16),
                 W32.<< (W32.fromInt (sub (base+3)), 0w24))))
      val crcExpected = le32 tpos
      val isizeExpected = le32 (tpos + 4)
      val crcActual = crc32Vec out
      val () = if crcActual <> crcExpected
               then raise Gzip "CRC-32 mismatch" else ()
      val () = if W32.fromInt (W8V.length out) <> isizeExpected
               then raise Gzip "ISIZE mismatch" else ()
      val hdr = { mtime = mtime, os = os, filename = fnameStr }
    in
      (hdr, out)
    end

  fun decompress v = #2 (decompressTo v)
end
