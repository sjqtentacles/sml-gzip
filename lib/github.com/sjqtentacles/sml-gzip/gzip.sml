(* gzip.sml -- RFC 1952 gzip container around raw DEFLATE/INFLATE.

   Compression emits the body as RFC 1951 *stored* (uncompressed) blocks: a
   valid DEFLATE encoding that needs no Huffman/LZ77 encoder and is accepted by
   every conforming inflater (the vendored sml-inflate and the system `gzip`).
   We do not reimplement DEFLATE compression here.

   Decompression delegates the body to the vendored `Inflate.inflate`
   (sml-inflate, byte-vector based) and the checksum to `Crc32` (sml-codec).
   Inflate does not say how many bytes it read, so `deflateEnd` below finds
   where each DEFLATE stream ends, which is where its trailer starts. *)

structure Gzip :> GZIP =
struct
  structure W8  = Word8
  structure W8V = Word8Vector
  structure W32 = Word32

  exception Gzip of string

  datatype os = OSUnix | OSUnknown | OSOther of int

  type header = { mtime : int, os : os, filename : string option }

  val defaultHeader : header = { mtime = 0, os = OSUnknown, filename = NONE }

  fun mtimeSeconds ({ mtime, ... } : header) : IntInf.int =
    W32.toLargeInt (W32.fromInt mtime)

  (* The MTIME field as an `int`: its value where `int` can hold every 32-bit
     value, else read as signed, so that it always fits. *)
  fun mtimeToInt (w : W32.word) : int =
    case Int.maxInt of
        SOME m => if Int.toLarge m < 0xFFFFFFFF then W32.toIntX w else W32.toInt w
      | NONE => W32.toInt w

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
      (* only reachable where `int` is wider than 32 bits *)
      val () = if Int.toLarge mtime < ~0x80000000
                  orelse Int.toLarge mtime > 0xFFFFFFFF
               then raise Gzip "mtime does not fit in 32 bits" else ()
      val () = case filename of
                   NONE => ()
                 | SOME s => if CharVector.exists (fn c => c = #"\000") s
                             then raise Gzip "filename contains NUL" else ()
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

  (* The extra-bit counts of the length and distance symbols (RFC 1951
     3.2.5), indexed by symbol - 257 and by distance symbol. *)
  val lenExtra = Vector.fromList
    [0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,5,0]
  val distExtra = Vector.fromList
    [0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,9,9,10,10,11,11,12,12,13,13]
  val clOrder = [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15]

  (* A canonical Huffman code from its code lengths: how many codes there are
     of each length, and the symbols ordered by (length, symbol). *)
  fun huffman (lengths : int list) =
    let
      val counts = Array.array (16, 0)
      val () = List.app (fn l => Array.update (counts, l, Array.sub (counts, l) + 1)) lengths
      val () = Array.update (counts, 0, 0)
      val offsets = Array.array (17, 0)
      val () = List.app
                 (fn l => Array.update (offsets, l + 1,
                                        Array.sub (offsets, l) + Array.sub (counts, l)))
                 (List.tabulate (16, fn l => l))
      val symbols = Array.array (List.length lengths, 0)
      fun place (_, []) = ()
        | place (s, 0 :: ls) = place (s + 1, ls)
        | place (s, l :: ls) =
            ( Array.update (symbols, Array.sub (offsets, l), s)
            ; Array.update (offsets, l, Array.sub (offsets, l) + 1)
            ; place (s + 1, ls) )
      val () = place (0, lengths)
    in
      (counts, symbols)
    end

  val fixedCodes =
    ( huffman (List.tabulate (288, fn s =>
        if s < 144 then 8 else if s < 256 then 9 else if s < 280 then 7 else 8))
    , huffman (List.tabulate (30, fn _ => 5)) )

  (* The index just past the raw DEFLATE stream that starts at `start` in `v`.
     Walks the blocks without producing output; what it does not check (stored
     length complements, back-reference distances) is left to Inflate. *)
  fun deflateEnd (v : W8V.vector, start : int) : int =
    let
      val n = W8V.length v
      fun bad msg = raise Gzip ("inflate failed: " ^ msg)
      val pos = ref start      (* next unread byte *)
      val buf = ref 0          (* unread bits of the current byte *)
      val cnt = ref 0          (* how many of them there are *)
      fun byte () =
        if !pos >= n then bad "unexpected end of input"
        else ub (W8V.sub (v, !pos)) before pos := !pos + 1
      fun bit () =
        ( if !cnt = 0 then (buf := byte (); cnt := 8) else ()
        ; (!buf mod 2) before (buf := !buf div 2; cnt := !cnt - 1) )
      fun bits k =
        let fun go (0, _, acc) = acc
              | go (i, w, acc) = go (i - 1, w * 2, acc + w * bit ())
        in go (k, 1, 0) end

      fun symbol (counts, symbols) =
        let
          fun go (len, code, first, index) =
            if len > 15 then bad "invalid Huffman code"
            else
              let
                val code = code + bit ()
                val c = Array.sub (counts, len)
              in
                if code - first < c then Array.sub (symbols, index + (code - first))
                else go (len + 1, code * 2, (first + c) * 2, index + c)
              end
        in go (1, 0, 0, 0) end

      fun skipExtra (table, i, what) =
        if i >= Vector.length table then bad ("invalid " ^ what ^ " symbol")
        else ignore (bits (Vector.sub (table, i)))

      fun codedBlock (lit, dist) =
        let val s = symbol lit
        in
          if s = 256 then ()
          else
            ( if s < 256 then ()
              else ( skipExtra (lenExtra, s - 257, "length")
                   ; skipExtra (distExtra, symbol dist, "distance") )
            ; codedBlock (lit, dist) )
        end

      fun storedBlock () =
        let
          val () = cnt := 0
          val lo = byte ()
          val len = lo + 256 * byte ()
          val stop = !pos + 2 + len    (* past NLEN and the data *)
        in
          if stop > n then bad "unexpected end of input" else pos := stop
        end

      fun dynamicBlock () =
        let
          val hlit = bits 5 + 257
          val hdist = bits 5 + 1
          val hclen = bits 4 + 4
          val cl = Array.array (19, 0)
          val () = List.app (fn i => Array.update (cl, i, bits 3)) (List.take (clOrder, hclen))
          val clCode = huffman (Array.foldr (op ::) [] cl)
          val total = hlit + hdist
          (* `acc` holds the lengths so far, last first; a repeat stops at `total` *)
          fun repeat (0, _, i, acc) = lengths (i, acc)
            | repeat (k, l, i, acc) =
                if i >= total then lengths (i, acc) else repeat (k - 1, l, i + 1, l :: acc)
          and lengths (i, acc) =
            if i >= total then List.rev acc
            else
              case symbol clCode of
                  16 => (case acc of
                             [] => bad "bad repeat at start"
                           | l :: _ => repeat (bits 2 + 3, l, i, acc))
                | 17 => repeat (bits 3 + 3, 0, i, acc)
                | 18 => repeat (bits 7 + 11, 0, i, acc)
                | l => lengths (i + 1, l :: acc)
          val ls = lengths (0, [])
        in
          codedBlock (huffman (List.take (ls, hlit)), huffman (List.drop (ls, hlit)))
        end

      fun blocks () =
        let
          val final = bit ()
          val () =
            case bits 2 of
                0 => storedBlock ()
              | 1 => codedBlock fixedCodes
              | 2 => dynamicBlock ()
              | _ => bad "invalid block type"
        in
          if final = 1 then !pos else blocks ()
        end
    in
      blocks ()
    end

  (* Decode the member that starts at `start`. Returns its header, its data and
     the index just past its trailer. *)
  fun member (v : W8V.vector, start : int) : header * W8V.vector * int =
    let
      val n = W8V.length v
      fun sub i = ub (W8V.sub (v, i))
      val () = if n - start < 18 then raise Gzip "truncated: stream shorter than minimum gzip size" else ()
      val () = if sub start <> 0x1f orelse sub (start + 1) <> 0x8b
               then raise Gzip "bad magic: not a gzip stream" else ()
      val () = if sub (start + 2) <> 0x08
               then raise Gzip "unsupported compression method (CM <> 8)" else ()
      val flg = sub (start + 3)
      val () = if flg >= 0x20 then raise Gzip "reserved FLG bits set" else ()
      fun le32 base =
        W32.orb
          (W32.fromInt (sub base),
           W32.orb
             (W32.<< (W32.fromInt (sub (base+1)), 0w8),
              W32.orb
                (W32.<< (W32.fromInt (sub (base+2)), 0w16),
                 W32.<< (W32.fromInt (sub (base+3)), 0w24))))
      val mtime = mtimeToInt (le32 (start + 4))
      val os = byteToOs (sub (start + 9))

      val fextra   = (flg div 4)  mod 2
      val fname    = (flg div 8)  mod 2
      val fcomment = (flg div 16) mod 2
      val fhcrc    = (flg div 2)  mod 2

      fun need pos = if pos > n then raise Gzip "truncated: header field runs past end" else ()

      val hdrEnd = start + 10
      (* FEXTRA: 2-byte XLEN then XLEN bytes *)
      val pExtra =
        if fextra = 0 then hdrEnd
        else
          let val () = need (hdrEnd + 2)
              val xlen = sub hdrEnd + sub (hdrEnd + 1) * 0x100
          in need (hdrEnd + 2 + xlen); hdrEnd + 2 + xlen end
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

      (* the trailer starts where the DEFLATE stream ends *)
      val tpos = deflateEnd (v, bodyStart)
      val () = if n - tpos < 8 then raise Gzip "truncated: no room for trailer" else ()

      val body = W8V.tabulate (tpos - bodyStart, fn i => W8V.sub (v, bodyStart + i))
      val out =
        Inflate.inflate body
        handle Inflate.Inflate msg => raise Gzip ("inflate failed: " ^ msg)

      (* trailer: CRC-32 then ISIZE, both little-endian *)
      val crcExpected = le32 tpos
      val isizeExpected = le32 (tpos + 4)
      val crcActual = crc32Vec out
      val () = if crcActual <> crcExpected
               then raise Gzip "CRC-32 mismatch" else ()
      val () = if W32.fromInt (W8V.length out) <> isizeExpected
               then raise Gzip "ISIZE mismatch" else ()
      val hdr = { mtime = mtime, os = os, filename = fnameStr }
    in
      (hdr, out, tpos + 8)
    end

  (* A gzip file is a series of members (RFC 1952 2.2); its data is theirs
     joined together. Nothing else may follow a member. *)
  fun decompressTo (v : W8V.vector) : header * W8V.vector =
    let
      val n = W8V.length v
      fun isMember i =
        n - i >= 2 andalso ub (W8V.sub (v, i)) = 0x1f
        andalso ub (W8V.sub (v, i + 1)) = 0x8b
      fun more (i, outs) =
        if i >= n then W8V.concat (List.rev outs)
        else if not (isMember i) then raise Gzip "trailing data after gzip member"
        else let val (_, out, next) = member (v, i) in more (next, out :: outs) end
      val (hdr, out, next) = member (v, 0)
    in
      (hdr, more (next, [out]))
    end

  fun decompress v = #2 (decompressTo v)
end
