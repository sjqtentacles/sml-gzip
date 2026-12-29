(* test.sml -- tests for the gzip container (RFC 1952).

   Deterministic and byte-identical across MLton and Poly/ML: no timing, no
   randomness beyond a fixed LCG, output goes only through the Harness. *)

structure GzipTests =
struct
  structure W8  = Word8
  structure W8V = Word8Vector

  (* ---------- helpers ---------- *)

  fun bytes (xs : int list) : W8V.vector =
    W8V.fromList (List.map W8.fromInt xs)

  fun strBytes (s : string) : W8V.vector = Byte.stringToBytes s

  fun vecEq (a, b) =
    W8V.length a = W8V.length b andalso
    let
      fun go i = i >= W8V.length a
                 orelse (W8V.sub (a, i) = W8V.sub (b, i) andalso go (i + 1))
    in go 0 end

  fun sub (v, i) = W8.toInt (W8V.sub (v, i))

  (* A deterministic pseudo-random byte blob (LCG), identical on both
     compilers. *)
  fun randomBlob (n : int) : W8V.vector =
    let
      val seed = ref (0w1234567 : Word32.word)
      fun next () =
        ( seed := Word32.+ (Word32.* (!seed, 0w1103515245), 0w12345)
        ; W8.fromLarge (Word32.toLarge (Word32.andb (Word32.>> (!seed, 0w16), 0wxFF))) )
    in
      W8V.tabulate (n, fn _ => next ())
    end

  (* ---------- round-trip ---------- *)

  fun roundTrip name v =
    Harness.check ("round-trip: " ^ name) (vecEq (Gzip.decompress (Gzip.compress v), v))

  fun runRoundTrip () =
    let
      val ascii = strBytes "Hello, gzip world! The quick brown fox."
      val repetitive = strBytes (String.concat (List.tabulate (500, fn _ => "abcabcabc")))
      val blob = randomBlob 4096
    in
      Harness.section "round-trip";
      roundTrip "empty" (bytes []);
      roundTrip "single byte" (bytes [0x41]);
      roundTrip "small ASCII" ascii;
      roundTrip "highly compressible" repetitive;
      roundTrip "pseudo-random binary 4096B" blob;
      roundTrip "exactly 65535 bytes" (randomBlob 65535);
      roundTrip "65536 bytes (block boundary)" (randomBlob 65536);
      roundTrip "65537 bytes (multi-block)" (randomBlob 65537)
    end

  (* ---------- header bytes ---------- *)

  fun runHeader () =
    let
      val out = Gzip.compress (strBytes "header check")
    in
      Harness.section "header";
      Harness.checkInt "magic byte 0 = 0x1f" (0x1f, sub (out, 0));
      Harness.checkInt "magic byte 1 = 0x8b" (0x8b, sub (out, 1));
      Harness.checkInt "CM byte = 0x08" (0x08, sub (out, 2))
    end

  (* ---------- error cases ---------- *)

  fun corrupt (v, i, x) =
    W8V.tabulate (W8V.length v, fn j => if j = i then W8.fromInt x else W8V.sub (v, j))

  fun truncate (v, k) =
    W8V.tabulate (Int.max (0, W8V.length v - k), fn j => W8V.sub (v, j))

  fun runErrors () =
    let
      val good = Gzip.compress (strBytes "error case payload")
      val badMagic = corrupt (good, 0, 0x00)
      val badCM = corrupt (good, 2, 0x07)
      val truncTrailer = truncate (good, 4)
      (* corrupt one CRC trailer byte (8 bytes from the end) *)
      val crcByte = W8V.length good - 8
      val corruptCrc = corrupt (good, crcByte, sub (good, crcByte) + 1)
    in
      Harness.section "errors";
      Harness.checkRaises "bad magic raises" (fn () => Gzip.decompress badMagic);
      Harness.checkRaises "unsupported CM raises" (fn () => Gzip.decompress badCM);
      Harness.checkRaises "truncated trailer raises" (fn () => Gzip.decompress truncTrailer);
      Harness.checkRaises "corrupted CRC raises" (fn () => Gzip.decompress corruptCrc);
      Harness.checkRaises "empty input raises" (fn () => Gzip.decompress (bytes []))
    end

  (* ---------- interop with system gzip (skipped gracefully if absent) ---------- *)

  (* Write a byte vector to a file. *)
  fun writeFile (path, v) =
    let val s = BinIO.openOut path
    in BinIO.output (s, v); BinIO.closeOut s end

  fun readFile path =
    let val s = BinIO.openIn path
        val v = BinIO.inputAll s
    in BinIO.closeIn s; v end

  fun gzipAvailable () =
    OS.Process.isSuccess (OS.Process.system "command -v gzip >/dev/null 2>&1")

  fun runInterop () =
    ( Harness.section "interop"
    ; if not (gzipAvailable ()) then
        Harness.check "system gzip available (skipped: not found)" true
      else
        let
          val tmp = OS.FileSys.tmpName ()
          val rawPath = tmp ^ ".raw"
          val gzPath = tmp ^ ".raw.gz"
          val ourGzPath = tmp ^ ".ours.gz"
          val ourOutPath = tmp ^ ".ours.out"
          val payload = strBytes "interop payload: gzip round trips across tools.\n"

          (* (1) system gzip -> our decompress *)
          val () = writeFile (rawPath, payload)
          val _ = OS.Process.system ("gzip -c -n " ^ rawPath ^ " > " ^ gzPath)
          val sysGz = readFile gzPath
          val ourDecoded = (SOME (Gzip.decompress sysGz)) handle _ => NONE
          val () =
            Harness.check "our decompress reads system gzip output"
              (case ourDecoded of SOME d => vecEq (d, payload) | NONE => false)

          (* (2) our compress -> gzip -d *)
          val () = writeFile (ourGzPath, Gzip.compress payload)
          val _ = OS.Process.system ("gzip -d -c " ^ ourGzPath ^ " > " ^ ourOutPath)
          val sysDecoded = readFile ourOutPath
          val () =
            Harness.check "system gzip -d reads our compress output"
              (vecEq (sysDecoded, payload))

          fun rm p = (OS.FileSys.remove p) handle _ => ()
        in
          rm rawPath; rm gzPath; rm ourGzPath; rm ourOutPath; rm tmp
        end
    )

  (* ---------- optional header API ---------- *)

  fun runHeaderApi () =
    let
      val payload = strBytes "named payload"
      val h = { mtime = 0, os = Gzip.OSUnix, filename = SOME "data.txt" }
      val gz = Gzip.compressWith h payload
      val (hdr, out) = Gzip.decompressTo gz
    in
      Harness.section "header-api";
      Harness.check "filename round-trips"
        (#filename hdr = SOME "data.txt");
      Harness.check "body round-trips with header"
        (vecEq (out, payload))
    end

  (* ---------- framing: where members end, and what may follow them ---------- *)

  (* Passes only on Gzip.Gzip: any other exception escaping is a failure. *)
  fun raisesGzip name f =
    Harness.check name ((ignore (f ()); false) handle Gzip.Gzip _ => true | _ => false)

  (* The data decompresses to `s`; false (not an abort) if anything is raised. *)
  fun yields name (v, s) =
    Harness.check name (vecEq (Gzip.decompress v, strBytes s) handle _ => false)

  fun slice (v, i, n) = Word8VectorSlice.vector (Word8VectorSlice.slice (v, i, n))

  fun fromHex s =
    W8V.tabulate (size s div 2, fn i =>
      valOf (Word8.fromString (String.substring (s, 2 * i, 2))))

  (* The same text compressed by zlib with a dynamic and with a fixed Huffman
     block. *)
  val zlibText = String.concat (List.tabulate (24, fn i =>
    Int.toString (i * i) ^ ":" ^ String.substring ("abcdefgh", 0, i mod 7 + 1) ^ ";"))
  val dynamicGz = fromHex
      ("1f8b08000000000002133d8ddb11c02008045bf2083aea55631ea6ff0e4208e6"
       ^ "07981b762ff541f4b1536d1c6cef3c89e2fba2e4ef98dc229a37d5be585e8015"
       ^ "8e21a50005414275a128ed67d1cc4371afd95d4aa9d1bb49405687856bc8bd5a"
       ^ "2da6562fcfe2181f4ac7e0b0c4000000")
  val fixedGz = fromHex
      ("1f8b080000000000021333b04ab436b44a4cb2360112c9d6962032c5dad00c4c"
       ^ "a75a1b99421869d6c650a1b4746b13a02a6b3390066b0b43b036430303a84623"
       ^ "43a84e431313985643334bb85e434ba039d646607381a6830db536b280da6b6c"
       ^ "04d504b4ce10a6dd046a38d86a13a0b0b58905d8725323b0366b004ac7e0b0c4"
       ^ "000000")

  fun runFraming () =
    let
      val a = Gzip.compress (strBytes "a")
      val b = Gzip.compress (strBytes "b")
      val empty = Gzip.compress (bytes [])
      (* bytes put between the end of the DEFLATE stream and the trailer *)
      fun padded (v, junk) =
        let val k = W8V.length v - 8
        in W8V.concat [slice (v, 0, SOME k), bytes junk, slice (v, k, NONE)] end
      val named = Gzip.compressWith
                    { mtime = 5, os = Gzip.OSUnix, filename = SOME "n" } (strBytes "x")
    in
      Harness.section "framing";
      yields "dynamic Huffman member" (dynamicGz, zlibText);
      yields "fixed Huffman member" (fixedGz, zlibText);
      raisesGzip "junk before the trailer (stored)"
        (fn () => Gzip.decompress (padded (a, [0xDE, 0xAD, 0xBE])));
      raisesGzip "one junk byte before the trailer (dynamic)"
        (fn () => Gzip.decompress (padded (dynamicGz, [0])));
      raisesGzip "one junk byte before the trailer (fixed)"
        (fn () => Gzip.decompress (padded (fixedGz, [0])));
      yields "two equal members" (W8V.concat [a, a], "aa");
      yields "two different members" (W8V.concat [a, b], "ab");
      yields "members of every block type, and an empty one"
        (W8V.concat [dynamicGz, a, empty, fixedGz, b], zlibText ^ "a" ^ zlibText ^ "b");
      Harness.check "decompressTo gives the first header"
        ((case Gzip.decompressTo (W8V.concat [named, a]) of
              ({ filename = SOME "n", mtime = 5, os = Gzip.OSUnix }, out) =>
                vecEq (out, strBytes "xa")
            | _ => false) handle _ => false);
      raisesGzip "trailing byte" (fn () => Gzip.decompress (W8V.concat [a, bytes [0]]));
      raisesGzip "trailing half of a magic number"
        (fn () => Gzip.decompress (W8V.concat [a, bytes [0x1f]]));
      raisesGzip "truncated second member"
        (fn () => Gzip.decompress (W8V.concat [a, truncate (b, 1)]));
      raisesGzip "corrupt second member"
        (fn () => Gzip.decompress (W8V.concat [a, corrupt (b, W8V.length b - 1, 1)]));
      Harness.check "every truncation of a dynamic member raises Gzip"
        (List.all
           (fn k => (ignore (Gzip.decompress (truncate (dynamicGz, k + 1))); false)
                    handle Gzip.Gzip _ => true | _ => false)
           (List.tabulate (W8V.length dynamicGz, fn k => k)))
    end

  (* ---------- header field limits ---------- *)

  fun runHeaderFields () =
    let
      val a = Gzip.compress (strBytes "a")
      (* `a` with the given MTIME bytes, lowest first *)
      fun withMtime bs =
        W8V.tabulate (W8V.length a, fn i =>
          if i >= 4 andalso i < 8 then W8.fromInt (List.nth (bs, i - 4)) else W8V.sub (a, i))
      fun header { mtime, filename } =
        { mtime = mtime, os = Gzip.OSUnknown, filename = filename }
      (* Reads as `t` seconds; the `mtime` field is `t` itself if that fits an
         `int`, else `t` - 2^32; and writing the header back gives the same
         bytes. *)
      fun mtimeIs name (bs, t : IntInf.int) =
        let
          fun hdr () = #1 (Gzip.decompressTo (withMtime bs))
          val fits = case Int.maxInt of NONE => true | SOME m => t <= Int.toLarge m
        in
          Harness.check name ((Gzip.mtimeSeconds (hdr ()) = t) handle _ => false);
          Harness.check (name ^ ": field and write-back")
            ((Int.toLarge (#mtime (hdr ())) = (if fits then t else t - 4294967296)
              andalso vecEq (Gzip.compressWith (hdr ()) (strBytes "a"), withMtime bs))
             handle _ => false)
        end
    in
      Harness.section "header fields";
      mtimeIs "mtime 0x12345678" ([0x78, 0x56, 0x34, 0x12], 305419896);
      mtimeIs "mtime 0x7FFFFFFF" ([0xFF, 0xFF, 0xFF, 0x7F], 2147483647);
      mtimeIs "mtime 0x80000000" ([0, 0, 0, 0x80], 2147483648);
      mtimeIs "mtime 0xFFFFFFFF" ([0xFF, 0xFF, 0xFF, 0xFF], 4294967295);
      (* 2^32 is only an `int` where `int` is wide enough *)
      Harness.check "mtime of 2^32 is refused"
        ((ignore (Gzip.compressWith
                    (header { mtime = Int.fromLarge 4294967296, filename = NONE })
                    (bytes [])); false)
         handle Gzip.Gzip _ => true | Overflow => true);
      List.app
        (fn flg =>
           raisesGzip ("reserved FLG bit " ^ Int.toString flg)
             (fn () => Gzip.decompress (corrupt (a, 3, flg))))
        [0x20, 0x40, 0x80, 0xE0];
      yields "FTEXT is not a reserved bit" (corrupt (a, 3, 0x01), "a");
      List.app
        (fn (what, name) =>
           raisesGzip ("NUL " ^ what ^ " a filename")
             (fn () => Gzip.compressWith (header { mtime = 0, filename = SOME name })
                                         (strBytes "x")))
        [("inside", "a\000b"), ("ending", "a\000")];
      Harness.check "empty filename round-trips"
        (#filename (#1 (Gzip.decompressTo
           (Gzip.compressWith (header { mtime = 0, filename = SOME "" }) (bytes []))))
         = SOME "")
    end

  fun run () =
    ( runRoundTrip ()
    ; runHeader ()
    ; runErrors ()
    ; runHeaderApi ()
    ; runFraming ()
    ; runHeaderFields ()
    ; runInterop () )
end
