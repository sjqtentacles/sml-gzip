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

  fun run () =
    ( runRoundTrip ()
    ; runHeader ()
    ; runErrors ()
    ; runHeaderApi ()
    ; runInterop () )
end
