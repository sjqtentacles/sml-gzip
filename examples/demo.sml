(* demo.sml - gzip container round-trips: default vs custom header, and a
   corrupted-stream error path. Deterministic: no timestamps, no randomness. *)

structure G = Gzip

fun osName G.OSUnix = "Unix"
  | osName G.OSUnknown = "Unknown"
  | osName (G.OSOther n) = "Other(" ^ Int.toString n ^ ")"

val data = Byte.stringToBytes "the quick brown fox jumps over the lazy dog\n"
val () = print ("Input:  " ^ Int.toString (Word8Vector.length data) ^ " bytes\n")

val gz = G.compress data
val () = print ("Compressed (default header): " ^ Int.toString (Word8Vector.length gz) ^ " bytes\n")

val back = G.decompress gz
val () = print ("Round-trip matches input:    " ^ Bool.toString (data = back) ^ "\n")

val () = print "\nCustom header (Unix OS, filename, zero mtime):\n"
val myHeader = { mtime = 0, os = G.OSUnix, filename = SOME "fox.txt" }
val gz2 = G.compressWith myHeader data
val (hdr2, body2) = G.decompressTo gz2
val () = print ("  os       = " ^ osName (#os hdr2) ^ "\n")
val () = print ("  mtime    = " ^ Int.toString (#mtime hdr2) ^ "\n")
val () = print ("  filename = " ^ (case #filename hdr2 of SOME s => s | NONE => "(none)") ^ "\n")
val () = print ("  body matches input: " ^ Bool.toString (body2 = data) ^ "\n")

val () = print "\nCorrupted stream (magic byte zeroed):\n"
val bad = Word8Vector.tabulate (Word8Vector.length gz, fn i =>
             if i = 0 then 0wx00 else Word8Vector.sub (gz, i))
val () =
  (let val _ = G.decompress bad in print "  (no exception raised)\n" end)
  handle G.Gzip msg => print ("  Gzip \"" ^ msg ^ "\"\n")
