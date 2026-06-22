(* demo.sml - decode a small text/event-stream into events and re-encode them
   to the canonical wire format. Deterministic: identical output on every run
   and on both compilers. *)

val stream =
  String.concat
    [ ": keepalive comment\n"
    , "data: hello\n\n"
    , "event: add\n"
    , "data: line1\n"
    , "data: line2\n\n"
    , "id: 42\n"
    , "retry: 3000\n"
    , "data: x\n\n" ]

fun optStr NONE = "-"
  | optStr (SOME s) = s
fun optInt NONE = "-"
  | optInt (SOME n) = Int.toString n

val events = Sse.decode stream

val () = print "Decoded events from the stream:\n"
val () =
  ignore (List.foldl
    (fn ({event, data, id, retry}, i) =>
       (print ("  [" ^ Int.toString i ^ "] event=" ^ optStr event
               ^ " id=" ^ optStr id ^ " retry=" ^ optInt retry
               ^ " data=" ^ String.toString data ^ "\n");
        i + 1))
    0 events)

val () = print ("\nDecoded " ^ Int.toString (List.length events) ^ " events.\n")

val () = print "\nRe-encoded canonical stream:\n"
val reencoded = Sse.encode events
val () =
  List.app (fn line => print ("  | " ^ line ^ "\n"))
           (String.fields (fn c => c = #"\n") reencoded)

val () =
  print ("\nRound-trips: "
         ^ Bool.toString (Sse.decode reencoded = events) ^ "\n")
