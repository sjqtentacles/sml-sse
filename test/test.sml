(* Tests for sml-sse: the text/event-stream codec. Reference vectors are real
   SSE streams taken from the WHATWG HTML "Server-sent events" examples and
   hand-checked event models. *)

structure Tests =
struct
  open Harness

  type event = Sse.event

  fun optStr NONE = "NONE"
    | optStr (SOME s) = "SOME \"" ^ s ^ "\""
  fun optInt NONE = "NONE"
    | optInt (SOME n) = "SOME " ^ Int.toString n

  fun evtToString ({event, data, id, retry} : event) =
    "{event=" ^ optStr event ^ ", data=\"" ^ data ^ "\", id="
    ^ optStr id ^ ", retry=" ^ optInt retry ^ "}"

  fun listToString xs = "[" ^ String.concatWith "; " (List.map evtToString xs) ^ "]"

  fun checkEvents name (expected, actual) =
    if expected = actual then (check name true)
    else (check (name ^ ": " ^ listToString expected ^ " <> " ^ listToString actual) false)

  fun checkEvent name (expected, actual) =
    if expected = actual then check name true
    else check (name ^ ": expected " ^ evtToString expected) false

  val msg : string option * string * string option * int option -> event =
    fn (e, d, i, r) => {event = e, data = d, id = i, retry = r}

  fun runAll () =
    let
      (* ---------------------------------------------------------- *)
      val () = section "decode: comments are ignored"
      val () = checkEvents "comment-only stream -> no events"
                 ([], Sse.decode ": keepalive\n\n")
      val () = checkEvents "comment then data -> one event, comment dropped"
                 ([msg (NONE, "hi", NONE, NONE)],
                  Sse.decode ": this is a comment\ndata: hi\n\n")

      (* ---------------------------------------------------------- *)
      val () = section "decode: single data field"
      val () = checkEvents "plain data"
                 ([msg (NONE, "hello", NONE, NONE)],
                  Sse.decode "data: hello\n\n")
      val () = checkEvents "leading space stripped only once"
                 ([msg (NONE, " spaced", NONE, NONE)],
                  Sse.decode "data:  spaced\n\n")
      val () = checkEvents "no space after colon"
                 ([msg (NONE, "tight", NONE, NONE)],
                  Sse.decode "data:tight\n\n")
      val () = checkEvents "empty data value -> empty string"
                 ([msg (NONE, "", NONE, NONE)],
                  Sse.decode "data:\n\n")

      (* ---------------------------------------------------------- *)
      val () = section "decode: multi-line data joined with \\n"
      val () = checkEvents "two data lines"
                 ([msg (NONE, "line1\nline2", NONE, NONE)],
                  Sse.decode "data: line1\ndata: line2\n\n")
      val () = checkEvents "three data lines incl. blank middle"
                 ([msg (NONE, "a\n\nb", NONE, NONE)],
                  Sse.decode "data: a\ndata:\ndata: b\n\n")

      (* ---------------------------------------------------------- *)
      val () = section "decode: named event"
      val () = checkEvents "event: add"
                 ([msg (SOME "add", "73", NONE, NONE)],
                  Sse.decode "event: add\ndata: 73\n\n")

      (* ---------------------------------------------------------- *)
      val () = section "decode: id and retry"
      val () = checkEvents "id + retry + data"
                 ([msg (SOME "x", "y", SOME "42", SOME 3000)],
                  Sse.decode "id: 42\nretry: 3000\nevent: x\ndata: y\n\n")
      val () = checkEvents "retry digits-only sets value"
                 ([msg (NONE, "z", NONE, SOME 10000)],
                  Sse.decode "retry: 10000\ndata: z\n\n")
      val () = checkEvents "retry non-digits ignored"
                 ([msg (NONE, "z", NONE, NONE)],
                  Sse.decode "retry: 3000ms\ndata: z\n\n")
      val () = checkEvents "last event/id/retry wins"
                 ([msg (SOME "second", "d", SOME "9", SOME 200)],
                  Sse.decode "event: first\nevent: second\nid: 8\nid: 9\nretry: 100\nretry: 200\ndata: d\n\n")

      (* ---------------------------------------------------------- *)
      (* Int.fromString raises Overflow past 2^31 on MLton (32-bit int) but not
         on Poly/ML (63-bit int): a crash AND a byte-identical divergence. An
         oversized all-digit retry must be left unset (retry = NONE, as with any
         value that cannot be applied), never raise Overflow. *)
      val () = section "decode: oversized retry left unset (no Overflow)"
      fun outcome thunk =
        (thunk (); "ok") handle Overflow => "overflow" | _ => "other"
      (* 2^31 (2147483648) — the boundary that overflows 32-bit int. *)
      val () = checkString "retry 2147483648 never raises Overflow"
                 ("ok", outcome (fn () => Sse.decode "retry: 2147483648\ndata: z\n\n"))
      val () = checkEvents "retry 2147483648 leaves retry unset"
                 ([msg (NONE, "z", NONE, NONE)],
                  Sse.decode "retry: 2147483648\ndata: z\n\n")
      (* 12-digit value — well past 2^31. *)
      val () = checkEvents "retry 999999999999 leaves retry unset"
                 ([msg (NONE, "z", NONE, NONE)],
                  Sse.decode "retry: 999999999999\ndata: z\n\n")
      (* In-range boundary still sets retry. *)
      val () = checkEvents "retry 2147483647 sets value (in range)"
                 ([msg (NONE, "z", NONE, SOME 2147483647)],
                  Sse.decode "retry: 2147483647\ndata: z\n\n")

      (* ---------------------------------------------------------- *)
      val () = section "decode: multiple events in a stream"
      val () = checkEvents "three events dispatched in order"
                 ([msg (NONE, "1", NONE, NONE),
                   msg (SOME "add", "2", NONE, NONE),
                   msg (NONE, "3", SOME "c", NONE)],
                  Sse.decode "data: 1\n\nevent: add\ndata: 2\n\nid: c\ndata: 3\n\n")
      val () = checkEvents "block with only event/id (no data) is not dispatched"
                 ([msg (NONE, "real", NONE, NONE)],
                  Sse.decode "event: ping\nid: 7\n\ndata: real\n\n")

      (* ---------------------------------------------------------- *)
      val () = section "decode: CRLF and CR line endings"
      val () = checkEvents "CRLF terminators"
                 ([msg (SOME "add", "73", NONE, NONE)],
                  Sse.decode "event: add\r\ndata: 73\r\n\r\n")
      val () = checkEvents "bare CR terminators"
                 ([msg (NONE, "a\nb", NONE, NONE)],
                  Sse.decode "data: a\rdata: b\r\r")
      val () = checkEvents "mixed CRLF and LF"
                 ([msg (NONE, "x\ny", NONE, NONE)],
                  Sse.decode "data: x\r\ndata: y\n\r\n")

      (* ---------------------------------------------------------- *)
      val () = section "decode: trailing block without final blank line"
      val () = checkEvents "pending block dispatched at EOF"
                 ([msg (NONE, "tail", NONE, NONE)],
                  Sse.decode "data: tail")
      val () = checkEvents "empty input -> no events"
                 ([], Sse.decode "")

      (* ---------------------------------------------------------- *)
      val () = section "decodeOne"
      val () = checkBool "decodeOne with data -> SOME"
                 (true, Option.isSome (Sse.decodeOne "data: solo\n\n"))
      val () = checkEvent "decodeOne value"
                 (msg (SOME "tick", "1", NONE, NONE),
                  valOf (Sse.decodeOne "event: tick\ndata: 1\n\n"))
      val () = checkBool "decodeOne with no data -> NONE"
                 (true, not (Option.isSome (Sse.decodeOne "event: ping\n\n")))
      val () = checkBool "decodeOne on comment -> NONE"
                 (true, not (Option.isSome (Sse.decodeOne ": comment\n\n")))

      (* ---------------------------------------------------------- *)
      val () = section "encodeOne: canonical field order"
      val () = checkString "plain data"
                 ("data: hello\n\n", Sse.encodeOne (msg (NONE, "hello", NONE, NONE)))
      val () = checkString "named event before data"
                 ("event: add\ndata: 73\n\n", Sse.encodeOne (msg (SOME "add", "73", NONE, NONE)))
      val () = checkString "order event,id,retry,data"
                 ("event: x\nid: 42\nretry: 3000\ndata: y\n\n",
                  Sse.encodeOne (msg (SOME "x", "y", SOME "42", SOME 3000)))
      val () = checkString "multi-line data -> one data: line each"
                 ("data: line1\ndata: line2\n\n",
                  Sse.encodeOne (msg (NONE, "line1\nline2", NONE, NONE)))
      val () = checkString "empty data -> bare data: line"
                 ("data:\n\n", Sse.encodeOne (msg (NONE, "", NONE, NONE)))

      (* ---------------------------------------------------------- *)
      val () = section "encode: list concatenation"
      val () = checkString "two events back to back"
                 ("data: 1\n\nevent: add\ndata: 2\n\n",
                  Sse.encode [msg (NONE, "1", NONE, NONE),
                              msg (SOME "add", "2", NONE, NONE)])
      val () = checkString "empty list -> empty string"
                 ("", Sse.encode [])

      (* ---------------------------------------------------------- *)
      val () = section "round-trip: decode . encode . decode"
      val events = [ msg (NONE, "line1\nline2", NONE, NONE)
                   , msg (SOME "add", "73", NONE, NONE)
                   , msg (SOME "x", "y", SOME "42", SOME 3000)
                   , msg (NONE, " leading space kept", SOME "id-1", NONE)
                   , msg (NONE, "", NONE, NONE) ]
      val () = checkEvents "decode(encode evs) = evs"
                 (events, Sse.decode (Sse.encode events))
      val () = checkEvents "decode(encode(decode s)) = decode s"
                 (let val s = "event: add\ndata: a\ndata: b\n\nid: 9\nretry: 5000\ndata: c\n\n"
                      val d = Sse.decode s
                  in d end,
                  Sse.decode (Sse.encode (Sse.decode
                    "event: add\ndata: a\ndata: b\n\nid: 9\nretry: 5000\ndata: c\n\n")))
    in
      Harness.run ()
    end

  val run = runAll
end
