(* sse.sml - pure codec for the text/event-stream (Server-Sent Events) wire
   format. See sse.sig for the rules. No IO, no sockets, no clock. *)

structure Sse :> SSE =
struct

  type event = { event : string option
               , data  : string
               , id    : string option
               , retry : int option }

  exception Invalid of string

  fun hasChar c s = CharVector.exists (fn d => d = c) s

  (* ---- line splitting on LF / CR / CRLF ----

     A terminator ends the current line. A non-empty remainder after the last
     terminator is also a line; a trailing terminator does not create an extra
     empty line. *)
  fun splitLines s =
    let
      val n = String.size s
      fun emit (start, i, acc) = String.substring (s, start, i - start) :: acc
      fun loop (i, start, acc) =
        if i >= n then
          (if i > start then List.rev (emit (start, i, acc)) else List.rev acc)
        else
          (case String.sub (s, i) of
             #"\n" => loop (i + 1, i + 1, emit (start, i, acc))
           | #"\r" =>
               let val j = if i + 1 < n andalso String.sub (s, i + 1) = #"\n"
                           then i + 2 else i + 1
               in loop (j, j, emit (start, i, acc)) end
           | _ => loop (i + 1, start, acc))
    in loop (0, 0, []) end

  fun indexOfColon line =
    let
      val n = String.size line
      fun go i = if i >= n then NONE
                 else if String.sub (line, i) = #":" then SOME i
                 else go (i + 1)
    in go 0 end

  (* split a `field: value` line; strip a single leading space from value. *)
  fun parseField line =
    case indexOfColon line of
      NONE => (line, "")
    | SOME i =>
        let
          val field = String.substring (line, 0, i)
          val rest = String.extract (line, i + 1, NONE)
          val value = if String.size rest > 0 andalso String.sub (rest, 0) = #" "
                      then String.extract (rest, 1, NONE)
                      else rest
        in (field, value) end

  fun allDigits s = String.size s > 0 andalso CharVector.all Char.isDigit s

  (* accumulator for the current block; data is stored in reverse order. *)
  type acc = { event : string option
             , data  : string list
             , id    : string option
             , retry : int option }

  val emptyAcc : acc = { event = NONE, data = [], id = NONE, retry = NONE }

  fun update (acc : acc, field, value) =
    case field of
      "event" => { event = SOME value, data = #data acc, id = #id acc, retry = #retry acc }
    | "data"  => { event = #event acc, data = value :: #data acc, id = #id acc, retry = #retry acc }
    | "id"    =>
        if hasChar #"\000" value then acc
        else { event = #event acc, data = #data acc, id = SOME value, retry = #retry acc }
    | "retry" =>
        (* Parse via IntInf and bound to 32-bit so a large untrusted retry never
           raises Overflow (Int.fromString does past 2^31 on 32-bit MLton, but
           not on 63-bit Poly/ML — a crash and a cross-compiler divergence). An
           out-of-range value is left unset, like any value that cannot apply. *)
        if allDigits value then
          (case IntInf.fromString value of
             SOME n =>
               if n >= ~2147483648 andalso n <= 2147483647
               then { event = #event acc, data = #data acc, id = #id acc, retry = SOME (IntInf.toInt n) }
               else acc
           | NONE => acc)
        else acc
    | _ => acc

  (* dispatch: only emit when at least one data field was present. *)
  fun dispatch (acc : acc) : event option =
    case List.rev (#data acc) of
      [] => NONE
    | ds => SOME { event = #event acc
                 , data = String.concatWith "\n" ds
                 , id = #id acc
                 , retry = #retry acc }

  fun dropBom s =
    if String.isPrefix "\239\187\191" s then String.extract (s, 3, NONE) else s

  fun decode s =
    let
      val lines = splitLines (dropBom s)
      fun step (line, (acc, out)) =
        if line = "" then
          (case dispatch acc of
             SOME e => (emptyAcc, e :: out)
           | NONE => (emptyAcc, out))
        else if String.isPrefix ":" line then (acc, out)
        else
          let val (f, v) = parseField line
          in (update (acc, f, v), out) end
      val (lastAcc, out) = List.foldl step (emptyAcc, []) lines
      val out = case dispatch lastAcc of SOME e => e :: out | NONE => out
    in List.rev out end

  fun decodeOne s =
    case decode s of
      e :: _ => SOME e
    | [] => NONE

  (* ---- encoding ---- *)
  fun fieldLine (field, value) =
    field ^ ":" ^ (if value = "" then "" else " " ^ value)

  (* `event` and `id` occupy exactly one line each. *)
  fun oneLine (field, value) =
    if hasChar #"\n" value orelse hasChar #"\r" value
    then raise Invalid (field ^ " contains a line break")
    else fieldLine (field, value)

  fun idLine value =
    if hasChar #"\000" value then raise Invalid "id contains NUL"
    else oneLine ("id", value)

  fun retryLine n =
    if n < 0 then raise Invalid "retry is negative"
    else fieldLine ("retry", Int.toString n)

  (* the lines of `data`, ended by LF, CR or CRLF. Unlike `splitLines` a
     trailing terminator is followed by one more (empty) line. *)
  fun dataLinesOf s =
    if s = "" then [""]
    else case String.sub (s, String.size s - 1) of
           #"\n" => splitLines s @ [""]
         | #"\r" => splitLines s @ [""]
         | _ => splitLines s

  fun encodeOne ({event, data, id, retry} : event) =
    let
      val evLines    = case event of SOME s => [oneLine ("event", s)] | NONE => []
      val idLines    = case id    of SOME s => [idLine s] | NONE => []
      val retryLines = case retry of SOME n => [retryLine n] | NONE => []
      val dataLines  = List.map (fn d => fieldLine ("data", d)) (dataLinesOf data)
      val all = evLines @ idLines @ retryLines @ dataLines
    in
      String.concat (List.map (fn l => l ^ "\n") all) ^ "\n"
    end

  fun encode events = String.concat (List.map encodeOne events)
end
