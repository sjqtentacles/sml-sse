(* sse.sig

   Server-Sent Events (SSE) codec: pure encode/decode of the
   `text/event-stream` wire format described by the WHATWG HTML
   specification (the "Server-sent events" section).

   This is a *pure* string <-> event-model codec. There are no sockets, no
   IO and no clock: `decode` turns a complete event-stream string into a list
   of events, and `encode` turns events back into the canonical wire format.
   The same inputs always produce the same outputs under MLton and Poly/ML.

   An `event` is a record:

     { event : string option   (* the `event:` field; NONE = default "message" *)
     , data  : string          (* `data:` lines joined with "\n" *)
     , id    : string option   (* the `id:` field *)
     , retry : int option }     (* `retry:` reconnection time, ms; digits only *)

   Decoding rules (per the WHATWG line-by-line stream parser):
     - one leading UTF-8 byte order mark is dropped;
     - lines are split on LF, CR, or CRLF;
     - a line beginning with `:` is a comment and is ignored;
     - a `field: value` line strips a single leading space after the colon;
     - a line with no colon is treated as a field with an empty value;
     - `data` fields accumulate, joined by "\n";
     - `event`, `id` and `retry` take their last value in a block;
     - an `id` value containing U+0000 is ignored;
     - `retry` is only set when the value is all ASCII digits;
     - a blank line dispatches the accumulated block as an event, but only
       when at least one `data` field was seen (matches the spec, which does
       not dispatch when the data buffer is empty);
     - any block still pending at end-of-input is dispatched the same way.

   Encoding emits the canonical stream with a deterministic field order
   (event, id, retry, data), one `data:` line per line of `data`, and a
   trailing blank line terminating each event. Lines of `data` end at LF, CR
   or CRLF, so a CR inside `data` decodes back as "\n". An event that has no
   wire form is rejected with `Invalid` (see below). *)

signature SSE =
sig
  type event = { event : string option
               , data  : string
               , id    : string option
               , retry : int option }

  (* Raised by `encode` and `encodeOne` when `event` or `id` contains CR or LF
     (it would forge further lines), `id` contains NUL (decoders ignore such an
     id), or `retry` is negative (only digits are allowed). *)
  exception Invalid of string

  (* Parse a whole event stream into the events it dispatches, in order. *)
  val decode    : string -> event list

  (* Parse a single block; SOME event when a `data` field was present. *)
  val decodeOne : string -> event option

  (* Serialise events to the canonical `text/event-stream` wire format. *)
  val encode    : event list -> string

  (* Serialise a single event (its field lines plus a trailing blank line). *)
  val encodeOne : event -> string
end
