# sml-sse

[![CI](https://github.com/sjqtentacles/sml-sse/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-sse/actions/workflows/ci.yml)

A pure Standard ML codec for **Server-Sent Events** — encode and decode the
`text/event-stream` wire format from the WHATWG HTML specification.

This is a pure string &lt;-&gt; event-model codec: **no sockets, no IO, no clock**.
`decode` turns a complete event-stream string into a list of events, and
`encode` turns events back into the canonical wire format. The same inputs
always produce the same outputs under **MLton** and **Poly/ML**.

An event is a record:

```sml
type event = { event : string option   (* `event:`; NONE = default "message" *)
             , data  : string          (* `data:` lines joined with "\n" *)
             , id    : string option   (* `id:` field *)
             , retry : int option }     (* `retry:` reconnection time, ms *)
```

## Decoding rules

Following the WHATWG line-by-line stream parser:

- one leading UTF-8 byte order mark is dropped;
- lines are split on **LF**, **CR**, or **CRLF**;
- a line beginning with `:` is a comment and is ignored;
- a `field: value` line strips a single leading space after the colon;
- a line with no colon is a field with an empty value;
- `data` fields accumulate, joined by `"\n"`;
- `event`, `id`, and `retry` take their last value in a block;
- an `id` value containing U+0000 is ignored;
- `retry` is only set when the value is all ASCII digits;
- a blank line dispatches the accumulated block as an event, but only when at
  least one `data` field was seen (matching the spec, which does not dispatch
  with an empty data buffer);
- any block still pending at end-of-input is dispatched the same way.

Encoding emits a deterministic field order (`event`, `id`, `retry`, `data`),
one `data:` line per line of `data`, and a trailing blank line per event.
Lines of `data` end at LF, CR or CRLF, so a CR in `data` decodes back as
`"\n"`. An event with no wire form raises `Invalid`: a CR or LF in `event` or
`id`, a NUL in `id`, or a negative `retry`.

## API

```sml
structure Sse : sig
  type event = { event : string option
               , data  : string
               , id    : string option
               , retry : int option }
  exception Invalid of string                  (* raised by encode, encodeOne *)
  val decode    : string -> event list        (* parse a whole stream *)
  val decodeOne : string -> event option       (* parse a single block *)
  val encode    : event list -> string         (* canonical wire format *)
  val encodeOne : event -> string
end
```

## Example

```sml
val [e] = Sse.decode "event: add\ndata: line1\ndata: line2\n\n"
(* e = {event = SOME "add", data = "line1\nline2", id = NONE, retry = NONE} *)

val s = Sse.encodeOne {event = NONE, data = "x", id = SOME "42", retry = SOME 3000}
(* s = "id: 42\nretry: 3000\ndata: x\n\n" *)

(* comments are dropped, multi-line data joins with "\n", round-trips: *)
val evs = Sse.decode ": keepalive\ndata: a\ndata: b\n\n"
val true = (Sse.decode (Sse.encode evs) = evs)
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Decoded events from the stream:
  [0] event=- id=- retry=- data=hello
  [1] event=add id=- retry=- data=line1\nline2
  [2] event=- id=42 retry=3000 data=x

Decoded 3 events.

Re-encoded canonical stream:
  | data: hello
  | 
  | event: add
  | data: line1
  | data: line2
  | 
  | id: 42
  | retry: 3000
  | data: x
  | 
  | 

Round-trips: true
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-sse
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-sse/sse.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                   smlpkg manifest
Makefile                                  MLton + Poly/ML targets
.github/workflows/ci.yml                  CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-sse/
  sse.sig    SSE signature
  sse.sml    codec implementation
  sources.mlb / sse.mlb
examples/
  demo.sml   decode + re-encode walkthrough
test/
  harness.sml    shared assertion harness
  test.sml       canonical WHATWG stream vectors (57 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

57 deterministic checks against canonical `text/event-stream` vectors:
comment handling, single/multi-line `data`, leading-space stripping, named
`event`, `id`/`retry` (digits-only) fields, last-value-wins, multiple events
per stream, blocks with no data not dispatched, **CRLF / bare-CR / mixed**
line endings, trailing blocks at EOF, `decodeOne`, canonical encode field
order, an **oversized `retry`** left unset, and full `decode`/`encode`
round-trips. Run `make all-tests` to verify byte-identical output under both
compilers.

The `retry:` field is parsed with a bounded 32-bit check, so a large untrusted
value can never raise `Overflow`. This keeps output identical across MLton
(32-bit `int`) and Poly/ML (63-bit `int`): a `retry` outside the 32-bit range is
left unset (`retry = NONE`), just like a non-numeric value.

## License

MIT. See [LICENSE](LICENSE).
