# ag-gRPC 1.5.11

**Release date:** 2026-12-05

## Bug Fixes

- **Client interceptors and channel default metadata now take effect.**
  `channel-add-interceptor` and `channel-set-default-metadata` stored their
  values on the channel, but no call path ever read them, so every client
  interceptor (logging, metrics, `metadata-interceptor`, tracing) silently did
  nothing and default metadata never reached the server. Both now run on
  `call-unary`, server streaming, client streaming and bidirectional streaming,
  and so on the generated stubs:
  - Default metadata is merged with per-call metadata; a per-call entry
    replaces a default with the same key (case-insensitive).
  - `client-interceptor-call-start` runs in chain order before the request
    headers are sent. Whatever `(getf call-info :metadata)` holds afterwards is
    what is sent. A call-start error aborts the call and runs call-end for the
    interceptors already started.
  - `client-interceptor-call-end` runs exactly once, in reverse order, on
    success, on a non-OK status and on a signalled error. Its `error` argument
    is NIL on OK, a `grpc-status-error` for a non-OK status, or the signalled
    condition; a stream released before it finished gets CANCELLED. Its
    returned response replaces the unary or client-streaming result.
  - `client-interceptor-send-message` and `-recv-message` run for streaming
    messages.

  The README documents the full `call-info` contract. A channel with no
  interceptors and no default metadata takes the previous path.

- **Stream buffers are not freed while another thread still uses them.**
  `connection-close` disposed the socket's fd-stream buffers even while a
  frame writer held the write lock or a reader was part-way through a frame, a
  use-after-free on the buffer (GitHub #29, #30). Close now claims
  finalization once and disposes the socket only after readers drain and the
  write lock is free, on a helper thread if necessary, so close never blocks
  on a stalled peer. The server routes every client-socket disposal through
  `connection-close`.

- **Shutdown wakes blocked handlers and the accept loop.** Stopping a server
  now wakes a thread blocked in `accept` (closing the listener does not do so
  on every usocket backend) and wakes streaming handlers blocked in
  `stream-recv` when their stream is reset or the connection is torn down,
  instead of leaving them stranded.

- **Streaming deadlines and cancellation clean up deterministically.** The
  call's cancel context now propagates through the streaming path, so a
  deadline or client cancellation releases resources and reports its status
  even when the handler body exits non-locally. This also fixes an
  out-of-scope reference that left the final cancellation check reading an
  unbound variable.

## New Features

- **Optional per-source-IP connection cap.** `make-grpc-server` accepts
  `:max-connections-per-ip`. A source address already at its cap has further
  connections shed at once, so one peer cannot take every slot of the global
  `:max-connections` pool. The default, NIL, keeps the previous behaviour.

## Tests

New `client-interceptor-tests` suite exercising default metadata and every
interceptor hook on all four call types against an in-process server, plus
tests for deferred socket disposal, shutdown wake-up and the per-IP cap. Full
suite green (433 checks).

## Compatibility

- Interceptors and default metadata that were previously installed but inert
  now run. Review any interceptor that was registered but never exercised.
- Per-call `:metadata` may now also be an alist.
- `channel-set-default-metadata` and `effective-call-metadata` are now
  exported.
- The channel retry policy is kept in its own slot rather than in the
  default-metadata slot; `channel-set-retry-policy` and
  `channel-get-retry-policy` are unchanged.
