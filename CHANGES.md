## dev

- cohttp-server-lwt-unix: the trailers of a request body are limited to 16 KiB,
  as in the other servers. (#1247 @balat)

- cohttp-server-lwt-unix: a handler can answer without reading the request body,
  or do something else before it reads it. This was an assertion failure, even
  for a request without a body. An unread body is skipped, up to 256 KiB as in
  the other servers. (#1247 @balat)

- cohttp-server-lwt-unix: the connection ends when the handler fails without a
  response, or when the response cannot be sent. It used to stay open for ever.
  A second call to `Context.respond` fails. If the request body is invalid, the
  handler can still answer before the connection ends. (#1247 @balat)

- cohttp-server-lwt-unix: with a slow client, the end of a response with
  `Connection: close` could be lost. (#1247 @balat)

- cohttp-server-lwt-unix: the end of the input no longer closes the input
  channel in the middle of a request. This closed the socket, so a handler could
  not answer a request whose body was cut short. All the Unix errors on the
  input end the connection, such as `ETIMEDOUT`, and not only `ECONNRESET`.
  (#1247 @balat)

- cohttp-server-lwt-unix: `SIGPIPE` is ignored, as with cohttp-lwt-unix. A client
  could stop the program by leaving during a response. (#1247 @balat)

- cohttp-server-lwt-unix: without `on_exn`, a client could also stop the program
  with an invalid request body, or by leaving during a response: the failure of
  the handler went to `Lwt.async_exception_hook`, which ends the program by
  default. The hook is no longer called in these cases. An `on_exn` function
  still gets these exceptions. (#1247 @balat)

- cohttp-server-lwt-unix: log the errors of the connections, with the source
  `cohttp.server.lwt.unix`. New dependency on `logs`. (#1247 @balat)

## v7.0.0 (2026-12-28)

### Build requirements

- all packages: require Dune 3.23 or later. (#1187 @avsm, review by @samoht)

- cohttp-async: TLS support requires `async_ssl` v0.17.0 or later. The
  dependency remains optional. (#1194 @avsm)

- cohttp-eio, cohttp-bench: require Eio 1.4 or later. (#1157 @talex5)

- cohttp-lwt-unix: conflicts with lwt.6.1.3 and lwt.6.1.4 (ocsigen/lwt#1172)

### API changes

Existing module interfaces are unchanged, but several behaviours have changed
to tighten up security and robustness to unusual HTTP traffic.

#### Breaking changes

- http: `Http.Private.Parser.parse_request` now returns `Error (Msg _)` for a
  missing HTTP version, a header line without a colon or a folded header
  line. Returning `Error Partial` left the connection waiting for more input.
  The parser also rejects control characters in the method or request target
  and LF or NUL in header values. (#1156, #1182 @balat @avsm)

- http: `Http.Private.Parser.parse_request` returns `Error (Msg _)` for a
  request method that is not a token, such as an empty method or `G(T`. Servers
  used to pass these to the handler. (#1212 @avsm)

- http: `Http.Private.Parser.parse_request` returns `Error (Msg _)` for requests
  with both `Transfer-Encoding` and `Content-Length`, repeated or invalid
  `Content-Length` fields, or a transfer coding list that does not end in
  `chunked`. Requests with `Content-Range` must also supply an explicit
  `Content-Length` or `Transfer-Encoding`. (#1189 @avsm)

- http: `Http.Private.Parser.parse_request` accepted
  `Transfer-Encoding: chunked, chunked` but only one layer was decoded. It now
  returns `Error (Msg _)`. (#1239 @avsm)

- http: the `read_line` function in `Http_bytebuffer.Bytebuffer.Make` raises
  `Failure "HTTP line too long"` when a line exceeds 16 KiB including CRLF,
  even across multiple reads. Discard the connection after this error.
  (#1192 @avsm)

- http: `Http.Private.Parser.parse_chunk_length` returns `Error (Msg _)` for a
  chunk-size line without a hexadecimal digit, such as an empty line or a
  lone extension. It used to return a size of zero, which ended the body, so
  a server could read the bytes that followed as another request. (#1212 @avsm)

- http, cohttp: `Http.Request.has_body` and `Cohttp.Request.has_body` now use
  the framing headers regardless of the HTTP method. Both return `Yes` for
  GET/HEAD requests with a positive `Content-Length` or chunked encoding. With
  no framing headers, they return `No` even for methods such as POST that used
  to return `Unknown`. (#1152 @thevilledev @talex5)

- cohttp: `Cookie.Set_cookie_hdr.serialize` and
  `Cookie.Cookie_hdr.serialize` raise `Invalid_argument` if a cookie name,
  value, path or domain contains `;`, CR, LF or NUL. These characters could
  introduce extra cookie attributes or header lines. (#1183 @avsm)

- cohttp: `Response.read` returns `Invalid "Invalid Content-Length"` when
  the `Content-Length` of a response is not a number, or has several values that
  differ. The clients used the last value, or read until the connection closed.
  Equal values are joined into one, and `Content-Length` is removed from a
  chunked response. (#1218 @avsm)

- cohttp: `Response.read` returns `Invalid "Response header too large"`
  when the header lines together exceed 16 KiB, counting all CRLFs. This
  bounds the memory used by many short header lines. The status line only has
  the limit of a single line. Discard the connection after this error.
  (#1199, #1212 @avsm)

- cohttp: `Response.read` unfolds obsolete HTTP/1.1 response header
  continuations into the preceding value. A continuation before the first field
  is invalid. Request parsing still rejects folded lines.
  (#1033, #1038, #1200 @askvortsov1 @husong998 @avsm)

- cohttp: `Response.read` returns `Invalid "Invalid or missing header line"`
  when the input ends before the empty line that ends the headers, or when a
  header line does not end in CRLF. It used to return the headers read so far,
  and the clients reported a response cut short as a success. (#1213 @avsm)

- cohttp: `Response.read` returns `Invalid` if the status code
  is not three decimal digits or a new field has no colon. Previously,
  a status such as `HTTP/1.1 BAD` raised `Failure "int_of_string"`, and
  a missing colon caused subsequent headers to be read as the body.
  (#1032, #1082, #1174, #1179 @askvortsov1 @Athishpranav2003 @avsm)

- cohttp: `read_body_chunk` raises `Failure` on an invalid chunk size,
  missing CRLF after chunk data or end of input before the last chunk.
  Previously it returned `Done`, making a truncated body look complete.
  Later reads of the same body also raise `Failure`. (#849, #1181 @mseri @avsm)

- cohttp: `read_body_chunk` also raises `Failure` if the trailer section of a
  chunked body has a line that does not end in CRLF, or lacks its final empty
  line. It used to return `Done`, and a server then read the bytes after a
  line that ends in a bare LF as another request. A body whose sender closes
  the connection straight after the last chunk is now an error. (#1212 @avsm)

- cohttp: on Windows, `Cohttp.Path.normalise` and
  `Cohttp.Path.resolve_local_file` treat backslashes, including percent-encoded
  backslashes, as path separators before resolving `.` and `..`. On Unix,
  backslashes remain part of the filename. (#1193 @avsm)

- cohttp, cohttp-lwt, cohttp-async, cohttp-eio: a client could keep a server
  reading a request body that the handler ignored, without end. The servers now
  close the connection when more than 256 KiB of the body is left. A chunked
  body with more than 16 KiB of trailers is now an error. (#1235 @avsm)

- cohttp, cohttp-server-lwt-unix: reject requests whose request line
  and headers exceed the input buffer (16 KiB by default). The reader reports
  `Request header too large`. Previously, a refill could succeed without
  adding any bytes, causing the reader to loop forever on `cohttp-mirage`
  and `cohttp-server-lwt-unix`. (#1180 @avsm)

- cohttp, cohttp-server-lwt-unix: when input ends before the declared
  `Content-Length`, `read_body_chunk` in cohttp and `Context.read_body` and
  `Context.discard_body` in cohttp-server-lwt-unix now fail with `Failure`.
  Previously, callers could mistake a truncated body for a complete one.
  (#1195 @avsm)

- cohttp-lwt: when the server closes a connection before answering a
  request already sent, only idempotent methods (GET, HEAD, OPTIONS, TRACE,
  PUT, DELETE) fail with `Connection.Retry`. Other methods, such as POST,
  fail with `Failure` because the server may have processed the request.
  `Connection_cache` no longer retries these requests.
  (#1159, #1186 @balat @avsm)

- cohttp-lwt-jsoo: a request that fails, for instance because of DNS, TLS or
  CORS, returned a response with status 0. The call now fails with `Failure`.
  (#1237 @avsm)

- cohttp-lwt-jsoo: responses gained a `Transfer-Encoding` or `Content-Length`
  header that the server did not send. They now keep the headers as received.
  (#1237 @avsm)

- cohttp-lwt-jsoo: if the browser only returns text, characters above U+00FF
  gave a body that is not a valid string. `Client` and `Client_sync` now encode
  the text as UTF-8. (#1237 @avsm)

- cohttp-lwt-jsoo: `Make_client_async` and `Make_client_sync` raise
  `Invalid_argument` if `chunked_response` is `true` and `chunk_size` is zero
  or negative. Such clients used to loop forever on non-empty response
  bodies. (#1178 @avsm)

- cohttp-server-lwt-unix: `Context.read_body` and `Context.discard_body`
  now fail with `Failure` on malformed or truncated chunked requests,
  including chunk sizes outside the RFC 9112 grammar. (#1185 @avsm)

- cohttp-async: the default HTTPS client rejects a certificate that does
  not match the requested hostname. If you pass `ssl_config`, its
  verification policy still applies. (#1194 @avsm)

- cohttp-eio: limit the request line and headers of each request to 16 KiB in
  total, and reply with `400 Bad Request` to larger requests. The
  client raises `Failure "Response header too large"` if the status line or
  the headers of a response exceed 16 KiB. The body is not limited.
  (#1191, #1199, #1212 @avsm, review by @talex5)

- cohttp-eio: only accept lines that end in CRLF when reading response
  headers and chunked bodies, like the other backends. It used to accept a
  bare LF, and a last line without a line ending, so a body cut off in the
  middle of a chunk size could look complete. (#1212 @avsm)

- cohttp-curl: restrict requests and redirects to HTTP and HTTPS.
  Request creation raises `Invalid_argument` for invalid HTTP methods,
  field names or field values. (#1217 @avsm, review by @rgrinberg)

- cohttp-curl, cohttp-curl-lwt, cohttp-curl-async: `Sink.string` buffers at most
  64 MiB, and a larger body is an error. It used to have no limit. Use
  `Sink.string_with_limit ~max_bytes` to set another limit.
  (#1217 @avsm, review by @rgrinberg)

- cohttp-curl-lwt, cohttp-curl-async: return a body error if a transfer fails
  after the response headers arrive. This used to raise an exception. If the
  server closes the connection within the response headers, both the response
  and the body are errors. The response used to never resolve.
  (#1217 @avsm, review by @rgrinberg)

#### Additions

- cohttp: `Cohttp.Private.Header_io.Make(IO)` now provides `read`, which
  returns `Invalid reason` on a header line without a colon. `parse`
  still stops there and returns the headers read so far.
  (#1032, #1179 @askvortsov1 @avsm)

- cohttp-async: `Cohttp_async.Body.Private.pipe_of_body_with_finished` returns
  `(pipe, finished)`. The `finished` value is a `bool Deferred.t` that becomes
  `true` when the whole body has been read, even if the consumer closed the pipe
  early. It becomes `false` if the body goes on for more than `max_skip` bytes
  after that. `pipe_of_body` still returns just the pipe.
  (#1184, #1235 @avsm)

- cohttp-eio: `Cohttp_eio.Server.handle_connection` serves HTTP requests on an
  already connected socket. Applications can supply their own accept loop, and
  tests can use a socket pair without opening a listening port.
  (#961, #1166 @patricoferris @talex5)

### Other fixes

- http: the request parser stays inside the header value when trimming
  its whitespace. For an empty or whitespace-only value, the scan used to
  run on into the rest of the buffer. Parsed values are unchanged. (#1202 @avsm)

- http: `Header.clean_dup` avoids repeated scans and string copies on large
  header lists by grouping fields in a hash table and joining each list
  of values once. Field names remain case-insensitive. (#1190 @avsm)

- http: `Header.get_multi_concat ~list_value_only:true` and `Header.clean_dup`
  missed list headers written with capitals, such as `Accept`, and kept only the
  last value. They now join all the values. (#1239 @avsm)

- http: `read_line` now returns `Some ""` for an unbuffered empty CRLF
  line. (#1169 @avsm)

- http: `Header.get_content_range` and `Header.get_transfer_encoding` no
  longer raise `End_of_file` on a truncated `Content-Range` value such as
  `bytes 0-1/`, and ignore a range whose end is before its start, which gave
  a negative length. Both are now treated as a missing `Content-Range`.
  (#1171 @avsm)

- http: `Header.get_content_range` handles Content-Length values that are
  not a sequence of decimal digits.  Values with a sign, an underscore or
  a radix prefix such as `0x10` are no longer read as numbers. (#1172 @avsm)

- http: `Header.get_transfer_encoding` treats a body as chunked when
  `chunked` is the final transfer coding.
  `Transfer-Encoding: Chunked` and `Transfer-Encoding: gzip, chunked` used to
  fall back to `Content-Length` or to an unknown length. (#1173 @avsm)

- http, cohttp, cohttp-server-lwt-unix: a line break in an outgoing header let
  untrusted data, such as a redirect `Location`, add headers or start another
  message. CR, LF and NUL are now replaced with spaces when headers and request
  lines are written. (#1227 @avsm)

- cohttp: fix docs for `Cohttp.Generic.Client.BASE.call`.
  (#1188, #1197 @talex5 @avsm)

- cohttp: body readers keep returning `Done` after the body has ended
  instead of reading into the next message.
  (#1151, #1157 @thevilledev, review by @talex5)

- cohttp: `Request.make` puts brackets around an IPv6 address in the `Host`
  header, as in `[::1]:8080`. Servers rejected `::1:8080`.
  (#997, #1229 @benjamreis @avsm)

- cohttp: the Accept header lexer builds a quoted string in linear time.
  It used to take time quadratic in the number of escaped quotes, and also
  returned the parts of a quoted string that contains an escaped quote in
  reverse order. (#1168 @avsm)

- cohttp: `Accept` printed a parameter value such as `1.0` as `"1\.0"`, and did
  not escape quotes. Values now read back as they were written. Malformed
  headers raise `Parsing.Parse_error`. Some raised `Failure`, and a `q` value
  outside of 0 to 1 was accepted. (#1233 @avsm)

- cohttp: `Auth.string_of_challenge` escapes quotes and backslashes in the
  realm. (#1233 @avsm)

- cohttp: `Cookie.Set_cookie_hdr.extract` splits a `Set-Cookie` value on
  `;` only (RFC 6265). A comma in a cookie value used to start a new
  attribute, so `id=a,secure` could set the `Secure` flag. (#1170 @avsm)

- cohttp: writing a CONNECT request replaced its target with the `Host` header,
  and raised `Invalid_argument` without one. The target is now `resource`, which
  `Request.make` sets to the host and port. (#1232 @avsm)

- cohttp: requests to a URI without a host, such as `http:/internal`, skipped
  the configured proxy. So did requests to IPv4 addresses when `NO_PROXY` has an
  IPv6 prefix such as `::/0`. Both now use the proxy. (#1231 @avsm)

- cohttp-lwt: cancelling a call, for instance with `Lwt_unix.with_timeout`,
  closes its connection. Since 6.0, the connection stayed open if the server
  never answered, and a `Connection_cache` used it again for later calls. Calls
  that wait behind the cancelled one on the same connection are retried, or fail
  if their method is not idempotent. (#1155, #1219 @balat @avsm)

- cohttp-lwt: a call that is cancelled while it waits for a free connection of
  its `Connection_cache` is no longer sent later. (#1222 @avsm)

- cohttp-lwt: the client closes the connection when a response body is
  truncated or malformed, and fails the other calls on that connection. The
  connection used to stay open and those calls never resolved. (#1212 @avsm)

- cohttp-lwt: the client closes a connection when the server sends a response
  without a request, such as a 408 before the first one. The calls that wait to
  be sent fail with `Connection.Retry`, so that `Connection_cache` sends them on
  another connection. They used to fail with `Queue.Empty`. (#1221 @avsm)

- cohttp-lwt: when a connection fails, for instance because it cannot be
  opened or the server resets it before answering, its calls now fail with the
  error. They used to never resolve. The connection is also closed and removed
  from its `Connection_cache`. (#1112, #1162, #1163 @lthms @balat)

- cohttp-lwt: when the connection of a proxy tunnel is closed, the retry of a
  call opens another tunnel. It used to retry on the closed connection, which
  always failed. (#1160, #1228 @balat @avsm)

- cohttp-lwt: a call of `Client` (`call`, `get`, `post`...) that fails, for
  instance because the server answers with a malformed response or the request
  body cannot be read, now only rejects its promise. It was also raised again
  outside of any promise, which stopped the program. The connection is now
  closed in that case too. (#1153, #1154 @balat)

- cohttp-lwt, cohttp-async, cohttp-eio: the servers send `100 Continue` before
  reading an HTTP/1.1 request body when the client sends `Expect: 100-continue`.
  A client waiting for permission to send the body could previously hang.
  (#979, #1201, #1212 @edwintorok @avsm)

- cohttp-lwt, cohttp-async, cohttp-eio: the clients skip interim 1xx responses,
  such as `100 Continue` or `103 Early Hints`, and wait for the final response.
  They still return `101 Switching Protocols` as the response.
  (#1176, #1201 @avsm)

- cohttp-lwt, cohttp-async, cohttp-eio: the clients fail if a server sends more
  than 100 interim responses to a request. They used to read them without end.
  (#1223 @avsm)

- cohttp-lwt-unix: `Server.respond_file` sends no more bytes than the
  `Content-Length` it announced, which is the size of the file when it was
  opened. If the file grew while it was being sent, the extra bytes used to
  be sent too which corrupted subsequent responses. (#1177 @avsm)

- cohttp-server-lwt-unix: a chunked response now ends with the last chunk, which
  was missing: a client could not find its end, and an empty chunk in a stream
  ended the body. (#1165 @balat)

- cohttp-server-lwt-unix: a chunked request body is now read to its end.
  The server used to stop after the first chunk, or after any partial read
  of a chunk, and parse the rest of the body as the next request.
  Trailer fields are read and discarded. (#1185 @avsm)

- cohttp-async: closing the response pipe from `Client.get` or
  `Client.request` stops the transfer without raising an exception in
  the monitor. Reusable connections still drain the body before the next
  request. (#1161, #1198 @balat @avsm)

- cohttp-async: when the server closes the connection while the client sends a
  request, the call fails, or returns the response that the server sent first,
  and the writer of the connection no longer raises EPIPE or ECONNRESET to its
  monitor, which ended the program. With https, this also needs the fix of
  mirage/ocaml-conduit#445 in conduit-async. (#1167 @balat)

- cohttp-async: the internal `Client.read_response` now takes the request
  method and resolves to `(response, pipe, finished)`. The internal
  `Server.read_body` now returns `(body, finished)`. The public client and
  server signatures are unchanged. (#1184 @avsm)

- cohttp-async: a server that keeps a connection alive now waits until the
  body of a request has been read before reading the next request, even when
  the handler closed the body pipe early. The next request used to be read
  while the body was still being read from the same connection, which failed
  the connection. `Client.Connection.request` (and so `Client.callv`) waits
  in the same way before it reads the next response. (#1184 @avsm)

- cohttp-async, cohttp-eio: the clients return an empty body for HEAD
  responses even when `Content-Length` is positive. They preserve the
  header without waiting for the corresponding GET body. (#1195 @avsm)

- cohttp-eio: a body chunk (request or response) handed to the reader in
  several `single_read` calls now continues from the position already
  delivered. The second and later partial deliveries used to copy from
  offset 0 of the chunk, so its first bytes were delivered again in place of
  the next ones, which corrupted bodies read with a buffer smaller than the
  chunk (for example an `Eio.Buf_read` over a streaming response).
  (#1149 @jeong-sik, review by @talex5)

- cohttp-eio: discard unread request bodies before reading the next request,
  and treat requests without a length as having no body.
  (#1151, #1157 @thevilledev, review by @talex5)

- cohttp-curl: skip interim 1xx responses except 101, unfold continued
  response fields and deliver the final response only once. For HTTPS through
  a proxy, that is the response of the server, not the proxy's reply to
  CONNECT. It now depends on cohttp for its header parser, so header lines that
  together exceed 16 KiB are an error. (#1217 @avsm, review by @rgrinberg)

- cohttp-curl: send the request body. It used to send only the headers, and
  report success. The response to a HEAD request no longer waits for a body
  until the timeout, and headers with an empty value are sent.
  (#1220 @avsm, review by @rgrinberg)

- cohttp-curl: with libcurl older than 8.3, a server could fill the memory with
  response headers. The request now fails after 300 KiB of them, as it does with
  newer versions. (#1236 @avsm)

- cohttp-curl: send the request headers in the order given. It used to reverse
  them. (#1217 @avsm, review by @rgrinberg)

- cohttp-curl-lwt: track requests by curl handle. Cancelling a request
  settles both promises without disturbing other requests. A multi error
  fails the pending transfers once and removes their registrations.
  (#1217 @avsm, review by @rgrinberg)

- cohttp-curl-lwt, cohttp-curl-async: build with both `curl` 0.10.0
  and 0.10.1. (#1164 @balat @talex5)

- cohttp-curl-async: stop watching sockets when curl releases them and
  round positive timeouts up to the next millisecond. A sub-millisecond
  timeout used to disable the timeout. (#1217 @avsm, review by @rgrinberg)

- cohttp-bench: the `lwt_unix_server` and `async_server` benchmarks listen
  on the loopback interface only, like `eio_server` and
  `lwt_unix_server_new`. They used to listen on all interfaces. (#1175 @avsm)

## v6.3.0 (2026-08-20)

- cohttp: `Cohttp.Path.resolve_local_file` no longer escapes the docroot when
  given percent-encoded traversal sequences such as `..%2f..%2f`. The URI path
  is percent-decoded exactly once before `.` and `..` segments are removed.
  (#1145 @avsm and Sapphire Livingstone, review by @mdales @edwintorok @patricoferris)

- cohttp: `Cohttp.Path.resolve_local_file` collapses empty path segments and
  drops a trailing slash. A request for `/dir//sub/` now resolves to
  `docroot/dir/sub` instead of `docroot/dir//sub/`. (#1145 @avsm)

- cohttp: Add `Cohttp.Path.normalise`, which converts a request URI into a
  relative path that cannot ascend above its root. Servers that make access
  control decisions on path segments must apply it to `Request.uri` before
  inspecting them, as `Request.uri` does not normalise absolute-form or
  percent-encoded targets. (#1145 @avsm)
  ```ocaml
  let callback _conn req _body =
    let uri = Cohttp.Request.uri req in
    match String.split_on_char '/' (Cohttp.Path.normalise uri) with
    | "admin" :: _ when not (authorised req) -> Server.respond_not_found ()
    | _ ->
        let fname = Cohttp.Path.resolve_local_file ~docroot ~uri in
        Server.respond_file ~fname ()
  ```
  Normalisation is not applied by default, as existing code may depend on the
  present semantics, which are safe when not combined with local file
  resolution.

- cohttp-mirage: The static file server normalises the request path of every
  request, including directory requests, before looking it up in the mirage-kv
  store. Keys are now percent-decoded, so `/my%20file.txt` retrieves the key
  `my file.txt` rather than `my%20file.txt` (#1145 @avsm, review by @mdales @edwintorok)

- cohttp-mirage: The `request_fn` callback receives the request URI unchanged.
  A request that falls back to an index page previously received a URI
  rewritten to that page. (#1145 @avsm)

- cohttp: do not add `Transfer-Encoding`/`Content-Length` framing headers to
  responses that cannot have a body (1xx, 204 and 304). This fixes WebSocket
  handshakes. (@mefyl @avsm, #1141)

- http: add `Status.body_allowed`, the response-status counterpart to the
  existing `Method.body_allowed`, for users constructing responses by hand
  (#1141)

## v6.2.2 (2026-07-26)

- cohttp: remove duplicate occurance of lwt in dune-project (@Alizter, #1138)
- cohttp-lwt: factor cohttp-lwt-unix binaries into their own project (@dijkstracula, #1139)
- cohttp-eio: update for new Eio 1.4 getaddrinfo exception (@talex5, #1142)

## v6.2.1 (2025-12-16)

- cohttp: Fix syntax in forward proxy tests to recover compatibility with OCaml
  4.08 to 4.12, fixing a regression introduced in v6.2.0. (@shonfeder, #1135)

## v6.2.0 (2025-12-02)

- cohttp-eio: Add support for forward proxies to the client (@shonfeder,  #1126)
- cohttp-lwt: Expose the IO module, allowing IO errors to be handled (@mefyl, #1118)

## v6.1.1 (2025-05-28)

- cohttp-mirage: make client usable again -- this fixes a regression introduced
  by #1080 (@Firobe, review by @edwintorok, #1110)
- rename main function on README example (@Unn4m3DD, #1097)

## v6.1.0 (2025-03-03)

- cohttp-lwt-unix: Add http/https proxy support for client requests (@art-w @MisterDA, #1080)
- cohttp-mirage: Support conduit 8.0.0 (@hannesm, #1104)

## v6.0.0 (2024-11-21)

- bump minimum dune version to 3.8 (@avsm)
- cohttp-eio: Use system authenticator in example.
- http, cohttp: remove the scheme field from requests. This means that
  [Request.uri] no longer returns the same URI as was to create the request
  with [Request.make] (@rgrinberg 1086)
- cohttp-eio: Remove unused `Client_intf` module (talex5 #1081)
- cohttp-eio: Make server response type abstract and allow streaming in cohttp-eio (talex5 #1024)
- cohttp-{lwt,eio}: server: add connection header to response if not present (ushitora-anqou #1025)
- cohttp-curl: Curl no longer prepends the first HTTP request header to the output. (jonahbeckford #1030, #987)
- cohttp-eio: client: use permissive argument type for make_generic
- cohttp-eio: Improve error handling in example server (talex5 #1023)
- cohttp-eio: Don't blow up `Server.callback` on client disconnections. (mefyl #1015)
- http: Fix assertion in `Source.to_string_trim` when `pos <> 0` (mefyl #1017)
- cohttp: `Cohttp.Request.make_for_client` no longer allows setting both
  `~chunked:true` and `~body_length`.
- cohttp-lwt-unix: Don't blow up when certificates are not available and no-network requests are made. (akuhlens #1027)
  + Makes `cohttp-lwt.S.default_ctx` lazy.

## v6.0.0~beta2 (2024-01-05)

- cohttp-eio: Don't blow up `Server.run` on client disconnections. (mefyl #1011)
- cohttp-eio: Match body encoding with headers. (mefyl #1012)
- cohttp-lwt: Preserve extended `Server.S.IO` signature. (mefyl #1013)

## v6.0.0~beta1 (2023-10-27)
- cohttp-eio: move new Cohttp.{Client,Server} modules under Cohttp.Generic (mseri #1003)
- cohttp-eio: Add Client.make_generic and HTTPS support. (talex5 #1002)
- cohttp: move generic client and server signatures to cohttp and use them across all packages. (mefyl #984)
- cohttp-eio: Complete rewrite to follow common interfaces and behaviors. (mefyl #984)

## v6.0.0~alpha2 (2023-08-08)
- cohttp-lwt: Do not leak exceptions to `Lwt.async_exception_hook`. (mefyl #992, #995)
- http.header, cohttp, cohttp-eio: remove "first" and "move_to_first" and the special treatment of the "host" header (mseri #988, #986)
- http.header: introduce "iter_ord" to guarantee iteration following the order of the entries in the headers (mseri #986)
- do not omit mandatory null Content-Length headers (mefyl #985)
- cohttp-async, cohttp-curl-async: compatibility with core/async v0.16.0 (mseri, dkalinichenko-js #976)
- cohttp-lwt server: call conn_closed before drainig the body of response on error (pirbo #982)
- cohttp-eio: Relax socket interface requirement on `Server.connection_handler`. (mefyl #983)

## v6.0.0~alpha1 (2023-04-28)
- cohttp,cohttp-async server: correctly close broken streams (reported by Stéphane Glondu, fix by samhot and anuragsoni)
- cohttp-eio: remove unused code from tests to work with Eio 0.8 (talex5 #967)
- Upgrade dune to v3.0 (bikallem #947)
- cohttp-eio: allow client to optionally configure request pipelining (bikallem #949)
- cohttp-eio: update to Eio 0.7 (talex5 #952)
- cohttp-eio: update examples to use eio 0.7 primitives (bikallem #957)
- cohttp-eio: generate Date header in responses (bikallem #955)
- cohttp-eio: further improve Cohttp_eio.Client ergonomics (bikallem #?)
- cohttp-eio: server api improvements (bikallem #962)

## v6.0.0~alpha0 (2022-10-24)
- cohttp-eio: ensure "Host" header is the first header in http client requests (bikallem #939)
- cohttp-eio: add TE header in client. Check TE header is server (bikallem #941)
- cohttp-eio: add User-Agent header to request from Client (bikallem #940)
- cohttp-eio: add Content-Length header to request/response (bikallem #929)
- cohttp-eio: add cohttp-eio client api - Cohttp_eio.Client (bikallem #879)
- http: add requires_content_length function for requests and responses (bikallem #879)
- cohttp-eio: use Eio.Buf_write and improve server API (talex5 #887)
- cohttp-eio: update to Eio 0.3 (talex5 #886)
- cohttp-eio: convert to Eio.Buf_read (talex5 #882)
- cohttp lwt client: Connection cache and explicit pipelining (madroach #853)
- http: add Http.Request.make and simplify Http.Response.make (bikallem mseri #878)
- http: add pretty printer functions (bikallem #880)
- New eio based client and server on top of the http library (bikallem #857)
- New curl based clients (rgrinberg #813)
  + cohttp-curl-lwt for an Lwt backend
  + cohttp-curl-async for an Async backend
- Completely new Parsing layers for servers (anuragsoni #819)
  + Cohttp now uses an optimized parser for requests.
  + The new parser produces much less temporary buffers during read operations
    in servers.
- Faster header comparison (gasche #818)
- Introduce http package containing common signatures and structures useful for
  compatibility with cohttp - and no dependencies (rgrinberg #812)
- async(server): allow reading number of active connections (anuragsoni #809)
- Various internal refactors (rgrinberg, mseri, #802, #812, #820, #800, #799,
  #797)
- http (all cohttp server backends): Consider the connection header in response
  in addition to the request when deciding on whether to keep a connection
  alive (anuragsoni, #843)
  + The user provided Response can contain a connection header. That header
    will also be considered in addition to the connection header in requests
    when deciding whether to use keep-alive. This allows a handler to decide to
    close a connection even if the client requested a keep-alive in the
    request.
- async(server): allow creating a server without using conduit (anuragsoni #839)
  + Add `Cohttp_async.Server.Expert.create` and
    `Cohttp_async.Server.Expert.create_with_response_action`that can be used to
    create a server without going through Conduit. This allows creating an
    async TCP server using the Tcp module from `Async_unix` and lets the user
    have more control over how the `Reader.t` and `Writer.t` are created.
- http(header): faster `to_lines` and `to_frames` implementation (mseri #847)
- cohttp(cookies): use case-insensitive comparison to check for `set-cookies` (mseri #858)
- New lwt based server implementation: cohttp-server-lwt-unix
  + This new implementation does not depend on conduit and has a simpler and
    more flexible API
- async: Adapt cohttp-curl-async to work with core_unix.
- *Breaking changes*
  + refactor: move opam metadata to dune-project (rgrinberg #811)
  + refactor: deprecate Cohttp_async.Io (rgrinberg #807)
  + fix: move more internals to Private (rgrinberg #806)
  + fix: deprecate transfer encoding field (rgrinberg #805)
  + refactor: deprecate Cohttp_async.Body_raw (rgrinberg #804)
  + fix: deprecate more aliases (rgrinberg #803)
  + refactor: deprecate connection value(rgrinberg #798)
  + refactor: deprecate using attributes (rgrinberg #796)
  + cleanup: remove cohttp-{curl,server}-async (rgrinberg #904)
  + cleanup: remove cohttp-{curl,server,proxy}-lwt (rgrinberg #904)
  + fix: all parsers now follow the spec and require `\r\n` endings.
    Previously, the `\r` was optional. (rgrinberg, #921)
- `cohttp-lwt-jsoo`: do not instantiate `XMLHttpRequest` object on boot (mefyl #922)

## v5.0.0 (2021-12-15)

- Cohttp.Header: new implementation (lyrm #747)

  + New implementation of Header modules using an associative list instead of a map, with one major semantic change (function ```get```, see below), and some new functions (```clean_dup```, ```get_multi_concat```)
  + More Alcotest tests as well as fuzzing tests for this particular module.

  ### Purpose

  The new header implementation uses an associative list instead of a map to represent headers and is focused on predictability and intuitivity: except for some specific and documented functions, the headers are always kept in transmission order, which makes debugging easier and is also important for [RFC7230§3.2.2](https://tools.ietf.org/html/rfc7230#section-3.2.2) that states that multiple values of a header must be kept in order.

  Also, to get an intuitive function behaviour, no extra work to enforce RFCs is done by the basic functions. For example, RFC7230§3.2.2 requires that a sender does not send multiple values for a non list-value header. This particular rule could require the ```Header.add``` function to remove previous values of non-list-value headers, which means some changes of the headers would be out of control of the user. With the current implementation, an user has to actively call dedicated functions to enforce such RFCs (here ```Header.clean_dup```).

  ### Semantic changes
  Two functions have a semantic change : ```get``` and ```update```.

  #### get
  ```get``` was previously doing more than just returns the value associated to a key; it was also checking if the searched header could have multiple values: if not, the last value associated to the header was returned; otherwise, all the associated values were concatenated and returned. This semantics does not match the global idea behind the new header implementation, and would also be very inefficient.

  + The new ```get``` function only returns the last value associated to the searched header.
  + ```get_multi_concat``` function has been added to get a result similar to the previous ```get``` function.

  #### update
  ```update``` is a pretty new function (#703) and changes are minor and related to ```get``` semantic changes.

  + ```update h k f``` is now modifying only the last occurrences of the header ```k``` instead of all its occurrences.
  + a new function ```update_all``` function has been added and work on all the occurrences of the updated header.

  ### New functions :

  + ```clean_dup```  enables the user to clean headers that follows the {{:https://tools.ietf.org/html/rfc7230#section-3.2.2} RFC7230§3.2.2} (no duplicate, except ```set-cookie```)
  + ```get_multi_concat``` has been added to get a result similar to the previous ```get``` function.

- Cohttp.Header: performance improvement (mseri, anuragsoni #778)
  **Breaking** the headers are no-longer lowercased when parsed, the headers key comparison is case insensitive instead.

- cohttp-lwt-unix: Adopt ocaml-conduit 5.0.0 (smorimoto #787)
  **Breaking** `Conduit_lwt_unix.connect`'s `ctx` param type changed from `ctx` to  `ctx Lazy.t`

- cohttp-mirage: fix deprecated fmt usage (tmcgilchrist #783)
- lwt_jsoo: Use logs for the warnings and document it (mseri #776)
- lwt: Use logs to warn users about leaked bodies and document it (mseri #771)
- lwt, lwt_unix: Improve use of logs and the documentation, fix bug in the Debug.enable_debug function (mseri #772)
- lwt_jsoo: Fix exception on connection errors in chrome (mefyl #761)
- lwt_jsoo: Fix `Lwt.wakeup_exn` `Invalid_arg` exception when a js
  stack overflow happens in the XHR completion handler (mefyl #762).
- lwt_jsoo: Add test suite (mefyl #764).

## v4.0.0 (2021-03-24)

- cohttp.response: fix malformed status header for custom status codes (mseri aalekseyev #752)
- remove dependency to base (samoht #745)
- add GitHub Actions workflow (smorimoto #739)
- `cohttp-lwt-jsoo`: Forward exceptions to caller when response is null (mefyl #738)
- Use implicit executable dependency for generate.exe (TheLortex #735)
- cohttp: fix chunked encoding of empty body (mefyl #715)
- cohttp-async: fix body not being uploaded with unchunked Async.Pipe (mefyl #706)
- cohttp-{async, lwt}: fix surprising behaviours of Body.is_empty (anuragsoni #714 #712 #713)
- refactoring of tests (mseri #709, dinosaure #692)
- update documentation (dinosaure #716, mseri #720)
- fix deadlock in logging (dinosaure #722)
- improve media type parsing (seliopou #542, dinosaure #725)
- [reverted] breaking changes to client and server API to use conduit 3.0.0 (dinosaure #692). However, as the design discussion did not reach consensus, these changes were reverted to preserve better compatibility with existing cohttp users. (samoht #741)

**Potentially breaking changes**

- remove `wrapped false` from the codebase (rgrinberg #734)
- cohttp: add Uri.scheme to Request.t (brendanlong #707)
- cohttp: update HTTP codes (emillon #711)
- cohttp-lwt-jsoo: rename Cohttp_lwt_xhr to Cohttp_lwt_jsoo for consistency (mseri #717)
- cohttp: fix transfer-encoding ordering in headers (mseri #721)
- lower-level support for long-running cohttp-async connections (brendanlong #704)
- add of_form and to_form functions to body (seliopou #440, mseri #723)
- cohttp-lwt: partly inline read_response, fix body stream leak (madroach dinosaure #696).
  Note: there is a new warning that may show up in your logs when bodies are leaked, see also [#730](https://github.com/mirage/ocaml-cohttp/issues/730).
- add comparison functions for Request.t and Response.t via ppx_compare (msaffer-js dinosaure #686)

## v3.0.0 - aborted

## v2.5.5 (2021-03-15)

- `Cohttp_async.resolve_local_file`, `Cohttp_lwt.resolve_local_file` and `Cohttp_lwt_unix.resolve_file`
  are now the same code under the hood (`Cohttp.Path.resolve_local_file`). The old names
  have been preserved for compatibility, but will be marked as deprecated in the next release. This
  changes the behavior of `Cohttp_lwt_unix.resolve_file`: it now percent-decodes the paths and blocks
  escaping from the docroot correctly. This also fixes and tests the corner cases in these methods
  when the docroot is empty. (ewanmellor #755)

## v2.5.4 (2020-07-21)

- cohttp: a change in #694 modified the semantics of Header.replace.
  The semantics change is reverted, and a new Header.update function
  is introduced, following the semantics of Map.update. (#702 mseri)
- cohttp: reimplement update to support compilers that are older than
  OCaml 4.06 (#703 mseri)

## v2.5.3 (2020-06-27)

- cohttp-async: adapt to async >= v0.14 (#699 copy)

## v2.5.2 (2020-06-27)

- cohttp, cohttp-async: correctly set host header for unix domain sockets,
  implement Unix domain socket support for cohttp-async (#698 Leonidas-from-XIV)
- cohttp: better body encoding management when creating request and
  response, and correction of Header.replace function (#694 lyrm)

## v2.5.1 (2020-02-18)

- cohttp-lwt: pass ctx through HEAD client requests (#689 hannesm)

## v2.5.0 (2019-12-17)

- cohttp-async: support async v0.13.0 (#680 copy)
- cohttp-lwt-jsoo: support js_of_ocaml 3.5.0 and higher (avsm)

## v2.4.0 (2019-11-08)

- mirage: adapt to new mirage interfaces: mirage-flow 2.0.0,
  mirage-channel 4.0.0, mirage-kv 3.0.0 (#678 hannesm)
- async: use Pipe.singleton instead of Pipe.of_list as it is more efficient
  (#677 smuenzel-js)

## v2.3.0 (2019-08-18)

- use conduit-mirage instead of mirage-conduit, which was renamed
  upstream in conduit. The minimum OCaml version supported for
  conduit-mirage is now OCaml 4.07 and higher. (#672 avsm)
- remove deprecation warnings in OCaml 4.08.0 using stdlib-shims (#672 avsm)
- async: do not read body if none is present (#671 emillon)

## v2.2.0 (2019-07-20)

- Previously if the client closed the connection while cohttp was
  handling a request, the server would crash (by default, unless the
  user overrode that using `on_exn` or changing Lwt's async exception
  handler). Now, cohttp will just log this at `info` level and
  continue. Exceptions produced by user code are logged as errors,
  while other exceptions generated by cohttp call back to the conduit
  exception handler, as before. (#669 talex5)

## v2.1.3 (2019-07-12)

- support uri.3.0.0 that has optional sexp support (#668 avsm)
- use re.1.9.0 api to remove deprecation warnings (#664 vbmithr)

## v2.1.2 (2019-04-09)

- cohttp: handle empty cookie components gracefully without raising
  an exception (#663 martinslota)

## v2.1.1 (2019-04-05)

- `cohttp-mirage`: remove dependency on the `result` module
  (#662 hannesm)
- Support Async v0.12.0 and higher (#661 copy)

## v2.1.0 (2019-03-01)

- `cohttp-mirage`: update to the newest `Mirage_kv.RO` API

## v2.0.0 (2019-02-04)

Compatibility breaking interface changes:

Async: Expert response action no longer writes empty HTTP body (#647 by andreas)

In cohttp.0.99, a number of subpackages were turned into explicit
opam packages to simplify dependency management.
To aid migration, some compatibility shims were left in place so that
the old findlib names would continue to work. They have now been removed
as of this release.  If you were still using them, then please rename
them as follows:
- `cohttp.lwt-core` -> `cohttp-lwt`
- `cohttp.lwt` -> `cohttp-lwt-unix`
- `cohttp.js` -> `cohttp-lwt-jsoo`
- `cohttp.async` -> `cohttp-async`
- `cohttp.top` -> `cohttp-top`

Other changes and bugfixes:
* Lwt, Mirage: Add log warnings for uncaught exceptions (#592 by ansiwen)
* Log invalid client input and do not catch out of memory exceptions (#652 hannesm)
* Port opam files to opam2 and add local synopsis and descriptions.
* Lwt: Add Expert response action for servers (#647 by andreas)
* Use the namespaced `js_of_ocaml` interfaces from 3.3.0 onwards (#654 avsm)
* Use Base64 3.1.0 interfaces (#655 avsm)
* Clean up redundant conflicts in the `opam` files (avsm)

## v1.2.0 (2018-10-19)

* Support more than a single chunk extension for RFC7320 compliance (#618 by djs55)
* Lwt-unix: add a `?backlog` argument to the serve function (samoht)
* Use the uri.2.0.0 interfaces for sexpression generation of types (avsm)
* Switch to `sexplib0` for a more lightweight s-expression library (mseri)
* Minimum OCaml compiler version requirement is now 4.04.1 (mseri)
* Add an example of using custom resolvers to the README (mseri)

## v1.1.1 (2018-08-13)

* Update to be compatible with new async/core (#607 by rgrinberg)
* Remove use of deprecated `Lwt_logs` (#609 by raphael-proust)
* Do not rely on locale for printing qvalues (#611 by vbmithr)
* Ppx dependencies aren't just build time dependencies (#625 by rgrinberg)

## v1.1.0 (2018-03-28)

* Add an "expert mode" to hand off raw responses to a custom handler,
  which in turns makes protocols like Websockets easier (#488 by msaffer).
* Set the user-agent by default if one is not provided (#586 by TheCBaH).
* Fix typo in the `cohttp.js` META file.
* Refresh use of the Re library to the latest version (#602 by rgrinberg).
* Rearrange the ppx dependencies to be more specific (#596 by yomimono).
* Explicitly depend on sexplib in the Async backend (#605 by kevinqiu).

## v1.0.2 (2018-01-06)

* Support Async v0.10.0 and OCaml 4.06.0 (#588 via vbmithr)
* Require `ppx_type_conv`>=v0.9.1` due to a bug with duplicate modules
  present in earlier versions.

## v1.0.1 (2018-01-03)

* cohttp-mirage: expose the missing IO module (#594, samoht)
* cohttp-mirage: catch exceptions when closing channels in mirage client
  (#589, ansiwen)

## v1.0.0 (2017-11-16)

* opam: rename `mirage-http` to `cohttp`-mirage` (#572)
* cohttp-lwt{,-unix}: wrap the libraries in top-level modules (#568)
* opam: improve dependencies (#574, #566, #575)
* cohttp: add the convenience function `Header.is_empty` (#576)
* fix compatibility with OCaml 4.06 and `-safe-string` (#580, #581)

## v0.99.0 (2017-07-12)

Port build to jbuilder, and break up OPAM packages into multiple
independent packages instead of being optional dependencies against
the main `cohttp` package. This makes it significantly easier to
depend on precisely the libraries you need, but requires porting
applications to use the new `ocamlfind` and `opam` scheme.

The new package layout is:

- `cohttp`: the main `Cohttp` module
- `cohttp-lwt`: the portable Lwt implementation
- `cohttp-lwt-unix`: the Lwt/Unix implementation
- `cohttp-lwt-jsoo`: the js-of-ocaml JavaScript implementation
- `cohttp-async`: the Jane Street Async implementation
- `mirage-http`: the MirageOS compatible implementation
- `cohttp-top`: a toplevel printer for the Cohttp types.

In each of these packages, the `opam` and `ocamlfind` package
names are now _the same_, so you will need to rename the former
subpackages such as `cohttp.async` to `cohttp-async`.  The
implementation is otherwise the same, so no other code changes
should be required.

In return for these breaking changes to the packaging, it is
now significantly easier to depend on a particular backend,
also for us to rev the interfaces towards a stable 1.0 release.
Jbuilder also builds the source tree around 4x faster than it
did previously.

A number of deprecation warnings have been added to the source
tree as well to mark the interfaces that will be removed in 1.0.
These are `Cohttp_lwt.{Client,Server,Net}`, and a `Cohttp_lwt.Body`
alias was added to deprecate the direct use of `Cohttp_lwt_body`.
This will let us unify the namespaces of all the packages to use
a single top-level module for each package in the future.

Most of the release and packaging work here was done by rgrinberg
and avsm.

## 0.22.0 (2017-03-09)

* Lwt: ensure conn_closed is closed once client goes away (#528)
* Use the Logs library for logging. (#532)

## 0.21.1 (2017-02-18)
* Remove -principal from type checking temporarily, to workaround
  a bug in the OCaml 4.03 type checker that causes compilation
  hangs (http://caml.inria.fr/mantis/view.php?id=7305).
* Improve documentation in the `test_xhr.ml` js_of_ocaml test.
* XHR: Allow setting withCredentials
* Async: pass along ?ssl_config when connecting to Uri's (#510)
* Lwt: Add on ?on_exn to Server.create (#518)
* Add Header.to_frames

## 0.21.0 (2016-05-22)
* Allow to request paths as strings (#470, #478)

## 0.20.2 (2016-04-04)
* Update META version (#473)
* uri.services is only required by cohttp.async

0.20.1 (2016-04-01)
* Switch cohttp to use ppx (#457)
* Lwt: Fix leak on HEAD client requests (#467)

0.20.0 (2016-03-25)
* Switch to pa_fields_conv and pa_sexp_conv for camlp4 extensions (#465)
* Compatibility with latest async (#468)
* Async: Add support for SSL parameters in client (#466)
* Lwt: ignore Sig.sigpipe under Windows (#456)
* Lwt: Fix FD leak (#447)
* Lwt: Log uncaught user exceptions
* Async: Close non-persistent async connections (#442)

0.19.3 (2015-09-28):
* Support Async 113.00 by explicitly using the blocking Core `printf` (#431)
* cohttp_curl_async: add `-data-binary` to send POST data. (#425)

0.19.2 (2015-08-20):

* Improve Cohttp_async.Client error handling. When a Uri.t fails to resolve it is
  now included in the error. (#420)

0.19.1 (2015-08-08):

* Bring make_body_writer and write_header in Cohttp.S.Http_io. Needed by
  ocaml-git

0.19.0 (2015-08-05):
Compatibility breaking interface changes:
* Remove `read_form` from the `Request/Response/Header` interfaces
  as this should be done in `Body` handling instead (#401).

New features and bug fixes:
* Remove `IO.write_line` as it was unused in any interfaces.
* Do not use the `lwt` camlp4 extension. No observable external difference.
* Do not return a code stacktrace in the default 500 handler.
* Add `Cohttp.Header.compare` (#411)
* Fix typos in CLI documentation (#413 via moonlightdrive)
* Use the Lwt 2.5.0 buffer API.
* `Cohttp_lwt.read_response` now has a non-optional `closefn` parameter (#400).
* Add a `Cohttp_lwt_s` module that contains all the Lwt module types
  in one convenient place (#397).

0.18.3 (2015-07-12):
* Allow `DELETE` requests to have request bodies (#383).
* Improve the Lwt client `callv` for HTTP/1.1 pipelined
  requests (#379 via Török Edwin).

0.18.2 (2015-06-19):
* Do not add content encoding for 204's (#375)

0.18.1 (2015-06-05):
* Remove trailing whitespace from headers (#372)
* Don't reverse order of list valued headers (#372)

0.18.0 (2015-06-02):
* Add Cohttp_async.Client.callv. Allows for making requests while reusing an
  HTTP connection (#344)
* Responses of status 1xx/204/304 have no bodies and cohttp should not attempt
  to read them (#355)
* Add top level printers. See cohttp.top findlib package (#363)
* Add `Header.to_string` (#362)
* Fix chunk truncation in chunked transfer encoding (#360)

Compatibility breaking interface changes:
* Remove `Request`/`Response` modules outside of Cohttp pack (#349)

0.17.2 (2015-05-24):
* Remove dependency on the Lwt Camlp4 syntax extension (#334).
* Add `make github` target to push documentation to GitHub Pages
  (#338 from Jyotsna Prakash).
* Add Async integration tests and consolidate Lwt tests using the
  new framework (#337).
* Fix allocation of massive buffer when handling fixed size http bodies (#345)

0.17.1 (2015-04-24):
* [async] Limit buffer size to a maximum of 32K in the Async backend
  (#330 from Stanislav Artemkin).
* Add `Cohttp.Conf.version` with the library version number included.
* Remove debug output from `cohttp-curl-async`.
* Add the beginning of a `DESIGN.md` document to explain the library structure.

0.17.0 (2015-04-17):

Compatibility breaking interface changes:
* `CONNECT` and `TRACE` methods added to `Code`.Exhaustive matches will need updating.

New features and bug fixes:
* `Link` header parsing has been added as `Cohttp.Link`, `Header.get_links` and `Header.add_links`
* `cohttp_server_*` now obeys `HEAD` requests and responds 405 to unknown methods
* `Cohttp_async.Server.response` type is now exposed as a `response * body` pair
* Failure to read a body in a pipelined response no longer terminates the stream
* Fix `cohttp_curl_lwt -X HEAD` sending empty chunked body (#313)
* Fix a bug which left extra `\r\n` in buffer at end of chunked reads
* Fix handling of request URI for query strings and `CONNECT` proxies (#308, #318)
* Fix precedence of `Host` header when request-URI is absolute URI
* Fix request URI path to be non-empty except for * requests (e.g. `OPTIONS *`)

0.16.1 (2015-04-09):
New features and bug fixes:
* Fix handling of request paths starting with multiple slashes (#308)

0.16.0 (2015-03-23):

Compatibility breaking interface changes:
* Response.t and Request.t fields are no longer mutable
* [lwt] Fix types in `post_form` to be a `string * string list` instead
  of a `Header.t` (#257)
* Simplify the `Net` signature which needs to be provided for Lwt servers
  to not be required.  Only the Lwt client needs a `Net` functor argument
  to make outgoing connections. (#274)
* The `Request` and `Response` records are no longer mutable, so use
  functional updates instead via `Fieldslib.Field.fset Request.Fields.<field>`. (#296)
* `Request.has_body` does not permit a body to be set for methods that
  RFC7231 forbids from having one (`HEAD`, `GET` and `DELETE`).

New features and bug fixes:
* Fix linking problem caused by sub-libraries using cohttp modules outside the
  cohttp pack.
* Added async client for S3. (#304)
* Fix String_io.read_line to trim '\r' from end of string (#300)
* Fix `cohttp-server-lwt` to correctly bind to a specific interface (#298).
* Add `Cohttp_async.request` to send raw, unmodified requests.
* Supplying a `content-range` or `content-range` header in any client
  request will always override any other encoding preference (#281).
* Add a `cohttp-lwt-proxy` to act as an HTTP proxy. (#248)
* Extend `cohttp-server-async` file server to work with HTTPS (#277).
* Copy basic auth from `Uri.userinfo` into the Authorization header
  for HTTP requests. (#255)
* Install binaries via an OPAM `.install` file to ensure that they are
  reliably uninstalled. (#252)
* Use the `magic-mime` library to add a MIME type by probing filename
  during static serving in the Lwt/Async backends. (#260)
* Add `Cohttp.Header.add_opt_unless_exists` to set a header only if
  an override wasn't supplied, and to initialise a fresh Header value
  if none is present.
* Do not override user-supplied headers in `post_form` or `redirect`.
* `Request.make` does not inject a `transfer-encoding` header if there
  is no body present in the request (#246).
* `Server.respond` no longer overrides user-supplied headers that
  specify the `content-length` or `transfer-encoding` headers (#268).
* `cohttp_server_lwt` and `cohttp_server_async` now include sizes in
  directory listing titles
* Add `Header.add_multi` to initialise a header structure with multiple
  fields more efficiently (#272).
* Expose `IO.ic` and `IO.oc` types for `Cohttp_async` (#271).
* Skip empty body chunks in `Transfer_io.write` (#270).
* With the Lwt backend, `read` hangs if trying to fetch more than
  `Sys.max_string_length` (which can be triggered on 32-bit platforms).
  Read only a maximum that fits into a string (#282).
* `cohttp-curl-lwt` now takes http method as parameter (#288)
* Fix installation of server binaries in OPAM metadata. (#295)

0.15.2 (2015-02-15):
* When transfer encoding is unknown, read until EOF when body size is unknown. (#241)
* Add some missing documentation to `Cohttp.S.IO` signature. (#233)
* Add `Cohttp.Header.mem` to check if a header exists.
* Add `Cohttp.Conf` module to expose the library version number. (#259)
* Add `Cohttp.Header.add_unless_exists` to update a key if it doesn't already exist. (#244)
* Add `Cohttp.Header.get_location` to retrieve redirection information. (#254)
* [async] Clean up the `Net.lookup` function to use `Or_error.t` instead of raising. (#247)
* [tests] Add more tests for `content-range` handling. (#249)

0.15.1 (2015-01-10):
* Lwt 2.4.7 renamed `blit_bytes_string` to `blit_to_bytes`, so depend
  on the newer API now. (#230)
* Use `cmdliner` in all of the Lwt client and server binaries.  This gives
  `cohttp-lwt-server` a nice Unix-like command-line interface now that
  can be viewed with the `--help` option. (#218 via Runhang Li)
* Improve `oasis` constraints and regenerate `opam` file (#229 via
  Christophe Troestler).

0.15.0 (2014-12-24):

Compatibility breaking interface changes:
* Change `Cohttp_lwt_body.map` to use a non-labelled type to fit the Lwt
  style better (#200).
* Depend on Base64 version 2, which uses `B64` as the toplevel module name (#220).

New features and bug fixes:
* Remove use of deprecated `Lwt_unix.run` and replace it with `Lwt_main.run`.
  Should be no observable external change (#217).
* Improve ocamldoc of `Cohttp.S` signature (#221).

0.14.0 (2014-12-18):

Compatibility breaking interface changes:
* Simplify the Lwt server signature, so that manual construction of
  a `callback` is no longer required (#210).
  Code that previous looked like:

```
   let conn_closed (_,conn_id) () = <...>
   let config = { Server.callback; conn_closed } in
```

should now be:

```
   let conn_closed (_,conn_id) = <...>
   let config = Server.make ~callback ~conn_closed () in
```

* Remove the `Cohttp.Base64` module in favour of the external `base64`
  library (which is now a new dependency).

New features and bug fixes:
* Lwt `respond_error` now defaults to an internal server error if no
  status code is specified (#212).
* Modernise the `opam` file using the OPAM 1.2 workflow (#211).
* Flush the response body to the network by default, rather than
  buffering by default.  The `?flush` optional parameter can still
  be explicitly set to false if flushing is not desired (#205).

0.13.0 (2014-12-05):

Compatibility breaking interface changes:

* Add sexp converters for Conduit contexts and `Lwt` client and server
  modules and module types.

New features and bug fixes:
* Can use the Conduit 0.7+ `CONDUIT_TLS=native` environment variable to
  make HTTPS requests using the pure OCaml TLS stack instead of depending
  on OpenSSL bindings.  All of the installed binaries (client and server)
  can work in this mode.
* Add `Cohttp_lwt_unix_debug` which lets libraries control the debugging
  output from Cohttp.  Previously the only way to do this was to set the
  `COHTTP_DEBUG` environment variable at the program start.
* Add `cohttp-curl-lwt` as a lightweight URI fetcher from the command-line.
  It uses the `cmdliner` as a new dependency.
* Remove build dependency check on `lwt.ssl` for `cohttp.lwt`.
  This has been moved to conduit, so only `lwt.unix` is needed here now.

0.12.0 (2014-11-07):

Compatibility breaking interface changes:

* Rename `Cohttp.Auth.t` to `Cohttp.Auth.credential` and `Cohttp.Auth.req`
  to `Cohttp.Auth.challenge`.  Also expose an `Other` variant
  to make it more extensible for unknown authentication types. The
  `Cohttp.Auth` functions using these types have also been renamed accordingly.
* Rename `Cohttp.Transfer.encoding_to_string` to `string_of_encoding`
  for consistency with the rest of Cohttp's APIs.
* The `has_body` function in the Request and Response modules now
  explicitly signals when the body size is unknown.
* Move all the module type signatures into `Cohttp.S`.
* If users have percent-encoded file names, their resolution is changed:
 `resolve_local_file` in `Cohttp_async` and `Cohttp_lwt` now always
  percent-decode paths (#157)
* Remove the `Cohttp_lwt.Server.server` type synonym to `t`.
* When reading data from a HTTP body stream using the `Fixed` encoding,
  we need to maintain state (bytes remaining) so we know when to finish.
  The `Cohttp.Request` and `Cohttp.Response` interfaces now expose a
  `reader` and `writer` types to track this safely.
* Add `is_empty` function to the `Cohttp.S.Body` module type.
* Add `Strings` representation to `Cohttp.Body` to efficiently hold a
  list of body chunks.
* Move flushing logic for HTTP bodies into the portable `Request` and
  `Response` modules instead of individual Lwt and Async backends.
* Port module interfaces to the latest Conduit (0.6.0+) API.
* Cohttp requires OCaml 4.01.0 or higher now.

New features and bugfixes:

* Add a `Cohttp_lwt_xhr` JavaScript backend that enables Cohttp logic to be
  mapped to `XMLHTTPRequest` in browsers via `js_of_ocaml` (via Andy Ray).
* Add a `Cohttp.String_io` and `String_io_lwt` module that uses OCaml
  `string` or `Buffer.t` to read and write HTTP requests and responses
  instead of network connections.
* `cohttp_server_lwt` and `cohttp_server_async` now return better errors (#158)
* `cohttp_server_lwt` and `cohttp_server_async` now serve indexes directly (#162)
* [lwt] Add `stop` thread to terminate a running server if it finishes (#147).
* Add `Cohttp.Connection.compare` to make ordering of connections possible.
* Add `Body.map` and `Body.as_pipe` to work with HTTP bodies more easily.
* Remove link-time dependency on camlp4 via META fixes (#127).
* Support HTTP methods and versions other than the standard ones. (#142).
* Improve `cohttp_server_lwt` and `cohttp_server_async` directory listings (#158)
* Fix `Cohttp_async.resolve_local_file` directory traversal vulnerability (#158)
* [async] In the Async server, do not close the Reader too early.
* [async] Close file descriptors more eagerly in the HTTP client (#167).
* Reduce thread allocation by replacing `return <const>` with `return_none`,
  `return_unit` or `return_nil`.

0.11.2 (2014-04-21)
* Fix build by add a missing build-deps in _oasis.

0.11.1 (2014-04-17):
* Remove an errant async_ssl reference left in the _oasis file that is
  now handled by the Conduit library (#116).
* Add an Lwt-based SimpleHTTPServer equivalent as `cohttp-server-lwt` (#108).
* `Cohttp.Connection.t` now exposes sexp accessor functions (#117).

0.11.0 (2014-04-01):
* Remove dependency on `ocaml-re` in order to make library POSIX thread-safe.
* Shift most of the connection handling logic out to a Conduit library that
  worries about which SSL library to use, and fails if SSL is not available.
* Add Async-SSL support for both client and server (#102).
* Add Lwt-SSL support for the server side (the client side existed before).
* Fix buggy Async chunked POST handling.

0.10.0 (2014-03-02):
* Interface change: The `Request` and `Response` module types now explicitly
  signal `Eof` and `Invalid` (for errors), to help the backend distinguish them.
* Interface change: Unify HTTP body handling across backends into a `Cohttp.Body`
  module.  This is extended by Async/Lwt implementations with their specific
  ways of handling bodies (Pipes for Async, or Lwt_stream for Lwt).
* [lwt] Interface change: HTTP client calls now raise Lwt exceptions rather
  than return an option type.  This permits better error handling in Lwt.
* [lwt] Interface change: The `Server` callback now always provides a `body`
  argument, since `Cohttp_lwt_body` now explicitly supports empty bodys.
* Add `Cohttp.Header.is_keep_alive` to test if a connection should be reused.
* [lwt] Respect the `keep-alive` header in the server request handling.
* [async] Add a `Body` that takes a `Pipe` or a `string`, similarly to Lwt.
* Install `cohttp-server` binary even if tests are disabled.
* Begin an `examples` directory with some simple uses of the library.

0.9.16 (2014-01-30):
* Add some module type equalities in `Cohttp_lwt_unix` so that
  `Cohttp_lwt_unix.Server.Request.IO.ic` can be equivalen to `Lwt_io.input_channel`.
* Add sexp converters to most Cohttp types (#83).
* Improve Travis tests to cover more upstream users of Cohttp.
* Refactor build flags to let the portable Lwt-core be built independently of Lwt.unix.

0.9.15 (2014-01-11):
* Remove `Cohttp_mirage` libraries, which have now moved to `mirage/mirage-http-*` on GitHub.
* Add an "HTTP only" `Cookie` attribute (#69).
* Fix parsing of cookies with `=` in the values (#71).
* Add `Max-age` support for cookies (#70).
* Make the `Response` record fields mutable to match the `Request` (#67).
* Fix compilation with Async 109.58.00 (#77).
* Make Header handling case-insensitive (by forcing lowercase) (#75).
* Remove the `>>` operator as it was unused and had incorrect precedence (#79).

0.9.14 (2013-12-15):
* Install a `cohttp-server` binary that serves local directory contents via a web server (#54).
* Add a `flush` function to the `IO` module type and implement in Lwt/Async/Mirage.
* Add option `flush` support in the Async and Lwt responders (#52).
* Autogenerate HTTP codes from citricsquid's JSON representation of the HTTP RFCs.
* Always set `TCP_NODELAY` for Lwt/Unix server sockets for low-latency responses (#58).
* Added a Server-Side Events test-case from the HTML5 Doctor. See `lib_test/README.md`.
* Async.Server response now takes an optional `body` rather than a mandatory `body option` (#62).
* Regenerate build system using OASIS 0.4.0.

0.9.13 (2013-12-10):
* The `cohttp.lwt-core` is now installed as an OS-independent Lwt library.
* Add support for Mirage 1.0, via `cohttp.mirage-unix` and `cohttp.mirage-xen`.
* Add a new `Cohttp.Connection` module to manage server's connections identifiers.
* Share the same configuration type for the different server implementations.
* Add `Accept_types` module to the `Cohttp` pack.

0.9.12 (2013-11-28):
* Improve documentation for `Cohttp.Header`.
* Expose Fieldslib setters and getters for most of the `Cohttp` types (#38).
* `Cohttp.Set_cookie.t` is no longer an abstract type to make it easier to update (#38).
* [Lwt] ignore SIGPIPE unconditionally if using the Lwt/Unix module (#37).
* Rename `Cookie` creation parameters for consistency (interface breaking, see #44).
* Fix transfer-length detection (regression from 0.9.11 in #42).
* Add Merin editor file (#41).

0.9.11 (2013-10-27):
* Request module: When sending a request, add the port information in the host header field if available.
* Request module: When parsing a request, add scheme, host and port information in the uri.
* TCP server: When creating the socket for the server, do not force PF_INET6 but take the sockaddr value.
* Add HTTP OPTIONS method.
* Use getaddrinfo instead of gethostbyname for DNS resolution.
* Async: improve HTTP/1.0 support (#35).
* Build with debug symbols, binary annotations by default.
* Add Travis CI test scripts.

0.9.10 (2013-06-21):
* Add `set-cookie` header extraction functions for clients that read cookies.
* Explicitly flush the debug output when the `COHTTP_DEBUG` env variable is set.
* [async] Add client head/post/patch/delete methods.
* [lwt] Client.head no longer returns a response body, just the metadata.
* [lwt] Do not send chunked encoding headers with GET/DELETE requests that have no body.

0.9.9 (2013-06-12):
* Disable the mirage executable test as it was building too aggressively and breaking builds.

0.9.8 (2013-05-24):
* Lwt interface change: Rewrite Lwt backends to share code, and remove duplicate function calls from Uri.
* Depend on `Uri` 1.3.8+ as it exposes the parameter query functions now removed from `Request`.
* Do not depend on Cstruct in core library, as only Mirage needs it.
* Remove `Cohttp_async.body` type alias and just use `string Pipe.Reader.t` for more explicit types.

0.9.7 (2013-05-10):
* Attach a GC finaliser to the Lwt client to ensure that even an HTTP body isn't consumed, the socket will eventually be closed (#11).
* Add an Async.Server interface, and revise the Client interface to be more in line with Core standards.
* Add 422 Unprocessable Entity code.
* Refactor modules better across Lwt/Async, but incompatible with earlier releases for Async (Lwt is unchanged at present).
* Add user agent string and User-Agent header helper function
* The git history of this release is full of adventures in parameterised monads and refactoring, but this isn't in the actual release. Yet.

0.9.6 (2013-03-18):
* Depend on Async (>= 109.12.00), which has an incompatible API with earlier versions.
* Rearrange core library files for `obuild` support.

0.9.5 (2012-12-29):
* Fix cookie parsing to retrieve the correct header.
* Update to `mirage-net` 0.5.0 API (based on cstruct 0.6.0).

0.9.4 (2012-12-19):
* Add Lwt `respond_redirect` and `respond_need_auth` helpers.
* Add enough Basic authorization support to serve a password-protected website.
* Fix Lwt file serving to not throw exception on trying to serve a directory.
* Port Async interface to 108.07.00 or higher (incompatible
  with earlier versions).

0.9.3 (2012-10-27):
* Add basic cookie support back to the portable library.
* `Cohttp_lwt.Client.post_form` now uses non-chunked encoding for
  the POST instead of chunked.
* Various improvements and tests for the pipelined Lwt Client.callv
* If an Lwt callback does not consume a body, ensure it has
  been drained by the API to prevent future pipelines from stalls.
* Fix handling of Lwt server non-empty POST bodies.
* Map the `put` functions to HTTP PUT instead of POST.

0.9.2 (2012-09-20):
* Add Request.get_param to extract a singleton key from queries.
* Fix chunked encoding handling when short reads occur.
* Install HTML documentation for all enabled drivers.
* Use ocaml-uri-1.3.2 interface for query parsing.
* Lwt: Add Server.respond_file and resolve_file for the Unix
  library to make it easier to serve static files.
* Lwt: Server.respond_not_found takes an optional Uri.t now.

0.9.1 (2012-09-11):
* Functorise for Async, Lwt_unix and Mirage.
* Use URI and Re libraries to not need Str any more.
* More robust parsing for various HTTP headers.

0.9.0 (2012-08-01):
* Initial public release.
