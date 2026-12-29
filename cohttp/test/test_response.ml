open Cohttp
module String_io = Cohttp.Private.String_io
module Response_io = Response.Private.Make (String_io.M)

let t_encoding =
  Alcotest.testable
    (fun fmt e -> Format.pp_print_string fmt (Transfer.string_of_encoding e))
    ( = )

let check_encoding name expected response =
  Alcotest.check t_encoding name expected (Response.encoding response)

let check_no_framing_headers name response =
  let headers = Response.headers response in
  Alcotest.(check (option string))
    (name ^ ": no transfer-encoding header")
    None
    (Header.get headers "transfer-encoding");
  Alcotest.(check (option string))
    (name ^ ": no content-length header")
    None
    (Header.get headers "content-length")

let bodyless_statuses =
  [
    `Continue;
    `Switching_protocols;
    `Processing;
    `Checkpoint;
    `No_content;
    `Not_modified;
    `Code 199;
  ]

let iter_bodyless f =
  List.iter
    (fun status -> f (Code.string_of_status status) status)
    bodyless_statuses

let default_encoding_is_chunked () =
  check_encoding "unspecified encoding defaults to chunked" Transfer.Chunked
    (Response.make ())

let explicit_encoding_is_used () =
  check_encoding "explicit encoding is used" (Transfer.Fixed 5L)
    (Response.make ~status:`OK ~encoding:(Transfer.Fixed 5L) ())

let encoding_from_headers () =
  check_encoding "encoding taken from supplied headers" (Transfer.Fixed 42L)
    (Response.make ~status:`OK
       ~headers:(Header.of_list [ ("content-length", "42") ])
       ())

let bodyless_has_no_encoding () =
  iter_bodyless (fun name status ->
      let r = Response.make ~status () in
      check_encoding (name ^ " is not chunked by default") Transfer.Unknown r;
      check_no_framing_headers name r)

let bodyless_ignores_explicit_encoding () =
  iter_bodyless (fun name status ->
      let chunked = Response.make ~status ~encoding:Transfer.Chunked () in
      check_encoding
        (name ^ " drops an explicit chunked encoding")
        Transfer.Unknown chunked;
      check_no_framing_headers (name ^ " (chunked)") chunked;
      let fixed = Response.make ~status ~encoding:(Transfer.Fixed 0L) () in
      check_encoding
        (name ^ " drops an explicit fixed encoding")
        Transfer.Unknown fixed;
      check_no_framing_headers (name ^ " (fixed)") fixed)

let t_has_body =
  Alcotest.testable
    (fun fmt -> function
      | `No -> Format.pp_print_string fmt "`No"
      | `Unknown -> Format.pp_print_string fmt "`Unknown"
      | `Yes -> Format.pp_print_string fmt "`Yes")
    ( = )

let bodyless_has_no_body () =
  iter_bodyless (fun name status ->
      Alcotest.check t_has_body (name ^ " has no body") `No
        (Response.has_body (Response.make ~status ())))

let write_response r =
  let buf = Buffer.create 128 in
  Response_io.write ~flush:false (fun _ -> ()) r buf;
  Buffer.contents buf

let write_chunked_response () =
  Alcotest.(check string)
    "a 200 response is framed as chunked"
    "HTTP/1.1 200 OK\r\ntransfer-encoding: chunked\r\n\r\n0\r\n\r\n"
    (write_response (Response.make ()))

let write_switching_protocols () =
  let r =
    Response.make ~status:`Switching_protocols
      ~headers:
        (Header.of_list [ ("upgrade", "websocket"); ("connection", "Upgrade") ])
      ()
  in
  Alcotest.(check string)
    "a 101 response is written without any framing"
    "HTTP/1.1 101 Switching Protocols\r\n\
     upgrade: websocket\r\n\
     connection: Upgrade\r\n\
     \r\n"
    (write_response r)

let write_no_content () =
  Alcotest.(check string)
    "a 204 response is written without any framing"
    "HTTP/1.1 204 No Content\r\n\r\n"
    (write_response (Response.make ~status:`No_content ()))

let write_not_modified () =
  Alcotest.(check string)
    "a 304 response is written without any framing"
    "HTTP/1.1 304 Not Modified\r\n\r\n"
    (write_response (Response.make ~status:`Not_modified ()))

let read_status raw =
  match Response_io.read (String_io.open_in raw) with
  | `Ok r -> Ok (Code.code_of_status (Response.status r))
  | `Invalid msg -> Error msg
  | `Eof -> Error "eof"

let read_status_codes () =
  let check name expected raw =
    Alcotest.(check (result int string)) name expected (read_status raw)
  in
  check "200" (Ok 200) "HTTP/1.1 200 OK\r\n\r\n";
  check "unknown code" (Ok 599) "HTTP/1.1 599 Whatever\r\n\r\n";
  check "no reason phrase" (Ok 204) "HTTP/1.1 204\r\n\r\n";
  check "letters" (Error "Malformed response status: BAD")
    "HTTP/1.1 BAD\r\n\r\n";
  check "negative" (Error "Malformed response status: -20")
    "HTTP/1.1 -20 OK\r\n\r\n";
  check "hexadecimal" (Error "Malformed response status: 0xC8")
    "HTTP/1.1 0xC8 OK\r\n\r\n";
  check "too long" (Error "Malformed response status: 2000")
    "HTTP/1.1 2000 OK\r\n\r\n"

let response_header_limit () =
  let response size =
    let field = "X: " in
    "HTTP/1.1 200 OK\r\n"
    ^ field
    ^ String.make (size - String.length field - 4) 'a'
    ^ "\r\n\r\n"
  in
  let check name expected raw =
    Alcotest.(check (result int string)) name expected (read_status raw)
  in
  let limit = 16 * 1024 in
  let too_large = Error "Response header too large" in
  check "body excluded" (Ok 200) (response limit ^ String.make limit 'b');
  check "final CRLF included" too_large (response (limit + 1));
  check "many short lines" too_large
    ("HTTP/1.1 200 OK\r\n"
    ^ String.concat "" (List.init 3000 (fun _ -> "X: a\r\n"))
    ^ "\r\n")

let folded_response_headers () =
  let ic =
    String_io.open_in
      "HTTP/1.1 200 OK\r\n\
       X: one\r\n\
      \  two\r\n\
       \tthree: four\r\n\
       Y: last\r\n\
      \ end\r\n\
       \r\n"
  in
  (match Response_io.read ic with
  | `Ok response ->
      Alcotest.(check (list (pair string string)))
        "unfold values"
        [ ("X", "one two three: four"); ("Y", "last end") ]
        (Header.to_list (Response.headers response))
  | _ -> Alcotest.fail "folded response rejected");
  Alcotest.(check (result int string))
    "orphan continuation" (Error "Unexpected header continuation")
    (read_status "HTTP/1.1 200 OK\r\n X: value\r\n\r\n");
  Alcotest.(check (result int string))
    "count whitespace before unfolding" (Error "Response header too large")
    (read_status
       ("HTTP/1.1 200 OK\r\nX: a\r\n" ^ String.make 16380 ' ' ^ "b\r\n\r\n"))

let read_malformed_header () =
  let ic =
    String_io.open_in
      "HTTP/1.1 200 OK\r\n\
       content-length: 0\r\n\
       malformed\r\n\
       transfer-encoding: chunked\r\n\
       \r\n"
  in
  match Response_io.read ic with
  | `Invalid _ -> ()
  | `Ok _ -> Alcotest.fail "a header line without a colon was accepted"
  | `Eof -> Alcotest.fail "unexpected end of input"

let response_framing () =
  let check expected fields =
    let actual =
      match
        Response_io.read
          (String_io.open_in ("HTTP/1.1 200 OK\r\n" ^ fields ^ "\r\n\r\n"))
      with
      | `Ok r ->
          let length = Header.get_multi (Response.headers r) "content-length" in
          Ok (Transfer.string_of_encoding (Response.encoding r), length)
      | `Invalid msg -> Error msg
      | `Eof -> Error "eof"
    in
    Alcotest.(check (result (pair string (list string)) string))
      fields expected actual
  in
  let four = Ok ("fixed[4]", [ "4" ]) in
  let invalid = Error "Invalid Content-Length" in
  check four "Content-Length: 4";
  check four "Content-Length: 4\r\nContent-Length: 4";
  check four "Content-Length: 4, 4";
  check four "Transfer-Encoding: identity\r\nContent-Length: 4";
  check invalid "Content-Length: 4\r\nContent-Length: 2";
  check invalid "Content-Length: 4, 2";
  check invalid "Content-Length: +4";
  check invalid "Content-Length: 4\012";
  check invalid "Content-Length: 4,\0124";
  (* A form feed is not whitespace: this coding is not chunked. *)
  let unknown = Ok ("unknown", []) in
  check four "Transfer-Encoding: chunked\012\r\nContent-Length: 4";
  check unknown "Transfer-Encoding: chunked\012";
  check unknown "Transfer-Encoding:\r\n \012chunked";
  check unknown "Transfer-Encoding: gzip,\r\n chunked\012";
  (* These are written as spaces, so they are read as spaces too. *)
  check (Ok ("chunked", [])) "Transfer-Encoding: chunked\r";
  check four "Content-Length: 4\r";
  check invalid "Content-Length:";
  check (Ok ("chunked", [])) "Content-Length: 4\r\nTransfer-Encoding: chunked"

let truncated_header () =
  let head = "HTTP/1.1 200 OK\r\nContent-Length: 3\r\nX: a\r\n" in
  let check name raw =
    Alcotest.(check (result int string))
      name (Error "Invalid or missing header line") (read_status raw)
  in
  check "after the status line" "HTTP/1.1 200 OK\r\n";
  check "before the empty line" head;
  Alcotest.(check (result int string))
    "complete" (Ok 200)
    (read_status (head ^ "\r\n"));
  (* [parse] keeps the fields that it has read. *)
  let module Header_io = Cohttp.Private.Header_io.Make (String_io.M) in
  Alcotest.(check (list (pair string string)))
    "parse"
    [ ("X", "a b") ]
    (Header.to_list (Header_io.parse (String_io.open_in "X: a\r\n b\r\n")))

let fixed_body () =
  let reader length data =
    let response = Response.make ~encoding:(Fixed length) () in
    Response_io.make_body_reader response (String_io.open_in data)
  in
  let read = Response_io.read_body_chunk in
  let complete = reader 3L "abc" in
  assert (read complete = Transfer.Final_chunk "abc");
  assert (read complete = Transfer.Done);
  assert (read (reader 0L "") = Transfer.Done);
  let short = reader 4L "abc" in
  assert (read short = Transfer.Chunk "abc");
  let check_truncated reader =
    Alcotest.check_raises "truncated body"
      (Failure "Unexpected end of fixed-length body") (fun () ->
        ignore (read reader))
  in
  check_truncated short;
  check_truncated short;
  check_truncated (reader 4L "")

let () =
  Alcotest.run "test_response"
    [
      ( "Encoding",
        [
          ("default is chunked", `Quick, default_encoding_is_chunked);
          ("explicit encoding", `Quick, explicit_encoding_is_used);
          ("from headers", `Quick, encoding_from_headers);
        ] );
      ( "Bodyless statuses",
        [
          ("no encoding by default", `Quick, bodyless_has_no_encoding);
          ( "explicit encoding ignored",
            `Quick,
            bodyless_ignores_explicit_encoding );
          ("no body", `Quick, bodyless_has_no_body);
        ] );
      ( "Serialization",
        [
          ("chunked", `Quick, write_chunked_response);
          ("101 Switching Protocols", `Quick, write_switching_protocols);
          ("204 No Content", `Quick, write_no_content);
          ("304 Not Modified", `Quick, write_not_modified);
        ] );
      ( "Parsing",
        [
          ("fixed-length body", `Quick, fixed_body);
          ("response header limit", `Quick, response_header_limit);
          ("status codes", `Quick, read_status_codes);
          ("folded response headers", `Quick, folded_response_headers);
          ("malformed header", `Quick, read_malformed_header);
          ("body framing", `Quick, response_framing);
          ("truncated header", `Quick, truncated_header);
        ] );
    ]
