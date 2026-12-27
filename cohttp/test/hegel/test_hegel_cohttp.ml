(* Properties of message reading and writing over a buffered input. The input
   is the buffer that the Lwt and Async backends use, refilled from a list of
   segments, so a failure at a refill boundary is reproducible. *)

open Hegel
open Cohttp_hegel
open Property
module Bytebuffer = Http_bytebuffer.Bytebuffer

module Direct = struct
  type 'a t = 'a

  let ( >>= ) x f = f x
  let ( >>| ) x f = f x
  let return x = x
end

module Buffered =
  Bytebuffer.Make
    (Direct)
    (struct
      type src = string list ref

      let refill src buf ~pos ~len =
        match !src with
        | [] -> `Eof
        | s :: rest ->
            let s, later = String.cut_first len s in
            Bytes.blit_string s 0 buf pos (String.length s);
            src := if later = "" then rest else later :: rest;
            `Ok (String.length s)
    end)

module IO = struct
  include Direct

  type ic = { buf : Bytebuffer.t; src : string list ref }
  type oc = Buffer.t
  type conn = unit

  let input segments = { buf = Bytebuffer.create 0x4000; src = ref segments }
  let refill ic = Buffered.refill ic.buf ic.src

  let with_input_buffer ic ~f =
    let buf = Bytes.unsafe_to_string (Bytebuffer.unsafe_buf ic.buf) in
    let r, consumed =
      f buf ~pos:(Bytebuffer.pos ic.buf) ~len:(Bytebuffer.length ic.buf)
    in
    Bytebuffer.drop ic.buf consumed;
    r

  let read_line ic = Buffered.read_line ic.buf ic.src
  let read ic n = Buffered.read ic.buf ic.src n
  let write = Buffer.add_string
  let flush _ = ()

  (* Everything that has not been consumed. *)
  let rest ic = Bytebuffer.to_string ic.buf ^ String.concat "" !(ic.src)
end

module Request = Cohttp.Request.Private.Make (IO)
module Response = Cohttp.Response.Private.Make (IO)

let read_all read =
  let b = Buffer.create 64 in
  let rec go () =
    match read () with
    | Cohttp.Transfer.Chunk s ->
        Buffer.add_string b s;
        go ()
    | Final_chunk s -> Buffer.add_string b s
    | Done -> ()
  in
  go ();
  Buffer.contents b

let read_message read has_body make_reader read_chunk ic =
  match read ic with
  | `Eof -> failwith "Eof"
  | `Invalid m -> failwith ("Invalid: " ^ m)
  | `Ok message when has_body message = `No -> (message, "")
  | `Ok message ->
      let reader = make_reader message ic in
      (message, read_all (fun () -> read_chunk reader))

let read_request =
  read_message Request.read Http.Request.has_body Request.make_body_reader
    Request.read_body_chunk

let read_response =
  read_message Response.read Cohttp.Response.has_body Response.make_body_reader
    Response.read_body_chunk

let check_request tc ic (r : Wire.request) =
  let req, body = read_request ic in
  same_request tc r req;
  same tc "body" (Wire.content r.body) body

let check_response tc ic (r : Wire.response) =
  let res, body = read_response ic in
  same_response tc r res;
  same tc "body" (Wire.content r.rbody) body

let pipelined_requests tc =
  let rs = draw tc ~label:"requests" (lists Gen.request ~max_size:4 ()) in
  let ic = IO.input (Gen.cut tc (Wire.concat Wire.render_request rs)) in
  List.iter (check_request tc ic) rs;
  require tc ~msg:"Eof after the last request" (Request.read ic = `Eof);
  same tc "rest" "" (IO.rest ic)

let pipelined_responses tc =
  let rs =
    draw tc ~label:"responses" (lists Gen.delimited_response ~max_size:3 ())
  in
  let rs = rs @ [ draw tc ~label:"last" Gen.response ] in
  let ic = IO.input (Gen.cut tc (Wire.concat Wire.render_response rs)) in
  List.iter (check_response tc ic) rs;
  same tc "rest" "" (IO.rest ic)

(* However a message is damaged, the reader must not report a complete one. *)
let expect_failure read segments =
  match read (IO.input segments) with
  | exception Failure _ -> ()
  | _, body -> failwith (Printf.sprintf "complete, with body %S" body)

let truncated_request part tc =
  let r = draw tc ~label:"request" Gen.request in
  let head body = Wire.render_request_head { r with body } in
  expect_failure read_request (Gen.cut tc (Gen.truncated tc part head))

let truncated_response part tc =
  let r = draw tc ~label:"response" Gen.response in
  let head rbody = Wire.render_response_head { r with status = 200; rbody } in
  expect_failure read_response (Gen.cut tc (Gen.truncated tc part head))

let invalid_request tc =
  let cut = Gen.cut tc in
  for_each tc Gen.invalid_heads (fun head ->
      match Request.read (IO.input (cut (head ^ "0\r\n\r\n"))) with
      | `Invalid _ -> ()
      | `Eof -> failwith "Eof"
      | `Ok _ -> failwith "accepted")

let chunked_head = "POST /r HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"

(* A chunked body whose first chunk is followed by a malformed size line. *)
let invalid_chunk_size tc =
  let cut = Gen.cut tc in
  for_each tc Gen.invalid_sizes (fun line ->
      expect_failure read_request
        (cut (chunked_head ^ "1\r\na\r\n" ^ line ^ "\r\n\r\n")))

(* A malformed trailer must not end the body, or the rest of the section would
   be read as the next request. *)
let invalid_trailer tc =
  let cut = Gen.cut tc in
  for_each tc Gen.invalid_trailers (fun line ->
      expect_failure
        (fun ic ->
          ignore (read_request ic);
          read_request ic)
        (cut (chunked_head ^ "0\r\n" ^ line ^ Gen.smuggled)))

(* RFC 9112, section 5.2: a recipient replaces a fold with spaces. *)
let folded_fields tc =
  let word = text ~min_size:1 ~max_size:5 ~alphabet:"abc:=" () in
  let words = draw tc ~label:"words" (lists word ~min_size:1 ~max_size:5 ()) in
  let fold =
    draw tc ~label:"fold" (Gen.choice [ "\r\n "; "\r\n\t"; " \r\n  " ])
  in
  let wire =
    "HTTP/1.1 200 OK\r\nX-A: "
    ^ String.concat fold words
    ^ "\r\nX-B: b\r\nContent-Length: 0\r\n\r\n"
  in
  let res, _ = read_response (IO.input (Gen.cut tc wire)) in
  let get = Http.Header.get res.headers in
  same tc "X-A" (String.concat " " words) (Option.get (get "x-a"));
  require tc ~msg:"X-B" (get "x-b" = Some "b")

(* A head is accepted up to a limit of 16 KiB and rejected above it, whatever
   the number of fields and wherever the segments end. *)
let head_limit ?(uncounted = 0) render read tc =
  let limit = uncounted + (16 * 1024) in
  let size =
    draw tc ~label:"size"
      (one_of [ Gen.range 200 40_000; Gen.range (limit - 3) (limit + 3) ])
  in
  let width = draw tc ~label:"field width" (Gen.range 5 20_000) in
  let field width = "a:" ^ String.make (width - 4) 'x' ^ "\r\n" in
  let space = size - String.length (render "") in
  let others = max 0 ((space / width) - 1) in
  let fields =
    String.concat ""
      (field (space - (others * width))
      :: List.init others (fun _ -> field width))
  in
  let head = render fields in
  require tc ~msg:"rendered size" (String.length head = size);
  match read (IO.input (Gen.cut tc head)) with
  | `Ok _ -> require tc ~msg:"accepted a head over the limit" (size <= limit)
  | `Invalid _ | (exception Failure _) ->
      require tc ~msg:"rejected a head within the limit" (size > limit)
  | `Eof -> failwith "Eof"

let request_head_limit =
  head_limit (fun f -> "GET / HTTP/1.1\r\n" ^ f ^ "\r\n") Request.read

(* The status line does not count towards the limit. *)
let response_head_limit =
  let status_line = "HTTP/1.1 200 OK\r\n" in
  head_limit
    ~uncounted:(String.length status_line)
    (fun f -> status_line ^ f ^ "\r\n")
    Response.read

(* Writing a message and reading it back, with the body in arbitrary pieces.
   Empty pieces must not end a chunked body. *)
let write_then_read tc =
  let pieces =
    draw tc ~label:"pieces" (lists (binary ~max_size:30 ()) ~max_size:5 ())
  in
  let chunked = draw tc ~label:"chunked" (booleans ()) in
  let flush = draw tc ~label:"flush" (booleans ()) in
  let cut = Gen.cut tc in
  let body = String.concat "" pieces in
  let encoding =
    if chunked then Cohttp.Transfer.Chunked
    else Fixed (Int64.of_int (String.length body))
  in
  let round_trip write read =
    let oc = Buffer.create 100 in
    write oc;
    write oc;
    let ic = IO.input (cut (Buffer.contents oc)) in
    let first = read ic in
    let second = read ic in
    same tc "rest" "" (IO.rest ic);
    [ first; second ]
  in
  let uri = Uri.of_string "http://a/r?q" in
  let req = Cohttp.Request.make ~meth:`POST ~encoding uri in
  round_trip
    (Request.write ~flush
       (fun w -> List.iter (Request.write_body w) pieces)
       req)
    read_request
  |> List.iter (fun ((req' : Http.Request.t), body') ->
      require tc ~msg:"request" (Http.Request.compare req req' = 0);
      same tc "request body" body body');
  let res = Cohttp.Response.make ~status:`OK ~encoding () in
  round_trip
    (Response.write ~flush
       (fun w -> List.iter (Response.write_body w) pieces)
       res)
    read_response
  |> List.iter (fun (res', body') ->
      require tc ~msg:"response" (Http.Response.compare res res' = 0);
      same tc "response body" body body')

(* A line ends at CRLF, wherever the segments and the buffer end. *)
let buffered_lines tc =
  (* Up to the limit of 16 KiB, which includes the CRLF. *)
  let long = map (fun n -> String.make n 'x') (Gen.range 16_370 16_381) in
  let short = text ~max_size:20 ~alphabet:"ab \r" () in
  let line = one_of [ short; Gen.printed Gen.show_size long ] in
  let lines = draw tc ~label:"lines" (lists line ~max_size:5 ()) in
  let ic = IO.input (Gen.cut tc (Wire.concat (fun l -> l ^ "\r\n") lines)) in
  List.iter (fun l -> same tc "line" l (Option.get (IO.read_line ic))) lines;
  require tc ~msg:"None at the end" (IO.read_line ic = None)

(* A resolved path stays below the document root. *)
let path_confined tc =
  let root = "/srv/www" in
  let segment =
    String.split_on_char ' ' ".. . a %2e%2e %2E. ..%2f %2f %5c %00 %252e"
  in
  let segments =
    draw tc ~label:"segments"
      (lists (Gen.choice ("" :: segment)) ~max_size:8 ())
  in
  let uri = Uri.of_string ("http://h/" ^ String.concat "/" segments) in
  let path = Cohttp.Path.resolve_local_file ~docroot:root ~uri in
  note tc (Printf.sprintf "path: %S" path);
  require tc ~msg:"below the root" (String.starts_with ~prefix:root path);
  let step depth s =
    let change = match s with ".." -> -1 | "" | "." -> 0 | _ -> 1 in
    require tc ~msg:"escapes the root" (depth + change >= 0);
    depth + change
  in
  String.drop_first (String.length root) path
  |> String.split_on_char '/'
  |> List.fold_left step 0
  |> ignore

let () =
  let group name = group ~suite:"cohttp" name in
  Alcotest.run "cohttp properties"
    [
      group "read"
        [
          ("pipelined requests", pipelined_requests);
          ("pipelined responses", pipelined_responses);
          ("folded response fields", folded_fields);
          ("buffered lines", buffered_lines);
        ];
      group "reject"
        [
          ("truncated request head", truncated_request `Head);
          ("truncated request body", truncated_request `Body);
          ("truncated response head", truncated_response `Head);
          ("truncated response body", truncated_response `Body);
          ("invalid request head", invalid_request);
          ("invalid chunk size", invalid_chunk_size);
          ("malformed trailer", invalid_trailer);
          ("request head limit", request_head_limit);
          ("response head limit", response_head_limit);
        ];
      group "write" [ ("write then read", write_then_read) ];
      group "path" [ ("stays below the root", path_confined) ];
    ]
