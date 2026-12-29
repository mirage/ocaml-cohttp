(* Generators for messages that are valid by construction, and for requests
   with one defect that a recipient must reject. *)

open Hegel
open Wire

let printed to_string g =
  with_printer (fun x -> Sexplib0.Sexp.Atom (to_string x)) g

let build to_string f = printed to_string (composite f)
let choice xs = printed Fun.id (sampled_from xs)
let range min_value max_value = integers ~min_value ~max_value ()
let show_size s = Printf.sprintf "<%d bytes>" (String.length s)

(* Weighted towards the value separators and case changes that parsers treat
   specially. *)
let tchars =
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!#$%&'*+-.^_`|~"

let token = text ~min_size:1 ~max_size:12 ~alphabet:tchars ()

(* The harness or the framing gives these fields a meaning. *)
let reserved =
  [
    "content-length";
    "content-range";
    "transfer-encoding";
    "connection";
    "expect";
    "host";
    "x-mode";
  ]

let field_name =
  one_of
    [
      choice [ "Accept"; "accept"; "Cookie"; "Set-Cookie"; "X-A"; "x-a"; "Via" ];
      filter (fun n -> not (List.mem (String.lowercase_ascii n) reserved)) token;
    ]

(* field-value: visible characters and obs-text, with spaces and tabs only in
   the interior. *)
let field_value =
  let visible = String.init 94 (fun i -> Char.chr (0x21 + i)) in
  let special = [ "\x80"; "\xff"; "caf\xc3\xa9"; ":"; ","; ";"; "\""; "=" ] in
  let piece =
    one_of [ text ~min_size:1 ~max_size:8 ~alphabet:visible (); choice special ]
  in
  build Fun.id (fun tc ->
      let words = draw_silent tc (lists piece ~max_size:4 ()) in
      let sep = draw_silent tc (choice [ " "; "\t"; ""; "  " ]) in
      String.concat sep words)

let gen_field =
  build render_field (fun tc ->
      let name = draw_silent tc field_name in
      let before = draw_silent tc (choice [ " "; ""; "  "; "\t"; " \t " ]) in
      let value = draw_silent tc field_value in
      let after = draw_silent tc (choice [ ""; " "; "\t"; " \t" ]) in
      { name; before; value; after })

let fields = lists gen_field ~max_size:5 ()

let payload =
  one_of
    [
      binary ~max_size:40 ();
      (* Bodies that look like framing expose a reader that loses its place. *)
      choice
        [
          "\r\n";
          "0\r\n\r\n";
          "GET /smuggled HTTP/1.1\r\nHost: a\r\n\r\n";
          "HTTP/1.1 200 OK\r\n\r\n";
          "\n";
          "\r";
        ];
      (* Larger than the 16 KiB input buffer, or than the 32 KiB read size. *)
      printed show_size
        (map
           (fun n -> String.init n (fun i -> Char.chr (i land 0xff)))
           (one_of [ range 16_380 16_390; range 32_760 32_775 ]));
    ]

let chunk_ext =
  one_of
    [
      choice [ "" ];
      choice
        [
          ";a"; ";a=b"; ";a=\"b c\""; " ;a"; ";a;b=c"; ";" ^ String.make 40 'x';
        ];
    ]

let hex tc n =
  let zeros = String.make (draw_silent tc (range 0 3)) '0' in
  let s = Printf.sprintf "%s%x" zeros n in
  if draw_silent tc (booleans ()) then String.uppercase_ascii s else s

let show_body b =
  let s = render_body b in
  if String.length s <= 400 then s
  else String.take_first 200 s ^ "..." ^ show_size s

let chunked =
  build show_body (fun tc ->
      let chunk data =
        let size = hex tc (String.length data) in
        { data; size; ext = draw_silent tc chunk_ext }
      in
      let data = lists (filter (( <> ) "") payload) ~max_size:4 () in
      let chunks = List.map chunk (draw_silent tc data) in
      let last = hex tc 0 ^ draw_silent tc chunk_ext in
      let trailers = draw_silent tc (lists gen_field ~max_size:2 ()) in
      Chunked { chunks; last; trailers })

let fixed = printed show_body (map (fun s -> Fixed s) payload)
let body = one_of [ printed show_body (just Empty); fixed; chunked ]

let target =
  let pchars = "abcXYZ019-._~!$&'()*+,;=:@/" in
  build Fun.id (fun tc ->
      let prefix = draw_silent tc (choice [ ""; "%20"; "%2F.."; "." ]) in
      let path = draw_silent tc (text ~max_size:12 ~alphabet:pchars ()) in
      let query = draw_silent tc (choice [ ""; "?"; "?a=b&c"; "?q=%26/?" ]) in
      (* A leading "//" would make the target a network-path reference. *)
      "/r" ^ prefix ^ path ^ query)

let meth =
  one_of
    [
      choice [ "GET"; "POST"; "PUT"; "DELETE"; "PATCH"; "OPTIONS"; "TRACE" ];
      filter (fun m -> m <> "CONNECT" && m <> "HEAD") token;
    ]

let show_request r = render_request_head r ^ show_body r.body

let request =
  build show_request (fun tc ->
      let meth = draw_silent tc meth in
      let target = draw_silent tc target in
      let fields = field "Host" "a" :: draw_silent tc fields in
      { meth; target; minor = 1; fields; body = draw_silent tc body })

let show_response r = render_response_head r ^ show_body r.rbody
let statuses = [ 200; 201; 204; 206; 301; 304; 404; 500; 299; 799 ]

let response_with ~body =
  build show_response (fun tc ->
      let status = draw_silent tc (sampled_from statuses) in
      let reason = draw_silent tc (choice [ "OK"; ""; "Not Found"; "a: b" ]) in
      let rfields = draw_silent tc fields in
      let bodiless = status = 204 || status = 304 in
      let rbody = if bodiless then Empty else draw_silent tc body in
      { status; reason; rfields; rbody })

let until_close = printed show_body (map (fun s -> Until_close s) payload)

(* Without framing a response body runs until the connection closes, so [Empty]
   appears only with a status that has no body. *)
let response = response_with ~body:(one_of [ fixed; chunked; until_close ])
let delimited_response = response_with ~body:(one_of [ fixed; chunked ])

let interim =
  build show_response (fun tc ->
      let status = draw_silent tc (sampled_from [ 100; 103 ]) in
      let rfields = draw_silent tc fields in
      { status; reason = "Interim"; rfields; rbody = Empty })

(* Splits a string into segments. Small offsets split the head, where most
   state is. *)
let cut tc =
  let offsets = lists (one_of [ range 0 200; range 0 70_000 ]) ~max_size:6 () in
  Wire.cut (draw tc ~label:"cuts" offsets)

(* Request heads that a server must not accept. *)
let invalid_heads =
  let with_field f = "POST /r HTTP/1.1\r\nHost: a\r\n" ^ f ^ "\r\n" in
  List.map with_field
    [
      "Content-Length: 3\r\nTransfer-Encoding: chunked\r\n";
      "Transfer-Encoding: chunked\r\nContent-Length: 3\r\n";
      "Content-Length: 3\r\nContent-Length: 4\r\n";
      "Content-Length: +3\r\n";
      "Content-Length: -3\r\n";
      "Content-Length: 0x3\r\n";
      "Content-Length: 1_0\r\n";
      "Content-Length: \r\n";
      "Content-Length: 99999999999999999999\r\n";
      "Transfer-Encoding: chunked, gzip\r\n";
      "Transfer-Encoding: xchunked\r\n";
      "Transfer-Encoding : chunked\r\n";
      "Transfer-Encoding:\r\n chunked\r\n";
      "X-A: a\rb\r\n";
      "X-A: a\nX-B: b\r\n";
      "X-A: a\000b\r\n";
      ": a\r\n";
      "nocolon\r\n";
    ]
  @ [
      (* With a valid body, or the server closes because of the body. *)
      "POST /r HTTP/1.0\r\nConnection: keep-alive\r\n"
      ^ "Transfer-Encoding: chunked\r\n\r\n0\r\n\r\n";
      "GET /r http/1.1\r\n\r\n";
      "GET /r HTTP/1.2\r\n\r\n";
      "GET /r HTTP/2.0\r\n\r\n";
      "GET /r\r\n\r\n";
      "GET /r x HTTP/1.1\r\n\r\n";
      "GET\t/r HTTP/1.1\r\n\r\n";
      "GET /r HTTP/1.1\n\r\n\r\n";
    ]
  (* method = token *)
  @ List.map
      (fun m -> m ^ " /r HTTP/1.1\r\nHost: a\r\n\r\n")
      [ ""; "G(T"; "G:T"; "\"GET\""; "G\xffT" ]

(* Lines that are not a chunk size. *)
let invalid_sizes =
  [ "0x0"; "-1"; "+0"; "g"; "0 0"; "0_0"; " 0"; "0,"; "0\r"; ""; ";a"; " " ]

(* Lines in a trailer section that do not end in CRLF. *)
let invalid_trailers = [ "a: b\n"; "a: b\nc: d\r\n"; "\n" ]
let smuggled = "GET /smuggled HTTP/1.1\r\nHost: a\r\n\r\n"

(* Bodies whose length shows when they are cut short. *)
let delimited = one_of [ filter (fun b -> content b <> "") fixed; chunked ]

(* The lengths at which a cut leaves a last line that reads as the size zero,
   such as "0" from "0a". The line has no CRLF, so the body is not complete. *)
let zero_size_cuts start = function
  | Chunked { chunks; last; _ } ->
      let from offset n = List.init n (fun i -> offset + i + 1) in
      let rec go offset = function
        | [] -> from offset (String.length last + 1)
        | c :: rest ->
            let zeros = String.take_first_while (( = ) '0') c.size in
            from offset (String.length zeros)
            @ go (offset + String.length (render_chunk c)) rest
      in
      go start chunks
  | _ -> []

(* A message that is cut short in this part, given its head for each body. *)
let truncated tc part render_head =
  let body = if part = `Zero_size then chunked else delimited in
  let body = draw tc ~label:"body" body in
  let head = render_head body in
  let start = String.length head in
  let length =
    match part with
    | `Head -> range 0 (start - 1)
    | `Body -> range start (start + complete_at body - 1)
    | `Zero_size ->
        printed string_of_int (sampled_from (zero_size_cuts start body))
  in
  String.take_first (draw tc ~label:"length" length) (head ^ render_body body)
