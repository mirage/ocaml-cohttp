(* A model of HTTP/1.1 messages as they appear on the wire. It shares no code
   with cohttp: a test renders a message with this module, passes the bytes to
   cohttp, and compares the result with the message it started from. *)

type field = {
  name : string;
  before : string;  (** Optional whitespace before the value. *)
  value : string;  (** The value a recipient must see. *)
  after : string;
}

type chunk = {
  data : string;  (** Never empty. *)
  size : string;  (** The size as spelled, such as ["00a"]. *)
  ext : string;  (** Empty, or an extension with its semicolon. *)
}

type body =
  | Empty  (** No framing fields. *)
  | Fixed of string
  | Chunked of { chunks : chunk list; last : string; trailers : field list }
  | Until_close of string  (** Responses only. *)

type request = {
  meth : string;
  target : string;
  minor : int;
  fields : field list;
  body : body;
}

type response = {
  status : int;
  reason : string;
  rfields : field list;
  rbody : body;
}

(* [concat f xs] is the concatenation of [f x] for each [x]. *)
let concat f xs = String.concat "" (List.map f xs)
let field name value = { name; before = " "; value; after = "" }

let render_field f =
  Printf.sprintf "%s:%s%s%s\r\n" f.name f.before f.value f.after

let render_fields = concat render_field
let render_chunk c = Printf.sprintf "%s%s\r\n%s\r\n" c.size c.ext c.data

let framing_fields = function
  | Empty | Until_close _ -> []
  | Fixed s -> [ field "Content-Length" (string_of_int (String.length s)) ]
  | Chunked _ -> [ field "Transfer-Encoding" "chunked" ]

let render_body = function
  | Empty -> ""
  | Fixed s | Until_close s -> s
  | Chunked { chunks; last; trailers } ->
      concat render_chunk chunks
      ^ last
      ^ "\r\n"
      ^ render_fields trailers
      ^ "\r\n"

(* The bytes of [render_body] after which the content is known to be complete.
   A chunked body is complete at the zero-size chunk, before its trailers (RFC
   9112, section 8). *)
let complete_at = function
  | Chunked { trailers; _ } as b ->
      let trailer_section = String.length (render_fields trailers) + 2 in
      String.length (render_body b) - trailer_section
  | b -> String.length (render_body b)

let content = function
  | Empty -> ""
  | Fixed s | Until_close s -> s
  | Chunked { chunks; _ } -> concat (fun (c : chunk) -> c.data) chunks

let all_fields r = r.fields @ framing_fields r.body
let all_rfields r = r.rfields @ framing_fields r.rbody
let pairs = List.map (fun f -> (f.name, f.value))
let show_pairs = concat (fun (k, v) -> k ^ ": " ^ v ^ "\n")

let render_request_head r =
  Printf.sprintf "%s %s HTTP/1.%d\r\n%s\r\n" r.meth r.target r.minor
    (render_fields (all_fields r))

let render_request r = render_request_head r ^ render_body r.body

let render_response_head r =
  Printf.sprintf "HTTP/1.1 %03d %s\r\n%s\r\n" r.status r.reason
    (render_fields (all_rfields r))

let render_response r = render_response_head r ^ render_body r.rbody

(* [cut cuts s] splits [s] into segments. Each cut is an offset modulo the
   length, so any list of integers describes a valid segmentation. *)
let cut cuts s =
  let n = max 1 (String.length s) in
  let rec go at s = function
    | [] -> [ s ]
    | c :: cuts ->
        let segment, rest = String.cut_first (c - at) s in
        segment :: go c rest cuts
  in
  List.sort compare (List.map (fun c -> c mod n) cuts)
  |> go 0 s
  |> List.filter (( <> ) "")
