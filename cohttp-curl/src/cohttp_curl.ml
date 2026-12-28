module Sink = struct
  type _ t = String : int -> string t | Discard : unit t

  let string_with_limit ~max_bytes =
    if max_bytes < 0 || max_bytes > Sys.max_string_length then
      invalid_arg "Sink.string_with_limit: invalid byte limit";
    String max_bytes

  let string =
    string_with_limit ~max_bytes:(min Sys.max_string_length (64 * 1024 * 1024))

  let discard = Discard
end

module Error = struct
  type t = Curl.curlCode

  let create x = x

  let is_timeout (t : t) =
    match t with Curl.CURLE_OPERATION_TIMEOUTED -> true | _ -> false

  let message t = Curl.strerror t
end

module Source = struct
  type t = Empty | String of string

  let empty = Empty
  let string s = String s

  let setup t h =
    match t with
    | Empty -> ()
    | String s ->
        let len = String.length s in
        let pos = ref 0 in
        Curl.setopt h (CURLOPT_UPLOAD true);
        Curl.setopt h (CURLOPT_INFILESIZELARGE (Int64.of_int len));
        Curl.setopt h
          (CURLOPT_READFUNCTION
             (fun max_asked ->
               let chunk = String.sub s !pos (min (len - !pos) max_asked) in
               pos := !pos + String.length chunk;
               chunk));
        (* curl starts again if a connection it reuses turns out to be closed. *)
        Curl.setopt h
          (CURLOPT_SEEKFUNCTION
             (fun offset -> function
               | SEEK_SET ->
                   pos := Int64.to_int offset;
                   SEEKFUNC_OK
               | SEEK_CUR | SEEK_END -> SEEKFUNC_CANTSEEK))
end

module String_io = Cohttp.Private.String_io
module Header_io = Cohttp.Private.Header_io.Make (String_io.M)

(* [Cohttp.Response] only reads HTTP/1 status lines, but curl also reports
   "HTTP/2 200". *)
let read_response ic =
  match Option.map (String.split_on_char ' ') (String_io.M.read_line ic) with
  | Some (version :: code :: _) -> (
      match (int_of_string_opt code, Header_io.read ic) with
      | Some code, `Ok headers ->
          let version = Http.Version.of_string version in
          let status = Http.Status.of_int code in
          Some (Http.Response.make ~version ~status ~headers ())
      | _ -> None)
  | _ -> None

(* The limit of libcurl 8.3 and later. Older versions have none. *)
let max_headers = 300 * 1024

(* libcurl delivers complete lines, including any interim responses and
   trailers. A short return from the callback reports a parse error to curl. *)
let response_headers curl on_response =
  let head = Buffer.create 1024 in
  let received = ref 0 in
  let finished = ref false in
  fun line ->
    let len = String.length line in
    received := !received + len;
    if !finished then len
    else if !received > max_headers then 0
    else (
      Buffer.add_string head line;
      match line with
      | "\r\n" | "\n" -> (
          let ic = String_io.open_in (Buffer.contents head) in
          Buffer.clear head;
          match read_response ic with
          | None -> 0
          | Some response when Cohttp.Response.Private.is_interim response ->
              len
          | Some _ when Curl.get_httpcode curl = 0 ->
              (* A proxy's reply to CONNECT: curl keeps its status apart. *)
              len
          | Some response ->
              finished := true;
              on_response response;
              len)
      | _ -> len)

module Request = struct
  type 'a t = {
    curl : Curl.t;
    body : 'a Sink.t;
    mutable body_buffer : Buffer.t option;
  }

  let curl t = t.curl

  let body (type a) (t : a t) : a =
    match t.body with
    | Discard ->
        assert (t.body_buffer = None);
        ()
    | String _ ->
        let res =
          Buffer.contents
            (match t.body_buffer with None -> assert false | Some s -> s)
        in
        t.body_buffer <- None;
        res

  let check_header name value =
    if not (Http.Private.Parser.is_token name) then
      invalid_arg "Invalid HTTP field name";
    if not (Http.Private.Parser.is_field_value value) then
      invalid_arg "Invalid HTTP field value"

  (* curl does not send "name: ", but turns "name;" into "name:". *)
  let header_line (name, value) =
    if String.trim value = "" then name ^ ";" else name ^ ": " ^ value

  let create (type a) ?timeout_ms ?headers method_ ~uri ~(input : Source.t)
      ~(output : a Sink.t) ~on_response : a t =
    let meth = Http.Method.to_string method_ in
    if not (Http.Private.Parser.is_token meth) then
      invalid_arg "Invalid HTTP method";
    Option.iter (Http.Header.iter check_header) headers;
    let response_body = ref None in
    let h = Curl.init () in
    let protocols = [ Curl.CURLPROTO_HTTP; Curl.CURLPROTO_HTTPS ] in
    Curl.setopt h (CURLOPT_PROTOCOLS protocols);
    Curl.setopt h (CURLOPT_REDIR_PROTOCOLS protocols);
    Curl.setopt h (CURLOPT_URL uri);
    Curl.setopt h (CURLOPT_CUSTOMREQUEST meth);
    Option.iter
      (fun headers ->
        let lines = List.map header_line (Http.Header.to_list headers) in
        Curl.setopt h (CURLOPT_HTTPHEADER lines))
      headers;
    Curl.setopt h (CURLOPT_HEADERFUNCTION (response_headers h on_response));
    Source.setup input h;
    if meth = "HEAD" then Curl.setopt h (CURLOPT_NOBODY true);
    Curl.setopt h
      (CURLOPT_WRITEFUNCTION
         (match output with
         | Discard -> fun s -> String.length s
         | String max_bytes ->
             let buf = Buffer.create (min 128 max_bytes) in
             response_body := Some buf;
             fun s ->
               let len = String.length s in
               if len > max_bytes - Buffer.length buf then (
                 Buffer.reset buf;
                 0)
               else (
                 Buffer.add_string buf s;
                 len)));
    (match timeout_ms with
    | None -> ()
    | Some tms -> Curl.setopt h (CURLOPT_TIMEOUTMS tms));
    { curl = h; body = output; body_buffer = !response_body }
end

module Private = struct
  module Error = Error
  module Sink = Sink
  module Source = Source
  module Request = Request
end
