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

  let to_curl_callback t =
    match t with
    | Empty -> fun _ -> ""
    | String s ->
        let len = String.length s in
        let pos = ref 0 in
        fun max_asked ->
          if !pos >= len then ""
          else
            let chunk_len = min (len - !pos) max_asked in
            let res = String.sub s !pos chunk_len in
            pos := !pos + chunk_len;
            res
end

(* libcurl delivers complete lines, including any interim responses and
   trailers. A short return from the callback reports a parse error to curl. *)
let response_headers on_response =
  let state = ref `Status in
  let fields = ref [] in
  fun line ->
    let len = String.length line in
    match !state with
    | `Done -> len
    | `Status -> (
        match String.split_on_char ' ' (String.trim line) with
        | version :: code :: _ -> (
            match int_of_string_opt code with
            | Some n when n >= 100 && n <= 999 ->
                state := `Fields (Http.Version.of_string version, n);
                len
            | _ -> 0)
        | _ -> 0)
    | `Fields (version, code) -> (
        match line with
        | "\r\n" | "\n" ->
            let headers =
              List.rev_map
                (fun (k, parts) -> (k, String.concat " " (List.rev parts)))
                !fields
              |> Http.Header.of_list
            in
            fields := [];
            if code < 200 && code <> 101 then state := `Status
            else (
              state := `Done;
              on_response
                (Http.Response.make ~version ~status:(Http.Status.of_int code)
                   ~headers ()));
            len
        | _ when len > 0 && (line.[0] = ' ' || line.[0] = '\t') -> (
            (* Unfold an obsolete continuation into the preceding value. *)
            match !fields with
            | [] -> 0
            | (k, parts) :: rest ->
                fields := (k, String.trim line :: parts) :: rest;
                len)
        | _ -> (
            match Stringext.cut line ~on:":" with
            | None | Some ("", _) -> 0
            | Some (k, v) ->
                fields := (String.trim k, [ String.trim v ]) :: !fields;
                len))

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

  (* RFC 9110 section 5.6.2 *)
  let check_token s =
    let invalid () = invalid_arg "Invalid HTTP method or field name" in
    if s = "" then invalid ();
    String.iter
      (function
        | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' -> ()
        | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_'
        | '`' | '|' | '~' ->
            ()
        | _ -> invalid ())
      s

  let check_header name value =
    check_token name;
    String.iter
      (function
        | '\000' .. '\008' | '\010' .. '\031' | '\127' ->
            invalid_arg "Invalid HTTP field value"
        | _ -> ())
      value

  let create (type a) ?timeout_ms ?headers method_ ~uri ~(input : Source.t)
      ~(output : a Sink.t) ~on_response : a t =
    let meth = Http.Method.to_string method_ in
    check_token meth;
    Option.iter (Http.Header.iter check_header) headers;
    let response_body = ref None in
    let h = Curl.init () in
    let protocols = [ Curl.CURLPROTO_HTTP; Curl.CURLPROTO_HTTPS ] in
    Curl.setopt h (CURLOPT_PROTOCOLS protocols);
    Curl.setopt h (CURLOPT_REDIR_PROTOCOLS protocols);
    Curl.setopt h (CURLOPT_URL uri);
    Curl.setopt h (CURLOPT_CUSTOMREQUEST meth);
    let () =
      match headers with
      | None -> ()
      | Some headers ->
          let buf = Buffer.create 128 in
          let headers =
            Http.Header.fold
              (fun key value acc ->
                Buffer.clear buf;
                Buffer.add_string buf key;
                Buffer.add_string buf ": ";
                Buffer.add_string buf value;
                Buffer.contents buf :: acc)
              headers []
            |> List.rev
          in
          Curl.setopt h (CURLOPT_HTTPHEADER headers)
    in
    Curl.setopt h (CURLOPT_HEADERFUNCTION (response_headers on_response));
    Curl.setopt h (CURLOPT_READFUNCTION (Source.to_curl_callback input));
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
