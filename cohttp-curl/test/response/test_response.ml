open Cohttp_curl.Private

(* Reads one request head, then sends a reply, for each of [replies]. *)
let serve listener on_line replies =
  let fd, _ = Unix.accept listener in
  let input = Unix.in_channel_of_descr fd in
  let output = Unix.out_channel_of_descr fd in
  List.iter
    (fun reply ->
      let rec read_head () =
        match input_line input with
        | "\r" -> ()
        | line ->
            on_line line;
            read_head ()
      in
      read_head ();
      output_string output reply;
      flush output)
    replies;
  close_in input

(* The outcome of the transfer, the body and the responses delivered. *)
let get ?(tunnel = false) ?headers ?(on_line = ignore) replies =
  let listener = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.bind listener (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen listener 1;
  let port =
    match Unix.getsockname listener with
    | ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let server = Printf.sprintf "http://127.0.0.1:%d/" port in
  let responses = ref [] in
  let request =
    Request.create ~timeout_ms:3000 ?headers `GET
      ~uri:(if tunnel then "http://example.invalid/" else server)
      ~input:Source.empty ~output:Sink.string
      ~on_response:(fun r -> responses := r :: !responses)
  in
  let h = Request.curl request in
  Curl.set_proxy h (if tunnel then server else "");
  Curl.set_httpproxytunnel h tunnel;
  let server = Thread.create (serve listener on_line) replies in
  let result =
    Fun.protect
      ~finally:(fun () ->
        Curl.cleanup h;
        Unix.close listener)
      (fun () ->
        match Curl.perform h with
        | () -> Ok ()
        | exception Curl.CurlException (code, _, _) -> Error code)
  in
  Thread.join server;
  (result, Request.body request, !responses)

let test_final_response () =
  match
    get
      [
        "HTTP/1.1 100 Continue\r\n\
         X-Early: first\r\n\
         \r\n\
         HTTP/1.1 103 Early Hints\r\n\
         X-Early: second\r\n\
         \r\n\
         HTTP/1.1 200 OK\r\n\
         X-Final: a\r\n\
         \tb\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         2\r\n\
         ok\r\n\
         0\r\n\
         X-Trailer: t\r\n\
         \r\n";
      ]
  with
  | Ok (), "ok", [ response ] ->
      let headers = Http.Response.headers response in
      assert (Http.Response.status response = `OK);
      assert (Http.Header.get headers "x-early" = None);
      assert (Http.Header.get headers "x-final" = Some "a b")
  | _ -> failwith "expected exactly one final response"

let test_proxy () =
  match
    get ~tunnel:true
      [
        "HTTP/1.1 200 Connection established\r\nVia: proxy\r\n\r\n";
        "HTTP/1.1 404 Not Found\r\nContent-Length: 2\r\n\r\nno";
      ]
  with
  | Ok (), "no", [ response ] ->
      assert (Http.Response.status response = `Not_found);
      assert (Http.Header.get (Http.Response.headers response) "via" = None)
  | _ -> failwith "expected only the response of the server"

let test_proxy_refusal () =
  match
    get ~tunnel:true [ "HTTP/1.1 403 Forbidden\r\nContent-Length: 0\r\n\r\n" ]
  with
  | Error _, _, [] -> ()
  | _ -> failwith "expected an error and no response"

let test_request_headers () =
  let lines = ref [] in
  let result, _, _ =
    get
      ~headers:
        (Http.Header.of_list [ ("X-A", "1"); ("X-B", "2"); ("X-A", "3") ])
      ~on_line:(fun line -> if line.[0] = 'X' then lines := line :: !lines)
      [ "HTTP/1.1 204 No Content\r\n\r\n" ]
  in
  assert (result = Ok ());
  assert (List.rev !lines = [ "X-A: 1\r"; "X-B: 2\r"; "X-A: 3\r" ])

let () =
  test_final_response ();
  test_proxy ();
  test_proxy_refusal ();
  test_request_headers ()
