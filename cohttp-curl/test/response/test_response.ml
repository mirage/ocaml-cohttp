open Cohttp_curl.Private

let serve listener =
  let fd, _ = Unix.accept listener in
  let input = Unix.in_channel_of_descr fd in
  let output = Unix.out_channel_of_descr fd in
  while input_line input <> "\r" do () done;
  output_string output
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
  flush output;
  close_in input

let () =
  let listener = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.bind listener (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen listener 1;
  let port =
    match Unix.getsockname listener with
    | ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let uri = Printf.sprintf "http://127.0.0.1:%d/" port in
  let responses = ref [] in
  let request =
    Request.create ~timeout_ms:3000 `GET ~uri ~input:Source.empty
      ~output:Sink.string ~on_response:(fun r -> responses := r :: !responses)
  in
  let h = Request.curl request in
  Curl.set_proxy h "";
  let server = Thread.create serve listener in
  Fun.protect
    ~finally:(fun () ->
      Curl.cleanup h;
      Unix.close listener)
    (fun () -> Curl.perform h);
  Thread.join server;
  assert (Request.body request = "ok");
  match !responses with
  | [ response ] ->
      let headers = Http.Response.headers response in
      assert (Http.Response.status response = `OK);
      assert (Http.Header.get headers "x-early" = None);
      assert (Http.Header.get headers "x-final" = Some "a b")
  | _ -> failwith "expected exactly one final response"
