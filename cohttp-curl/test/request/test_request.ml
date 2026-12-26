open Cohttp_curl.Private

let create meth fields =
  Request.create meth
    ~headers:(Http.Header.of_list fields)
    ~uri:"file:///dev/null" ~input:Source.empty ~output:Sink.discard
    ~on_response:ignore

let reject meth fields =
  match create meth fields with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "invalid method or header accepted"

let () =
  reject (`Other "") [];
  reject (`Other "bad method") [];
  reject (`Other "GET\r\n") [];
  List.iter (fun name -> reject `GET [ (name, "v") ]) [ ""; "x:"; "x\n"; "x y" ];
  List.iter
    (fun value -> reject `GET [ ("x", value) ])
    [ "a\rb"; "b\nc"; "a\000b" ];
  let h = Request.curl (create (`Other "M-SEARCH") [ ("X-Name", "a\tb") ]) in
  Fun.protect
    ~finally:(fun () -> Curl.cleanup h)
    (fun () ->
      match Curl.perform h with
      | exception Curl.CurlException (CURLE_UNSUPPORTED_PROTOCOL, _, _) -> ()
      | () -> failwith "non-HTTP transfer accepted")
