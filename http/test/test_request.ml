open Http

let aeb = Alcotest.check Alcotest.bool

let requires_content_length_tests =
  let valid_meth () =
    [ `POST; `PUT; `PATCH ]
    |> List.map (fun meth ->
        Request.make ~meth "p" |> Request.requires_content_length)
    |> List.for_all Fun.id
    |> aeb "requires_content_length m = true, where m is `POST, `PUT or `PATCH"
         true
  in
  let invalid_meth () =
    [ `GET; `HEAD; `DELETE; `OPTIONS; `TRACE; `CONNECT; `Other "h" ]
    |> List.map (fun meth ->
        Request.make ~meth "p" |> Request.requires_content_length)
    |> List.for_all not
    |> aeb
         {| requires_content_length m = false, where m is `GET; `HEAD;`DELETE;`OPTIONS;`TRACE; `CONNECT;`Other "h" |}
         true
  in
  ( "requires_content_length",
    [
      ("Valid meth", `Quick, valid_meth); ("Invalid meth", `Quick, invalid_meth);
    ] )

let content_length_tests =
  let some_x () =
    [ (`POST, "0"); (`PUT, "233"); (`PATCH, "012345") ]
    |> List.map (fun (meth, len) ->
        match
          Request.make ~meth
            ~headers:(Header.of_list [ ("Content-Length", len) ])
            "p"
          |> Request.content_length
        with
        | Some x -> int_of_string len = x
        | None -> false)
    |> List.for_all Fun.id
    |> aeb "content_length t = Some x" true
  in

  let none () =
    [ (`POST, "-1"); (`PUT, "-233"); (`PATCH, "abc") ]
    |> List.map (fun (meth, len) ->
        match
          Request.make ~meth
            ~headers:(Header.of_list [ ("Content-Length", len) ])
            "p"
          |> Request.content_length
        with
        | Some _ -> false
        | None -> true)
    |> List.for_all Fun.id
    |> aeb "content_length t = None" true
  in

  let method_ () =
    [ `GET; `HEAD; `DELETE; `OPTIONS; `TRACE; `CONNECT; `Other "h" ]
    |> List.map (fun meth ->
        match Request.make ~meth "p" |> Request.content_length with
        | Some _ -> false
        | None -> true)
    |> List.for_all Fun.id
    |> aeb "content_length t = None" true
  in
  ( "content_length",
    [
      ("Some content_length", `Quick, some_x);
      ("None : Invalid content_length integer", `Quick, none);
      ("None : Method", `Quick, method_);
    ] )

let is_keep_alive_tests =
  let case name ?(version = `HTTP_1_1) connection expected =
    ( name,
      `Quick,
      fun () ->
        let headers =
          Header.of_list (List.map (fun v -> ("Connection", v)) connection)
        in
        let request = Request.make ~version ~headers "/" in
        aeb name expected (Request.is_keep_alive request) )
  in
  ( "is_keep_alive",
    [
      case "1.1" [] true;
      case "1.0" ~version:`HTTP_1_0 [] false;
      case "close" [ "close" ] false;
      case "Close" [ "Close" ] false;
      case "close in a list" [ "TE, close" ] false;
      case "close, then keep-alive" [ "close"; "keep-alive" ] false;
      case "keep-alive, then close" [ "keep-alive, close" ] false;
      case "1.0, Keep-Alive" ~version:`HTTP_1_0 [ "Keep-Alive" ] true;
      case "1.0, keep-alive in a list" ~version:`HTTP_1_0
        [ "TE"; "x , keep-alive" ] true;
      case "other option" [ "TE" ] true;
      case "1.0, other option" ~version:`HTTP_1_0 [ "TE" ] false;
    ] )

let () =
  Alcotest.run "test_request"
    [ requires_content_length_tests; content_length_tests; is_keep_alive_tests ]
