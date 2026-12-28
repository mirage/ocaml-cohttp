open Cohttp_lwt_jsoo
module Js = Js_of_ocaml.Js

let _Promise = Js.Unsafe.global##._Promise
let ( let* ) = Lwt.( >>= )
let ( let+ ) = Lwt.( >|= )

let promise_of_lwt lwt =
  new%js _Promise
    (Js.wrap_callback (fun resolve reject ->
         try%lwt
           let+ res = lwt () in
           Js.Unsafe.fun_call resolve [| Js.Unsafe.inject res |]
         with e ->
           let msg = Printexc.to_string e in
           Lwt.return
             (Js.Unsafe.fun_call reject
                [| Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)) |])))

let () =
  Js.export_all
    object%js
      method request sync uri =
        let f () =
          let uri = Uri.of_string (Js.to_string uri) in
          let* response, body =
            if Js.to_bool sync then Client_sync.get uri else Client.get uri
          in
          let+ body = Cohttp_lwt.Body.to_string body in
          let status =
            Http.Response.status response |> Cohttp.Code.code_of_status
          in
          Js.array
            [|
              Js.Unsafe.inject status;
              Js.Unsafe.inject @@ Js.string body;
              Js.Unsafe.inject
              @@ Js.string
              @@ Http.Header.to_string (Http.Response.headers response);
            |]
        in
        promise_of_lwt f

      method chunkSizeRejected chunk_size =
        let module P = struct
          let chunked_response = true
          let chunk_size = chunk_size
          let convert_body_string = Js.to_bytestring
          let with_credentials = false
        end in
        match
          let module _ = Cohttp_lwt_jsoo.Make_client_async (P) in
          ()
        with
        | () -> Js._false
        | exception Invalid_argument _ -> Js._true
    end
