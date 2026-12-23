let config ~hostname =
  (* SNI selects the certificate. Check its identity in addition to the
     chain verification performed by Async_ssl. *)
  let verify connection =
    Async_kernel.Deferred.return
      (Result.is_ok
         (Async_ssl.Ssl.Connection.check_peer_certificate_host connection
            hostname))
  in
  Conduit_async.V2.Ssl.Config.create ~hostname ~verify ()
