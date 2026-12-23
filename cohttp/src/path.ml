let remove_dot_segments path =
  let rec go acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with [] -> go [] rest | _ :: tl -> go tl rest)
    | seg :: rest -> go (seg :: acc) rest
  in
  path |> String.split_on_char '/' |> go [] |> String.concat "/"

let normalise uri =
  let path = Uri.pct_decode (Uri.path uri) in
  (* Interpret separators before resolving dot segments. A backslash is a
     valid filename character on Unix. *)
  let path =
    if Sys.win32 then String.map (function '\\' -> '/' | c -> c) path
    else path
  in
  remove_dot_segments path

let resolve_local_file ~docroot ~uri = Filename.concat docroot (normalise uri)
