type t = { root : string }

let rec mkdir_p path =
  if path = "" || path = "." || path = "/" then ()
  else if Sys.file_exists path then ()
  else begin
    mkdir_p (Filename.dirname path);
    try Sys.mkdir path 0o700 with Sys_error _ -> ()
  end

let shard_of name =
  if String.length name >= 2 then String.sub name 0 2 else "__"

let path_of t location =
  Filename.concat (Filename.concat t.root (shard_of location)) location

let create root =
  mkdir_p root;
  { root }

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let write_file_atomic path data =
  let dir = Filename.dirname path in
  mkdir_p dir;
  let tmp =
    Filename.concat dir
      (Printf.sprintf ".tmp-%s-%d" (Crypto.random_hex 8) (Random.int 1_000_000))
  in
  let cleanup () = try Sys.remove tmp with Sys_error _ -> () in
  try
    let oc = open_out_bin tmp in
    (try
       output_string oc data;
       flush oc;
       close_out oc
     with exn ->
       close_out_noerr oc;
       raise exn);
    Sys.rename tmp path
  with exn ->
    cleanup ();
    raise exn

let put t ~name ~data =
  if name = "" || String.contains name '/' then Error "invalid blob name"
  else
    try
      let path = path_of t name in
      write_file_atomic path data;
      Ok name
    with exn -> Error (Printexc.to_string exn)

let get t ~location =
  if location = "" || String.contains location '/' then
    Error "invalid blob location"
  else
    let path = path_of t location in
    if not (Sys.file_exists path) then Error ("blob not found: " ^ location)
    else try Ok (read_file path) with exn -> Error (Printexc.to_string exn)

let delete t ~location =
  let path = path_of t location in
  if Sys.file_exists path then
    try
      Sys.remove path;
      Ok ()
    with exn -> Error (Printexc.to_string exn)
  else Ok ()

let exists t ~location =
  let path = path_of t location in
  Sys.file_exists path && not (Sys.is_directory path)

let list t =
  if not (Sys.file_exists t.root) then []
  else
    let entries = Sys.readdir t.root in
    let acc = ref [] in
    Array.iter
      (fun shard ->
        let dir = Filename.concat t.root shard in
        if Sys.is_directory dir then
          Sys.readdir dir
          |> Array.iter (fun name ->
              if name.[0] <> '.' then
                let path = Filename.concat dir name in
                if Sys.file_exists path && not (Sys.is_directory path) then
                  acc := (name, name) :: !acc))
      entries;
    List.sort compare !acc
