open Discstore

let failures = ref []
let tests_run = ref 0
let fail name msg = failures := (name ^ ": " ^ msg) :: !failures
let check name condition msg = if not condition then fail name msg

let check_equal name a b =
  if a <> b then fail name (Printf.sprintf "expected %S, got %S" b a)

let run name f =
  incr tests_run;
  try f () with exn -> fail name ("uncaught " ^ Printexc.to_string exn)

let rec mkdir_p path =
  if path = "" || path = "." || path = "/" then ()
  else if Sys.file_exists path then ()
  else begin
    mkdir_p (Filename.dirname path);
    try Sys.mkdir path 0o700 with Sys_error _ -> ()
  end

let rec remove_tree path =
  if Sys.file_exists path then
    if Sys.is_directory path then begin
      Sys.readdir path
      |> Array.iter (fun name -> remove_tree (Filename.concat path name));
      Sys.rmdir path
    end
    else Sys.remove path

let temp_root =
  if Sys.file_exists "/tmp/opencode" then "/tmp/opencode"
  else Filename.get_temp_dir_name ()

let make_temp_dir label =
  let dir =
    Filename.concat temp_root
      ("discstore-range-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key () =
  match Sys.getenv_opt "DISCSTORE_MASTER_KEY" with
  | Some key -> key
  | None -> failwith "DISCSTORE_MASTER_KEY must be set for tests"

let pseudo_random_state = ref 0x2545f4914f6cdd1dL

let pseudo_random_bytes len =
  let out = Bytes.create len in
  let x = ref !pseudo_random_state in
  for i = 0 to len - 1 do
    x := Int64.logxor !x (Int64.shift_left !x 13);
    x := Int64.logxor !x (Int64.shift_right_logical !x 7);
    x := Int64.logxor !x (Int64.shift_left !x 17);
    pseudo_random_state := !x;
    Bytes.set out i (Char.chr (Int64.to_int (Int64.logand !x 0xffL)))
  done;
  Bytes.unsafe_to_string out

let patterned_bytes len pattern =
  let plen = String.length pattern in
  String.init len (fun i -> pattern.[i mod plen])

module Counting = struct
  type t = {
    inner : Local_blob_store.t;
    mutable get_count : int;
    mutable gets : string list;
  }

  let create root =
    { inner = Local_blob_store.create root; get_count = 0; gets = [] }

  let put t ~name ~data = Local_blob_store.put t.inner ~name ~data

  let get t ~location =
    t.get_count <- t.get_count + 1;
    t.gets <- location :: t.gets;
    Local_blob_store.get t.inner ~location

  let delete t ~location = Local_blob_store.delete t.inner ~location
  let exists t ~location = Local_blob_store.exists t.inner ~location
  let list t = Local_blob_store.list t.inner
end

module Counting_store = Store.Make (Counting)

let reset_counts (backend : Counting.t) =
  backend.get_count <- 0;
  backend.gets <- []

let test_packed_range () =
  let dir = make_temp_dir "pack" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let base = Config.default ~data_dir:dir ~master_key:(master_key ()) () in
      let config =
        { base with pack_enabled = true; pack_max_object_bytes = 1024 * 1024 }
      in
      let store = Store.Local.create config in
      Fun.protect
        ~finally:(fun () -> Store.Local.close store)
        (fun () ->
          ignore (Store.Local.volume_add store ~id:"vol-range" ());
          let data = patterned_bytes 400 "packed-range-data-" in
          let obj = Store.Local.put store ~name:"packed.bin" data in
          let chunks =
            Catalog.object_chunks (Store.Local.catalog store) obj.id
          in
          check "packed range one chunk"
            (List.length chunks = 1)
            (string_of_int (List.length chunks));
          let chunk = List.hd chunks in
          let locs =
            Catalog.get_locations (Store.Local.catalog store) chunk.Catalog.id
          in
          check "packed range in pack"
            (match locs with
            | loc :: _ -> loc.Catalog.pack_id <> None
            | [] -> false)
            "expected packed location";
          let len = String.length data in
          let cases =
            [
              (0, 1);
              (0, len);
              (5, 10);
              (len - 15, 15);
              (10, 1);
              (0, 0);
              (len, 0);
            ]
          in
          List.iter
            (fun (offset, length) ->
              let got = Store.Local.read_range store obj.id ~offset ~length in
              check_equal
                (Printf.sprintf "packed range %d+%d" offset length)
                got
                (String.sub data offset length))
            cases;
          let out_of_bounds =
            try
              ignore
                (Store.Local.read_range store obj.id ~offset:1000 ~length:1);
              false
            with Store.Error _ -> true
          in
          check "packed range out of bounds raises" out_of_bounds
            "expected Store.Error"))

let test_cross_chunk () =
  let dir = make_temp_dir "cross" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let base = Config.default ~data_dir:dir ~master_key:(master_key ()) () in
      let config = { base with pack_enabled = false } in
      let backend = Counting.create config.blob_dir in
      let store = Counting_store.create_with config backend in
      Fun.protect
        ~finally:(fun () -> Counting_store.close store)
        (fun () ->
          ignore
            (Counting_store.volume_add store ~id:"vol-range"
               ~max_file_bytes:100_000 ());
          let data = pseudo_random_bytes 100_000 in
          let obj = Counting_store.put store ~name:"multi.bin" data in
          let _, chunks = Counting_store.stat store obj.id in
          check "cross chunk multiple chunks"
            (List.length chunks >= 2)
            (string_of_int (List.length chunks));
          let boundary = (List.hd chunks).Catalog.plaintext_size in
          check "cross chunk boundary sane"
            (boundary > 20 && boundary < 99_980)
            (string_of_int boundary);
          reset_counts backend;
          let second_offset = boundary + 5 in
          let got =
            Counting_store.read_range store obj.id ~offset:second_offset
              ~length:20
          in
          check_equal "range inside second chunk bytes" got
            (String.sub data second_offset 20);
          check "range inside second chunk reads one blob"
            (backend.get_count = 1)
            (Printf.sprintf "get_count=%d" backend.get_count);
          reset_counts backend;
          let first_offset = 3 in
          let got =
            Counting_store.read_range store obj.id ~offset:first_offset
              ~length:10
          in
          check_equal "range inside first chunk bytes" got
            (String.sub data first_offset 10);
          check "range inside first chunk reads one blob" (backend.get_count = 1)
            (Printf.sprintf "get_count=%d" backend.get_count);
          reset_counts backend;
          let cross_offset = boundary - 7 in
          let got =
            Counting_store.read_range store obj.id ~offset:cross_offset
              ~length:20
          in
          check_equal "cross chunk range bytes" got
            (String.sub data cross_offset 20);
          check "cross chunk range reads two blobs" (backend.get_count = 2)
            (Printf.sprintf "get_count=%d" backend.get_count)))

let () =
  run "packed range" test_packed_range;
  run "cross chunk range" test_cross_chunk;
  if !failures = [] then Printf.printf "all %d range tests passed\n" !tests_run
  else begin
    List.rev !failures |> List.iter (fun f -> Printf.eprintf "FAIL: %s\n" f);
    Printf.eprintf "%d/%d range tests failed\n" (List.length !failures)
      !tests_run;
    exit 1
  end
