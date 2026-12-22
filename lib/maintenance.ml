type task = Scrub | Gc | Thumbs

let all_tasks = [ Scrub; Gc; Thumbs ]
let task_name = function Scrub -> "scrub" | Gc -> "gc" | Thumbs -> "thumbs"

let task_of_string = function
  | "scrub" -> Some Scrub
  | "gc" -> Some Gc
  | "thumbs" -> Some Thumbs
  | _ -> None

type outcome = Ok_run | Failed_run of string | Skipped_run of string
type result = { task : task; outcome : outcome; duration : float }

let outcome_label = function
  | Ok_run -> "ok"
  | Failed_run _ -> "failed"
  | Skipped_run _ -> "skipped"

(* Last-run times persist next to the catalog so the CLI and the server agree
   on what is due. *)
let state_path (config : Config.t) =
  Filename.concat config.data_dir "maintenance.json"

let lock_path (config : Config.t) =
  Filename.concat config.data_dir "maintenance.lock"

let load_state config =
  let path = state_path config in
  if not (Sys.file_exists path) then []
  else
    try
      match Yojson.Basic.from_file path with
      | `Assoc fields ->
          List.filter_map
            (fun (name, value) ->
              match (task_of_string name, value) with
              | Some task, `Float t -> Some (task, t)
              | Some task, `Int t -> Some (task, float_of_int t)
              | _ -> None)
            fields
      | _ -> []
    with _ -> []

let save_state config state =
  let path = state_path config in
  let tmp = path ^ ".tmp" in
  let json =
    `Assoc (List.map (fun (task, t) -> (task_name task, `Float t)) state)
  in
  try
    Yojson.Basic.to_file tmp json;
    Sys.rename tmp path
  with exn ->
    Log.warn "maintenance_state_save_failed"
      [ ("error", `String (Printexc.to_string exn)) ]

let interval (config : Config.t) = function
  | Scrub -> config.maintenance_scrub_interval
  | Gc -> config.maintenance_gc_interval
  | Thumbs ->
      if config.thumbnails_enabled then config.maintenance_thumbs_interval
      else 0.0

let enabled config task = interval config task > 0.0

let due config state ~now =
  List.filter
    (fun task ->
      enabled config task
      &&
      match List.assoc_opt task state with
      | None -> true
      | Some last -> now -. last >= interval config task)
    all_tasks

(* Seconds until the next enabled task is due, or None when all are off. *)
let next_due config state ~now =
  List.filter_map
    (fun task ->
      if not (enabled config task) then None
      else
        match List.assoc_opt task state with
        | None -> Some 0.0
        | Some last -> Some (max 0.0 (last +. interval config task -. now)))
    all_tasks
  |> List.fold_left
       (fun acc wait ->
         match acc with None -> Some wait | Some w -> Some (min w wait))
       None

let int_field name value = (name, `Int value)

let gauge ?labels name help value =
  Metrics.set ?labels ~help name (float_of_int value)

let run_scrub (config : Config.t) backend =
  let checksum = config.maintenance_scrub_checksum in
  let report = Backend.scrub ~checksum backend in
  let failures = List.length report.Store.failures in
  gauge "discstore_scrub_checked_chunks" "Chunks checked by the last scrub"
    report.checked_chunks;
  gauge "discstore_scrub_checked_locations"
    "Locations checked by the last scrub" report.checked_locations;
  gauge "discstore_scrub_failures" "Failures found by the last scrub" failures;
  Log.info "scrub"
    [
      int_field "checked_chunks" report.checked_chunks;
      int_field "checked_locations" report.checked_locations;
      int_field "failures" failures;
      ("checksum", `Bool checksum);
    ];
  let repair_ok =
    if failures = 0 || not config.maintenance_repair then true
    else
      let repair = Backend.repair ~checksum backend in
      let repaired = List.length repair.Store.repaired in
      let unrecoverable = List.length repair.unrecoverable in
      gauge "discstore_repair_repaired" "Locations repaired by the last repair"
        repaired;
      gauge "discstore_repair_unrecoverable"
        "Chunks the last repair could not recover" unrecoverable;
      Log.info "repair"
        [
          int_field "repaired" repaired; int_field "unrecoverable" unrecoverable;
        ];
      unrecoverable = 0
  in
  if failures = 0 then Ok_run
  else if config.maintenance_repair && repair_ok then Ok_run
  else Failed_run (Printf.sprintf "%d scrub failures" failures)

let run_gc backend =
  let report = Backend.gc backend in
  let removed kind value =
    gauge
      ~labels:[ ("kind", kind) ]
      "discstore_gc_removed" "Items removed by the last gc" value
  in
  removed "chunks" report.Store.chunks_removed;
  removed "locations" report.locations_removed;
  removed "intents" report.intents_removed;
  removed "blobs" report.blobs_removed;
  removed "packs" report.packs_removed;
  removed "messages" report.messages_removed;
  Log.info "gc"
    [
      int_field "chunks_removed" report.chunks_removed;
      int_field "locations_removed" report.locations_removed;
      int_field "intents_removed" report.intents_removed;
      int_field "blobs_removed" report.blobs_removed;
      int_field "packs_removed" report.packs_removed;
      int_field "messages_removed" report.messages_removed;
    ];
  Ok_run

let run_thumbs (config : Config.t) backend =
  let limit =
    if config.maintenance_thumbs_limit > 0 then
      Some config.maintenance_thumbs_limit
    else None
  in
  let report = Preview.run ?limit config backend in
  let count outcome value =
    gauge
      ~labels:[ ("outcome", outcome) ]
      "discstore_thumbs" "Thumbnail outcomes of the last thumbnail run" value
  in
  count "generated" report.Preview.generated;
  count "skipped" report.skipped;
  count "failed" report.failed;
  Log.info "thumbs"
    [
      int_field "generated" report.generated;
      int_field "skipped" report.skipped;
      int_field "failed" report.failed;
    ];
  if report.failed = 0 then Ok_run
  else Failed_run (Printf.sprintf "%d thumbnails failed" report.failed)

let run_task ?(is_fatal = fun _ -> false) config backend task =
  let started = Unix.gettimeofday () in
  let outcome =
    try
      match task with
      | Scrub -> run_scrub config backend
      | Gc -> run_gc backend
      | Thumbs ->
          if config.Config.thumbnails_enabled then run_thumbs config backend
          else Skipped_run "thumbnails disabled"
    with exn when not (is_fatal exn) -> Failed_run (Printexc.to_string exn)
  in
  let duration = Unix.gettimeofday () -. started in
  let name = task_name task in
  Metrics.incr
    ~labels:[ ("task", name); ("result", outcome_label outcome) ]
    ~help:"Maintenance task runs by result" "discstore_maintenance_runs_total";
  Metrics.set
    ~labels:[ ("task", name) ]
    ~help:"Unix time of the last maintenance run"
    "discstore_maintenance_last_run_timestamp_seconds" started;
  Metrics.set
    ~labels:[ ("task", name) ]
    ~help:"Duration of the last maintenance run"
    "discstore_maintenance_last_duration_seconds" duration;
  let fields =
    [
      ("task", `String name);
      ("result", `String (outcome_label outcome));
      ("duration_ms", `Float (Float.round (duration *. 1e4) /. 10.0));
    ]
  in
  (match outcome with
  | Ok_run | Skipped_run _ -> Log.info "maintenance_run" fields
  | Failed_run reason ->
      Log.error "maintenance_run" (fields @ [ ("error", `String reason) ]));
  { task; outcome; duration }

(* Cross-process guard so the CLI and the server never run maintenance at the
   same time. *)
let with_lock config f =
  let path = lock_path config in
  match Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT ] 0o600 with
  | exception Unix.Unix_error _ -> None
  | fd ->
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          match Unix.lockf fd Unix.F_TLOCK 0 with
          | exception Unix.Unix_error _ -> None
          | () ->
              Fun.protect
                ~finally:(fun () ->
                  try Unix.lockf fd Unix.F_ULOCK 0 with _ -> ())
                (fun () -> Some (f ())))

let running = ref false

(* Runs the given tasks (default: those due), skipping entirely when another
   run holds the lock. Returns None when skipped. *)
let run ?is_fatal ?tasks ?(now = Unix.gettimeofday ()) config backend =
  if !running then begin
    Metrics.incr
      ~labels:[ ("reason", "busy") ]
      ~help:"Maintenance runs skipped" "discstore_maintenance_skipped_total";
    Log.warn "maintenance_skipped" [ ("reason", `String "busy") ];
    None
  end
  else begin
    running := true;
    Fun.protect
      ~finally:(fun () -> running := false)
      (fun () ->
        let result =
          with_lock config (fun () ->
              let state = load_state config in
              let tasks =
                match tasks with
                | Some tasks -> tasks
                | None -> due config state ~now
              in
              let results =
                List.map (run_task ?is_fatal config backend) tasks
              in
              let state =
                List.fold_left
                  (fun state r ->
                    (r.task, now) :: List.remove_assoc r.task state)
                  state results
              in
              if results <> [] then save_state config state;
              results)
        in
        if result = None then begin
          Metrics.incr
            ~labels:[ ("reason", "locked") ]
            ~help:"Maintenance runs skipped"
            "discstore_maintenance_skipped_total";
          Log.warn "maintenance_skipped" [ ("reason", `String "locked") ]
        end;
        result)
  end
