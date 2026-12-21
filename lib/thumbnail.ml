type outcome = Encoded of string | Skipped of string | Failed of string

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let find_in_path name =
  let executable path =
    try
      Unix.access path [ Unix.X_OK ];
      not (Sys.is_directory path)
    with _ -> false
  in
  if String.contains name '/' then
    if executable name then Some name else None
  else
    let path = Option.value (Sys.getenv_opt "PATH") ~default:"" in
    String.split_on_char ':' path
    |> List.find_map (fun dir ->
           let dir = if dir = "" then "." else dir in
           let candidate = Filename.concat dir name in
           if executable candidate then Some candidate else None)

let image_tool () =
  match find_in_path "magick" with
  | Some tool -> Some tool
  | None -> find_in_path "convert"

let run_process ~timeout prog args =
  let log_path = Filename.temp_file "discstore-thumb-log-" ".txt" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove log_path with _ -> ())
    (fun () ->
      let out_fd =
        Unix.openfile log_path [ Unix.O_RDWR; Unix.O_TRUNC ] 0o600
      in
      let null_fd = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
      let pid =
        try
          Unix.create_process prog
            (Array.of_list (prog :: args))
            null_fd out_fd out_fd
        with exn ->
          Unix.close out_fd;
          Unix.close null_fd;
          raise exn
      in
      Unix.close out_fd;
      Unix.close null_fd;
      let started = Unix.gettimeofday () in
      let rec wait () =
        match Unix.waitpid [ Unix.WNOHANG ] pid with
        | 0, _ ->
            if Unix.gettimeofday () -. started >= timeout then begin
              (try Unix.kill pid Sys.sigkill with _ -> ());
              (try ignore (Unix.waitpid [] pid) with _ -> ());
              `Timeout
            end
            else begin
              Unix.sleepf 0.02;
              wait ()
            end
        | _, Unix.WEXITED code -> `Exited code
        | _, Unix.WSIGNALED signal -> `Signaled signal
        | _, Unix.WSTOPPED _ -> wait ()
      in
      let status = wait () in
      let log =
        try read_file log_path with _ -> ""
      in
      (status, log))

let failure_status = function
  | `Exited 0 -> None
  | `Exited code -> Some ("exit status " ^ string_of_int code)
  | `Signaled signal -> Some ("signal " ^ string_of_int signal)
  | `Timeout -> Some "timed out"

let command_failed message log =
  let log = String.trim log in
  if log = "" then message
  else
    let log =
      if String.length log <= 200 then log
      else String.sub log 0 200 ^ "..."
    in
    message ^ ": " ^ log

let webp_magic data =
  String.length data >= 12
  && String.sub data 0 4 = "RIFF"
  && String.sub data 8 4 = "WEBP"

let sanitize_extension ext =
  let valid =
    String.length ext > 0
    && String.for_all
         (fun c ->
           (c >= 'a' && c <= 'z')
           || (c >= '0' && c <= '9'))
         ext
  in
  if valid then "." ^ ext else ".bin"

let with_temp suffix f =
  let path = Filename.temp_file "discstore-thumb-" suffix in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with _ -> ())
    (fun () -> f path)

let write_data path data =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc data)

let encode_image ~tool ~source ~output =
  let args =
    [
      "-limit";
      "memory";
      "256MiB";
      "-limit";
      "map";
      "512MiB";
      source;
      "-auto-orient";
      "-thumbnail";
      "320x320>";
      "-strip";
      "-quality";
      "80";
      output;
    ]
  in
  let status, log = run_process ~timeout:30.0 tool args in
  match failure_status status with
  | None -> Result.Ok ()
  | Some message -> Result.Error (command_failed ("image conversion " ^ message) log)

let encode_image_data ~tool ~name data =
  let suffix = sanitize_extension (Media.extension name) in
  try
    with_temp suffix (fun source ->
        with_temp ".webp" (fun output ->
            write_data source data;
            match encode_image ~tool ~source ~output with
            | Error message -> Failed message
            | Ok () ->
                let webp = read_file output in
                if webp_magic webp then Encoded webp
                else Failed "converter did not produce WebP"))
  with exn -> Failed (Printexc.to_string exn)

let extract_frame ~ffmpeg ~source ~output ~seek =
  let args =
    [
      "-y";
      "-v";
      "error";
      "-ss";
      seek;
      "-i";
      source;
      "-frames:v";
      "1";
      output;
    ]
  in
  let status, log = run_process ~timeout:30.0 ffmpeg args in
  match failure_status status with
  | None ->
      if
        Sys.file_exists output
        && (Unix.stat output).Unix.st_size > 0
      then Result.Ok ()
      else Result.Error ("ffmpeg produced no frame (" ^ String.trim log ^ ")")
  | Some message ->
      Result.Error (command_failed ("ffmpeg " ^ message) log)

let encode_video_data ~ffmpeg ~tool ~name data =
  let suffix = sanitize_extension (Media.extension name) in
  try
    with_temp suffix (fun source ->
        with_temp ".png" (fun frame ->
            with_temp ".webp" (fun output ->
                write_data source data;
                let frame_result =
                  match extract_frame ~ffmpeg ~source ~output:frame ~seek:"1" with
                  | Ok () -> Ok ()
                  | Error _ ->
                      extract_frame ~ffmpeg ~source ~output:frame ~seek:"0"
                in
                match frame_result with
                | Error message -> Failed message
                | Ok () -> (
                    match encode_image ~tool ~source:frame ~output with
                    | Error message -> Failed message
                    | Ok () ->
                        let webp = read_file output in
                        if webp_magic webp then Encoded webp
                        else Failed "converter did not produce WebP"))))
  with exn -> Failed (Printexc.to_string exn)

let precheck (config : Config.t) ~name ~size =
  if not config.thumbnails_enabled then Some "thumbnails disabled"
  else
    match Media.kind_of_name name with
    | Media.Image | Media.Video
      when size > config.thumbnail_max_source_bytes ->
        Some "source exceeds maximum size"
    | Media.Image | Media.Video when size <= 0 -> Some "empty source"
    | Media.Image | Media.Video -> None
    | Media.Audio | Media.Text | Media.Other -> Some "not an image or video"

let encode (config : Config.t) ~name data =
  let size = String.length data in
  match precheck config ~name ~size with
  | Some reason -> Skipped reason
  | None -> (
      match Media.kind_of_name name with
      | Media.Image -> (
          match image_tool () with
          | None -> Failed "ImageMagick (magick or convert) not found"
          | Some tool -> encode_image_data ~tool ~name data)
      | Media.Video -> (
          match (find_in_path "ffmpeg", image_tool ()) with
          | None, _ -> Failed "ffmpeg not found"
          | _, None -> Failed "ImageMagick (magick or convert) not found"
          | Some ffmpeg, Some tool ->
              encode_video_data ~ffmpeg ~tool ~name data)
      | Media.Audio | Media.Text | Media.Other ->
          Skipped "not an image or video")
