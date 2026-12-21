type kind = Image | Video | Audio | Text | Other

let extension name =
  match String.rindex_opt name '.' with
  | None -> ""
  | Some i ->
      let ext = String.sub name (i + 1) (String.length name - i - 1) in
      String.lowercase_ascii ext

let kind_of_extension = function
  | "png" | "jpg" | "jpeg" | "gif" | "webp" | "svg" | "bmp" | "ico" | "avif" ->
      Image
  | "mp4" | "m4v" | "webm" | "ogv" | "mov" -> Video
  | "mp3" | "wav" | "ogg" | "oga" | "flac" | "m4a" | "aac" -> Audio
  | "txt" | "md" | "csv" | "json" | "xml" | "log" | "ini" | "cfg" | "yml"
  | "yaml" | "html" | "htm" | "css" | "js" | "ml" | "mli" | "sh" | "diff"
  | "patch" ->
      Text
  | _ -> Other

let kind_of_name name = kind_of_extension (extension name)

let kind_label name =
  let ext = extension name in
  let kind =
    match kind_of_name name with
    | Image -> "image"
    | Video -> "video"
    | Audio -> "audio"
    | Text -> "text"
    | Other -> "file"
  in
  if ext = "" then kind else kind ^ " (." ^ ext ^ ")"

let content_type_of_name name =
  match extension name with
  | "png" -> "image/png"
  | "jpg" | "jpeg" -> "image/jpeg"
  | "gif" -> "image/gif"
  | "webp" -> "image/webp"
  | "svg" -> "image/svg+xml"
  | "bmp" -> "image/bmp"
  | "ico" -> "image/x-icon"
  | "avif" -> "image/avif"
  | "mp4" | "m4v" -> "video/mp4"
  | "webm" -> "video/webm"
  | "ogv" -> "video/ogg"
  | "mov" -> "video/quicktime"
  | "mp3" -> "audio/mpeg"
  | "wav" -> "audio/wav"
  | "ogg" | "oga" -> "audio/ogg"
  | "flac" -> "audio/flac"
  | "m4a" -> "audio/mp4"
  | "aac" -> "audio/aac"
  | "txt" | "md" | "csv" | "json" | "xml" | "log" | "ini" | "cfg" | "yml"
  | "yaml" | "html" | "htm" | "css" | "js" | "ml" | "mli" | "sh" | "diff"
  | "patch" ->
      "text/plain; charset=utf-8"
  | _ -> "application/octet-stream"
