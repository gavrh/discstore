type reply = {
  status : Http.Status.t;
  headers : (string * string) list;
  body : string;
  stream : Eio.Flow.source_ty Eio.Resource.t option;
}
