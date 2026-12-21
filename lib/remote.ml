type location = {
  channel_id : string;
  message_id : string;
  attachment_id : string;
  filename : string;
}

type attachment = {
  attachment_id : string;
  filename : string;
  size : int option;
}

type message = {
  message_id : string;
  channel_id : string;
  timestamp : float option;
  attachments : attachment list;
}

type ops = {
  list_messages :
    channel_id:string ->
    before:string option ->
    after:string option ->
    limit:int ->
    (message list, string) result;
  describe_location : string -> location option;
  encode_location : location -> string;
  check_location : location -> (unit, string) result;
  delete_locations : location list -> (int, string) result;
}
