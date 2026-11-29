module type Stage_instance = sig
  type t = {
    id : string;
    guild_id : string;
    channel_id : string;
    topic : string;
    privacy_level : int;
    discoverable_disabled : bool;
    guild_scheduled_event_id : string option;
  }

  val id : t -> string
  val guild_id : t -> string
  val channel_id : t -> string
  val topic : t -> string
  val privacy_level : t -> int
  val discoverable_disabled : t -> bool
  val guild_scheduled_event_id : t -> string option
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result

  val create :
    Rest.t ->
    channel_id:string ->
    topic:string ->
    ?privacy_level:int ->
    ?send_start_notification:bool ->
    ?guild_scheduled_event_id:string ->
    unit ->
    t

  val fetch : Rest.t -> channel_id:string -> t

  val edit :
    Rest.t ->
    channel_id:string ->
    ?topic:string ->
    ?privacy_level:int ->
    unit ->
    t

  val delete : Rest.t -> channel_id:string -> unit
end

include (
  struct
    type t = {
      id : string;
      guild_id : string;
      channel_id : string;
      topic : string;
      privacy_level : int;
      discoverable_disabled : bool;
      guild_scheduled_event_id : string option;
    }
    [@@deriving show, eq]

    let id (s : t) : string = s.id
    let guild_id (s : t) : string = s.guild_id
    let channel_id (s : t) : string = s.channel_id
    let topic (s : t) : string = s.topic
    let privacy_level (s : t) : int = s.privacy_level
    let discoverable_disabled (s : t) : bool = s.discoverable_disabled

    let guild_scheduled_event_id (s : t) : string option =
      s.guild_scheduled_event_id

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            id = json |> member "id" |> to_string;
            guild_id = json |> member "guild_id" |> to_string;
            channel_id = json |> member "channel_id" |> to_string;
            topic = json |> member "topic" |> to_string;
            privacy_level =
              json |> member "privacy_level" |> to_int_option
              |> Option.value ~default:0;
            discoverable_disabled =
              json
              |> member "discoverable_disabled"
              |> to_bool_option
              |> Option.value ~default:false;
            guild_scheduled_event_id =
              json |> member "guild_scheduled_event_id" |> to_string_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok instance -> instance
      | Error msg -> failwith (path ^ ": " ^ msg)

    let opt (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) =
      Option.map (fun v -> (name, f v)) value

    let create (rest : Rest.t) ~(channel_id : string) ~(topic : string)
        ?privacy_level ?send_start_notification ?guild_scheduled_event_id () : t
        =
      let path = "/stage-instances" in
      let body =
        `Assoc
          (("channel_id", `String channel_id)
          :: ("topic", `String topic)
          :: List.filter_map
               (fun x -> x)
               [
                 opt "privacy_level" privacy_level (fun v -> `Int v);
                 opt "send_start_notification" send_start_notification (fun v ->
                     `Bool v);
                 opt "guild_scheduled_event_id" guild_scheduled_event_id
                   (fun v -> `String v);
               ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let fetch (rest : Rest.t) ~(channel_id : string) : t =
      let path = "/stage-instances/" ^ channel_id in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let edit (rest : Rest.t) ~(channel_id : string) ?topic ?privacy_level () : t
        =
      let path = "/stage-instances/" ^ channel_id in
      let body =
        `Assoc
          (List.filter_map
             (fun x -> x)
             [
               opt "topic" topic (fun v -> `String v);
               opt "privacy_level" privacy_level (fun v -> `Int v);
             ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp

    let delete (rest : Rest.t) ~(channel_id : string) : unit =
      let path = "/stage-instances/" ^ channel_id in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)
  end :
    Stage_instance)
