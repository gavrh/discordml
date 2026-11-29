module type Auto_moderation = sig
  type trigger_metadata = {
    keyword_filter : string list;
    regex_patterns : string list;
    presets : int list;
    allow_list : string list;
    mention_total_limit : int option;
    mention_raid_protection_enabled : bool;
  }

  type action_metadata = {
    channel_id : string option;
    duration_seconds : int option;
    custom_message : string option;
  }

  type action = { type_ : int; metadata : action_metadata option }

  type t = {
    id : string;
    guild_id : string;
    name : string;
    creator_id : string;
    event_type : int;
    trigger_type : int;
    trigger_metadata : trigger_metadata;
    actions : action list;
    enabled : bool;
    exempt_roles : string list;
    exempt_channels : string list;
  }

  val id : t -> string
  val guild_id : t -> string
  val name : t -> string
  val creator_id : t -> string
  val event_type : t -> int
  val trigger_type : t -> int
  val trigger_metadata : t -> trigger_metadata
  val actions : t -> action list
  val enabled : t -> bool
  val exempt_roles : t -> string list
  val exempt_channels : t -> string list
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val action_of_yojson : Yojson.Safe.t -> (action, string) result
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val list : Rest.t -> guild_id:string -> t list
  val fetch : Rest.t -> guild_id:string -> rule_id:string -> t

  val create :
    Rest.t ->
    guild_id:string ->
    name:string ->
    event_type:int ->
    trigger_type:int ->
    trigger_metadata:trigger_metadata ->
    actions:action list ->
    ?enabled:bool ->
    ?exempt_roles:string list ->
    ?exempt_channels:string list ->
    unit ->
    t

  val edit :
    Rest.t ->
    guild_id:string ->
    rule_id:string ->
    ?name:string ->
    ?event_type:int ->
    ?trigger_type:int ->
    ?trigger_metadata:trigger_metadata ->
    ?actions:action list ->
    ?enabled:bool ->
    ?exempt_roles:string list ->
    ?exempt_channels:string list ->
    unit ->
    t

  val delete : Rest.t -> guild_id:string -> rule_id:string -> unit
end

include (
  struct
    type trigger_metadata = {
      keyword_filter : string list;
      regex_patterns : string list;
      presets : int list;
      allow_list : string list;
      mention_total_limit : int option;
      mention_raid_protection_enabled : bool;
    }
    [@@deriving show, eq]

    type action_metadata = {
      channel_id : string option;
      duration_seconds : int option;
      custom_message : string option;
    }
    [@@deriving show, eq]

    type action = { type_ : int; metadata : action_metadata option }
    [@@deriving show, eq]

    type t = {
      id : string;
      guild_id : string;
      name : string;
      creator_id : string;
      event_type : int;
      trigger_type : int;
      trigger_metadata : trigger_metadata;
      actions : action list;
      enabled : bool;
      exempt_roles : string list;
      exempt_channels : string list;
    }
    [@@deriving show, eq]

    let id (r : t) : string = r.id
    let guild_id (r : t) : string = r.guild_id
    let name (r : t) : string = r.name
    let creator_id (r : t) : string = r.creator_id
    let event_type (r : t) : int = r.event_type
    let trigger_type (r : t) : int = r.trigger_type
    let trigger_metadata (r : t) : trigger_metadata = r.trigger_metadata
    let actions (r : t) : action list = r.actions
    let enabled (r : t) : bool = r.enabled
    let exempt_roles (r : t) : string list = r.exempt_roles
    let exempt_channels (r : t) : string list = r.exempt_channels

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List l ->
          List.filter_map (function `String s -> Some s | _ -> None) l
      | _ -> []

    let int_list (json : Yojson.Safe.t) : int list =
      match json with
      | `List l -> List.filter_map (function `Int n -> Some n | _ -> None) l
      | _ -> []

    let action_of_yojson (json : Yojson.Safe.t) : (action, string) result =
      let open Yojson.Safe.Util in
      try
        let metadata =
          match json |> member "metadata" with
          | `Null -> None
          | m ->
              Some
                {
                  channel_id = m |> member "channel_id" |> to_string_option;
                  duration_seconds =
                    m |> member "duration_seconds" |> to_int_option;
                  custom_message =
                    m |> member "custom_message" |> to_string_option;
                }
        in
        Ok
          {
            type_ =
              json |> member "type" |> to_int_option |> Option.value ~default:0;
            metadata;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let tm = json |> member "trigger_metadata" in
        let trigger_metadata =
          {
            keyword_filter = string_list (tm |> member "keyword_filter");
            regex_patterns = string_list (tm |> member "regex_patterns");
            presets = int_list (tm |> member "presets");
            allow_list = string_list (tm |> member "allow_list");
            mention_total_limit =
              tm |> member "mention_total_limit" |> to_int_option;
            mention_raid_protection_enabled =
              tm
              |> member "mention_raid_protection_enabled"
              |> to_bool_option
              |> Option.value ~default:false;
          }
        in
        let actions =
          match json |> member "actions" with
          | `List l ->
              List.map
                (fun a ->
                  match action_of_yojson a with
                  | Ok action -> action
                  | Error msg -> raise (Failure msg))
                l
          | _ -> []
        in
        Ok
          {
            id = json |> member "id" |> to_string;
            guild_id = json |> member "guild_id" |> to_string;
            name = json |> member "name" |> to_string;
            creator_id = json |> member "creator_id" |> to_string;
            event_type =
              json |> member "event_type" |> to_int_option
              |> Option.value ~default:0;
            trigger_type =
              json |> member "trigger_type" |> to_int_option
              |> Option.value ~default:0;
            trigger_metadata;
            actions;
            enabled =
              json |> member "enabled" |> to_bool_option
              |> Option.value ~default:false;
            exempt_roles = string_list (json |> member "exempt_roles");
            exempt_channels = string_list (json |> member "exempt_channels");
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok rule -> rule
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok rule -> rule
          | Error msg -> failwith (path ^ ": " ^ msg))

    let opt (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) =
      Option.map (fun v -> (name, f v)) value

    let strings (values : string list) : Yojson.Safe.t =
      `List (List.map (fun value -> `String value) values)

    let ints (values : int list) : Yojson.Safe.t =
      `List (List.map (fun value -> `Int value) values)

    let trigger_metadata_json (metadata : trigger_metadata) : Yojson.Safe.t =
      `Assoc
        (List.filter_map
           (fun x -> x)
           [
             Some ("keyword_filter", strings metadata.keyword_filter);
             Some ("regex_patterns", strings metadata.regex_patterns);
             Some ("presets", ints metadata.presets);
             Some ("allow_list", strings metadata.allow_list);
             opt "mention_total_limit" metadata.mention_total_limit (fun v ->
                 `Int v);
             Some
               ( "mention_raid_protection_enabled",
                 `Bool metadata.mention_raid_protection_enabled );
           ])

    let action_json (action : action) : Yojson.Safe.t =
      let metadata =
        match action.metadata with
        | Some metadata ->
            [
              ( "metadata",
                `Assoc
                  (List.filter_map
                     (fun x -> x)
                     [
                       opt "channel_id" metadata.channel_id (fun v -> `String v);
                       opt "duration_seconds" metadata.duration_seconds
                         (fun v -> `Int v);
                       opt "custom_message" metadata.custom_message (fun v ->
                           `String v);
                     ]) );
            ]
        | None -> []
      in
      `Assoc (("type", `Int action.type_) :: metadata)

    let list (rest : Rest.t) ~(guild_id : string) : t list =
      let path = "/guilds/" ^ guild_id ^ "/auto-moderation/rules" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp

    let fetch (rest : Rest.t) ~(guild_id : string) ~(rule_id : string) : t =
      let path = "/guilds/" ^ guild_id ^ "/auto-moderation/rules/" ^ rule_id in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let rule_fields ~(name : string option) ~(event_type : int option)
        ~(trigger_type : int option)
        ~(trigger_metadata : trigger_metadata option)
        ~(actions : action list option) ~(enabled : bool option)
        ~(exempt_roles : string list option)
        ~(exempt_channels : string list option) : (string * Yojson.Safe.t) list
        =
      List.filter_map
        (fun x -> x)
        [
          opt "name" name (fun v -> `String v);
          opt "event_type" event_type (fun v -> `Int v);
          opt "trigger_type" trigger_type (fun v -> `Int v);
          opt "trigger_metadata" trigger_metadata trigger_metadata_json;
          opt "actions" actions (fun values ->
              `List (List.map action_json values));
          opt "enabled" enabled (fun v -> `Bool v);
          opt "exempt_roles" exempt_roles (fun v -> strings v);
          opt "exempt_channels" exempt_channels (fun v -> strings v);
        ]

    let create (rest : Rest.t) ~(guild_id : string) ~(name : string)
        ~(event_type : int) ~(trigger_type : int)
        ~(trigger_metadata : trigger_metadata) ~(actions : action list) ?enabled
        ?exempt_roles ?exempt_channels () : t =
      let path = "/guilds/" ^ guild_id ^ "/auto-moderation/rules" in
      let body =
        `Assoc
          (rule_fields ~name:(Some name) ~event_type:(Some event_type)
             ~trigger_type:(Some trigger_type)
             ~trigger_metadata:(Some trigger_metadata) ~actions:(Some actions)
             ~enabled ~exempt_roles ~exempt_channels)
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let edit (rest : Rest.t) ~(guild_id : string) ~(rule_id : string) ?name
        ?event_type ?trigger_type ?trigger_metadata ?actions ?enabled
        ?exempt_roles ?exempt_channels () : t =
      let path = "/guilds/" ^ guild_id ^ "/auto-moderation/rules/" ^ rule_id in
      let body =
        `Assoc
          (rule_fields ~name ~event_type ~trigger_type ~trigger_metadata
             ~actions ~enabled ~exempt_roles ~exempt_channels)
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp

    let delete (rest : Rest.t) ~(guild_id : string) ~(rule_id : string) : unit =
      let path = "/guilds/" ^ guild_id ^ "/auto-moderation/rules/" ^ rule_id in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)
  end :
    Auto_moderation)
