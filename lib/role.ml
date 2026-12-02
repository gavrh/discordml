module type Role = sig
  module Tags : sig
    type t = {
      bot_id : string option;
      integration_id : string option;
      premium_subscriber : bool;
      subscription_listing_id : string option;
      available_for_purchase : bool;
      guild_connections : bool;
    }

    val bot_id : t -> string option
    val integration_id : t -> string option
    val premium_subscriber : t -> bool
    val subscription_listing_id : t -> string option
    val available_for_purchase : t -> bool
    val guild_connections : t -> bool
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  type t

  val id : t -> string
  val name : t -> string
  val color : t -> int
  val hoist : t -> bool
  val position : t -> int
  val permissions : t -> Permission.t
  val managed : t -> bool
  val mentionable : t -> bool
  val icon : t -> string option
  val unicode_emoji : t -> string option
  val flags : t -> int
  val tags : t -> Tags.t option
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val list : Rest.t -> guild_id:string -> t list

  val create :
    Rest.t ->
    guild_id:string ->
    ?name:string ->
    ?permissions:Permission.t ->
    ?color:int ->
    ?hoist:bool ->
    ?icon:string option ->
    ?unicode_emoji:string option ->
    ?mentionable:bool ->
    ?reason:string ->
    unit ->
    t

  val edit :
    Rest.t ->
    guild_id:string ->
    role_id:string ->
    ?name:string ->
    ?permissions:Permission.t ->
    ?color:int ->
    ?hoist:bool ->
    ?icon:string option ->
    ?unicode_emoji:string option ->
    ?mentionable:bool ->
    ?reason:string ->
    unit ->
    t

  val delete :
    Rest.t ->
    guild_id:string ->
    role_id:string ->
    ?reason:string ->
    unit ->
    unit

  val update_positions :
    Rest.t ->
    guild_id:string ->
    (string * int) list ->
    ?reason:string ->
    unit ->
    t list

  val create_payload :
    ?name:string ->
    ?permissions:Permission.t ->
    ?color:int ->
    ?hoist:bool ->
    ?icon:string option ->
    ?unicode_emoji:string option ->
    ?mentionable:bool ->
    unit ->
    Yojson.Safe.t

  val edit_payload :
    ?name:string ->
    ?permissions:Permission.t ->
    ?color:int ->
    ?hoist:bool ->
    ?icon:string option ->
    ?unicode_emoji:string option ->
    ?mentionable:bool ->
    unit ->
    Yojson.Safe.t

  val positions_payload : (string * int) list -> Yojson.Safe.t
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
end

include (
  struct
    module Tags = struct
      type t = {
        bot_id : string option;
        integration_id : string option;
        premium_subscriber : bool;
        subscription_listing_id : string option;
        available_for_purchase : bool;
        guild_connections : bool;
      }
      [@@deriving show, eq]

      let bot_id (t : t) : string option = t.bot_id
      let integration_id (t : t) : string option = t.integration_id
      let premium_subscriber (t : t) : bool = t.premium_subscriber

      let subscription_listing_id (t : t) : string option =
        t.subscription_listing_id

      let available_for_purchase (t : t) : bool = t.available_for_purchase
      let guild_connections (t : t) : bool = t.guild_connections

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              bot_id = json |> member "bot_id" |> to_string_option;
              integration_id =
                json |> member "integration_id" |> to_string_option;
              premium_subscriber =
                (match json |> member "premium_subscriber" with
                | `Bool value -> value
                | _ -> false);
              subscription_listing_id =
                json |> member "subscription_listing_id" |> to_string_option;
              available_for_purchase =
                (match json |> member "available_for_purchase" with
                | `Bool value -> value
                | _ -> false);
              guild_connections =
                (match json |> member "guild_connections" with
                | `Bool value -> value
                | _ -> false);
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    type t = {
      id : string;
      name : string;
      color : int;
      hoist : bool;
      position : int;
      permissions : Permission.t;
      managed : bool;
      mentionable : bool;
      icon : string option;
      unicode_emoji : string option;
      flags : int;
      tags : Tags.t option;
    }
    [@@deriving show, eq]

    let id (r : t) : string = r.id
    let name (r : t) : string = r.name
    let color (r : t) : int = r.color
    let hoist (r : t) : bool = r.hoist
    let position (r : t) : int = r.position
    let permissions (r : t) : Permission.t = r.permissions
    let managed (r : t) : bool = r.managed
    let mentionable (r : t) : bool = r.mentionable
    let icon (r : t) : string option = r.icon
    let unicode_emoji (r : t) : string option = r.unicode_emoji
    let flags (r : t) : int = r.flags
    let tags (r : t) : Tags.t option = r.tags

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            id = json |> member "id" |> to_string;
            name = json |> member "name" |> to_string;
            color =
              json |> member "color" |> to_int_option |> Option.value ~default:0;
            hoist =
              json |> member "hoist" |> to_bool_option
              |> Option.value ~default:false;
            position =
              json |> member "position" |> to_int_option
              |> Option.value ~default:0;
            permissions = Permission.of_yojson (json |> member "permissions");
            managed =
              json |> member "managed" |> to_bool_option
              |> Option.value ~default:false;
            mentionable =
              json |> member "mentionable" |> to_bool_option
              |> Option.value ~default:false;
            icon = json |> member "icon" |> to_string_option;
            unicode_emoji = json |> member "unicode_emoji" |> to_string_option;
            flags =
              json |> member "flags" |> to_int_option |> Option.value ~default:0;
            tags =
              (match json |> member "tags" with
              | `Null -> None
              | value -> (
                  match Tags.of_yojson value with
                  | Ok tags -> Some tags
                  | Error msg -> raise (Failure msg)));
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok role -> role
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok role -> role
          | Error msg -> failwith (path ^ ": " ^ msg))

    let optional (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (name, f value) ]

    let nullable_string (name : string) (value : string option option) :
        (string * Yojson.Safe.t) list =
      match value with
      | None -> []
      | Some None -> [ (name, `Null) ]
      | Some (Some value) -> [ (name, `String value) ]

    let reason_headers (reason : string option) : (string * string) list =
      match reason with
      | None -> []
      | Some reason ->
          [ ("X-Audit-Log-Reason", Uri.pct_encode ~component:`Generic reason) ]

    let create_payload ?name ?permissions ?color ?hoist ?icon ?unicode_emoji
        ?mentionable () : Yojson.Safe.t =
      `Assoc
        (optional "name" name (fun value -> `String value)
        @ optional "permissions" permissions (fun value ->
            `String (Permission.to_string value))
        @ optional "color" color (fun value -> `Int value)
        @ optional "hoist" hoist (fun value -> `Bool value)
        @ nullable_string "icon" icon
        @ nullable_string "unicode_emoji" unicode_emoji
        @ optional "mentionable" mentionable (fun value -> `Bool value))

    let edit_payload = create_payload

    let positions_payload (positions : (string * int) list) : Yojson.Safe.t =
      `List
        (List.map
           (fun (id, position) ->
             `Assoc [ ("id", `String id); ("position", `Int position) ])
           positions)

    let list (rest : Rest.t) ~(guild_id : string) : t list =
      let path = "/guilds/" ^ guild_id ^ "/roles" in
      let code, resp = Rest.request rest Rest.Get path in
      decode_list path resp

    let create (rest : Rest.t) ~(guild_id : string) ?name ?permissions ?color
        ?hoist ?icon ?unicode_emoji ?mentionable ?reason () : t =
      let path = "/guilds/" ^ guild_id ^ "/roles" in
      let body =
        create_payload ?name ?permissions ?color ?hoist ?icon ?unicode_emoji
          ?mentionable ()
        |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Post path
      in
      decode path resp

    let edit (rest : Rest.t) ~(guild_id : string) ~(role_id : string) ?name
        ?permissions ?color ?hoist ?icon ?unicode_emoji ?mentionable ?reason ()
        : t =
      let path = "/guilds/" ^ guild_id ^ "/roles/" ^ role_id in
      let body =
        edit_payload ?name ?permissions ?color ?hoist ?icon ?unicode_emoji
          ?mentionable ()
        |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Patch path
      in
      decode path resp

    let delete (rest : Rest.t) ~(guild_id : string) ~(role_id : string) ?reason
        () : unit =
      let path = "/guilds/" ^ guild_id ^ "/roles/" ^ role_id in
      ignore
        (Rest.request rest ~headers:(reason_headers reason) Rest.Delete path)

    let update_positions (rest : Rest.t) ~(guild_id : string)
        (positions : (string * int) list) ?reason () : t list =
      let path = "/guilds/" ^ guild_id ^ "/roles" in
      let body = positions_payload positions |> Yojson.Safe.to_string in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Patch path
      in
      decode_list path resp
  end :
    Role)
