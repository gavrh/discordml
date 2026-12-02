module type User = sig
  module Avatar_decoration_data : sig
    type t = { asset : string; sku_id : string option }

    val asset : t -> string
    val sku_id : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  type t

  module Guild : sig
    type t = {
      id : string;
      name : string;
      icon : string option;
      banner : string option;
      owner : bool;
      permissions : Permission.t;
      features : string list;
      approximate_member_count : int option;
      approximate_presence_count : int option;
    }

    val id : t -> string
    val name : t -> string
    val icon : t -> string option
    val banner : t -> string option
    val owner : t -> bool
    val permissions : t -> Permission.t
    val features : t -> string list
    val approximate_member_count : t -> int option
    val approximate_presence_count : t -> int option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Partial : sig
    type t = {
      id : string;
      username : string option;
      global_name : string option;
      discriminator : string option;
      avatar : string option;
      bot : bool option;
    }

    val id : t -> string
    val username : t -> string option
    val global_name : t -> string option
    val discriminator : t -> string option
    val avatar : t -> string option
    val bot : t -> bool option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Guild_member : sig
    type t = {
      nick : string option;
      avatar : string option;
      banner : string option;
      roles : string list;
      joined_at : string option;
      premium_since : string option;
      deaf : bool;
      mute : bool;
      pending : bool;
      communication_disabled_until : string option;
    }

    val nick : t -> string option
    val avatar : t -> string option
    val banner : t -> string option
    val roles : t -> string list
    val joined_at : t -> string option
    val premium_since : t -> string option
    val deaf : t -> bool
    val mute : t -> bool
    val pending : t -> bool
    val communication_disabled_until : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  val id : t -> string
  val username : t -> string
  val global_name : t -> string option
  val discriminator : t -> string option
  val avatar : t -> string option
  val bot : t -> bool
  val system : t -> bool
  val flags : t -> int
  val banner : t -> string option
  val accent_color : t -> int option
  val avatar_decoration : t -> string option
  val avatar_decoration_data : t -> Avatar_decoration_data.t option
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val fetch : Rest.t -> string -> t
  val fetch_self : Rest.t -> t

  val edit_self :
    Rest.t ->
    ?username:string ->
    ?avatar:string option ->
    ?banner:string option ->
    unit ->
    t

  val list_guilds :
    Rest.t ->
    ?before:string ->
    ?after:string ->
    ?limit:int ->
    ?shard:int ->
    ?with_counts:bool ->
    unit ->
    Guild.t list

  val fetch_guild_member : Rest.t -> guild_id:string -> Guild_member.t
  val leave_guild : Rest.t -> guild_id:string -> unit
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
end

include (
  struct
    module Avatar_decoration_data = struct
      type t = { asset : string; sku_id : string option } [@@deriving show, eq]

      let asset (d : t) : string = d.asset
      let sku_id (d : t) : string option = d.sku_id

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              asset = json |> member "asset" |> to_string;
              sku_id = json |> member "sku_id" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    type t = {
      id : string;
      username : string;
      global_name : string option;
      discriminator : string option;
      avatar : string option;
      bot : bool;
      system : bool;
      flags : int;
      banner : string option;
      accent_color : int option;
      avatar_decoration : string option;
      avatar_decoration_data : Avatar_decoration_data.t option;
    }
    [@@deriving show, eq]

    let id (u : t) : string = u.id
    let username (u : t) : string = u.username
    let global_name (u : t) : string option = u.global_name
    let discriminator (u : t) : string option = u.discriminator
    let avatar (u : t) : string option = u.avatar
    let bot (u : t) : bool = u.bot
    let system (u : t) : bool = u.system
    let flags (u : t) : int = u.flags
    let banner (u : t) : string option = u.banner
    let accent_color (u : t) : int option = u.accent_color
    let avatar_decoration (u : t) : string option = u.avatar_decoration

    let avatar_decoration_data (u : t) : Avatar_decoration_data.t option =
      u.avatar_decoration_data

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List values ->
          List.filter_map
            (function `String value -> Some value | _ -> None)
            values
      | _ -> []

    module Partial = struct
      type t = {
        id : string;
        username : string option;
        global_name : string option;
        discriminator : string option;
        avatar : string option;
        bot : bool option;
      }
      [@@deriving show, eq]

      let id (u : t) : string = u.id
      let username (u : t) : string option = u.username
      let global_name (u : t) : string option = u.global_name
      let discriminator (u : t) : string option = u.discriminator
      let avatar (u : t) : string option = u.avatar
      let bot (u : t) : bool option = u.bot

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              id = json |> member "id" |> to_string;
              username = json |> member "username" |> to_string_option;
              global_name = json |> member "global_name" |> to_string_option;
              discriminator = json |> member "discriminator" |> to_string_option;
              avatar = json |> member "avatar" |> to_string_option;
              bot = json |> member "bot" |> to_bool_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Guild = struct
      type t = {
        id : string;
        name : string;
        icon : string option;
        banner : string option;
        owner : bool;
        permissions : Permission.t;
        features : string list;
        approximate_member_count : int option;
        approximate_presence_count : int option;
      }
      [@@deriving show, eq]

      let id (g : t) : string = g.id
      let name (g : t) : string = g.name
      let icon (g : t) : string option = g.icon
      let banner (g : t) : string option = g.banner
      let owner (g : t) : bool = g.owner
      let permissions (g : t) : Permission.t = g.permissions
      let features (g : t) : string list = g.features

      let approximate_member_count (g : t) : int option =
        g.approximate_member_count

      let approximate_presence_count (g : t) : int option =
        g.approximate_presence_count

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              id = json |> member "id" |> to_string;
              name =
                json |> member "name" |> to_string_option
                |> Option.value ~default:"";
              icon = json |> member "icon" |> to_string_option;
              banner = json |> member "banner" |> to_string_option;
              owner =
                json |> member "owner" |> to_bool_option
                |> Option.value ~default:false;
              permissions = Permission.of_yojson (json |> member "permissions");
              features = string_list (json |> member "features");
              approximate_member_count =
                json |> member "approximate_member_count" |> to_int_option;
              approximate_presence_count =
                json |> member "approximate_presence_count" |> to_int_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Guild_member = struct
      type t = {
        nick : string option;
        avatar : string option;
        banner : string option;
        roles : string list;
        joined_at : string option;
        premium_since : string option;
        deaf : bool;
        mute : bool;
        pending : bool;
        communication_disabled_until : string option;
      }
      [@@deriving show, eq]

      let nick (m : t) : string option = m.nick
      let avatar (m : t) : string option = m.avatar
      let banner (m : t) : string option = m.banner
      let roles (m : t) : string list = m.roles
      let joined_at (m : t) : string option = m.joined_at
      let premium_since (m : t) : string option = m.premium_since
      let deaf (m : t) : bool = m.deaf
      let mute (m : t) : bool = m.mute
      let pending (m : t) : bool = m.pending

      let communication_disabled_until (m : t) : string option =
        m.communication_disabled_until

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              nick = json |> member "nick" |> to_string_option;
              avatar = json |> member "avatar" |> to_string_option;
              banner = json |> member "banner" |> to_string_option;
              roles = string_list (json |> member "roles");
              joined_at = json |> member "joined_at" |> to_string_option;
              premium_since = json |> member "premium_since" |> to_string_option;
              deaf =
                json |> member "deaf" |> to_bool_option
                |> Option.value ~default:false;
              mute =
                json |> member "mute" |> to_bool_option
                |> Option.value ~default:false;
              pending =
                json |> member "pending" |> to_bool_option
                |> Option.value ~default:false;
              communication_disabled_until =
                json
                |> member "communication_disabled_until"
                |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            id = json |> member "id" |> to_string;
            username =
              json |> member "username" |> to_string_option
              |> Option.value ~default:"";
            global_name = json |> member "global_name" |> to_string_option;
            discriminator = json |> member "discriminator" |> to_string_option;
            avatar = json |> member "avatar" |> to_string_option;
            bot =
              json |> member "bot" |> to_bool_option
              |> Option.value ~default:false;
            system =
              json |> member "system" |> to_bool_option
              |> Option.value ~default:false;
            flags =
              json |> member "flags" |> to_int_option |> Option.value ~default:0;
            banner = json |> member "banner" |> to_string_option;
            accent_color = json |> member "accent_color" |> to_int_option;
            avatar_decoration =
              (match json |> member "avatar_decoration" with
              | `String value -> Some value
              | _ -> (
                  match json |> member "avatar_decoration_data" with
                  | `Assoc _ as data ->
                      data |> member "asset" |> to_string_option
                  | _ -> None));
            avatar_decoration_data =
              (match json |> member "avatar_decoration_data" with
              | `Null -> None
              | value -> (
                  match Avatar_decoration_data.of_yojson value with
                  | Ok data -> Some data
                  | Error msg -> raise (Failure msg)));
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok u -> u
      | Error msg -> failwith (path ^ ": " ^ msg)

    let fetch (rest : Rest.t) (id : string) : t =
      let path = "/users/" ^ id in
      let code, resp = Rest.request rest Rest.Get path in
      decode path resp

    let fetch_self (rest : Rest.t) : t =
      let path = "/users/@me" in
      let code, resp = Rest.request rest Rest.Get path in
      decode path resp

    let optional_nullable_string (key : string) (value : string option option) :
        (string * Yojson.Safe.t) list =
      match value with
      | None -> []
      | Some None -> [ (key, `Null) ]
      | Some (Some value) -> [ (key, `String value) ]

    let edit_self (rest : Rest.t) ?username ?avatar ?banner () : t =
      let path = "/users/@me" in
      let body =
        `Assoc
          ((match username with
             | Some value -> [ ("username", `String value) ]
             | None -> [])
          @ optional_nullable_string "avatar" avatar
          @ optional_nullable_string "banner" banner)
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      decode path resp

    let list_guilds (rest : Rest.t) ?before ?after ?limit ?shard ?with_counts ()
        : Guild.t list =
      let params =
        (match before with Some v -> [ ("before", v) ] | None -> [])
        @ (match after with Some v -> [ ("after", v) ] | None -> [])
        @ (match limit with
          | Some v -> [ ("limit", string_of_int v) ]
          | None -> [])
        @ (match shard with
          | Some v -> [ ("shard", string_of_int v) ]
          | None -> [])
        @
        match with_counts with
        | Some v -> [ ("with_counts", P_query.bool v) ]
        | None -> []
      in
      let path = P_query.path "/users/@me/guilds" params in
      let code, resp = Rest.request rest Rest.Get path in
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match Guild.of_yojson json with
          | Ok guild -> guild
          | Error msg -> failwith (path ^ ": " ^ msg))

    let fetch_guild_member (rest : Rest.t) ~(guild_id : string) : Guild_member.t
        =
      let path = "/users/@me/guilds/" ^ guild_id ^ "/member" in
      let code, resp = Rest.request rest Rest.Get path in
      match Guild_member.of_yojson (Yojson.Safe.from_string resp) with
      | Ok member -> member
      | Error msg -> failwith (path ^ ": " ^ msg)

    let leave_guild (rest : Rest.t) ~(guild_id : string) : unit =
      let path = "/users/@me/guilds/" ^ guild_id in
      ignore (Rest.request rest Rest.Delete path)
  end :
    User)
