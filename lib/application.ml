module type Application = sig
  module Install_params : sig
    type t = { scopes : string list; permissions : Permission.t }

    val scopes : t -> string list
    val permissions : t -> Permission.t
    val make : scopes:string list -> permissions:Permission.t -> unit -> t
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
    val of_yojson : Yojson.Safe.t -> (t, string) result
    val to_yojson : t -> Yojson.Safe.t
  end

  type t = {
    id : string;
    name : string;
    icon : string option;
    description : string;
    bot_public : bool;
    bot_require_code_grant : bool;
    bot : User.t option;
    terms_of_service_url : string option;
    privacy_policy_url : string option;
    owner : User.t option;
    verify_key : string;
    team : Team.t option;
    guild_id : string option;
    primary_sku_id : string option;
    slug : string option;
    cover_image : string option;
    flags : int;
    approximate_guild_count : int option;
    approximate_user_install_count : int option;
    redirect_uris : string list;
    interactions_endpoint_url : string option;
    role_connections_verification_url : string option;
    event_webhooks_url : string option;
    event_webhooks_status : int;
    event_webhooks_types : string list;
    tags : string list;
    install_params : Install_params.t option;
    custom_install_url : string option;
  }

  val id : t -> string
  val name : t -> string
  val icon : t -> string option
  val description : t -> string
  val bot_public : t -> bool
  val bot_require_code_grant : t -> bool
  val bot : t -> User.t option
  val terms_of_service_url : t -> string option
  val privacy_policy_url : t -> string option
  val owner : t -> User.t option
  val verify_key : t -> string
  val team : t -> Team.t option
  val guild_id : t -> string option
  val primary_sku_id : t -> string option
  val slug : t -> string option
  val cover_image : t -> string option
  val flags : t -> int
  val approximate_guild_count : t -> int option
  val approximate_user_install_count : t -> int option
  val redirect_uris : t -> string list
  val interactions_endpoint_url : t -> string option
  val role_connections_verification_url : t -> string option
  val event_webhooks_url : t -> string option
  val event_webhooks_status : t -> int
  val event_webhooks_types : t -> string list
  val tags : t -> string list
  val install_params : t -> Install_params.t option
  val custom_install_url : t -> string option
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val fetch : Rest.t -> t

  val edit :
    Rest.t ->
    ?custom_install_url:string ->
    ?description:string ->
    ?role_connections_verification_url:string ->
    ?install_params:Install_params.t ->
    ?flags:int ->
    ?icon:string option ->
    ?cover_image:string option ->
    ?interactions_endpoint_url:string ->
    ?tags:string list ->
    ?event_webhooks_url:string ->
    ?event_webhooks_status:int ->
    ?event_webhooks_types:string list ->
    unit ->
    t
end

include (
  struct
    module Install_params = struct
      type t = { scopes : string list; permissions : Permission.t }
      [@@deriving show, eq]

      let scopes (p : t) : string list = p.scopes
      let permissions (p : t) : Permission.t = p.permissions

      let make ~(scopes : string list) ~(permissions : Permission.t) () : t =
        { scopes; permissions }

      let string_list (json : Yojson.Safe.t) : string list =
        match json with
        | `List values ->
            List.filter_map
              (function `String value -> Some value | _ -> None)
              values
        | _ -> []

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              scopes = string_list (json |> member "scopes");
              permissions = Permission.of_yojson (json |> member "permissions");
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg

      let to_yojson (p : t) : Yojson.Safe.t =
        `Assoc
          [
            ("scopes", `List (List.map (fun scope -> `String scope) p.scopes));
            ("permissions", `String (Permission.to_string p.permissions));
          ]
    end

    type t = {
      id : string;
      name : string;
      icon : string option;
      description : string;
      bot_public : bool;
      bot_require_code_grant : bool;
      bot : User.t option;
      terms_of_service_url : string option;
      privacy_policy_url : string option;
      owner : User.t option;
      verify_key : string;
      team : Team.t option;
      guild_id : string option;
      primary_sku_id : string option;
      slug : string option;
      cover_image : string option;
      flags : int;
      approximate_guild_count : int option;
      approximate_user_install_count : int option;
      redirect_uris : string list;
      interactions_endpoint_url : string option;
      role_connections_verification_url : string option;
      event_webhooks_url : string option;
      event_webhooks_status : int;
      event_webhooks_types : string list;
      tags : string list;
      install_params : Install_params.t option;
      custom_install_url : string option;
    }
    [@@deriving show, eq]

    let id (a : t) : string = a.id
    let name (a : t) : string = a.name
    let icon (a : t) : string option = a.icon
    let description (a : t) : string = a.description
    let bot_public (a : t) : bool = a.bot_public
    let bot_require_code_grant (a : t) : bool = a.bot_require_code_grant
    let bot (a : t) : User.t option = a.bot
    let terms_of_service_url (a : t) : string option = a.terms_of_service_url
    let privacy_policy_url (a : t) : string option = a.privacy_policy_url
    let owner (a : t) : User.t option = a.owner
    let verify_key (a : t) : string = a.verify_key
    let team (a : t) : Team.t option = a.team
    let guild_id (a : t) : string option = a.guild_id
    let primary_sku_id (a : t) : string option = a.primary_sku_id
    let slug (a : t) : string option = a.slug
    let cover_image (a : t) : string option = a.cover_image
    let flags (a : t) : int = a.flags
    let approximate_guild_count (a : t) : int option = a.approximate_guild_count

    let approximate_user_install_count (a : t) : int option =
      a.approximate_user_install_count

    let redirect_uris (a : t) : string list = a.redirect_uris

    let interactions_endpoint_url (a : t) : string option =
      a.interactions_endpoint_url

    let role_connections_verification_url (a : t) : string option =
      a.role_connections_verification_url

    let event_webhooks_url (a : t) : string option = a.event_webhooks_url
    let event_webhooks_status (a : t) : int = a.event_webhooks_status
    let event_webhooks_types (a : t) : string list = a.event_webhooks_types
    let tags (a : t) : string list = a.tags
    let install_params (a : t) : Install_params.t option = a.install_params
    let custom_install_url (a : t) : string option = a.custom_install_url

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List values ->
          List.filter_map
            (function `String value -> Some value | _ -> None)
            values
      | _ -> []

    let optional_user (json : Yojson.Safe.t) (key : string) :
        (User.t option, string) result =
      let open Yojson.Safe.Util in
      match json |> member key with
      | `Null -> Ok None
      | value -> (
          match User.of_yojson value with
          | Ok user -> Ok (Some user)
          | Error msg -> Error msg)

    let optional_team (json : Yojson.Safe.t) (key : string) :
        (Team.t option, string) result =
      let open Yojson.Safe.Util in
      match json |> member key with
      | `Null -> Ok None
      | value -> (
          match Team.of_yojson value with
          | Ok team -> Ok (Some team)
          | Error msg -> Error msg)

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      let ( let* ) = Result.bind in
      try
        let* bot = optional_user json "bot" in
        let* owner = optional_user json "owner" in
        let* team = optional_team json "team" in
        let install_params =
          match json |> member "install_params" with
          | `Null -> Ok None
          | value -> (
              match Install_params.of_yojson value with
              | Ok params -> Ok (Some params)
              | Error msg -> Error msg)
        in
        let* install_params = install_params in
        Ok
          {
            id = json |> member "id" |> to_string;
            name =
              json |> member "name" |> to_string_option
              |> Option.value ~default:"";
            icon = json |> member "icon" |> to_string_option;
            description =
              json |> member "description" |> to_string_option
              |> Option.value ~default:"";
            bot_public =
              json |> member "bot_public" |> to_bool_option
              |> Option.value ~default:false;
            bot_require_code_grant =
              json
              |> member "bot_require_code_grant"
              |> to_bool_option
              |> Option.value ~default:false;
            bot;
            terms_of_service_url =
              json |> member "terms_of_service_url" |> to_string_option;
            privacy_policy_url =
              json |> member "privacy_policy_url" |> to_string_option;
            owner;
            verify_key =
              json |> member "verify_key" |> to_string_option
              |> Option.value ~default:"";
            team;
            guild_id = json |> member "guild_id" |> to_string_option;
            primary_sku_id = json |> member "primary_sku_id" |> to_string_option;
            slug = json |> member "slug" |> to_string_option;
            cover_image = json |> member "cover_image" |> to_string_option;
            flags =
              json |> member "flags" |> to_int_option |> Option.value ~default:0;
            approximate_guild_count =
              json |> member "approximate_guild_count" |> to_int_option;
            approximate_user_install_count =
              json |> member "approximate_user_install_count" |> to_int_option;
            redirect_uris = string_list (json |> member "redirect_uris");
            interactions_endpoint_url =
              json |> member "interactions_endpoint_url" |> to_string_option;
            role_connections_verification_url =
              json
              |> member "role_connections_verification_url"
              |> to_string_option;
            event_webhooks_url =
              json |> member "event_webhooks_url" |> to_string_option;
            event_webhooks_status =
              json
              |> member "event_webhooks_status"
              |> to_int_option |> Option.value ~default:0;
            event_webhooks_types =
              string_list (json |> member "event_webhooks_types");
            tags = string_list (json |> member "tags");
            install_params;
            custom_install_url =
              json |> member "custom_install_url" |> to_string_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok application -> application
      | Error msg -> failwith (path ^ ": " ^ msg)

    let fetch (rest : Rest.t) : t =
      let path = "/applications/@me" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let optional_string (key : string) (value : string option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `String value) ]

    let optional_nullable_string (key : string) (value : string option option) :
        (string * Yojson.Safe.t) list =
      match value with
      | None -> []
      | Some None -> [ (key, `Null) ]
      | Some (Some value) -> [ (key, `String value) ]

    let optional_int (key : string) (value : int option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `Int value) ]

    let optional_string_list (key : string) (value : string list option) :
        (string * Yojson.Safe.t) list =
      match value with
      | None -> []
      | Some values ->
          [ (key, `List (List.map (fun value -> `String value) values)) ]

    let optional_install_params (value : Install_params.t option) :
        (string * Yojson.Safe.t) list =
      match value with
      | None -> []
      | Some params -> [ ("install_params", Install_params.to_yojson params) ]

    let edit (rest : Rest.t) ?custom_install_url ?description
        ?role_connections_verification_url ?install_params ?flags ?icon
        ?cover_image ?interactions_endpoint_url ?tags ?event_webhooks_url
        ?event_webhooks_status ?event_webhooks_types () : t =
      let path = "/applications/@me" in
      let body =
        `Assoc
          (optional_string "custom_install_url" custom_install_url
          @ optional_string "description" description
          @ optional_string "role_connections_verification_url"
              role_connections_verification_url
          @ optional_install_params install_params
          @ optional_int "flags" flags
          @ optional_nullable_string "icon" icon
          @ optional_nullable_string "cover_image" cover_image
          @ optional_string "interactions_endpoint_url"
              interactions_endpoint_url
          @ optional_string_list "tags" tags
          @ optional_string "event_webhooks_url" event_webhooks_url
          @ optional_int "event_webhooks_status" event_webhooks_status
          @ optional_string_list "event_webhooks_types" event_webhooks_types)
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp
  end :
    Application)
