module type Member = sig
  type t

  val user : t -> User.t
  val nick : t -> string option
  val roles : t -> string list
  val joined_at : t -> string option
  val premium_since : t -> string option
  val deaf : t -> bool
  val mute : t -> bool
  val pending : t -> bool
  val communication_disabled_until : t -> string option
  val avatar : t -> string option
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val of_yojson_partial : user:User.t -> Yojson.Safe.t -> (t, string) result
  val fetch : Rest.t -> guild_id:string -> user_id:string -> t

  val list :
    Rest.t -> guild_id:string -> ?limit:int -> ?after:string -> unit -> t list

  val search :
    Rest.t -> guild_id:string -> query:string -> ?limit:int -> unit -> t list

  val add :
    Rest.t ->
    guild_id:string ->
    user_id:string ->
    access_token:string ->
    ?nick:string ->
    ?roles:string list ->
    ?mute:bool ->
    ?deaf:bool ->
    unit ->
    t option

  val edit :
    Rest.t ->
    guild_id:string ->
    user_id:string ->
    ?nick:string option ->
    ?roles:string list ->
    ?mute:bool ->
    ?deaf:bool ->
    ?channel_id:string option ->
    ?communication_disabled_until:string option ->
    ?reason:string ->
    unit ->
    t

  val kick :
    Rest.t ->
    guild_id:string ->
    user_id:string ->
    ?reason:string ->
    unit ->
    unit

  val set_nick :
    Rest.t ->
    guild_id:string ->
    ?nick:string option ->
    ?reason:string ->
    unit ->
    t

  val add_role :
    Rest.t ->
    guild_id:string ->
    user_id:string ->
    role_id:string ->
    ?reason:string ->
    unit ->
    unit

  val remove_role :
    Rest.t ->
    guild_id:string ->
    user_id:string ->
    role_id:string ->
    ?reason:string ->
    unit ->
    unit

  val prune :
    Rest.t ->
    guild_id:string ->
    ?days:int ->
    ?include_roles:string list ->
    ?reason:string ->
    unit ->
    int

  val add_payload :
    access_token:string ->
    ?nick:string ->
    ?roles:string list ->
    ?mute:bool ->
    ?deaf:bool ->
    unit ->
    Yojson.Safe.t

  val edit_payload :
    ?nick:string option ->
    ?roles:string list ->
    ?mute:bool ->
    ?deaf:bool ->
    ?channel_id:string option ->
    ?communication_disabled_until:string option ->
    unit ->
    Yojson.Safe.t

  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
end

include (
  struct
    type t = {
      user : User.t;
      nick : string option;
      roles : string list;
      joined_at : string option;
      premium_since : string option;
      deaf : bool;
      mute : bool;
      pending : bool;
      communication_disabled_until : string option;
      avatar : string option;
    }
    [@@deriving show, eq]

    let user (m : t) : User.t = m.user
    let nick (m : t) : string option = m.nick
    let roles (m : t) : string list = m.roles
    let joined_at (m : t) : string option = m.joined_at
    let premium_since (m : t) : string option = m.premium_since
    let deaf (m : t) : bool = m.deaf
    let mute (m : t) : bool = m.mute
    let pending (m : t) : bool = m.pending

    let communication_disabled_until (m : t) : string option =
      m.communication_disabled_until

    let avatar (m : t) : string option = m.avatar

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List l ->
          List.filter_map (function `String s -> Some s | _ -> None) l
      | _ -> []

    let of_yojson_partial ~(user : User.t) (json : Yojson.Safe.t) :
        (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            user;
            nick = json |> member "nick" |> to_string_option;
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
              json |> member "communication_disabled_until" |> to_string_option;
            avatar = json |> member "avatar" |> to_string_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        match User.of_yojson (json |> member "user") with
        | Ok user -> of_yojson_partial ~user json
        | Error msg -> Error msg
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok m -> m
      | Error msg -> failwith (path ^ ": " ^ msg)

    let fetch (rest : Rest.t) ~(guild_id : string) ~(user_id : string) : t =
      let path = "/guilds/" ^ guild_id ^ "/members/" ^ user_id in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok member -> member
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

    let strings (values : string list) : Yojson.Safe.t =
      `List (List.map (fun value -> `String value) values)

    let reason_headers (reason : string option) : (string * string) list =
      match reason with
      | None -> []
      | Some reason ->
          [ ("X-Audit-Log-Reason", Uri.pct_encode ~component:`Generic reason) ]

    let add_payload ~(access_token : string) ?nick ?roles ?mute ?deaf () :
        Yojson.Safe.t =
      `Assoc
        ([ ("access_token", `String access_token) ]
        @ optional "nick" nick (fun value -> `String value)
        @ optional "roles" roles strings
        @ optional "mute" mute (fun value -> `Bool value)
        @ optional "deaf" deaf (fun value -> `Bool value))

    let edit_payload ?nick ?roles ?mute ?deaf ?channel_id
        ?communication_disabled_until () : Yojson.Safe.t =
      `Assoc
        (nullable_string "nick" nick
        @ optional "roles" roles strings
        @ optional "mute" mute (fun value -> `Bool value)
        @ optional "deaf" deaf (fun value -> `Bool value)
        @ nullable_string "channel_id" channel_id
        @ nullable_string "communication_disabled_until"
            communication_disabled_until)

    let list (rest : Rest.t) ~(guild_id : string) ?limit ?after () : t list =
      let params =
        (match limit with
          | Some value -> [ ("limit", string_of_int value) ]
          | None -> [])
        @ match after with Some value -> [ ("after", value) ] | None -> []
      in
      let path = P_query.path ("/guilds/" ^ guild_id ^ "/members") params in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp

    let search (rest : Rest.t) ~(guild_id : string) ~(query : string) ?limit ()
        : t list =
      let params =
        [ ("query", query) ]
        @
        match limit with
        | Some value -> [ ("limit", string_of_int value) ]
        | None -> []
      in
      let path =
        P_query.path ("/guilds/" ^ guild_id ^ "/members/search") params
      in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp

    let add (rest : Rest.t) ~(guild_id : string) ~(user_id : string)
        ~(access_token : string) ?nick ?roles ?mute ?deaf () : t option =
      let path = "/guilds/" ^ guild_id ^ "/members/" ^ user_id in
      let body =
        add_payload ~access_token ?nick ?roles ?mute ?deaf ()
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Put path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp);
      if code = 204 || String.trim resp = "" then None
      else Some (decode path resp)

    let edit (rest : Rest.t) ~(guild_id : string) ~(user_id : string) ?nick
        ?roles ?mute ?deaf ?channel_id ?communication_disabled_until ?reason ()
        : t =
      let path = "/guilds/" ^ guild_id ^ "/members/" ^ user_id in
      let body =
        edit_payload ?nick ?roles ?mute ?deaf ?channel_id
          ?communication_disabled_until ()
        |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Patch path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp

    let kick (rest : Rest.t) ~(guild_id : string) ~(user_id : string) ?reason ()
        : unit =
      let path = "/guilds/" ^ guild_id ^ "/members/" ^ user_id in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) Rest.Delete path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let set_nick (rest : Rest.t) ~(guild_id : string) ?nick ?reason () : t =
      let path = "/guilds/" ^ guild_id ^ "/members/@me" in
      let body = edit_payload ?nick () |> Yojson.Safe.to_string in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Patch path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp

    let add_role (rest : Rest.t) ~(guild_id : string) ~(user_id : string)
        ~(role_id : string) ?reason () : unit =
      let path =
        "/guilds/" ^ guild_id ^ "/members/" ^ user_id ^ "/roles/" ^ role_id
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) Rest.Put path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp)

    let remove_role (rest : Rest.t) ~(guild_id : string) ~(user_id : string)
        ~(role_id : string) ?reason () : unit =
      let path =
        "/guilds/" ^ guild_id ^ "/members/" ^ user_id ^ "/roles/" ^ role_id
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) Rest.Delete path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let prune (rest : Rest.t) ~(guild_id : string) ?days ?include_roles ?reason
        () : int =
      let params =
        (match days with
          | Some value -> [ ("days", string_of_int value) ]
          | None -> [])
        @
        match include_roles with
        | Some roles when roles <> [] ->
            [ ("include_roles", String.concat "," roles) ]
        | _ -> []
      in
      let path = P_query.path ("/guilds/" ^ guild_id ^ "/prune") params in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) Rest.Post path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.member "pruned"
      |> Yojson.Safe.Util.to_int_option |> Option.value ~default:0
  end :
    Member)
