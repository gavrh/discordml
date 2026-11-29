module type Guild_ban = sig
  type t = { user : User.t; reason : string option }

  type bulk_ban_result = {
    banned_users : string list;
    failed_users : string list;
  }

  val user : t -> User.t
  val reason : t -> string option
  val banned_users : bulk_ban_result -> string list
  val failed_users : bulk_ban_result -> string list

  val bulk_ban_result_of_yojson :
    Yojson.Safe.t -> (bulk_ban_result, string) result

  val list :
    Rest.t ->
    guild_id:string ->
    ?limit:int ->
    ?before:string ->
    ?after:string ->
    unit ->
    t list

  val get : Rest.t -> guild_id:string -> user_id:string -> t

  val create :
    Rest.t ->
    guild_id:string ->
    user_id:string ->
    ?delete_message_seconds:int ->
    ?reason:string ->
    unit ->
    unit

  val remove :
    Rest.t ->
    guild_id:string ->
    user_id:string ->
    ?reason:string ->
    unit ->
    unit

  val bulk_ban :
    Rest.t ->
    guild_id:string ->
    user_ids:string list ->
    ?delete_message_seconds:int ->
    ?reason:string ->
    unit ->
    bulk_ban_result

  val create_payload : ?delete_message_seconds:int -> unit -> Yojson.Safe.t

  val bulk_payload :
    user_ids:string list -> ?delete_message_seconds:int -> unit -> Yojson.Safe.t

  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
end

include (
  struct
    type t = { user : User.t; reason : string option } [@@deriving show, eq]

    type bulk_ban_result = {
      banned_users : string list;
      failed_users : string list;
    }
    [@@deriving show, eq]

    let user (b : t) : User.t = b.user
    let reason (b : t) : string option = b.reason
    let banned_users (r : bulk_ban_result) : string list = r.banned_users
    let failed_users (r : bulk_ban_result) : string list = r.failed_users

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List values ->
          List.filter_map
            (function `String value -> Some value | _ -> None)
            values
      | _ -> []

    let bulk_ban_result_of_yojson (json : Yojson.Safe.t) :
        (bulk_ban_result, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            banned_users = string_list (json |> member "banned_users");
            failed_users = string_list (json |> member "failed_users");
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let user =
          match User.of_yojson (json |> member "user") with
          | Ok user -> user
          | Error msg -> raise (Failure msg)
        in
        Ok { user; reason = json |> member "reason" |> to_string_option }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok ban -> ban
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok ban -> ban
          | Error msg -> failwith (path ^ ": " ^ msg))

    let optional (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (name, f value) ]

    let reason_headers (reason : string option) : (string * string) list =
      match reason with
      | None -> []
      | Some reason ->
          [ ("X-Audit-Log-Reason", Uri.pct_encode ~component:`Generic reason) ]

    let create_payload ?delete_message_seconds () : Yojson.Safe.t =
      `Assoc
        (optional "delete_message_seconds" delete_message_seconds (fun value ->
             `Int value))

    let bulk_payload ~(user_ids : string list) ?delete_message_seconds () :
        Yojson.Safe.t =
      `Assoc
        ([
           ( "user_ids",
             `List (List.map (fun user_id -> `String user_id) user_ids) );
         ]
        @ optional "delete_message_seconds" delete_message_seconds (fun value ->
            `Int value))

    let list (rest : Rest.t) ~(guild_id : string) ?limit ?before ?after () :
        t list =
      let params =
        (match limit with
          | Some value -> [ ("limit", string_of_int value) ]
          | None -> [])
        @ (match before with Some value -> [ ("before", value) ] | None -> [])
        @ match after with Some value -> [ ("after", value) ] | None -> []
      in
      let path = P_query.path ("/guilds/" ^ guild_id ^ "/bans") params in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp

    let get (rest : Rest.t) ~(guild_id : string) ~(user_id : string) : t =
      let path = "/guilds/" ^ guild_id ^ "/bans/" ^ user_id in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let create (rest : Rest.t) ~(guild_id : string) ~(user_id : string)
        ?delete_message_seconds ?reason () : unit =
      let path = "/guilds/" ^ guild_id ^ "/bans/" ^ user_id in
      let body =
        create_payload ?delete_message_seconds () |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Put path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp)

    let remove (rest : Rest.t) ~(guild_id : string) ~(user_id : string) ?reason
        () : unit =
      let path = "/guilds/" ^ guild_id ^ "/bans/" ^ user_id in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) Rest.Delete path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let bulk_ban (rest : Rest.t) ~(guild_id : string) ~(user_ids : string list)
        ?delete_message_seconds ?reason () : bulk_ban_result =
      let path = "/guilds/" ^ guild_id ^ "/bans" in
      let body =
        bulk_payload ~user_ids ?delete_message_seconds ()
        |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Post path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      match bulk_ban_result_of_yojson (Yojson.Safe.from_string resp) with
      | Ok result -> result
      | Error msg -> failwith (path ^ ": " ^ msg)
  end :
    Guild_ban)
