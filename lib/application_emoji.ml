module type Application_emoji = sig
  type t = { emoji : Emoji.t; user : User.t option }

  val emoji : t -> Emoji.t
  val user : t -> User.t option
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val list : Rest.t -> application_id:string -> t list
  val fetch : Rest.t -> application_id:string -> emoji_id:string -> t

  val create :
    Rest.t -> application_id:string -> name:string -> image:string -> t

  val edit :
    Rest.t -> application_id:string -> emoji_id:string -> name:string -> t

  val delete : Rest.t -> application_id:string -> emoji_id:string -> unit
end

include (
  struct
    type t = { emoji : Emoji.t; user : User.t option } [@@deriving show, eq]

    let emoji (e : t) : Emoji.t = e.emoji
    let user (e : t) : User.t option = e.user

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        match Emoji.of_yojson json with
        | Error msg -> Error msg
        | Ok emoji -> (
            let user =
              match json |> member "user" with
              | `Null -> Ok None
              | value -> (
                  match User.of_yojson value with
                  | Ok user -> Ok (Some user)
                  | Error msg -> Error msg)
            in
            match user with
            | Ok user -> Ok { emoji; user }
            | Error msg -> Error msg)
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok emoji -> emoji
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_item (path : string) (json : Yojson.Safe.t) : t =
      match of_yojson json with
      | Ok emoji -> emoji
      | Error msg -> failwith (path ^ ": " ^ msg)

    let list (rest : Rest.t) ~(application_id : string) : t list =
      let path = "/applications/" ^ application_id ^ "/emojis" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      match Yojson.Safe.from_string resp |> Yojson.Safe.Util.member "items" with
      | `List items -> List.map (decode_item path) items
      | _ -> failwith (path ^ ": expected items list")

    let fetch (rest : Rest.t) ~(application_id : string) ~(emoji_id : string) :
        t =
      let path = "/applications/" ^ application_id ^ "/emojis/" ^ emoji_id in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let create (rest : Rest.t) ~(application_id : string) ~(name : string)
        ~(image : string) : t =
      let path = "/applications/" ^ application_id ^ "/emojis" in
      let body =
        `Assoc [ ("name", `String name); ("image", `String image) ]
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let edit (rest : Rest.t) ~(application_id : string) ~(emoji_id : string)
        ~(name : string) : t =
      let path = "/applications/" ^ application_id ^ "/emojis/" ^ emoji_id in
      let body = `Assoc [ ("name", `String name) ] |> Yojson.Safe.to_string in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp

    let delete (rest : Rest.t) ~(application_id : string) ~(emoji_id : string) :
        unit =
      let path = "/applications/" ^ application_id ^ "/emojis/" ^ emoji_id in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)
  end :
    Application_emoji)
