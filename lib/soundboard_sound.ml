module type Soundboard_sound = sig
  type t = {
    name : string;
    sound_id : string;
    volume : float;
    emoji_id : string option;
    emoji_name : string option;
    guild_id : string option;
    available : bool;
    user_id : string option;
  }

  val name : t -> string
  val sound_id : t -> string
  val volume : t -> float
  val emoji_id : t -> string option
  val emoji_name : t -> string option
  val guild_id : t -> string option
  val available : t -> bool
  val user_id : t -> string option

  module Partial : sig
    type t = {
      sound_id : string;
      guild_id : string option;
      name : string option;
      volume : float option;
      emoji_id : string option;
      emoji_name : string option;
      available : bool option;
      user_id : string option;
    }

    val sound_id : t -> string
    val guild_id : t -> string option
    val name : t -> string option
    val volume : t -> float option
    val emoji_id : t -> string option
    val emoji_name : t -> string option
    val available : t -> bool option
    val user_id : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  val partial : t -> Partial.t
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val list : Rest.t -> guild_id:string -> t list
  val fetch : Rest.t -> guild_id:string -> sound_id:string -> t

  val create :
    Rest.t ->
    guild_id:string ->
    name:string ->
    sound:string ->
    ?volume:float ->
    ?emoji_id:string ->
    ?emoji_name:string ->
    unit ->
    t

  val edit :
    Rest.t ->
    guild_id:string ->
    sound_id:string ->
    ?name:string ->
    ?volume:float ->
    ?emoji_id:string ->
    ?emoji_name:string ->
    unit ->
    t

  val delete : Rest.t -> guild_id:string -> sound_id:string -> unit
end

include (
  struct
    type t = {
      name : string;
      sound_id : string;
      volume : float;
      emoji_id : string option;
      emoji_name : string option;
      guild_id : string option;
      available : bool;
      user_id : string option;
    }
    [@@deriving show, eq]

    let name (s : t) : string = s.name
    let sound_id (s : t) : string = s.sound_id
    let volume (s : t) : float = s.volume
    let emoji_id (s : t) : string option = s.emoji_id
    let emoji_name (s : t) : string option = s.emoji_name
    let guild_id (s : t) : string option = s.guild_id
    let available (s : t) : bool = s.available
    let user_id (s : t) : string option = s.user_id

    module Partial = struct
      type t = {
        sound_id : string;
        guild_id : string option;
        name : string option;
        volume : float option;
        emoji_id : string option;
        emoji_name : string option;
        available : bool option;
        user_id : string option;
      }
      [@@deriving show, eq]

      let sound_id (s : t) : string = s.sound_id
      let guild_id (s : t) : string option = s.guild_id
      let name (s : t) : string option = s.name
      let volume (s : t) : float option = s.volume
      let emoji_id (s : t) : string option = s.emoji_id
      let emoji_name (s : t) : string option = s.emoji_name
      let available (s : t) : bool option = s.available
      let user_id (s : t) : string option = s.user_id

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              sound_id = json |> member "sound_id" |> to_string;
              guild_id = json |> member "guild_id" |> to_string_option;
              name = json |> member "name" |> to_string_option;
              volume = json |> member "volume" |> to_float_option;
              emoji_id = json |> member "emoji_id" |> to_string_option;
              emoji_name = json |> member "emoji_name" |> to_string_option;
              available = json |> member "available" |> to_bool_option;
              user_id = json |> member "user_id" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    let partial (s : t) : Partial.t =
      {
        Partial.sound_id = s.sound_id;
        guild_id = s.guild_id;
        name = Some s.name;
        volume = Some s.volume;
        emoji_id = s.emoji_id;
        emoji_name = s.emoji_name;
        available = Some s.available;
        user_id = s.user_id;
      }

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            name = json |> member "name" |> to_string;
            sound_id = json |> member "sound_id" |> to_string;
            volume =
              json |> member "volume" |> to_float_option
              |> Option.value ~default:0.;
            emoji_id = json |> member "emoji_id" |> to_string_option;
            emoji_name = json |> member "emoji_name" |> to_string_option;
            guild_id = json |> member "guild_id" |> to_string_option;
            available =
              json |> member "available" |> to_bool_option
              |> Option.value ~default:false;
            user_id = json |> member "user_id" |> to_string_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok sound -> sound
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      let json = Yojson.Safe.from_string resp in
      Yojson.Safe.Util.member "items" json
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok sound -> sound
          | Error msg -> failwith (path ^ ": " ^ msg))

    let opt (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) =
      Option.map (fun v -> (name, f v)) value

    let list (rest : Rest.t) ~(guild_id : string) : t list =
      let path = "/guilds/" ^ guild_id ^ "/soundboard-sounds" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp

    let fetch (rest : Rest.t) ~(guild_id : string) ~(sound_id : string) : t =
      let path = "/guilds/" ^ guild_id ^ "/soundboard-sounds/" ^ sound_id in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let create (rest : Rest.t) ~(guild_id : string) ~(name : string)
        ~(sound : string) ?volume ?emoji_id ?emoji_name () : t =
      let path = "/guilds/" ^ guild_id ^ "/soundboard-sounds" in
      let body =
        `Assoc
          (("name", `String name)
          :: ("sound", `String sound)
          :: List.filter_map
               (fun x -> x)
               [
                 opt "volume" volume (fun v -> `Float v);
                 opt "emoji_id" emoji_id (fun v -> `String v);
                 opt "emoji_name" emoji_name (fun v -> `String v);
               ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let edit (rest : Rest.t) ~(guild_id : string) ~(sound_id : string) ?name
        ?volume ?emoji_id ?emoji_name () : t =
      let path = "/guilds/" ^ guild_id ^ "/soundboard-sounds/" ^ sound_id in
      let body =
        `Assoc
          (List.filter_map
             (fun x -> x)
             [
               opt "name" name (fun v -> `String v);
               opt "volume" volume (fun v -> `Float v);
               opt "emoji_id" emoji_id (fun v -> `String v);
               opt "emoji_name" emoji_name (fun v -> `String v);
             ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp

    let delete (rest : Rest.t) ~(guild_id : string) ~(sound_id : string) : unit
        =
      let path = "/guilds/" ^ guild_id ^ "/soundboard-sounds/" ^ sound_id in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)
  end :
    Soundboard_sound)
