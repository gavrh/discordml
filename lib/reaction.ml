module type Count_details = sig
  type t = { burst : int; normal : int }

  val burst : t -> int
  val normal : t -> int
  val make : burst:int -> normal:int -> t
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val of_yojson : Yojson.Safe.t -> (t, string) result
end

module Count_details : Count_details = struct
  type t = { burst : int; normal : int } [@@deriving show, eq]

  let burst (c : t) : int = c.burst
  let normal (c : t) : int = c.normal
  let make ~(burst : int) ~(normal : int) : t = { burst; normal }

  let of_yojson (json : Yojson.Safe.t) : (t, string) result =
    let open Yojson.Safe.Util in
    try
      Ok
        {
          burst =
            json |> member "burst" |> to_int_option |> Option.value ~default:0;
          normal =
            json |> member "normal" |> to_int_option |> Option.value ~default:0;
        }
    with
    | Type_error (msg, _) -> Error msg
    | Undefined (msg, _) -> Error msg
end

module type Reaction = sig
  type t

  module Partial : sig
    type t = {
      emoji : Emoji.t;
      count : int;
      me : bool;
      count_details : Count_details.t;
      burst_colors : string list;
      me_burst : bool;
    }

    val emoji : t -> Emoji.t
    val count : t -> int
    val me : t -> bool
    val count_details : t -> Count_details.t
    val burst_colors : t -> string list
    val me_burst : t -> bool
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  val channel_id : t -> string
  val message_id : t -> string
  val emoji : t -> Emoji.t
  val emoji_identifier : t -> string
  val count : t -> int
  val me : t -> bool
  val count_details : t -> Count_details.t
  val burst_colors : t -> string list
  val me_burst : t -> bool

  val make :
    channel_id:string ->
    message_id:string ->
    emoji:Emoji.t ->
    count:int ->
    me:bool ->
    count_details:Count_details.t ->
    burst_colors:string list ->
    me_burst:bool ->
    t

  val of_yojson :
    channel_id:string ->
    message_id:string ->
    Yojson.Safe.t ->
    (t, string) result

  val partial : t -> Partial.t
  val pp : Format.formatter -> t -> unit
  val show : t -> string
  val add_me : Rest.t -> t -> unit
  val remove_me : Rest.t -> t -> unit
  val remove_emoji : Rest.t -> t -> unit
  val remove_all : Rest.t -> t -> unit
  val users : Rest.t -> t -> ?after:string -> ?limit:int -> unit -> User.t list
  val remove_user : Rest.t -> t -> string -> unit
end

include (
  struct
    type t = {
      channel_id : string;
      message_id : string;
      emoji : Emoji.t;
      count : int;
      me : bool;
      count_details : Count_details.t;
      burst_colors : string list;
      me_burst : bool;
    }
    [@@deriving show, eq]

    let channel_id (r : t) : string = r.channel_id
    let message_id (r : t) : string = r.message_id
    let emoji (r : t) : Emoji.t = r.emoji
    let count (r : t) : int = r.count
    let me (r : t) : bool = r.me
    let count_details (r : t) : Count_details.t = r.count_details
    let burst_colors (r : t) : string list = r.burst_colors
    let me_burst (r : t) : bool = r.me_burst
    let emoji_identifier (r : t) : string = Emoji.identifier r.emoji

    let make ~(channel_id : string) ~(message_id : string) ~(emoji : Emoji.t)
        ~(count : int) ~(me : bool) ~(count_details : Count_details.t)
        ~(burst_colors : string list) ~(me_burst : bool) : t =
      {
        channel_id;
        message_id;
        emoji;
        count;
        me;
        count_details;
        burst_colors;
        me_burst;
      }

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List l ->
          List.filter_map (function `String s -> Some s | _ -> None) l
      | _ -> []

    module Partial = struct
      type t = {
        emoji : Emoji.t;
        count : int;
        me : bool;
        count_details : Count_details.t;
        burst_colors : string list;
        me_burst : bool;
      }
      [@@deriving show, eq]

      let emoji (r : t) : Emoji.t = r.emoji
      let count (r : t) : int = r.count
      let me (r : t) : bool = r.me
      let count_details (r : t) : Count_details.t = r.count_details
      let burst_colors (r : t) : string list = r.burst_colors
      let me_burst (r : t) : bool = r.me_burst

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let emoji =
            match Emoji.of_yojson (json |> member "emoji") with
            | Ok emoji -> emoji
            | Error msg -> raise (Failure msg)
          in
          let count_details =
            match json |> member "count_details" with
            | `Null -> { Count_details.burst = 0; normal = 0 }
            | c -> (
                match Count_details.of_yojson c with
                | Ok details -> details
                | Error msg -> raise (Failure msg))
          in
          Ok
            {
              emoji;
              count =
                json |> member "count" |> to_int_option
                |> Option.value ~default:0;
              me =
                json |> member "me" |> to_bool_option
                |> Option.value ~default:false;
              count_details;
              burst_colors = string_list (json |> member "burst_colors");
              me_burst =
                json |> member "me_burst" |> to_bool_option
                |> Option.value ~default:false;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    let of_yojson ~(channel_id : string) ~(message_id : string)
        (json : Yojson.Safe.t) : (t, string) result =
      match Partial.of_yojson json with
      | Error msg -> Error msg
      | Ok partial -> (
          let open Yojson.Safe.Util in
          try
            Ok
              {
                channel_id;
                message_id;
                emoji = Partial.emoji partial;
                count = json |> member "count" |> to_int;
                me = Partial.me partial;
                count_details = Partial.count_details partial;
                burst_colors = Partial.burst_colors partial;
                me_burst = Partial.me_burst partial;
              }
          with
          | Type_error (msg, _) -> Error msg
          | Undefined (msg, _) -> Error msg)

    let partial (r : t) : Partial.t =
      {
        Partial.emoji = r.emoji;
        count = r.count;
        me = r.me;
        count_details = r.count_details;
        burst_colors = r.burst_colors;
        me_burst = r.me_burst;
      }

    let message_path (r : t) : string =
      "/channels/" ^ r.channel_id ^ "/messages/" ^ r.message_id

    let reaction_path (r : t) : string =
      message_path r ^ "/reactions/" ^ Uri.pct_encode (emoji_identifier r)

    let add_me (rest : Rest.t) (r : t) : unit =
      let path = reaction_path r ^ "/@me" in
      let code, resp = Rest.request rest Rest.Put path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp)

    let remove_me (rest : Rest.t) (r : t) : unit =
      let path = reaction_path r ^ "/@me" in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let remove_emoji (rest : Rest.t) (r : t) : unit =
      let path = reaction_path r in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let remove_all (rest : Rest.t) (r : t) : unit =
      let path = message_path r ^ "/reactions" in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let users (rest : Rest.t) (r : t) ?after ?limit () : User.t list =
      let params =
        (match after with Some v -> [ ("after", v) ] | None -> [])
        @
        match limit with
        | Some v -> [ ("limit", string_of_int v) ]
        | None -> []
      in
      let path = P_query.path (reaction_path r) params in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      let json = Yojson.Safe.from_string resp in
      Yojson.Safe.Util.to_list json
      |> List.map (fun user_json ->
          match User.of_yojson user_json with
          | Ok u -> u
          | Error msg -> failwith (path ^ ": " ^ msg))

    let remove_user (rest : Rest.t) (r : t) (user_id : string) : unit =
      let path = reaction_path r ^ "/" ^ user_id in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)
  end :
    Reaction)
