module type Welcome_screen = sig
  type channel = {
    channel_id : string;
    description : string;
    emoji_id : string option;
    emoji_name : string option;
  }

  type t = { description : string option; welcome_channels : channel list }

  val description : t -> string option
  val welcome_channels : t -> channel list
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val fetch : Rest.t -> guild_id:string -> t

  val edit :
    Rest.t ->
    guild_id:string ->
    ?description:string ->
    ?welcome_channels:channel list ->
    unit ->
    t
end

include (
  struct
    type channel = {
      channel_id : string;
      description : string;
      emoji_id : string option;
      emoji_name : string option;
    }
    [@@deriving show, eq]

    type t = { description : string option; welcome_channels : channel list }
    [@@deriving show, eq]

    let description (w : t) : string option = w.description
    let welcome_channels (w : t) : channel list = w.welcome_channels

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let welcome_channels =
          match json |> member "welcome_channels" with
          | `List l ->
              List.map
                (fun c ->
                  {
                    channel_id = c |> member "channel_id" |> to_string;
                    description =
                      c |> member "description" |> to_string_option
                      |> Option.value ~default:"";
                    emoji_id = c |> member "emoji_id" |> to_string_option;
                    emoji_name = c |> member "emoji_name" |> to_string_option;
                  })
                l
          | _ -> []
        in
        Ok
          {
            description = json |> member "description" |> to_string_option;
            welcome_channels;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok screen -> screen
      | Error msg -> failwith (path ^ ": " ^ msg)

    let fetch (rest : Rest.t) ~(guild_id : string) : t =
      let path = "/guilds/" ^ guild_id ^ "/welcome-screen" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let opt (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) =
      Option.map (fun v -> (name, f v)) value

    let channel_json (channel : channel) : Yojson.Safe.t =
      `Assoc
        (List.filter_map
           (fun x -> x)
           [
             Some ("channel_id", `String channel.channel_id);
             Some ("description", `String channel.description);
             opt "emoji_id" channel.emoji_id (fun v -> `String v);
             opt "emoji_name" channel.emoji_name (fun v -> `String v);
           ])

    let edit (rest : Rest.t) ~(guild_id : string) ?description
        ?(welcome_channels : channel list option) () : t =
      let path = "/guilds/" ^ guild_id ^ "/welcome-screen" in
      let body =
        `Assoc
          (List.filter_map
             (fun x -> x)
             [
               opt "description" description (fun v -> `String v);
               Option.map
                 (fun channels ->
                   ("welcome_channels", `List (List.map channel_json channels)))
                 welcome_channels;
             ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp
  end :
    Welcome_screen)
