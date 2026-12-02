module type Message = sig
  module Call : sig
    type t = { participants : User.t list; ended_timestamp : string option }

    val participants : t -> User.t list
    val ended_timestamp : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Reference : sig
    type t = {
      message_id : string option;
      channel_id : string option;
      guild_id : string option;
      fail_if_not_exists : bool;
      type_ : int;
    }

    val message_id : t -> string option
    val channel_id : t -> string option
    val guild_id : t -> string option
    val fail_if_not_exists : t -> bool
    val type_ : t -> int
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  type t = {
    id : string;
    channel_id : string;
    content : string;
    author : User.t;
    guild_id : string option;
    type_ : int;
    system : bool;
    pinned : bool;
    tts : bool;
    timestamp : string option;
    edited_timestamp : string option;
    attachments : Attachment.t list;
    mentions : User.t list;
    reactions : Reaction.t list;
    embeds : Embed.t list;
    components : Component.t list;
    sticker_items : Sticker.t list;
    member : Member.t option;
    nonce : string option;
    webhook_id : string option;
    application_id : string option;
    flags : int;
    position : int option;
    referenced_message : t option;
    reference : Reference.t option;
    call : Call.t option;
    thread : Channel.t option;
    mention_everyone : bool;
    mention_roles : string list;
    mention_channels : mention_channel list;
    interaction : interaction_metadata option;
    poll : Poll.t option;
    message_snapshots : snapshot list;
    role_subscription_data : Role_subscription_data.t option;
    activity : Message_activity.t option;
  }

  and mention_channel = {
    id : string;
    guild_id : string;
    type_ : int;
    name : string;
  }

  and interaction_metadata = {
    id : string;
    type_ : int;
    name : string;
    user : User.t;
  }

  and snapshot = { message : t }

  module Mentions : sig
    type t = {
      everyone : bool;
      users : User.t list;
      roles : string list;
      channels : mention_channel list;
    }

    val everyone : t -> bool
    val users : t -> User.t list
    val roles : t -> string list
    val channels : t -> mention_channel list
    val user : t -> string -> User.t option
    val role : t -> string -> bool
    val channel : t -> string -> mention_channel option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
  end

  val mentions_data : t -> Mentions.t
  val id : t -> string
  val channel_id : t -> string
  val channel : t -> Channel.t
  val content : t -> string
  val author : t -> User.t
  val guild_id : t -> string option
  val type_ : t -> int
  val system : t -> bool
  val pinned : t -> bool
  val tts : t -> bool
  val timestamp : t -> string option
  val edited_timestamp : t -> string option
  val attachments : t -> Attachment.t list
  val mentions : t -> User.t list
  val reactions : t -> Reaction.t list
  val embeds : t -> Embed.t list
  val components : t -> Component.t list
  val sticker_items : t -> Sticker.t list
  val member : t -> Member.t option
  val nonce : t -> string option
  val webhook_id : t -> string option
  val application_id : t -> string option
  val flags : t -> int
  val position : t -> int option
  val referenced_message : t -> t option
  val reference : t -> Reference.t option
  val call : t -> Call.t option
  val thread : t -> Channel.t option
  val mention_everyone : t -> bool
  val mention_roles : t -> string list
  val mention_channels : t -> mention_channel list
  val interaction : t -> interaction_metadata option
  val poll : t -> Poll.t option
  val message_snapshots : t -> snapshot list
  val role_subscription_data : t -> Role_subscription_data.t option
  val activity : t -> Message_activity.t option

  type mention_parse = Users | Roles | Everyone

  type allowed_mentions = {
    parse : mention_parse list;
    users : string list;
    roles : string list;
    everyone : bool option;
    replied_user : bool option;
  }

  val allowed_mentions :
    ?parse:mention_parse list ->
    ?users:string list ->
    ?roles:string list ->
    ?everyone:bool ->
    ?replied_user:bool ->
    unit ->
    allowed_mentions

  val of_yojson : Yojson.Safe.t -> (t, string) result
  val of_yojson_partial : ?author:User.t -> Yojson.Safe.t -> (t, string) result
  val pp : Format.formatter -> t -> unit
  val show : t -> string
  val fetch : Rest.t -> channel_id:string -> message_id:string -> t
  val reply : Rest.t -> t -> ?nonce:string -> string -> unit
  val reply_file : Rest.t -> t -> ?timeout:float -> Attachment.Upload.t -> unit

  val send_files :
    Rest.t ->
    Channel.t ->
    ?content:string ->
    ?nonce:string ->
    ?tts:bool ->
    ?embeds:Embed.t list ->
    ?components:Component.t list ->
    ?allowed_mentions:allowed_mentions ->
    ?timeout:float ->
    Attachment.Upload.t list ->
    t

  val reply_files :
    Rest.t ->
    t ->
    ?content:string ->
    ?nonce:string ->
    ?tts:bool ->
    ?embeds:Embed.t list ->
    ?components:Component.t list ->
    ?allowed_mentions:allowed_mentions ->
    ?timeout:float ->
    Attachment.Upload.t list ->
    t

  val edit : Rest.t -> t -> string -> unit

  val edit_payload :
    Rest.t ->
    t ->
    ?content:string ->
    ?embeds:Embed.t list ->
    ?components:Component.t list ->
    ?allowed_mentions:allowed_mentions ->
    ?attachments:Attachment.t list ->
    ?flags:int ->
    unit ->
    t

  val delete : Rest.t -> t -> unit
  val bulk_delete : Rest.t -> channel_id:string -> string list -> unit
  val crosspost : Rest.t -> t -> t

  val pins :
    Rest.t ->
    channel_id:string ->
    ?before:string ->
    ?limit:int ->
    unit ->
    t list

  val pin : Rest.t -> t -> unit
  val unpin : Rest.t -> t -> unit

  val list :
    Rest.t ->
    channel_id:string ->
    ?before:string ->
    ?after:string ->
    ?around:string ->
    ?limit:int ->
    unit ->
    t list
end

include (
  struct
    module Call = struct
      type t = { participants : User.t list; ended_timestamp : string option }
      [@@deriving show, eq]

      let participants (c : t) : User.t list = c.participants
      let ended_timestamp (c : t) : string option = c.ended_timestamp

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let participants =
            match json |> member "participants" with
            | `List values ->
                List.filter_map
                  (fun value ->
                    match User.of_yojson value with
                    | Ok user -> Some user
                    | Error _ -> None)
                  values
            | _ -> []
          in
          Ok
            {
              participants;
              ended_timestamp =
                json |> member "ended_timestamp" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Reference = struct
      type t = {
        message_id : string option;
        channel_id : string option;
        guild_id : string option;
        fail_if_not_exists : bool;
        type_ : int;
      }
      [@@deriving show, eq]

      let message_id (r : t) : string option = r.message_id
      let channel_id (r : t) : string option = r.channel_id
      let guild_id (r : t) : string option = r.guild_id
      let fail_if_not_exists (r : t) : bool = r.fail_if_not_exists
      let type_ (r : t) : int = r.type_

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              message_id = json |> member "message_id" |> to_string_option;
              channel_id = json |> member "channel_id" |> to_string_option;
              guild_id = json |> member "guild_id" |> to_string_option;
              fail_if_not_exists =
                json
                |> member "fail_if_not_exists"
                |> to_bool_option |> Option.value ~default:true;
              type_ =
                json |> member "type" |> to_int_option
                |> Option.value ~default:0;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    type t = {
      id : string;
      channel_id : string;
      content : string;
      author : User.t;
      guild_id : string option;
      type_ : int;
      system : bool;
      pinned : bool;
      tts : bool;
      timestamp : string option;
      edited_timestamp : string option;
      attachments : Attachment.t list;
      mentions : User.t list;
      reactions : Reaction.t list;
      embeds : Embed.t list;
      components : Component.t list;
      sticker_items : Sticker.t list;
      member : Member.t option;
      nonce : string option;
      webhook_id : string option;
      application_id : string option;
      flags : int;
      position : int option;
      referenced_message : t option;
      reference : Reference.t option;
      call : Call.t option;
      thread : Channel.t option;
      mention_everyone : bool;
      mention_roles : string list;
      mention_channels : mention_channel list;
      interaction : interaction_metadata option;
      poll : Poll.t option;
      message_snapshots : snapshot list;
      role_subscription_data : Role_subscription_data.t option;
      activity : Message_activity.t option;
    }

    and mention_channel = {
      id : string;
      guild_id : string;
      type_ : int;
      name : string;
    }

    and interaction_metadata = {
      id : string;
      type_ : int;
      name : string;
      user : User.t;
    }

    and snapshot = { message : t } [@@deriving show]

    module Mentions = struct
      type t = {
        everyone : bool;
        users : User.t list;
        roles : string list;
        channels : mention_channel list;
      }

      let pp (fmt : Format.formatter) (m : t) : unit =
        Format.fprintf fmt
          "{ everyone = %b; users = %d; roles = %d; channels = %d }" m.everyone
          (List.length m.users) (List.length m.roles) (List.length m.channels)

      let equal (a : t) (b : t) : bool =
        a.everyone = b.everyone
        && List.equal User.equal a.users b.users
        && a.roles = b.roles
        && List.equal
             (fun (a : mention_channel) (b : mention_channel) ->
               a.id = b.id && a.guild_id = b.guild_id && a.type_ = b.type_
               && a.name = b.name)
             a.channels b.channels

      let everyone (m : t) : bool = m.everyone
      let users (m : t) : User.t list = m.users
      let roles (m : t) : string list = m.roles
      let channels (m : t) : mention_channel list = m.channels

      let user (m : t) (id : string) : User.t option =
        List.find_opt (fun user -> User.id user = id) m.users

      let role (m : t) (id : string) : bool = List.mem id m.roles

      let channel (m : t) (id : string) : mention_channel option =
        List.find_opt
          (fun (channel : mention_channel) -> channel.id = id)
          m.channels
    end

    let id (m : t) : string = m.id
    let channel_id (m : t) : string = m.channel_id
    let channel (m : t) : Channel.t = Channel.create m.channel_id
    let content (m : t) : string = m.content
    let author (m : t) : User.t = m.author
    let guild_id (m : t) : string option = m.guild_id
    let type_ (m : t) : int = m.type_
    let system (m : t) : bool = m.system
    let pinned (m : t) : bool = m.pinned
    let tts (m : t) : bool = m.tts
    let timestamp (m : t) : string option = m.timestamp
    let edited_timestamp (m : t) : string option = m.edited_timestamp
    let attachments (m : t) : Attachment.t list = m.attachments
    let mentions (m : t) : User.t list = m.mentions
    let reactions (m : t) : Reaction.t list = m.reactions
    let embeds (m : t) : Embed.t list = m.embeds
    let components (m : t) : Component.t list = m.components
    let sticker_items (m : t) : Sticker.t list = m.sticker_items
    let member (m : t) : Member.t option = m.member
    let nonce (m : t) : string option = m.nonce
    let webhook_id (m : t) : string option = m.webhook_id
    let application_id (m : t) : string option = m.application_id
    let flags (m : t) : int = m.flags
    let position (m : t) : int option = m.position
    let referenced_message (m : t) : t option = m.referenced_message
    let reference (m : t) : Reference.t option = m.reference
    let call (m : t) : Call.t option = m.call
    let thread (m : t) : Channel.t option = m.thread
    let mention_everyone (m : t) : bool = m.mention_everyone
    let mention_roles (m : t) : string list = m.mention_roles
    let mention_channels (m : t) : mention_channel list = m.mention_channels

    let mentions_data (m : t) : Mentions.t =
      {
        Mentions.everyone = m.mention_everyone;
        users = m.mentions;
        roles = m.mention_roles;
        channels = m.mention_channels;
      }

    let interaction (m : t) : interaction_metadata option = m.interaction
    let poll (m : t) : Poll.t option = m.poll
    let message_snapshots (m : t) : snapshot list = m.message_snapshots

    let role_subscription_data (m : t) : Role_subscription_data.t option =
      m.role_subscription_data

    let activity (m : t) : Message_activity.t option = m.activity

    type mention_parse = Users | Roles | Everyone

    type allowed_mentions = {
      parse : mention_parse list;
      users : string list;
      roles : string list;
      everyone : bool option;
      replied_user : bool option;
    }

    let allowed_mentions ?(parse = []) ?(users = []) ?(roles = []) ?everyone
        ?replied_user () : allowed_mentions =
      { parse; users; roles; everyone; replied_user }

    let optional_string (key : string) (value : string option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `String value) ]

    let optional_int (key : string) (value : int option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `Int value) ]

    let optional_bool (key : string) (value : bool option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `Bool value) ]

    let optional_list (key : string) (value : 'a list option)
        (encode : 'a -> Yojson.Safe.t) : (string * Yojson.Safe.t) list =
      match value with
      | None -> []
      | Some values -> [ (key, `List (List.map encode values)) ]

    let embed_author_to_yojson (author : Embed.Author.t) : Yojson.Safe.t =
      `Assoc
        ([ ("name", `String author.name) ]
        @ optional_string "url" author.url
        @ optional_string "icon_url" author.icon_url
        @ optional_string "proxy_icon_url" author.proxy_icon_url)

    let embed_footer_to_yojson (footer : Embed.Footer.t) : Yojson.Safe.t =
      `Assoc
        ([ ("text", `String footer.text) ]
        @ optional_string "icon_url" footer.icon_url
        @ optional_string "proxy_icon_url" footer.proxy_icon_url)

    let embed_image_to_yojson (image : Embed.Image.t) : Yojson.Safe.t =
      `Assoc
        ([ ("url", `String image.url) ]
        @ optional_string "proxy_url" image.proxy_url
        @ optional_int "height" image.height
        @ optional_int "width" image.width)

    let embed_video_to_yojson (video : Embed.Video.t) : Yojson.Safe.t =
      `Assoc
        (optional_string "url" video.url
        @ optional_string "proxy_url" video.proxy_url
        @ optional_int "height" video.height
        @ optional_int "width" video.width)

    let embed_provider_to_yojson (provider : Embed.Provider.t) : Yojson.Safe.t =
      `Assoc
        (optional_string "name" provider.name
        @ optional_string "url" provider.url)

    let embed_field_to_yojson (field : Embed.Field.t) : Yojson.Safe.t =
      `Assoc
        [
          ("name", `String field.name);
          ("value", `String field.value);
          ("inline", `Bool field.inline);
        ]

    let embed_to_yojson (embed : Embed.t) : Yojson.Safe.t =
      let optional_object key encode = function
        | None -> []
        | Some value -> [ (key, encode value) ]
      in
      `Assoc
        (optional_string "title" (Embed.title embed)
        @ optional_string "type" (Embed.type_ embed)
        @ optional_string "description" (Embed.description embed)
        @ optional_string "url" (Embed.url embed)
        @ optional_string "timestamp" (Embed.timestamp embed)
        @ optional_int "color" (Embed.color embed)
        @ optional_object "footer" embed_footer_to_yojson (Embed.footer embed)
        @ optional_object "image" embed_image_to_yojson (Embed.image embed)
        @ optional_object "thumbnail" embed_image_to_yojson
            (Embed.thumbnail embed)
        @ optional_object "video" embed_video_to_yojson (Embed.video embed)
        @ optional_object "provider" embed_provider_to_yojson
            (Embed.provider embed)
        @ optional_object "author" embed_author_to_yojson (Embed.author embed)
        @
        match Embed.fields embed with
        | [] -> []
        | fields ->
            [ ("fields", `List (List.map embed_field_to_yojson fields)) ])

    let mention_parse_to_string = function
      | Users -> "users"
      | Roles -> "roles"
      | Everyone -> "everyone"

    let allowed_mentions_to_yojson (mentions : allowed_mentions) : Yojson.Safe.t
        =
      let strings values =
        `List (List.map (fun value -> `String value) values)
      in
      `Assoc
        ((if mentions.parse = [] then []
          else
            [
              ( "parse",
                strings (List.map mention_parse_to_string mentions.parse) );
            ])
        @ (if mentions.users = [] then []
           else [ ("users", strings mentions.users) ])
        @ (if mentions.roles = [] then []
           else [ ("roles", strings mentions.roles) ])
        @ optional_bool "everyone" mentions.everyone
        @ optional_bool "replied_user" mentions.replied_user)

    let attachment_payload (uploads : Attachment.Upload.t list) :
        (string * Yojson.Safe.t) list =
      match uploads with
      | [] -> []
      | uploads ->
          let attachments =
            List.mapi
              (fun index upload ->
                Attachment.Upload.to_yojson ~id:(string_of_int index) upload)
              uploads
          in
          [ ("attachments", `List attachments) ]

    let file_parts (uploads : Attachment.Upload.t list) :
        (string * string * string option) list =
      List.map
        (fun (upload : Attachment.Upload.t) ->
          ( Attachment.Upload.name upload,
            Attachment.Upload.content upload,
            Attachment.Upload.content_type upload ))
        uploads

    let message_body ?content ?nonce ?tts ?embeds ?components ?allowed_mentions
        ?reply_to uploads : string =
      let mentions =
        match allowed_mentions with
        | None -> []
        | Some mentions ->
            [ ("allowed_mentions", allowed_mentions_to_yojson mentions) ]
      in
      let reference =
        match reply_to with
        | None -> []
        | Some message_id ->
            [
              ( "message_reference",
                `Assoc [ ("message_id", `String message_id) ] );
            ]
      in
      let fields =
        optional_string "content" content
        @ optional_string "nonce" nonce
        @ optional_bool "tts" tts
        @ optional_list "embeds" embeds embed_to_yojson
        @ optional_list "components" components Component.to_yojson
        @ mentions @ reference
      in
      `Assoc (fields @ attachment_payload uploads) |> Yojson.Safe.to_string

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List l ->
          List.filter_map (function `String s -> Some s | _ -> None) l
      | _ -> []

    let parse_opt (json : Yojson.Safe.t)
        (of_yojson : Yojson.Safe.t -> ('a, string) result) : 'a option =
      match json with
      | `Null -> None
      | v -> ( match of_yojson v with Ok x -> Some x | Error _ -> None)

    let default_partial_author : User.t =
      match
        User.of_yojson (`Assoc [ ("id", `String ""); ("username", `String "") ])
      with
      | Ok user -> user
      | Error msg -> failwith msg

    let rec of_yojson_impl ~(partial : bool) ?(author : User.t option)
        (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let id = json |> member "id" |> to_string in
        let channel_id =
          if partial then
            json |> member "channel_id" |> to_string_option
            |> Option.value ~default:""
          else json |> member "channel_id" |> to_string
        in
        let author =
          match author with
          | Some author -> author
          | None -> (
              match User.of_yojson (json |> member "author") with
              | Ok author -> author
              | Error msg ->
                  if partial then default_partial_author
                  else raise (Failure msg))
        in
        let content =
          if partial then
            json |> member "content" |> to_string_option
            |> Option.value ~default:""
          else json |> member "content" |> to_string
        in
        let attachments =
          match json |> member "attachments" with
          | `List l ->
              List.filter_map
                (fun a ->
                  match Attachment.of_yojson a with
                  | Ok attachment -> Some attachment
                  | Error _ -> None)
                l
          | _ -> []
        in
        let mentions =
          match json |> member "mentions" with
          | `List l ->
              List.filter_map
                (fun u ->
                  match User.of_yojson u with
                  | Ok user -> Some user
                  | Error _ -> None)
                l
          | _ -> []
        in
        let reactions =
          match json |> member "reactions" with
          | `List l ->
              List.filter_map
                (fun r ->
                  match Reaction.of_yojson ~channel_id ~message_id:id r with
                  | Ok reaction -> Some reaction
                  | Error _ -> None)
                l
          | _ -> []
        in
        let embeds =
          match json |> member "embeds" with
          | `List l ->
              List.filter_map
                (fun e ->
                  match Embed.of_yojson e with
                  | Ok embed -> Some embed
                  | Error _ -> None)
                l
          | _ -> []
        in
        let components =
          match json |> member "components" with
          | `List l ->
              List.filter_map
                (fun c ->
                  match Component.of_yojson c with
                  | Ok component -> Some component
                  | Error _ -> None)
                l
          | _ -> []
        in
        let sticker_items =
          match json |> member "sticker_items" with
          | `List l ->
              List.filter_map
                (fun s ->
                  match Sticker.of_yojson s with
                  | Ok sticker -> Some sticker
                  | Error _ -> None)
                l
          | _ -> []
        in
        let member_opt =
          match json |> member "member" with
          | `Null -> None
          | m -> (
              match Member.of_yojson_partial ~user:author m with
              | Ok member -> Some member
              | Error _ -> None)
        in
        let referenced_message =
          parse_opt
            (json |> member "referenced_message")
            (of_yojson_impl ~partial)
        in
        let reference =
          parse_opt (json |> member "message_reference") Reference.of_yojson
        in
        let call = parse_opt (json |> member "call") Call.of_yojson in
        let thread = parse_opt (json |> member "thread") Channel.of_yojson in
        let mention_channels =
          match json |> member "mention_channels" with
          | `List l ->
              List.filter_map
                (fun c ->
                  try
                    let open Yojson.Safe.Util in
                    Some
                      {
                        id = c |> member "id" |> to_string;
                        guild_id = c |> member "guild_id" |> to_string;
                        type_ =
                          c |> member "type" |> to_int_option
                          |> Option.value ~default:0;
                        name = c |> member "name" |> to_string;
                      }
                  with Type_error _ | Undefined _ -> None)
                l
          | _ -> []
        in
        let interaction =
          parse_opt
            (json |> member "interaction")
            (fun i ->
              let open Yojson.Safe.Util in
              try
                Ok
                  {
                    id = i |> member "id" |> to_string;
                    type_ =
                      i |> member "type" |> to_int_option
                      |> Option.value ~default:0;
                    name = i |> member "name" |> to_string;
                    user =
                      (match User.of_yojson (i |> member "user") with
                      | Ok user -> user
                      | Error msg -> raise (Failure msg));
                  }
              with
              | Type_error (msg, _) -> Error msg
              | Undefined (msg, _) -> Error msg
              | Failure msg -> Error msg)
        in
        let poll = parse_opt (json |> member "poll") Poll.of_yojson in
        let message_snapshots =
          match json |> member "message_snapshots" with
          | `List l ->
              List.filter_map
                (fun s ->
                  match of_yojson_impl ~partial (s |> member "message") with
                  | Ok message -> Some { message }
                  | Error _ -> None)
                l
          | _ -> []
        in
        let role_subscription_data =
          parse_opt
            (json |> member "role_subscription_data")
            Role_subscription_data.of_yojson
        in
        let activity =
          parse_opt (json |> member "activity") Message_activity.of_yojson
        in
        Ok
          {
            id;
            channel_id;
            content;
            author;
            guild_id = json |> member "guild_id" |> to_string_option;
            type_ =
              json |> member "type" |> to_int_option |> Option.value ~default:0;
            system =
              json |> member "system" |> to_bool_option
              |> Option.value ~default:false;
            pinned =
              json |> member "pinned" |> to_bool_option
              |> Option.value ~default:false;
            tts =
              json |> member "tts" |> to_bool_option
              |> Option.value ~default:false;
            timestamp = json |> member "timestamp" |> to_string_option;
            edited_timestamp =
              json |> member "edited_timestamp" |> to_string_option;
            attachments;
            mentions;
            reactions;
            embeds;
            components;
            sticker_items;
            member = member_opt;
            nonce = json |> member "nonce" |> to_string_option;
            webhook_id = json |> member "webhook_id" |> to_string_option;
            application_id = json |> member "application_id" |> to_string_option;
            flags =
              json |> member "flags" |> to_int_option |> Option.value ~default:0;
            position = json |> member "position" |> to_int_option;
            referenced_message;
            reference;
            call;
            thread;
            mention_everyone =
              json |> member "mention_everyone" |> to_bool_option
              |> Option.value ~default:false;
            mention_roles = string_list (json |> member "mention_roles");
            mention_channels;
            interaction;
            poll;
            message_snapshots;
            role_subscription_data;
            activity;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      of_yojson_impl ~partial:false json

    let of_yojson_partial ?(author : User.t option) (json : Yojson.Safe.t) :
        (t, string) result =
      of_yojson_impl ~partial:true ?author json

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok message -> message
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok message -> message
          | Error msg -> failwith (path ^ ": " ^ msg))

    let fetch (rest : Rest.t) ~(channel_id : string) ~(message_id : string) : t
        =
      let path = "/channels/" ^ channel_id ^ "/messages/" ^ message_id in
      let code, resp = Rest.request rest Rest.Get path in
      decode path resp

    let reply (rest : Rest.t) (m : t) ?nonce (content : string) : unit =
      let path = "/channels/" ^ m.channel_id ^ "/messages" in
      let body = message_body ~content ?nonce ~reply_to:m.id [] in
      ignore (Rest.request rest ~body Rest.Post path)

    let reply_file (rest : Rest.t) (m : t) ?timeout
        (upload : Attachment.Upload.t) : unit =
      let path = "/channels/" ^ m.channel_id ^ "/messages" in
      let body = message_body ~reply_to:m.id [ upload ] in
      let files = file_parts [ upload ] in
      ignore (Rest.request rest ~body ~files ?timeout Rest.Post path)

    let send_files (rest : Rest.t) (channel : Channel.t) ?content ?nonce ?tts
        ?embeds ?components ?allowed_mentions ?timeout
        (uploads : Attachment.Upload.t list) : t =
      let path = "/channels/" ^ Channel.id channel ^ "/messages" in
      let body =
        message_body ?content ?nonce ?tts ?embeds ?components ?allowed_mentions
          uploads
      in
      let code, resp =
        Rest.request rest ~body ~files:(file_parts uploads) ?timeout Rest.Post
          path
      in
      decode path resp

    let reply_files (rest : Rest.t) (m : t) ?content ?nonce ?tts ?embeds
        ?components ?allowed_mentions ?timeout
        (uploads : Attachment.Upload.t list) : t =
      let path = "/channels/" ^ m.channel_id ^ "/messages" in
      let body =
        message_body ?content ?nonce ?tts ?embeds ?components ?allowed_mentions
          ~reply_to:m.id uploads
      in
      let code, resp =
        Rest.request rest ~body ~files:(file_parts uploads) ?timeout Rest.Post
          path
      in
      decode path resp

    let edit (rest : Rest.t) (m : t) (content : string) : unit =
      let path = "/channels/" ^ m.channel_id ^ "/messages/" ^ m.id in
      let body =
        `Assoc [ ("content", `String content) ] |> Yojson.Safe.to_string
      in
      ignore (Rest.request rest ~body Rest.Patch path)

    let attachment_edit_json (attachment : Attachment.t) : Yojson.Safe.t option
        =
      match Attachment.id attachment with
      | None -> None
      | Some id ->
          Some
            (`Assoc
               ([ ("id", `String id) ]
               @ optional_string "description"
                   (Attachment.description attachment)
               @ optional_string "filename" (Some (Attachment.name attachment))
               ))

    let edit_payload (rest : Rest.t) (m : t) ?content ?embeds ?components
        ?allowed_mentions ?attachments ?flags () : t =
      let path = "/channels/" ^ m.channel_id ^ "/messages/" ^ m.id in
      let mentions =
        match allowed_mentions with
        | None -> []
        | Some mentions ->
            [ ("allowed_mentions", allowed_mentions_to_yojson mentions) ]
      in
      let attachment_fields =
        match attachments with
        | None -> []
        | Some attachments -> (
            let attachments =
              List.filter_map attachment_edit_json attachments
            in
            match attachments with
            | [] -> []
            | attachments -> [ ("attachments", `List attachments) ])
      in
      let body =
        `Assoc
          (optional_string "content" content
          @ optional_list "embeds" embeds embed_to_yojson
          @ optional_list "components" components Component.to_yojson
          @ mentions @ attachment_fields @ optional_int "flags" flags)
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      decode path resp

    let delete (rest : Rest.t) (m : t) : unit =
      let path = "/channels/" ^ m.channel_id ^ "/messages/" ^ m.id in
      ignore (Rest.request rest Rest.Delete path)

    let bulk_delete (rest : Rest.t) ~(channel_id : string)
        (message_ids : string list) : unit =
      if List.length message_ids > 100 then
        invalid_arg "Message.bulk_delete: at most 100 message ids";
      let path = "/channels/" ^ channel_id ^ "/messages/bulk-delete" in
      let body =
        `Assoc
          [ ("messages", `List (List.map (fun id -> `String id) message_ids)) ]
        |> Yojson.Safe.to_string
      in
      ignore (Rest.request rest ~body Rest.Post path)

    let crosspost (rest : Rest.t) (m : t) : t =
      let path =
        "/channels/" ^ m.channel_id ^ "/messages/" ^ m.id ^ "/crosspost"
      in
      let code, resp = Rest.request rest Rest.Post path in
      decode path resp

    let pins (rest : Rest.t) ~(channel_id : string) ?before ?limit () : t list =
      let params =
        (match before with Some v -> [ ("before", v) ] | None -> [])
        @
        match limit with
        | Some v -> [ ("limit", string_of_int v) ]
        | None -> []
      in
      let path = P_query.path ("/channels/" ^ channel_id ^ "/pins") params in
      let code, resp = Rest.request rest Rest.Get path in
      decode_list path resp

    let pin (rest : Rest.t) (m : t) : unit =
      let path = "/channels/" ^ m.channel_id ^ "/pins/" ^ m.id in
      ignore (Rest.request rest Rest.Put path)

    let unpin (rest : Rest.t) (m : t) : unit =
      let path = "/channels/" ^ m.channel_id ^ "/pins/" ^ m.id in
      ignore (Rest.request rest Rest.Delete path)

    let list (rest : Rest.t) ~channel_id ?before ?after ?around ?limit () :
        t list =
      let params =
        (match before with Some v -> [ ("before", v) ] | None -> [])
        @ (match after with Some v -> [ ("after", v) ] | None -> [])
        @ (match around with Some v -> [ ("around", v) ] | None -> [])
        @
        match limit with
        | Some v -> [ ("limit", string_of_int v) ]
        | None -> []
      in
      let path =
        P_query.path ("/channels/" ^ channel_id ^ "/messages") params
      in
      let code, resp = Rest.request rest Rest.Get path in
      decode_list path resp
  end :
    Message)
