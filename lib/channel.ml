module type Overwrite = sig
  type t

  val id : t -> string
  val type_ : t -> int
  val allow : t -> Permission.t
  val deny : t -> Permission.t
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
end

module Overwrite : Overwrite = struct
  type t = {
    id : string;
    type_ : int;
    allow : Permission.t;
    deny : Permission.t;
  }
  [@@deriving show, eq]

  let id (o : t) : string = o.id
  let type_ (o : t) : int = o.type_
  let allow (o : t) : Permission.t = o.allow
  let deny (o : t) : Permission.t = o.deny

  let of_yojson (json : Yojson.Safe.t) : (t, string) result =
    let open Yojson.Safe.Util in
    try
      Ok
        {
          id = json |> member "id" |> to_string;
          type_ =
            json |> member "type" |> to_int_option |> Option.value ~default:0;
          allow = Permission.of_yojson (json |> member "allow");
          deny = Permission.of_yojson (json |> member "deny");
        }
    with
    | Type_error (msg, _) -> Error msg
    | Undefined (msg, _) -> Error msg
end

module type Channel = sig
  module Thread_metadata : sig
    type t = {
      archived : bool;
      auto_archive_duration : int;
      archive_timestamp : string option;
      locked : bool;
      invitable : bool option;
      create_timestamp : string option;
    }

    val archived : t -> bool
    val auto_archive_duration : t -> int
    val archive_timestamp : t -> string option
    val locked : t -> bool
    val invitable : t -> bool option
    val create_timestamp : t -> string option
    val of_yojson : Yojson.Safe.t -> (t, string) result
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
  end

  module Forum_tag : sig
    type t = {
      id : string;
      name : string;
      moderated : bool;
      emoji_id : string option;
      emoji_name : string option;
    }

    val id : t -> string
    val name : t -> string
    val moderated : t -> bool
    val emoji_id : t -> string option
    val emoji_name : t -> string option
    val of_yojson : Yojson.Safe.t -> (t, string) result
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
  end

  type t =
    | Text of text
    | Direct of direct
    | Voice of voice
    | Group of group
    | Category of category
    | News of news
    | Thread of thread
    | Stage of stage
    | Forum of forum
    | Media of media
    | Unknown of common
    | Partial of common

  and common = {
    id : string;
    type_ : int;
    guild_id : string option;
    name : string option;
    position : int option;
    permission_overwrites : Overwrite.t list;
    parent_id : string option;
    nsfw : bool;
    flags : int;
    permissions : Permission.t option;
  }

  and text = {
    common : common;
    topic : string option;
    last_message_id : string option;
    rate_limit_per_user : int option;
    default_auto_archive_duration : int option;
    default_thread_rate_limit_per_user : int option;
  }

  and direct = {
    common : common;
    last_message_id : string option;
    recipients : User.t list;
  }

  and voice = {
    common : common;
    bitrate : int;
    user_limit : int;
    rtc_region : string option;
    video_quality_mode : int;
  }

  and group = {
    common : common;
    last_message_id : string option;
    icon : string option;
    owner_id : string option;
    recipients : User.t list;
  }

  and category = { common : common }

  and news = {
    common : common;
    topic : string option;
    last_message_id : string option;
    default_auto_archive_duration : int option;
  }

  and thread = {
    common : common;
    owner_id : string option;
    thread_metadata : Thread_metadata.t;
    message_count : int;
    member_count : int;
    total_message_sent : int;
    applied_tags : string list;
    newly_created : bool option;
    last_message_id : string option;
    rate_limit_per_user : int option;
  }

  and stage = {
    common : common;
    bitrate : int;
    user_limit : int;
    rtc_region : string option;
    video_quality_mode : int;
  }

  and forum = {
    common : common;
    topic : string option;
    last_message_id : string option;
    rate_limit_per_user : int option;
    available_tags : Forum_tag.t list;
    default_reaction_emoji : Emoji.t option;
    default_sort_order : int option;
    default_forum_layout : int option;
    default_thread_rate_limit_per_user : int option;
  }

  and media = {
    common : common;
    topic : string option;
    last_message_id : string option;
    rate_limit_per_user : int option;
    available_tags : Forum_tag.t list;
    default_reaction_emoji : Emoji.t option;
    default_sort_order : int option;
    default_thread_rate_limit_per_user : int option;
  }

  val id : t -> string
  val type_ : t -> int
  val guild_id : t -> string option
  val name : t -> string option
  val position : t -> int option
  val permission_overwrites : t -> Overwrite.t list
  val parent_id : t -> string option
  val nsfw : t -> bool
  val flags : t -> int
  val permissions : t -> Permission.t option
  val create : string -> t
  val with_last_message_id : t -> string -> t
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val send : Rest.t -> t -> ?nonce:string -> string -> unit
  val send_file : Rest.t -> t -> Attachment.Upload.t -> unit
  val fetch : Rest.t -> string -> t
  val list : Rest.t -> guild_id:string -> t list

  val create_guild_channel :
    Rest.t ->
    guild_id:string ->
    name:string ->
    ?type_:int ->
    ?topic:string ->
    ?bitrate:int ->
    ?user_limit:int ->
    ?rate_limit_per_user:int ->
    ?position:int ->
    ?permission_overwrites:Overwrite.t list ->
    ?parent_id:string ->
    ?nsfw:bool ->
    ?rtc_region:string ->
    ?video_quality_mode:int ->
    ?default_auto_archive_duration:int ->
    ?default_thread_rate_limit_per_user:int ->
    ?available_tags:Forum_tag.t list ->
    ?default_reaction_emoji:Emoji.t ->
    ?default_sort_order:int ->
    ?default_forum_layout:int ->
    ?flags:int ->
    ?reason:string ->
    unit ->
    t

  val create_payload :
    name:string ->
    ?type_:int ->
    ?topic:string ->
    ?bitrate:int ->
    ?user_limit:int ->
    ?rate_limit_per_user:int ->
    ?position:int ->
    ?permission_overwrites:Overwrite.t list ->
    ?parent_id:string ->
    ?nsfw:bool ->
    ?rtc_region:string ->
    ?video_quality_mode:int ->
    ?default_auto_archive_duration:int ->
    ?default_thread_rate_limit_per_user:int ->
    ?available_tags:Forum_tag.t list ->
    ?default_reaction_emoji:Emoji.t ->
    ?default_sort_order:int ->
    ?default_forum_layout:int ->
    ?flags:int ->
    unit ->
    Yojson.Safe.t

  val edit :
    Rest.t ->
    t ->
    ?name:string ->
    ?type_:int ->
    ?position:int ->
    ?topic:string ->
    ?nsfw:bool ->
    ?rate_limit_per_user:int ->
    ?bitrate:int ->
    ?user_limit:int ->
    ?rtc_region:string ->
    ?video_quality_mode:int ->
    ?permission_overwrites:Overwrite.t list ->
    ?parent_id:string ->
    ?default_auto_archive_duration:int ->
    ?flags:int ->
    ?archived:bool ->
    ?auto_archive_duration:int ->
    ?locked:bool ->
    ?invitable:bool ->
    ?applied_tags:string list ->
    ?available_tags:Forum_tag.t list ->
    ?default_reaction_emoji:Emoji.t ->
    ?default_sort_order:int ->
    ?default_forum_layout:int ->
    ?default_thread_rate_limit_per_user:int ->
    ?reason:string ->
    unit ->
    t

  val edit_payload :
    ?name:string ->
    ?type_:int ->
    ?position:int ->
    ?topic:string ->
    ?nsfw:bool ->
    ?rate_limit_per_user:int ->
    ?bitrate:int ->
    ?user_limit:int ->
    ?rtc_region:string ->
    ?video_quality_mode:int ->
    ?permission_overwrites:Overwrite.t list ->
    ?parent_id:string ->
    ?default_auto_archive_duration:int ->
    ?flags:int ->
    ?archived:bool ->
    ?auto_archive_duration:int ->
    ?locked:bool ->
    ?invitable:bool ->
    ?applied_tags:string list ->
    ?available_tags:Forum_tag.t list ->
    ?default_reaction_emoji:Emoji.t ->
    ?default_sort_order:int ->
    ?default_forum_layout:int ->
    ?default_thread_rate_limit_per_user:int ->
    unit ->
    Yojson.Safe.t

  val delete : Rest.t -> t -> unit
  val delete_with_reason : Rest.t -> t -> reason:string -> unit -> unit

  type position_update = {
    update_channel_id : string;
    update_position : int;
    update_lock_permissions : bool option;
    update_parent_id : string option;
  }

  val update_positions :
    Rest.t ->
    guild_id:string ->
    position_update list ->
    ?reason:string ->
    unit ->
    unit

  val positions_payload : position_update list -> Yojson.Safe.t
  val create_overwrite : Rest.t -> t -> Overwrite.t -> t
  val edit_overwrite : Rest.t -> t -> Overwrite.t -> t
  val delete_overwrite : Rest.t -> t -> string -> unit
  val trigger_typing : Rest.t -> t -> unit
  val create_dm : Rest.t -> recipient_id:string -> t
  val create_group_dm : Rest.t -> access_tokens:string list -> t

  val add_group_dm_recipient :
    Rest.t -> channel_id:string -> user_id:string -> access_token:string -> unit

  val remove_group_dm_recipient :
    Rest.t -> channel_id:string -> user_id:string -> unit

  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string

  type thread_list = {
    threads : t list;
    members : Thread_member.t list;
    has_more : bool;
  }

  val threads : thread_list -> t list
  val members : thread_list -> Thread_member.t list
  val has_more : thread_list -> bool

  val start_thread_from_message :
    Rest.t ->
    channel_id:string ->
    message_id:string ->
    name:string ->
    ?auto_archive_duration:int ->
    ?rate_limit_per_user:int ->
    unit ->
    t

  val start_thread :
    Rest.t ->
    channel_id:string ->
    name:string ->
    ?type_:int ->
    ?auto_archive_duration:int ->
    ?invitable:bool ->
    ?rate_limit_per_user:int ->
    unit ->
    t

  val join_thread : Rest.t -> channel_id:string -> unit
  val leave_thread : Rest.t -> channel_id:string -> unit
  val add_thread_member : Rest.t -> channel_id:string -> user_id:string -> unit

  val remove_thread_member :
    Rest.t -> channel_id:string -> user_id:string -> unit

  val list_active_threads : Rest.t -> guild_id:string -> thread_list

  val list_public_archived_threads :
    Rest.t ->
    channel_id:string ->
    ?before:string ->
    ?limit:int ->
    unit ->
    thread_list

  val list_private_archived_threads :
    Rest.t ->
    channel_id:string ->
    ?before:string ->
    ?limit:int ->
    unit ->
    thread_list

  val list_thread_members :
    Rest.t ->
    channel_id:string ->
    ?with_member:bool ->
    ?after:string ->
    ?limit:int ->
    unit ->
    Thread_member.t list

  val fetch_thread_member :
    Rest.t ->
    channel_id:string ->
    user_id:string ->
    ?with_member:bool ->
    unit ->
    Thread_member.t
end

include (
  struct
    module Thread_metadata = struct
      type t = {
        archived : bool;
        auto_archive_duration : int;
        archive_timestamp : string option;
        locked : bool;
        invitable : bool option;
        create_timestamp : string option;
      }
      [@@deriving show, eq]

      let archived (t : t) : bool = t.archived
      let auto_archive_duration (t : t) : int = t.auto_archive_duration
      let archive_timestamp (t : t) : string option = t.archive_timestamp
      let locked (t : t) : bool = t.locked
      let invitable (t : t) : bool option = t.invitable
      let create_timestamp (t : t) : string option = t.create_timestamp

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              archived =
                json |> member "archived" |> to_bool_option
                |> Option.value ~default:false;
              auto_archive_duration =
                json
                |> member "auto_archive_duration"
                |> to_int_option |> Option.value ~default:0;
              archive_timestamp =
                json |> member "archive_timestamp" |> to_string_option;
              locked =
                json |> member "locked" |> to_bool_option
                |> Option.value ~default:false;
              invitable = json |> member "invitable" |> to_bool_option;
              create_timestamp =
                json |> member "create_timestamp" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Forum_tag = struct
      type t = {
        id : string;
        name : string;
        moderated : bool;
        emoji_id : string option;
        emoji_name : string option;
      }
      [@@deriving show, eq]

      let id (t : t) : string = t.id
      let name (t : t) : string = t.name
      let moderated (t : t) : bool = t.moderated
      let emoji_id (t : t) : string option = t.emoji_id
      let emoji_name (t : t) : string option = t.emoji_name

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              id = json |> member "id" |> to_string;
              name = json |> member "name" |> to_string;
              moderated =
                json |> member "moderated" |> to_bool_option
                |> Option.value ~default:false;
              emoji_id = json |> member "emoji_id" |> to_string_option;
              emoji_name = json |> member "emoji_name" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    type t =
      | Text of text
      | Direct of direct
      | Voice of voice
      | Group of group
      | Category of category
      | News of news
      | Thread of thread
      | Stage of stage
      | Forum of forum
      | Media of media
      | Unknown of common
      | Partial of common

    and common = {
      id : string;
      type_ : int;
      guild_id : string option;
      name : string option;
      position : int option;
      permission_overwrites : Overwrite.t list;
      parent_id : string option;
      nsfw : bool;
      flags : int;
      permissions : Permission.t option;
    }

    and text = {
      common : common;
      topic : string option;
      last_message_id : string option;
      rate_limit_per_user : int option;
      default_auto_archive_duration : int option;
      default_thread_rate_limit_per_user : int option;
    }

    and direct = {
      common : common;
      last_message_id : string option;
      recipients : User.t list;
    }

    and voice = {
      common : common;
      bitrate : int;
      user_limit : int;
      rtc_region : string option;
      video_quality_mode : int;
    }

    and group = {
      common : common;
      last_message_id : string option;
      icon : string option;
      owner_id : string option;
      recipients : User.t list;
    }

    and category = { common : common }

    and news = {
      common : common;
      topic : string option;
      last_message_id : string option;
      default_auto_archive_duration : int option;
    }

    and thread = {
      common : common;
      owner_id : string option;
      thread_metadata : Thread_metadata.t;
      message_count : int;
      member_count : int;
      total_message_sent : int;
      applied_tags : string list;
      newly_created : bool option;
      last_message_id : string option;
      rate_limit_per_user : int option;
    }

    and stage = {
      common : common;
      bitrate : int;
      user_limit : int;
      rtc_region : string option;
      video_quality_mode : int;
    }

    and forum = {
      common : common;
      topic : string option;
      last_message_id : string option;
      rate_limit_per_user : int option;
      available_tags : Forum_tag.t list;
      default_reaction_emoji : Emoji.t option;
      default_sort_order : int option;
      default_forum_layout : int option;
      default_thread_rate_limit_per_user : int option;
    }

    and media = {
      common : common;
      topic : string option;
      last_message_id : string option;
      rate_limit_per_user : int option;
      available_tags : Forum_tag.t list;
      default_reaction_emoji : Emoji.t option;
      default_sort_order : int option;
      default_thread_rate_limit_per_user : int option;
    }

    and thread_list = {
      threads : t list;
      members : Thread_member.t list;
      has_more : bool;
    }
    [@@deriving show, eq]

    type position_update = {
      update_channel_id : string;
      update_position : int;
      update_lock_permissions : bool option;
      update_parent_id : string option;
    }
    [@@deriving show, eq]

    let common_of : t -> common = function
      | Text c -> c.common
      | Direct c -> c.common
      | Voice c -> c.common
      | Group c -> c.common
      | Category c -> c.common
      | News c -> c.common
      | Thread c -> c.common
      | Stage c -> c.common
      | Forum c -> c.common
      | Media c -> c.common
      | Unknown c -> c
      | Partial c -> c

    let id (c : t) : string = (common_of c).id
    let type_ (c : t) : int = (common_of c).type_
    let guild_id (c : t) : string option = (common_of c).guild_id
    let name (c : t) : string option = (common_of c).name
    let position (c : t) : int option = (common_of c).position

    let permission_overwrites (c : t) : Overwrite.t list =
      (common_of c).permission_overwrites

    let parent_id (c : t) : string option = (common_of c).parent_id
    let nsfw (c : t) : bool = (common_of c).nsfw
    let flags (c : t) : int = (common_of c).flags
    let permissions (c : t) : Permission.t option = (common_of c).permissions
    let threads (l : thread_list) : t list = l.threads
    let members (l : thread_list) : Thread_member.t list = l.members
    let has_more (l : thread_list) : bool = l.has_more

    let empty_common (id : string) : common =
      {
        id;
        type_ = 0;
        guild_id = None;
        name = None;
        position = None;
        permission_overwrites = [];
        parent_id = None;
        nsfw = false;
        flags = 0;
        permissions = None;
      }

    let create (id : string) : t = Partial (empty_common id)

    let with_last_message_id (c : t) (last_message_id : string) : t =
      match c with
      | Text c -> Text { c with last_message_id = Some last_message_id }
      | Direct c -> Direct { c with last_message_id = Some last_message_id }
      | Group c -> Group { c with last_message_id = Some last_message_id }
      | News c -> News { c with last_message_id = Some last_message_id }
      | Thread c -> Thread { c with last_message_id = Some last_message_id }
      | Forum c -> Forum { c with last_message_id = Some last_message_id }
      | Media c -> Media { c with last_message_id = Some last_message_id }
      | Voice _ | Category _ | Stage _ | Unknown _ | Partial _ -> c

    let parse_overwrites (json : Yojson.Safe.t) : Overwrite.t list =
      match Yojson.Safe.Util.member "permission_overwrites" json with
      | `List l ->
          List.filter_map
            (fun o ->
              match Overwrite.of_yojson o with
              | Ok overwrite -> Some overwrite
              | Error _ -> None)
            l
      | _ -> []

    let parse_users (json : Yojson.Safe.t) : User.t list =
      match Yojson.Safe.Util.member "recipients" json with
      | `List l ->
          List.filter_map
            (fun u ->
              match User.of_yojson u with
              | Ok user -> Some user
              | Error _ -> None)
            l
      | _ -> []

    let parse_forum_tags (json : Yojson.Safe.t) : Forum_tag.t list =
      match Yojson.Safe.Util.member "available_tags" json with
      | `List l ->
          List.filter_map
            (fun t ->
              match Forum_tag.of_yojson t with
              | Ok tag -> Some tag
              | Error _ -> None)
            l
      | _ -> []

    let parse_reaction_emoji (json : Yojson.Safe.t) : Emoji.t option =
      match Yojson.Safe.Util.member "default_reaction_emoji" json with
      | `Null -> None
      | e -> (
          match Emoji.of_yojson e with
          | Ok emoji -> Some emoji
          | Error _ -> None)

    let parse_common (json : Yojson.Safe.t) : common =
      let open Yojson.Safe.Util in
      {
        id = json |> member "id" |> to_string;
        type_ =
          json |> member "type" |> to_int_option |> Option.value ~default:0;
        guild_id = json |> member "guild_id" |> to_string_option;
        name = json |> member "name" |> to_string_option;
        position = json |> member "position" |> to_int_option;
        permission_overwrites = parse_overwrites json;
        parent_id = json |> member "parent_id" |> to_string_option;
        nsfw =
          json |> member "nsfw" |> to_bool_option |> Option.value ~default:false;
        flags =
          json |> member "flags" |> to_int_option |> Option.value ~default:0;
        permissions =
          (match json |> member "permissions" with
          | `Null -> None
          | p -> Some (Permission.of_yojson p));
      }

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let c = parse_common json in
        let s name = json |> member name |> to_string_option in
        let i name = json |> member name |> to_int_option in
        let id name d =
          json |> member name |> to_int_option |> Option.value ~default:d
        in
        let string_list name =
          match json |> member name with
          | `List l ->
              List.filter_map (function `String v -> Some v | _ -> None) l
          | _ -> []
        in
        match c.type_ with
        | 0 ->
            Ok
              (Text
                 {
                   common = c;
                   topic = s "topic";
                   last_message_id = s "last_message_id";
                   rate_limit_per_user = i "rate_limit_per_user";
                   default_auto_archive_duration =
                     i "default_auto_archive_duration";
                   default_thread_rate_limit_per_user =
                     i "default_thread_rate_limit_per_user";
                 })
        | 1 ->
            Ok
              (Direct
                 {
                   common = c;
                   last_message_id = s "last_message_id";
                   recipients = parse_users json;
                 })
        | 2 ->
            Ok
              (Voice
                 {
                   common = c;
                   bitrate = id "bitrate" 0;
                   user_limit = id "user_limit" 0;
                   rtc_region = s "rtc_region";
                   video_quality_mode = id "video_quality_mode" 1;
                 })
        | 3 ->
            Ok
              (Group
                 {
                   common = c;
                   last_message_id = s "last_message_id";
                   icon = s "icon";
                   owner_id = s "owner_id";
                   recipients = parse_users json;
                 })
        | 4 -> Ok (Category { common = c })
        | 5 ->
            Ok
              (News
                 {
                   common = c;
                   topic = s "topic";
                   last_message_id = s "last_message_id";
                   default_auto_archive_duration =
                     i "default_auto_archive_duration";
                 })
        | 10 | 11 | 12 ->
            let thread_metadata =
              match json |> member "thread_metadata" with
              | `Null ->
                  {
                    Thread_metadata.archived = false;
                    auto_archive_duration = 0;
                    archive_timestamp = None;
                    locked = false;
                    invitable = None;
                    create_timestamp = None;
                  }
              | m -> (
                  match Thread_metadata.of_yojson m with
                  | Ok metadata -> metadata
                  | Error msg -> raise (Failure msg))
            in
            Ok
              (Thread
                 {
                   common = c;
                   owner_id = s "owner_id";
                   thread_metadata;
                   message_count = id "message_count" 0;
                   member_count = id "member_count" 0;
                   total_message_sent = id "total_message_sent" 0;
                   applied_tags = string_list "applied_tags";
                   newly_created =
                     json |> member "newly_created" |> to_bool_option;
                   last_message_id = s "last_message_id";
                   rate_limit_per_user = i "rate_limit_per_user";
                 })
        | 13 ->
            Ok
              (Stage
                 {
                   common = c;
                   bitrate = id "bitrate" 0;
                   user_limit = id "user_limit" 0;
                   rtc_region = s "rtc_region";
                   video_quality_mode = id "video_quality_mode" 1;
                 })
        | 15 ->
            Ok
              (Forum
                 {
                   common = c;
                   topic = s "topic";
                   last_message_id = s "last_message_id";
                   rate_limit_per_user = i "rate_limit_per_user";
                   available_tags = parse_forum_tags json;
                   default_reaction_emoji = parse_reaction_emoji json;
                   default_sort_order = i "default_sort_order";
                   default_forum_layout = i "default_forum_layout";
                   default_thread_rate_limit_per_user =
                     i "default_thread_rate_limit_per_user";
                 })
        | 16 ->
            Ok
              (Media
                 {
                   common = c;
                   topic = s "topic";
                   last_message_id = s "last_message_id";
                   rate_limit_per_user = i "rate_limit_per_user";
                   available_tags = parse_forum_tags json;
                   default_reaction_emoji = parse_reaction_emoji json;
                   default_sort_order = i "default_sort_order";
                   default_thread_rate_limit_per_user =
                     i "default_thread_rate_limit_per_user";
                 })
        | n -> Ok (Unknown { c with type_ = n })
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok c -> c
      | Error msg -> failwith (path ^ ": " ^ msg)

    let send (rest : Rest.t) (c : t) ?nonce (content : string) : unit =
      let path = "/channels/" ^ (common_of c).id ^ "/messages" in
      let body =
        `Assoc
          (("content", `String content)
          ::
          (match nonce with
          | Some nonce -> [ ("nonce", `String nonce) ]
          | None -> []))
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp)

    let send_file (rest : Rest.t) (c : t) (upload : Attachment.Upload.t) : unit
        =
      let path = "/channels/" ^ (common_of c).id ^ "/messages" in
      let body =
        `Assoc
          [
            ("attachments", `List [ Attachment.Upload.to_yojson ~id:"0" upload ]);
          ]
        |> Yojson.Safe.to_string
      in
      let files =
        [
          ( Attachment.Upload.name upload,
            Attachment.Upload.content upload,
            Attachment.Upload.content_type upload );
        ]
      in
      let code, resp = Rest.request rest ~body ~files Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp)

    let fetch (rest : Rest.t) (id : string) : t =
      let path = "/channels/" ^ id in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode path resp

    let thread_list_of_yojson (json : Yojson.Safe.t) : thread_list =
      let open Yojson.Safe.Util in
      let threads =
        match json |> member "threads" with
        | `List l ->
            List.map
              (fun item ->
                match of_yojson item with
                | Ok thread -> thread
                | Error msg -> failwith ("threads: " ^ msg))
              l
        | _ -> []
      in
      let members =
        match json |> member "members" with
        | `List l ->
            List.map
              (fun item ->
                match Thread_member.of_yojson item with
                | Ok member -> member
                | Error msg -> failwith ("members: " ^ msg))
              l
        | _ -> []
      in
      {
        threads;
        members;
        has_more =
          json |> member "has_more" |> to_bool_option
          |> Option.value ~default:false;
      }

    let thread_member_of_yojson (path : string) (resp : string) :
        Thread_member.t =
      match Thread_member.of_yojson (Yojson.Safe.from_string resp) with
      | Ok member -> member
      | Error msg -> failwith (path ^ ": " ^ msg)

    let thread_member_list_of_yojson (path : string) (resp : string) :
        Thread_member.t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match Thread_member.of_yojson json with
          | Ok member -> member
          | Error msg -> failwith (path ^ ": " ^ msg))

    let opt (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) =
      Option.map (fun v -> (name, f v)) value

    let optional_field (name : string) (encode : 'a -> Yojson.Safe.t) :
        'a option -> (string * Yojson.Safe.t) list = function
      | None -> []
      | Some value -> [ (name, encode value) ]

    let strings (values : string list) : Yojson.Safe.t =
      `List (List.map (fun value -> `String value) values)

    let default_reaction_emoji_to_yojson (emoji : Emoji.t) : Yojson.Safe.t =
      `Assoc
        (optional_field "emoji_id" (fun value -> `String value) (Emoji.id emoji)
        @ optional_field "emoji_name"
            (fun value -> `String value)
            (Emoji.name emoji))

    let overwrite_to_yojson (overwrite : Overwrite.t) : Yojson.Safe.t =
      `Assoc
        [
          ("id", `String (Overwrite.id overwrite));
          ("type", `Int (Overwrite.type_ overwrite));
          ("allow", `String (Permission.to_string (Overwrite.allow overwrite)));
          ("deny", `String (Permission.to_string (Overwrite.deny overwrite)));
        ]

    let forum_tag_to_yojson (tag : Forum_tag.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("id", `String (Forum_tag.id tag));
           ("name", `String (Forum_tag.name tag));
           ("moderated", `Bool (Forum_tag.moderated tag));
         ]
        @ optional_field "emoji_id"
            (fun value -> `String value)
            (Forum_tag.emoji_id tag)
        @ optional_field "emoji_name"
            (fun value -> `String value)
            (Forum_tag.emoji_name tag))

    let reason_headers (reason : string option) : (string * string) list =
      match reason with
      | None -> []
      | Some reason ->
          [ ("X-Audit-Log-Reason", Uri.pct_encode ~component:`Generic reason) ]

    let list (rest : Rest.t) ~(guild_id : string) : t list =
      let path = "/guilds/" ^ guild_id ^ "/channels" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok channel -> channel
          | Error msg -> failwith (path ^ ": " ^ msg))

    let create_payload ~(name : string) ?type_ ?topic ?bitrate ?user_limit
        ?rate_limit_per_user ?position ?permission_overwrites ?parent_id ?nsfw
        ?rtc_region ?video_quality_mode ?default_auto_archive_duration
        ?default_thread_rate_limit_per_user ?available_tags
        ?default_reaction_emoji ?default_sort_order ?default_forum_layout ?flags
        () : Yojson.Safe.t =
      `Assoc
        ([ ("name", `String name) ]
        @ optional_field "type" (fun value -> `Int value) type_
        @ optional_field "topic" (fun value -> `String value) topic
        @ optional_field "bitrate" (fun value -> `Int value) bitrate
        @ optional_field "user_limit" (fun value -> `Int value) user_limit
        @ optional_field "rate_limit_per_user"
            (fun value -> `Int value)
            rate_limit_per_user
        @ optional_field "position" (fun value -> `Int value) position
        @ optional_field "permission_overwrites"
            (fun values -> `List (List.map overwrite_to_yojson values))
            permission_overwrites
        @ optional_field "parent_id" (fun value -> `String value) parent_id
        @ optional_field "nsfw" (fun value -> `Bool value) nsfw
        @ optional_field "rtc_region" (fun value -> `String value) rtc_region
        @ optional_field "video_quality_mode"
            (fun value -> `Int value)
            video_quality_mode
        @ optional_field "default_auto_archive_duration"
            (fun value -> `Int value)
            default_auto_archive_duration
        @ optional_field "default_thread_rate_limit_per_user"
            (fun value -> `Int value)
            default_thread_rate_limit_per_user
        @ optional_field "available_tags"
            (fun values -> `List (List.map forum_tag_to_yojson values))
            available_tags
        @ optional_field "default_reaction_emoji"
            default_reaction_emoji_to_yojson default_reaction_emoji
        @ optional_field "default_sort_order"
            (fun value -> `Int value)
            default_sort_order
        @ optional_field "default_forum_layout"
            (fun value -> `Int value)
            default_forum_layout
        @ optional_field "flags" (fun value -> `Int value) flags)

    let create_guild_channel (rest : Rest.t) ~(guild_id : string)
        ~(name : string) ?type_ ?topic ?bitrate ?user_limit ?rate_limit_per_user
        ?position ?permission_overwrites ?parent_id ?nsfw ?rtc_region
        ?video_quality_mode ?default_auto_archive_duration
        ?default_thread_rate_limit_per_user ?available_tags
        ?default_reaction_emoji ?default_sort_order ?default_forum_layout ?flags
        ?reason () : t =
      let path = "/guilds/" ^ guild_id ^ "/channels" in
      let body =
        create_payload ~name ?type_ ?topic ?bitrate ?user_limit
          ?rate_limit_per_user ?position ?permission_overwrites ?parent_id ?nsfw
          ?rtc_region ?video_quality_mode ?default_auto_archive_duration
          ?default_thread_rate_limit_per_user ?available_tags
          ?default_reaction_emoji ?default_sort_order ?default_forum_layout
          ?flags ()
        |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Post path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let edit_payload ?name ?type_ ?position ?topic ?nsfw ?rate_limit_per_user
        ?bitrate ?user_limit ?rtc_region ?video_quality_mode
        ?permission_overwrites ?parent_id ?default_auto_archive_duration ?flags
        ?archived ?auto_archive_duration ?locked ?invitable ?applied_tags
        ?available_tags ?default_reaction_emoji ?default_sort_order
        ?default_forum_layout ?default_thread_rate_limit_per_user () :
        Yojson.Safe.t =
      `Assoc
        (optional_field "name" (fun value -> `String value) name
        @ optional_field "type" (fun value -> `Int value) type_
        @ optional_field "position" (fun value -> `Int value) position
        @ optional_field "topic" (fun value -> `String value) topic
        @ optional_field "nsfw" (fun value -> `Bool value) nsfw
        @ optional_field "rate_limit_per_user"
            (fun value -> `Int value)
            rate_limit_per_user
        @ optional_field "bitrate" (fun value -> `Int value) bitrate
        @ optional_field "user_limit" (fun value -> `Int value) user_limit
        @ optional_field "rtc_region" (fun value -> `String value) rtc_region
        @ optional_field "video_quality_mode"
            (fun value -> `Int value)
            video_quality_mode
        @ optional_field "permission_overwrites"
            (fun values -> `List (List.map overwrite_to_yojson values))
            permission_overwrites
        @ optional_field "parent_id" (fun value -> `String value) parent_id
        @ optional_field "default_auto_archive_duration"
            (fun value -> `Int value)
            default_auto_archive_duration
        @ optional_field "flags" (fun value -> `Int value) flags
        @ optional_field "archived" (fun value -> `Bool value) archived
        @ optional_field "auto_archive_duration"
            (fun value -> `Int value)
            auto_archive_duration
        @ optional_field "locked" (fun value -> `Bool value) locked
        @ optional_field "invitable" (fun value -> `Bool value) invitable
        @ optional_field "applied_tags" strings applied_tags
        @ optional_field "available_tags"
            (fun values -> `List (List.map forum_tag_to_yojson values))
            available_tags
        @ optional_field "default_reaction_emoji"
            default_reaction_emoji_to_yojson default_reaction_emoji
        @ optional_field "default_sort_order"
            (fun value -> `Int value)
            default_sort_order
        @ optional_field "default_forum_layout"
            (fun value -> `Int value)
            default_forum_layout
        @ optional_field "default_thread_rate_limit_per_user"
            (fun value -> `Int value)
            default_thread_rate_limit_per_user)

    let edit (rest : Rest.t) (c : t) ?name ?type_ ?position ?topic ?nsfw
        ?rate_limit_per_user ?bitrate ?user_limit ?rtc_region
        ?video_quality_mode ?permission_overwrites ?parent_id
        ?default_auto_archive_duration ?flags ?archived ?auto_archive_duration
        ?locked ?invitable ?applied_tags ?available_tags ?default_reaction_emoji
        ?default_sort_order ?default_forum_layout
        ?default_thread_rate_limit_per_user ?reason () : t =
      let path = "/channels/" ^ (common_of c).id in
      let body =
        edit_payload ?name ?type_ ?position ?topic ?nsfw ?rate_limit_per_user
          ?bitrate ?user_limit ?rtc_region ?video_quality_mode
          ?permission_overwrites ?parent_id ?default_auto_archive_duration
          ?flags ?archived ?auto_archive_duration ?locked ?invitable
          ?applied_tags ?available_tags ?default_reaction_emoji
          ?default_sort_order ?default_forum_layout
          ?default_thread_rate_limit_per_user ()
        |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Patch path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp);
      decode path resp

    let position_update_to_yojson (update : position_update) : Yojson.Safe.t =
      `Assoc
        ([
           ("id", `String update.update_channel_id);
           ("position", `Int update.update_position);
         ]
        @ optional_field "lock_permissions"
            (fun value -> `Bool value)
            update.update_lock_permissions
        @ optional_field "parent_id"
            (fun value -> `String value)
            update.update_parent_id)

    let positions_payload (updates : position_update list) : Yojson.Safe.t =
      `List (List.map position_update_to_yojson updates)

    let update_positions (rest : Rest.t) ~(guild_id : string)
        (updates : position_update list) ?reason () : unit =
      let path = "/guilds/" ^ guild_id ^ "/channels" in
      let body = positions_payload updates |> Yojson.Safe.to_string in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Patch path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path code resp)

    let delete_request (rest : Rest.t) (c : t) ?reason () : unit =
      let path = "/channels/" ^ (common_of c).id in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) Rest.Delete path
      in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let delete (rest : Rest.t) (c : t) : unit = delete_request rest c ()

    let delete_with_reason (rest : Rest.t) (c : t) ~(reason : string) () : unit
        =
      delete_request rest c ~reason ()

    let upsert_overwrite (rest : Rest.t) (c : t) (overwrite : Overwrite.t) : t =
      let path =
        "/channels/" ^ (common_of c).id ^ "/permissions/"
        ^ Overwrite.id overwrite
      in
      let body =
        `Assoc
          [
            ("type", `Int (Overwrite.type_ overwrite));
            ("allow", `String (Permission.to_string (Overwrite.allow overwrite)));
            ("deny", `String (Permission.to_string (Overwrite.deny overwrite)));
          ]
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Put path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp);
      decode path resp

    let create_overwrite (rest : Rest.t) (c : t) (overwrite : Overwrite.t) : t =
      upsert_overwrite rest c overwrite

    let edit_overwrite (rest : Rest.t) (c : t) (overwrite : Overwrite.t) : t =
      upsert_overwrite rest c overwrite

    let delete_overwrite (rest : Rest.t) (c : t) (overwrite_id : string) : unit
        =
      let path =
        "/channels/" ^ (common_of c).id ^ "/permissions/" ^ overwrite_id
      in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let trigger_typing (rest : Rest.t) (c : t) : unit =
      let path = "/channels/" ^ (common_of c).id ^ "/typing" in
      let code, resp = Rest.request rest Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp)

    let create_dm (rest : Rest.t) ~(recipient_id : string) : t =
      let path = "/users/@me/channels" in
      let body =
        `Assoc [ ("recipient_id", `String recipient_id) ]
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let create_group_dm (rest : Rest.t) ~(access_tokens : string list) : t =
      let path = "/users/@me/channels" in
      let body =
        `Assoc [ ("access_tokens", strings access_tokens) ]
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let add_group_dm_recipient (rest : Rest.t) ~(channel_id : string)
        ~(user_id : string) ~(access_token : string) : unit =
      let path = "/channels/" ^ channel_id ^ "/recipients/" ^ user_id in
      let body =
        `Assoc [ ("access_token", `String access_token) ]
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Put path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp)

    let remove_group_dm_recipient (rest : Rest.t) ~(channel_id : string)
        ~(user_id : string) : unit =
      let path = "/channels/" ^ channel_id ^ "/recipients/" ^ user_id in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let start_thread_from_message (rest : Rest.t) ~(channel_id : string)
        ~(message_id : string) ~(name : string) ?auto_archive_duration
        ?rate_limit_per_user () : t =
      let path =
        "/channels/" ^ channel_id ^ "/messages/" ^ message_id ^ "/threads"
      in
      let body =
        `Assoc
          (("name", `String name)
          :: List.filter_map
               (fun x -> x)
               [
                 opt "auto_archive_duration" auto_archive_duration (fun v ->
                     `Int v);
                 opt "rate_limit_per_user" rate_limit_per_user (fun v -> `Int v);
               ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let start_thread (rest : Rest.t) ~(channel_id : string) ~(name : string)
        ?type_ ?auto_archive_duration ?invitable ?rate_limit_per_user () : t =
      let path = "/channels/" ^ channel_id ^ "/threads" in
      let body =
        `Assoc
          (("name", `String name)
          :: List.filter_map
               (fun x -> x)
               [
                 opt "type" type_ (fun v -> `Int v);
                 opt "auto_archive_duration" auto_archive_duration (fun v ->
                     `Int v);
                 opt "invitable" invitable (fun v -> `Bool v);
                 opt "rate_limit_per_user" rate_limit_per_user (fun v -> `Int v);
               ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Post path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path code resp);
      decode path resp

    let join_thread (rest : Rest.t) ~(channel_id : string) : unit =
      let path = "/channels/" ^ channel_id ^ "/thread-members/@me" in
      let code, resp = Rest.request rest Rest.Put path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp)

    let leave_thread (rest : Rest.t) ~(channel_id : string) : unit =
      let path = "/channels/" ^ channel_id ^ "/thread-members/@me" in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let add_thread_member (rest : Rest.t) ~(channel_id : string)
        ~(user_id : string) : unit =
      let path = "/channels/" ^ channel_id ^ "/thread-members/" ^ user_id in
      let code, resp = Rest.request rest Rest.Put path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp)

    let remove_thread_member (rest : Rest.t) ~(channel_id : string)
        ~(user_id : string) : unit =
      let path = "/channels/" ^ channel_id ^ "/thread-members/" ^ user_id in
      let code, resp = Rest.request rest Rest.Delete path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path code resp)

    let list_active_threads (rest : Rest.t) ~(guild_id : string) : thread_list =
      let path = "/guilds/" ^ guild_id ^ "/threads/active" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      thread_list_of_yojson (Yojson.Safe.from_string resp)

    let list_archived_threads (rest : Rest.t) ~(channel_id : string)
        ~(visibility : string) ?before ?limit () : thread_list =
      let params =
        (match before with Some v -> [ ("before", v) ] | None -> [])
        @
        match limit with
        | Some v -> [ ("limit", string_of_int v) ]
        | None -> []
      in
      let path =
        P_query.path
          ("/channels/" ^ channel_id ^ "/threads/archived/" ^ visibility)
          params
      in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      thread_list_of_yojson (Yojson.Safe.from_string resp)

    let list_public_archived_threads (rest : Rest.t) ~(channel_id : string)
        ?before ?limit () : thread_list =
      list_archived_threads rest ~channel_id ~visibility:"public" ?before ?limit
        ()

    let list_private_archived_threads (rest : Rest.t) ~(channel_id : string)
        ?before ?limit () : thread_list =
      list_archived_threads rest ~channel_id ~visibility:"private" ?before
        ?limit ()

    let list_thread_members (rest : Rest.t) ~(channel_id : string) ?with_member
        ?after ?limit () : Thread_member.t list =
      let params =
        (match with_member with
          | Some v -> [ ("with_member", P_query.bool v) ]
          | None -> [])
        @ (match after with Some v -> [ ("after", v) ] | None -> [])
        @
        match limit with
        | Some v -> [ ("limit", string_of_int v) ]
        | None -> []
      in
      let path =
        P_query.path ("/channels/" ^ channel_id ^ "/thread-members") params
      in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      thread_member_list_of_yojson path resp

    let fetch_thread_member (rest : Rest.t) ~(channel_id : string)
        ~(user_id : string) ?with_member () : Thread_member.t =
      let params =
        match with_member with
        | Some v -> [ ("with_member", P_query.bool v) ]
        | None -> []
      in
      let path =
        P_query.path
          ("/channels/" ^ channel_id ^ "/thread-members/" ^ user_id)
          params
      in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      thread_member_of_yojson path resp
  end :
    Channel)
