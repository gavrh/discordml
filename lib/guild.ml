module type Guild = sig
  module Incidents_data : sig
    type t = {
      invites_disabled_until : string option;
      dms_disabled_until : string option;
      dm_spam_detected_at : string option;
      raid_detected_at : string option;
    }

    val invites_disabled_until : t -> string option
    val dms_disabled_until : t -> string option
    val dm_spam_detected_at : t -> string option
    val raid_detected_at : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  type t
  type verification_choice = { choice_label : string; choice_value : string }

  type verification_field = {
    field_type : int;
    label : string;
    required : bool;
    placeholder : string option;
    choices : verification_choice list;
  }

  type member_verification = {
    verification_enabled : bool;
    verification_description : string option;
    verification_form_fields : verification_field list;
    verification_version : string option;
  }

  type vanity = { vanity_code : string option; vanity_uses : int }

  type voice_region = {
    region_id : string;
    region_name : string;
    region_optimal : bool;
    region_deprecated : bool;
    region_custom : bool;
  }

  val id : t -> string
  val name : t -> string
  val icon : t -> string option
  val owner_id : t -> string option
  val application_id : t -> string option
  val unavailable : t -> bool
  val large : t -> bool
  val joined_timestamp : t -> string option
  val max_stage_video_channel_users : t -> int option
  val incidents_data : t -> Incidents_data.t option
  val member_count : t -> int option
  val channels : t -> Channel.t list
  val roles : t -> Role.t list
  val emojis : t -> Emoji.t list
  val stickers : t -> Sticker.t list
  val with_emojis : t -> Emoji.t list -> t
  val with_stickers : t -> Sticker.t list -> t
  val members : t -> Member.t list
  val description : t -> string option
  val splash : t -> string option
  val discovery_splash : t -> string option
  val features : t -> string list
  val banner : t -> string option
  val region : t -> string option
  val afk_channel_id : t -> string option
  val afk_timeout : t -> int
  val system_channel_id : t -> string option
  val system_channel_flags : t -> int
  val rules_channel_id : t -> string option
  val public_updates_channel_id : t -> string option
  val preferred_locale : t -> string option
  val verification_level : t -> int
  val default_message_notifications : t -> int
  val explicit_content_filter : t -> int
  val mfa_level : t -> int
  val premium_tier : t -> int
  val premium_subscription_count : t -> int option
  val nsfw_level : t -> int
  val vanity_url_code : t -> string option
  val widget_enabled : t -> bool
  val widget_channel_id : t -> string option
  val max_members : t -> int option
  val max_presences : t -> int option
  val max_video_channel_users : t -> int option
  val approximate_member_count : t -> int option
  val approximate_presence_count : t -> int option
  val premium_progress_bar_enabled : t -> bool
  val safety_alerts_channel_id : t -> string option
  val threads : t -> Channel.t list
  val presences : t -> Presence.t list
  val scheduled_events : t -> Guild_scheduled_event.t list
  val stage_instances : t -> Stage_instance.t list
  val welcome_screen : t -> Welcome_screen.t option
  val create : string -> t
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val merge : t -> Yojson.Safe.t -> (t, string) result
  val fetch : Rest.t -> string -> t

  val edit :
    Rest.t ->
    guild_id:string ->
    ?name:string ->
    ?verification_level:int ->
    ?default_message_notifications:int ->
    ?explicit_content_filter:int ->
    ?afk_channel_id:string option ->
    ?afk_timeout:int ->
    ?icon:string option ->
    ?splash:string option ->
    ?discovery_splash:string option ->
    ?banner:string option ->
    ?system_channel_id:string option ->
    ?system_channel_flags:int ->
    ?rules_channel_id:string option ->
    ?public_updates_channel_id:string option ->
    ?preferred_locale:string ->
    ?features:string list ->
    ?description:string option ->
    ?premium_progress_bar_enabled:bool ->
    ?safety_alerts_channel_id:string option ->
    ?reason:string ->
    unit ->
    t

  val edit_payload :
    ?name:string ->
    ?verification_level:int ->
    ?default_message_notifications:int ->
    ?explicit_content_filter:int ->
    ?afk_channel_id:string option ->
    ?afk_timeout:int ->
    ?icon:string option ->
    ?splash:string option ->
    ?discovery_splash:string option ->
    ?banner:string option ->
    ?system_channel_id:string option ->
    ?system_channel_flags:int ->
    ?rules_channel_id:string option ->
    ?public_updates_channel_id:string option ->
    ?preferred_locale:string ->
    ?features:string list ->
    ?description:string option ->
    ?premium_progress_bar_enabled:bool ->
    ?safety_alerts_channel_id:string option ->
    unit ->
    Yojson.Safe.t

  val invites :
    Rest.t ->
    guild_id:string ->
    ?with_counts:bool ->
    ?with_expiration:bool ->
    ?guild_scheduled_event_id:string ->
    unit ->
    Invite.t list

  val fetch_member_verification :
    Rest.t -> guild_id:string -> member_verification

  val edit_member_verification :
    Rest.t ->
    guild_id:string ->
    enabled:bool ->
    ?description:string ->
    ?form_fields:verification_field list ->
    unit ->
    member_verification

  val fetch_vanity_url : Rest.t -> guild_id:string -> vanity
  val voice_regions : Rest.t -> guild_id:string -> voice_region list
  val member_verification_enabled : member_verification -> bool
  val member_verification_description : member_verification -> string option

  val member_verification_form_fields :
    member_verification -> verification_field list

  val member_verification_version : member_verification -> string option
  val vanity_code : vanity -> string option
  val vanity_uses : vanity -> int
  val region_id : voice_region -> string
  val region_name : voice_region -> string
  val region_optimal : voice_region -> bool
  val region_deprecated : voice_region -> bool
  val region_custom : voice_region -> bool

  val member_verification_of_yojson :
    Yojson.Safe.t -> (member_verification, string) result

  val vanity_of_yojson : Yojson.Safe.t -> (vanity, string) result
  val voice_region_of_yojson : Yojson.Safe.t -> (voice_region, string) result
  val pp : Format.formatter -> t -> unit
  val show : t -> string
end

include (
  struct
    module Incidents_data = struct
      type t = {
        invites_disabled_until : string option;
        dms_disabled_until : string option;
        dm_spam_detected_at : string option;
        raid_detected_at : string option;
      }
      [@@deriving show, eq]

      let invites_disabled_until (d : t) : string option =
        d.invites_disabled_until

      let dms_disabled_until (d : t) : string option = d.dms_disabled_until
      let dm_spam_detected_at (d : t) : string option = d.dm_spam_detected_at
      let raid_detected_at (d : t) : string option = d.raid_detected_at

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              invites_disabled_until =
                json |> member "invites_disabled_until" |> to_string_option;
              dms_disabled_until =
                json |> member "dms_disabled_until" |> to_string_option;
              dm_spam_detected_at =
                json |> member "dm_spam_detected_at" |> to_string_option;
              raid_detected_at =
                json |> member "raid_detected_at" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    type t = {
      id : string;
      name : string;
      icon : string option;
      owner_id : string option;
      unavailable : bool;
      large : bool;
      application_id : string option;
      joined_timestamp : string option;
      max_stage_video_channel_users : int option;
      incidents_data : Incidents_data.t option;
      member_count : int option;
      channels : Channel.t list;
      roles : Role.t list;
      emojis : Emoji.t list;
      stickers : Sticker.t list;
      members : Member.t list;
      description : string option;
      splash : string option;
      discovery_splash : string option;
      features : string list;
      banner : string option;
      region : string option;
      afk_channel_id : string option;
      afk_timeout : int;
      system_channel_id : string option;
      system_channel_flags : int;
      rules_channel_id : string option;
      public_updates_channel_id : string option;
      preferred_locale : string option;
      verification_level : int;
      default_message_notifications : int;
      explicit_content_filter : int;
      mfa_level : int;
      premium_tier : int;
      premium_subscription_count : int option;
      nsfw_level : int;
      vanity_url_code : string option;
      widget_enabled : bool;
      widget_channel_id : string option;
      max_members : int option;
      max_presences : int option;
      max_video_channel_users : int option;
      approximate_member_count : int option;
      approximate_presence_count : int option;
      premium_progress_bar_enabled : bool;
      safety_alerts_channel_id : string option;
      threads : Channel.t list;
      presences : Presence.t list;
      scheduled_events : Guild_scheduled_event.t list;
      stage_instances : Stage_instance.t list;
      welcome_screen : Welcome_screen.t option;
    }
    [@@deriving show, eq]

    type verification_choice = { choice_label : string; choice_value : string }
    [@@deriving show, eq]

    type verification_field = {
      field_type : int;
      label : string;
      required : bool;
      placeholder : string option;
      choices : verification_choice list;
    }
    [@@deriving show, eq]

    type member_verification = {
      verification_enabled : bool;
      verification_description : string option;
      verification_form_fields : verification_field list;
      verification_version : string option;
    }
    [@@deriving show, eq]

    type vanity = { vanity_code : string option; vanity_uses : int }
    [@@deriving show, eq]

    type voice_region = {
      region_id : string;
      region_name : string;
      region_optimal : bool;
      region_deprecated : bool;
      region_custom : bool;
    }
    [@@deriving show, eq]

    let id (g : t) = g.id
    let name (g : t) = g.name
    let icon (g : t) = g.icon
    let owner_id (g : t) = g.owner_id
    let application_id (g : t) = g.application_id
    let unavailable (g : t) = g.unavailable
    let large (g : t) = g.large
    let joined_timestamp (g : t) = g.joined_timestamp
    let max_stage_video_channel_users (g : t) = g.max_stage_video_channel_users
    let incidents_data (g : t) = g.incidents_data
    let member_count (g : t) = g.member_count
    let channels (g : t) = g.channels
    let roles (g : t) = g.roles
    let emojis (g : t) = g.emojis
    let stickers (g : t) = g.stickers
    let with_emojis (g : t) (emojis : Emoji.t list) : t = { g with emojis }

    let with_stickers (g : t) (stickers : Sticker.t list) : t =
      { g with stickers }

    let members (g : t) = g.members
    let description (g : t) = g.description
    let splash (g : t) = g.splash
    let discovery_splash (g : t) = g.discovery_splash
    let features (g : t) = g.features
    let banner (g : t) = g.banner
    let region (g : t) = g.region
    let afk_channel_id (g : t) = g.afk_channel_id
    let afk_timeout (g : t) = g.afk_timeout
    let system_channel_id (g : t) = g.system_channel_id
    let system_channel_flags (g : t) = g.system_channel_flags
    let rules_channel_id (g : t) = g.rules_channel_id
    let public_updates_channel_id (g : t) = g.public_updates_channel_id
    let preferred_locale (g : t) = g.preferred_locale
    let verification_level (g : t) = g.verification_level
    let default_message_notifications (g : t) = g.default_message_notifications
    let explicit_content_filter (g : t) = g.explicit_content_filter
    let mfa_level (g : t) = g.mfa_level
    let premium_tier (g : t) = g.premium_tier
    let premium_subscription_count (g : t) = g.premium_subscription_count
    let nsfw_level (g : t) = g.nsfw_level
    let vanity_url_code (g : t) = g.vanity_url_code
    let widget_enabled (g : t) = g.widget_enabled
    let widget_channel_id (g : t) = g.widget_channel_id
    let max_members (g : t) = g.max_members
    let max_presences (g : t) = g.max_presences
    let max_video_channel_users (g : t) = g.max_video_channel_users
    let approximate_member_count (g : t) = g.approximate_member_count
    let approximate_presence_count (g : t) = g.approximate_presence_count
    let premium_progress_bar_enabled (g : t) = g.premium_progress_bar_enabled
    let safety_alerts_channel_id (g : t) = g.safety_alerts_channel_id
    let threads (g : t) = g.threads
    let presences (g : t) = g.presences
    let scheduled_events (g : t) = g.scheduled_events
    let stage_instances (g : t) = g.stage_instances
    let welcome_screen (g : t) = g.welcome_screen

    let member_verification_enabled (v : member_verification) : bool =
      v.verification_enabled

    let member_verification_description (v : member_verification) :
        string option =
      v.verification_description

    let member_verification_form_fields (v : member_verification) :
        verification_field list =
      v.verification_form_fields

    let member_verification_version (v : member_verification) : string option =
      v.verification_version

    let vanity_code (v : vanity) : string option = v.vanity_code
    let vanity_uses (v : vanity) : int = v.vanity_uses
    let region_id (r : voice_region) : string = r.region_id
    let region_name (r : voice_region) : string = r.region_name
    let region_optimal (r : voice_region) : bool = r.region_optimal
    let region_deprecated (r : voice_region) : bool = r.region_deprecated
    let region_custom (r : voice_region) : bool = r.region_custom

    let choice_of_yojson (json : Yojson.Safe.t) :
        (verification_choice, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            choice_label = json |> member "label" |> to_string;
            choice_value = json |> member "value" |> to_string;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let field_of_yojson (json : Yojson.Safe.t) :
        (verification_field, string) result =
      let open Yojson.Safe.Util in
      try
        let choices =
          match json |> member "choices" with
          | `List values ->
              List.map
                (fun value ->
                  match choice_of_yojson value with
                  | Ok choice -> choice
                  | Error msg -> raise (Failure msg))
                values
          | _ -> []
        in
        Ok
          {
            field_type =
              json |> member "field_type" |> to_int_option
              |> Option.value ~default:0;
            label = json |> member "label" |> to_string;
            required =
              json |> member "required" |> to_bool_option
              |> Option.value ~default:false;
            placeholder = json |> member "placeholder" |> to_string_option;
            choices;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let member_verification_of_yojson (json : Yojson.Safe.t) :
        (member_verification, string) result =
      let open Yojson.Safe.Util in
      try
        let form_fields =
          match json |> member "form_fields" with
          | `List values ->
              List.map
                (fun value ->
                  match field_of_yojson value with
                  | Ok field -> field
                  | Error msg -> raise (Failure msg))
                values
          | _ -> []
        in
        Ok
          {
            verification_enabled =
              json |> member "enabled" |> to_bool_option
              |> Option.value ~default:false;
            verification_description =
              json |> member "description" |> to_string_option;
            verification_form_fields = form_fields;
            verification_version = json |> member "version" |> to_string_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let vanity_of_yojson (json : Yojson.Safe.t) : (vanity, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            vanity_code = json |> member "code" |> to_string_option;
            vanity_uses =
              json |> member "uses" |> to_int_option |> Option.value ~default:0;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let voice_region_of_yojson (json : Yojson.Safe.t) :
        (voice_region, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            region_id = json |> member "id" |> to_string;
            region_name = json |> member "name" |> to_string;
            region_optimal =
              json |> member "optimal" |> to_bool_option
              |> Option.value ~default:false;
            region_deprecated =
              json |> member "deprecated" |> to_bool_option
              |> Option.value ~default:false;
            region_custom =
              json |> member "custom" |> to_bool_option
              |> Option.value ~default:false;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let create (i : string) : t =
      {
        id = i;
        name = "";
        icon = None;
        owner_id = None;
        unavailable = false;
        large = false;
        application_id = None;
        joined_timestamp = None;
        max_stage_video_channel_users = None;
        incidents_data = None;
        member_count = None;
        channels = [];
        roles = [];
        emojis = [];
        stickers = [];
        members = [];
        description = None;
        splash = None;
        discovery_splash = None;
        features = [];
        banner = None;
        region = None;
        afk_channel_id = None;
        afk_timeout = 0;
        system_channel_id = None;
        system_channel_flags = 0;
        rules_channel_id = None;
        public_updates_channel_id = None;
        preferred_locale = None;
        verification_level = 0;
        default_message_notifications = 0;
        explicit_content_filter = 0;
        mfa_level = 0;
        premium_tier = 0;
        premium_subscription_count = None;
        nsfw_level = 0;
        vanity_url_code = None;
        widget_enabled = false;
        widget_channel_id = None;
        max_members = None;
        max_presences = None;
        max_video_channel_users = None;
        approximate_member_count = None;
        approximate_presence_count = None;
        premium_progress_bar_enabled = false;
        safety_alerts_channel_id = None;
        threads = [];
        presences = [];
        scheduled_events = [];
        stage_instances = [];
        welcome_screen = None;
      }

    let parse_list (json : Yojson.Safe.t) (name : string)
        (f : Yojson.Safe.t -> ('a, string) result) : 'a list =
      match Yojson.Safe.Util.member name json with
      | `List l ->
          List.filter_map
            (fun item ->
              match f item with
              | Ok value -> Some value
              | Error msg ->
                  prerr_endline ("guild " ^ name ^ " decode failed: " ^ msg);
                  None)
            l
      | _ -> []

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let i name d =
          json |> member name |> to_int_option |> Option.value ~default:d
        in
        let b name d =
          json |> member name |> to_bool_option |> Option.value ~default:d
        in
        Ok
          {
            id = json |> member "id" |> to_string;
            name = json |> member "name" |> to_string;
            icon = json |> member "icon" |> to_string_option;
            owner_id = json |> member "owner_id" |> to_string_option;
            unavailable = b "unavailable" false;
            large = b "large" false;
            application_id = json |> member "application_id" |> to_string_option;
            joined_timestamp = json |> member "joined_at" |> to_string_option;
            max_stage_video_channel_users =
              json |> member "max_stage_video_channel_users" |> to_int_option;
            incidents_data =
              (match json |> member "incidents_data" with
              | `Null -> None
              | value -> (
                  match Incidents_data.of_yojson value with
                  | Ok data -> Some data
                  | Error msg -> raise (Failure msg)));
            member_count = json |> member "member_count" |> to_int_option;
            channels = parse_list json "channels" Channel.of_yojson;
            roles = parse_list json "roles" Role.of_yojson;
            emojis = parse_list json "emojis" Emoji.of_yojson;
            stickers = parse_list json "stickers" Sticker.of_yojson;
            members = parse_list json "members" Member.of_yojson;
            description = json |> member "description" |> to_string_option;
            splash = json |> member "splash" |> to_string_option;
            discovery_splash =
              json |> member "discovery_splash" |> to_string_option;
            features =
              (match json |> member "features" with
              | `List l ->
                  List.filter_map (function `String s -> Some s | _ -> None) l
              | _ -> []);
            banner = json |> member "banner" |> to_string_option;
            region = json |> member "region" |> to_string_option;
            afk_channel_id = json |> member "afk_channel_id" |> to_string_option;
            afk_timeout = i "afk_timeout" 0;
            system_channel_id =
              json |> member "system_channel_id" |> to_string_option;
            system_channel_flags = i "system_channel_flags" 0;
            rules_channel_id =
              json |> member "rules_channel_id" |> to_string_option;
            public_updates_channel_id =
              json |> member "public_updates_channel_id" |> to_string_option;
            preferred_locale =
              json |> member "preferred_locale" |> to_string_option;
            verification_level = i "verification_level" 0;
            default_message_notifications = i "default_message_notifications" 0;
            explicit_content_filter = i "explicit_content_filter" 0;
            mfa_level = i "mfa_level" 0;
            premium_tier = i "premium_tier" 0;
            premium_subscription_count =
              json |> member "premium_subscription_count" |> to_int_option;
            nsfw_level = i "nsfw_level" 0;
            vanity_url_code =
              json |> member "vanity_url_code" |> to_string_option;
            widget_enabled = b "widget_enabled" false;
            widget_channel_id =
              json |> member "widget_channel_id" |> to_string_option;
            max_members = json |> member "max_members" |> to_int_option;
            max_presences = json |> member "max_presences" |> to_int_option;
            max_video_channel_users =
              json |> member "max_video_channel_users" |> to_int_option;
            approximate_member_count =
              json |> member "approximate_member_count" |> to_int_option;
            approximate_presence_count =
              json |> member "approximate_presence_count" |> to_int_option;
            premium_progress_bar_enabled =
              b "premium_progress_bar_enabled" false;
            safety_alerts_channel_id =
              json |> member "safety_alerts_channel_id" |> to_string_option;
            threads = parse_list json "threads" Channel.of_yojson;
            presences = parse_list json "presences" Presence.of_yojson;
            scheduled_events =
              parse_list json "guild_scheduled_events"
                Guild_scheduled_event.of_yojson;
            stage_instances =
              parse_list json "stage_instances" Stage_instance.of_yojson;
            welcome_screen =
              (match json |> member "welcome_screen" with
              | `Null -> None
              | w -> (
                  match Welcome_screen.of_yojson w with
                  | Ok ws -> Some ws
                  | Error msg -> raise (Failure msg)));
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let merge (old : t) (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let present name =
          match json with
          | `Assoc fields -> List.mem_assoc name fields
          | _ -> false
        in
        let string_field name fallback =
          if present name then json |> member name |> to_string else fallback
        in
        let string_option_field name fallback =
          if present name then json |> member name |> to_string_option
          else fallback
        in
        let int_field name fallback =
          if present name then
            json |> member name |> to_int_option
            |> Option.value ~default:fallback
          else fallback
        in
        let int_option_field name fallback =
          if present name then json |> member name |> to_int_option
          else fallback
        in
        let bool_field name fallback =
          if present name then
            json |> member name |> to_bool_option
            |> Option.value ~default:fallback
          else fallback
        in
        let list_field name f fallback =
          if present name then parse_list json name f else fallback
        in
        let string_list_field name fallback =
          if present name then
            match json |> member name with
            | `List l ->
                List.filter_map (function `String s -> Some s | _ -> None) l
            | _ -> []
          else fallback
        in
        let welcome_screen_field fallback =
          if present "welcome_screen" then
            match json |> member "welcome_screen" with
            | `Null -> None
            | w -> (
                match Welcome_screen.of_yojson w with
                | Ok ws -> Some ws
                | Error msg -> raise (Failure msg))
          else fallback
        in
        Ok
          {
            id = string_field "id" old.id;
            name = string_field "name" old.name;
            icon = string_option_field "icon" old.icon;
            owner_id = string_option_field "owner_id" old.owner_id;
            unavailable = bool_field "unavailable" old.unavailable;
            large = bool_field "large" old.large;
            application_id =
              string_option_field "application_id" old.application_id;
            joined_timestamp =
              string_option_field "joined_at" old.joined_timestamp;
            max_stage_video_channel_users =
              int_option_field "max_stage_video_channel_users"
                old.max_stage_video_channel_users;
            incidents_data =
              (if present "incidents_data" then
                 match json |> member "incidents_data" with
                 | `Null -> None
                 | value -> (
                     match Incidents_data.of_yojson value with
                     | Ok data -> Some data
                     | Error msg -> raise (Failure msg))
               else old.incidents_data);
            member_count = int_option_field "member_count" old.member_count;
            channels = list_field "channels" Channel.of_yojson old.channels;
            roles = list_field "roles" Role.of_yojson old.roles;
            emojis = list_field "emojis" Emoji.of_yojson old.emojis;
            stickers = list_field "stickers" Sticker.of_yojson old.stickers;
            members = list_field "members" Member.of_yojson old.members;
            description = string_option_field "description" old.description;
            splash = string_option_field "splash" old.splash;
            discovery_splash =
              string_option_field "discovery_splash" old.discovery_splash;
            features = string_list_field "features" old.features;
            banner = string_option_field "banner" old.banner;
            region = string_option_field "region" old.region;
            afk_channel_id =
              string_option_field "afk_channel_id" old.afk_channel_id;
            afk_timeout = int_field "afk_timeout" old.afk_timeout;
            system_channel_id =
              string_option_field "system_channel_id" old.system_channel_id;
            system_channel_flags =
              int_field "system_channel_flags" old.system_channel_flags;
            rules_channel_id =
              string_option_field "rules_channel_id" old.rules_channel_id;
            public_updates_channel_id =
              string_option_field "public_updates_channel_id"
                old.public_updates_channel_id;
            preferred_locale =
              string_option_field "preferred_locale" old.preferred_locale;
            verification_level =
              int_field "verification_level" old.verification_level;
            default_message_notifications =
              int_field "default_message_notifications"
                old.default_message_notifications;
            explicit_content_filter =
              int_field "explicit_content_filter" old.explicit_content_filter;
            mfa_level = int_field "mfa_level" old.mfa_level;
            premium_tier = int_field "premium_tier" old.premium_tier;
            premium_subscription_count =
              int_option_field "premium_subscription_count"
                old.premium_subscription_count;
            nsfw_level = int_field "nsfw_level" old.nsfw_level;
            vanity_url_code =
              string_option_field "vanity_url_code" old.vanity_url_code;
            widget_enabled = bool_field "widget_enabled" old.widget_enabled;
            widget_channel_id =
              string_option_field "widget_channel_id" old.widget_channel_id;
            max_members = int_option_field "max_members" old.max_members;
            max_presences = int_option_field "max_presences" old.max_presences;
            max_video_channel_users =
              int_option_field "max_video_channel_users"
                old.max_video_channel_users;
            approximate_member_count =
              int_option_field "approximate_member_count"
                old.approximate_member_count;
            approximate_presence_count =
              int_option_field "approximate_presence_count"
                old.approximate_presence_count;
            premium_progress_bar_enabled =
              bool_field "premium_progress_bar_enabled"
                old.premium_progress_bar_enabled;
            safety_alerts_channel_id =
              string_option_field "safety_alerts_channel_id"
                old.safety_alerts_channel_id;
            threads = list_field "threads" Channel.of_yojson old.threads;
            presences = list_field "presences" Presence.of_yojson old.presences;
            scheduled_events =
              list_field "guild_scheduled_events"
                Guild_scheduled_event.of_yojson old.scheduled_events;
            stage_instances =
              list_field "stage_instances" Stage_instance.of_yojson
                old.stage_instances;
            welcome_screen = welcome_screen_field old.welcome_screen;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok g -> g
      | Error msg -> failwith (path ^ ": " ^ msg)

    let fetch (rest : Rest.t) (id : string) : t =
      let path = "/guilds/" ^ id in
      let code, resp = Rest.request rest Rest.Get path in
      decode path resp

    let decode_list (path : string) (resp : string)
        (f : Yojson.Safe.t -> ('a, string) result) : 'a list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match f json with
          | Ok value -> value
          | Error msg -> failwith (path ^ ": " ^ msg))

    let opt (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) =
      Option.map (fun v -> (name, f v)) value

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

    let edit_payload ?name ?verification_level ?default_message_notifications
        ?explicit_content_filter ?afk_channel_id ?afk_timeout ?icon ?splash
        ?discovery_splash ?banner ?system_channel_id ?system_channel_flags
        ?rules_channel_id ?public_updates_channel_id ?preferred_locale ?features
        ?description ?premium_progress_bar_enabled ?safety_alerts_channel_id ()
        : Yojson.Safe.t =
      `Assoc
        (optional "name" name (fun value -> `String value)
        @ optional "verification_level" verification_level (fun value ->
            `Int value)
        @ optional "default_message_notifications" default_message_notifications
            (fun value -> `Int value)
        @ optional "explicit_content_filter" explicit_content_filter
            (fun value -> `Int value)
        @ nullable_string "afk_channel_id" afk_channel_id
        @ optional "afk_timeout" afk_timeout (fun value -> `Int value)
        @ nullable_string "icon" icon
        @ nullable_string "splash" splash
        @ nullable_string "discovery_splash" discovery_splash
        @ nullable_string "banner" banner
        @ nullable_string "system_channel_id" system_channel_id
        @ optional "system_channel_flags" system_channel_flags (fun value ->
            `Int value)
        @ nullable_string "rules_channel_id" rules_channel_id
        @ nullable_string "public_updates_channel_id" public_updates_channel_id
        @ optional "preferred_locale" preferred_locale (fun value ->
            `String value)
        @ optional "features" features strings
        @ nullable_string "description" description
        @ optional "premium_progress_bar_enabled" premium_progress_bar_enabled
            (fun value -> `Bool value)
        @ nullable_string "safety_alerts_channel_id" safety_alerts_channel_id)

    let edit (rest : Rest.t) ~(guild_id : string) ?name ?verification_level
        ?default_message_notifications ?explicit_content_filter ?afk_channel_id
        ?afk_timeout ?icon ?splash ?discovery_splash ?banner ?system_channel_id
        ?system_channel_flags ?rules_channel_id ?public_updates_channel_id
        ?preferred_locale ?features ?description ?premium_progress_bar_enabled
        ?safety_alerts_channel_id ?reason () : t =
      let path = "/guilds/" ^ guild_id in
      let body =
        edit_payload ?name ?verification_level ?default_message_notifications
          ?explicit_content_filter ?afk_channel_id ?afk_timeout ?icon ?splash
          ?discovery_splash ?banner ?system_channel_id ?system_channel_flags
          ?rules_channel_id ?public_updates_channel_id ?preferred_locale
          ?features ?description ?premium_progress_bar_enabled
          ?safety_alerts_channel_id ()
        |> Yojson.Safe.to_string
      in
      let code, resp =
        Rest.request rest ~headers:(reason_headers reason) ~body Rest.Patch path
      in
      decode path resp

    let invites (rest : Rest.t) ~(guild_id : string) ?with_counts
        ?with_expiration ?guild_scheduled_event_id () : Invite.t list =
      let params =
        (match with_counts with
          | Some value -> [ ("with_counts", P_query.bool value) ]
          | None -> [])
        @ (match with_expiration with
          | Some value -> [ ("with_expiration", P_query.bool value) ]
          | None -> [])
        @
        match guild_scheduled_event_id with
        | Some value -> [ ("guild_scheduled_event_id", value) ]
        | None -> []
      in
      let path = P_query.path ("/guilds/" ^ guild_id ^ "/invites") params in
      let code, resp = Rest.request rest Rest.Get path in
      decode_list path resp Invite.of_yojson

    let fetch_member_verification (rest : Rest.t) ~(guild_id : string) :
        member_verification =
      let path = "/guilds/" ^ guild_id ^ "/member-verification" in
      let code, resp = Rest.request rest Rest.Get path in
      match member_verification_of_yojson (Yojson.Safe.from_string resp) with
      | Ok verification -> verification
      | Error msg -> failwith (path ^ ": " ^ msg)

    let choice_json (choice : verification_choice) : Yojson.Safe.t =
      `Assoc
        [
          ("label", `String choice.choice_label);
          ("value", `String choice.choice_value);
        ]

    let field_json (field : verification_field) : Yojson.Safe.t =
      `Assoc
        (("field_type", `Int field.field_type)
        :: ("label", `String field.label)
        :: ("required", `Bool field.required)
        :: List.filter_map
             (fun x -> x)
             [
               opt "placeholder" field.placeholder (fun v -> `String v);
               Option.map
                 (fun choices ->
                   ("choices", `List (List.map choice_json choices)))
                 (match field.choices with
                 | [] -> None
                 | choices -> Some choices);
             ])

    let edit_member_verification (rest : Rest.t) ~(guild_id : string)
        ~(enabled : bool) ?description
        ?(form_fields : verification_field list option) () : member_verification
        =
      let path = "/guilds/" ^ guild_id ^ "/member-verification" in
      let body =
        `Assoc
          (("enabled", `Bool enabled)
          :: List.filter_map
               (fun x -> x)
               [
                 opt "description" description (fun v -> `String v);
                 Option.map
                   (fun fields ->
                     ("form_fields", `List (List.map field_json fields)))
                   form_fields;
               ])
        |> Yojson.Safe.to_string
      in
      let code, resp = Rest.request rest ~body Rest.Patch path in
      match member_verification_of_yojson (Yojson.Safe.from_string resp) with
      | Ok verification -> verification
      | Error msg -> failwith (path ^ ": " ^ msg)

    let fetch_vanity_url (rest : Rest.t) ~(guild_id : string) : vanity =
      let path = "/guilds/" ^ guild_id ^ "/vanity-url" in
      let code, resp = Rest.request rest Rest.Get path in
      match vanity_of_yojson (Yojson.Safe.from_string resp) with
      | Ok vanity -> vanity
      | Error msg -> failwith (path ^ ": " ^ msg)

    let voice_regions (rest : Rest.t) ~(guild_id : string) : voice_region list =
      let path = "/guilds/" ^ guild_id ^ "/regions" in
      let code, resp = Rest.request rest Rest.Get path in
      decode_list path resp voice_region_of_yojson
  end :
    Guild)
