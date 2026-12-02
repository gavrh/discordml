module type Component = sig
  type button_style =
    | Primary
    | Secondary
    | Success
    | Danger
    | Link
    | Premium
    | Unknown of int

  type text_input_style = Short | Paragraph | Unknown of int
  type default_value_type = User | Role | Channel | Unknown of string

  module Select_option : sig
    type t = {
      label : string;
      value : string;
      description : string option;
      emoji : Emoji.t option;
      default : bool;
    }

    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Default_value : sig
    type t = { id : string; type_ : default_value_type }

    val id : t -> string
    val type_ : t -> default_value_type
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Unfurled_media_item : sig
    type t = {
      url : string;
      proxy_url : string option;
      height : int option;
      width : int option;
      content_type : string option;
      attachment_id : string option;
    }

    val url : t -> string
    val proxy_url : t -> string option
    val height : t -> int option
    val width : t -> int option
    val content_type : t -> string option
    val attachment_id : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Media_gallery_item : sig
    type t = {
      media : Unfurled_media_item.t;
      description : string option;
      spoiler : bool;
    }

    val media : t -> Unfurled_media_item.t
    val description : t -> string option
    val spoiler : t -> bool
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Text_display : sig
    type t = { id : int option; content : string }

    val id : t -> int option
    val content : t -> string
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Thumbnail : sig
    type t = {
      id : int option;
      media : Unfurled_media_item.t;
      description : string option;
      spoiler : bool;
    }

    val id : t -> int option
    val media : t -> Unfurled_media_item.t
    val description : t -> string option
    val spoiler : t -> bool
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Media_gallery : sig
    type t = { id : int option; items : Media_gallery_item.t list }

    val id : t -> int option
    val items : t -> Media_gallery_item.t list
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module File : sig
    type t = {
      id : int option;
      file : Unfurled_media_item.t;
      spoiler : bool;
      name : string option;
      size : int option;
    }

    val id : t -> int option
    val file : t -> Unfurled_media_item.t
    val spoiler : t -> bool
    val name : t -> string option
    val size : t -> int option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Separator : sig
    type t = { id : int option; divider : bool; spacing : int }

    val id : t -> int option
    val divider : t -> bool
    val spacing : t -> int
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Button : sig
    type t = {
      style : button_style;
      label : string option;
      emoji : Emoji.t option;
      custom_id : string option;
      url : string option;
      disabled : bool;
      sku_id : string option;
    }

    val style : t -> button_style
    val label : t -> string option
    val emoji : t -> Emoji.t option
    val custom_id : t -> string option
    val url : t -> string option
    val disabled : t -> bool
    val sku_id : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Select : sig
    type t = {
      custom_id : string;
      options : Select_option.t list;
      placeholder : string option;
      min_values : int;
      max_values : int;
      disabled : bool;
      required : bool option;
      channel_types : int list;
      default_values : Default_value.t list;
    }

    val custom_id : t -> string
    val options : t -> Select_option.t list
    val placeholder : t -> string option
    val min_values : t -> int
    val max_values : t -> int
    val disabled : t -> bool
    val required : t -> bool option
    val channel_types : t -> int list
    val default_values : t -> Default_value.t list
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  module Text_input : sig
    type t = {
      custom_id : string;
      style : text_input_style;
      label : string;
      min_length : int option;
      max_length : int option;
      required : bool option;
      value : string option;
      placeholder : string option;
    }

    val custom_id : t -> string
    val style : t -> text_input_style
    val label : t -> string
    val min_length : t -> int option
    val max_length : t -> int option
    val required : t -> bool option
    val value : t -> string option
    val placeholder : t -> string option
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  type t =
    | Action_row of t list
    | Button of Button.t
    | String_select of Select.t
    | User_select of Select.t
    | Role_select of Select.t
    | Mentionable_select of Select.t
    | Channel_select of Select.t
    | Text_input of Text_input.t
    | Section of section
    | Text_display of Text_display.t
    | Thumbnail of Thumbnail.t
    | Media_gallery of Media_gallery.t
    | File of File.t
    | Separator of Separator.t
    | Container of container
    | Label of label
    | Unknown of int

  and section = { id : int option; components : t list; accessory : t option }

  and container = {
    id : int option;
    components : t list;
    accent_color : int option;
    spoiler : bool;
  }

  and label = {
    id : int option;
    label : string;
    description : string option;
    component : t;
  }

  val type_of : t -> int
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val to_yojson : t -> Yojson.Safe.t
end

include (
  struct
    type button_style =
      | Primary
      | Secondary
      | Success
      | Danger
      | Link
      | Premium
      | Unknown of int
    [@@deriving show, eq]

    let button_style_of_int = function
      | 1 -> Primary
      | 2 -> Secondary
      | 3 -> Success
      | 4 -> Danger
      | 5 -> Link
      | 6 -> Premium
      | n -> Unknown n

    type text_input_style = Short | Paragraph | Unknown of int
    [@@deriving show, eq]

    let text_input_style_of_int = function
      | 1 -> Short
      | 2 -> Paragraph
      | n -> Unknown n

    type default_value_type = User | Role | Channel | Unknown of string
    [@@deriving show, eq]

    let default_value_type_of_string = function
      | "user" -> User
      | "role" -> Role
      | "channel" -> Channel
      | s -> Unknown s

    module Select_option = struct
      type t = {
        label : string;
        value : string;
        description : string option;
        emoji : Emoji.t option;
        default : bool;
      }
      [@@deriving show, eq]

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let emoji =
            match json |> member "emoji" with
            | `Null -> None
            | e -> (
                match Emoji.of_yojson e with
                | Ok emoji -> Some emoji
                | Error msg -> raise (Failure msg))
          in
          Ok
            {
              label = json |> member "label" |> to_string;
              value = json |> member "value" |> to_string;
              description = json |> member "description" |> to_string_option;
              emoji;
              default =
                json |> member "default" |> to_bool_option
                |> Option.value ~default:false;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    module Default_value = struct
      type t = { id : string; type_ : default_value_type } [@@deriving show, eq]

      let id (t : t) : string = t.id
      let type_ (t : t) : default_value_type = t.type_

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              id = json |> member "id" |> to_string;
              type_ =
                default_value_type_of_string (json |> member "type" |> to_string);
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Unfurled_media_item = struct
      type t = {
        url : string;
        proxy_url : string option;
        height : int option;
        width : int option;
        content_type : string option;
        attachment_id : string option;
      }
      [@@deriving show, eq]

      let url (m : t) : string = m.url
      let proxy_url (m : t) : string option = m.proxy_url
      let height (m : t) : int option = m.height
      let width (m : t) : int option = m.width
      let content_type (m : t) : string option = m.content_type
      let attachment_id (m : t) : string option = m.attachment_id

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              url = json |> member "url" |> to_string;
              proxy_url = json |> member "proxy_url" |> to_string_option;
              height = json |> member "height" |> to_int_option;
              width = json |> member "width" |> to_int_option;
              content_type = json |> member "content_type" |> to_string_option;
              attachment_id = json |> member "attachment_id" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Media_gallery_item = struct
      type t = {
        media : Unfurled_media_item.t;
        description : string option;
        spoiler : bool;
      }
      [@@deriving show, eq]

      let media (m : t) : Unfurled_media_item.t = m.media
      let description (m : t) : string option = m.description
      let spoiler (m : t) : bool = m.spoiler

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let media =
            match Unfurled_media_item.of_yojson (json |> member "media") with
            | Ok media -> media
            | Error msg -> raise (Failure msg)
          in
          Ok
            {
              media;
              description = json |> member "description" |> to_string_option;
              spoiler =
                json |> member "spoiler" |> to_bool_option
                |> Option.value ~default:false;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    module Text_display = struct
      type t = { id : int option; content : string } [@@deriving show, eq]

      let id (t : t) : int option = t.id
      let content (t : t) : string = t.content

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              id = json |> member "id" |> to_int_option;
              content = json |> member "content" |> to_string;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Thumbnail = struct
      type t = {
        id : int option;
        media : Unfurled_media_item.t;
        description : string option;
        spoiler : bool;
      }
      [@@deriving show, eq]

      let id (t : t) : int option = t.id
      let media (t : t) : Unfurled_media_item.t = t.media
      let description (t : t) : string option = t.description
      let spoiler (t : t) : bool = t.spoiler

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let media =
            match Unfurled_media_item.of_yojson (json |> member "media") with
            | Ok media -> media
            | Error msg -> raise (Failure msg)
          in
          Ok
            {
              id = json |> member "id" |> to_int_option;
              media;
              description = json |> member "description" |> to_string_option;
              spoiler =
                json |> member "spoiler" |> to_bool_option
                |> Option.value ~default:false;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    module Media_gallery = struct
      type t = { id : int option; items : Media_gallery_item.t list }
      [@@deriving show, eq]

      let id (m : t) : int option = m.id
      let items (m : t) : Media_gallery_item.t list = m.items

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let items =
            match json |> member "items" with
            | `List values ->
                List.map
                  (fun value ->
                    match Media_gallery_item.of_yojson value with
                    | Ok item -> item
                    | Error msg -> raise (Failure msg))
                  values
            | _ -> []
          in
          Ok { id = json |> member "id" |> to_int_option; items }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    module File = struct
      type t = {
        id : int option;
        file : Unfurled_media_item.t;
        spoiler : bool;
        name : string option;
        size : int option;
      }
      [@@deriving show, eq]

      let id (f : t) : int option = f.id
      let file (f : t) : Unfurled_media_item.t = f.file
      let spoiler (f : t) : bool = f.spoiler
      let name (f : t) : string option = f.name
      let size (f : t) : int option = f.size

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let file =
            match Unfurled_media_item.of_yojson (json |> member "file") with
            | Ok file -> file
            | Error msg -> raise (Failure msg)
          in
          Ok
            {
              id = json |> member "id" |> to_int_option;
              file;
              spoiler =
                json |> member "spoiler" |> to_bool_option
                |> Option.value ~default:false;
              name = json |> member "name" |> to_string_option;
              size = json |> member "size" |> to_int_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    module Separator = struct
      type t = { id : int option; divider : bool; spacing : int }
      [@@deriving show, eq]

      let id (s : t) : int option = s.id
      let divider (s : t) : bool = s.divider
      let spacing (s : t) : int = s.spacing

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              id = json |> member "id" |> to_int_option;
              divider =
                json |> member "divider" |> to_bool_option
                |> Option.value ~default:true;
              spacing =
                json |> member "spacing" |> to_int_option
                |> Option.value ~default:1;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    module Button = struct
      type t = {
        style : button_style;
        label : string option;
        emoji : Emoji.t option;
        custom_id : string option;
        url : string option;
        disabled : bool;
        sku_id : string option;
      }
      [@@deriving show, eq]

      let style (t : t) : button_style = t.style
      let label (t : t) : string option = t.label
      let emoji (t : t) : Emoji.t option = t.emoji
      let custom_id (t : t) : string option = t.custom_id
      let url (t : t) : string option = t.url
      let disabled (t : t) : bool = t.disabled
      let sku_id (t : t) : string option = t.sku_id

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let emoji =
            match json |> member "emoji" with
            | `Null -> None
            | e -> (
                match Emoji.of_yojson e with
                | Ok emoji -> Some emoji
                | Error msg -> raise (Failure msg))
          in
          Ok
            {
              style =
                button_style_of_int
                  (json |> member "style" |> to_int_option
                 |> Option.value ~default:0);
              label = json |> member "label" |> to_string_option;
              emoji;
              custom_id = json |> member "custom_id" |> to_string_option;
              url = json |> member "url" |> to_string_option;
              disabled =
                json |> member "disabled" |> to_bool_option
                |> Option.value ~default:false;
              sku_id = json |> member "sku_id" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    module Select = struct
      type t = {
        custom_id : string;
        options : Select_option.t list;
        placeholder : string option;
        min_values : int;
        max_values : int;
        disabled : bool;
        required : bool option;
        channel_types : int list;
        default_values : Default_value.t list;
      }
      [@@deriving show, eq]

      let custom_id (t : t) : string = t.custom_id
      let options (t : t) : Select_option.t list = t.options
      let placeholder (t : t) : string option = t.placeholder
      let min_values (t : t) : int = t.min_values
      let max_values (t : t) : int = t.max_values
      let disabled (t : t) : bool = t.disabled
      let required (t : t) : bool option = t.required
      let channel_types (t : t) : int list = t.channel_types
      let default_values (t : t) : Default_value.t list = t.default_values

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          let options =
            match json |> member "options" with
            | `List l ->
                List.map
                  (fun o ->
                    match Select_option.of_yojson o with
                    | Ok option -> option
                    | Error msg -> raise (Failure msg))
                  l
            | _ -> []
          in
          let default_values =
            match json |> member "default_values" with
            | `List l ->
                List.map
                  (fun v ->
                    match Default_value.of_yojson v with
                    | Ok value -> value
                    | Error msg -> raise (Failure msg))
                  l
            | _ -> []
          in
          let channel_types =
            match json |> member "channel_types" with
            | `List l ->
                List.filter_map (function `Int n -> Some n | _ -> None) l
            | _ -> []
          in
          Ok
            {
              custom_id = json |> member "custom_id" |> to_string;
              options;
              placeholder = json |> member "placeholder" |> to_string_option;
              min_values =
                json |> member "min_values" |> to_int_option
                |> Option.value ~default:1;
              max_values =
                json |> member "max_values" |> to_int_option
                |> Option.value ~default:1;
              disabled =
                json |> member "disabled" |> to_bool_option
                |> Option.value ~default:false;
              required = json |> member "required" |> to_bool_option;
              channel_types;
              default_values;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    module Text_input = struct
      type t = {
        custom_id : string;
        style : text_input_style;
        label : string;
        min_length : int option;
        max_length : int option;
        required : bool option;
        value : string option;
        placeholder : string option;
      }
      [@@deriving show, eq]

      let custom_id (t : t) : string = t.custom_id
      let style (t : t) : text_input_style = t.style
      let label (t : t) : string = t.label
      let min_length (t : t) : int option = t.min_length
      let max_length (t : t) : int option = t.max_length
      let required (t : t) : bool option = t.required
      let value (t : t) : string option = t.value
      let placeholder (t : t) : string option = t.placeholder

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              custom_id = json |> member "custom_id" |> to_string;
              style =
                text_input_style_of_int
                  (json |> member "style" |> to_int_option
                 |> Option.value ~default:0);
              label = json |> member "label" |> to_string;
              min_length = json |> member "min_length" |> to_int_option;
              max_length = json |> member "max_length" |> to_int_option;
              required = json |> member "required" |> to_bool_option;
              value = json |> member "value" |> to_string_option;
              placeholder = json |> member "placeholder" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    type t =
      | Action_row of t list
      | Button of Button.t
      | String_select of Select.t
      | User_select of Select.t
      | Role_select of Select.t
      | Mentionable_select of Select.t
      | Channel_select of Select.t
      | Text_input of Text_input.t
      | Section of section
      | Text_display of Text_display.t
      | Thumbnail of Thumbnail.t
      | Media_gallery of Media_gallery.t
      | File of File.t
      | Separator of Separator.t
      | Container of container
      | Label of label
      | Unknown of int

    and section = { id : int option; components : t list; accessory : t option }

    and container = {
      id : int option;
      components : t list;
      accent_color : int option;
      spoiler : bool;
    }

    and label = {
      id : int option;
      label : string;
      description : string option;
      component : t;
    }
    [@@deriving show, eq]

    let type_of = function
      | Action_row _ -> 1
      | Button _ -> 2
      | String_select _ -> 3
      | Text_input _ -> 4
      | User_select _ -> 5
      | Role_select _ -> 6
      | Mentionable_select _ -> 7
      | Channel_select _ -> 8
      | Section _ -> 9
      | Text_display _ -> 10
      | Thumbnail _ -> 11
      | Media_gallery _ -> 12
      | File _ -> 13
      | Separator _ -> 14
      | Container _ -> 17
      | Label _ -> 18
      | Unknown n -> n

    let rec of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let type_ =
          json |> member "type" |> to_int_option |> Option.value ~default:0
        in
        match type_ with
        | 1 ->
            let components =
              match json |> member "components" with
              | `List l ->
                  List.map
                    (fun c ->
                      match of_yojson c with
                      | Ok component -> component
                      | Error msg -> raise (Failure msg))
                    l
              | _ -> []
            in
            Ok (Action_row components)
        | 2 -> (
            match Button.of_yojson json with
            | Ok button -> Ok (Button button)
            | Error msg -> Error msg)
        | 3 -> (
            match Select.of_yojson json with
            | Ok select -> Ok (String_select select)
            | Error msg -> Error msg)
        | 4 -> (
            match Text_input.of_yojson json with
            | Ok input -> Ok (Text_input input)
            | Error msg -> Error msg)
        | 5 -> (
            match Select.of_yojson json with
            | Ok select -> Ok (User_select select)
            | Error msg -> Error msg)
        | 6 -> (
            match Select.of_yojson json with
            | Ok select -> Ok (Role_select select)
            | Error msg -> Error msg)
        | 7 -> (
            match Select.of_yojson json with
            | Ok select -> Ok (Mentionable_select select)
            | Error msg -> Error msg)
        | 8 -> (
            match Select.of_yojson json with
            | Ok select -> Ok (Channel_select select)
            | Error msg -> Error msg)
        | 9 ->
            let components =
              match json |> member "components" with
              | `List values ->
                  List.map
                    (fun value ->
                      match of_yojson value with
                      | Ok component -> component
                      | Error msg -> raise (Failure msg))
                    values
              | _ -> []
            in
            let accessory =
              match json |> member "accessory" with
              | `Null -> None
              | value -> (
                  match of_yojson value with
                  | Ok component -> Some component
                  | Error msg -> raise (Failure msg))
            in
            Ok
              (Section
                 {
                   id = json |> member "id" |> to_int_option;
                   components;
                   accessory;
                 })
        | 10 -> (
            match Text_display.of_yojson json with
            | Ok display -> Ok (Text_display display)
            | Error msg -> Error msg)
        | 11 -> (
            match Thumbnail.of_yojson json with
            | Ok thumbnail -> Ok (Thumbnail thumbnail)
            | Error msg -> Error msg)
        | 12 -> (
            match Media_gallery.of_yojson json with
            | Ok gallery -> Ok (Media_gallery gallery)
            | Error msg -> Error msg)
        | 13 -> (
            match File.of_yojson json with
            | Ok file -> Ok (File file)
            | Error msg -> Error msg)
        | 14 -> (
            match Separator.of_yojson json with
            | Ok separator -> Ok (Separator separator)
            | Error msg -> Error msg)
        | 17 ->
            let components =
              match json |> member "components" with
              | `List values ->
                  List.map
                    (fun value ->
                      match of_yojson value with
                      | Ok component -> component
                      | Error msg -> raise (Failure msg))
                    values
              | _ -> []
            in
            Ok
              (Container
                 {
                   id = json |> member "id" |> to_int_option;
                   components;
                   accent_color = json |> member "accent_color" |> to_int_option;
                   spoiler =
                     json |> member "spoiler" |> to_bool_option
                     |> Option.value ~default:false;
                 })
        | 18 ->
            let component =
              match of_yojson (json |> member "component") with
              | Ok component -> component
              | Error msg -> raise (Failure msg)
            in
            Ok
              (Label
                 {
                   id = json |> member "id" |> to_int_option;
                   label = json |> member "label" |> to_string;
                   description =
                     json |> member "description" |> to_string_option;
                   component;
                 })
        | n -> Ok (Unknown n)
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let optional_string (key : string) (value : string option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `String value) ]

    let optional_int (key : string) (value : int option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `Int value) ]

    let optional_bool (key : string) (value : bool option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `Bool value) ]

    let optional_nonempty_list (key : string) (value : Yojson.Safe.t list) :
        (string * Yojson.Safe.t) list =
      match value with [] -> [] | value -> [ (key, `List value) ]

    let button_style_to_int = function
      | Primary -> 1
      | Secondary -> 2
      | Success -> 3
      | Danger -> 4
      | Link -> 5
      | Premium -> 6
      | Unknown style -> style

    let text_input_style_to_int = function
      | Short -> 1
      | Paragraph -> 2
      | Unknown style -> style

    let default_value_type_to_string = function
      | User -> "user"
      | Role -> "role"
      | Channel -> "channel"
      | Unknown value_type -> value_type

    let emoji_to_yojson (emoji : Emoji.t) : Yojson.Safe.t =
      `Assoc
        (optional_string "id" (Emoji.id emoji)
        @ optional_string "name" (Emoji.name emoji)
        @ optional_bool "animated"
            (if Emoji.animated emoji then Some true else None))

    let select_option_to_yojson (option : Select_option.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("label", `String option.label);
           ("value", `String option.value);
           ("default", `Bool option.default);
         ]
        @ optional_string "description" option.description
        @
        match option.emoji with
        | None -> []
        | Some emoji -> [ ("emoji", emoji_to_yojson emoji) ])

    let default_value_to_yojson (value : Default_value.t) : Yojson.Safe.t =
      `Assoc
        [
          ("id", `String value.id);
          ("type", `String (default_value_type_to_string value.type_));
        ]

    let select_to_yojson (select : Select.t) (type_ : int) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int type_); ("custom_id", `String (Select.custom_id select));
         ]
        @ optional_nonempty_list "options"
            (List.map select_option_to_yojson (Select.options select))
        @ optional_string "placeholder" (Select.placeholder select)
        @ [
            ("min_values", `Int (Select.min_values select));
            ("max_values", `Int (Select.max_values select));
            ("disabled", `Bool (Select.disabled select));
          ]
        @ optional_bool "required" (Select.required select)
        @ optional_nonempty_list "channel_types"
            (List.map
               (fun channel_type -> `Int channel_type)
               (Select.channel_types select))
        @ optional_nonempty_list "default_values"
            (List.map default_value_to_yojson (Select.default_values select)))

    let button_to_yojson (button : Button.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 2);
           ("style", `Int (button_style_to_int (Button.style button)));
           ("disabled", `Bool (Button.disabled button));
         ]
        @ optional_string "label" (Button.label button)
        @ optional_string "custom_id" (Button.custom_id button)
        @ optional_string "url" (Button.url button)
        @ optional_string "sku_id" (Button.sku_id button)
        @
        match Button.emoji button with
        | None -> []
        | Some emoji -> [ ("emoji", emoji_to_yojson emoji) ])

    let text_input_to_yojson (input : Text_input.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 4);
           ("custom_id", `String (Text_input.custom_id input));
           ("style", `Int (text_input_style_to_int (Text_input.style input)));
           ("label", `String (Text_input.label input));
         ]
        @ optional_int "min_length" (Text_input.min_length input)
        @ optional_int "max_length" (Text_input.max_length input)
        @ optional_bool "required" (Text_input.required input)
        @ optional_string "value" (Text_input.value input)
        @ optional_string "placeholder" (Text_input.placeholder input))

    let unfurled_media_item_to_yojson (media : Unfurled_media_item.t) :
        Yojson.Safe.t =
      `Assoc
        ([ ("url", `String (Unfurled_media_item.url media)) ]
        @ optional_string "proxy_url" (Unfurled_media_item.proxy_url media)
        @ optional_int "height" (Unfurled_media_item.height media)
        @ optional_int "width" (Unfurled_media_item.width media)
        @ optional_string "content_type"
            (Unfurled_media_item.content_type media)
        @ optional_string "attachment_id"
            (Unfurled_media_item.attachment_id media))

    let media_gallery_item_to_yojson (item : Media_gallery_item.t) :
        Yojson.Safe.t =
      `Assoc
        ([
           ( "media",
             unfurled_media_item_to_yojson (Media_gallery_item.media item) );
           ("spoiler", `Bool (Media_gallery_item.spoiler item));
         ]
        @ optional_string "description" (Media_gallery_item.description item))

    let text_display_to_yojson (display : Text_display.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 10); ("content", `String (Text_display.content display));
         ]
        @ optional_int "id" (Text_display.id display))

    let thumbnail_to_yojson (thumbnail : Thumbnail.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 11);
           ("media", unfurled_media_item_to_yojson (Thumbnail.media thumbnail));
           ("spoiler", `Bool (Thumbnail.spoiler thumbnail));
         ]
        @ optional_int "id" (Thumbnail.id thumbnail)
        @ optional_string "description" (Thumbnail.description thumbnail))

    let media_gallery_to_yojson (gallery : Media_gallery.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 12);
           ( "items",
             `List
               (List.map media_gallery_item_to_yojson
                  (Media_gallery.items gallery)) );
         ]
        @ optional_int "id" (Media_gallery.id gallery))

    let file_to_yojson (file : File.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 13);
           ("file", unfurled_media_item_to_yojson (File.file file));
           ("spoiler", `Bool (File.spoiler file));
         ]
        @ optional_int "id" (File.id file)
        @ optional_string "name" (File.name file)
        @ optional_int "size" (File.size file))

    let separator_to_yojson (separator : Separator.t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 14);
           ("divider", `Bool (Separator.divider separator));
           ("spacing", `Int (Separator.spacing separator));
         ]
        @ optional_int "id" (Separator.id separator))

    let rec section_to_yojson (value : section) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 9);
           ("components", `List (List.map to_yojson value.components));
         ]
        @ optional_int "id" value.id
        @
        match value.accessory with
        | None -> []
        | Some accessory -> [ ("accessory", to_yojson accessory) ])

    and container_to_yojson (value : container) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 17);
           ("components", `List (List.map to_yojson value.components));
           ("spoiler", `Bool value.spoiler);
         ]
        @ optional_int "id" value.id
        @ optional_int "accent_color" value.accent_color)

    and label_to_yojson (value : label) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int 18);
           ("label", `String value.label);
           ("component", to_yojson value.component);
         ]
        @ optional_int "id" value.id
        @ optional_string "description" value.description)

    and to_yojson (component : t) : Yojson.Safe.t =
      match component with
      | Action_row children ->
          `Assoc
            [
              ("type", `Int 1);
              ("components", `List (List.map to_yojson children));
            ]
      | Button button -> button_to_yojson button
      | String_select select -> select_to_yojson select 3
      | User_select select -> select_to_yojson select 5
      | Role_select select -> select_to_yojson select 6
      | Mentionable_select select -> select_to_yojson select 7
      | Channel_select select -> select_to_yojson select 8
      | Text_input input -> text_input_to_yojson input
      | Section value -> section_to_yojson value
      | Text_display display -> text_display_to_yojson display
      | Thumbnail thumbnail -> thumbnail_to_yojson thumbnail
      | Media_gallery gallery -> media_gallery_to_yojson gallery
      | File file -> file_to_yojson file
      | Separator separator -> separator_to_yojson separator
      | Container value -> container_to_yojson value
      | Label value -> label_to_yojson value
      | Unknown unknown -> `Assoc [ ("type", `Int unknown) ]
  end :
    Component)
