module type Enum = sig
  type t

  val of_int : int -> t
  val to_int : t -> int
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
end

module Channel_type = struct
  type t =
    | Guild_text
    | Direct
    | Guild_voice
    | Group_dm
    | Guild_category
    | Guild_news
    | Guild_store
    | Guild_news_thread
    | Guild_public_thread
    | Guild_private_thread
    | Guild_stage_voice
    | Guild_directory
    | Guild_forum
    | Guild_media
    | Unknown of int
  [@@deriving show, eq]

  let of_int = function
    | 0 -> Guild_text
    | 1 -> Direct
    | 2 -> Guild_voice
    | 3 -> Group_dm
    | 4 -> Guild_category
    | 5 -> Guild_news
    | 6 -> Guild_store
    | 10 -> Guild_news_thread
    | 11 -> Guild_public_thread
    | 12 -> Guild_private_thread
    | 13 -> Guild_stage_voice
    | 14 -> Guild_directory
    | 15 -> Guild_forum
    | 16 -> Guild_media
    | value -> Unknown value

  let to_int = function
    | Guild_text -> 0
    | Direct -> 1
    | Guild_voice -> 2
    | Group_dm -> 3
    | Guild_category -> 4
    | Guild_news -> 5
    | Guild_store -> 6
    | Guild_news_thread -> 10
    | Guild_public_thread -> 11
    | Guild_private_thread -> 12
    | Guild_stage_voice -> 13
    | Guild_directory -> 14
    | Guild_forum -> 15
    | Guild_media -> 16
    | Unknown value -> value
end

module Component_type = struct
  type t =
    | Action_row
    | Button
    | String_select
    | Text_input
    | User_select
    | Role_select
    | Mentionable_select
    | Channel_select
    | Section
    | Text_display
    | Thumbnail
    | Media_gallery
    | File
    | Separator
    | Container
    | Label
    | Unknown of int
  [@@deriving show, eq]

  let of_int = function
    | 1 -> Action_row
    | 2 -> Button
    | 3 -> String_select
    | 4 -> Text_input
    | 5 -> User_select
    | 6 -> Role_select
    | 7 -> Mentionable_select
    | 8 -> Channel_select
    | 9 -> Section
    | 10 -> Text_display
    | 11 -> Thumbnail
    | 12 -> Media_gallery
    | 13 -> File
    | 14 -> Separator
    | 17 -> Container
    | 18 -> Label
    | value -> Unknown value

  let to_int = function
    | Action_row -> 1
    | Button -> 2
    | String_select -> 3
    | Text_input -> 4
    | User_select -> 5
    | Role_select -> 6
    | Mentionable_select -> 7
    | Channel_select -> 8
    | Section -> 9
    | Text_display -> 10
    | Thumbnail -> 11
    | Media_gallery -> 12
    | File -> 13
    | Separator -> 14
    | Container -> 17
    | Label -> 18
    | Unknown value -> value
end

module Sticker_type = struct
  type t = Standard | Guild | Unknown of int [@@deriving show, eq]

  let of_int = function 1 -> Standard | 2 -> Guild | value -> Unknown value
  let to_int = function Standard -> 1 | Guild -> 2 | Unknown value -> value
end

module Sticker_format = struct
  type t = Png | Apng | Lottie | Gif | Unknown of int [@@deriving show, eq]

  let of_int = function
    | 1 -> Png
    | 2 -> Apng
    | 3 -> Lottie
    | 4 -> Gif
    | value -> Unknown value

  let to_int = function
    | Png -> 1
    | Apng -> 2
    | Lottie -> 3
    | Gif -> 4
    | Unknown value -> value
end

module Invite_type = struct
  type t = Guild | Group_dm | Friend | Unknown of int [@@deriving show, eq]

  let of_int = function
    | 0 -> Guild
    | 1 -> Group_dm
    | 2 -> Friend
    | value -> Unknown value

  let to_int = function
    | Guild -> 0
    | Group_dm -> 1
    | Friend -> 2
    | Unknown value -> value
end

module Activity_type = struct
  type t =
    | Playing
    | Streaming
    | Listening
    | Watching
    | Custom
    | Competing
    | Unknown of int
  [@@deriving show, eq]

  let of_int = function
    | 0 -> Playing
    | 1 -> Streaming
    | 2 -> Listening
    | 3 -> Watching
    | 4 -> Custom
    | 5 -> Competing
    | value -> Unknown value

  let to_int = function
    | Playing -> 0
    | Streaming -> 1
    | Listening -> 2
    | Watching -> 3
    | Custom -> 4
    | Competing -> 5
    | Unknown value -> value
end

module Interaction_callback_type = struct
  type t =
    | Pong
    | Channel_message_with_source
    | Deferred_channel_message_with_source
    | Deferred_update_message
    | Update_message
    | Application_command_autocomplete_result
    | Modal
    | Unknown of int
  [@@deriving show, eq]

  let of_int = function
    | 1 -> Pong
    | 4 -> Channel_message_with_source
    | 5 -> Deferred_channel_message_with_source
    | 6 -> Deferred_update_message
    | 7 -> Update_message
    | 8 -> Application_command_autocomplete_result
    | 9 -> Modal
    | value -> Unknown value

  let to_int = function
    | Pong -> 1
    | Channel_message_with_source -> 4
    | Deferred_channel_message_with_source -> 5
    | Deferred_update_message -> 6
    | Update_message -> 7
    | Application_command_autocomplete_result -> 8
    | Modal -> 9
    | Unknown value -> value
end
