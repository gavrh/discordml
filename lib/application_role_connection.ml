module type Application_role_connection = sig
  type metadata_type =
    | Integer_less_than_or_equal
    | Integer_greater_than_or_equal
    | Integer_equal
    | Integer_not_equal
    | Datetime_less_than_or_equal
    | Datetime_greater_than_or_equal
    | Boolean_equal
    | Boolean_not_equal
    | Unknown of int

  type t = {
    type_ : metadata_type;
    key : string;
    name : string;
    name_localizations : (string * string) list;
    description : string;
    description_localizations : (string * string) list;
  }

  val type_ : t -> metadata_type
  val key : t -> string
  val name : t -> string
  val name_localizations : t -> (string * string) list
  val description : t -> string
  val description_localizations : t -> (string * string) list

  val make :
    type_:metadata_type ->
    key:string ->
    name:string ->
    description:string ->
    ?name_localizations:(string * string) list ->
    ?description_localizations:(string * string) list ->
    unit ->
    t

  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val to_yojson : t -> Yojson.Safe.t
  val fetch : Rest.t -> application_id:string -> t list
  val update : Rest.t -> application_id:string -> t list -> t list
end

include (
  struct
    type metadata_type =
      | Integer_less_than_or_equal
      | Integer_greater_than_or_equal
      | Integer_equal
      | Integer_not_equal
      | Datetime_less_than_or_equal
      | Datetime_greater_than_or_equal
      | Boolean_equal
      | Boolean_not_equal
      | Unknown of int
    [@@deriving show, eq]

    type t = {
      type_ : metadata_type;
      key : string;
      name : string;
      name_localizations : (string * string) list;
      description : string;
      description_localizations : (string * string) list;
    }
    [@@deriving show, eq]

    let type_ (t : t) : metadata_type = t.type_
    let key (t : t) : string = t.key
    let name (t : t) : string = t.name

    let name_localizations (t : t) : (string * string) list =
      t.name_localizations

    let description (t : t) : string = t.description

    let description_localizations (t : t) : (string * string) list =
      t.description_localizations

    let make ~(type_ : metadata_type) ~(key : string) ~(name : string)
        ~(description : string) ?(name_localizations = [])
        ?(description_localizations = []) () : t =
      {
        type_;
        key;
        name;
        name_localizations;
        description;
        description_localizations;
      }

    let metadata_type_of_int = function
      | 1 -> Integer_less_than_or_equal
      | 2 -> Integer_greater_than_or_equal
      | 3 -> Integer_equal
      | 4 -> Integer_not_equal
      | 5 -> Datetime_less_than_or_equal
      | 6 -> Datetime_greater_than_or_equal
      | 7 -> Boolean_equal
      | 8 -> Boolean_not_equal
      | value -> Unknown value

    let metadata_type_to_int = function
      | Integer_less_than_or_equal -> 1
      | Integer_greater_than_or_equal -> 2
      | Integer_equal -> 3
      | Integer_not_equal -> 4
      | Datetime_less_than_or_equal -> 5
      | Datetime_greater_than_or_equal -> 6
      | Boolean_equal -> 7
      | Boolean_not_equal -> 8
      | Unknown value -> value

    let localizations (json : Yojson.Safe.t) : (string * string) list =
      match json with
      | `Assoc entries ->
          List.filter_map
            (function key, `String value -> Some (key, value) | _ -> None)
            entries
      | _ -> []

    let localizations_to_yojson (localizations : (string * string) list) :
        Yojson.Safe.t =
      `Assoc
        (List.map
           (fun (locale, value) -> (locale, `String value))
           localizations)

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            type_ =
              metadata_type_of_int
                (json |> member "type" |> to_int_option
               |> Option.value ~default:0);
            key = json |> member "key" |> to_string;
            name =
              json |> member "name" |> to_string_option
              |> Option.value ~default:"";
            name_localizations =
              localizations (json |> member "name_localizations");
            description =
              json |> member "description" |> to_string_option
              |> Option.value ~default:"";
            description_localizations =
              localizations (json |> member "description_localizations");
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let to_yojson (t : t) : Yojson.Safe.t =
      `Assoc
        ([
           ("type", `Int (metadata_type_to_int t.type_));
           ("key", `String t.key);
           ("name", `String t.name);
           ("description", `String t.description);
         ]
        @ (if t.name_localizations = [] then []
           else
             [
               ( "name_localizations",
                 localizations_to_yojson t.name_localizations );
             ])
        @
        if t.description_localizations = [] then []
        else
          [
            ( "description_localizations",
              localizations_to_yojson t.description_localizations );
          ])

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok metadata -> metadata
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok metadata -> metadata
          | Error msg -> failwith (path ^ ": " ^ msg))

    let fetch (rest : Rest.t) ~(application_id : string) : t list =
      let path =
        "/applications/" ^ application_id ^ "/role-connections/metadata"
      in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp

    let update (rest : Rest.t) ~(application_id : string) (metadata : t list) :
        t list =
      let path =
        "/applications/" ^ application_id ^ "/role-connections/metadata"
      in
      let body = `List (List.map to_yojson metadata) |> Yojson.Safe.to_string in
      let code, resp = Rest.request rest ~body Rest.Put path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path code resp);
      decode_list path resp
  end :
    Application_role_connection)
