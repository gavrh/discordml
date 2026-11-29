let failures = ref 0

let check name condition =
  if not condition then begin
    incr failures;
    Printf.eprintf "FAIL: %s\n" name
  end

let check_that condition = check "unnamed check" condition
let check_bool name actual expected = check name (actual = expected)
let check_int name actual expected = check name (actual = expected)
let check_int64 name actual expected = check name (Int64.equal actual expected)
let check_string name actual expected = check name (actual = expected)
let check_string_opt name actual expected = check name (actual = expected)
let check_int_opt name actual expected = check name (actual = expected)
let check_bool_opt name actual expected = check name (actual = expected)
let check_list name actual expected = check name (actual = expected)
let check_some name = function Some _ -> () | None -> check name false
let check_none name = function None -> () | Some _ -> check name false

let ok name = function
  | Ok value -> value
  | Error msg ->
      check (name ^ ": " ^ msg) false;
      failwith (name ^ ": " ^ msg)

let is_error name = function
  | Ok _ ->
      check name false;
      false
  | Error _ -> true

let load name =
  let path = Filename.concat "fixtures" name in
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () ->
      let length = in_channel_length channel in
      really_input_string channel length |> Yojson.Safe.from_string)

let json text = Yojson.Safe.from_string text

let finish () =
  if !failures > 0 then begin
    Printf.eprintf "%d check(s) failed\n" !failures;
    exit 1
  end
