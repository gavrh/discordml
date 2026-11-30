open Discord
open Test_util

let test_conversion () =
  check_list "collection empty" (Collection.to_list Collection.empty) [];
  check_bool "collection is_empty" (Collection.is_empty Collection.empty) true;
  check_int "collection length"
    (Collection.length (Collection.of_list [ 1; 2 ]))
    2;
  check_list "collection round trip"
    (Collection.to_list (Collection.of_list [ 1; 2; 3 ]))
    [ 1; 2; 3 ]

let test_map () =
  check_list "collection map empty"
    (Collection.to_list (Collection.map succ Collection.empty))
    [];
  check_list "collection map one"
    (Collection.to_list (Collection.map succ (Collection.of_list [ 1 ])))
    [ 2 ];
  check_list "collection map duplicates"
    (Collection.to_list
       (Collection.map String.uppercase_ascii
          (Collection.of_list [ "a"; "a"; "b" ])))
    [ "A"; "A"; "B" ]

let test_filter () =
  check_list "collection filter empty"
    (Collection.to_list (Collection.filter (fun _ -> true) Collection.empty))
    [];
  check_list "collection filter"
    (Collection.to_list
       (Collection.filter
          (fun value -> value mod 2 = 0)
          (Collection.of_list [ 1; 2; 2; 4 ])))
    [ 2; 2; 4 ]

let test_find () =
  check_none "collection find empty"
    (Collection.find (fun value -> value = 1) Collection.empty);
  check_int_opt "collection find"
    (Collection.find (fun value -> value = 2) (Collection.of_list [ 1; 2; 2 ]))
    (Some 2);
  check_none "collection find missing"
    (Collection.find (fun value -> value = 9) (Collection.of_list [ 1; 2 ]));
  check_int_opt "collection find_map"
    (Collection.find_map
       (fun value -> if value mod 2 = 0 then Some (value * 10) else None)
       (Collection.of_list [ 1; 3; 4; 6 ]))
    (Some 40);
  check_none "collection find_map empty"
    (Collection.find_map (fun value -> Some value) Collection.empty)

let test_quantifiers () =
  check_bool "collection some empty"
    (Collection.some (fun _ -> true) Collection.empty)
    false;
  check_bool "collection some"
    (Collection.some (fun value -> value = 3) (Collection.of_list [ 1; 3; 5 ]))
    true;
  check_bool "collection every empty"
    (Collection.every (fun _ -> false) Collection.empty)
    true;
  check_bool "collection every duplicates"
    (Collection.every (fun value -> value > 0) (Collection.of_list [ 1; 1; 2 ]))
    true;
  check_bool "collection every fails"
    (Collection.every (fun value -> value > 0) (Collection.of_list [ 1; 0 ]))
    false

let test_fold_reduce () =
  check_int "collection fold empty"
    (Collection.fold ( + ) 42 Collection.empty)
    42;
  check_int "collection fold"
    (Collection.fold ( + ) 0 (Collection.of_list [ 1; 2; 3 ]))
    6;
  check_none "collection reduce empty"
    (Collection.reduce ( + ) Collection.empty);
  check_int_opt "collection reduce one"
    (Collection.reduce ( + ) (Collection.of_list [ 7 ]))
    (Some 7);
  check_int_opt "collection reduce"
    (Collection.reduce ( + ) (Collection.of_list [ 1; 2; 3 ]))
    (Some 6)

let test_sort_random_at () =
  check_list "collection sort"
    (Collection.to_list
       (Collection.sort Int.compare (Collection.of_list [ 3; 1; 2; 2 ])))
    [ 1; 2; 2; 3 ];
  check_list "collection sort empty"
    (Collection.to_list (Collection.sort Int.compare Collection.empty))
    [];
  check_none "collection random empty"
    (Collection.random ~state:(Random.State.make [| 1 |]) Collection.empty);
  let state = Random.State.make [| 42 |] in
  check_int_opt "collection random one"
    (Collection.random ~state (Collection.of_list [ 9 ]))
    (Some 9);
  let state = Random.State.make [| 42 |] in
  let value = Collection.random ~state (Collection.of_list [ 1; 2; 3 ]) in
  check_that (match value with Some 1 | Some 2 | Some 3 -> true | _ -> false);
  check_none "collection at negative"
    (Collection.at (-1) (Collection.of_list [ 1 ]));
  check_none "collection at out of bounds"
    (Collection.at 2 (Collection.of_list [ 1; 2 ]));
  check_int_opt "collection at"
    (Collection.at 1 (Collection.of_list [ 1; 2 ]))
    (Some 2)

let message id =
  json
    (Printf.sprintf
       {|{"id":"%s","channel_id":"c","content":"message","author":{"id":"u","username":"u"}}|}
       id)
  |> Message.of_yojson
  |> ok ("message " ^ id)

let test_message_cache_limit () =
  let client = Client.create Intent.all in
  check_int "default message cache limit"
    (Client.cache_options client).message_limit 200;
  Client.set_cache_options client
    { (Client.cache_options client) with message_limit = 2 };
  List.iter (Client.cache_message client) (List.map message [ "1"; "2"; "3" ]);
  check_none "message cache evicts oldest"
    (Client.message client ~channel_id:"c" ~message_id:"1");
  check_some "message cache keeps second"
    (Client.message client ~channel_id:"c" ~message_id:"2");
  check_some "message cache keeps newest"
    (Client.message client ~channel_id:"c" ~message_id:"3");
  check_int "message cache length"
    (List.length (Client.messages client ~channel_id:"c"))
    2;
  check_int "message cache sweep count" (Client.sweep client) 0;
  Client.update_cache_options client (fun options ->
      { options with message_limit = 1 });
  check_none "message cache sweep removes second"
    (Client.message client ~channel_id:"c" ~message_id:"2");
  check_some "message cache sweep keeps newest"
    (Client.message client ~channel_id:"c" ~message_id:"3");
  Client.set_cache_options client
    { (Client.cache_options client) with message_limit = 0 };
  check_int "message cache zero limit"
    (List.length (Client.messages client ~channel_id:"c"))
    0;
  check_int "message cache sweep empty" (Client.sweep client) 0

let () =
  test_conversion ();
  test_map ();
  test_filter ();
  test_find ();
  test_quantifiers ();
  test_fold_reduce ();
  test_sort_random_at ();
  Eio_main.run @@ fun _ ->
  test_message_cache_limit ();
  finish ()
