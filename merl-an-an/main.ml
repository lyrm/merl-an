open Brr

let ( !! ) = Jstr.v

let print_in_array (results : (Merl_an.Data.Command.t, string) result list) =
  let td ?at string = El.td ?at [ El.txt (Jstr.v string) ] in
  let children =
    List.map
      (function
        | Ok Merl_an.Data.Command.{ sample_id; cmd } ->
            let row =
              El.tr
                [
                  td (string_of_int sample_id);
                  td (Merl_an.Merlin.Cmd.to_string cmd);
                ]
            in
            row
        | Error err -> El.tr [ td ~at:[ At.cols 2 ] err ])
      results
  in
  El.table children

let read (json : Yojson.Safe.t) = Merl_an.Data.Command.t_of_yojson json

let get_json file =
  let blob = File.as_blob file in
  Blob.text blob
  |> Fut.map @@ function
     | Error err -> [ Error (Jv.Error.message err |> Jstr.to_string) ]
     | Ok jsonl ->
         let all_json = String.split_on_char '\n' (Jstr.to_string jsonl) in
         List.map
           (fun json ->
             match Yojson.Safe.from_string json with
             | exception exn -> Error (Printexc.to_string exn)
             | json -> Ok (read json))
           all_json

let main () =
  let input = El.find_first_by_selector !!"#file-input" |> Option.get in
  let _listener =
    Ev.listen Ev.change
      (fun _evt ->
        ignore
        @@
        let files = El.Input.files input in
        if List.length files > 2 then
          Console.error [ "Too many files selected" ];
        ();
        let open Fut.Syntax in
        let+ json = get_json (List.hd files) in
        let cmds_array = print_in_array json in
        let () = El.append_children (Document.body G.document) [ cmds_array ] in
        ())
      (El.as_target input)
  in
  ()

let _ = main ()
