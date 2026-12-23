open Brr

let ( !! ) = Jstr.v

type parsed_response = {
  sample_id : int;
  cmd : Merl_an.Merlin.Cmd.t;
  responses : Merl_an.Merlin.Response.t_ocaml list;
}

let results : (parsed_response, string) result list Lwd.var = Lwd.var []

let table_of_cmds (results : (parsed_response, string) result list) =
  let td ?at string = El.td ?at [ El.txt (Jstr.v string) ] in
  let children =
    List.map
      (function
        | Ok { sample_id; cmd; responses } ->
            let row =
              El.tr
                [
                  td (string_of_int sample_id);
                  td (Merl_an.Merlin.Cmd.to_string cmd);
                  td
                    (String.concat ", "
                    @@ List.map
                         (fun { Merl_an.Merlin.Response.timing; _ } ->
                           string_of_int timing.clock)
                         responses);
                ]
            in
            row
        | Error err -> El.tr [ td ~at:[ At.cols 2 ] err ])
      results
  in
  El.table children

let cmds_of_file file =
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
             | json ->
                 let { Merl_an.Data.Query_response.sample_id; cmd; responses } =
                   Merl_an.Data.Query_response.t_of_yojson json
                 in
                 Ok
                   {
                     sample_id;
                     cmd;
                     responses =
                       List.map
                         Merl_an.Merlin.Response.(
                           fun x -> t_ocaml_of_yojson (yojson_of_t x))
                         responses;
                   })
           all_json

open Fut.Syntax

let main_el =
  let open Lwd_infix in
  let$ cmds = Lwd.get results in
  table_of_cmds cmds

let main _ev =
  let _ : Brr_lwd.Elwd.root =
    Brr_lwd.Elwd.append_child (Document.body G.document) main_el
  in
  let input = El.find_first_by_selector !!"#file-input" |> Option.get in
  let _listener =
    Ev.listen Ev.change
      (fun _evt ->
        match El.Input.files input with
        | [] | _ :: _ :: _ -> Console.error [ "Too many files selected" ]
        | [ file ] ->
            Fut.await (cmds_of_file file) @@ fun cmds -> Lwd.set results cmds)
      (El.as_target input)
  in
  ()

let _unlistener = Ev.listen Ev.load main (Window.as_target G.window)
