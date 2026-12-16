open! Import

let exists dir = Sys.file_exists (Fpath.to_string dir)

let create_recursively dir =
  let rec get_all_subpaths acc = function
    | _ :: rest as all ->
        let acc = String.concat "/" (List.rev all) :: acc in
        get_all_subpaths acc rest
    | [] -> acc
  in
  Fpath.segs dir |> List.rev |> get_all_subpaths []
  |> List.iter (fun dir -> try Sys.mkdir dir 0o777 with _ -> ())

let create_files dir files =
  List.iter
    (fun fn ->
      let path = Fpath.(to_string @@ append dir fn) in
      let descr = Unix.openfile path [ Unix.O_CREAT ] 0o777 in
      Unix.close descr)
    files

let some_file_isnt_writable data_path files =
  List.exists
    (fun fn ->
      match open_out Fpath.(to_string @@ append data_path fn) with
      | exception _ -> true
      | oc ->
          close_out_noerr oc;
          false)
    files

let prepare dir files =
  create_recursively dir;
  create_files dir files;
  if some_file_isnt_writable dir files then Error `Not_writable else Ok ()
