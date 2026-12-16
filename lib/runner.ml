open! Import
open Result.Syntax

type result = {
  sample : Samples.sample;
  cmd : Merlin.Cmd.t;
  responses : Merlin.Response.t list;
}

let remove_outliers ~init_cache responses =
  let open Merlin.Response in
  (* If init_cache is false, then we don't want to filter the first response as it
     will be ran on cold cache. We don't count it as an outlier. *)
  let dropped_init = if init_cache then responses else List.tl responses in
  let sorted =
    List.sort (fun x y -> get_timing x - get_timing y) dropped_init
  in
  let filter responses =
    match responses with
    | [] -> []
    | x :: [] -> [ x ]
    | x :: y :: tl as lst ->
        if get_timing x > 5 * get_timing y then y :: tl else lst
  in
  if init_cache then filter sorted (* We bring back dropped init response *)
  else List.hd responses :: filter sorted

let is_global { Samples.query; _ } =
  Merlin.Query_type.is_global (Merlin.Query.query_type query)

let run_sample ~merlin ~cache_workflow ~init_cache ~measurement ~verbose sample
    =
  let { Mode.repeats; filter_outliers } = measurement in
  let { Samples.file; query; _ } = sample in
  let cmd = Merlin.Cmd.make ~cache_workflow ~file ~query merlin in
  let+ responses = Merlin.Cmd.run ~verbose ~repeats cmd in
  let responses =
    if filter_outliers && not (is_global sample) then
      remove_outliers ~init_cache responses
    else responses
  in
  { sample; cmd; responses }

let warm_up ~merlin ~cache_workflow ~verbose = function
  | sample :: _ when not (is_global sample) ->
      Merlin.init_cache ~verbose ~cache_workflow sample.file merlin
  | _ -> Ok ()

let run ~merlin ~cache_workflow ~init_cache ~measurement ~verbose ~on_result
    samples =
  let* () =
    if init_cache then warm_up ~merlin ~cache_workflow ~verbose samples
    else Ok ()
  in
  let rec loop = function
    | [] -> Ok ()
    | sample :: rest ->
        let* result =
          run_sample ~merlin ~cache_workflow ~init_cache ~measurement ~verbose
            sample
        in
        on_result result;
        loop rest
  in
  loop samples
