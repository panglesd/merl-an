type measurement = { repeats : int; filter_outliers : bool }
type behavior_config = { full : bool; distilled_data : bool }

type t =
  | Performance of measurement
  | Behavior of behavior_config
  | Benchmark of measurement
  | Commands

let run_queries = function
  | Performance _ | Behavior _ | Benchmark _ -> true
  | Commands -> false

let warm_up_cache = function
  | Performance _ | Benchmark _ -> true
  | Behavior _ | Commands -> false

let absolute_paths = function
  | Commands -> true
  | Performance _ | Behavior _ | Benchmark _ -> false

let measurement = function
  | Performance measurement | Benchmark measurement -> measurement
  | Behavior _ | Commands -> { repeats = 1; filter_outliers = false }
