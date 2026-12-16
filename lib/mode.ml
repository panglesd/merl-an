type behavior_config = { full : bool; distilled_data : bool }
type t = Performance | Behavior of behavior_config | Benchmark | Commands

let run_queries = function
  | Performance | Behavior _ | Benchmark -> true
  | Commands -> false

let warm_up_cache = function
  | Performance | Benchmark -> true
  | Behavior _ | Commands -> false

let absolute_paths = function
  | Commands -> true
  | Performance | Behavior _ | Benchmark -> false
