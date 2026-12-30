
open MyUtil
open ConfigError
open ConfigUtil


type t = {
  patterns : LoadHyph.pattern list;
  exceptions : LoadHyph.exception_entry list;
}


let pattern_decoder : LoadHyph.pattern ConfigDecoder.t =
  let open ConfigDecoder in
  string >>= fun strpat ->
  match LoadHyph.make_pattern strpat with
  | Error(()) -> failure (fun context -> InvalidPatternElement{ context; got = strpat })
  | Ok(pat) -> succeed pat


let exception_decoder : LoadHyph.exception_entry ConfigDecoder.t =
  let open ConfigDecoder in
  get "word" string >>= fun word ->
  get "fragments" (list string) >>= fun fragments ->
  succeed @@ LoadHyph.make_exception word fragments


let hyphenation_config_decoder : t ConfigDecoder.t =
  let open ConfigDecoder in
  get "patterns" (list pattern_decoder) >>= fun patterns ->
  get "exceptions" (list exception_decoder) >>= fun exceptions ->
  succeed { patterns; exceptions }


(* TODO: make errors reported in a less ad-hoc manner *)
let load (abspath : abs_path) : (t, string) result =
  let open ResultMonad in
  let res = AbsPathIo.read_file abspath in
  match res with
  | Error(msg) ->
      err @@ Format.asprintf "hyphenation config file not found: %a" AbsPath.pp abspath

  | Ok(s) ->
      ConfigDecoder.run hyphenation_config_decoder s
        |> Result.map_error (fun e ->
          Format.asprintf "hyphenation config error in %a: %a" AbsPath.pp abspath pp_yaml_error e
        )
