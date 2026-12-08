(** devkit CLI.

     Commands: default (dashboard), import, add, append [--new], export
     [-o], doctor. The default command opens the interactive TUI on a terminal
     and prints the plain-text dashboard when piped. *)

open Devkit

let real_fs : App.fs =
  { read_file =
      (fun path ->
        try
          let ic = open_in_bin path in
          let n = in_channel_length ic in
          let s = really_input_string ic n in
          close_in ic;
          Some s
        with
        | _ -> None)
  ; append_file =
      (fun path text ->
        try
          let oc = open_out_gen [ Open_append; Open_creat ] 0o644 path in
          output_string oc text;
          close_out oc;
          Ok ()
        with
        | e -> Error (Printexc.to_string e))
  ; write_file =
      (fun path text ->
        try
          let oc = open_out_bin path in
          output_string oc text;
          close_out oc;
          Ok ()
        with
        | e -> Error (Printexc.to_string e))
  }
;;

let make_env () : App.env =
  let fetch = Fetch.curl_fetch Proc.default_runner in
  { run = Proc.default_runner; fs = real_fs; bio = Bootstrap.real_io fetch; fetch }
;;

(** Custom tools from [tools.sexp] (cwd) + config dir. A broken file
    exits with an error: silently ignoring the user's tools would be worse. *)
let load_tools () : Plugin.tool list =
  match
    Plugin.load_many
      ~read:real_fs.read_file
      ~reserved:Inventory.reserved_names
      (Plugin.default_paths ())
  with
  | Ok tools -> tools
  | Error e ->
    prerr_endline ("devkit: " ^ e);
    exit 1
;;

let print_lines lines = List.iter print_endline lines

let default_term =
  Cmdliner.Term.(
    const (fun () ->
      let tools = load_tools () in
      let env = make_env () in
      (* Piped output stays plain text; a terminal gets the TUI. *)
      if Unix.isatty Unix.stdout
      then Tui_front.run ~tools env
      else print_string (App.default_view ~tools env))
    $ const ())
;;

let default_info =
  Cmdliner.Cmd.info
    "devkit"
    ~doc:
      "Scan your PC for installed software and manage packages. With devkit.toml: shows \
       status. Without: shows everything installed."
;;

let import_cmd =
  let file = Cmdliner.Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE") in
  let run path =
    match App.import_view ~tools:(load_tools ()) (make_env ()) path with
    | Error e ->
      prerr_endline ("devkit: " ^ e);
      exit 1
    | Ok s -> print_string s
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "import" ~doc:"Import and install packages from a file")
    Cmdliner.Term.(const run $ file)
;;

let add_cmd =
  let ids = Cmdliner.Arg.(non_empty & pos_all string [] & info [] ~docv:"ID") in
  let run ids = print_lines (App.run_add ~tools:(load_tools ()) (make_env ()) ids) in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "add" ~doc:"Append specific installed apps to devkit.toml")
    Cmdliner.Term.(const run $ ids)
;;

let append_cmd =
  let ids = Cmdliner.Arg.(value & pos_all string [] & info [] ~docv:"ID") in
  let is_new =
    Cmdliner.Arg.(value & flag & info [ "new" ] ~doc:"append all newly-detected apps")
  in
  let run ids is_new =
    let tools = load_tools () in
    print_lines
      (if is_new
       then App.run_append_new ~tools (make_env ()) ()
       else App.run_append ~tools (make_env ()) ids)
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info
       "append"
       ~doc:"Append newly-detected apps (or given ids) to devkit.toml")
    Cmdliner.Term.(const run $ ids $ is_new)
;;

let export_cmd =
  let output =
    Cmdliner.Arg.(
      value
      & opt string Manifest.filename
      & info [ "o"; "output" ] ~docv:"FILE" ~doc:"output file path")
  in
  let only =
    Cmdliner.Arg.(
      value
      & opt (list string) []
      & info
          [ "only" ]
          ~docv:"PM,..."
          ~doc:"export only these package managers ('all' = every source)")
  in
  let except =
    Cmdliner.Arg.(
      value
      & opt (list string) []
      & info [ "except" ] ~docv:"PM,..." ~doc:"skip these package managers")
  in
  let run output only except =
    print_lines (App.run_export ~tools:(load_tools ()) (make_env ()) ~only ~except output)
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info
       "export"
       ~doc:
         "Scan PC and write installed software to devkit.toml (filter with \
          --only/--except)")
    Cmdliner.Term.(const run $ output $ only $ except)
;;

let doctor_cmd =
  let run () =
    match App.doctor_view (make_env ()) with
    | Error e ->
      prerr_endline ("devkit: " ^ e);
      exit 1
    | Ok lines -> print_lines lines
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info
       "doctor"
       ~doc:"Check winget source hygiene and manifest InstallerUrl hosts")
    Cmdliner.Term.(const run $ const ())
;;

let () =
  let group =
    Cmdliner.Cmd.group
      ~default:default_term
      default_info
      [ import_cmd; add_cmd; append_cmd; export_cmd; doctor_cmd ]
  in
  exit (Cmdliner.Cmd.eval group)
;;
