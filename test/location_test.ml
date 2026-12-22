module Location = Melange_compiler_libs.Location

let check prefix token expected =
  let input = prefix ^ token in
  let buf = Lexing.from_string input in
  Location.init buf "input.ml";
  Location.set_input_name "input.ml";
  Location.input_lexbuf := Some buf;
  let pos s = { buf.lex_curr_p with pos_cnum = String.length s } in
  let loc =
    Location.{ loc_start = pos prefix; loc_end = pos input; loc_ghost = false }
  in
  let report =
    Format.asprintf "%a" Location.print_report (Location.error ~loc "test")
  in
  match String.split_on_char '\n' (String.trim report) with
  | _ :: _ :: caret :: _ when caret = "    " ^ expected -> ()
  | _ -> failwith report

let () =
  check "abcd" ";" "    ^";
  check "é😀" ";" "   ^";
  check "x" "é😀" " ^^^";
  check "👍🏽" "x" "  ^";
  check "Ａ" "😃" "  ^^";
  check "e\u{301}" "界" " ^^";
  check "\tΩ" "x" "\t ^";
  check "a\rb" "x" "  ^";
  check "\u{feff}x" "\u{301}" " ^";
  check "\xff" "x" " ^"
