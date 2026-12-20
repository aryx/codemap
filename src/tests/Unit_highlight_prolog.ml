(*
   Unit tests for Prolog highlighting in codemap, and for the Datalogs
   written in its syntax (ix's mini-datalog .dl files).
*)
open Highlight_code
open Testutil_highlight
module E = Entity_code

let t = Testo.create

let tests_path = "tests/prolog"

let highlight file =
  highlight_file (Filename.concat tests_path file)

let def_pred = Entity (E.Function, Def2 NoUse)
let use_local = Entity (E.Function, Use2 (PlaceLocal, UniqueDef, MultiUse))
let use_external = Entity (E.Function, Use2 (PlaceExternal, UniqueDef, MultiUse))

(* the categories of the n-th token whose text is s (from 0) *)
let nth_categ (tokens : tokens) s n =
  let xs = tokens |> List.filter (fun (s2, _, _) -> s2 = s) in
  match List.nth_opt xs n with
  | Some (_, categ, _) -> categ
  | None -> Alcotest.failf "no %d-th token %S" n s

let check_nth ~msg tokens s n expected =
  match nth_categ tokens s n with
  | Some c when c = expected -> ()
  | c ->
      Alcotest.failf "%s: expected %s for the %d-th %S, got %s" msg
        (show_category expected) n s
        (match c with Some c -> show_category c | None -> "nothing")

let test_datalog () =
  let tokens = highlight "points_to.dl" in
  check_categ ~msg:"banner" tokens
    "%*******************************************************************************"
    CommentEstet;
  check_categ ~msg:"section" tokens "% Prelude" CommentSection0;
  check_categ ~msg:"dashed title" tokens "% ---- the facts" CommentSection1;
  check_categ ~msg:"comment" tokens
    "% A small Andersen's analysis, in mini-datalog's syntax." Comment;
  check_categ ~msg:"block comment" tokens "/* a query, two ways */" Comment;
  (* a fact's predicate: the first is the definition *)
  check_nth ~msg:"fact def" tokens "assign_address" 0 def_pred;
  check_nth ~msg:"fact again" tokens "assign_address" 1 FunctionEquation;
  check_categ ~msg:"atom" tokens "p" Atom;
  check_categ ~msg:"quoted atom" tokens "'main.x'" String;
  check_categ ~msg:"hex number" tokens "0x10" Number;
  (* rules *)
  check_nth ~msg:"rule def" tokens "point_to" 0 def_pred;
  check_nth ~msg:"rule again" tokens "point_to" 1 FunctionEquation;
  check_categ ~msg:"neck" tokens ":-" Keyword;
  check_nth ~msg:"body call of a fact" tokens "assign_address" 2 use_local;
  check_nth ~msg:"recursive call" tokens "point_to" 2 use_local;
  check_nth ~msg:"head var" tokens "V" 0 (Parameter Def);
  check_nth ~msg:"body var of the head" tokens "V" 1 (Parameter Use);
  check_nth ~msg:"body local var" tokens "W" 0 (Local Use);
  check_categ ~msg:"comparison" tokens "\\=" Operator;
  check_categ ~msg:"negation" tokens "\\+" BuiltinBoolean;
  check_categ ~msg:"not" tokens "not" BuiltinBoolean;
  check_nth ~msg:"negated call" tokens "alias" 1 use_local;
  check_nth ~msg:"negated call by not" tokens "shared" 0 use_local;
  check_categ ~msg:"atom compared" tokens "star" Atom;
  check_categ ~msg:"end" tokens "." Punctuation;
  (* queries *)
  check_categ ~msg:"query" tokens "?-" Keyword;
  check_categ ~msg:"query end" tokens "?" Punctuation;
  check_nth ~msg:"query call" tokens "point_to" 9 use_local;
  check_nth ~msg:"query call ?" tokens "point_to" 10 use_local;
  ()

let test_prolog () =
  let tokens = highlight "family.pl" in
  check_categ ~msg:"directive" tokens "module" KeywordModule;
  check_categ ~msg:"dynamic" tokens "dynamic" KeywordModule;
  check_nth ~msg:"export is no call" tokens "ancestor" 0 Atom;
  check_nth ~msg:"fact def" tokens "parent" 1 def_pred;
  check_categ ~msg:"string" tokens "\"ann\"" String;
  check_nth ~msg:"rule def" tokens "ancestor" 1 def_pred;
  check_nth ~msg:"call in if-then-else" tokens "ancestor" 3 use_local;
  check_categ ~msg:"true" tokens "true" Builtin;
  check_categ ~msg:"if-then" tokens "->" Operator;
  check_categ ~msg:"cut" tokens "!" Keyword;
  check_categ ~msg:"findall" tokens "findall" Builtin;
  check_nth ~msg:"goal of findall" tokens "ancestor" 4 use_local;
  check_categ ~msg:"builtin" tokens "length" Builtin;
  check_categ ~msg:"float" tokens "2.5" Number;
  check_nth ~msg:"var in a head's term" tokens "X" 6 (Parameter Def);
  ()

let test_unclosed () =
  let tokens = highlight "unclosed.dl" in
  (* an error stays in its clause *)
  check_categ ~msg:"next clause" tokens "ok" def_pred;
  check_categ ~msg:"number" tokens "1" Number;
  ()

(* the tokens cover every byte of the file *)
let test_coverage () =
  [ "points_to.dl"; "family.pl"; "unclosed.dl" ] |> List.iter (fun file ->
    let path = Fpath.v (Filename.concat tests_path file) in
    let res = Parse_prolog.parse path in
    let text =
      res.tokens |> List.map (fun t ->
        Tok.content_of_tok (Token_prolog.info_of_tok t))
      |> String.concat ""
    in
    if text <> UFile.read_file path then
      Alcotest.failf "%s: the tokens do not cover the file" file)

let tests =
  Testo.categorize "highlight_prolog"
    [
      t "datalog" test_datalog;
      t "prolog" test_prolog;
      t "unclosed" test_unclosed;
      t "coverage" test_coverage;
    ]
