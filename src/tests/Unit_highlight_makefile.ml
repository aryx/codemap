(*
   Unit tests for Makefile highlighting in codemap: GNU make's Makefile,
   Plan 9 mk's mkfile, and tiny-build's Buildfile.
*)
open Highlight_code
open Testutil_highlight
module E = Entity_code

let t = Testo.create

let tests_path = "tests/makefile"

let highlight file =
  highlight_file (Filename.concat tests_path file)

let def_target = Entity (E.Function, Def2 NoUse)
let use_target = Entity (E.Function, Use2 (PlaceLocal, UniqueDef, MultiUse))
let def_var = Entity (E.Global, Def2 NoUse)
let use_var = Local Use

let test_mkfile () =
  let tokens = highlight "mkfile" in
  check_categ ~msg:"comment" tokens
    "# The libraries that every program links." Comment;
  check_categ ~msg:"variable def" tokens "TOP" def_var;
  check_categ ~msg:"assign" tokens "=" Operator;
  (* <$TOP/mkfiles/mkconfig *)
  check_categ ~msg:"include" tokens "<" Include;
  check_categ ~msg:"include var" tokens "$TOP" use_var;
  check_categ ~msg:"include path" tokens "/mkfiles/mkconfig" IncludeFilePath;
  check_categ ~msg:"backquote" tokens
    "`{if(~ $OS plan9) echo draw software; if not echo ppm}" EmbededCode;
  (* ${PLATFORMS:%=lib_playground/platforms/%} *)
  check_categ ~msg:"var subst" tokens "${PLATFORMS" use_var;
  check_categ ~msg:"var subst close" tokens "}" use_var;
  (* all:V: $STDOBJS libs *)
  check_categ ~msg:"target" tokens "all" def_target;
  check_categ ~msg:"attribute" tokens "V" Attribute;
  check_categ ~msg:"prereq var" tokens "$STDOBJS" use_var;
  check_categ ~msg:"prereq target" tokens "libs" use_target;
  (* $L/%.$O: core/%.ml, the piece of a target is not an entity *)
  check_categ ~msg:"target piece" tokens "/%." use_target;
  (* the recipe *)
  check_categ ~msg:"recipe var" tokens "$ML" use_var;
  check_categ ~msg:"recipe automatic var" tokens "$target" Builtin;
  check_categ ~msg:"recipe automatic var" tokens "$stem" Builtin;
  check_categ ~msg:"recipe text" tokens "-o" EmbededCode;
  check_categ ~msg:"recipe string" tokens "'done'" String;
  check_categ ~msg:"recipe comment" tokens "# an rc comment" Comment;
  ()

let test_gnu_makefile () =
  let tokens = highlight "Makefile" in
  check_categ ~msg:"banner" tokens
    "###############################################################################"
    CommentEstet;
  check_categ ~msg:"section" tokens "# Prelude" CommentSection0;
  (* export NPROC ?= 8 *)
  check_categ ~msg:"export" tokens "export" Keyword;
  check_categ ~msg:"exported var" tokens "NPROC" def_var;
  check_categ ~msg:"?=" tokens "?=" Operator;
  check_categ ~msg:":=" tokens ":=" Operator;
  check_categ ~msg:"var def" tokens "CFLAGS" def_var;
  check_categ ~msg:"function" tokens "$(wildcard" Builtin;
  check_categ ~msg:"function" tokens "$(patsubst" Builtin;
  check_categ ~msg:"var use" tokens "$(SRCS" use_var;
  check_categ ~msg:"-include" tokens "-include" Include;
  check_categ ~msg:"include path" tokens ".depend" IncludeFilePath;
  (* .PHONY: all clean *)
  check_categ ~msg:"special target" tokens ".PHONY" Keyword;
  check_categ ~msg:"phony prereq" tokens "clean" use_target;
  check_categ ~msg:"target" tokens "clean" def_target;
  check_categ ~msg:"target" tokens "prog" def_target;
  check_categ ~msg:"order-only" tokens "|" Punctuation;
  check_categ ~msg:"automatic var" tokens "$@" Builtin;
  check_categ ~msg:"automatic var" tokens "$^" Builtin;
  (* a conditional in the middle of a recipe *)
  check_categ ~msg:"ifeq" tokens "ifeq" KeywordConditional;
  check_categ ~msg:"endif" tokens "endif" KeywordConditional;
  check_categ ~msg:"recipe after ifeq" tokens "strip" EmbededCode;
  check_categ ~msg:"$$ for the shell" tokens "$$f" EmbededCode;
  (* define ... endef *)
  check_categ ~msg:"define" tokens "define" Define;
  check_categ ~msg:"define var" tokens "HELP" def_var;
  check_categ ~msg:"define body" tokens "usage: make [target]" EmbededCode;
  check_categ ~msg:"endef" tokens "endef" Define;
  ()

let test_buildfile () =
  let tokens = highlight "Buildfile" in
  check_categ ~msg:"var def" tokens "PROGS" def_var;
  check_categ ~msg:"empty var def" tokens "TINY" def_var;
  check_categ ~msg:"var in var" tokens "${TINY" use_var;
  check_categ ~msg:"section" tokens "# How each kind of file is made"
    CommentSection0;
  check_categ ~msg:"target" tokens "kernel" def_target;
  check_categ ~msg:"prereq target" tokens "kernel" use_target;
  check_categ ~msg:"mk's & pattern" tokens "&.o" def_target;
  check_categ ~msg:"automatic var" tokens "$prereq" Builtin;
  ()

(* claude: the tokens must cover the file exactly, each one at its real
 * line, or codemap draws the file wrongly; edge.mk has continuation
 * lines, an unclosed quote, and unbalanced ) } $( at the end. *)
let test_coverage file () =
  let path = Filename.concat tests_path file in
  let tokens = highlight file in
  let content = UFile.Legacy.read_file path in
  let rebuilt = tokens |> List.map (fun (s, _, _) -> s) |> String.concat "" in
  Alcotest.(check string) "tokens cover the file" content rebuilt;
  let line = ref 1 in
  tokens |> List.iter (fun (s, _, (pos : Pos.linecol)) ->
    if s <> "" && s.[0] <> '\n' then
      Alcotest.(check int) (Printf.sprintf "line of %S" s) !line pos.l;
    String.iter (fun c -> if c = '\n' then incr line) s)

let test_edge () =
  let tokens = highlight "edge.mk" in
  check_categ ~msg:"continued var def" tokens "X" def_var;
  check_categ ~msg:"continued recipe" tokens "more" EmbededCode;
  check_categ ~msg:"unclosed quote" tokens "'quote" String;
  ()

let tests =
  Testo.categorize "Highlight_makefile"
    ([
      t "mkfile" test_mkfile;
      t "Makefile" test_gnu_makefile;
      t "Buildfile" test_buildfile;
      t "edge.mk" test_edge;
    ]
    @ (["mkfile"; "Makefile"; "Buildfile"; "edge.mk"]
       |> List.map (fun file -> t ("coverage " ^ file) (test_coverage file))))
