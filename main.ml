

let rec repl () =
  try
    let _ = Printf.printf "\n> %!" in
    let line = input_line stdin in
    if String.starts_with ~prefix:"#quit;;" line then
      ()
    else
      let line = line ^ "\n" in
      let lexbuf = Lexing.from_string line in
      (
        try
          let e = Parser.main Lexer.token lexbuf in
          (try let t = Stlc.typecheck Stlc.Ctx.empty e in
               let _ = Printf.printf "%s\n" (Stlc.pretty_print_typ t) in
               let le = Stlc.compile e in
               ignore (Lambda.interp le)
           with Stlc.TypeError s -> Printf.printf "Type Error: %s\n" s);
          repl ()
        with
        | Parser.Error s ->
           (Printf.eprintf "Column %d: Syntax error: %s\n%!"
              (Lexing.lexeme_start lexbuf)
              (Messages.message s);
            repl ())
        | Lambda.UnboundVariable ->
           (Printf.eprintf "Unbound Variable\n%!";
            repl ())
      )
  with
  | Lexer.ParseError s ->
     (Printf.eprintf "%s\n%!" s;
      repl ()
     )
  | End_of_file -> ()

let _ = Printf.printf "Welcome to the CSE4102 STLC interpreter.\n"
let _ = Printf.printf "Type #quit;; to quit.\n"
let _ = repl ()
