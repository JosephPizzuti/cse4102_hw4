%token LAMBDA DOT COLON
%token <string> IDENT
%token LPAREN RPAREN
%token COMMA FST SND
%token TRUE FALSE
%token IF THEN ELSE
%token STAR ARROW BOOL
%token EOF


%right ARROW
%left STAR

%start <Stlc.expr> main
%start <Stlc.expr> expr
%type <Stlc.expr> atomexpr
%type <Stlc.expr> appexpr
%type <Stlc.expr> appexprwlams
%type <Stlc.typ> typ

%%

main:
| e = expr EOF
        { e }

atomexpr:
| i = IDENT
        { Var i }
| TRUE
        { BoolConst true } 
| FALSE
        { BoolConst false }
| LPAREN e1 = expr COMMA e2 = expr RPAREN
        { Pair (e1, e2) }
| LPAREN e = expr RPAREN
        { e }

appexpr:
| e = atomexpr
        { e }
| e1 = appexpr e2 = atomexpr
        { App (e1, e2) }
| FST e = atomexpr
        { Fst e }
| SND e = atomexpr
        { Snd e }

appexprwlams:
| e = appexpr
        { e }
| e1 = appexpr LAMBDA x = IDENT COLON t=typ  DOT e = expr
        { App (e1, Lambda (x, t, e)) }

expr:
| e = appexprwlams
        { e }
| LAMBDA x = IDENT COLON t=typ DOT e = expr
        { Lambda (x, t, e) }
| IF e1 = expr THEN e2 = expr ELSE e3 = expr
        { If (e1, e2, e3) }

atomtyp:
| BOOL
    { Bool }
| LPAREN t = typ RPAREN
    { t }

typ:
| t = atomtyp
    { t }
| t1 = typ STAR t2 = typ
    { Prod (t1, t2) }
| t1 = typ ARROW t2 = typ
    { Arrow (t1, t2) }
