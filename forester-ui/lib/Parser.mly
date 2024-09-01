%token EDIT VIEW
%token HELP
%token QUIT
%token LS
%token UPDATE
%token NEW
%token JSON
%token UI
%token <string> TEXT
%token EOF

%start <Command.t> main

%%

let command :=
  | EDIT; addr = addr; <Command.Edit>
  | VIEW; addr = addr; <Command.View>
  | JSON; addr = addr; <Command.Json>
  | NEW; prefix = text; <Command.New>
  | LS; { Command.Ls }
  | UI; { Command.Ui}
  | QUIT; { Command.Quit }
  | HELP; { Command.Help }
  | UPDATE; { Command.Update }

let addr :=
  | id = text; { Some (Forester_core.Addr.user_addr ~host:None id) }

let text :=
  | x = TEXT; { x }

let main :=
  | ~ = command; EOF; <>
