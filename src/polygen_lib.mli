module Prelude = Prelude
module Absyn = Absyn
module Check = Check
module Pre = Pre
module Gen = Gen
module Err = Err
module Io = Io
module Parser = Parser
module Lexer = Lexer
module Ver = Ver

type declarations = Absyn.Absyn1.decl list

val pRNG_init : ?seed:int option -> unit -> int

(* With ~check:true, also runs the checks of the polygen executable
   (undefined symbols, cyclic recursion, ...) for symbol start under labels lbs;
   their warnings go to stderr, up to Err.warning_level. *)
val load_decls :
  ?check:bool -> ?lbs:Prelude.LabelSet.t -> ?start:Prelude.symbol ->
  string -> (declarations, string) result

val generate :
  ?lbs:Prelude.LabelSet.t ->
  ?start:Prelude.symbol -> declarations -> string
