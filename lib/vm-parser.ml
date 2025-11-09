open Ast

(* Possible Formats *)

(* Blank Line Only *)
(* Comment only *)
(* Code + Comment *)
(* Do not remove whitespaces from lines *)

let is_empty_line line = String.length line = 0
let remove_comments line = match String.index_opt line '/' with
  | Some i when i+1 < String.length line && line.[i+1] = '/'->
    String.sub line 0 i
  | _ -> line

let trim_line line = String.trim line

let remove_middle_spaces line = 
  String.concat " " (List.filter (fun t -> t <> "") (String.split_on_char ' ' line))

let clean_line line = 
  line |> remove_comments |> trim_line |> remove_middle_spaces

let tokenize line = 
  List.filter (fun t -> t <> "") (String.split_on_char ' ' line)

let segment_of_string s = match s with
  | "argument" -> Argument
  | "local" -> Local
  | "static" -> Static
  | "constant" -> Constant
  | "this" -> This
  | "that" -> That
  | "pointer" -> Pointer
  | "temp" -> Temp
  | _ -> failwith "Invalid Segment Value"

let arithmetic_of_string s = match s with
  | "add" -> Add
  | "sub" -> Sub
  | "neg" -> Neg
  | "eq" -> Eq
  | "gt" -> Gt
  | "lt" -> Lt
  | "and" -> And
  | "or" -> Or
  | "not" -> Not
  | _ -> failwith "Invalid Arithmetic Value"
let parse_line line = match tokenize (clean_line line) with
  | ["push"; str; n] -> Some (Mem (Push((segment_of_string str), int_of_string n)))
  | ["pop"; str; n] -> Some (Mem (Pop ((segment_of_string str), int_of_string n)))
  | [op] when List.mem op ["add"; "sub"; "neg"; "eq"; "gt"; "lt"; "and"; "or"; "not"]-> Some (Arithmetic (arithmetic_of_string op))
  | ["label"; str] -> Some (Flow (Label str))
  | ["goto"; str] -> Some (Flow (Goto str))
  | ["if-goto"; str] -> Some (Flow (IfGoto str))
  | ["function"; str; n] -> Some (Func (Function (str, int_of_string n)))
  | ["call"; str; n] -> Some (Func (Call (str, int_of_string n)))
  | ["return"] -> Some (Func (Return))
  | [] -> None
  | _ -> failwith "Invalid syntax"