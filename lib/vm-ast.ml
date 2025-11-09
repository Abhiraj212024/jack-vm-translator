type segment = 
  | Argument | Local | Static | Constant | This | That | Pointer | Temp

type mem_access = 
  | Push of segment * int
  | Pop of segment * int

type arithmetic = 
  | Add | Sub | Neg
  | Eq | Gt | Lt
  | And | Or | Not

type flow = 
  | Label of string
  | Goto of string
  | IfGoto of string

type function_cmd = 
  | Function of string * int
  | Call of string * int
  | Return

type command = 
  | Mem of mem_access
  | Arithmetic of arithmetic
  | Flow of flow
  | Func of function_cmd