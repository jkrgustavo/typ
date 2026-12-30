open Ast

module Env = Map.Make (String)

type scheme = { 
  vars: string list; 
  ty: typ 
} [@@deriving show { with_path = false }]

type ctor_info = {
  type_params: string list;
  arg_typs: typ list;
  ret_typ: typ;
} [@@deriving show { with_path = false }]

type type_info = {
  params: string list;
  variants: (string * typ list) list;
} [@@deriving show { with_path = false }]
