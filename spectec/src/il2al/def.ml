open Il.Ast
open Util.Source

type partial = Partial | Total
type helper_clause = clause
type helper_def' = id * helper_clause list * partial
type helper_def = helper_def' phrase
(* (id, lhs, label, rhs, prems) of `lhs ~>_label rhs` *)
type rule_clause = id * exp * exp option * exp * (prem list)
type rule_def' = string * id * rule_clause list
type rule_def = rule_def' phrase
