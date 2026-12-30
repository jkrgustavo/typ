type subst = (string * Ast.typ) list

val apply_subst: subst -> Ast.typ -> Ast.typ

val compose: subst -> subst -> subst

val unify: Ast.typ -> Ast.typ -> subst
