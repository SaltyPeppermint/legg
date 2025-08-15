import Legg.Id


class Language (α : Type) extends BEq α, Hashable α where
  -- returns the parsed input in order of presedenceand the expected number of children
  from_str : String → Option (Array (α × Nat))


inductive RecursiveExpr (α : Type) [Language α] : Type where
  | leaf (val : α): RecursiveExpr α
  | node (val : α) (children : Array (RecursiveExpr α)): RecursiveExpr α
deriving Repr, BEq, Hashable

def RecursiveExpr.join [Language α] (new_root : α) (left right : RecursiveExpr α): RecursiveExpr α :=
  let children := #[left, right]
  .node new_root children



inductive RecExpr (l : Type) [Language l]  where
  | empty
  | leaf (value : l) : RecExpr l
  | node (self : l) (children : Array (RecExpr l)) : RecExpr l
deriving Repr
