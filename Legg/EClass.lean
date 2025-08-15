import Legg.Language
import Legg.Id


structure ENode (α : Type) [Language α] where
  children: Array EClassId
deriving Repr, BEq, Hashable

def ENode.size [Language α] (l : ENode α) : Nat :=
  Array.size l.children

def ENode.is_leaf [Language α] (l : ENode α): Bool :=
  Array.isEmpty l.children

structure EClass (α β : Type) [Language α] where
  -- EClass Id
  id: EClassId
  -- The equivalent node in the eclass
  nodes: Array (ENode α)
  -- Data associated with the enode
  data: β
  -- Parents of the EClass
  parents: Array EClassId
deriving Repr, BEq, Hashable

def EClass.leaves [Language α] (e : EClass α β) : Array (ENode α) :=
  -- The value is the filtered array
  Array.filter ENode.is_leaf e.nodes

def EClass.is_empty [Language α] (e : EClass α β): Bool := e.nodes.isEmpty

def EClass.size  [Language α] (e : EClass α β): Nat := e.nodes.size

def EClass.add_node [Language α]
 (old : EClass α β) (new_node : ENode α) : Except String (EClass α β) :=
  -- Check if the new leaves are still unique
  if !old.nodes.contains new_node then
    let new_nodes := old.nodes.push new_node
    -- Success: Construct a new EClass with updated fields and proofs
    Except.ok {
      old with
      nodes := new_nodes,
    }
  else
    -- Failure: Return an error message
    Except.error "Adding this node would create duplicate leaves"
