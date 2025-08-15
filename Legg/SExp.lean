import Lean


inductive SExpr where
  | atom (val : String)
  | list (vals : List SExpr)
  deriving Repr, BEq, Inhabited

namespace SExprParser

-- Parser Monad
abbrev Parser := StateT (String) (Except String)

-- CONSUME NOMNOM
def consume (n : Nat) : Parser Unit := do
  let st ← get
  let shortened := st.drop n
  set shortened

-- Check if we're done
def eof : Parser Unit := do
  let st ← get
  if st.isEmpty then
    pure ()
  else
    throw s!"Expected end of input, found '{st}'"

-- Parse a specific character
def pchar (c : Char) : Parser String := do
  let st ← get
  match st.get? ⟨0⟩ with
  | some c_front =>
    if c == c_front then
      consume 1
      pure c.toString
    else
      throw s!"Expected '{c}', found '{c_front}'"
  | none => throw "Unexpected end of input"

-- Parse a single character satisfying a predicate
def satisfy (p : Char → Bool) : Parser Char := do
  let st ← get
  if st.isEmpty then throw "unexpected end of input"
  let c := st.front
  if p c then
    modify (·.drop 1)
    pure c
  else throw s!"unexpected character '{c}'"

-- Eat up those whitespaces
def whitespace : Parser Unit := do
  let st ← get
  let remaining := st.dropWhile Char.isWhitespace
  consume (st.length - remaining.length)

-- Parse a specific string
def pstring (s : String) : Parser String := do
  let input ← get
  if s.isPrefixOf input then
    consume s.length
    pure s
  else
    throw s!"Expected '{s}'"

-- One or many combinator
def many1 (p : Char → Bool) : Parser String := do
  let input ← get
  if input.isEmpty then
    throw "Expected at least one character"
  else
    let res := input.takeWhile p
    if res.isEmpty then
      throw "Expected at least one character"
    else
      consume res.length
      pure res

-- Parse an atom (non-whitespace, non-parenthesis characters)
def atom : Parser SExpr := do
  let s ← many1 (fun c => !c.isWhitespace && c != '(' && c != ')')
  pure <| SExpr.atom s

mutual
-- Parse a list
partial def list : Parser SExpr := do
  pchar '(' *> whitespace
  let vals ← many
  pchar ')' *> whitespace
  pure <| SExpr.list vals


-- Parse many s-expressions (zero or more)
partial def many : Parser (List SExpr) := do
  whitespace
  let input ← get
  if input.isEmpty || input.startsWith ")" then
    pure []
  else
    let hd ← sexpr
    let tl ← many
    pure (hd :: tl)


-- Parse a single s-expression (atom or list)
partial def sexpr : Parser SExpr := do
  whitespace
  let input ← get
  if input.isEmpty then
    throw "Unexpected end of input"
  else if input.startsWith "(" then
    list
  else
    atom

end

-- Top-level wrapper thingy
def parse (input : String) : Except String SExpr :=
  let initState := input
  match (sexpr <* eof).run initState with
  | Except.ok (res, _) => Except.ok res
  | Except.error err => Except.error err

end SExprParser

-- Example usage
def example1 := "(hello (world 123) ())"
def example2 := " (I (am a nested (s (expression)) ) ) "

#eval! SExprParser.parse example1
-- Except.ok (list [atom "hello", list [atom "world", atom "123"], list []])

#eval! SExprParser.parse example2
-- Except.ok (list [atom "a", list [atom "nested", list [atom "s", list [atom "expression"]]]])

#eval! SExprParser.parse "(invalid"
-- Except.error "Expected ')', found ''" (unterminated list)
