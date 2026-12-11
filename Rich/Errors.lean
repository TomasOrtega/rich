/-!
# Errors (rich `errors.py`)

rich's exception classes as one inductive type. Python's class hierarchy is kept as predicates:
`ConsoleError` is the base of `StyleSyntaxError`, `StyleStackError`, `NotRenderableError`,
`MarkupError`, `LiveError` and `NoAltScreen`; `StyleError` is the base of `MissingStyle`.

In `IO`, an error is thrown as `IO.userError "<ClassName>: <message>"` (the convention the core
already uses, e.g. `MarkupError: …` from `Console.print`), and `RichError.ofIOError?` recovers
it:

```lean
try console.print "[bold]oops[/italic]"
catch e => match RichError.ofIOError? e with
  | some err => if err.isConsoleError then IO.eprintln s!"console error: {err.message}"
  | none => throw e
```
-/

namespace Rich

/-- An error raised by rich (rich `errors.py`). -/
inductive RichError where
  | consoleError (message : String)
  | styleError (message : String)
  | styleSyntaxError (message : String)
  | missingStyle (message : String)
  | styleStackError (message : String)
  | notRenderableError (message : String)
  | markupError (message : String)
  | liveError (message : String)
  | noAltScreen (message : String)
  deriving Repr, Inhabited, BEq

namespace RichError

/-- The Python class name. -/
def name : RichError → String
  | .consoleError _ => "ConsoleError"
  | .styleError _ => "StyleError"
  | .styleSyntaxError _ => "StyleSyntaxError"
  | .missingStyle _ => "MissingStyle"
  | .styleStackError _ => "StyleStackError"
  | .notRenderableError _ => "NotRenderableError"
  | .markupError _ => "MarkupError"
  | .liveError _ => "LiveError"
  | .noAltScreen _ => "NoAltScreen"

/-- The message (Python `str(error)`). -/
def message : RichError → String
  | .consoleError m | .styleError m | .styleSyntaxError m | .missingStyle m | .styleStackError m
  | .notRenderableError m | .markupError m | .liveError m | .noAltScreen m => m

/-- Build an error from its class name and message. -/
def ofName? (name message : String) : Option RichError :=
  match name with
  | "ConsoleError" => some (.consoleError message)
  | "StyleError" => some (.styleError message)
  | "StyleSyntaxError" => some (.styleSyntaxError message)
  | "MissingStyle" => some (.missingStyle message)
  | "StyleStackError" => some (.styleStackError message)
  | "NotRenderableError" => some (.notRenderableError message)
  | "MarkupError" => some (.markupError message)
  | "LiveError" => some (.liveError message)
  | "NoAltScreen" => some (.noAltScreen message)
  | _ => none

/-- `isinstance(error, ConsoleError)`. -/
def isConsoleError : RichError → Bool
  | .consoleError _ | .styleSyntaxError _ | .styleStackError _ | .notRenderableError _
  | .markupError _ | .liveError _ | .noAltScreen _ => true
  | _ => false

/-- `isinstance(error, StyleError)`. -/
def isStyleError : RichError → Bool
  | .styleError _ | .missingStyle _ => true
  | _ => false

instance : ToString RichError := ⟨message⟩

/-- As an `IO.Error`: `IO.userError "<ClassName>: <message>"`. -/
def toIOError (e : RichError) : IO.Error := IO.userError s!"{e.name}: {e.message}"

instance : Coe RichError IO.Error := ⟨toIOError⟩

/-- Throw in `IO` (Python `raise`). -/
def throwIO (e : RichError) : IO α := throw e.toIOError

/-- Recover a rich error from an `IO.Error` thrown as `"<ClassName>: <message>"`. -/
def ofIOError? (e : IO.Error) : Option RichError :=
  let s := toString e
  match s.splitOn ": " with
  | name :: rest@(_ :: _) => ofName? name (": ".intercalate rest)
  | _ => none

end RichError
end Rich
