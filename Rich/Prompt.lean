import Rich.Console
import Rich.PyFloat
import Rich.PyNumber
import Rich.PyRepr

/-!
# Prompts (rich `prompt.py`)

Ask the user for input, re-asking until the response is valid:

```lean
def main : IO Unit := do
  let name ← Prompt.ask "Enter your [bold]name[/bold]" (default := some "Paul Atreides")
  let pet ← Prompt.ask "Pick a pet" (choices := some ["cat", "dog"]) (caseSensitive := false)
  let age ← IntPrompt.ask "Age"
  let ok ← Confirm.ask "Continue?" (default := some true)
  IO.println s!"{name} {pet} {age} {ok}"
```

`PromptBase α` mirrors rich's generic `PromptBase`; `Prompt` (`String`), `IntPrompt` (`Int`),
`FloatPrompt` (`Float`) and `Confirm` (`Bool`) are its subclasses, each described by a
`PromptKind` (rich's class attributes and overridable methods). Customize a prompt like a rich
subclass by changing a kind:

```lean
-- rich: class EvenPrompt(IntPrompt): def process_response(self, value): ...
def evenKind : PromptKind Int := { IntPrompt.kind with
  processResponse := some fun ctx value => do
    let n ← IntPrompt.kind.process ctx value
    if n % 2 != 0 then throw ⟨"[prompt.invalid]Number must be even"⟩
    return n }
#eval do let n ← (← PromptBase.new evenKind "Even number").call; IO.println n
```

`stream` (rich's `stream=`) reads input from any `IO.FS.Stream` instead of stdin. As with
rich, a line read from a stream keeps its newline, so an empty line is the response `""` and
only end of input selects the default; from stdin (rich's `input()`), an empty line selects
the default.

Differences from Python: with `password := true` rich reads from the terminal (`getpass`),
ignoring `stream`; here a given `stream` is read (without echo concerns), otherwise stdin
with echo turned off (`stty -echo`). Reaching end of input when no default is set and the
response is invalid raises an error instead of looping forever as rich does. Case-insensitive
choice matching folds ASCII letters only. `int()`/`float()` parsing accepts ASCII digits only.
-/

namespace Rich

/-- Base error of prompts (rich `PromptError`). -/
structure PromptError where
  message : String
  deriving Repr, Inhabited

/-- Raised (thrown) by response processing to print `message` and ask again
(rich `InvalidResponse`). `message` is console markup if a string. -/
structure InvalidResponse where
  message : TextType
  deriving Inhabited

instance : Coe String InvalidResponse := ⟨fun s => ⟨.str s⟩⟩

/-- Settings visible to `PromptKind` overrides (rich's `self.choices`, `self.case_sensitive`
and the error messages). -/
structure PromptContext where
  choices : Option (List String) := none
  caseSensitive : Bool := true
  validateErrorMessage : String := "[prompt.invalid]Please enter a valid value"
  illegalChoiceMessage : String := "[prompt.invalid.choice]Please select one of the available options"

/-- The behavior of a kind of prompt: the class attributes and overridable methods of a rich
`PromptBase` subclass. -/
structure PromptKind (α : Type) where
  /-- Convert a stripped response (rich `response_type(value)`); `none` where Python raises
  `ValueError`. -/
  responseType : String → Option α
  /-- `str(value)`, for showing the default. -/
  showValue : α → String
  validateErrorMessage : String := "[prompt.invalid]Please enter a valid value"
  illegalChoiceMessage : String := "[prompt.invalid.choice]Please select one of the available options"
  promptSuffix : String := ": "
  /-- Class-level choices (rich `Confirm.choices`). -/
  choices : Option (List String) := none
  /-- Override of `render_default`. -/
  renderDefault : Option (PromptContext → α → Text) := none
  /-- Override of `process_response`. -/
  processResponse : Option (PromptContext → String → Except InvalidResponse α) := none
  /-- rich `pre_prompt` hook, run before each prompt. -/
  prePrompt : IO Unit := pure ()

namespace PromptKind

/-- rich `PromptBase.check_choice`. -/
def checkChoice (ctx : PromptContext) (value : String) : Bool :=
  let choices := ctx.choices.getD []
  if ctx.caseSensitive then choices.contains (strip value)
  else (choices.map String.toLower).contains (strip value).toLower

/-- rich's default `PromptBase.process_response`. -/
def defaultProcess (k : PromptKind α) (ctx : PromptContext) (value : String) : Except InvalidResponse α := do
  let value := strip value
  let some rv := k.responseType value | throw ⟨.str ctx.validateErrorMessage⟩
  match ctx.choices with
  | none => return rv
  | some choices =>
    if !checkChoice ctx value then throw ⟨.str ctx.illegalChoiceMessage⟩
    if !ctx.caseSensitive then
      let lowered := choices.map String.toLower
      match lowered.idxOf? value.toLower with
      | some i =>
        match k.responseType choices[i]! with
        | some v => return v
        | none => throw ⟨.str ctx.validateErrorMessage⟩
      | none => return rv
    return rv

/-- rich `process_response`: the kind's override if any, else the default. -/
def process (k : PromptKind α) (ctx : PromptContext) (value : String) : Except InvalidResponse α :=
  match k.processResponse with
  | some f => f ctx value
  | none => k.defaultProcess ctx value

end PromptKind

/-- A prompt (rich `PromptBase`): settings plus the kind's behavior. -/
structure PromptBase (α : Type) where
  kind : PromptKind α
  console : Console
  prompt : Text
  password : Bool := false
  /-- Choices: given ones, else the kind's (rich `self.choices`). -/
  choices : Option (List String) := none
  caseSensitive : Bool := true
  showDefault : Bool := true
  showChoices : Bool := true

namespace PromptBase

/-- Create a prompt (rich `PromptBase.__init__`). A string prompt is console markup styled
`prompt`. Uses the global console if none is given. -/
def new (kind : PromptKind α) (prompt : TextType := .str "") (console : Option Console := none)
    (password := false) (choices : Option (List String) := none) (caseSensitive := true)
    (showDefault := true) (showChoices := true) : IO (PromptBase α) := do
  let console ← match console with
    | some c => pure c
    | none => getConsole
  let prompt := match prompt with
    | .str s => Text.fromMarkup s (style := "prompt")
    | .text t => t
  return { kind, console, prompt, password, choices := choices <|> kind.choices, caseSensitive,
           showDefault, showChoices }

/-- The context passed to kind overrides. -/
def context (p : PromptBase α) : PromptContext :=
  { choices := p.choices, caseSensitive := p.caseSensitive,
    validateErrorMessage := p.kind.validateErrorMessage, illegalChoiceMessage := p.kind.illegalChoiceMessage }

/-- rich `render_default`: `(default)` styled `prompt.default`. -/
def renderDefault (p : PromptBase α) (default : α) : Text :=
  match p.kind.renderDefault with
  | some f => f p.context default
  | none => Text.new s!"({p.kind.showValue default})" "prompt.default"

/-- rich `make_prompt`: the prompt text with choices, default and suffix. -/
def makePrompt (p : PromptBase α) (default : Option α) : Text := Id.run do
  let mut prompt := { p.prompt with end_ := "" }
  if p.showChoices then
    if let some cs := p.choices then
      if !cs.isEmpty then
        prompt := prompt.appendStr " "
        prompt := prompt.appendStr ("[" ++ "/".intercalate cs ++ "]") "prompt.choices"
  if let some d := default then
    if p.showDefault then
      prompt := prompt.appendStr " "
      prompt := prompt.appendText (p.renderDefault d)
  return prompt.appendStr p.kind.promptSuffix

/-- rich `PromptBase.get_input` / `Console.input` with a `Text` prompt: print the prompt, then
read a line from `stream` (newline kept, `""` at end of input) or from stdin (newline removed,
like Python's `input()`; fails at end of input). -/
def getInput (console : Console) (prompt : Text) (password : Bool) (stream : Option IO.FS.Stream := none) :
    IO String := do
  if !prompt.isEmpty then console.print prompt (end_ := "")
  match stream with
  | some s => s.getLine
  | none =>
    if password then console.input "" (password := true)
    else
      let line ← (← IO.getStdin).getLine
      if line.isEmpty then throw (IO.userError "EOFError: EOF when reading a line")
      return if line.endsWith "\n" then (line.dropEnd 1).toString else line

/-- rich `check_choice`. -/
def checkChoice (p : PromptBase α) (value : String) : Bool := PromptKind.checkChoice p.context value

/-- rich `process_response`. -/
def processResponse (p : PromptBase α) (value : String) : Except InvalidResponse α :=
  p.kind.process p.context value

/-- rich `on_validate_error`: print the error message (markup enabled). -/
def onValidateError (p : PromptBase α) (_value : String) (error : InvalidResponse) : IO Unit :=
  match error.message with
  | .str s => p.console.print s (markup := some true)
  | .text t => p.console.print t (markup := some true)

/-- Ask until the response is valid (rich `PromptBase.__call__`). An empty response returns
`default` if one is given. -/
def call (p : PromptBase α) (default : Option α := none) (stream : Option IO.FS.Stream := none) : IO α := do
  repeat
    p.kind.prePrompt
    let prompt := p.makePrompt default
    let value ← getInput p.console prompt p.password stream
    if value.isEmpty then
      if let some d := default then return d
    match p.processResponse value with
    | .ok v => return v
    | .error err =>
      p.onValidateError value err
      if value.isEmpty && stream.isSome then
        throw (IO.userError "EOFError: end of input while prompting")
  throw (IO.userError "unreachable")

/-- Create a prompt and ask (rich `PromptBase.ask`). -/
def ask (kind : PromptKind α) (prompt : TextType := .str "") (console : Option Console := none)
    (password := false) (choices : Option (List String) := none) (caseSensitive := true)
    (showDefault := true) (showChoices := true) (default : Option α := none)
    (stream : Option IO.FS.Stream := none) : IO α := do
  let p ← PromptBase.new kind prompt console password choices caseSensitive showDefault showChoices
  p.call default stream

end PromptBase

/-! ### `Prompt`: a prompt for a string -/
namespace Prompt
/-- rich `Prompt` (response type `str`). -/
def kind : PromptKind String := { responseType := some, showValue := id }

/-- Ask for a string (rich `Prompt.ask`). -/
def ask (prompt : TextType := .str "") (console : Option Console := none) (password := false)
    (choices : Option (List String) := none) (caseSensitive := true) (showDefault := true)
    (showChoices := true) (default : Option String := none) (stream : Option IO.FS.Stream := none) :
    IO String :=
  PromptBase.ask kind prompt console password choices caseSensitive showDefault showChoices default stream
end Prompt

/-! ### `IntPrompt`: a prompt for an integer -/
namespace IntPrompt
/-- rich `IntPrompt` (response type `int`). -/
def kind : PromptKind Int :=
  { responseType := PyNumber.parseInt?, showValue := toString,
    validateErrorMessage := "[prompt.invalid]Please enter a valid integer number" }

/-- Ask for an integer (rich `IntPrompt.ask`). -/
def ask (prompt : TextType := .str "") (console : Option Console := none) (password := false)
    (choices : Option (List String) := none) (caseSensitive := true) (showDefault := true)
    (showChoices := true) (default : Option Int := none) (stream : Option IO.FS.Stream := none) : IO Int :=
  PromptBase.ask kind prompt console password choices caseSensitive showDefault showChoices default stream
end IntPrompt

/-! ### `FloatPrompt`: a prompt for a float -/
namespace FloatPrompt
/-- rich `FloatPrompt` (response type `float`). -/
def kind : PromptKind Float :=
  { responseType := PyNumber.parseFloat?, showValue := PyFloat.pyRepr,
    validateErrorMessage := "[prompt.invalid]Please enter a number" }

/-- Ask for a float (rich `FloatPrompt.ask`). -/
def ask (prompt : TextType := .str "") (console : Option Console := none) (password := false)
    (choices : Option (List String) := none) (caseSensitive := true) (showDefault := true)
    (showChoices := true) (default : Option Float := none) (stream : Option IO.FS.Stream := none) : IO Float :=
  PromptBase.ask kind prompt console password choices caseSensitive showDefault showChoices default stream
end FloatPrompt

/-! ### `Confirm`: a yes/no prompt -/
namespace Confirm
/-- rich `Confirm` (`y`/`n` choices). -/
def kind : PromptKind Bool :=
  { responseType := fun s => some !s.isEmpty, showValue := PyRepr.pyBoolRepr,
    validateErrorMessage := "[prompt.invalid]Please enter Y or N",
    choices := some ["y", "n"],
    renderDefault := some fun ctx d =>
      let cs := ctx.choices.getD ["y", "n"]
      Text.new (if d then s!"({cs[0]!})" else s!"({cs[1]!})") "prompt.default",
    processResponse := some fun ctx value => do
      let value := (strip value).toLower
      let cs := ctx.choices.getD []
      if !cs.contains value then throw ⟨.str ctx.validateErrorMessage⟩
      return value == cs.headD "" }

/-- Ask a yes/no question (rich `Confirm.ask`). -/
def ask (prompt : TextType := .str "") (console : Option Console := none) (password := false)
    (choices : Option (List String) := none) (caseSensitive := true) (showDefault := true)
    (showChoices := true) (default : Option Bool := none) (stream : Option IO.FS.Stream := none) : IO Bool :=
  PromptBase.ask kind prompt console password choices caseSensitive showDefault showChoices default stream
end Confirm

/-- A stream that reads from a string, for scripted input (like Python's `io.StringIO`). -/
def streamOfString (s : String) : IO IO.FS.Stream := do
  let buf ← IO.mkRef ({ data := s.toUTF8 } : IO.FS.Stream.Buffer)
  return IO.FS.Stream.ofBuffer buf

end Rich
