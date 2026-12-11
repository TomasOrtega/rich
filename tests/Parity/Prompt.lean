import tests.Harness
import Rich.Prompt

namespace Tests.Parity.Prompt
open Rich

/-! Mirrors tests/gen/prompt.py. -/

def showStr (c : Console) (s : String) : IO Unit := c.print (Text.new (PyRepr.pyStrRepr s))
def showInt (c : Console) (n : Int) : IO Unit := c.print (Text.new (toString n))
def showFloat (c : Console) (x : Float) : IO Unit := c.print (Text.new (PyFloat.pyRepr x))
def showBool (c : Console) (b : Bool) : IO Unit := c.print (Text.new (PyRepr.pyBoolRepr b))
def inp (s : String) : IO (Option IO.FS.Stream) := some <$> streamOfString s

def evenKind : PromptKind Int := { IntPrompt.kind with
  validateErrorMessage := "[red]Not a number"
  promptSuffix := " > "
  processResponse := some fun ctx value => do
    let n ← IntPrompt.kind.defaultProcess ctx value
    if n % 2 != 0 then throw (InvalidResponse.mk (.str "[prompt.invalid]Number must be [b]even[/b]"))
    return n }

def cases : Array Case := #[
  { name := "prompt_basic", run := fun c => do
      showStr c (← Prompt.ask "Enter your [bold]name[/bold]" (console := some c) (stream := ← inp "  Will  \n"))
      showStr c (← Prompt.ask (.text (Text.new "Styled prompt" "red")) (console := some c) (stream := ← inp "x\n"))
      showStr c (← Prompt.ask (console := some c) (stream := ← inp "no prompt\n")) },
  { name := "prompt_default", run := fun c => do
      showStr c (← Prompt.ask "Name" (console := some c) (default := some "Paul") (stream := ← inp ""))
      showStr c (← Prompt.ask "Name" (console := some c) (default := some "Paul") (stream := ← inp "\n"))
      showStr c (← Prompt.ask "Name" (console := some c) (default := some "Paul") (showDefault := false) (stream := ← inp ""))
      showStr c (← Prompt.ask "Name" (console := some c) (stream := ← inp "")) },
  { name := "prompt_choices", width := 60, run := fun c => do
      showStr c (← Prompt.ask "Pick a colour" (console := some c) (choices := some ["red", "green", "blue"])
        (stream := ← inp "purple\nGREEN\n green \n"))
      showStr c (← Prompt.ask "Pick" (console := some c) (choices := some ["red", "Green"]) (caseSensitive := false)
        (stream := ← inp "GREEN\n"))
      showStr c (← Prompt.ask "Pick" (console := some c) (choices := some ["a", "b"]) (showChoices := false)
        (default := some "a") (stream := ← inp "c\n\n"))
      showStr c (← Prompt.ask "Pick" (console := some c) (choices := some ["a", "b"]) (default := some "b")
        (stream := ← inp "")) },
  { name := "prompt_int", width := 60, run := fun c => do
      showInt c (← IntPrompt.ask "Age" (console := some c) (stream := ← inp "abc\n1.5\n\n 42 \n"))
      showInt c (← IntPrompt.ask "Age" (console := some c) (default := some 5) (stream := ← inp ""))
      showInt c (← IntPrompt.ask "N" (console := some c) (choices := some ["1", "2", "3"]) (stream := ← inp "4\n2\n"))
      showInt c (← IntPrompt.ask "N" (console := some c) (stream := ← inp "+1_000\n"))
      showInt c (← IntPrompt.ask "N" (console := some c) (stream := ← inp "1__0\n-007\n"))
      showInt c (← IntPrompt.ask "N" (console := some c) (stream := ← inp "123456789012345678901234567890\n")) },
  { name := "prompt_float", width := 60, run := fun c => do
      showFloat c (← FloatPrompt.ask "Ratio" (console := some c) (stream := ← inp "x\n1e3\n"))
      showFloat c (← FloatPrompt.ask "Ratio" (console := some c) (default := some 1.5) (stream := ← inp ""))
      for s in ["  .5", "5.", "-inf", "NaN", "1_0.2_5", "0.1", "1e-400", "1e400", "infinity", "1e5_0"] do
        showFloat c (← FloatPrompt.ask "F" (console := some c) (stream := ← inp (s ++ "\n")))
      showFloat c (← FloatPrompt.ask "F" (console := some c) (stream := ← inp "1._5\n._5\n.\n7\n")) },
  { name := "prompt_confirm", width := 60, run := fun c => do
      showBool c (← Confirm.ask "Continue?" (console := some c) (stream := ← inp "maybe\nY\n"))
      showBool c (← Confirm.ask "Continue?" (console := some c) (default := some true) (stream := ← inp ""))
      showBool c (← Confirm.ask "Continue?" (console := some c) (default := some false) (stream := ← inp ""))
      showBool c (← Confirm.ask "Continue?" (console := some c) (default := some false) (stream := ← inp " n \n"))
      showBool c (← Confirm.ask "Continue?" (console := some c) (showChoices := false) (showDefault := false)
        (default := some true) (stream := ← inp "yes\nN\n"))
      showBool c (← Confirm.ask "Seguir?" (console := some c) (choices := some ["s", "n"]) (default := some true)
        (stream := ← inp "y\nS\n")) },
  { name := "prompt_custom", width := 60, run := fun c => do
      showInt c (← PromptBase.ask evenKind "Even" (console := some c) (stream := ← inp "x\n3\n4\n"))
      showInt c (← PromptBase.ask evenKind "Even" (console := some c) (default := some 2) (stream := ← inp "")) }
]

end Tests.Parity.Prompt
