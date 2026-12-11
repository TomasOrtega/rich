import Rich.Console

/-!
# Pager

Show console output in a pager (rich `pager.py`, and the `Console.pager` context manager).

```lean
console.withPagerUsing (do
  for i in [0:100] do console.print s!"line {i}") (styles := true)
```

* `Pager` is rich's abstract `Pager` class: a structure holding the `show` function (named
  `display` here, since `show` is a Lean keyword).
* `SystemPager` follows Python's `pydoc.pager` (3.14): if stdin and stdout are not both
  terminals the text is written to stdout; otherwise `$MANPAGER`/`$PAGER`, then `pager`,
  `less` or `more` (the first found on `PATH`) is run through `sh -c`, with the same `LESS`
  prompt settings as pydoc. pydoc's built-in interactive `tty_pager` fallback is replaced by
  plain output.
* `Console.withPagerUsing` is rich's `with console.pager(pager, styles, links):`. The core
  `Console.withPager` always pipes to `$PAGER`/`less -r`; this version accepts any `Pager` and,
  like rich, writes the captured output to the console normally if the action throws.
-/

namespace Rich

/-- Something that can display text (rich `Pager`). -/
structure Pager where
  /-- Show content in the pager (rich `Pager.show`). -/
  display : String → IO Unit

namespace Pager

/-- pydoc's `plain`: remove backspace overstrike formatting (`re.sub('.\b', '', text)`). -/
def plain (text : String) : String := Id.run do
  if !text.contains '\x08' then return text
  let cs := text.toList.toArray
  let mut out := ""
  let mut i := 0
  while i < cs.size do
    if i + 1 < cs.size && cs[i]! != '\n' && cs[i+1]! == '\x08' then i := i + 2
    else
      out := out.push cs[i]!
      i := i + 1
  return out

/-- pydoc's `escape_less`. -/
def escapeLess (s : String) : String :=
  String.join (s.toList.map fun c => if c == '?' || c == ':' || c == '.' || c == '%' || c == '\\' then "\\" ++ c.toString else c.toString)

/-- The `LESS` environment value pydoc's `pipe_pager` sets. -/
def lessEnv (title : String := "") : String :=
  let title := if title.isEmpty then title else title ++ " "
  let prompt := " " ++ escapeLess title ++ "?ltline %lt?L/%L.:byte %bB?s/%s..?e (END):?pB %pB\\%.. (press h for help or q to quit)"
  "-RmPm" ++ prompt ++ "$PM" ++ prompt ++ "$"

private def feed (h : IO.FS.Handle) (s : String) : IO Unit := do
  try
    h.putStr s
    h.flush
  catch _ => pure ()

/-- pydoc's `pipe_pager`: feed text to a shell command's stdin. -/
def pipePager (text : String) (cmd : String) (title : String := "") : IO Unit := do
  let args : IO.Process.SpawnArgs := {
    cmd := "sh", args := #["-c", cmd], stdin := .piped, stdout := .inherit, stderr := .inherit,
    env := #[("LESS", some (lessEnv title))] }
  let child ← IO.Process.spawn args
  let (stdin, child) ← child.takeStdin
  feed stdin text
  let _ ← child.wait

/-- pydoc's `plain_pager`: write the text to stdout. -/
def plainPager (text : String) : IO Unit := do
  let out ← IO.getStdout
  out.putStr (plain text)
  out.flush

private def commandExists (name : String) : IO Bool := do
  try
    let r ← IO.Process.output { cmd := "sh", args := #["-c", s!"command -v {name} >/dev/null 2>&1"] }
    return r.exitCode == 0
  catch _ => return false

/-- Show text the way Python's `pydoc.pager` does (see module docs). -/
def systemShow (text : String) : IO Unit := do
  let interactive ← try pure ((← (← IO.getStdin).isTty) && (← (← IO.getStdout).isTty)) catch _ => pure false
  if !interactive then return ← plainPager text
  let env (n : String) : IO String := return (← IO.getEnv n).getD ""
  let manPager ← env "MANPAGER"
  let usePager ← if manPager.isEmpty then env "PAGER" else pure manPager
  let term ← env "TERM"
  let dumb := term == "dumb" || term == "emacs"
  if !usePager.isEmpty then
    return ← pipePager (if dumb then plain text else text) usePager
  if dumb then return ← plainPager text
  for cmd in ["pager", "less", "more"] do
    if ← commandExists cmd then return ← pipePager text cmd
  plainPager text

end Pager

/-- Uses the pager installed on the system (rich `SystemPager`). -/
def SystemPager : Pager := ⟨Pager.systemShow⟩

namespace Console

/-- Capture output printed by `act` and show it with `pager` (rich `Console.pager` context
manager). Styles are stripped unless `styles`; links are stripped unless `links` (when
`styles`). If `act` throws, the captured output is written to the console and the error is
re-thrown, as in rich. -/
def withPagerUsing (c : Console) (act : IO α) (pager : Pager := SystemPager) (styles := false)
    (links := false) : IO α := do
  c.enterBuffer
  let result ← try act catch e =>
    c.exitBuffer
    throw e
  let st ← c.state.get
  let buffer := st.buffer
  c.state.modify fun s => { s with buffer := #[] }
  let segs := if !styles then Segment.stripStyles buffer else if !links then Segment.stripLinks buffer else buffer
  let content := c.renderBuffer segs
  try pager.display content finally c.exitBuffer
  return result

end Console
end Rich
