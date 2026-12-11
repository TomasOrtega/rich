import Std.Data.HashMap
import Rich.Style
import Rich.Data.DefaultStyles

/-!
# Themes

A theme maps style names (like `"repr.number"` or `"table.header"`) to styles
(rich `theme.py`, `default_styles.py`).
-/

namespace Rich

/-- rich's default styles. -/
def DEFAULT_STYLES : Thunk (Std.HashMap String Style) := Thunk.mk fun _ =>
  (Rich.Data.defaultStylesBlob.splitOn "\n").foldl (init := {}) fun m line =>
    match line.splitOn "\t" with
    | [k, v] => match Style.parse? v with
      | .ok s => m.insert k s
      | .error _ => m
    | _ => m

/-- Default style definitions as `(name, definition)` pairs, in rich's order. -/
def defaultStyleDefinitions : List (String × String) :=
  (Rich.Data.defaultStylesBlob.splitOn "\n").filterMap fun line =>
    match line.splitOn "\t" with
    | [k, v] => some (k, v)
    | _ => none

/-- A collection of named styles (rich `Theme`). -/
structure Theme where
  styles : Std.HashMap String Style

namespace Theme

instance : Inhabited Theme := ⟨⟨{}⟩⟩

/-- Create a theme; with `inherit` (the default) it extends rich's default styles. -/
def new (styles : List (String × StyleLike) := []) (inherit := true) : Theme :=
  let base := if inherit then DEFAULT_STYLES.get else {}
  ⟨styles.foldl (init := base) fun m (k, v) =>
    match v with
    | .style s => m.insert k s
    | .name d => match Style.parse? d with
      | .ok s => m.insert k s
      | .error _ => m⟩

/-- rich's default theme. -/
def default : Theme := ⟨DEFAULT_STYLES.get⟩

/-- An INI-style config (`[styles]` section), as rich's `Theme.config`. -/
def config (t : Theme) : String :=
  let items := t.styles.toList.toArray.qsort (fun a b => a.1 < b.1)
  "[styles]\n" ++ "\n".intercalate (items.toList.map fun (k, v) => s!"{k} = {v}")

/-- Parse an INI-style theme file (`[styles]` section with `name = style` lines). -/
def fromConfig (contents : String) (inherit := true) : Except String Theme := do
  let mut inStyles := false
  let mut styles : List (String × StyleLike) := []
  for raw in contents.splitOn "\n" do
    let line := strip raw
    if line.isEmpty || line.startsWith "#" || line.startsWith ";" then continue
    if line.startsWith "[" then
      inStyles := line == "[styles]"
      continue
    if !inStyles then continue
    let sepIdx := line.toList.findIdx? (fun c => c == '=' || c == ':')
    match sepIdx with
    | some i =>
      let k := (strip (slice line 0 i)).toLower
      let v := strip (sliceFrom line (i + 1))
      match Style.parse? v with
      | .ok s => styles := styles ++ [(k, .style s)]
      | .error e => throw s!"invalid style for '{k}': {e}"
    | none => throw s!"invalid line in theme config: {line}"
  return new styles inherit

/-- Read a theme from an INI-style file. -/
def read (path : System.FilePath) (inherit := true) : IO Theme := do
  match fromConfig (← IO.FS.readFile path) inherit with
  | .ok t => return t
  | .error e => throw (IO.userError e)

end Theme

/-- A stack of themes (rich `ThemeStack`). -/
structure ThemeStack where
  entries : Array (Std.HashMap String Style)

namespace ThemeStack
instance : Inhabited ThemeStack := ⟨⟨#[{}]⟩⟩
def new (t : Theme) : ThemeStack := ⟨#[t.styles]⟩
def current (s : ThemeStack) : Std.HashMap String Style := s.entries.back!
def get? (s : ThemeStack) (name : String) : Option Style := s.current.get? name
def push (s : ThemeStack) (t : Theme) (inherit := true) : ThemeStack :=
  ⟨s.entries.push (if inherit then t.styles.fold (init := s.current) fun m k v => m.insert k v else t.styles)⟩
def pop (s : ThemeStack) : Except String ThemeStack :=
  if s.entries.size ≤ 1 then .error "Unable to pop base theme" else .ok ⟨s.entries.pop⟩
end ThemeStack

end Rich
