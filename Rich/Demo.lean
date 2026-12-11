import Rich.Table
import Rich.Syntax
import Rich.Pretty
import Rich.Markdown
import Rich.Panel

/-!
# Demo

Port of `python -m rich` (`rich/__main__.py`): `makeTestCard` builds the feature table, and
`Demo.main` prints it with render timings, as `lake exe rich-demo` does.
-/

namespace Rich.Demo

/-- Python `colorsys.hls_to_rgb`. -/
def hlsToRgb (h l s : Float) : Float × Float × Float :=
  if s == 0.0 then (l, l, l) else
  let m2 := if l ≤ 0.5 then l * (1.0 + s) else l + s - l * s
  let m1 := 2.0 * l - m2
  let v (hue : Float) : Float :=
    let hue := hue - hue.floor
    if hue < 1.0 / 6.0 then m1 + (m2 - m1) * hue * 6.0
    else if hue < 0.5 then m2
    else if hue < 2.0 / 3.0 then m1 + (m2 - m1) * (2.0 / 3.0 - hue) * 6.0
    else m1
  (v (h + 1.0 / 3.0), v h, v (h - 1.0 / 3.0))

/-- rich `Color.from_rgb` with float components (truncated like `int()`). -/
def colorOfFloats (r g b : Float) : Color :=
  Color.fromRgb r.toUInt64.toNat g.toUInt64.toNat b.toUInt64.toNat

/-- The rainbow gradient of the test card (`ColorBox`). -/
def colorBox : Renderable := .custom {
  render := fun _ o => Id.run do
    let mut out : Array Segment := #[]
    let w := o.maxWidth
    for y in [0:5] do
      for x in [0:w] do
        let h := x.toFloat / w.toFloat
        let l := 0.1 + y.toFloat / 5.0 * 0.7
        let (r1, g1, b1) := hlsToRgb h l 1.0
        let (r2, g2, b2) := hlsToRgb h (l + 0.7 / 10.0) 1.0
        let bg := colorOfFloats (r1 * 255.0) (g1 * 255.0) (b1 * 255.0)
        let fg := colorOfFloats (r2 * 255.0) (g2 * 255.0) (b2 * 255.0)
        out := out.push ⟨"▄", some { color := some fg, bgcolor := some bg }, none⟩
      out := out.push Segment.line
    return out
  measure := some fun _ o => ⟨1, o.maxWidth⟩ }

def lorem : String :=
  "Lorem ipsum dolor sit amet, consectetur adipiscing elit. Quisque in metus sed sapien ultricies " ++
  "pretium a at justo. Maecenas luctus velit et auctor maximus."

def code : String :=
  "def iter_last(values: Iterable[T]) -> Iterable[Tuple[bool, T]]:\n" ++
  "    \"\"\"Iterate and generate a tuple with a flag for last value.\"\"\"\n" ++
  "    iter_values = iter(values)\n    try:\n        previous_value = next(iter_values)\n" ++
  "    except StopIteration:\n        return\n    for value in iter_values:\n" ++
  "        yield False, previous_value\n        previous_value = value\n    yield True, previous_value"

def prettyData : PyValue :=
  .dict #[(.str "foo", .list #[.float 3.1427,
      .tuple #[.str "Paul Atreides", .str "Vladimir Harkonnen", .str "Thufir Hawat"]]),
    (.str "atomic", .tuple #[.bool false, .bool true, .none])]

def markdownExample : String :=
  "# Markdown\n\nSupports much of the *markdown* __syntax__!\n\n- Headers\n" ++
  "- Basic formatting: **bold**, *italic*, `code`\n- Block quotes\n- Lists, and more...\n    "

def comparison (r1 r2 : Renderable) : Table :=
  (Table.new (showHeader := false) (padEdge := false) (box := none) (expand := true))
    |>.addColumn "1" (ratio := some 1) |>.addColumn "2" (ratio := some 1)
    |>.addRow [some r1, some r2]

/-- rich `make_test_card`. -/
def makeTestCard : Table := Id.run do
  let mut table := Table.grid (padding := 1) (padEdge := true)
  table := { table with title := some (.str "Rich features") }
  table := table.addColumn "Feature" (noWrap := true) (justify := .center) (style := "bold red")
  table := table.addColumn "Demonstration"
  let colorTable := (Table.new (box := none) (expand := false) (showHeader := false) (showEdge := false)
      (padEdge := false)).addRow [some ("✓ [bold green]4-bit color[/]\n✓ [bold blue]8-bit color[/]\n" ++
      "✓ [bold magenta]Truecolor (16.7 million)[/]\n✓ [bold yellow]Dumb terminals[/]\n" ++
      "✓ [bold cyan]Automatic color conversion" : Cell), some (colorBox : Cell)]
  table := table.addRow [some ("Colors" : Cell), some ((colorTable : Renderable) : Cell)]
  table := table.addRow [some ("Styles" : Cell), some ("All ansi styles: [bold]bold[/], [dim]dim[/], " ++
    "[italic]italic[/italic], [underline]underline[/], [strike]strikethrough[/], [reverse]reverse[/], " ++
    "and even [blink]blink[/]." : Cell)]
  let mut loremTable := Table.grid (padding := 1) (collapsePadding := true)
  loremTable := { loremTable with padEdge := false }
  loremTable := loremTable.addRow [some (Text.new lorem (justify := some .left) (style := "green") : Cell),
    some (Text.new lorem (justify := some .center) (style := "yellow") : Cell),
    some (Text.new lorem (justify := some .right) (style := "blue") : Cell),
    some (Text.new lorem (justify := some .full) (style := "red") : Cell)]
  table := table.addRow [some ("Text" : Cell), some ((Group.new [.text (Text.fromMarkup
    "Word wrap text. Justify [green]left[/], [yellow]center[/], [blue]right[/] or [red]full[/].\n"),
    loremTable]).toRenderable : Cell)]
  table := table.addRow [some ("Asian\nlanguage\nsupport" : Cell),
    some (":flag_for_china:  该库支持中文，日文和韩文文本！\n:flag_for_japan:  ライブラリは中国語、日本語、韓国語のテキストをサポートしています\n" ++
      ":flag_for_south_korea:  이 라이브러리는 중국어, 일본어 및 한국어 텍스트를 지원합니다" : Cell)]
  table := table.addRow [some ("Markup" : Cell), some ("[bold magenta]Rich[/] supports a simple [i]bbcode[/i]-like " ++
    "[b]markup[/b] for [yellow]color[/], [underline]style[/], and emoji! :+1: :apple: :ant: :bear: " ++
    ":baguette_bread: :bus: " : Cell)]
  let mut ex := Table.new (showEdge := false) (showHeader := true) (expand := false)
    (rowStyles := ["none", "dim"]) (box := some Box.SIMPLE)
  ex := ex.addColumn "[green]Date" (style := "green") (noWrap := true)
  ex := ex.addColumn "[blue]Title" (style := "blue")
  ex := ex.addColumn "[cyan]Production Budget" (style := "cyan") (justify := .right) (noWrap := true)
  ex := ex.addColumn "[magenta]Box Office" (style := "magenta") (justify := .right) (noWrap := true)
  ex := ex.addRowOf ["Dec 20, 2019", "Star Wars: The Rise of Skywalker", "$275,000,000", "$375,126,118"]
  ex := ex.addRowOf ["May 25, 2018", "[b]Solo[/]: A Star Wars Story", "$275,000,000", "$393,151,347"]
  ex := ex.addRowOf ["Dec 15, 2017", "Star Wars Ep. VIII: The Last Jedi", "$262,000,000",
    "[bold]$1,332,539,889[/bold]"]
  ex := ex.addRowOf ["May 19, 1999", "Star Wars Ep. [b]I[/b]: [i]The phantom Menace", "$115,000,000",
    "$1,027,044,677"]
  table := table.addRow [some ("Tables" : Cell), some ((ex : Renderable) : Cell)]
  table := table.addRow [some ("Syntax\nhighlighting\n&\npretty\nprinting" : Cell),
    some ((comparison (Syntax.new code "python3" (lineNumbers := true) (indentGuides := true))
      (Pretty.new prettyData (indentGuides := true)) : Renderable) : Cell)]
  table := table.addRow [some ("Markdown" : Cell),
    some ((comparison (.str ("[cyan]" ++ markdownExample)) (Markdown.new markdownExample) : Renderable) : Cell)]
  table := table.addRow [some ("+more!" : Cell),
    some ("Progress bars, columns, styled logging handler, tracebacks, etc..." : Cell)]
  return table

/-- `python -m rich`: print the test card and how long rendering took. -/
def main : IO Unit := do
  let testCard := makeTestCard
  let (scratch, _) ← Console.newBuffer 100 25 (some "truecolor")
  let t0 ← IO.monoNanosNow
  scratch.print testCard
  let t1 ← IO.monoNanosNow
  scratch.print testCard
  let t2 ← IO.monoNanosNow
  let ms (a b : Nat) : String := PyFloat.formatF ((b - a).toFloat / 1.0e6) 1
  let console ← Console.new
  console.print testCard
  console.print s!"[dim]rendered in [not dim]{ms t0 t1}ms[/] (cold cache)"
  console.print s!"[dim]rendered in [not dim]{ms t1 t2}ms[/] (warm cache)"
  console.line
  console.print (Panel.new ("[b magenta]Hope you enjoy using rich for Lean![/]\n\n" ++
      "A port of Python rich by Will McGugan and contributors:\n\n" ++
      "[cyan]https://github.com/Textualize/rich[/cyan]")
    (borderStyle := "green") (title := some (.str "rich for Lean 4")) (padding := ((1, 2) : Nat × Nat)))

end Rich.Demo
