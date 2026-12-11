import Rich.ConsoleBase

/-!
# Box styles

Characters for drawing boxes around panels and tables (rich `box.py`).
Each box is defined by 8 lines of 4 characters:

```
top        ┌─┬┐
head       │ ││
head_row   ├─┼┤
mid        │ ││
row        ├─┼┤
foot_row   ├─┼┤
foot       │ ││
bottom     └─┴┘
```
-/

namespace Rich

/-- A set of box-drawing characters (rich `Box`). -/
structure Box where
  name : String
  topLeft : String
  top : String
  topDivider : String
  topRight : String
  headLeft : String
  headVertical : String
  headRight : String
  headRowLeft : String
  headRowHorizontal : String
  headRowCross : String
  headRowRight : String
  midLeft : String
  midVertical : String
  midRight : String
  rowLeft : String
  rowHorizontal : String
  rowCross : String
  rowRight : String
  footRowLeft : String
  footRowHorizontal : String
  footRowCross : String
  footRowRight : String
  footLeft : String
  footVertical : String
  footRight : String
  bottomLeft : String
  bottom : String
  bottomDivider : String
  bottomRight : String
  ascii : Bool := false
  deriving Repr, Inhabited

instance : BEq Box := ⟨fun a b => a.name == b.name⟩

/-- Which row separator to draw. -/
inductive RowLevel where
  | head | row | foot | mid
  deriving BEq, Repr, Inhabited

namespace Box

/-- Build a box from rich's 8-line definition. -/
def ofString (name : String) (box : String) (ascii := false) : Box :=
  let ls := (box.splitOn "\n").toArray.map fun l => (l.toList.map Char.toString).toArray
  let c (i j : Nat) : String := (ls[i]!)[j]!
  { name, ascii,
    topLeft := c 0 0, top := c 0 1, topDivider := c 0 2, topRight := c 0 3,
    headLeft := c 1 0, headVertical := c 1 2, headRight := c 1 3,
    headRowLeft := c 2 0, headRowHorizontal := c 2 1, headRowCross := c 2 2, headRowRight := c 2 3,
    midLeft := c 3 0, midVertical := c 3 2, midRight := c 3 3,
    rowLeft := c 4 0, rowHorizontal := c 4 1, rowCross := c 4 2, rowRight := c 4 3,
    footRowLeft := c 5 0, footRowHorizontal := c 5 1, footRowCross := c 5 2, footRowRight := c 5 3,
    footLeft := c 6 0, footVertical := c 6 2, footRight := c 6 3,
    bottomLeft := c 7 0, bottom := c 7 1, bottomDivider := c 7 2, bottomRight := c 7 3 }

/-- The 8-line definition string (rich `str(box)`). -/
protected def toString (b : Box) : String :=
  b.topLeft ++ b.top ++ b.topDivider ++ b.topRight ++ "\n" ++
  b.headLeft ++ " " ++ b.headVertical ++ b.headRight ++ "\n" ++
  b.headRowLeft ++ b.headRowHorizontal ++ b.headRowCross ++ b.headRowRight ++ "\n" ++
  b.midLeft ++ " " ++ b.midVertical ++ b.midRight ++ "\n" ++
  b.rowLeft ++ b.rowHorizontal ++ b.rowCross ++ b.rowRight ++ "\n" ++
  b.footRowLeft ++ b.footRowHorizontal ++ b.footRowCross ++ b.footRowRight ++ "\n" ++
  b.footLeft ++ " " ++ b.footVertical ++ b.footRight ++ "\n" ++
  b.bottomLeft ++ b.bottom ++ b.bottomDivider ++ b.bottomRight ++ "\n"
instance : ToString Box := ⟨Box.toString⟩

def ASCII : Box := ofString "ASCII" "+--+\n| ||\n|-+|\n| ||\n|-+|\n|-+|\n| ||\n+--+" true
def ASCII2 : Box := ofString "ASCII2" "+-++\n| ||\n+-++\n| ||\n+-++\n+-++\n| ||\n+-++" true
def ASCII_DOUBLE_HEAD : Box := ofString "ASCII_DOUBLE_HEAD" "+-++\n| ||\n+=++\n| ||\n+-++\n+-++\n| ||\n+-++" true
def SQUARE : Box := ofString "SQUARE" "┌─┬┐\n│ ││\n├─┼┤\n│ ││\n├─┼┤\n├─┼┤\n│ ││\n└─┴┘"
def SQUARE_DOUBLE_HEAD : Box := ofString "SQUARE_DOUBLE_HEAD" "┌─┬┐\n│ ││\n╞═╪╡\n│ ││\n├─┼┤\n├─┼┤\n│ ││\n└─┴┘"
def MINIMAL : Box := ofString "MINIMAL" "  ╷ \n  │ \n╶─┼╴\n  │ \n╶─┼╴\n╶─┼╴\n  │ \n  ╵ "
def MINIMAL_HEAVY_HEAD : Box := ofString "MINIMAL_HEAVY_HEAD" "  ╷ \n  │ \n╺━┿╸\n  │ \n╶─┼╴\n╶─┼╴\n  │ \n  ╵ "
def MINIMAL_DOUBLE_HEAD : Box := ofString "MINIMAL_DOUBLE_HEAD" "  ╷ \n  │ \n ═╪ \n  │ \n ─┼ \n ─┼ \n  │ \n  ╵ "
def SIMPLE : Box := ofString "SIMPLE" "    \n    \n ── \n    \n    \n ── \n    \n    "
def SIMPLE_HEAD : Box := ofString "SIMPLE_HEAD" "    \n    \n ── \n    \n    \n    \n    \n    "
def SIMPLE_HEAVY : Box := ofString "SIMPLE_HEAVY" "    \n    \n ━━ \n    \n    \n ━━ \n    \n    "
def HORIZONTALS : Box := ofString "HORIZONTALS" " ── \n    \n ── \n    \n ── \n ── \n    \n ── "
def ROUNDED : Box := ofString "ROUNDED" "╭─┬╮\n│ ││\n├─┼┤\n│ ││\n├─┼┤\n├─┼┤\n│ ││\n╰─┴╯"
def HEAVY : Box := ofString "HEAVY" "┏━┳┓\n┃ ┃┃\n┣━╋┫\n┃ ┃┃\n┣━╋┫\n┣━╋┫\n┃ ┃┃\n┗━┻┛"
def HEAVY_EDGE : Box := ofString "HEAVY_EDGE" "┏━┯┓\n┃ │┃\n┠─┼┨\n┃ │┃\n┠─┼┨\n┠─┼┨\n┃ │┃\n┗━┷┛"
def HEAVY_HEAD : Box := ofString "HEAVY_HEAD" "┏━┳┓\n┃ ┃┃\n┡━╇┩\n│ ││\n├─┼┤\n├─┼┤\n│ ││\n└─┴┘"
def DOUBLE : Box := ofString "DOUBLE" "╔═╦╗\n║ ║║\n╠═╬╣\n║ ║║\n╠═╬╣\n╠═╬╣\n║ ║║\n╚═╩╝"
def DOUBLE_EDGE : Box := ofString "DOUBLE_EDGE" "╔═╤╗\n║ │║\n╟─┼╢\n║ │║\n╟─┼╢\n╟─┼╢\n║ │║\n╚═╧╝"
def MARKDOWN : Box := ofString "MARKDOWN" "    \n| ||\n|-||\n| ||\n|-||\n|-||\n| ||\n    " true

/-- All box styles by name. -/
def all : List Box :=
  [ASCII, ASCII2, ASCII_DOUBLE_HEAD, SQUARE, SQUARE_DOUBLE_HEAD, MINIMAL, MINIMAL_HEAVY_HEAD,
   MINIMAL_DOUBLE_HEAD, SIMPLE, SIMPLE_HEAD, SIMPLE_HEAVY, HORIZONTALS, ROUNDED, HEAVY, HEAVY_EDGE,
   HEAVY_HEAD, DOUBLE, DOUBLE_EDGE, MARKDOWN]

def byName? (name : String) : Option Box := all.find? (·.name == name)

private def legacyWindowsSubstitution (b : Box) : Box :=
  match b.name with
  | "ROUNDED" => SQUARE | "MINIMAL_HEAVY_HEAD" => MINIMAL | "SIMPLE_HEAVY" => SIMPLE
  | "HEAVY" => SQUARE | "HEAVY_EDGE" => SQUARE | "HEAVY_HEAD" => SQUARE | _ => b

/-- Substitute a box that can be displayed with the given options (rich `Box.substitute`). -/
def substitute (b : Box) (o : ConsoleOptions) (safe := true) : Box :=
  let b := if o.legacyWindows && safe then legacyWindowsSubstitution b else b
  if o.asciiOnly && !b.ascii then ASCII else b

/-- The equivalent box without a distinct header style (rich `get_plain_headed_box`). -/
def getPlainHeadedBox (b : Box) : Box :=
  match b.name with
  | "HEAVY_HEAD" => SQUARE | "SQUARE_DOUBLE_HEAD" => SQUARE | "MINIMAL_DOUBLE_HEAD" => MINIMAL
  | "MINIMAL_HEAVY_HEAD" => MINIMAL | "ASCII_DOUBLE_HEAD" => ASCII2 | _ => b

private def joinWidths (widths : Array Nat) (horizontal divider : String) : String := Id.run do
  let mut out := ""
  for (last, w) in loopLast widths do
    out := out ++ strRepeat horizontal w
    if !last then out := out ++ divider
  return out

/-- The top edge for columns of the given widths (rich `get_top`). -/
def getTop (b : Box) (widths : Array Nat) : String :=
  b.topLeft ++ joinWidths widths b.top b.topDivider ++ b.topRight

/-- A row separator (rich `get_row`). -/
def getRow (b : Box) (widths : Array Nat) (level : RowLevel := .row) (edge := true) : String :=
  let (left, horizontal, cross, right) := match level with
    | .head => (b.headRowLeft, b.headRowHorizontal, b.headRowCross, b.headRowRight)
    | .row => (b.rowLeft, b.rowHorizontal, b.rowCross, b.rowRight)
    | .mid => (b.midLeft, " ", b.midVertical, b.midRight)
    | .foot => (b.footRowLeft, b.footRowHorizontal, b.footRowCross, b.footRowRight)
  (if edge then left else "") ++ joinWidths widths horizontal cross ++ (if edge then right else "")

/-- The bottom edge (rich `get_bottom`). -/
def getBottom (b : Box) (widths : Array Nat) : String :=
  b.bottomLeft ++ joinWidths widths b.bottom b.bottomDivider ++ b.bottomRight

end Box
end Rich
