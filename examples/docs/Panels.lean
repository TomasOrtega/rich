import Rich
open Rich

namespace Docs.Panels

-- docs:start
def run (console : Console) : IO Unit := do
  console.print (Panel.fit "[bold yellow]Hi, I'm a Panel" (borderStyle := "red"))
  console.print (Panel.new "A [bold]title[/], a [italic]subtitle[/] and any renderable."
    (title := "Title") (subtitle := "subtitle") (width := some 60))
  console.print (Panel.fit "Heavy box" (box := Box.HEAVY) (borderStyle := "blue"))
  console.print (Panel.fit "Double box" (box := Box.DOUBLE) (borderStyle := "magenta"))
-- docs:end

end Docs.Panels
