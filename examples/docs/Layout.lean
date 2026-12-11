import Rich
open Rich

namespace Docs.Layout

-- docs:start
def run (console : Console) : IO Unit := do
  let layout := (Layout.new (name := some "root")).splitColumn #[
    Layout.new (some (Panel.new "Header" (style := "on blue"))) (size := some 3),
    (Layout.new (name := some "body")).splitRow #[
      Layout.new (some (Panel.new "Side bar")) (ratio := 1),
      Layout.new (some (Panel.new "Main area")) (ratio := 2)],
    Layout.new (some (Panel.new "Footer")) (size := some 3)]
  console.print layout (height := some 14)
-- docs:end

end Docs.Layout
