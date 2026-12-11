import Rich
open Rich

namespace Docs.Markdown

-- docs:start
def source : String := "# Markdown

Rich renders **Markdown** with *emphasis*, `inline code`
and [links](https://lean-lang.org).

1. Ordered lists
2. and nested ones:
   - like this

> Block quotes, too.

```lean
theorem two_eq : 1 + 1 = 2 := rfl
```"

def run (console : Console) : IO Unit := do
  console.print (Markdown.new source)
-- docs:end

end Docs.Markdown
