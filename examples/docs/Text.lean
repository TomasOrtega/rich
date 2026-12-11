import Rich
open Rich

namespace Docs.Text

-- docs:start
def run (console : Console) : IO Unit := do
  console.print ("[bold]Bold[/], [italic]italic[/], [underline]underlined[/], " ++
    "[strike]struck[/] and [reverse]reversed[/]")
  console.print "[red]Red[/], [bold green on grey11] on grey [/], [#ff8800]24-bit color[/]"
  console.print "Emoji :smiley: :rocket: and [link=https://lean-lang.org]links[/link]"
  console.print "Highlighting finds numbers 42 and 3.14, 'strings', True and None"
  console.rule "[bold]Wrapping"
  console.print ("Text wraps to the terminal width and can be justified. This " ++
    "paragraph is fully justified, so each line ends at the right margin.")
    (justify := some .full)
-- docs:end

end Docs.Text
