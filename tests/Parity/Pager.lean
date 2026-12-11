import tests.Harness
import Rich.Pager
import Rich.Panel

namespace Tests.Parity.Pager
open Rich

def filePager (c : Console) : Pager := ⟨fun content => c.file.putStr ("<<PAGER>>\n" ++ content ++ "<<END>>\n")⟩

def cases : Array Case := #[
  { name := "pager_basic", width := 40, run := fun c => do
      c.withPagerUsing (pager := filePager c) do
        c.print "[bold]paged[/] content"
        c.print (Panel.new "in pager" (borderStyle := "red"))
      c.print "after" },
  { name := "pager_styles", width := 40, run := fun c => do
      c.withPagerUsing (pager := filePager c) (styles := true) do
        c.print "[bold red]styled[/] [link=http://x]link stripped[/link]"
      c.withPagerUsing (pager := filePager c) (styles := true) (links := true) do
        c.print "[italic link=http://x]link kept[/]"
      c.withPagerUsing (pager := filePager c) (links := true) do
        c.print "[green link=http://y]no styles[/]" },
  { name := "pager_error", width := 40, run := fun c => do
      try
        c.withPagerUsing (pager := filePager c) do
          c.print "[bold]before error[/]"
          throw (IO.userError "x")
      catch _ => c.print "caught" },
  { name := "pager_empty", width := 40, record := true, run := fun c => do
      c.withPagerUsing (pager := filePager c) (pure ())
      c.print "recorded"
      c.file.putStr (← c.exportText) }
]

end Tests.Parity.Pager
