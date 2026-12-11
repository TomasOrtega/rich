import Rich.Text

namespace Rich.Markup

/-- Parse Rich console markup: `[bold red]hi[/bold red]`, `[/]` closes the last tag,
`\[` is a literal bracket. Unknown tags are kept as literal text. -/
partial def parse (s : String) : Text :=
  go s.toList [] "" #[]
where
  flush (buf : String) (stack : List Style) (out : Array Span) : Array Span :=
    if buf.isEmpty then out
    else out.push { text := buf, style := stack.foldr (fun st acc => acc ++ st) {} }
  go : List Char → List Style → String → Array Span → Text
    | [], stack, buf, out => ⟨flush buf stack out⟩
    | '\\' :: '[' :: rest, stack, buf, out => go rest stack (buf.push '[') out
    | '[' :: rest, stack, buf, out =>
      let tag := String.ofList (rest.takeWhile (· ≠ ']'))
      let after := rest.dropWhile (· ≠ ']')
      match after with
      | ']' :: rest' =>
        if tag.startsWith "/" then
          go rest' stack.tail "" (flush buf stack out)
        else match Style.parse? tag with
          | some st => go rest' (st :: stack) "" (flush buf stack out)
          | none => go rest' stack (buf ++ "[" ++ tag ++ "]") out
      | _ => go rest stack (buf.push '[') out
    | c :: rest, stack, buf, out => go rest stack (buf.push c) out

end Rich.Markup
