import Std.Data.HashMap
import Rich.Regex
import Rich.Pygments.Token
import Rich.Pygments.Lexer
import Rich.Data.PygmentsLexers
import Rich.Data.PygmentsMapping

/-!
# Pygments lexers (`pygments.lexers`)

The builtin lexers that are available in Lean, and the lookup functions rich uses:
`getLexerByName` (`get_lexer_by_name`), `getLexerByClass`, `findLexerInfoByName`.

Most lexers are pygments' own `RegexLexer` rule tables (generated, see `Rich.Pygments.Lexer`);
the parts of pygments that are Python code are ported by hand here:

* `JsonLexer`, `TextLexer`, `MakefileLexer` (line classification + `do_insertions`),
  `PythonConsoleLexer` (`DelegatingLexer` over `_PythonConsoleLexerBase`),
* `get_tokens_unprocessed` overrides that only re-type tokens by name lists (the C family:
  C, C++, CUDA, Arduino, FreeFem, Objective-C(++), Logos, ...; Swift, Elixir, Scheme, Common Lisp,
  PHP): generic "remap stages" generated from the pygments classes (`Rich.Data.Pygments.remapSpecs`),
* `LuaLexer` (non-builtin dotted names are split), `LassoLexer` (builtins),
* the `YamlLexer` callbacks (an `ExtendedRegexLexer` with an indentation context),
* `MarkdownLexer._handle_codeblock` (fenced code blocks are lexed with the named lexer),
  `SchemeLexer.decimal_cb`.

Lexers that exist in pygments but are not ported are reported as not found (rich then falls
back to the `text` lexer). Other differences from pygments:

* lexer options are the fields of `LexerOptions`; `funcnamehighlighting` also stands for
  `LuaLexer`'s `func_name_highlighting`; `disabled_modules` / `disabledmodules` (Lua, PHP) and
  `unicodelevel` (C#, Nemerle: the default `'basic'` table is used) are not supported;
* Markdown code blocks in a language that is not ported are a single `String` token.
-/

namespace Rich.Pygments
open Rich.Regex (Regex Match)

/-! ## The builtin lexer mapping -/

/-- One entry of `pygments.lexers._mapping.LEXERS`. -/
structure LexerInfo where
  className : String
  name : String
  aliases : Array String
  filenames : Array String
  aliasFilenames : Array String
  priority : Float
  deriving Inhabited

/-- Parse a non-negative decimal like `0.05`. -/
private def parseDecimal (s : String) : Float :=
  match s.splitOn "." with
  | [a, b] => a.toNat!.toFloat + b.toNat!.toFloat / (10.0 ^ b.length.toFloat)
  | [a] => a.toNat!.toFloat
  | _ => 0

/-- All builtin pygments lexers, in mapping order. -/
def lexerInfos : Thunk (Array LexerInfo) := Thunk.mk fun _ => Id.run do
  let f := (Rich.Data.Pygments.lexerMapping.splitOn "\x1f").toArray
  let mut out := #[]
  let mut i := 0
  while i < f.size do
    let className := f[i]!
    let name := f[i + 1]!
    i := i + 2
    let mut lists : Array (Array String) := #[]
    for _ in [0:3] do
      let n := f[i]!.toNat!
      lists := lists.push (f.extract (i + 1) (i + 1 + n))
      i := i + 1 + n
    let priority := parseDecimal f[i]!
    i := i + 1
    out := out.push { className, name, aliases := lists[0]!, filenames := lists[1]!,
                      aliasFilenames := lists[2]!, priority }
  return out

/-- Mapping entry of a lexer class. -/
def lexerInfoOfClass? (cls : String) : Option LexerInfo :=
  lexerInfos.get.find? (·.className == cls)

/-! ## Rule tables -/

/-- Compiled rule tables by class name (parsed and compiled on first use). -/
def regexTables : Std.HashMap String (Thunk RegexTable) :=
  Rich.Data.Pygments.regexLexerTables.foldl (init := {}) fun m (cls, data) =>
    m.insert cls (Thunk.mk fun _ => RegexTable.parse cls data)

/-! ## Helpers -/

/-- Python `s[a:b]` on a string with (possibly negative) character offsets. -/
def pySlice (s : String) (a : Int) (b : Option Int := none) : String :=
  let n : Int := s.length
  let norm (x : Int) : Nat := (if x < 0 then max 0 (x + n) else min x n).toNat
  let a := norm a
  let b := match b with | some b => norm b | none => n.toNat
  if a ≥ b then "" else Rich.slice s a b

/-- `pygments.lexer.do_insertions`. -/
def doInsertions (insertions : Array (Nat × Array Tok)) (tokens : Array Tok) : Array Tok := Id.run do
  if insertions.isEmpty then return tokens
  let mut out : Array Tok := #[]
  let mut k := 0
  let mut index := insertions[0]!.1
  let mut itokens := insertions[0]!.2
  let mut realpos : Option Nat := none
  let mut insleft := true
  for tk in tokens do
    let i := tk.pos
    let v := tk.value
    let vlen := v.length
    let mut rp := realpos.getD i
    let mut oldi : Int := 0
    while insleft && i + vlen ≥ index do
      let tmpval := pySlice v oldi (some ((index : Int) - i))
      if !tmpval.isEmpty then
        out := out.push ⟨rp, tk.ttype, tmpval⟩
        rp := rp + tmpval.length
      for it in itokens do
        out := out.push ⟨rp, it.ttype, it.value⟩
        rp := rp + it.value.length
      oldi := (index : Int) - i
      k := k + 1
      if h : k < insertions.size then
        index := insertions[k].1
        itokens := insertions[k].2
      else
        insleft := false
        break
    if oldi < vlen then
      let rest := pySlice v oldi
      out := out.push ⟨rp, tk.ttype, rest⟩
      rp := rp + (vlen - oldi.toNat)
    realpos := some rp
  while insleft do
    let mut rp := realpos.getD 0
    for it in itokens do
      out := out.push ⟨rp, it.ttype, it.value⟩
      rp := rp + it.value.length
    realpos := some rp
    k := k + 1
    if h : k < insertions.size then
      index := insertions[k].1
      itokens := insertions[k].2
    else
      insleft := false
  return out

/-! ## YAML callbacks (`YamlLexer`, an `ExtendedRegexLexer`) -/

private def argTok (args : Array CbArg) (i : Nat) : TokenType :=
  match args[i]? with | some (.tok t) => t | _ => Token.Text
private def argBool (args : Array CbArg) (i : Nat) : Bool :=
  match args[i]? with | some (.bool b) => b | _ => false

private def mtext (env : LexEnv) (m : Match) : String := sliceText env.text m.start m.stop

private def yamlCallback : String → Option Callback
  | "YamlLexer.something" => some fun env args m ctx out =>
    -- args: token_class
    if m.stop == m.start then (out, ctx)
    else (out.push ⟨m.start, argTok args 0, mtext env m⟩, { ctx with pos := m.stop })
  | "YamlLexer.reset_indent" => some fun env args m ctx out =>
    (out.push ⟨m.start, argTok args 0, mtext env m⟩,
     { ctx with indentStack := #[], indent := -1, nextIndent := 0, blockScalarIndent := none, pos := m.stop })
  | "YamlLexer.save_indent" => some fun env args m ctx out => Id.run do
    -- args: start, token_class
    let start := argBool args 0
    let tc := argTok args 1
    let mut text := mtext env m
    let mut extra := ""
    let mut ctx := ctx
    if start then
      ctx := { ctx with nextIndent := text.length }
      if ctx.nextIndent < ctx.indent then
        while ctx.nextIndent < ctx.indent do
          let ind := ctx.indentStack.back?.getD (-1)
          ctx := { ctx with indent := ind, indentStack := ctx.indentStack.pop }
        if ctx.nextIndent > ctx.indent then
          extra := pySlice text ctx.indent
          text := pySlice text 0 (some ctx.indent)
    else
      ctx := { ctx with nextIndent := ctx.nextIndent + text.length }
    let mut out := out
    if !text.isEmpty then out := out.push ⟨m.start, tc, text⟩
    if !extra.isEmpty then out := out.push ⟨m.start + text.length, tc.child "Error", extra⟩
    return (out, { ctx with pos := m.stop })
  | "YamlLexer.set_indent" => some fun env args m ctx out => Id.run do
    -- args: implicit, token_class
    let implicit := argBool args 0
    let text := mtext env m
    let mut ctx := ctx
    if ctx.indent < ctx.nextIndent then
      ctx := { ctx with indentStack := ctx.indentStack.push ctx.indent, indent := ctx.nextIndent }
    if !implicit then ctx := { ctx with nextIndent := ctx.nextIndent + text.length }
    return (out.push ⟨m.start, argTok args 1, text⟩, { ctx with pos := m.stop })
  | "YamlLexer.set_block_scalar_indent" => some fun env args m ctx out => Id.run do
    let text := mtext env m
    let mut ctx := { ctx with blockScalarIndent := none }
    if text.isEmpty then return (out, ctx)
    if let some (a, b) := m.group 1 then
      if b > a then
        let increment := (sliceText env.text a b).toNat!
        ctx := { ctx with blockScalarIndent := some (max ctx.indent 0 + increment) }
    return (out.push ⟨m.start, argTok args 0, text⟩, { ctx with pos := m.stop })
  | "YamlLexer.parse_block_scalar_empty_line" => some fun env args m ctx out => Id.run do
    -- args: content_token_class, indent_token_class
    let text := mtext env m
    let content := argTok args 0
    let indentTok := argTok args 1
    let mut out := out
    match ctx.blockScalarIndent with
    | some bsi =>
      if text.length ≤ bsi then
        if !text.isEmpty then out := out.push ⟨m.start, indentTok, text⟩
      else
        out := out.push ⟨m.start, indentTok, pySlice text 0 (some bsi)⟩
        out := out.push ⟨m.start + bsi.toNat, content, pySlice text bsi⟩
    | none =>
      if !text.isEmpty then out := out.push ⟨m.start, indentTok, text⟩
    return (out, { ctx with pos := m.stop })
  | "YamlLexer.parse_block_scalar_indent" => some fun env args m ctx out => Id.run do
    let text := mtext env m
    let len : Int := text.length
    let mut ctx := ctx
    match ctx.blockScalarIndent with
    | none =>
      if len ≤ max ctx.indent 0 then
        return (out, { ctx with stack := ctx.stack.pop.pop })
      ctx := { ctx with blockScalarIndent := some len }
    | some bsi =>
      if len < bsi then
        return (out, { ctx with stack := ctx.stack.pop.pop })
    if !text.isEmpty then
      return (out.push ⟨m.start, argTok args 0, text⟩, { ctx with pos := m.stop })
    return (out, ctx)
  | "YamlLexer.parse_plain_scalar_indent" => some fun env args m ctx out =>
    let text := mtext env m
    if (text.length : Int) ≤ ctx.indent then (out, { ctx with stack := ctx.stack.pop.pop })
    else if !text.isEmpty then (out.push ⟨m.start, argTok args 0, text⟩, { ctx with pos := m.stop })
    else (out, ctx)
  | _ => none

/-! ## Markdown fenced code blocks -/

/-- Callbacks of (non-extended) `RegexLexer` tables. -/
private def tableCallback : String → Option Callback
  | "SchemeLexer.decimal_cb" => some fun env _ m ctx out =>
    let v := mtext env m
    (out.push ⟨m.start, if v.contains '.' then Token.Literal.Number.Float else Token.Literal.Number.Integer, v⟩,
     ctx)
  | "MarkdownLexer._handle_codeblock" => some fun env _ m ctx out => Id.run do
    let g (i : Nat) : Nat × Nat := (m.group i).getD (m.start, m.start)
    let push (out : Array Tok) (i : Nat) (t : TokenType) : Array Tok :=
      let (a, b) := g i
      out.push ⟨a, t, sliceText env.text a b⟩
    let mut out := out
    -- groups: initial 1, lang 2, afterlang 3, whitespace 4, extra 5, newline 6, code 7, terminator 9
    out := push out 1 Token.Literal.String.Backtick
    out := push out 2 Token.Literal.String.Backtick
    if (m.group 3).isSome then
      out := push out 4 Token.Text.Whitespace
      out := push out 5 Token.Text
    out := push out 6 Token.Text.Whitespace
    let (la, lb) := g 2
    let lang := Rich.strip (sliceText env.text la lb)
    let (ca, cb) := g 7
    let sub := if env.opts.handlecodeblocks then env.runAlias lang else none
    match sub with
    | none => out := out.push ⟨ca, Token.Literal.String, sliceText env.text ca cb⟩
    | some run =>
      for t in run (env.text.extract ca cb) do
        out := out.push { t with pos := t.pos + ca }
    out := push out 9 Token.Literal.String.Backtick
    return (out, ctx)
  | _ => none

/-! ## Hand-written lexers -/

/-- `JsonLexer.get_tokens_unprocessed`. -/
def jsonTokens (text : Array Char) : Array Tok := Id.run do
  let isInteger (c : Char) := c == '-' || c.isDigit
  let isFloat (c : Char) := c == '.' || c == 'e' || c == 'E' || c == '+'
  let isConstant (c : Char) := "truefalsenull".contains c
  let isHex (c : Char) := c.isDigit || ('a' ≤ c && c ≤ 'f') || ('A' ≤ c && c ≤ 'F')
  let isPunct (c : Char) := c == '{' || c == '}' || c == '[' || c == ']' || c == ','
  let isWs (c : Char) := c == ' ' || c == '\n' || c == '\r' || c == '\t'
  let mut inString := false
  let mut inEscape := false
  let mut inUnicodeEscape := 0
  let mut inWhitespace := false
  let mut inConstant := false
  let mut inNumber := false
  let mut inFloat := false
  let mut inPunctuation := false
  let mut inCommentSingle := false
  let mut inCommentMultiline := false
  let mut expectingOpener := false
  let mut expectingCloser := false
  let mut start := 0
  let mut queue : Array Tok := #[]
  let mut out : Array Tok := #[]
  let sl (a b : Nat) := sliceText text a b
  for stop in [0:text.size] do
    let character := text[stop]!
    if inString then
      if inUnicodeEscape > 0 then
        if isHex character then
          inUnicodeEscape := inUnicodeEscape - 1
          if inUnicodeEscape == 0 then inEscape := false
        else
          inUnicodeEscape := 0
          inEscape := false
      else if inEscape then
        if character == 'u' then inUnicodeEscape := 4
        else inEscape := false
      else if character == '\\' then inEscape := true
      else if character == '"' then
        queue := queue.push ⟨start, Token.Literal.String.Double, sl start (stop + 1)⟩
        inString := false
        inEscape := false
        inUnicodeEscape := 0
      continue
    else if inWhitespace then
      if isWs character then continue
      if !queue.isEmpty then queue := queue.push ⟨start, Token.Text.Whitespace, sl start stop⟩
      else out := out.push ⟨start, Token.Text.Whitespace, sl start stop⟩
      inWhitespace := false
    else if inConstant then
      if isConstant character then continue
      out := out.push ⟨start, Token.Keyword.Constant, sl start stop⟩
      inConstant := false
    else if inNumber then
      if isInteger character then continue
      else if isFloat character then
        inFloat := true
        continue
      if inFloat then out := out.push ⟨start, Token.Literal.Number.Float, sl start stop⟩
      else out := out.push ⟨start, Token.Literal.Number.Integer, sl start stop⟩
      inNumber := false
      inFloat := false
    else if inPunctuation then
      if isPunct character then continue
      out := out.push ⟨start, Token.Punctuation, sl start stop⟩
      inPunctuation := false
    else if inCommentSingle then
      if character != '\n' then continue
      if !queue.isEmpty then queue := queue.push ⟨start, Token.Comment.Single, sl start stop⟩
      else out := out.push ⟨start, Token.Comment.Single, sl start stop⟩
      inCommentSingle := false
    else if inCommentMultiline then
      if character == '*' then expectingCloser := true
      else if expectingCloser then
        expectingCloser := false
        if character == '/' then
          if !queue.isEmpty then queue := queue.push ⟨start, Token.Comment.Multiline, sl start (stop + 1)⟩
          else out := out.push ⟨start, Token.Comment.Multiline, sl start (stop + 1)⟩
          inCommentMultiline := false
      continue
    else if expectingOpener then
      expectingOpener := false
      if character == '/' then
        inCommentSingle := true
        continue
      else if character == '*' then
        inCommentMultiline := true
        continue
      out := out ++ queue
      queue := #[]
      out := out.push ⟨start, Token.Error, sl start stop⟩
    start := stop
    if character == '"' then inString := true
    else if isWs character then inWhitespace := true
    else if character == 'f' || character == 'n' || character == 't' then
      out := out ++ queue
      queue := #[]
      inConstant := true
    else if isInteger character then
      out := out ++ queue
      queue := #[]
      inNumber := true
    else if character == ':' then
      for t in queue do
        if t.ttype == Token.Literal.String.Double then out := out.push { t with ttype := Token.Name.Tag }
        else out := out.push t
      queue := #[]
      inPunctuation := true
    else if isPunct character then
      out := out ++ queue
      queue := #[]
      inPunctuation := true
    else if character == '/' then expectingOpener := true
    else
      out := out ++ queue
      queue := #[]
      out := out.push ⟨start, Token.Error, character.toString⟩
  out := out ++ queue
  let rest := sl start text.size
  if inString then out := out.push ⟨start, Token.Error, rest⟩
  else if inFloat then out := out.push ⟨start, Token.Literal.Number.Float, rest⟩
  else if inNumber then out := out.push ⟨start, Token.Literal.Number.Integer, rest⟩
  else if inConstant then out := out.push ⟨start, Token.Keyword.Constant, rest⟩
  else if inWhitespace then out := out.push ⟨start, Token.Text.Whitespace, rest⟩
  else if inPunctuation then out := out.push ⟨start, Token.Punctuation, rest⟩
  else if inCommentSingle then out := out.push ⟨start, Token.Comment.Single, rest⟩
  else if inCommentMultiline then out := out.push ⟨start, Token.Error, rest⟩
  else if expectingOpener then out := out.push ⟨start, Token.Error, rest⟩
  return out

/-- Python `str.splitlines(keepends=True)`. -/
def splitLinesKeep (s : Array Char) : Array (Nat × Nat) := Id.run do
  let mut out := #[]
  let mut start := 0
  let mut i := 0
  let n := s.size
  while i < n do
    let c := s[i]!
    let o := c.toNat
    if c == '\r' && i + 1 < n && s[i + 1]! == '\n' then
      out := out.push (start, i + 2)
      i := i + 2
      start := i
    else if o == 10 || o == 13 || o == 11 || o == 12 || o == 0x1c || o == 0x1d || o == 0x1e ||
        o == 0x85 || o == 0x2028 || o == 0x2029 then
      out := out.push (start, i + 1)
      i := i + 1
      start := i
    else i := i + 1
  if start < n then out := out.push (start, n)
  return out

private def makeSpecial : Thunk Regex := Thunk.mk fun _ => Regex.compile!
  ("^(?:\\.\\s*(include|undef|error|warning|if|else|elif|endif|for|endfor)|" ++
   "\\s*(ifeq|ifneq|ifdef|ifndef|else|endif|-?include|define|endef|:|vpath)|" ++
   "\\s*(if|else|endif))(?=\\s)")
private def makeComment : Thunk Regex := Thunk.mk fun _ => Regex.compile! "^\\s*@?#"

private def splitSet (s : String) : Std.HashMap String Unit :=
  (s.splitOn "\x1f").foldl (init := {}) fun m x => m.insert x ()

/-- One re-typing rule of a `get_tokens_unprocessed` override: if the option is on (`""`: always),
the token type is one of `froms` (any type if empty) and the value is in the named set, the token
type becomes `to`. -/
structure RemapRule where
  option : String
  froms : Array TokenType
  set : String
  to : TokenType
  deriving Inhabited

/-- Re-typing stages (in each stage the first matching rule applies) and, for overrides that ignore
the `stack` argument, the start stack. -/
structure RemapSpec where
  stack : Option (Array String)
  stages : Array (Array RemapRule)
  deriving Inhabited

private def parseRemapSpec (s : String) : RemapSpec := Id.run do
  let f := (s.splitOn "\x1f").toArray
  let ns := f[0]!.toNat!
  let stack := f.extract 1 (1 + ns)
  let mut i := 1 + ns
  let nstages := f[i]!.toNat!
  i := i + 1
  let mut stages := #[]
  for _ in [0:nstages] do
    let nr := f[i]!.toNat!
    i := i + 1
    let mut rules := #[]
    for _ in [0:nr] do
      let option := f[i]!
      let nf := f[i + 1]!.toNat!
      let froms := (f.extract (i + 2) (i + 2 + nf)).map TokenType.ofString
      i := i + 2 + nf
      rules := rules.push { option, froms, set := f[i]!, to := TokenType.ofString f[i + 1]! }
      i := i + 2
    stages := stages.push rules
  return { stack := if ns == 0 then none else some stack, stages }

private def remapSpecTable : Thunk (Std.HashMap String RemapSpec) := Thunk.mk fun _ =>
  Rich.Data.Pygments.remapSpecs.foldl (init := {}) fun m (c, s) => m.insert c (parseRemapSpec s)

private def remapSetTable : Thunk (Std.HashMap String (Thunk (Std.HashMap String Unit))) := Thunk.mk fun _ =>
  Rich.Data.Pygments.remapSets.foldl (init := {}) fun m (n, vals) => m.insert n (Thunk.mk fun _ => splitSet vals)

private def remapOptionOn (o : LexerOptions) : String → Bool
  | "stdlibhighlighting" => o.stdlibhighlighting
  | "c99highlighting" => o.c99highlighting
  | "c11highlighting" => o.c11highlighting
  | "platformhighlighting" => o.platformhighlighting
  | "funcnamehighlighting" => o.funcnamehighlighting
  | _ => true

/-- Apply the re-typing stages of a `get_tokens_unprocessed` override. -/
def applyRemap (spec : RemapSpec) (o : LexerOptions) (toks : Array Tok) : Array Tok :=
  let sets := remapSetTable.get
  let stages := spec.stages.map fun rules =>
    (rules.filter (remapOptionOn o ·.option)).map fun r => (r, (sets.getD r.set (Thunk.pure {})).get)
  toks.map fun t => stages.foldl (init := t) fun t rules =>
    match rules.find? (fun (r, s) => (r.froms.isEmpty || r.froms.contains t.ttype) && s.contains t.value) with
    | some (r, _) => { t with ttype := r.to }
    | none => t

private def luaFunctionSet : Thunk (Std.HashMap String Unit) := Thunk.mk fun _ =>
  splitSet Rich.Data.Pygments.luaFunctions

/-- `LuaLexer.get_tokens_unprocessed`: `Name.Builtin` tokens that are not known functions become
`Name` (dotted ones are split around the dot). -/
def luaPost (o : LexerOptions) (toks : Array Tok) : Array Tok :=
  let fns := luaFunctionSet.get
  toks.foldl (init := #[]) fun out t =>
    if t.ttype == Token.Name.Builtin && !(o.funcnamehighlighting && fns.contains t.value) then
      match t.value.splitOn "." with
      | [a, b] =>
        out.push ⟨t.pos, Token.Name, a⟩ |>.push ⟨t.pos + a.length, Token.Punctuation, "."⟩
          |>.push ⟨t.pos + a.length + 1, Token.Name, b⟩
      | _ => out.push { t with ttype := Token.Name }
    else out.push t

/-- `DelegatingLexer` subclasses: class → (root lexer, language lexer, needle, language options). -/
def delegatingLexers : Std.HashMap String (String × String × TokenType × String) :=
  Rich.Data.Pygments.delegatingLexers.foldl (init := {}) fun m (cls, root, lang, needle, opts, _) =>
    m.insert cls (root, lang, TokenType.ofString needle, opts)

/-- Class names of the lexers available in Lean. -/
def supportedClasses : Array String :=
  #["JsonLexer", "TextLexer", "MakefileLexer", "PythonConsoleLexer"] ++
  ((Rich.Data.Pygments.regexLexerTables.map (·.1)).filter fun c =>
    c != "BaseMakefileLexer" && c != "_PythonConsoleLexerBase") ++
  Rich.Data.Pygments.delegatingLexers.map (·.1)

private def supportedSet : Thunk (Std.HashMap String Unit) := Thunk.mk fun _ =>
  supportedClasses.foldl (init := {}) fun m c => m.insert c ()

/-- Is the lexer class available? -/
def isSupportedClass (cls : String) : Bool := supportedSet.get.contains cls

private def lassoSets : Thunk (Std.HashMap String Unit × Std.HashMap String Unit) := Thunk.mk fun _ =>
  let mk (s : String) : Std.HashMap String Unit := (s.splitOn "\x1f").foldl (init := {}) fun m x => m.insert x ()
  (mk Rich.Data.Pygments.lassoBuiltins, mk Rich.Data.Pygments.lassoMembers)

/-- `LassoLexer.get_tokens_unprocessed`: builtin names and members become `Name.Builtin`. -/
def lassoPost (o : LexerOptions) (toks : Array Tok) : Array Tok :=
  if !o.builtinshighlighting then toks else
  let (builtins, members) := lassoSets.get
  let other := Token.Name.Other
  let member := Token.Name.Other.child "Member"
  toks.map fun t =>
    if (t.ttype == other && builtins.contains t.value.toLower) ||
       (t.ttype == member && members.contains (String.ofList (t.value.toLower.toList.reverse.dropWhile (· == '=')).reverse)) then
      { t with ttype := Token.Name.Builtin }
    else t

/-- Apply `k=v;…` lexer options recorded by the generator. -/
private def applyOptions (o : LexerOptions) (s : String) : LexerOptions :=
  (s.splitOn ";").foldl (init := o) fun o kv =>
    match kv.splitOn "=" with
    | ["requiredelimiters", v] => { o with requiredelimiters := v == "True" }
    | ["builtinshighlighting", v] => { o with builtinshighlighting := v == "True" }
    | ["stripnl", v] => { o with stripnl := v == "True" }
    | ["startinline", v] | ["_startinline", v] => { o with startinline := v == "True" }
    | ["funcnamehighlighting", v] => { o with funcnamehighlighting := v == "True" }
    | _ => o

/-- The class of the first builtin lexer with this alias (`get_lexer_by_name`), if available. -/
def findClass (alias : String) : Option String :=
  if alias.isEmpty then none else
  let a := alias.toLower
  match lexerInfos.get.find? (·.aliases.contains a) with
  | some info => if isSupportedClass info.className then some info.className else none
  | none => none

mutual
/-- `get_tokens_unprocessed(text, stack)` of a lexer class with the given options. -/
partial def runClass (cls : String) (opts : LexerOptions) (text : Array Char) (stack : Array String) :
    Array Tok :=
  match cls with
  | "JsonLexer" => jsonTokens text
  | "TextLexer" => #[⟨0, Token.Text, sliceText text 0 text.size⟩]
  | "MakefileLexer" => Id.run do
    let mut ins : Array (Nat × Array Tok) := #[]
    let mut done : Array Char := #[]
    let mut backslash := false
    let special := makeSpecial.get
    let comment := makeComment.get
    for (a, b) in splitLinesKeep text do
      let line := text.extract a b
      let lineStr := sliceText text a b
      if (special.matchChars line).isSome || backslash then
        ins := ins.push (done.size, #[⟨0, Token.Comment.Preproc, lineStr⟩])
        backslash := (Rich.strip lineStr).endsWith "\\"
      else if (comment.matchChars line).isSome then
        ins := ins.push (done.size, #[⟨0, Token.Comment, lineStr⟩])
      else done := done ++ line
    return doInsertions ins (runClass "BaseMakefileLexer" opts done #[])
  | "PythonConsoleLexer" =>
    let (py, tb) := if opts.python3 then ("PythonLexer", "PythonTracebackLexer")
      else ("Python2Lexer", "Python2TracebackLexer")
    -- DelegatingLexer(tblexer, DelegatingLexer(pylexer, _PythonConsoleLexerBase, Other.Code), Other.Traceback)
    let inner (t : Array Char) : Array Tok :=
      delegate (runClass "_PythonConsoleLexerBase" opts t #[]) (Token.Other.child "Code") (runClass py opts · #[])
    delegate (inner text) (Token.Other.child "Traceback") (runClass tb opts · #[])
  | _ =>
    match delegatingLexers.get? cls with
    | some (root, lang, needle, langOpts) =>
      let lo := applyOptions opts langOpts
      delegate (runClass lang lo text #[]) needle (runClass root lo · #[])
    | none =>
    match regexTables.get? cls with
    | none => #[⟨0, Token.Text, sliceText text 0 text.size⟩]
    | some th =>
      let table := th.get
      let extended := cls == "YamlLexer"
      let env : LexEnv := {
        text, opts, table, extended
        runClass := fun c o t st => runClass (if c.isEmpty then cls else c) (applyOptions opts o) t st
        runAlias := fun a => (findClass a).map fun c => fun t => runClass c {} t #[] }
      let cbs : String → Option Callback := fun n =>
        if cls == "YamlLexer" then yamlCallback n else tableCallback n
      if cls == "LassoLexer" then
        lassoPost opts (runTable env cbs (if opts.requiredelimiters then #["root", "delimiters"] else #["root"]))
      else if cls == "LuaLexer" then luaPost opts (runTable env cbs #["root"])
      else match remapSpecTable.get.get? cls with
        | none => runTable env cbs stack
        | some spec =>
          let stack := if cls == "PhpLexer" then (if opts.startinline then #["root", "php"] else #["root"])
            else spec.stack.getD stack
          applyRemap spec opts (runTable env cbs stack)

/-- `DelegatingLexer.get_tokens_unprocessed` given the language lexer's tokens. -/
partial def delegate (lang : Array Tok) (needle : TokenType) (root : Array Char → Array Tok) : Array Tok :=
  Id.run do
  let mut buffered : Array Char := #[]
  let mut insertions : Array (Nat × Array Tok) := #[]
  let mut lng : Array Tok := #[]
  for t in lang do
    if t.ttype == needle then
      if !lng.isEmpty then
        insertions := insertions.push (buffered.size, lng)
        lng := #[]
      buffered := t.value.foldl (·.push ·) buffered
    else lng := lng.push t
  if !lng.isEmpty then insertions := insertions.push (buffered.size, lng)
  return doInsertions insertions (root buffered)

end

/-- A lexer instance for a supported class. -/
def lexerOfClass? (cls : String) (options : LexerOptions := {}) : Option Lexer :=
  if !isSupportedClass cls then none else
  let info := (lexerInfoOfClass? cls).getD
    { className := cls, name := cls, aliases := #[], filenames := #[], aliasFilenames := #[], priority := 0 }
  some { name := info.name, className := cls, aliases := info.aliases, filenames := info.filenames,
         aliasFilenames := info.aliasFilenames, priority := info.priority, options,
         run := fun o t st => runClass cls o t st }

/-- `pygments.lexers.get_lexer_by_name(alias, **options)`; `none` if pygments has no such lexer
or it is not available in Lean. -/
def getLexerByName (alias : String) (options : LexerOptions := {}) : Option Lexer :=
  (findClass alias).bind (lexerOfClass? · options)

/-- Look up a lexer by class name (e.g. `"PythonLexer"`). -/
def getLexerByClass (cls : String) (options : LexerOptions := {}) : Option Lexer := lexerOfClass? cls options

/-- Entry of the first builtin lexer (ported or not) with this alias. -/
def findLexerInfoByName (alias : String) : Option LexerInfo :=
  if alias.isEmpty then none else
  let a := alias.toLower
  lexerInfos.get.find? (·.aliases.contains a)

end Rich.Pygments
