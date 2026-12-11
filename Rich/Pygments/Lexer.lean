import Std.Data.HashMap
import Rich.Regex
import Rich.Util
import Rich.Pygments.Token

/-!
# Pygments lexer machinery (`pygments.lexer`)

* `Lexer`: a lexer instance with its options (`stripnl`, `stripall`, `ensurenl`, `tabsize`, …),
  `getTokens` (input preprocessing as `Lexer._preprocess_lexer_input`, then
  `get_tokens_unprocessed`) and `getTokensUnprocessed`.
* `RegexTable`: a compiled `RegexLexer` rule table. Tables are generated from pygments' own
  processed `_tokens` (so `include`, `inherit`, `combined`, `default` and `words` are already
  resolved) by `scripts/gen_pygments.py`, and their patterns run on `Rich.Regex` (CPython `re`
  semantics, `re.match` at the current position).
* `runTable`: `RegexLexer.get_tokens_unprocessed` and, with `extended := true`,
  `ExtendedRegexLexer.get_tokens_unprocessed` (callbacks see and update a `Ctx` that holds the
  position, the state stack and the extra fields of `YamlLexerContext`). Actions are token types,
  `bygroups`, `using` (`this` or another lexer, with an optional start stack and options) and named callbacks
  implemented in Lean; state transitions are `#pop`, `#pop:n`, `#push` and state tuples.
-/

namespace Rich.Pygments
open Rich.Regex (Regex Match)

/-- One token of `get_tokens_unprocessed`: `(index, tokentype, value)`. -/
structure Tok where
  pos : Nat
  ttype : TokenType
  value : String
  deriving Inhabited, Repr, BEq

/-- Lexer options (`Lexer.__init__`), plus the lexer-specific ones the ported lexers read. -/
structure LexerOptions where
  stripnl : Bool := true
  stripall : Bool := false
  ensurenl : Bool := true
  tabsize : Nat := 0
  /-- `MarkdownLexer(handlecodeblocks=…)` -/
  handlecodeblocks : Bool := true
  /-- `CFamilyLexer` options. -/
  stdlibhighlighting : Bool := true
  c99highlighting : Bool := true
  c11highlighting : Bool := true
  platformhighlighting : Bool := true
  /-- `PythonConsoleLexer(python3=…)` -/
  python3 : Bool := true
  /-- `LassoLexer` options. -/
  builtinshighlighting : Bool := true
  requiredelimiters : Bool := false
  /-- `PhpLexer(startinline=…)` (also its private `_startinline`). -/
  startinline : Bool := false
  /-- `PhpLexer(funcnamehighlighting=…)`, `LuaLexer(func_name_highlighting=…)` -/
  funcnamehighlighting : Bool := true
  deriving Inhabited, Repr

/-- Python's `str.expandtabs(tabsize)` (columns count code points; reset at `\n` and `\r`). -/
def expandTabs (s : String) (tabsize : Nat := 8) : String := Id.run do
  if !s.any (· == '\t') then return s
  let mut out := ""
  let mut col := 0
  for c in s.toList do
    if c == '\t' then
      if tabsize > 0 then
        let n := tabsize - col % tabsize
        out := out.pushn ' ' n
        col := col + n
    else if c == '\n' || c == '\r' then
      out := out.push c
      col := 0
    else
      out := out.push c
      col := col + 1
  return out

/-- Python `str.replace(old, new)`. -/
def strReplace (s old new : String) : String :=
  if old.isEmpty then s else new.intercalate (s.splitOn old)

/-- Python `s.strip(c)` for a single character. -/
def stripChar (s : String) (c : Char) : String :=
  String.ofList ((s.toList.dropWhile (· == c)).reverse.dropWhile (· == c)).reverse

/-- `Lexer._preprocess_lexer_input` for `str` input. -/
def preprocessInput (o : LexerOptions) (text : String) : String := Id.run do
  let mut text := text
  if text.startsWith "\uFEFF" then text := (text.drop 1).toString
  text := strReplace text "\r\n" "\n"
  text := strReplace text "\r" "\n"
  if o.stripall then text := Rich.strip text
  else if o.stripnl then text := stripChar text '\n'
  if o.tabsize > 0 then text := expandTabs text o.tabsize
  if o.ensurenl && !text.endsWith "\n" then text := text.push '\n'
  return text

/-! ## Rule tables -/

/-- An argument of a lexer-specific callback (the closure variables of the Python callback). -/
inductive CbArg where
  | tok (t : TokenType)
  | bool (b : Bool)
  | int (n : Int)
  | str (s : String)
  deriving Inhabited, Repr

/-- The action of a rule. -/
inductive Action where
  /-- yield the whole match with this token type -/
  | token (t : TokenType)
  /-- `default(...)`: no token -/
  | none
  /-- `bygroups(...)`; `none` entries skip their group -/
  | byGroups (acts : Array (Option Action))
  /-- `using(lexer, state=..., **options)`; `lexer = ""` is `this`; `options` is `k=v;…`;
  an empty stack is the default `('root',)` -/
  | using (lexer : String) (options : String) (stack : Array String)
  /-- a lexer-specific callback implemented in Lean -/
  | callback (name : String) (args : Array CbArg)
  deriving Inhabited, Repr

/-- One element of a state-tuple transition. -/
inductive StateOp where
  | pop
  | push
  | goto (state : Nat)
  deriving Inhabited, Repr

/-- The state transition of a rule. -/
inductive NewState where
  | none
  /-- `#pop` / `#pop:n` (an int in pygments) -/
  | popN (n : Nat)
  /-- a bare `'#push'` string -/
  | pushSame
  /-- a tuple of states (`'#pop'`, `'#push'` or state names) -/
  | ops (ops : Array StateOp)
  deriving Inhabited, Repr

structure Rule where
  regex : Regex
  action : Action
  newState : NewState
  deriving Inhabited

/-- A compiled `RegexLexer` rule table (`cls._tokens`). -/
structure RegexTable where
  className : String
  stateNames : Array String
  stateIndex : Std.HashMap String Nat
  states : Array (Array Rule)
  deriving Inhabited

namespace RegexTable

def stateId (t : RegexTable) (name : String) : Nat := t.stateIndex.getD name 0

def root (t : RegexTable) : Nat := t.stateId "root"

/-- Python `re` flag bits to `Rich.Regex` flags. -/
def pyFlags (n : Nat) : Regex.Flags :=
  { ignoreCase := n &&& 2 != 0, multiline := n &&& 8 != 0, dotAll := n &&& 16 != 0,
    verbose := n &&& 64 != 0, ascii := n &&& 256 != 0 }

private structure Parser where
  fields : Array String
  i : Nat := 0
  names : Std.HashMap String Nat := {}
  toks : Std.HashMap String TokenType := {}
  regexes : Std.HashMap (String × Nat) Regex := {}

private abbrev PM := StateM Parser

/-- Undo the generator's separator escaping. -/
def unescapeField (s : String) : String :=
  if s.any (· == '\x1e') then strReplace (strReplace s "\x1e\x01" "\x1f") "\x1e\x02" "\x1e" else s

private def next : PM String :=
  modifyGet fun p => (unescapeField (p.fields[p.i]?.getD ""), { p with i := p.i + 1 })

private def nextNat : PM Nat := return (← next).toNat!

private def nextTok : PM TokenType := do
  let s ← next
  let p ← get
  match p.toks.get? s with
  | some t => return t
  | none =>
    let t := TokenType.ofString s
    set { p with toks := p.toks.insert s t }
    return t

private partial def parseAction : PM Action := do
  match ← next with
  | "T" => return .token (← nextTok)
  | "N" => return .none
  | "B" =>
    let n ← nextNat
    let mut acts : Array (Option Action) := #[]
    for _ in [0:n] do
      let p ← get
      if p.fields[p.i]? == some "_" then
        let _ ← next
        acts := acts.push Option.none
      else acts := acts.push (some (← parseAction))
    return .byGroups acts
  | "U" =>
    let name ← next
    let options ← next
    let k ← nextNat
    let mut st := #[]
    for _ in [0:k] do st := st.push (← next)
    return .using name options st
  | "F" =>
    let name ← next
    let k ← nextNat
    let mut args := #[]
    for _ in [0:k] do
      let kind ← next
      match kind with
      | "T" => args := args.push (.tok (← nextTok))
      | "B" => args := args.push (.bool ((← next) == "1"))
      | "I" => args := args.push (.int (← next).toInt!)
      | _ => args := args.push (.str (← next))
    return .callback name args
  | a => panic! s!"Rich.Pygments: bad action tag {a}"

private def parseNewState : PM NewState := do
  match ← next with
  | "-" => return .none
  | "P" => return .popN (← nextNat)
  | "H" => return .pushSame
  | "S" =>
    let n ← nextNat
    let mut ops := #[]
    for _ in [0:n] do
      let s ← next
      if s == "#pop" then ops := ops.push .pop
      else if s == "#push" then ops := ops.push .push
      else ops := ops.push (.goto ((← get).names.getD s 0))
    return .ops ops
  | a => panic! s!"Rich.Pygments: bad state tag {a}"

private def getRegex (pat : String) (flags : Nat) : PM Regex := do
  let p ← get
  match p.regexes.get? (pat, flags) with
  | some r => return r
  | none =>
    let r := match Regex.compile pat (pyFlags flags) with
      | .ok r => r
      | .error e => panic! s!"Rich.Pygments: cannot compile {repr pat}: {e}"
    set { p with regexes := p.regexes.insert (pat, flags) r }
    return r

private partial def skipAction (f : Array String) (i : Nat) : Nat :=
  match f[i]! with
  | "T" => i + 2
  | "N" => i + 1
  | "B" => Id.run do
    let n := f[i + 1]!.toNat!
    let mut j := i + 2
    for _ in [0:n] do
      if f[j]! == "_" then j := j + 1 else j := skipAction f j
    return j
  | "U" => i + 4 + f[i + 3]!.toNat!
  | "F" => i + 3 + 2 * f[i + 2]!.toNat!
  | _ => i + 1

private def skipState (f : Array String) (i : Nat) : Nat :=
  match f[i]! with
  | "P" => i + 2
  | "S" => i + 2 + f[i + 1]!.toNat!
  | _ => i + 1

/-- Parse a generated table (see `scripts/gen_pygments.py`). -/
def parse (className data : String) : RegexTable :=
  let fields := (data.splitOn "\x1f").toArray
  -- first pass: state names, so that transitions can refer to later states
  let names : Array String := Id.run do
    let mut out := #[]
    let mut i := 1
    let nstates := fields[0]!.toNat!
    for _ in [0:nstates] do
      out := out.push fields[i]!
      let nrules := fields[i + 1]!.toNat!
      i := i + 2
      for _ in [0:nrules] do
        i := i + 2
        i := skipAction fields i
        i := skipState fields i
    return out
  let index : Std.HashMap String Nat := names.foldl (init := {}) fun m n => m.insert n m.size
  let prog : PM (Array (Array Rule)) := do
    let nstates ← nextNat
    let mut states := #[]
    for _ in [0:nstates] do
      let _ ← next
      let nrules ← nextNat
      let mut rules := #[]
      for _ in [0:nrules] do
        let pat ← next
        let flags ← nextNat
        let regex ← getRegex pat flags
        let action ← parseAction
        let newState ← parseNewState
        rules := rules.push { regex, action, newState }
      states := states.push rules
    return states
  let (states, _) := prog.run { fields, names := index }
  { className, stateNames := names, stateIndex := index, states }

end RegexTable

/-! ## Running a table -/

/-- Lexer context: position and state stack, plus the fields of pygments' `YamlLexerContext`. -/
structure Ctx where
  pos : Nat
  stack : Array Nat
  indentStack : Array Int := #[]
  indent : Int := -1
  nextIndent : Int := 0
  blockScalarIndent : Option Int := none
  deriving Inhabited

/-- What callbacks and `using` need to know about the running lexer. -/
structure LexEnv where
  text : Array Char
  opts : LexerOptions
  table : RegexTable
  extended : Bool
  /-- `OtherLexer(**options).get_tokens_unprocessed(text, stack)` by class name (`""`: the running
  lexer's class), with extra `k=v;…` options; an empty stack means `('root',)`. -/
  runClass : String → String → Array Char → Array String → Array Tok
  /-- `get_lexer_by_name(alias).get_tokens_unprocessed(text)`, if such a lexer exists. -/
  runAlias : String → Option (Array Char → Array Tok)

/-- A lexer-specific callback: gets the match (or a pseudo-match whose group 0 is the data) and
the context, appends its tokens. In extended mode it must update `ctx.pos` itself. -/
abbrev Callback := LexEnv → Array CbArg → Match → Ctx → Array Tok → Array Tok × Ctx

@[inline] def sliceText (s : Array Char) (a b : Nat) : String := Id.run do
  let mut out := ""
  for i in [a:b] do out := out.push s[i]!
  return out

/-- A pseudo-match for a group (pygments `_PseudoMatch`): group 0 only. -/
@[inline] def pseudoMatch (a b : Nat) : Match := { start := a, stop := b, groups := #[some (a, b)] }

@[inline] private def shift (out : Array Tok) (toks : Array Tok) (off : Nat) : Array Tok :=
  toks.foldl (init := out) fun acc t => acc.push { t with pos := t.pos + off }

/-- Run an action (not a plain token type) on a match. -/
partial def runAction (env : LexEnv) (callbacks : String → Option Callback) (act : Action) (m : Match)
    (ctx : Ctx) (out : Array Tok) : Array Tok × Ctx :=
  match act with
  | .token t => (out.push ⟨m.start, t, sliceText env.text m.start m.stop⟩, ctx)
  | .none => (out, ctx)
  | .byGroups acts => Id.run do
    let mut out := out
    let mut ctx := ctx
    for i in [0:acts.size] do
      match acts[i]! with
      | none => pure ()
      | some (.token t) =>
        if let some (a, b) := m.group (i + 1) then
          if b > a then out := out.push ⟨a, t, sliceText env.text a b⟩
      | some a =>
        if let some (s, e) := m.group (i + 1) then
          if env.extended then ctx := { ctx with pos := s }
          let (o, c) := runAction env callbacks a (pseudoMatch s e) ctx out
          out := o
          ctx := c
    if env.extended then ctx := { ctx with pos := m.stop }
    return (out, ctx)
  | .using lexer options stack =>
    let sub := env.text.extract m.start m.stop
    let toks := env.runClass lexer options sub stack
    let ctx := if env.extended then { ctx with pos := m.stop } else ctx
    (shift out toks m.start, ctx)
  | .callback name args =>
    match callbacks name with
    | some f => f env args m ctx out
    | none => panic! s!"Rich.Pygments: no callback {name}"

@[inline] private def tryRule (r : Rule) (text : Array Char) (n pos : Nat) : Option Match :=
  match r.regex.guard with
  | some g => if pos < n && g.test text[pos]! then r.regex.matchChars text pos else none
  | none => r.regex.matchChars text pos

private def findRule (rules : Array Rule) (text : Array Char) (n pos : Nat) : Option (Rule × Match) := Id.run do
  for r in rules do
    if let some m := tryRule r text n pos then return some (r, m)
  return none

private def applyNewState (ns : NewState) (stack : Array Nat) : Array Nat :=
  match ns with
  | .none => stack
  | .popN k => if k ≥ stack.size then stack.extract 0 1 else stack.extract 0 (stack.size - k)
  | .pushSame => stack.push stack.back!
  | .ops ops => ops.foldl (init := stack) fun st op =>
    match op with
    | .pop => if st.size > 1 then st.pop else st
    | .push => st.push st.back!
    | .goto s => st.push s

/-- `RegexLexer.get_tokens_unprocessed` (or the `ExtendedRegexLexer` variant). -/
partial def runLoop (env : LexEnv) (callbacks : String → Option Callback) (ctx : Ctx) (out : Array Tok) :
    Array Tok :=
  let text := env.text
  let n := text.size
  let rules := env.table.states[ctx.stack.back!]!
  match findRule rules text n ctx.pos with
  | some (rule, m) =>
    let (out, ctx) :=
      match rule.action with
      | .token t => (out.push ⟨ctx.pos, t, sliceText text m.start m.stop⟩, { ctx with pos := m.stop })
      | .none => (out, if env.extended then ctx else { ctx with pos := m.stop })
      | act =>
        let (out, ctx') := runAction env callbacks act m ctx out
        (out, if env.extended then ctx' else { ctx' with pos := m.stop })
    runLoop env callbacks { ctx with stack := applyNewState rule.newState ctx.stack } out
  | none =>
    if ctx.pos ≥ n then out
    else if text[ctx.pos]! == '\n' then
      let t := if env.extended then Token.Text else Token.Text.Whitespace
      runLoop env callbacks { ctx with pos := ctx.pos + 1, stack := #[env.table.root] }
        (out.push ⟨ctx.pos, t, "\n"⟩)
    else
      runLoop env callbacks { ctx with pos := ctx.pos + 1 } (out.push ⟨ctx.pos, Token.Error, text[ctx.pos]!.toString⟩)

/-- Run a table on `text` starting with the given state stack (empty: `('root',)`). -/
def runTable (env : LexEnv) (callbacks : String → Option Callback) (stack : Array String := #[]) :
    Array Tok :=
  let st := if stack.isEmpty then #[env.table.root] else stack.map env.table.stateId
  runLoop env callbacks { pos := 0, stack := st } #[]

/-! ## Lexers -/

/-- A lexer instance (`pygments.lexer.Lexer`). `run opts text stack` is
`get_tokens_unprocessed` on already-preprocessed text (an empty stack is the default). -/
structure Lexer where
  name : String
  className : String
  aliases : Array String := #[]
  filenames : Array String := #[]
  aliasFilenames : Array String := #[]
  priority : Float := 0
  options : LexerOptions := {}
  run : LexerOptions → Array Char → Array String → Array Tok

instance : Inhabited Lexer := ⟨{ name := "", className := "", run := fun _ _ _ => #[] }⟩

namespace Lexer

/-- `get_tokens_unprocessed(text)`. -/
def getTokensUnprocessed (l : Lexer) (text : String) : Array Tok :=
  l.run l.options (Regex.toChars text) #[]

/-- `get_tokens(text)`: preprocess the input as pygments does, then lex. -/
def getTokens (l : Lexer) (text : String) : Array (TokenType × String) :=
  (l.run l.options (Regex.toChars (preprocessInput l.options text)) #[]).map fun t => (t.ttype, t.value)

/-- A copy with different options. -/
def withOptions (l : Lexer) (o : LexerOptions) : Lexer := { l with options := o }

end Lexer

end Rich.Pygments
