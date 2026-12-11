import Std.Data.HashMap

/-!
# Pygments token types (`pygments.token`)

A token type is the path of names below the root `Token`, like Python's `_TokenType` tuple:
`Token.Keyword.Constant` is `⟨#["Keyword", "Constant"]⟩`. Equality and hashing are structural
(Python token types are singletons, so identity and equality coincide there too).

* `t.child "Foo"` is Python's `t.Foo` (creating a subtype on attribute access),
* `t.parent`, `t.split`, `t.contains u` (`u in t`) and `toString` (`repr`) behave as in pygments,
* `TokenType.ofString` is `pygments.token.string_to_tokentype`,
* every type of `STANDARD_TYPES` is a constant such as `Token.Name.Builtin.Pseudo`
  (pygments' module-level aliases `String`/`Number` are spelled `Token.Literal.String`/`Token.Literal.Number`).
-/

namespace Rich.Pygments

/-- A pygments token type (`_TokenType`). -/
structure TokenType where
  parts : Array String
  deriving BEq, Hashable, Repr, Inhabited, Ord

namespace TokenType

/-- The root token type `Token`. -/
def root : TokenType := ⟨#[]⟩

/-- Python's `ttype.Name` attribute access. -/
@[inline] def child (t : TokenType) (name : String) : TokenType := ⟨t.parts.push name⟩

/-- The parent type (`ttype.parent`); `none` for `Token`. -/
def parent (t : TokenType) : Option TokenType :=
  if t.parts.isEmpty then none else some ⟨t.parts.pop⟩

/-- Ancestors from `Token` down to this type (`ttype.split()`). -/
def split (t : TokenType) : Array TokenType :=
  (Array.range (t.parts.size + 1)).map fun i => ⟨t.parts.extract 0 i⟩

/-- `other in t`: is `other` this type or one of its subtypes? -/
def contains (t other : TokenType) : Bool :=
  other.parts.size ≥ t.parts.size && (other.parts.extract 0 t.parts.size) == t.parts

/-- `repr(ttype)`, e.g. `Token.Keyword.Constant`. -/
protected def toString (t : TokenType) : String :=
  if t.parts.isEmpty then "Token" else "Token." ++ ".".intercalate t.parts.toList

instance : ToString TokenType := ⟨TokenType.toString⟩

/-- Dotted name without the `Token.` prefix (`""` for the root). -/
def dotted (t : TokenType) : String := ".".intercalate t.parts.toList

/-- `pygments.token.string_to_tokentype`: `"Keyword.Constant"`, `"Token.Keyword"` or `""`. -/
def ofString (s : String) : TokenType := Id.run do
  if s.isEmpty then return root
  let mut node := root
  for item in s.splitOn "." do
    -- `Token.Token` is an alias of `Token`
    if item == "Token" && node.parts.isEmpty then continue
    node := node.child item
  return node

end TokenType

/-- The root token type. -/
def Token : TokenType := TokenType.root
def Token.Text : TokenType := ⟨#["Text"]⟩
def Token.Text.Whitespace : TokenType := ⟨#["Text", "Whitespace"]⟩
def Token.Escape : TokenType := ⟨#["Escape"]⟩
def Token.Error : TokenType := ⟨#["Error"]⟩
def Token.Other : TokenType := ⟨#["Other"]⟩
def Token.Keyword : TokenType := ⟨#["Keyword"]⟩
def Token.Keyword.Constant : TokenType := ⟨#["Keyword", "Constant"]⟩
def Token.Keyword.Declaration : TokenType := ⟨#["Keyword", "Declaration"]⟩
def Token.Keyword.Namespace : TokenType := ⟨#["Keyword", "Namespace"]⟩
def Token.Keyword.Pseudo : TokenType := ⟨#["Keyword", "Pseudo"]⟩
def Token.Keyword.Reserved : TokenType := ⟨#["Keyword", "Reserved"]⟩
def Token.Keyword.Type : TokenType := ⟨#["Keyword", "Type"]⟩
def Token.Name : TokenType := ⟨#["Name"]⟩
def Token.Name.Attribute : TokenType := ⟨#["Name", "Attribute"]⟩
def Token.Name.Builtin : TokenType := ⟨#["Name", "Builtin"]⟩
def Token.Name.Builtin.Pseudo : TokenType := ⟨#["Name", "Builtin", "Pseudo"]⟩
def Token.Name.Class : TokenType := ⟨#["Name", "Class"]⟩
def Token.Name.Constant : TokenType := ⟨#["Name", "Constant"]⟩
def Token.Name.Decorator : TokenType := ⟨#["Name", "Decorator"]⟩
def Token.Name.Entity : TokenType := ⟨#["Name", "Entity"]⟩
def Token.Name.Exception : TokenType := ⟨#["Name", "Exception"]⟩
def Token.Name.Function : TokenType := ⟨#["Name", "Function"]⟩
def Token.Name.Function.Magic : TokenType := ⟨#["Name", "Function", "Magic"]⟩
def Token.Name.Property : TokenType := ⟨#["Name", "Property"]⟩
def Token.Name.Label : TokenType := ⟨#["Name", "Label"]⟩
def Token.Name.Namespace : TokenType := ⟨#["Name", "Namespace"]⟩
def Token.Name.Other : TokenType := ⟨#["Name", "Other"]⟩
def Token.Name.Tag : TokenType := ⟨#["Name", "Tag"]⟩
def Token.Name.Variable : TokenType := ⟨#["Name", "Variable"]⟩
def Token.Name.Variable.Class : TokenType := ⟨#["Name", "Variable", "Class"]⟩
def Token.Name.Variable.Global : TokenType := ⟨#["Name", "Variable", "Global"]⟩
def Token.Name.Variable.Instance : TokenType := ⟨#["Name", "Variable", "Instance"]⟩
def Token.Name.Variable.Magic : TokenType := ⟨#["Name", "Variable", "Magic"]⟩
def Token.Literal : TokenType := ⟨#["Literal"]⟩
def Token.Literal.Date : TokenType := ⟨#["Literal", "Date"]⟩
def Token.Literal.String : TokenType := ⟨#["Literal", "String"]⟩
def Token.Literal.String.Affix : TokenType := ⟨#["Literal", "String", "Affix"]⟩
def Token.Literal.String.Backtick : TokenType := ⟨#["Literal", "String", "Backtick"]⟩
def Token.Literal.String.Char : TokenType := ⟨#["Literal", "String", "Char"]⟩
def Token.Literal.String.Delimiter : TokenType := ⟨#["Literal", "String", "Delimiter"]⟩
def Token.Literal.String.Doc : TokenType := ⟨#["Literal", "String", "Doc"]⟩
def Token.Literal.String.Double : TokenType := ⟨#["Literal", "String", "Double"]⟩
def Token.Literal.String.Escape : TokenType := ⟨#["Literal", "String", "Escape"]⟩
def Token.Literal.String.Heredoc : TokenType := ⟨#["Literal", "String", "Heredoc"]⟩
def Token.Literal.String.Interpol : TokenType := ⟨#["Literal", "String", "Interpol"]⟩
def Token.Literal.String.Other : TokenType := ⟨#["Literal", "String", "Other"]⟩
def Token.Literal.String.Regex : TokenType := ⟨#["Literal", "String", "Regex"]⟩
def Token.Literal.String.Single : TokenType := ⟨#["Literal", "String", "Single"]⟩
def Token.Literal.String.Symbol : TokenType := ⟨#["Literal", "String", "Symbol"]⟩
def Token.Literal.Number : TokenType := ⟨#["Literal", "Number"]⟩
def Token.Literal.Number.Bin : TokenType := ⟨#["Literal", "Number", "Bin"]⟩
def Token.Literal.Number.Float : TokenType := ⟨#["Literal", "Number", "Float"]⟩
def Token.Literal.Number.Hex : TokenType := ⟨#["Literal", "Number", "Hex"]⟩
def Token.Literal.Number.Integer : TokenType := ⟨#["Literal", "Number", "Integer"]⟩
def Token.Literal.Number.Integer.Long : TokenType := ⟨#["Literal", "Number", "Integer", "Long"]⟩
def Token.Literal.Number.Oct : TokenType := ⟨#["Literal", "Number", "Oct"]⟩
def Token.Operator : TokenType := ⟨#["Operator"]⟩
def Token.Operator.Word : TokenType := ⟨#["Operator", "Word"]⟩
def Token.Punctuation : TokenType := ⟨#["Punctuation"]⟩
def Token.Punctuation.Marker : TokenType := ⟨#["Punctuation", "Marker"]⟩
def Token.Comment : TokenType := ⟨#["Comment"]⟩
def Token.Comment.Hashbang : TokenType := ⟨#["Comment", "Hashbang"]⟩
def Token.Comment.Multiline : TokenType := ⟨#["Comment", "Multiline"]⟩
def Token.Comment.Preproc : TokenType := ⟨#["Comment", "Preproc"]⟩
def Token.Comment.PreprocFile : TokenType := ⟨#["Comment", "PreprocFile"]⟩
def Token.Comment.Single : TokenType := ⟨#["Comment", "Single"]⟩
def Token.Comment.Special : TokenType := ⟨#["Comment", "Special"]⟩
def Token.Generic : TokenType := ⟨#["Generic"]⟩
def Token.Generic.Deleted : TokenType := ⟨#["Generic", "Deleted"]⟩
def Token.Generic.Emph : TokenType := ⟨#["Generic", "Emph"]⟩
def Token.Generic.Error : TokenType := ⟨#["Generic", "Error"]⟩
def Token.Generic.Heading : TokenType := ⟨#["Generic", "Heading"]⟩
def Token.Generic.Inserted : TokenType := ⟨#["Generic", "Inserted"]⟩
def Token.Generic.Output : TokenType := ⟨#["Generic", "Output"]⟩
def Token.Generic.Prompt : TokenType := ⟨#["Generic", "Prompt"]⟩
def Token.Generic.Strong : TokenType := ⟨#["Generic", "Strong"]⟩
def Token.Generic.Subheading : TokenType := ⟨#["Generic", "Subheading"]⟩
def Token.Generic.EmphStrong : TokenType := ⟨#["Generic", "EmphStrong"]⟩
def Token.Generic.Traceback : TokenType := ⟨#["Generic", "Traceback"]⟩

end Rich.Pygments
