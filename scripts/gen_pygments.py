#!/usr/bin/env python3
"""Generate the Pygments data used by `Rich.Pygments` / `Rich.Syntax`.

Run with the reference interpreter (pygments 2.21.0):

    uv run python -I scripts/gen_pygments.py

Writes
  Rich/Data/PygmentsLexers.lean   compiled RegexLexer rule tables (patterns after `words()`
                                  optimisation, `include`/`inherit`/`combined` resolved)
  Rich/Data/PygmentsStyles.lean   every builtin pygments style, as `style_for_token` results
  Rich/Data/PygmentsMapping.lean  the builtin lexer mapping (names, aliases, filename patterns,
                                  priorities) used by `get_lexer_by_name` / `guess_lexer`

The data are serialized into string literals (fields separated by U+001F) and parsed lazily
at run time, which keeps Lean compile times low.
"""

import os
import sys

import pygments
from pygments import lexers as _lexers
from pygments.lexer import RegexLexer
from pygments.lexers._mapping import LEXERS
from pygments.styles import get_all_styles, get_style_by_name
from pygments.token import STANDARD_TYPES, _TokenType

ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")
SEP = "\x1f"

# RegexLexer subclasses with Python code that is ported by hand in Lean (their tables are dumped
# too).  All "pure" RegexLexers (only token types, bygroups, using, default, include, words,
# combined; no Python callbacks or overridden methods) are dumped automatically.
HAND_PORTED_TABLES = [
    "YamlLexer",
    "MarkdownLexer",
    "LassoLexer",
    "LuaLexer",
    "BaseMakefileLexer",
    "_PythonConsoleLexerBase",
    # token_variants lexers: the default ('basic') variant of the instance table
    "CSharpLexer",
    "NemerleLexer",
]


_REMAP = None


def remap_specs():
    global _REMAP
    if _REMAP is None:
        _REMAP = _remap_specs()
    return _REMAP


def _remap_specs():
    """Lexers whose get_tokens_unprocessed only re-types tokens (`value in some_set`).

    Returns ({class: (start stack, [stage, ...])}, {set name: values}); a stage is an ordered list
    of (option guard, from token types (empty: any), set name, new token type) rules, the first
    matching rule of each stage applies."""
    import pygments.lexers.lisp as lisp
    from pygments.lexers._cocoa_builtins import COCOA_INTERFACES, COCOA_PRIMITIVES, COCOA_PROTOCOLS
    from pygments.lexers._php_builtins import MODULES as PHP_MODULES
    from pygments.lexers.c_cpp import CFamilyLexer
    from pygments.token import Comment, Keyword, Name, Operator

    classes = {c.__name__: c for c in _lexers._iter_lexerclasses()}
    sets = {}

    def S(name, values):
        sets[name] = sorted(set(values))
        return name

    cf = [
        ("stdlibhighlighting", [Name], S("cf_stdlib", CFamilyLexer.stdlib_types), Keyword.Type),
        ("c99highlighting", [Name], S("cf_c99", CFamilyLexer.c99_types), Keyword.Type),
        ("c11highlighting", [Name], S("cf_c11", CFamilyLexer.c11_atomic_types), Keyword.Type),
        ("platformhighlighting", [Name], S("cf_linux", CFamilyLexer.linux_types), Keyword.Type),
    ]
    cocoa = [
        (
            "",
            [Name, Name.Class],
            S("cocoa", set(COCOA_INTERFACES) | set(COCOA_PROTOCOLS) | set(COCOA_PRIMITIVES)),
            Name.Builtin.Pseudo,
        )
    ]
    specs = {}
    for n in [
        "CLexer",
        "CppLexer",
        "CharmciLexer",
        "ECLexer",
        "MqlLexer",
        "NesCLexer",
        "OmgIdlLexer",
        "PikeLexer",
        "PromelaLexer",
        "SwigLexer",
    ]:
        specs[n] = (None, [cf])
    cu = classes["CudaLexer"]
    specs["CudaLexer"] = (
        None,
        [
            cf,
            [
                ("", [Name], S("cuda_vq", cu.variable_qualifiers), Keyword.Type),
                ("", [Name], S("cuda_vt", cu.vector_types), Keyword.Type),
                ("", [Name], S("cuda_var", cu.variables), Name.Builtin),
                ("", [Name], S("cuda_ec", cu.execution_confs), Keyword.Pseudo),
                ("", [Name], S("cuda_fq", cu.function_qualifiers), Keyword.Reserved),
                ("", [Name], S("cuda_fn", cu.functions), Name.Function),
            ],
        ],
    )
    ar = classes["ArduinoLexer"]
    specs["ArduinoLexer"] = (
        None,
        [
            cf,
            [
                ("", [], S("ard_structure", ar.structure), Name.Builtin),
                ("", [], S("ard_operators", ar.operators), Operator),
                ("", [], S("ard_variables", ar.variables), Keyword.Reserved),
                ("", [], S("ard_suppress", ar.suppress_highlight), Name),
                ("", [], S("ard_functions", ar.functions), Name.Function),
            ],
        ],
    )
    ff = classes["FreeFemLexer"]
    specs["FreeFemLexer"] = (
        None,
        [
            cf,
            [
                ("", [], S("ff_operators", ff.operators), Operator),
                ("", [], S("ff_types", ff.types), Keyword.Type),
                ("", [], S("ff_fespaces", ff.fespaces), Name.Class),
                ("", [], S("ff_preprocessor", ff.preprocessor), Comment.Preproc),
                ("", [], S("ff_keywords", ff.keywords), Keyword.Reserved),
                ("", [], S("ff_functions", ff.functions), Name.Function),
                ("", [], S("ff_parameters", ff.parameters), Keyword.Pseudo),
                ("", [], S("ff_suppress", ff.suppress_highlight), Name),
            ],
        ],
    )
    for n in ["ObjectiveCLexer", "ObjectiveCppLexer", "LogosLexer"]:
        specs[n] = (None, [cf, cocoa])
    specs["SwiftLexer"] = (["root"], [cocoa])
    ex = classes["ElixirLexer"]
    specs["ElixirLexer"] = (
        ["root"],
        [
            [
                ("", [Name], S("ex_kw", ex.KEYWORD), Keyword),
                ("", [Name], S("ex_kwop", ex.KEYWORD_OPERATOR), Operator.Word),
                ("", [Name], S("ex_builtin", ex.BUILTIN), Keyword),
                ("", [Name], S("ex_decl", ex.BUILTIN_DECLARATION), Keyword.Declaration),
                ("", [Name], S("ex_ns", ex.BUILTIN_NAMESPACE), Keyword.Namespace),
                ("", [Name], S("ex_const", ex.CONSTANT), Name.Constant),
                ("", [Name], S("ex_pseudo", ex.PSEUDO_VAR), Name.Builtin.Pseudo),
            ]
        ],
    )
    specs["SchemeLexer"] = (
        ["root"],
        [
            [
                ("", [Name.Function, Name.Variable], S("scheme_kw", lisp.scheme_keywords), Keyword),
                (
                    "",
                    [Name.Function, Name.Variable],
                    S("scheme_builtins", lisp.scheme_builtins),
                    Name.Builtin,
                ),
            ]
        ],
    )
    cl = classes["CommonLispLexer"]()
    specs["CommonLispLexer"] = (
        ["root"],
        [
            [
                ("", [Name.Variable], S("cl_fn", cl.builtin_function), Name.Builtin),
                ("", [Name.Variable], S("cl_special", cl.special_forms), Keyword),
                ("", [Name.Variable], S("cl_macros", cl.macros), Name.Builtin),
                ("", [Name.Variable], S("cl_lambda", cl.lambda_list_keywords), Keyword),
                ("", [Name.Variable], S("cl_decl", cl.declarations), Keyword),
                ("", [Name.Variable], S("cl_types", cl.builtin_types), Keyword.Type),
                ("", [Name.Variable], S("cl_classes", cl.builtin_classes), Name.Class),
            ]
        ],
    )
    php_funcs = set()
    for key, value in PHP_MODULES.items():
        if key != "unknown":
            php_funcs.update(value)
    specs["PhpLexer"] = (
        ["root"],
        [[("funcnamehighlighting", [Name.Other], S("php_functions", php_funcs), Name.Builtin)]],
    )
    return specs, sets


# Lexers written entirely in Lean (no table).
HAND_PORTED = ["JsonLexer", "TextLexer", "MakefileLexer", "PythonConsoleLexer"]
# `using(..., **options)` keyword options that the Lean `LexerOptions` know.
USING_OPTIONS = {"_startinline", "startinline"}
# Pure lexers that are left out (none so far).
EXCLUDED = [x for x in os.environ.get("EXCLUDE_LEXERS", "").split(",") if x]
EXCLUDE_FILE = os.path.join(
    os.path.dirname(os.path.abspath(__file__)), "pygments_excluded_lexers.txt"
)
if os.path.exists(EXCLUDE_FILE):
    with open(EXCLUDE_FILE) as f:
        EXCLUDED += [ln.split("#")[0].strip() for ln in f if ln.split("#")[0].strip()]


def _acts_ok(a, needed):
    if a is None or type(a) is _TokenType:
        return True
    qn = getattr(a, "__qualname__", "")
    if qn.startswith("bygroups."):
        return all(x is None or _acts_ok(x, needed) for x in a.__closure__[0].cell_contents)
    if qn.startswith("using."):
        cv = dict(
            zip(a.__code__.co_freevars, [c.cell_contents for c in a.__closure__], strict=True)
        )
        if any(k not in USING_OPTIONS for k in cv.get("kwargs", {})):
            return False
        if cv.get("_other") is not None:
            needed.add(cv["_other"].__name__)
        return True
    return False


def pure_regex_lexers():
    """Names of RegexLexer classes that need no hand-written Lean code."""
    from pygments.lexer import ExtendedRegexLexer

    classes = {c.__name__: c for c in _lexers._iter_lexerclasses()}
    ok_ext = set(HAND_PORTED_TABLES) | set(HAND_PORTED) | set(remap_specs()[0]) | {"SchemeLexer"}
    cand = {}
    for name, cls in classes.items():
        if not issubclass(cls, RegexLexer) or issubclass(cls, ExtendedRegexLexer):
            continue
        if any(
            "get_tokens_unprocessed" in k.__dict__ or "__init__" in k.__dict__
            for k in cls.__mro__[: cls.__mro__.index(RegexLexer)]
        ):
            continue
        try:
            cls()
        except Exception:
            continue
        needed = set()
        good = all(_acts_ok(a, needed) for rules in cls._tokens.values() for _, a, _ in rules)
        if good:
            cand[name] = needed
    # drop lexers that use lexers we cannot run
    changed = True
    while changed:
        changed = False
        for name, needed in list(cand.items()):
            if any(n not in cand and n not in ok_ext for n in needed):
                del cand[name]
                changed = True
    return sorted(n for n in cand if n not in EXCLUDED)


def tok(t):
    assert type(t) is _TokenType, t
    return ".".join(t)


def lean_str(s):
    out = ['"']
    for ch in s:
        o = ord(ch)
        if ch == '"':
            out.append('\\"')
        elif ch == "\\":
            out.append("\\\\")
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\t":
            out.append("\\t")
        elif ch == "\r":
            out.append("\\r")
        elif 0xD800 <= o <= 0xDFFF:
            raise ValueError("surrogate in data")
        elif o < 0x20 or o == 0x7F:
            out.append(f"\\x{o:02x}")
        elif o < 0x10000 and not ch.isprintable() and ch != " ":
            out.append(f"\\u{o:04x}")
        else:
            out.append(ch)
    out.append('"')
    return "".join(out)


def fix_surrogates(pattern):
    # Lean strings cannot hold surrogates: turn them (and escaped ones) into \\uXXXX escapes,
    # which compile but never match (as surrogates never occur in Lean strings).
    out = []
    i = 0
    while i < len(pattern):
        ch = pattern[i]
        if ch == "\\" and i + 1 < len(pattern):
            nxt = pattern[i + 1]
            if 0xD800 <= ord(nxt) <= 0xDFFF:
                out.append(f"\\u{ord(nxt):04x}")
            else:
                out.append(ch + nxt)
            i += 2
            continue
        if 0xD800 <= ord(ch) <= 0xDFFF:
            out.append(f"\\u{ord(ch):04x}")
        else:
            out.append(ch)
        i += 1
    return "".join(out)


def find_class(name):
    for cls in _lexers._iter_lexerclasses():
        if cls.__name__ == name:
            return cls
    # helper classes that are not registered lexers
    import importlib

    for modname in ("shell", "make", "python"):
        mod = importlib.import_module("pygments.lexers." + modname)
        if hasattr(mod, name):
            return getattr(mod, name)
    raise KeyError(name)


class Ser:
    def __init__(self):
        self.fields = []
        self.needed = []

    def put(self, *xs):
        for x in xs:
            # escape the separator: U+001E U+0002 for U+001E, U+001E U+0001 for U+001F
            s = str(x).replace("\x1e", "\x1e\x02").replace(SEP, "\x1e\x01")
            self.fields.append(s)

    def action(self, a, owner):
        if a is None:
            self.put("N")
            return
        if type(a) is _TokenType:
            self.put("T", tok(a))
            return
        qn = getattr(a, "__qualname__", "")
        if qn.startswith("bygroups."):
            args = a.__closure__[0].cell_contents
            self.put("B", len(args))
            for x in args:
                if x is None:
                    self.put("_")
                else:
                    self.action(x, owner)
            return
        if qn.startswith("using."):
            cv = dict(
                zip(a.__code__.co_freevars, [c.cell_contents for c in a.__closure__], strict=True)
            )
            other = cv.get("_other")
            kwargs = cv.get("kwargs", {})
            assert all(k in USING_OPTIONS for k in kwargs), (owner, kwargs)
            opts = ";".join(f"{k}={v}" for k, v in sorted(kwargs.items()))
            stack = cv.get("gt_kwargs", {}).get("stack")
            name = "" if other is None else other.__name__
            if other is not None and name not in self.needed:
                self.needed.append(name)
            stack = list(stack) if stack else []
            self.put("U", name, opts, len(stack), *stack)
            return
        if ".<locals>.callback" in qn or "." in qn:
            # A lexer-specific callback, implemented by name in Lean.
            name = qn.replace(".<locals>.callback", "")
            args = []
            if a.__closure__:
                for var, cell in sorted(zip(a.__code__.co_freevars, a.__closure__, strict=True)):
                    v = cell.cell_contents
                    if type(v) is _TokenType:
                        args.append(("T", tok(v)))
                    elif isinstance(v, bool):
                        args.append(("B", "1" if v else "0"))
                    elif isinstance(v, int):
                        args.append(("I", str(v)))
                    elif isinstance(v, str):
                        args.append(("S", v))
                    else:
                        raise ValueError(f"callback arg {var}={v!r} in {owner}")
            self.put("F", name, len(args))
            for k, v in args:
                self.put(k, v)
            return
        raise ValueError(f"unknown action {a!r} in {owner}")

    def new_state(self, ns):
        if ns is None:
            self.put("-")
        elif isinstance(ns, int):
            self.put("P", -ns)
        elif ns == "#push":
            self.put("H")
        elif isinstance(ns, tuple):
            self.put("S", len(ns), *ns)
        else:
            raise ValueError(ns)


def dump_lexer(cls):
    inst = cls()  # builds cls._tokens
    s = Ser()
    toks = inst._tokens
    s.put(len(toks))
    for state, rules in toks.items():
        s.put(state, len(rules))
        for rex, action, ns in rules:
            pat = rex.__self__
            s.put(fix_surrogates(pat.pattern), pat.flags)
            s.action(action, cls.__name__)
            s.new_state(ns)
    return SEP.join(s.fields), s.needed


def write(path, text):
    with open(os.path.join(ROOT, path), "w", encoding="utf-8", newline="\n") as f:
        f.write(text)


def gen_lexers():
    done = {}
    specs, sets = remap_specs()
    queue = HAND_PORTED_TABLES + list(specs) + pure_regex_lexers()
    while queue:
        n = queue.pop(0)
        if n in done or n in HAND_PORTED:
            continue
        cls = find_class(n)
        assert issubclass(cls, RegexLexer), n
        data, needed = dump_lexer(cls)
        done[n] = data
        queue += needed
    lines = [
        f"/-! Generated by scripts/gen_pygments.py from pygments {pygments.__version__}: do not edit. -/",
        "",
        "namespace Rich.Data.Pygments",
        "",
        "/-- Compiled RegexLexer rule tables, by lexer class name. -/",
        "def regexLexerTables : Array (String × String) := #[",
    ]
    items = list(done.items())
    for i, (n, data) in enumerate(items):
        lines.append(
            "  ({}, {}){}".format(lean_str(n), lean_str(data), "," if i + 1 < len(items) else "")
        )
    lines.append("]")
    lines.append("")
    # DelegatingLexers whose two lexers are available
    from pygments.lexer import DelegatingLexer

    avail = set(done) | set(HAND_PORTED)
    deleg = []
    for cls in _lexers._iter_lexerclasses():
        if not issubclass(cls, DelegatingLexer) or cls.__name__ in HAND_PORTED:
            continue
        if any(
            "get_tokens_unprocessed" in k.__dict__
            for k in cls.__mro__[: cls.__mro__.index(DelegatingLexer)]
        ):
            continue
        try:
            inst = cls()
        except Exception:
            continue
        root, lang = type(inst.root_lexer).__name__, type(inst.language_lexer).__name__
        if root in avail and lang in avail:
            opts = ";".join(f"{k}={v}" for k, v in sorted(inst.language_lexer.options.items()))
            ropts = ";".join(f"{k}={v}" for k, v in sorted(inst.root_lexer.options.items()))
            deleg.append((cls.__name__, root, lang, tok(inst.needle), opts, ropts))
    lines.append(
        "/-- DelegatingLexers: class, root lexer, language lexer, needle, language/root options. -/"
    )
    lines.append(
        "def delegatingLexers : Array (String × String × String × String × String × String) := #["
    )
    for i, d in enumerate(deleg):
        lines.append(
            "  ({}){}".format(", ".join(lean_str(x) for x in d), "," if i + 1 < len(deleg) else "")
        )
    lines.append("]")
    lines.append("")
    # token re-typing post-processors
    lines.append("/-- Token re-typing stages (`get_tokens_unprocessed` overrides): class, spec. -/")
    lines.append("def remapSpecs : Array (String × String) := #[")
    items = list(specs.items())
    for i, (n, (stack, stages)) in enumerate(items):
        f = [str(len(stack or [])), *(stack or []), str(len(stages))]
        for stage in stages:
            f.append(str(len(stage)))
            for opt, froms, setname, to in stage:
                f += [opt, str(len(froms)), *[tok(t) for t in froms], setname, tok(to)]
        lines.append(
            "  ({}, {}){}".format(
                lean_str(n), lean_str(SEP.join(f)), "," if i + 1 < len(items) else ""
            )
        )
    lines.append("]")
    lines.append("/-- Value sets used by `remapSpecs`. -/")
    lines.append("def remapSets : Array (String × String) := #[")
    items = list(sets.items())
    for i, (n, vals) in enumerate(items):
        assert not any(SEP in v for v in vals)
        lines.append(
            "  ({}, {}){}".format(
                lean_str(n), lean_str(SEP.join(vals)), "," if i + 1 < len(items) else ""
            )
        )
    lines.append("]")
    from pygments.lexers._lua_builtins import MODULES as LUA_MODULES

    lua = set()
    for v in LUA_MODULES.values():
        lua.update(v)
    lines.append("/-- `LuaLexer` builtin function names. -/")
    lines.append(f"def luaFunctions : String := {lean_str(SEP.join(sorted(lua)))}")
    lines.append("")
    # Lasso builtins (LassoLexer builtinshighlighting)
    from pygments.lexers._lasso_builtins import BUILTINS, MEMBERS

    lb, lm = set(), set()
    for v in BUILTINS.values():
        lb.update(v)
    for v in MEMBERS.values():
        lm.update(v)
    lines.append("/-- `LassoLexer` builtins and members (lower case). -/")
    lines.append(f"def lassoBuiltins : String := {lean_str(SEP.join(sorted(lb)))}")
    lines.append(f"def lassoMembers : String := {lean_str(SEP.join(sorted(lm)))}")
    lines.append("")
    lines.append("end Rich.Data.Pygments")
    write("Rich/Data/PygmentsLexers.lean", "\n".join(lines) + "\n")
    print("lexers:", len(done), "tables;", len(deleg), "delegating")


def gen_styles():
    items = []
    for name in sorted(get_all_styles()):
        st = get_style_by_name(name)
        f = [name, st.background_color or "", st.highlight_color or "", str(len(st._styles))]
        for t in st._styles:
            d = st.style_for_token(t)
            f += [
                tok(t),
                d["color"] or "",
                d["bgcolor"] or "",
                f"{d['bold']:d}{d['italic']:d}{d['underline']:d}",
            ]
        for x in f:
            assert SEP not in x
        items.append((name, SEP.join(f)))
    lines = [
        f"/-! Generated by scripts/gen_pygments.py from pygments {pygments.__version__}: do not edit. -/",
        "",
        "namespace Rich.Data.Pygments",
        "",
        "/-- Builtin pygments styles: name, background_color, highlight_color, then per token type",
        "in `_styles`: token, color, bgcolor, bold/italic/underline flags (`style_for_token`). -/",
        "def styleTables : Array (String × String) := #[",
    ]
    for i, (n, data) in enumerate(items):
        lines.append(
            "  ({}, {}){}".format(lean_str(n), lean_str(data), "," if i + 1 < len(items) else "")
        )
    lines.append("]")
    lines.append("")
    lines.append("/-- `pygments.token.STANDARD_TYPES` (token, short name). -/")
    lines.append(
        f"def standardTypes : String := {lean_str(SEP.join(x for t, short in STANDARD_TYPES.items() for x in (tok(t), short)))}"
    )
    lines.append("")
    lines.append("end Rich.Data.Pygments")
    write("Rich/Data/PygmentsStyles.lean", "\n".join(lines) + "\n")
    print("styles:", len(items))


def gen_mapping():
    f = []
    count = 0
    classes = {c.__name__: c for c in _lexers._iter_lexerclasses()}
    for key, (_modname, name, aliases, filenames, _mimetypes) in LEXERS.items():
        cls = classes[key]
        f += [
            key,
            name,
            str(len(aliases)),
            *aliases,
            str(len(filenames)),
            *filenames,
            str(len(cls.alias_filenames)),
            *cls.alias_filenames,
            repr(float(cls.priority)),
        ]
        count += 1
    for x in f:
        assert SEP not in x
    lines = [
        f"/-! Generated by scripts/gen_pygments.py from pygments {pygments.__version__}: do not edit. -/",
        "",
        "namespace Rich.Data.Pygments",
        "",
        "/-- `pygments.lexers._mapping.LEXERS` in order: class name, name, aliases, filenames,",
        f"alias_filenames, priority ({count} lexers). -/",
        f"def lexerMapping : String := {lean_str(SEP.join(f))}",
        "",
        "end Rich.Data.Pygments",
    ]
    write("Rich/Data/PygmentsMapping.lean", "\n".join(lines) + "\n")
    print("mapping:", count)


if __name__ == "__main__":
    what = sys.argv[1:] or ["lexers", "styles", "mapping"]
    if "lexers" in what:
        gen_lexers()
    if "styles" in what:
        gen_styles()
    if "mapping" in what:
        gen_mapping()
