from harness import case, main
from rich.scope import render_scope

SCOPE = {
    "zeta": 1,
    "__name__": "__main__",
    "Alpha": [1, 2, 3],
    "beta": {"k": (1, 2), "s": "x" * 30},
    "_private": None,
    "__doc__": None,
    "gamma": 3.5,
    "name": "rich",
}


@case("scope_basic", width=60)
def _(c):
    c.print(render_scope(SCOPE, title="locals"))


@case("scope_options", width=40)
def _(c):
    c.print(render_scope(SCOPE, sort_keys=False))
    c.print(render_scope(SCOPE, title="[b]limited", max_length=2, max_string=5, indent_guides=True))
    c.print(render_scope({}, title="empty"))


if __name__ == "__main__":
    main()
