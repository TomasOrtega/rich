"""Sphinx configuration for the documentation site (built by scripts/build_docs.sh)."""

from pygments.lexers import Lean4Lexer

project = "rich for Lean 4"
author = "Tomas Ortega"
copyright = "2026, Tomas Ortega"
release = "0.1.0"

extensions = ["myst_parser", "sphinx_copybutton", "sphinx_rtd_theme"]
source_suffix = {".md": "markdown"}
exclude_patterns = ["_build"]
myst_heading_anchors = 3

# The same look as Python rich's documentation.
html_theme = "sphinx_rtd_theme"
html_title = "rich for Lean 4"
templates_path = ["_templates"]
html_static_path = ["_static"]
html_css_files = [
    "https://cdnjs.cloudflare.com/ajax/libs/firacode/6.2.0/fira_code.min.css",
    "custom.css",
]
html_theme_options = {"navigation_depth": 2}
html_context = {
    "display_github": True,
    "github_user": "TomasOrtega",
    "github_repo": "rich",
    "github_version": "main",
    "conf_py_path": "/docs/",
}
copybutton_exclude = ".linenos, .gp"


def setup(app):
    # Pygments' `lean` is Lean 3; every code block here is Lean 4.
    app.add_lexer("lean", Lean4Lexer)
