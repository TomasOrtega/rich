# Third-party test data

* `spec.json`: the CommonMark Spec 0.31.2 examples (https://spec.commonmark.org/),
  Copyright John MacFarlane, licensed under CC-BY-SA 4.0.
* `fixtures/`: test fixtures from markdown-it-py (https://github.com/executablebooks/markdown-it-py),
  MIT License, Copyright (c) 2020 ExecutableBookProject, and markdown-it (MIT, Copyright (c) 2014 Vitaly Puzrin, Alex Kocharin).

They are used only as test inputs; `tests/markdown/gen_cases.py` turns them into `cases.jsonl`
(not committed: regenerate with the rich-bench venv's Python).
