from harness import case, main


def run(c, code, local_vars=None):
    # compile under a pseudo filename so rich's caller-frame path is "<test>" with no link
    exec(compile(code, "<test>", "exec"), {"c": c}, dict(local_vars or {}))


@case("console_log_basic", width=60, highlight=True)
def _(c):
    run(c, "c.log('Hello', '[bold]world[/]', 42)")
    run(c, "c.log('Repeated time is omitted', {'a': 1})")
    run(c, "c.log()")


@case("console_log_options", width=60)
def _(c):
    run(c, "c.log('styled', style='bold red')")
    run(c, "c.log('right', justify='right')")
    run(
        c,
        "c.log('A long message that wraps around the narrow console width because it goes on and on')",
    )
    run(c, "c.log('[not markup]', markup=False)")


@case("console_log_locals", width=70)
def _(c):
    run(
        c,
        "c.log('With locals', log_locals=True)",
        {"x": 1, "name": "rich", "items": [1, 2, 3], "__hidden": 0},
    )


@case("console_log_settings", width=60)
def _(c):
    c._log_render.time_format = "[%Y-%m-%d %H:%M]"
    run(c, "c.log('custom time format')")
    c._log_render.show_path = False
    run(c, "c.log('no path')")
    c._log_render.show_time = False
    run(c, "c.log('no time')")


if __name__ == "__main__":
    main()
