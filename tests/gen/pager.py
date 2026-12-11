from harness import case, main
from rich.pager import Pager
from rich.panel import Panel


class FilePager(Pager):
    def __init__(self, console):
        self.console = console

    def show(self, content):
        self.console.file.write("<<PAGER>>\n" + content + "<<END>>\n")


@case("pager_basic", width=40)
def _(c):
    with c.pager(FilePager(c)):
        c.print("[bold]paged[/] content")
        c.print(Panel("in pager", border_style="red"))
    c.print("after")


@case("pager_styles", width=40)
def _(c):
    with c.pager(FilePager(c), styles=True):
        c.print("[bold red]styled[/] [link=http://x]link stripped[/link]")
    with c.pager(FilePager(c), styles=True, links=True):
        c.print("[italic link=http://x]link kept[/]")
    with c.pager(FilePager(c), links=True):
        c.print("[green link=http://y]no styles[/]")


@case("pager_error", width=40)
def _(c):
    try:
        with c.pager(FilePager(c)):
            c.print("[bold]before error[/]")
            raise ValueError("x")
    except ValueError:
        c.print("caught")


@case("pager_empty", width=40, record=True)
def _(c):
    with c.pager(FilePager(c)):
        pass
    c.print("recorded")
    c.file.write(c.export_text())


if __name__ == "__main__":
    main()
