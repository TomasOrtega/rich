from harness import case, main
from rich.__main__ import make_test_card


@case("demo_test_card", width=100)
def _(c):
    c.print(make_test_card())


@case("demo_test_card_narrow", width=60, color_system="256")
def _(c):
    c.print(make_test_card())


if __name__ == "__main__":
    main()
