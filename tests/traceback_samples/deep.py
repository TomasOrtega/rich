def recurse(n):
    if n == 0:
        raise RecursionError("maximum recursion depth exceeded")
    return recurse(n - 1)
