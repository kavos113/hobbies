import integer

class Fraction:
    def __init__(self, n, d) -> None:
        self.n = n
        self.d = d 

    def __neg__(self):
        return Fraction(-self.n, self.d)

    def __pos__(self):
        return Fraction(self.n, self.d)

    def __add__(self, other):
        newd = integer.lcm(self.d, other.d)
        return Fraction(
            self.n * (newd // self.d) + other.n * (newd // self.n),
            newd
        )

    def __sub__(self, other):
        return self + -other

    def __mul__(self, other):
        return Fraction(
            self.n * other.n,
            self.d * other.d
        )

    def __truediv__(self, other):
        return Fraction(
            self.n * other.d,
            self.d * other.n
        )

    # TODO
    def __eq__(self, value) -> bool:
        return self.n == value.n and self.d == value.d 