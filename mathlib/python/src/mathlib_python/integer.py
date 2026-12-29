def gcd(a, b): 
    if a > b:
        return gcd(b, a)
    if a == 0:
        return a
    return gcd(b % a, a)

def lcm(a, b):
    return a * b // gcd(a, b)