// Recursion benchmark: exercises call frames, not arithmetic.
// fib(31) = 1346269 in ~37M instructions.
func fib(n: Int) -> Int {
    if (n < 2) { return n };
    return fib(n: n - 1) + fib(n: n - 2)
};
output fib(n: 31)
