func add(a: Int, b: Int) -> Int {
    return a + b
};

func multiply(x: Int, y: Int) -> Int {
    return x * y
};

func calculate(p: Int, q: Int, r: Int) -> Int {
    let sum := add(a: p, b: q);
    let product := multiply(x: sum, y: r);
    return product
};

let result := calculate(p: 2, q: 3, r: 4);
output "Result: ";
output result