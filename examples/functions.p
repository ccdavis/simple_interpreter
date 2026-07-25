func add(a: Int, b: Int) -> Int {
    return a + b
};

func multiply(x: Int, y: Int) -> Int {
    return x * y
};

func factorial(n: Int) -> Int {
    if (n <= 1) {
        return 1
    } else {
        return n * factorial(n: n - 1)
    }
};

let sum := add(a: 5, b: 3);
output "5 + 3 =";
output sum;

let product := multiply(x: 4, y: 7);
output "4 * 7 =";
output product;

output "Factorial of 5:";
output factorial(n: 5);

func greet(name: Str, age: Int) -> Unit {
    output "Hello,";
    output name;
    output "You are";
    output age;
    output "years old"
};

greet(name: "Alice", age: 30)