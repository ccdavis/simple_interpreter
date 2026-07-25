func test(a: Int) -> Int {
    output "Parameter a:";
    output a;
    return a + 1
};

output "Calling test(a: 5)";
let result := test(a: 5);
output "Result:";
output result