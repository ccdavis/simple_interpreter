func factorial(n: Int) -> Int {
    if (n <= 1) {
        return 1
    } else {
        let n_minus_1 := n - 1;
        let sub_result := factorial(n: n_minus_1);
        return n * sub_result
    }
};

let result := factorial(n: 3);
output result