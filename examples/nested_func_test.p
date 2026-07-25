func square(n: Int) -> Int {
    return n * n
};

func cube(n: Int) -> Int {
    let sq := square(n: n);
    return sq * n
};

let result := cube(n: 3);
output result