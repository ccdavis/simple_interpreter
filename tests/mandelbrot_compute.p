let x_resolution := 1600;
let y_resolution := 1600;
let max_iterations := 100;

let x_min := -1.5;
let x_max := 1.0;
let y_min := -1.0;
let y_max := 1.0;

let x_step := (x_max - x_min) / x_resolution;
let y_step := (y_max - y_min) / y_resolution;

let total := 0;
let checksum := 0;

let y := y_min;
for (y < y_max) {
    let x := x_min;
    for (x < x_max) {
        let zx := 0.0;
        let zy := 0.0;
        let k := 0;
        let escaped := false;
        for (k < max_iterations) {
            let zx2 := zx * zx - zy * zy + x;
            zy := 2.0 * zx * zy + y;
            zx := zx2;
            let mag := zx * zx + zy * zy;
            if (mag >= 4.0) {
                escaped := true;
                k := max_iterations;
            } else {
                k := k + 1;
            };
        };
        if (escaped) {
            total := total + k;
            checksum := checksum + k;
        } else {
            total := total + max_iterations;
            checksum := checksum + max_iterations;
        };
        x := x + x_step;
    };
    y := y + y_step;
};

output total
output checksum
