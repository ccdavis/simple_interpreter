// Simplified Mandelbrot with functions - avoiding complex AND conditions

func isInMandelbrot(cx: Float, cy: Float) -> Bool {
    let iterations := 0;
    let max_iter := 10;
    let zn_x := 0.0;
    let zn_iy := 0.0;
    let tmp_zx := 0.0;
    
    for (iterations < max_iter) {
        tmp_zx := cx + (zn_x * zn_x - zn_iy * zn_iy);
        zn_iy := cy + 2.0 * zn_x * zn_iy;
        zn_x := tmp_zx;
        iterations := iterations + 1;
        
        if ((zn_x * zn_x + zn_iy * zn_iy) > 4.0) {
            return false
        }
    };
    
    return true
};

// Main program
output "Simple Mandelbrot (10x8) - Function Version";

let x := -2.0;
let y := -1.0;
let row := 0;

for (row < 8) {
    let line := "";
    let col := 0;
    let x := -2.0;
    
    for (col < 10) {
        let in_set := isInMandelbrot(cx: x, cy: y);
        if (in_set) {
            line := line + "*"
        } else {
            line := line + "."
        };
        x := x + 0.4;
        col := col + 1
    };
    
    output line;
    y := y + 0.25;
    row := row + 1
};

output "Complete!"