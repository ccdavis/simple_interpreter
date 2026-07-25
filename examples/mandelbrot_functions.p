// Mandelbrot Set Generator using Functions
// Functions make the code more modular and easier to understand

// Function to calculate if a point is in the Mandelbrot set
func isInMandelbrot(cx: Float, cy: Float, max_iter: Int, escape_radius: Float) -> Bool {
    let iterations := 0;
    let zn_x := 0.0;
    let zn_iy := 0.0;
    let tmp_zx := 0.0;
    let not_escaped := true;
    
    for (not_escaped and (iterations < max_iter)) {
        tmp_zx := cx + (zn_x * zn_x - zn_iy * zn_iy);
        zn_iy := cy + 2.0 * zn_x * zn_iy;
        zn_x := tmp_zx;
        iterations := iterations + 1;
        
        if ((zn_x * zn_x + zn_iy * zn_iy) < 2.0 * escape_radius) {
            not_escaped := true
        } else {
            not_escaped := false
        }
    };
    
    if (iterations = max_iter and not_escaped) {
        return true
    } else {
        return false
    }
};

// Function to get the character for a point
func getPointChar(is_inside: Bool) -> Str {
    if (is_inside) {
        return "*"
    } else {
        return "."
    }
};

// Function to render a single line of the Mandelbrot set
func renderLine(x_coord: Float, y_start: Float, y_end: Float, y_steps: Int, max_iter: Int, escape_rad: Float) -> Str {
    let line := "";
    let y := y_start;
    let y_increment := (y_end - y_start) / Flt(y_steps);
    let count := 0;
    
    for (count < y_steps) {
        let in_set := isInMandelbrot(cx: x_coord, cy: y, max_iter: max_iter, escape_radius: escape_rad);
        let char := getPointChar(is_inside: in_set);
        line := line + char;
        y := y + y_increment;
        count := count + 1
    };
    
    return line
};

// Main program
output "Mandelbrot Set (80x40) - Function Version";

// Set up parameters
let x_resolution := 80;
let y_resolution := 40;
let max_iterations := 100;
let escape_radius := 2.0;

// Define viewport
let left := -2.0;
let right := 1.0;
let top := 1.0;
let bottom := -1.0;

let width := right - left;
let height := top - bottom;
let x_increment := width / Flt(x_resolution);

// Render the Mandelbrot set
let x := left;
let x_count := 0;
let total_points := 0;

for (x_count < x_resolution) {
    let line := renderLine(x_coord: x, y_start: bottom, y_end: top, y_steps: y_resolution, 
                           max_iter: max_iterations, escape_rad: escape_radius);
    output line;
    x := x + x_increment;
    x_count := x_count + 1;
    total_points := total_points + y_resolution
};

output "Total points calculated: ";
output total_points;
output "Complete!"