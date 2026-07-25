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

// Test a point that should be in the set (origin)
let result1 := isInMandelbrot(cx: 0.0, cy: 0.0, max_iter: 100, escape_radius: 2.0);
output result1;

// Test a point that should not be in the set  
let result2 := isInMandelbrot(cx: 2.0, cy: 2.0, max_iter: 100, escape_radius: 2.0);
output result2