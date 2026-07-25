#!/usr/bin/env python3
"""Independent oracle for tests/mandelbrot_small.p.

A faithful replica of that program -- same constants, same update order, same escape
test -- so the interpreter can be checked against something that was not produced by it.
Unlike tests/mandelbrot.py this is not a nicer implementation of the Mandelbrot set; it
is deliberately a transliteration, transposed output and all.

    uv run --quiet python tests/mandelbrot_reference.py > /tmp/ref.txt
    cargo run --release tests/mandelbrot_small.p | grep -E '^[.*]+$' > /tmp/got.txt
    diff /tmp/ref.txt /tmp/got.txt
"""

y_resolution, x_resolution = 40, 80
max_iterations, escape_radius = 100, 2.0
left, right, top, bottom = -2.0, 1.0, 1.0, -1.0
lower_boundary = bottom
x_increment = (right - left) / x_resolution
y_increment = (top - bottom) / y_resolution
points = 0.0
out = []
while left < right:
    line = ""
    while bottom < top:
        points += 1
        iterations = 0
        zn_x = zn_iy = 0.0
        not_escaped = True
        while not_escaped and iterations < max_iterations:
            tmp_zx = left + (zn_x * zn_x - zn_iy * zn_iy)
            zn_iy = bottom + 2.0 * zn_x * zn_iy
            zn_x = tmp_zx
            iterations += 1
            not_escaped = (zn_x * zn_x + zn_iy * zn_iy) < 2.0 * escape_radius
        in_set = (iterations == max_iterations) and not_escaped
        line += "*" if in_set else "."
        bottom += y_increment
    out.append(line)
    bottom = lower_boundary
    left += x_increment
print("\n".join(out))
