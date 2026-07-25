#!/usr/bin/env ruby
# Ruby transliteration of tests/mandelbrot_bench.p, for language comparison.
#
# Deliberately a line-for-line port rather than idiomatic Ruby: same loop structure, same
# scalar float arithmetic, same update order, same per-line string building. Anything
# "better" (Complex, blocks, map) would measure a different program.
#
#     ruby tests/mandelbrot_bench.rb

points = 0.0

y_resolution = 400
x_resolution = 400

max_iterations = 100
escape_radius = 2.0

left = -2.0
right = 1.0
top = 1.0
bottom = -1.0
lower_boundary = bottom

height = top - bottom
width = right - left

x_increment = width / x_resolution
y_increment = height / y_resolution

puts "Mandelbrot Set (80x40)"

while left < right
  line = ""
  while bottom < top
    points = points + 1

    in_mandelbrot = false
    iterations = 0

    zn_x = 0.0
    zn_iy = 0.0
    tmp_zx = 0.0

    not_escaped = true
    while not_escaped && (iterations < max_iterations)
      tmp_zx = left + (zn_x * zn_x - zn_iy * zn_iy)
      zn_iy = bottom + 2.0 * zn_x * zn_iy
      zn_x = tmp_zx
      iterations = iterations + 1
      if (zn_x * zn_x + zn_iy * zn_iy) < 2.0 * escape_radius
        not_escaped = true
      else
        not_escaped = false
      end
    end

    if iterations == max_iterations && not_escaped
      in_mandelbrot = true
    else
      in_mandelbrot = false
    end

    if in_mandelbrot
      line = line + "*"
    else
      line = line + "."
    end
    bottom = bottom + y_increment
  end

  puts line
  bottom = lower_boundary
  left = left + x_increment
end

puts points
puts "Complete!"
