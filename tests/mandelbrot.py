def mandelbrot(h: int, w: int, max_iter: int) -> int:
    """Compute escape iterations for a grid; returns checksum to prevent dead-code elimination."""
    y_min, y_max = -1.0, 1.0
    x_min, x_max = -1.5, 1.0
    total = 0
    for i in range(h):
        for j in range(w):
            x = x_min + j * (x_max - x_min) / w
            y = y_min + i * (y_max - y_min) / h
            zx = 0.0
            zy = 0.0
            escaped = False
            for k in range(max_iter):
                zx2 = zx * zx - zy * zy + x
                zy = 2.0 * zx * zy + y
                zx = zx2
                if zx * zx + zy * zy >= 4.0:
                    total += k
                    escaped = True
                    break
            if not escaped:
                total += max_iter
    return total


def main():
    # Match the Rust benchmark settings: 1600x1600 grid, 100 iterations.
    checksum = mandelbrot(1600, 1600, 100)
    print(checksum)


if __name__ == "__main__":
    main()
