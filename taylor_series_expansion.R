# f(x) = x^4 - 3x^3 - 25x^2 - 4x - 10
# Expansion around x1 = -2, evaluated at x2 = x1 + dx = 1
rm(list = ls())
f <- function(x) x^4 - 3 * x^3 - 25 * x^2 - 4 * x - 10

x <- seq(-5, 5, by = 0.1)
y <- f(x)

plot(x, y, type = "l", col = "blue", lwd = 2,
     xlab = "x", ylab = "f(x)",
     main = "Taylor series approximation of f(x)")
x1 <- -2
dx <- 3
x2 <- x1 + dx

y1 <- f(x1)
y_exact <- f(x2)

points(x1, y1, pch = 9, cex = 0.5, col = "red")
points(x2, y_exact, pch = 2, cex = 1, col = "black")

# Derivatives at x1
d1 <- 4 * x1^3 - 9 * x1^2 - 50 * x1 - 4     # f'(x1)
d2 <- 12 * x1^2 - 18 * x1 - 50              # f''(x1)
d3 <- 24 * x1 - 18                          # f'''(x1)
d4 <- 24                                    # f''''(x1), constant for a quartic

# Taylor approximations, adding one term at a time
approx0 <- y1
approx1 <- approx0 + d1 * dx
approx2 <- approx1 + d2 * dx^2 / factorial(2)
approx3 <- approx2 + d3 * dx^3 / factorial(3)
approx4 <- approx3 + d4 * dx^4 / factorial(4)

points(x2, approx1, pch = 5, cex = 0.5, col = "red")
points(x2, approx2, pch = 5, cex = 0.5, col = "blue")
points(x2, approx3, pch = 5, cex = 0.5, col = "green")
points(x2, approx4, pch = 5, cex = 0.5, col = "cyan")

# findings
cat(sprintf("Exact value at x = %g: f = %.4f\n\n", x2, y_exact))
cat(sprintf("Up to 1st derivative: %.4f, error = %.4f\n", approx1, y_exact - approx1))
cat(sprintf("Up to 2nd derivative: %.4f, error = %.4f\n", approx2, y_exact - approx2))
cat(sprintf("Up to 3rd derivative: %.4f, error = %.4f\n", approx3, y_exact - approx3))
cat(sprintf("Up to 4th derivative: %.4f, error = %.4f\n", approx4, y_exact - approx4))
cat("The 4th order result is exact, because f is a 4th order polynomial.\n")
