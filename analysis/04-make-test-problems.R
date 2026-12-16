# Write the battery of test problems used to check the solvers in
# harness/solvers.R and to compare them with SciPy and the itp package.
#
# Most problems are from Alefeld, Potra and Shi (1995), "Algorithm 748:
# Enclosing Zeros of Continuous Functions", ACM Transactions on Mathematical
# Software 21(3), 327-344, Table I. The rest have the flat tails and steps of
# the functions gsDesign solves. Expressions are valid in both R and Python
# (with NumPy names); erf() and step() are defined by the scripts that read
# the file.
#
# Usage: Rscript 04-make-test-problems.R  (from the analysis directory)

rows <- list()
add <- function(family, expr, a, b) {
  rows[[length(rows) + 1L]] <<- data.frame(
    family = family, expr = expr, a = a, b = b
  )
}

add("aps01", "sin(x) - x/2", pi / 2, pi)
for (p in list(c(-40, -1), c(-100, -2), c(-200, -3))) {
  add("aps03", sprintf("%d*x*exp(%d*x)", p[1], p[2]), -9, 31)
}
for (a in c(0.2, 1)) for (n in c(4, 6, 8, 10, 12)) {
  add("aps04", sprintf("x**%d - %s", n, format(a)), 0, 5)
}
for (n in c(8, 10, 12, 14)) add("aps04", sprintf("x**%d - 1", n), -0.95, 4.05)
add("aps05", "sin(x) - 0.5", 0, 1.5)
for (n in c(1:5, 20, 40, 60, 80, 100)) {
  add("aps06", sprintf("2*x*exp(-%d) - 2*exp(-%d*x) + 1", n, n), 0, 1)
}
for (n in c(5, 10, 20)) {
  add("aps07", sprintf("(1 + (1 - %d)**2)*x - (1 - %d*x)**2", n, n), 0, 1)
}
for (n in c(2, 5, 10, 15, 20)) {
  add("aps08", sprintf("x**2 - (1 - x)**%d", n), 0, 1)
}
for (n in c(1, 2, 4, 5, 8, 15, 20)) {
  add("aps09", sprintf("(1 + (1 - %d)**4)*x - (1 - %d*x)**4", n, n), 0, 1)
}
for (n in c(1, 5, 10, 15, 20)) {
  add("aps10", sprintf("exp(-%d*x)*(x - 1) + x**%d", n, n), 0, 1)
}
for (n in c(2, 5, 15, 20)) {
  add("aps11", sprintf("(%d*x - 1)/((%d - 1)*x)", n, n), 0.01, 1)
}
for (n in c(2:6, seq(7, 33, by = 2))) {
  add("aps12", sprintf("x**(1/%d) - %d**(1/%d)", n, n, n), 1, 100)
}

# Smooth, well scaled
add("smooth", "x**3 - 2*x - 5", 2, 3)
add("smooth", "cos(x) - x", 0, 1)
add("smooth", "exp(x) - 2 - x", 0.5, 3)
add("smooth", "log(x)", 0.1, 10)
add("smooth", "arctan(x) - 1", -10, 100)
add("smooth", "1e-8*(x - 0.3)", -1, 2)
add("smooth", "1e8*(x - 0.3)", -1, 2)
# Multiple roots
add("multiple", "x**3", -1, 2)
add("multiple", "(x - 1)**5", 0, 3)
add("multiple", "(x - 0.4)**2*(x + 1)", -3, 0.39)
# Probabilities with flat tails on a wide interval, as in boundary searches
for (p in c("0.025", "0.5", "0.9", "1e-6")) {
  add("flat", sprintf("0.5*(1 + erf((x - 1.3)/sqrt(2))) - %s", p), -20, 20)
}
add("flat", "1/(1 + exp(-3*(x - 2))) - 0.9", -20, 20)
add("flat", "1/(1 + exp(-3*(x - 2))) - 1e-5", -20, 20)
add("flat", "exp(-x) - 1e-4", 0.01, 10000)
add("flat", "1 - exp(-0.03*x) - 0.75", 0.01, 10000)
# Sample size like: wide bracket, root near the lower end
add("scale", "0.9 - 0.5*(1 + erf((sqrt(x)*0.12 - 1.96)/sqrt(2)))", 1, 10000)
add("scale", "sqrt(x)*0.05 - 3.2", 800, 8000)
# Steps
add("step", "step(x - 0.37) - 0.5", 0, 1)
add("step", "floor(10*x) - 3.5", 0, 1)

problems <- do.call(rbind, rows)
problems <- cbind(id = seq_len(nrow(problems)), problems)
problems$a <- sprintf("%.17g", problems$a)
problems$b <- sprintf("%.17g", problems$b)
con <- file("data/test-problems.csv", "w")
writeLines(c(
  "# Test problems for bracketing root finders, written by 04-make-test-problems.R.",
  "# aps01 to aps15: Alefeld, Potra and Shi (1995), Table I. Others: functions",
  "# with flat tails, wide brackets, multiple roots and steps.",
  "# expr is valid in R and in Python with NumPy names; f(a) and f(b) differ in sign."
), con)
write.csv(problems, con, row.names = FALSE)
close(con)
cat(nrow(problems), "problems\n")
