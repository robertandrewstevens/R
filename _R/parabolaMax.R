


fun1 <- function(x) {-x^2 + 6*x + 30}
x <- 0:10
plot(x, fun1(x), type = "b")
abline(h = 0)
abline(v = 3)
abline(v = 5, lty = 2)
abline(v = 1, col = "red")
abline(v = 9, col = "red")

x_l <- 1 # x lower
x_u <- 9 # x upper

y_l <- fun1(x_l)
y_u <- fun1(x_u)

findMax <- function(x1, y1, x2, y2, fun) {
 cat("x1 =", x1, "y1 =", y1, "x2 =", x2, "y2 =", y2, "\n")
 xm <- round((x1 + x2)/2, 0)
 if(x1 == xm) return(c(x1, y1))
 if(x2 == xm) return(c(x2, y2))
 ym <- fun(xm)
 d1 <- ym - y1
 d2 <- ym - y2
 
 cat("xm =", xm, "ym =", ym, "d1 =", d1, "d2 =", d2, "\n")
 
 if(d1 < d2) {
   cat("Go left\n")
   findMax(x1, y1, xm, ym, fun)
 } else if(d1 > d2) {
   cat("Go right\n")
   findMax(xm, ym, x2, y2, fun)
 } else {
   return(c(xm, ym))
 }
}

findMax(1, 35, 9, 3, fun1)
findMax(1, fun1(1), 9, fun1(9), fun1)

fun(3)


fun2 <- function(x) {-2*x^2 + 10*x + 40}
x <- 0:8
plot(x, fun2(x), type = "b")
abline(v = 1)
abline(v = 3)
abline(v = 8)

fun1(1)
fun1(2)
fun1(3)
fun1(8)

fun1(0)
fun1(1)
fun1(10)
findMax(1, 48, 8, -8, fun2)
findMax(1, fun2(1), 8, fun2(8), fun2)
fun1(2)
round((1 + 10)/2, 0)

fun3 <- function(x) {-x^2 + 10*x + 40}
x <- 0:15
plot(x, fun3(x), type = "b")
findMax(1, fun3(1), 15, fun3(15), fun3)
fun3(5)


fun4 <- function(x) {-x^2 + 5*x + 25}
x <- 0:15
plot(x, fun4(x), type = "b")
findMax(1, fun4(1), 15, fun4(15), fun4)
fun4(1)
fun4(2)
fun4(3)
fun4(4)


fun5 <- function(x) {-5*x^2 + 25*x + 100}
x <- 0:15
plot(x, fun5(x), type = "b")
findMax(1, fun5(1), 15, fun5(15), fun5)
fun5(8)

fun5(1)
fun5(2)
fun5(3)
fun5(4)


fun6 <- function(x) {-0.5*x^2 + 25*x + 100}
x <- 0:45
plot(x, fun6(x), type = "b")
findMax(1, fun6(1), 45, fun6(45), fun6)
fun6(24)
fun6(25)
fun6(26)
