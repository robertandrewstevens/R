# "plots-3d.pdf"
# 3 D Plotting
# Paul E. Johnson
# Department of Political Science
# Center for Research Methods and Data Analysis, University of Kansas
# 2013

# Outline
# 1 Overview
# 2 persp
# 3 scatter3d
# 4 Scatterplot3d
# 5 rockchalk
#   - mcGraph
#   - plotPlane

# Kinds of 3d Plot
# - Static "draw on the screen, like R plot"
#   + persp: in the R base graphics
#   + cloud in lattice package
#   + scatterplot3d
# - scatter3d: by John Fox for the car package, uses OpenGL (computer 3d programming library)
#   + interactive and easy to get started
#   + can be accessed from Fox's Rcmdr package interface
#   + final output not as likely to be "publishable"

# Here's what we usually want the 3d Plot For
# - Show the \cloud" of points scattered in space
# - Show the \predicted plane" of a tted regression model
# - persp can do these things, although it is somewhat tough to grasp at first
# - Why keep trying: persp is in the base of R, so if something is wrong with it, it is likely somebody will know how to x it.
# - If you show up in r-help asking about 3D plotting, many folks there will suggest you learn persp, since most other routines draw upon its concepts.

# persp is the Place to Start

# - The key thing to understand: if your variables are x1, x2 (the inputs), and z (the output), persp does not\want" your variables like this

#persp(x1, x2 , z)

# - persp requires "plotting sequences" for x1 and for x2. These are not observed values, but rather sequences from the minimum score to the maximum.

# - For "real data," x1, for example, get the range, then make a sequence:

#x1r <- range(x1)
#x1seq <- seq(x1r[1], x1r[2], length.out = 30)
### or use the rockchalk short-cut
#x1seq <- plotSeq(x1, length.out = 30)

# For z, persp wants a matrix

# - z has a value for each combination of x1seq and x2seq
# - Various ways to create, but the "outer" function is often convenient.

z <- outer(x1seq, x2seq, FUN)

# - FUN is a function that returns a value for each combination of values in the 2 sequences

#              x2seq
#           x21 x22 x23
#       x11 z11 z12 z13
# x1seq x12 z21 z22 z23
#       x13 z31 z32 z33

# z11 = f(x11, x21), and so forth

# Why Does R Call it "outer?"
# Remember, an "inner product" in linear algebra
# An "outer product" is

# Create Some Data for a Regression

x1 <- rnorm (100)
x2 <- ???4 + rpois(100, lambda = 4)
y <- 0.1*x1 + 0.2*x2 + rnorm(100)
dat <-  data.frame(x1, x2, y)
rm(x1, x2, y)
m1 <- lm(y ~ x1 + x2, data = dat)
summary(m1)

# Create the predictor sequences

x1r <- range(dat$x1)
x1seq <- seq(x1r[1], x1r[2], length = 30)
x2r <- range (dat$x2)
x2seq <- seq(x2r[1], x2r[2], length = 30)

# Create the z matrix

z <- outer(x1seq , x2seq, function(a, b) 
  predict(m1, newdata = data.frame(x1 = a, x2 = b)))

# Persp with No Special Settings

persp( x = x1seq, y = x2seq, z = z)

# Many Opportunities for Beautification

# - xlim,ylim,zlim play same role as in ordinary R plots
# - xlab, ylab, zlab same
# - theta and phi control the viewing angle.
#   + theta moves the viewing angle left and right
#   + phi moves it up and down.
# - Example, this "raises" one's viewing angle (a negative value would lower it)

persp(x = x1seq, y = x2seq, z = z, phi = 40)

# - Example, this "rotates" one's viewing angle to the left

persp(x = x1seq, y = x2seq, z = z , theta = ???20)

persp(x = x1seq, y = x2seq, z = z, 
      zlim = c (???3, 3), theta = 40)

persp(x = x1seq, y = x2seq , z = z, 
      zlim = c (???3, 3), theta = 40, phi = ???20)

# Everything Else We Draw Has to be "Perspective Adjusted"
# - This "looks" 3-dimensional, but it is really a flat two dimensional screen
# - Thus, a point to be inserted at (x1 = 0.3, x2 = ???2, z = 2)
#   + has to be translated into a position in the 2-dimensional screen
# - To do that, we use
#   + A "Viewing Transformation Matrix" that persp creates
#   + trans3d, a function that converts a 3 dimensional coordinate into a 2 dimensional coordinate

# Add Points on a perspective plot

# - persp generates "res" as a plot by-product
# - res is the perspective transformation matrix (used by trans3d)
# - mypoints is a 2 dimensional value in the "surface of the computer screen" displaying the 3d plot.

res <- persp(x = x1seq, y = x2seq, z = z, zlim = c(???3, 3), theta = 40 , phi = ???15)
mypoints <- trans3d(dat$x1, dat$x2, dat$y, pmat = res)
points(mypoints, pch = 1, col = "red")

# Points overlaid on persp plot via trans3d

# Remember the Fitted Regression model?

#x1 <- rnorm(100)
#x2 <- ???4 + rpois(100, lambda = 4)
#y <- 0.1*x1 + 0.2*x2 + rnorm(100)
#dat <- data.frame(x1, x2, y)
#rm(x1, x2, y)
#m1 <- lm(y ~ x1 + x2 , data = dat)
#summary(m1)

# Now draw dotted lines from Predicted to Observed Values

# - This took 8-10 tries
# - Calculate predicted (vpred) and observed values (vobs)
# - Use segments to draw

r e s   p e r s p ( x = x1seq , y = x2seq , z = z , z l im = c
                    (???3, 3 ) , t h e t a = 40 , p h i = ???15)
mypoint s   t r a n s 3 d ( dat $x1 , dat $x2 , dat $y , pmat =
                              r e s )
p o i n t s ( mypoint s , pch = 1 , c o l = "r ed ")
vpr ed   t r a n s 3 d ( dat $x1 , dat $x2 , f i t t e d (m1) ,
                         pmat = r e s )
vobs   t r a n s 3 d ( dat $x1 , dat $x2 , dat $y , pmat =
                         r e s )
segment s ( vpr ed $x , vpr ed $y , vobs $x , vobs $y , c o l = "
r ed " , l t y = 2)


Overview persp scatter3d Scatterplot3d rockchalk
Conclusion
If you can "sketch" what you want with a pencil, you can probably
get R to draw you a good example.
Search (AGGRESSIVELY) for working example code from problems
like yours. Accumulate them whenever you find them.
If you want a quick view of a regression model{either linear or not
linear{I'd suggest plotPlane
Descriptive K.U.