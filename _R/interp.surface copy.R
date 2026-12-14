# https://www.image.ucar.edu/GSP/Software/Fields/Help/interp.surface.html

library(fields)

#
# evaluate an image at a finer grid
# 

data(lennon)
str(lennon)
class(lennon) # matrix
dim(lennon) # 256 256

# create the surface object
obj <- list(x = 1:20, y = 1:20, z = lennon[201:220, 201:220])
str(obj)
class(obj) # list (no dim)

# sample at 50 equally spaced points 
temp <- seq(1, 20, , 50)
str(temp) # vector
class(temp) # numeric

make.surface.grid(list(temp, temp)) -> loc
str(loc)
class(loc) # "matrix"
dim(loc) # 2500    2


interp.surface(obj, loc) -> look
str(look) # vector 2500
class(look) # numeric


# take a look
image.plot(as.surface(loc, look))
