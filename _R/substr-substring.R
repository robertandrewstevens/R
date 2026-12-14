# substr, substring
# http://rfunction.com/archives/1692

x <- "1234567890"
substr(x, 3, 3) # "3"
 
substr(x, 5, 7) # "567"
 
substr(x, 4, 4) <- "A"
x # "123A567890"
 
substr(x, 2, 4) <- "TTF"
x # "1TTF567890"
 
substr(x, 9, 12) <- "ABCD"
x # "1TTF5678AB"
 
substring(x, 5) # "5678AB"
 
substring(x, 5) <- "..."
x # "1TTF...8AB"
