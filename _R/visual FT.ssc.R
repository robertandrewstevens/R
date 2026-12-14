library(SDM)
library(MASS, first=T)

#ir <- rbind(iris[,,1], iris[,,2], iris[,,3])
#ir.species <- c(rep("s",50), rep("c",50), rep("v",50))
#ir.sp <- as.factor(ir.species)
brush(FT)

FT.pca <- princomp(log(FT), cor=T)
FT.pca
summary(FT.pca)
plot(FT.pca)
loadings(FT.pca)
FT.pc <- predict(FT.pca)
#eqscplot(FT.pc[,1:2], type="n",
#     xlab = "first principal component",
#     ylab = "second principal component")
eqscplot(FT.pc[,1:2], type="p",
     xlab = "first principal component",
     ylab = "second principal component")
#text(FT.pc[,1:2], labels = ir.species, col=3+as.numeric(ir.sp))

ir.scal <- cmdscale(dist(ir), k = 2, eig = T)
ir.scal$points[, 2] <- -ir.scal$points[, 2]
eqscplot(ir.scal$points, type="n")
text(ir.scal$points, labels = ir.species, col=3+as.numeric(ir.sp), cex=0.8)
distp <- dist(ir)
dist2 <- dist(ir.scal$points)
sum((distp - dist2)^2)/sum(distp^2)

ir.sam <- sammon(dist(ir[-143,]))
eqscplot(ir.sam$points, type="n")
text(ir.sam$points, labels=ir.species[-143], col=3+as.numeric(ir.sp), cex=0.8)

ir.iso <- isoMDS(dist(ir[-143,]))
eqscplot(ir.iso$points, type="n")
text(ir.iso$points, labels=ir.species[-143], col=3+as.numeric(ir.sp), cex=0.8)

# quite slow - a minute?
fgl.iso <- isoMDS(dist(as.matrix(fgl[-40, -10])))
eqscplot(fgl.iso$points, type="n", xlab="", ylab="")
# either
for(i in seq(along=levels(fgl$type))) {
  set <- fgl$type[-40] == levels(fgl$type)[i]
  points(fgl.iso$points[set,], pch=18, cex=0.6, col=2+i)}
key(text=list(levels(fgl$type), col=3:8))
# or
text(fgl.iso$points, labels = c("F", "N", "V", "C", "T", "H")
     [fgl$type[-40]], cex=0.6)

state <- state.x77[,2:7]; row.names(state) <- state.abb
biplot(princomp(state, cor=T), pc.biplot=T, cex = 0.7, ex=0.8)

h <- hclust(dist(swiss.x), method="connected")
plclust(h)
cutree(h, 3)
plclust( clorder(h, cutree(h, 3) ))

h <- hclust(dist(swiss.x), method="average")
initial <- tapply(swiss.x, list(rep(cutree(h, 3),
   ncol(swiss.x)), col(swiss.x)), mean)
dimnames(initial) <- list(NULL, dimnames(swiss.x)[[2]])
km <- kmeans(swiss.x, initial)
swiss.pca <- princomp(swiss.x)
swiss.pca
swiss.px <- predict(swiss.pca)
dimnames(km$centers)[[2]] <- dimnames(swiss.x)[[2]]
swiss.centers <- predict(swiss.pca, km$centers)
eqscplot(swiss.px[, 1:2], type="n",
   xlab="first principal component",
   ylab="second principal component")
text(swiss.px[,1:2], labels = km$cluster)
points(swiss.centers[,1:2], pch=3, cex=3)
identify(swiss.px[, 1:2], cex=0.5)

swiss.pam <- pam(swiss.px, 3)
summary(swiss.pam)
eqscplot(swiss.px[, 1:2], type="n",
   xlab="first principal component",
   ylab="second principal component")
text(swiss.px[,1:2], labels = swiss.pam$clustering)
points(swiss.pam$medoid[,1:2], pch=3, cex=3)

fanny(swiss.px, 3)
pltree(agnes(swiss.x, method="single"))
pltree(diana(swiss.x))


# exploratory projection pursuit

lcrabs <- log(crabs[, 4:8])
xgobi(lcrabs, colors=c("SkyBlue", "SlateBlue", "Orange",
              "Red")[rep(1:4, rep(50, 4))])

fgl.col <- c("SkyBlue", "SlateBlue", "Orange", "Orchid",
             "Green", "HotPink")[fgl$type]

xgobi(fgl[, -10], colors=fgl.col)

xgobi(fgl[1:185, -10], colors=fgl.col[1:185])

## look at MDS dynamically
dist2full <- function(dis)
{
        n <- attr(dis, "Size")
        full <- matrix(0, n, n)
        full[lower.tri(full)] <- dis
        full + t(full)
}
fd <- dist2full(dist(as.matrix(fgl[-40, -10])))
xgvis(fd,  colors=fgl.col[-40])


### viruses

virus.tot <- apply(virus[,1:18], 1, sum)
truehist(virus.tot, h=5)
boxplot(split(virus.tot, virus$type))
bwplot(virus$type ~ virus.tot)

# extract Tobamoviruses
virus3 <- virus[c(10:28,30:48),1:18]
v3 <- sapply(virus3, function(x) (x-mean(x))/sqrt(var(x)))


par(mfrow=c(2,2))
v3.prc <- princomp(virus3, cor=F)$scores[,1:2]
eqscplot(v3.prc, xlab="", ylab="", type="n")
text(v3.prc, labels = row.names(virus3), cex=0.5)

v3.sam <- sammon(dist(as.matrix(virus3)))
eqscplot(v3.sam$points, xlab="", ylab="", type="n")
text(v3.sam$points, labels = row.names(virus3), cex=0.5)

v3.sam <- sammon(dist(v3))
eqscplot(v3.sam$points, xlab="", ylab="", type="n")
text(v3.sam$points, labels = row.names(virus3), cex=0.5)
par(mfrow=c(1,1))

v3.mds <- isoMDS(dist(v3))
eqscplot(v3.mds$points, xlab="", ylab="", type="n")
text(v3.mds$points, labels = row.names(virus3), cex=0.5)

## This next crashes ny copy of 6.0 for Windows
par(pty="s", mfrow=c(1,2))
plot(dist(v3), dist(v3.sam$points), xlab="observed distances",
     ylab="fitted distances")
v3.sh <- Shepard(dist(v3), v3.mds$points)
plot(v3.sh, xlab="observed distances", ylab="fitted distances",
  type="n")
points(v3.sh, cex=0.3)
lines(v3.sh$x, v3.sh$yf, type="S")
par(pty="m", mfrow=c(1,1))

## visualize MDS
d3 <- dist2full(dist(v3))
xgvis(d3)
vv <- sapply(virus[, -19], function(x) (x-mean(x))/sqrt(var(x)))
dv <- dist2full(dist(as.matrix(virus[,-19])))
vv.col <- c("DeepSkyBlue1", "OrangeRed1", "DeepPink", "Yellow")[virus[, 19]]
xgvis(dv, colors=vv.col)


par(mfrow=c(1,3))
h <- hclust(dist(v3), method="connected")
plclust(clorder(h, cutree(h, 6)), label=as.character(c(10:28,30:48)),
        main="single-link")
h <- hclust(dist(v3), method="compact")
plclust(clorder(h, cutree(h, 5)), label=as.character(c(10:28,30:48)),
        main="complete-link")
h <- hclust(dist(v3), method="average")
plclust(clorder(h, cutree(h, 6)), label=as.character(c(10:28,30:48)),
        main="group average")

par(mfrow=c(1,1))
initial <- tapply(v3, list(rep(cutree(h, 6), ncol(v3)), col(v3)), mean)
v3.km <- kmeans(v3, initial)
eqscplot(v3.sam$points, xlab="", ylab="", type="n")
text(v3.sam$points, labels = as.character(v3.km$cluster), cex=1)

xgobi(v3)

# League tables

ft2 <- ft1; names(ft2) <- abbreviate(names(ft1))
T2 <- sapply(Times[,1:8], function(x) x/IQR(x))
dimnames(T2)[[1]] <- row.names(Times)
FT <- sapply(ft2[,1:16], function(x) x/IQR(x))
dimnames(FT)[[1]] <- row.names(ft2)

xgobi(Times, color=c("Yellow", "SkyBlue", "Orange")[Times$type])

xgobi(FT, color=c(rep("Yellow", 5), rep("SkyBlue",51), rep("Orange", 41)))

biplot(princomp(Times[,1:8]),cex=0.7); title(main="Times: Raw")
biplot(princomp(T2), expand=0.8, cex=0.7); title(main="Times: IQR scaled")
biplot(princomp(FT), expand=0.8, cex=0.7); title(main="FT: IQR scaled")

Times.sam <- sammon(dist(T2))
Times.iso <- isoMDS(dist(T2))
FT.sam <- sammon(dist(FT))
FT.iso <- isoMDS(dist(FT))

eqscplot(Times.sam$points, type="n", xlab="", main="Sammon: Times, IQR")
text(Times.sam$points, labels = row.names(Times), cex=0.7)

eqscplot(Times.iso$points, type="n", xlab="", main="MDS: Times, IQR")
text(Times.iso$points, labels = row.names(Times), cex=0.7)

eqscplot(FT.sam$points, type="n", xlab="", main="Sammon: FT, IQR")
text(FT.sam$points, labels = row.names(ft1), cex=0.7)

eqscplot(FT.iso$points, type="n", xlab="", main="MDS: FT, IQR")
text(FT.iso$points, labels = row.names(ft1), cex=0.7)

