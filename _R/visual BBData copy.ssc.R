library(SDM)
library(MASS, first=T)

BBData <- cbind(Dim1, Dim2, Dim3, Dim4, Dim5, Dim6)
BBData.Status <- as.factor(Status)
brush(BBData)

BBData.pca <- princomp(log(BBData), cor=T)
BBData.pca
summary(BBData.pca)
plot(BBData.pca)
loadings(BBData.pca)
BBData.pc <- predict(BBData.pca)
eqscplot(BBData.pc[,1:2], type="n",
     xlab = "first principal component",
     ylab = "second principal component")
text(BBData.pc[,1:2], labels = Status, col=3+as.numeric(BBData.Status))

BBData.scal <- cmdscale(dist(BBData), k = 2, eig = T)
BBData.scal$points[, 2] <- -BBData.scal$points[, 2]
eqscplot(BBData.scal$points, type="n")
text(BBData.scal$points, labels = Status, col=3+as.numeric(BBData.Status), cex=0.8)
distp <- dist(BBData)
dist2 <- dist(BBData.scal$points)
sum((distp - dist2)^2)/sum(distp^2)

BBData.sam <- sammon(dist(BBData))
eqscplot(BBData.sam$points, type="n")
text(BBData.sam$points, labels=Status, col=3+as.numeric(BBData.Status), cex=0.8)

BBData.iso <- isoMDS(dist(BBData))
eqscplot(BBData.iso$points, type="n")
text(BBData.iso$points, labels=Status, col=3+as.numeric(BBData.Status), cex=0.8)

# quite slow - a minute?
BBData1.iso <- isoMDS(dist(as.matrix(BBData)),maxit = 150)
eqscplot(BBData1.iso$points, type="n", xlab="", ylab="")
# either
#for(i in seq(along=levels(BBDatal$type))) {
#  set <- BBData1$type[-40] == levels(BBDatal$type)[i]
#  points(BBDatal.iso$points[set,], pch=18, cex=0.6, col=2+i)}
#key(text=list(levels(BBData1$type), col=3:8))
# or
text(BBData1.iso$points, labels = Status, cex=0.6)

#state <- state.x77[,2:7]; row.names(state) <- state.abb
biplot(princomp(BBData, cor=T), pc.biplot=T, cex = 0.7, ex=0.8)

h <- hclust(dist(BBData), method="connected")
plclust(h)
cutree(h, 3)
plclust( clorder(h, cutree(h, 3) ))

h <- hclust(dist(BBData), method="average")
initial <- tapply(BBData, list(rep(cutree(h, 3),
   ncol(BBData)), col(BBData)), mean)
dimnames(initial) <- list(NULL, dimnames(BBData)[[2]])
km <- kmeans(BBData, initial)
BBData.pca <- princomp(BBData)
BBData.pca
BBData.px <- predict(BBData.pca)
dimnames(km$centers)[[2]] <- dimnames(BBData)[[2]]
BBData.centers <- predict(BBData.pca, km$centers)
eqscplot(BBData.px[, 1:2], type="n",
   xlab="first principal component",
   ylab="second principal component")
text(BBData.px[,1:2], labels = km$cluster)
points(BBData.centers[,1:2], pch=3, cex=3)
identify(BBData.px[, 1:2], cex=0.5)
#
eqscplot(BBData.px[, 1:2], type="n",
   xlab="first principal component",
   ylab="second principal component")
text(BBData.px[,1:2], labels=Status)
points(BBData.centers[,1:2], pch=3, cex=3)


BBData.pam <- pam(BBData.px, 3)
summary(BBData.pam)
eqscplot(BBData.px[, 1:2], type="n",
   xlab="first principal component",
   ylab="second principal component")
text(BBData.px[,1:2], labels = BBData.pam$clustering)
points(BBData.pam$medoid[,1:2], pch=3, cex=3)

fanny(BBData.px, 3)
pltree(agnes(BBData, method="single"))
pltree(diana(BBData))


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

BBData.tot <- apply(BBData[,1:6], 1, sum)
truehist(BBData.tot, h=5)
boxplot(split(BBData.tot, BBData$type))
bwplot(BBData$type ~ BBData.tot)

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

