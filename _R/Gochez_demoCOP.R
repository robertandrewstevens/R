
## COP
# same data set

# fit skew-t distribution to returns

eqReturnsFit <- assetsFit(eqReturns, method = "st")

assetNames <- colnames(eqReturns)

marketDist <- with(eqReturnsFit@fit, mvdistribution( "mst", xi = xi[1,], alpha = alpha, Omega = Omega, df = df  ) )
# form similar views


pMat <- newPMatrix(assetNames, 1)

pMat[,c("DELL", "IBM") ] <- 0.5

pMat[,c("C", "JPM", "BAC", "MS")] <- - 0.25

views <- COPViews(pMat, list(distribution("unif", min = -0.01, max = 0.1)), 0.3, assetNames)

pMat <- newPMatrix("DELL", 1)

pMat[1,"DELL"] <- 1

viewDist <-  list(distribution("sn", location = 0.04, scale = 0.008, shape = 0.01 ) )

views <- addCOPViews(pMat, viewDist, 0.6, views)

posterior <- COPPosterior(marketDist, views)

# density plot

densityPlots(posterior, assetsSel = "IBM", numSimulations = 1000)
# bi-density plot
BLCOP:::biDensityPlots(posterior, c("DELL", "MS"), numSimulations = 1000, nBins = 30)

spec <- portfolioSpec()

setType(spec) = "CVAR"
setSolver(spec) = "solveRsymphony"
setTargetReturn(spec) <- 0.01
x <- BLCOP:::optimalPortfolios.fPort(posterior, spec, inputData = eqReturns, numSimulations = nrow(eqReturns))
