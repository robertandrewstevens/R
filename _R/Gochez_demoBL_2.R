
require(fPortfolio)
require(BLCOP)

eqReturns <- timeSeries(monthlyReturns, charvec = rownames(monthlyReturns))


# FIRST view, initialize new pick matrix

assetNames <- colnames(eqReturns)

pMat <- newPMatrix(assetNames, 1)

pMat[,c("DELL", "IBM") ] <- 0.5

pMat[,c("C", "JPM", "BAC", "MS")] <- - 0.25

views <- BLViews(pMat, 0.06, 10, assetNames)

# add two new views
# absolute view on MS
pMat <- newPMatrix(c("MS", "DELL"), 2)
pMat[1, "MS" ] <- 1
pMat[2, "DELL" ] <- 1

views <- addBLViews( pMat, c(-0.05, 0.05), c(5, 5), views )

# finished adding views, now update

# using full wrapper:

posterior <- BLPosterior(eqReturns, views, tau = 0.6, sp500Returns, US13wTB, kappa = 0, function(x) assetsMeanCov(x, method = "shrink")$Sigma )

print(posterior)


# using kappa

posterior.kap <- BLPosterior(eqReturns, views, tau = 0.5, sp500Returns, US13wTB, kappa = 1, function(x) assetsMeanCov(x, method = "shrink")$Sigma )

#  now without wrapping
meanCov <- assetsMeanCov(eqReturns, method = "mcd")
posterior.2 <- posteriorEst(views, meanCov$mu, tau = 0.2, sigma = meanCov$Sigma,kappa =  0)

# now show density plots

densityPlots(posterior, assetsSel = "IBM")

# portfolio optimization

spec <- portfolioSpec()

optPorts <- BLCOP:::optimalPortfolios.fPort(posterior, spec, optimizer = "tangencyPortfolio")

# alternative, using BLEstimator

setBL(spec) <- posterior.kap
setEstimator(spec) <- "BLEstimator"

BLFrontier <- portfolioFrontier(eqReturns, spec) 
weightsPlot(BLFrontier)

# tailoredFrontierPlot(BLFrontier,risk = "Sigma")

# delete views

truncViews <- deleteViews(views, 1)
# update confidences
confidences(truncViews) <- rep(2, 2)
posterior.2 <- posteriorEst(truncViews, meanCov$mu, tau = 0.4, sigma = meanCov$Sigma,kappa =  0)

# show densities

densityPlots(posterior.2, assetsSel = 1)

setBL(spec) <- "BLEstimator"
optPorts <- BLCOP:::optimalPortfolios.fPort(posterior.2, spec, optimizer = "tangencyPortfolio")

