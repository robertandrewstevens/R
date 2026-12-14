# ------------------------------------------------------------------------------------------
# List packages needed for any of your R programs below in a comma-separated and quoted list
# R packages are installed on a per-user basis on each Linux system you will run R programs
# upon, so it is best to keep a copy of this script in svn or Git and share it with your
# different team members, projects and applications.
# ------------------------------------------------------------------------------------------
libs <- c("quantreg")

# ------------------------------------------------------------------------------------------
# The code from here down should not need to be changed – be aware that the CRAN repository
# listed is the only one we have granted access through our unauthenticated HTTP proxy
# ------------------------------------------------------------------------------------------
proxy <- "http://proxyapp.dx.deere.com:80/" # John Deere's proxy server
cat("Using Proxy server:", proxy, "\n")
Sys.setenv("http_proxy" = proxy)
type <- getOption("pkgType")
CheckInstallPackage <- function(packages, repos = "http://cran.r-project.org") {
  installed <- as.data.frame(installed.packages())
  for(p in packages) {
    if(is.na(charmatch(p, installed[, 1]))) {
      cat("Installing package:", p, "\n")
      install.packages(p, repos = repos)
    } else {
      cat("Package already installed:", p, "\n")
      # -----------------------------------------------------------------------------------
      # If you want to upgrade your package list when already installed, uncomment this
      # -----------------------------------------------------------------------------------
      # update.packages(p, repos = repos)
    }
  }
}

CheckInstallPackage(packages = libs)