# Loading the library
install.packages("bibliometrix")
install.packages("shinydashboardPlus")

library(bibliometrix)


# Launching the app
biblioshiny()


renv::install("bibliometrix", dependencies = "all")