.libPaths(c("c:/Users/fhigton/Downloads/DSEM/dsem-testlib", .libPaths()))

library(dsem)

dat <- read.csv("c:/Users/fhigton/Downloads/DSEM/dsem/inst/extdata/dsem_sample_long.csv")

res <- dsem(
    data = dat,
    id = "id",
    time = "time",
    vars = c("phq2", "socialMedia"),
    nLags = 1,
    estimator = "ml",
    showPosterior = FALSE,
    showMermaid = TRUE,
    showSeriesPlot = FALSE
)

cat("FIT\n")
print(as.data.frame(res$fitMeasures))

cat("\nAR\n")
print(as.data.frame(res$effects$autoregressive))

cat("\nCL\n")
print(as.data.frame(res$effects$crossLagged))

cat("\nRI\n")
print(as.data.frame(res$effects$randomIntercepts))

cat("\nMERMAID_LINES\n")
print(res$mermaidCode)

cat("\nSYNTAX_CHARS\n")
print(res$modelSyntax)

cat("\nNOTES\n")
print(res$notes)
