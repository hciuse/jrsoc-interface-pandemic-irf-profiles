# Custom function for bootstrapping with garbage collection and progress tracking
bootstrap_with_gc <- function(model,
                              nboot = 5000,
                              cores = 8,
                              ...) {
  message("Running garbage collection before bootstrapping...")
  gc(verbose = FALSE, full = TRUE)
  message("Starting bootstrap with ",
          nboot,
          " iterations on ",
          cores,
          " cores")
  bootstrap_model(model,
                  nboot = nboot,
                  cores = cores,
                  progress = TRUE,
                  ...)
}