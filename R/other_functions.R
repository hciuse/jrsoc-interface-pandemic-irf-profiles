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
  boot <- bootstrap_model(model,
                          nboot = nboot,
                          cores = cores,
                          progress = TRUE,
                          ...)

  # No silent failures: seminr discards every resample that raises a warning
  # or an error, and returns NULL (without an error) when nothing is left.
  # Never store an empty or incomplete bootstrap as if it were a result.
  if (is.null(boot)) {
    stop("bootstrap_with_gc: the bootstrap returned no result (NULL); ",
         "all ", nboot, " resamples failed. seminr discards a resample when ",
         "it raises any warning or error (see the messages above).",
         call. = FALSE)
  }
  if (is.null(boot$boots) || boot$boots < nboot) {
    stop("bootstrap_with_gc: only ",
         if (is.null(boot$boots)) 0 else boot$boots, " of ", nboot,
         " bootstrap resamples succeeded; seminr discards a resample when ",
         "it raises any warning or error (see the messages above). ",
         "The incomplete bootstrap is not stored.",
         call. = FALSE)
  }
  boot
}
