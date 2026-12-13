# Run all tests without the progress messages of nflfastR. The option is reset
# when the tests are done.
withr::local_options(
  nflfastR.verbose = FALSE,
  .local_envir = teardown_env()
)

# Limit data.table and xgboost to two threads. CRAN flags tests whose CPU time
# is more than 2.5 times their elapsed time, and both use more cores by
# default. xgboost's global setting can't be reset to all cores, so it stays at
# 2 for this R process.
old_dt_threads <- data.table::setDTthreads(2)
withr::defer(data.table::setDTthreads(old_dt_threads), teardown_env())
xgboost::xgb.set.config(nthread = 2)
