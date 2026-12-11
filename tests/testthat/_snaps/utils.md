# load_booster names the model and the xgboost versions

    Code
      load_booster("test_error", stop("boom"), "test model", "0.0.1")
    Condition
      Error:
      ! Can't load the test model.
      i It was saved with xgboost "0.0.1" and you have "<installed>".
      x boom

---

    Code
      load_booster("test_error", stop("boom"), "test model")
    Condition
      Error:
      ! Can't load the test model.
      x boom

# cli_message interpolates in the caller and respects verbose

    Code
      f()
    Message
      * <time> | 2 seasons and more
      v <time> | done
      ! <time> | careful

---

    Code
      f()
    Message
      ! <time> | careful

