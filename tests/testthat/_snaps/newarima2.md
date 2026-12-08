# auto.arima() errors when xreg and y lengths differ

    Code
      auto.arima(y, xreg = matrix(1:3))
    Condition
      Error in `auto.arima()`:
      ! `xreg` must have the same number of rows as the length of `y`.

---

    Code
      auto.arima(ts(rnorm(50)), xreg = matrix(numeric(0), ncol = 1))
    Condition
      Error in `auto.arima()`:
      ! `xreg` must have the same number of rows as the length of `y`.

# auto.arima() errors when all data are missing

    Code
      auto.arima(ts(rep(NA_real_, 20)))
    Condition
      Error in `auto.arima()`:
      ! All data are missing.

