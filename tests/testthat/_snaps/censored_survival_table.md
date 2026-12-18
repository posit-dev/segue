# censored_survival_table() validates arguments

    Code
      censored_survival_table(time, event = status, data = as.list(dat))
    Condition
      Error in `censored_survival_table()`:
      ! `data` must be a data frame, not a list.

---

    Code
      censored_survival_table(time, event = status, data = dat, method = "km")
    Condition
      Error in `censored_survival_table()`:
      ! `method` must be one of "survival" or "survival_sas", not "km".

---

    Code
      censored_survival_table(c(start, time, x), event = status, data = dat)
    Condition
      Error in `censored_survival_table()`:
      ! `time` must select between 1 and 2 columns of `data`, not 3.

---

    Code
      censored_survival_table(time, event = c(status, x), data = dat)
    Condition
      Error in `censored_survival_table()`:
      ! `event` must select exactly 1 column of `data`, not 2.

---

    Code
      censored_survival_table(c(time, arm), event = status, data = dat)
    Condition
      Error in `censored_survival_table()`:
      ! The `time` column arm must be numeric, not a <factor> object.

---

    Code
      censored_survival_table(time, event = arm, data = dat)
    Condition
      Error in `censored_survival_table()`:
      ! The `event` column arm must be numeric, not a <factor> object.

---

    Code
      censored_survival_table(time, event = x, data = dat)
    Condition
      Error in `censored_survival_table()`:
      ! The `event` column x must contain whole numbers.

---

    Code
      censored_survival_table(time, event = status, group = x, data = dat)
    Condition
      Error in `censored_survival_table()`:
      ! The `group` column x must be a factor, not a double vector.

---

    Code
      censored_survival_table(time, event = status, group = arm, data = transform(dat,
        arm = as.character(arm)))
    Condition
      Error in `censored_survival_table()`:
      ! The `group` column arm must be a factor, not a character vector.

---

    Code
      censored_survival_table(time, event = status, data = transform(dat, time = -
        time))
    Condition
      Error in `censored_survival_table()`:
      ! The `time` column time can't contain negative values.

---

    Code
      censored_survival_table(time, event = status, data = dat, na_rm = "no")
    Condition
      Error in `censored_survival_table()`:
      ! `na_rm` must be `TRUE` or `FALSE`, not the string "no".

# strata_to_columns() errors with bad strata

    Code
      strata_to_columns(tidy_res, ptype, c("lbl", "site"))
    Condition
      Error:
      ! Stratum "site=s2" does not have the form "lbl=, site=".

---

    Code
      strata_to_columns(tidy_res, ptype, "site")
    Condition
      Error:
      ! Value "s3" is not a level of the site column.

---

    Code
      strata_to_columns(tidy_res, ptype, "time")
    Condition
      Error:
      ! The time column must be a factor or character vector, not <numeric>.

# censored_survival_sas_code() writes Proc Lifetest code

    Code
      sas_code <- censored_survival_sas_code(list(), right)
      rlang::exec("sas_proc", !!!sas_code)
    Output
      proc lifetest data=&dsn conftype=log;
        time &time*&censor(0);
      run;
    Code
      sas_code <- censored_survival_sas_code(list(conf.type = "log-log", timefix = FALSE),
      right_grp)
      rlang::exec("sas_proc", !!!sas_code)
    Output
      proc lifetest data=&dsn;
        time &time*&censor(0);
        strata &group;
      run;
    Code
      sas_code <- censored_survival_sas_code(list(conf.type = "plain", conf.int = 0.9),
      right_grp)
      rlang::exec("sas_proc", !!!sas_code)
    Output
      proc lifetest data=&dsn conftype=linear alpha=0.1;
        time &time*&censor(0);
        strata &group;
      run;
    Code
      sas_code <- censored_survival_sas_code(list(conf.type = "none"), right)
      rlang::exec("sas_proc", !!!sas_code)
    Output
      proc lifetest data=&dsn;
        time &time*&censor(0);
      run;

# censored_survival_sas_code() writes Proc Iclifetest code

    Code
      sas_code <- censored_survival_sas_code(list(), interval)
      rlang::exec("sas_proc", !!!sas_code)
    Output
      proc iclifetest data=&dsn;
        time (&lower, &upper);
        strata &group;
      run;
    Code
      sas_code <- censored_survival_sas_code(list(conf.type = "log-log", timefix = FALSE),
      interval[c("time", "event", "type")])
      rlang::exec("sas_proc", !!!sas_code)
    Output
      proc iclifetest data=&dsn;
        time (&lower, &upper);
      run;
    Code
      sas_code <- censored_survival_sas_code(list(), left)
      rlang::exec("sas_proc", !!!sas_code)
    Output
      proc iclifetest data=&dsn;
        time (&lower, &upper);
      run;

# censored_survival_table() prints to stdout only

    Code
      print(res)
    Output
      Kaplan-Meier Curves
      
      i There was 1 missing case that was removed prior to analysis.
      Data:
      i 7 samples
      i 2 censored samples
      
      -- Results ---------------------------------------------------------------------
      
      Call: survfit(formula = survival::Surv(time = time, event = status) ~ 
          arm, data = data)
      
                   n events median 0.95LCL 0.95UCL
      arm=a        3      1     NA       2      NA
      arm=long arm 4      4    6.5       4      NA

# check_survfit_dots() errors with bad options

    Code
      check_survfit_dots(list(0.9), "survival")
    Condition
      Error:
      ! All arguments in `...` must be named.

---

    Code
      check_survfit_dots(list(conf.int = 0.9, conf.int = 0.8), "survival")
    Condition
      Error:
      ! Argument `conf.int` is given more than once in `...`.

---

    Code
      check_survfit_dots(list(weights = 1, subset = 2), "survival")
    Condition
      Error:
      ! Arguments `weights` and `subset` cannot be passed to `survival::survfit()`.
      i `censored_survival_table()` sets the formula and data and removes rows with missing values.

---

    Code
      check_survfit_dots(list(foo = 1), "survival")
    Condition
      Error:
      ! Argument `foo` is not an argument of `survival::survfit()`.
      i Allowed arguments are `stype`, `ctype`, `robust`, `timefix`, `model`, `error`, `entry`, `time0`, `se.fit`, `conf.int`, `conf.type`, `conf.lower`, `start.time`, and `influence`.

---

    Code
      check_survfit_dots(list(conf.type = "loglog"), "survival")
    Condition
      Error:
      ! `conf.type` must be one of "log", "log-log", "plain", "logit", "arcsin", or "none", not "loglog".
      i Did you mean "log-log"?

---

    Code
      check_survfit_dots(list(conf.int = "a"), "survival")
    Condition
      Error:
      ! `conf.int` must be a number, not the string "a".

---

    Code
      check_survfit_dots(list(conf.int = 1), "survival")
    Condition
      Error:
      ! `conf.int` must be greater than 0 and less than 1, not 1.

# check_survfit_dots() errors with options that contradict SAS

    Code
      check_survfit_dots(list(conf.type = "log"), "survival_sas")
    Condition
      Error:
      ! `method = "survival_sas"` requires `conf.type = "log-log"`, not `"log"`.
      i Use `method = "survival"` to set `conf.type`.

---

    Code
      check_survfit_dots(list(timefix = TRUE), "survival_sas")
    Condition
      Error:
      ! `method = "survival_sas"` requires `timefix = FALSE`, not `TRUE`.
      i Use `method = "survival"` to set `timefix`.

---

    Code
      check_survfit_dots(list(stype = 2), "survival_sas")
    Condition
      Error:
      ! `method = "survival_sas"` requires `stype = 1`, not `2`.
      i Use `method = "survival"` to set `stype`.

---

    Code
      check_survfit_dots(list(conf.lower = "modified"), "survival_sas")
    Condition
      Error:
      ! `method = "survival_sas"` requires `conf.lower = "usual"`, not `"modified"`.
      i Use `method = "survival"` to set `conf.lower`.

---

    Code
      check_survfit_dots(list(start.time = 1), "survival_sas")
    Condition
      Error:
      ! `method = "survival_sas"` cannot use `start.time`.
      i Use `method = "survival"` to set `start.time`.

# censored_survival_table() checks `...`

    Code
      censored_survival_table(time, event = status, data = dat, weights = time)
    Condition
      Error in `censored_survival_table()`:
      ! Argument `weights` cannot be passed to `survival::survfit()`.
      i `censored_survival_table()` sets the formula and data and removes rows with missing values.

---

    Code
      censored_survival_table(time, event = status, data = dat, conf.type = "plain",
        method = "survival_sas")
    Condition
      Error in `censored_survival_table()`:
      ! `method = "survival_sas"` requires `conf.type = "log-log"`, not `"plain"`.
      i Use `method = "survival"` to set `conf.type`.

# censored_survival_table() works with interval-censored data

    Code
      print(res)
    Output
      Turnbull Curves
      
      No missing values
      Data:
      i 6 samples
      i 5 censored samples
      
      -- Results ---------------------------------------------------------------------
      
      Call: survfit(formula = survival::Surv(time = lower, event = status, 
          time2 = upper, type = "interval") ~ arm + site, data = data)
      
                     records n events median 0.95LCL 0.95UCL
      arm=a, site=s1       2 2      1    2.0       1      NA
      arm=a, site=s2       1 2      2    4.0      NA      NA
      arm=b, site=s1       2 2      1    5.5      NA      NA
      arm=b, site=s2       1 1      1    4.5      NA      NA

# censored_survival_table() validates `type`

    Code
      censored_survival_table(lower, event = status, data = dat, type = "cure")
    Condition
      Error in `censored_survival_table()`:
      ! `type` must be one of "right", "left", or "interval", not "cure".

---

    Code
      censored_survival_table(c(lower, upper), event = status, data = dat, type = "left")
    Condition
      Error in `censored_survival_table()`:
      ! `type = "left"` requires 1 `time` column, not 2.

---

    Code
      censored_survival_table(lower, event = status, data = dat, type = "interval")
    Condition
      Error in `censored_survival_table()`:
      ! `type = "interval"` requires 2 `time` columns, not 1.

# censored_survival_table() errors on missing values with `na_rm = FALSE`

    Code
      censored_survival_table(time, event = status, group = arm, data = dat, na_rm = FALSE)
    Condition
      Error in `censored_survival_table()`:
      ! The analysis variables can't contain missing values with `na_rm = FALSE`.
      x `time` has 2 missing values.
      x `arm` has 1 missing value.
      i Use `na_rm = TRUE` to remove the rows with missing values.

---

    Code
      censored_survival_table(c(lower, upper), event = status, data = int_dat, na_rm = FALSE)
    Condition
      Error in `censored_survival_table()`:
      ! The analysis variables can't contain missing values with `na_rm = FALSE`.
      x `upper` has 1 missing value.
      i Use `na_rm = TRUE` to remove the rows with missing values.

