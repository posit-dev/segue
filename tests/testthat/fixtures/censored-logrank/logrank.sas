/*
  Log-rank and weighted log-rank tests with PROC LIFETEST, to compare with
  segue::censored_logrank_test().

  1. Run make-data.R (from the package root) to write adtte.csv and
     adtte3.csv, if they don't exist yet.
  2. Set `dir` below to the directory containing this file.
  3. Run this program. For each case, it writes the ODS tables listed below
     as SAS data sets to the sas-output/ subdirectory, named
     <table>_<case>.sas7bdat, e.g. tests_unstrat.sas7bdat. It also writes
     session.sas7bdat with the program version and the SAS version.
  4. Save the log: ODS TRACE lists the name of every table PROC LIFETEST
     produces, which shows any table that is named differently in this SAS
     version and therefore wasn't written.
  5. Run make-sas-observed.R (from the package root) to build the fixtures.

  Cases:

  - unstrat:     adtte, TRT01P
  - strat:       adtte, TRT01P, strata STRAT1 STRAT2
  - arm3_low:    adtte3, Control vs. Low dose, strata STRAT1
  - arm3_high:   adtte3, Control vs. High dose, strata STRAT1
  - arm3_global: adtte3, all three arms, strata STRAT1

  arm3_low and arm3_high use only the rows of the two arms, as
  method = "pairwise" does. arm3_global tests all arms at once, as
  method = "global" does.

  Each case runs these tests:

  - LOGRANK:       survdiff(rho = 0), weights = "log_rank"
  - FLEMING(1,0):  survdiff(rho = 1), weights = "peto_peto"
  - PETO:          SAS's Peto-Peto test, which segue's "peto_peto" is not
  - WILCOXON:      Gehan, for the planned weights = "gehan"

  ODS tables, from the SAS/STAT 14.1 User's Guide, PROC LIFETEST, "ODS Table
  Names", and "Comparison of Two or More Groups of Survival Data":

  - HomTests: results of the k-sample tests (chi-square, DF, p-value).
  - HomStats: the rank statistics, i.e. the (weighted) observed minus
    expected number of events of each group, summed over the strata.
  - LogrankHomCov, FlemingHomCov, PetoHomCov, WilcoxonHomCov: the covariance
    matrices of the rank statistics of each test.

  The layout of these tables isn't documented, so each one is stored as
  PROC LIFETEST writes it, and make-sas-observed.R reshapes them. SAS data
  sets keep the 8-byte doubles exactly, and R reads them with
  haven::read_sas().

  The DLCREATEDIR system option only lets the LIBNAME statement create
  sas-output/, and ODS TRACE only writes the table names to the log. No
  system options that affect the results are set.
*/

%let dir = /path/to/segue/tests/testthat/fixtures/censored-logrank;
%let program_version = 2026-12-14.2;

options dlcreatedir;
ods trace on;
libname out "&dir/sas-output";

data adtte;
  infile "&dir/adtte.csv" dsd firstobs=2 truncover;
  length USUBJID $8 TRT01P $12 STRAT1 $13 STRAT2 $6;
  input USUBJID $ TRT01P $ STRAT1 $ STRAT2 $ AVAL CNSR;
run;

data adtte3;
  infile "&dir/adtte3.csv" dsd firstobs=2 truncover;
  length TRT01P $9 STRAT1 $13;
  input TRT01P $ STRAT1 $ AVAL CNSR;
run;

/* `strata` is the STRATA statement up to and including its slash. */
%macro run_lifetest(case, data, strata, where);
  ods output
    HomTests=out.tests_&case
    HomStats=out.stats_&case
    LogrankHomCov=out.logrankcov_&case
    FlemingHomCov=out.flemingcov_&case
    PetoHomCov=out.petocov_&case
    WilcoxonHomCov=out.wilcoxoncov_&case;
  proc lifetest data=&data notable plots=none;
    time AVAL*CNSR(1, 2);
    strata &strata test=(logrank fleming(1,0) peto wilcoxon);
    %if %length(&where) > 0 %then %do;
      where &where;
    %end;
  run;
%mend run_lifetest;

%run_lifetest(unstrat, adtte, %str(TRT01P /), );
%run_lifetest(strat, adtte, %str(STRAT1 STRAT2 / group=TRT01P), );
%run_lifetest(
  arm3_low,
  adtte3,
  %str(STRAT1 / group=TRT01P),
  %str(TRT01P in ("Control", "Low dose"))
);
%run_lifetest(
  arm3_high,
  adtte3,
  %str(STRAT1 / group=TRT01P),
  %str(TRT01P in ("Control", "High dose"))
);
%run_lifetest(arm3_global, adtte3, %str(STRAT1 / group=TRT01P), );

data out.session;
  length program_version $20 sysvlong $80;
  program_version = "&program_version";
  sysvlong = "&sysvlong";
run;
