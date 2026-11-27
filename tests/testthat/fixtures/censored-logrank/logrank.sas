/*
  Log-rank and weighted log-rank tests with PROC LIFETEST, to compare with
  segue::censored_logrank_test().

  1. Run make-data.R (from the package root) to write adtte.csv and
     adtte3.csv, if they don't exist yet.
  2. Set `dir` below to the directory containing this file.
  3. Run this program. It writes lifetest_tests.sas7bdat,
     lifetest_stats.sas7bdat, and lifetest_session.sas7bdat to the same
     directory.
  4. Run make-sas-observed.R (from the package root) to build the fixture.

  Cases (each with two arms, as segue compares each arm with the reference
  arm separately):

  - unstratified:   adtte, TRT01P
  - stratified:     adtte, TRT01P, strata STRAT1 STRAT2
  - three_arm_low:  adtte3, Control vs. Low dose, strata STRAT1
  - three_arm_high: adtte3, Control vs. High dose, strata STRAT1

  Each case runs these tests:

  - LOGRANK:       survdiff(rho = 0), weights = "log_rank"
  - FLEMING(1,0):  survdiff(rho = 1), weights = "peto_peto"
  - PETO:          SAS's Peto-Peto test, which segue's "peto_peto" is not
  - WILCOXON:      Gehan, for the planned weights = "gehan"

  The results are stored as SAS data sets, so the 8-byte doubles are kept
  exactly, and R reads them with haven::read_sas().

  ODS table names are from the SAS/STAT 14.1 User's Guide, PROC LIFETEST,
  "ODS Table Names": HomTests (results of k-sample tests) and HomStats (test
  statistics for k-sample tests).
*/

%let dir = /path/to/segue/tests/testthat/fixtures/censored-logrank;
%let program_version = 2026-11-27.1;

libname out "&dir";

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

proc datasets library=work nolist;
  delete all_tests all_stats;
quit;

/* `strata` is the STRATA statement up to and including its slash. */
%macro run_lifetest(case, data, strata, where);
  ods output HomTests=_tests HomStats=_stats;
  proc lifetest data=&data notable plots=none;
    time AVAL*CNSR(1, 2);
    strata &strata test=(logrank fleming(1,0) peto wilcoxon);
    %if %length(&where) > 0 %then %do;
      where &where;
    %end;
  run;

  data _tests;
    length case $20;
    set _tests;
    case = "&case";
  run;
  data _stats;
    length case $20;
    set _stats;
    case = "&case";
  run;

  proc append base=all_tests data=_tests force;
  run;
  proc append base=all_stats data=_stats force;
  run;
%mend run_lifetest;

%run_lifetest(unstratified, adtte, %str(TRT01P /), );
%run_lifetest(stratified, adtte, %str(STRAT1 STRAT2 / group=TRT01P), );
%run_lifetest(
  three_arm_low,
  adtte3,
  %str(STRAT1 / group=TRT01P),
  %str(TRT01P in ("Control", "Low dose"))
);
%run_lifetest(
  three_arm_high,
  adtte3,
  %str(STRAT1 / group=TRT01P),
  %str(TRT01P in ("Control", "High dose"))
);

data out.lifetest_tests;
  set all_tests;
run;

data out.lifetest_stats;
  set all_stats;
run;

data out.lifetest_session;
  length program_version $20 sysvlong $80;
  program_version = "&program_version";
  sysvlong = "&sysvlong";
run;
