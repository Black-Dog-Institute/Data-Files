/* Adapted from "SAS CODE_ Survival Analysis.sas" in this repo. The
   original reads a pre-existing `merged` dataset (the product of the
   repo's index-sequence + linkage steps) with fin_date/death_date/
   episode_start_date/indexseq already populated. We synthesize a small
   `merged` cohort -- some censored, some who died before the study end
   -- so the status/survtime DATA step (steps 6-7 as documented in the
   script's own comments) and the Kaplan-Meier PROC LIFETEST call below
   run exactly as written. Adaptations: the three date fields are read
   via an INFORMAT statement rather than inline INPUT informats (both
   are standard SAS; this bundle just needs clean mock data); TIMELIST=
   (which restricts the table to sparse rows for this small sample and
   isn't essential to the technique) was dropped in favour of the
   procedure's default full Product-Limit table; and PLOTS=S(NOCENSOR)
   was dropped since it routes the estimate table to an ODS graphic
   instead of the printed listing, and it's the printed table that best
   demonstrates the technique. */

DATA merged;
   INFORMAT episode_start_date death_date fin_date yymmdd10.;
   FORMAT episode_start_date death_date fin_date yymmdd10.;
   INPUT ppn indexseq episode_start_date death_date fin_date;
   DATALINES;
1 1 2018-01-05 . 2019-01-05
2 1 2018-02-10 2018-06-01 2019-02-10
3 1 2018-03-15 . 2019-03-15
4 1 2018-04-20 2018-05-01 2019-04-20
5 1 2018-05-25 . 2019-05-25
;
RUN;

DATA survival;
	SET merged;
/*Make status=0 for censored cases and post-censoring deaths*/
	IF death_date = . OR death_date > fin_date THEN status = 0;
/*For subjects who died, fin_date is the date of death and the status is set to 1*/
	ELSE DO;
		fin_date = death_date;
		status = 1;
	END;
/*For all cases, create the survival time, and change 0 to 1*/
	survtime = fin_date - episode_start_date;
	IF survtime = 0 THEN survtime = 1;
RUN;

/*Kaplan-Meier method*/

PROC LIFETEST DATA=survival;
	TIME survtime*status(0);
	WHERE indexseq=1;
RUN;
