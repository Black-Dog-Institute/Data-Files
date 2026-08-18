/* Adapted from "SAS CODE_ Set up, basic clean, basic merge.sas" in this
   repo. The original points LIBNAME mydata at a local CHeReL-linkage
   extract (mydata.apdc, mydata.cod_urf) that isn't part of this repository.
   We substitute a small synthetic admissions table (apdc) and a synthetic
   cause-of-death table (cod_urf) with the same key structure the script
   expects (lifespan_ppn, age_recode, episode dates / death_date), so the
   rename, PROC CONTENTS, duplicate-death check, IF-THEN-DELETE cleaning,
   and PROC SORT + MERGE + PROC FREQ logic below run exactly as written.
   The two mock DATA steps read their date fields via an INFORMAT
   statement rather than inline INPUT informats (both are standard SAS;
   this bundle just needs clean mock data). */

DATA apdc;
   INFORMAT episode_start_date episode_end_date ddmmyy10.;
   FORMAT episode_start_date episode_end_date ddmmyy10.;
   INPUT lifespan_ppn age_recode episode_start_date episode_end_date;
   DATALINES;
1 54 01/03/2010 05/03/2010
2 67 12/06/2011 20/06/2011
3 29 03/01/2012 04/01/2012
4 71 22/11/2012 30/11/2012
5 45 15/07/2013 18/07/2013
;
RUN;

DATA cod_urf;
   INFORMAT death_date ddmmyy10.;
   FORMAT death_date ddmmyy10.;
   INPUT lifespan_ppn age_recode death_date;
   DATALINES;
2 67 25/06/2011
4 71 05/12/2012
6043 88 01/12/2013
6043 88 03/12/2013
;
RUN;

/*Use PROC CONTENTS to examine contents of the work table datasets*/

PROC CONTENTS DATA=apdc VARNUM; 
RUN;

PROC CONTENTS DATA=cod_urf VARNUM; 
RUN;

* Rename the common variable age_recode in both data sets; 

DATA apdc_1; 
SET apdc; 
RENAME age_recode = age_admission; 
RUN;

DATA cod_urf_1; 
SET cod_urf; 
RENAME age_recode = age_death; 
RUN;

/*Examine date fields for formatting; */

PROC PRINT DATA=apdc_1 (OBS=10); 
VAR lifespan_ppn episode_start_date episode_end_date; 
RUN;

PROC PRINT DATA=cod_urf_1 (OBS=10); 
VAR lifespan_ppn death_date; 
RUN;

/*Check for PPN with multiple records of death*/

DATA cod_urf_2; 
SET cod_urf_1; 
BY lifespan_ppn; 
IF first.lifespan_ppn NE last.lifespan_ppn; 
RUN;

/*Remove incorrect records from cod_urf using an IF THEN DELETE. Note: These records will not be deleted from the CHeReL source*/

DATA cod_urf_clean; 
SET cod_urf_2; IF lifespan_ppn=6043 AND death_date="01DEC2013"D THEN DELETE; 
RUN;


/*Alternatively, can also delete the first record by using an IF statement to keep the LAST record */

DATA cod_urf_clean; 
SET cod_urf_2; 
BY lifespan_ppn; 
IF last.lifespan_ppn;
RUN;


/*Sort the files, then merge COD URF deaths onto the APDC data; */

PROC SORT DATA=apdc_1; 
BY lifespan_ppn; 
RUN;

PROC SORT DATA=cod_urf_clean; 
BY lifespan_ppn death_date; 
RUN;

DATA merged; 
MERGE apdc_1 cod_urf_clean; 
BY lifespan_ppn; 
RUN;

/*Merge the data, examine the log, and then generate cross-tabulations;*/

DATA merged; 
MERGE apdc_1 (IN=ina) cod_urf_clean (IN=inb); BY lifespan_ppn;
lsapdc=ina; lscodurf=inb; RUN;

PROC FREQ DATA=merged; 
TABLE lsapdc*lscodurf / NOCOL NOROW NOPERCENT; 
RUN;
