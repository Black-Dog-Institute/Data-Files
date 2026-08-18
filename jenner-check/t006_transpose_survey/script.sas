/* Adapted from "SAS CODE_ Transpose Individual NSWA Display Seq.sas" in
   this repo. The original imports a pipe-delimited CSV export from an
   external NSW Ambulance eMR system (F:\BDI\...\eMR - 6 Primary
   Survey.csv) with one row per (EPCR_ID, DISPLAY_SEQUENCE) pair, then
   transposes it wide (one row per EPCR_ID) twice -- once for the survey
   name field, once for the summary field -- and joins the two wide
   tables back together. We substitute a small inline long-format table
   with the same EPCR_ID / DISPLAY_SEQUENCE / PRIMARY_SURVEY_NAME /
   PRIMARY_SURVEY_SUMMARY shape in place of the CSV import, so the two
   PROC TRANSPOSE calls and the PROC SQL join run exactly as written. */

DATA PRISURVEY_1;
   LENGTH PRIMARY_SURVEY_NAME PRIMARY_SURVEY_SUMMARY $30;
   INPUT EPCR_ID DISPLAY_SEQUENCE PRIMARY_SURVEY_NAME $ PRIMARY_SURVEY_SUMMARY $;
   DATALINES;
101 1 Airway Clear
101 2 Breathing Normal
101 3 Circulation Normal
202 1 Airway Obstructed
202 2 Breathing Labored
;
RUN;

proc sort data=PRISURVEY_1;
by EPCR_ID  display_sequence;
run;

proc transpose data= PRISURVEY_1 
	out= PRISURVEY_SUMM (drop=_NAME_)
	prefix=pri_survey_summ_;
	by EPCR_ID;
	id DISPLAY_SEQUENCE;
	var PRIMARY_SURVEY_SUMMARY;
run;


proc transpose data= PRISURVEY_1
	out= PRISURVEY_NAME (drop=_NAME_)
	prefix=pri_survey_name_;
	by EPCR_ID;
	id DISPLAY_SEQUENCE;
	var PRIMARY_SURVEY_NAME;
run;




proc sql;
   create table WORK.PRI_SURVEY_TRANS as 
   select t1.EPCR_ID, 
          t1.pri_survey_name_1, 
          t1.pri_survey_name_2, 
          t1.pri_survey_name_3, 
          t2.pri_survey_summ_1, 
          t2.pri_survey_summ_2, 
          t2.pri_survey_summ_3
      from WORK.PRISURVEY_NAME t1
           inner join WORK.PRISURVEY_SUMM t2 on (t1.EPCR_ID = t2.EPCR_ID);
quit;

PROC PRINT DATA=WORK.PRI_SURVEY_TRANS NOOBS;
RUN;
