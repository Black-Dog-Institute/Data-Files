/* Adapted from "SAS CODE_ Create sequence variables.sas" in this repo
   (the index-sequence half: fileseq/morbseq/indexseq construction plus
   the negative pre-index numbering, using a systolic-blood-pressure
   threshold as the worked example the original comments describe). The
   original reads a pre-existing `visits` dataset with id/visit/sbp; we
   synthesize a small one covering a patient who crosses the sbp>=140
   threshold partway through their visit history, so the index-sequence
   logic (steps 1-4 as documented in the script's own comments) runs
   exactly as written. */

DATA visits;
   INPUT id visit sbp;
   DATALINES;
1 1 118
1 2 122
1 3 145
1 4 150
1 5 130
2 1 160
2 2 155
2 3 120
;
RUN;

/*Sort data by ID and visitdate*/

PROC SORT DATA=visits;
BY id visit;
RUN;

DATA visitseq;
	SET visits;
	BY id;
/*	Assign fileseq*/
	fileseq = _n_;
/*	Assign morbseq*/
	RETAIN morbseq;
	IF first.id THEN morbseq=0;
	morbseq=morbseq+1;
/*	Assign indexseq*/
	RETAIN indexseq;
	IF first.id THEN indexseq=0;
	IF sbp >= 140 THEN flag=1;
	IF flag=1 OR indexseq>0 THEN indexseq=indexseq+1;
/*	Drop the temporary FLAG variable*/
	DROP flag;
RUN;

/*There is some benefit in setting pre-index records to negative numbers: either all -1, or counting backwards from -1.*/
/*The following SAS code replaces the zeros in a previously constructed index with a negative sequence from -1 for all */
/*individuals satisfying the index condition.*/

/*Create negative indexseq First sort VISITSEQ in upside-down order*/

PROC SORT DATA=visitseq;
	BY DESCENDING id DESCENDING fileseq;
RUN;


DATA visitseq2;
	SET visitseq;
	BY DESCENDING id;
	RETAIN index_temp;
	IF first.id THEN index_temp=.;
	* Set index_temp to a flag of 1 for post-index records;
	IF indexseq ne 0 THEN index_temp=1;
	* Set index_temp to -1 for the first pre-index record;
	IF indexseq=0 AND index_temp=1 THEN index_temp=-1;
	* Count by -1 for subsequent pre-index records;
	ELSE IF index_temp<0 THEN index_temp=index_temp-1;
	* Replace indexseqs of 0 with negative sequence;
	IF indexseq=0 AND index_temp NE . THEN indexseq=index_temp;
	DROP index_temp;
RUN;

PROC SORT DATA=visitseq2;
	BY fileseq;
RUN;

PROC PRINT DATA=visitseq2 NOOBS;
   VAR id visit sbp fileseq morbseq indexseq;
RUN;
