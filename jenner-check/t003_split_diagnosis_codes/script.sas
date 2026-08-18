/* Adapted from "SAS CODE_ Text to columns using delimiter.sas" in this
   repo. The original reads NSW_APDC.NSW_APDC, an external linked-data
   library table with a single pipe-delimited diagnosis_codes_sec field
   (e.g. "I21|I50|E11.9"), and splits it out into an array of up to 50
   discrete diagnosis code columns using SCAN() in a DO UNTIL loop. We
   substitute a small WORK table with the same single pipe-delimited
   field (fabricated codes) in place of the external library, so the
   split logic runs exactly as written. A PROC PRINT was added at the
   end (not in the original) to show the resulting split columns. */

DATA nsw_apdc;
   LENGTH diagnosis_codes_sec $200;
   INPUT ppn diagnosis_codes_sec $200.;
   DATALINES;
1 I21|I50|E11.9
2 F00|F01
3 C41
4 K25|M32|J41|E11.2
;
RUN;

data apdc (drop= i);
  set nsw_apdc (rename=(diagnosis_codes_sec=diagnosis_code));
  array diagnosis_codes_sec(50) $200;
  i=1;
  do until (scan(diagnosis_code,i,"|") eq "");
    diagnosis_codes_sec(i)=scan(diagnosis_code,i,"|");
    i+1;
  end;

run;

PROC PRINT DATA=apdc NOOBS;
   VAR ppn diagnosis_codes_sec1-diagnosis_codes_sec5;
RUN;
