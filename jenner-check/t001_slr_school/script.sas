/* Adapted from SLR_school.sas.
   Original loaded school.csv via FILENAME + PROC IMPORT from a SAS OnDemand
   home folder path (/home/u63548264/...). That path only exists in the
   author's OnDemand session, so this bundle substitutes a small inline
   sample with the same columns (college_career_rate, graduation_rate) built
   from the ranges implied by the repo's own School.csv.xlsx summary table.
   Everything from PROC CONTENTS onward is the author's code, unmodified,
   except for two added `run;` lines closing the PROC REG steps before the
   following GOPTIONS/AXIS statements (marked below) -- a step-boundary-only
   change with no effect on any PROC option, model spec, or output values. */

data SCHOLL;
  input college_career_rate graduation_rate;
  datalines;
0.719 0.825
0.671 0.841
0.607 0.644
0.661 0.784
0.797 0.897
0.643 0.695
0.773 0.897
0.736 0.787
0.668 0.853
0.599 0.650
0.670 0.709
0.703 0.812
0.853 0.975
0.698 0.884
0.665 0.641
0.642 0.720
0.707 0.791
0.580 0.644
0.573 0.597
0.725 0.714
0.569 0.555
0.758 0.826
0.809 0.927
0.752 0.924
0.722 0.878
;
run;

PROC CONTENTS DATA=WORK.SCHOLL;

AXIS7 LABEL=(ANGLE = 90);
PROC GPLOT;
PLOT college_career_rate*graduation_rate / VAXIS=AXIS7;

proc corr data=SCHOLL;
var college_career_rate graduation_rate;
proc means;

proc reg;
	model college_career_rate = graduation_rate;
	output out=school_forever predicted=yhat residual=e;
run;
/* run; added above -- see file header note */

goptions reset=all;
symbol1 v=dot c=black;
symbol2 v=none i=join c=black;
axis1 label=(angle=90);
proc gplot data = school_forever;
	plot college_career_rate*graduation_rate yhat*graduation_rate/ overlay vaxis=axis1;

proc univariate plot data=school_forever;
var e;
run;

proc rank normal=blom out=enrm data=school_forever;
	var e;
	ranks enrm;
	label enrm = 'Normal Scores';


data school_forevernew;
	set SCHOLL; set school_forever; set enrm;
	id = _n_;
	label id = 'Observation Number';

proc corr data=school_forevernew;
	var e enrm;

goptions reset = all;
symbol1 v=dot c=black;
axis1 label=(angle = 90);
proc gplot data = school_forevernew;
	plot e*yhat /vref = 0 vaxis = axis1;

symbol1 v=dot c=black;
axis1 label=(angle = 90);
proc gplot data = school_forevernew;
	plot e*graduation_rate /vref = 0 vaxis = axis1;

symbol1 v=dot c=black;
axis1 label=(angle = 90);
proc gplot data = school_forevernew;
	plot e*enrm / vaxis = axis1;
run;

goptions reset = all;
symbol1 v=dot i=join c=black;
axis1 label=(angle = 90);
proc gplot data = school_forevernew;
	plot e*id / vaxis = axis1;
run;

data calcBP; set SCHOLL; set school_forever;
e_sq = e**2;
label e_sq = 'Squared Residual';

proc reg data=calcBP;
model e_sq = graduation_rate;
run;
