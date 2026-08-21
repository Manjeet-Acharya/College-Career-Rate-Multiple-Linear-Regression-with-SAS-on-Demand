/* Adapted from MLR_school.sas (lines 1-52: the core multiple-regression
   workflow before model-selection experiments begin).
   Original loaded Imputed_school.csv via FILENAME + PROC IMPORT from a SAS
   OnDemand home folder path (/home/u63548264/...). That path only exists
   in the author's OnDemand session, so this bundle substitutes a small
   inline sample with the same five columns (college_career_rate,
   graduation_rate, attendance_rate, pct_stu_safe, pct_stu_enough_variety)
   built from the ranges implied by the repo's own School.csv.xlsx summary
   table. Everything from PROC SGSCATTER onward is the author's code,
   unmodified. */

data imputed_school;
  input college_career_rate graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety;
  datalines;
0.643 0.689 0.871 0.658 0.290
0.632 0.707 0.858 0.579 0.271
0.549 0.580 0.863 0.533 0.705
0.646 0.646 0.938 0.821 0.567
0.774 0.970 0.857 0.772 0.409
0.615 0.601 0.893 0.749 0.349
0.669 0.825 0.902 0.601 0.285
0.626 0.639 0.945 0.535 0.423
0.673 0.745 0.892 0.737 0.634
0.716 0.797 0.924 0.781 0.651
0.766 0.971 0.867 0.530 0.666
0.704 0.760 0.855 0.668 0.671
0.798 0.926 0.894 0.682 0.577
0.729 0.746 0.968 0.820 0.511
0.647 0.576 0.948 0.656 0.796
0.631 0.672 0.904 0.668 0.262
0.552 0.622 0.866 0.332 0.673
0.634 0.656 0.905 0.779 0.294
0.718 0.786 0.974 0.751 0.725
0.668 0.729 0.900 0.786 0.777
0.604 0.626 0.882 0.428 0.517
0.625 0.663 0.851 0.530 0.453
0.826 0.960 0.947 0.584 0.590
0.651 0.573 0.976 0.729 0.731
0.603 0.719 0.906 0.357 0.599
;
run;

/* Plotting the Matrix scatterplot to analyze
response to predictor variable association and
predictor to predictor variable association*/
PROC SGSCATTER DATA=imputed_school;
     MATRIX college_career_rate graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety;
RUN;

proc corr data=imputed_school noprob;
	var college_career_rate graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety;

/* Buildiing the full model with all 4 predictor variables*/
/* checking for the VIF for serious multicolinearity*/
proc reg data=imputed_school;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety / ss1 vif i;
output out=school_out predicted=yhat residual=e rstudent=tres h=hii cookd=cookdi dffits=dfittsi;

/* normal scores for normality plot*/
proc rank normal=blom out=enrm data=school_out;
var e;
ranks enrm;

data school_new; set school_out; set enrm;
label enrm = 'Normal Scores';
id = _n_;
label id = 'Observation Number';

proc corr data=school_new;
var e enrm;

/* Plotting Residual vs. Y-hat for residual analysis*/
goptions reset = all;
symbol1 v=dot c=black;
axis1 label=(angle = 90);
proc gplot data = school_new;
	plot e*yhat /vref = 0 vaxis = axis1;

/* Normality Plot*/
goptions reset = all;
symbol1 v=dot c=black;
axis1 label=(angle = 90);
proc gplot data = school_new;
	plot e*enrm / vaxis = axis1;
run;

/* Bruesch-Pagen Test for Constant Variance*/
data school_BP; set imputed_school; set school_out;
e_sq = e**2;
label e_sq = 'Squared Residual';

proc reg data=school_BP;
model e_sq = graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety;
run;
