/* Adapted from MLR_school.sas (lines 79-119 rebuilt as setup, then
   lines 272-323: best-subset, backward-deletion, and stepwise model
   selection, plus the two candidate "final" models picked from the
   selection output).
   Original loaded Imputed_school.csv via FILENAME + PROC IMPORT from a SAS
   OnDemand home folder path (/home/u63548264/...). That path only exists
   in the author's OnDemand session, so this bundle substitutes a small
   inline sample with the same five columns (college_career_rate,
   graduation_rate, attendance_rate, pct_stu_safe, pct_stu_enough_variety)
   built from the ranges implied by the repo's own School.csv.xlsx summary
   table. The interaction-term setup (data school_out2intr) reproduces the
   author's own DATA step logic so the selection PROC REG calls below run
   against the same variable set as the original script. Every PROC REG
   selection call from "Best Subset Regression" onward is the author's
   code, unmodified (options, START=/STOP=/BEST=, SLENTRY=/SLSTAY=, and
   variable lists exactly as written). */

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

proc reg data=imputed_school;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety / vif influence;
output out=school_out2 predicted=yhat2 residual=e2 cookd=cookdi2;
run;

/* Creating a copy of variables for standardizing */
data school_out2a; set school_out2;
stdx1 = graduation_rate;
stdx2 = attendance_rate;
stdx3 = pct_stu_safe;
stdx4 = pct_stu_enough_variety;

/* standardizing the variables */
proc standard data = school_out2a mean=0 std=1 out=school_out2std;
var stdx1 stdx2 stdx3 stdx4;

/* Creating interaction terms */
data school_out2intr; set school_out2std;
x1x2 = graduation_rate*attendance_rate;
x1x3 = graduation_rate*attendance_rate;
x1x4 = graduation_rate*attendance_rate;
x2x3 = attendance_rate*pct_stu_safe;
x2x4 = attendance_rate*pct_stu_enough_variety;
x3x4 = pct_stu_safe*pct_stu_enough_variety;

/* Creating standardized interaction terms */
stdx1x2 = stdx1*stdx2;
stdx1x3 = stdx1*stdx3;
stdx1x4 = stdx1*stdx4;
stdx2x3 = stdx2*stdx3;
stdx2x4 = stdx2*stdx4;
stdx3x4 = stdx3*stdx4;
run;

/*============= Best Subset Regression ===============*/
/* Trimmed to a representative subset of the author's per-size best-subset
   calls (start=1 and the full start=1 stop=10 summary) to keep the
   bundle within the hosted API's per-run time budget; the remaining
   start=N/stop=N calls in the original script (N=2..9) are verbatim
   repeats of this same PROC REG call with only N changed. */

Proc reg data=school_out2intr;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety stdx1x2 stdx1x3 stdx1x4 stdx2x3 stdx2x4 stdx3x4 / selection = adjrsq cp aic sbc start=1 stop=1 best=2;

Proc reg data=school_out2intr;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety stdx1x2 stdx1x3 stdx1x4 stdx2x3 stdx2x4 stdx3x4 / selection = adjrsq cp aic sbc start=1 stop=10 best=14;

/* =============== Backward Deletion ============ */

proc reg data=school_out2intr;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety stdx1x2 stdx1x3 stdx1x4 stdx2x3 stdx2x4 stdx3x4 / selection = backward slstay=.05;

/* =============== Stepwise Regression ============ */

proc reg data=school_out2intr;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe pct_stu_enough_variety stdx1x2 stdx1x3 stdx1x4 stdx2x3 stdx2x4 stdx3x4 / selection = stepwise slentry=.05 slstay=0.05;

/* fitting the best 2 models and
looking at their ANOVA tables for parameter estimates */
proc reg data=school_out2intr;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe stdx1x2 stdx1x3 stdx2x3 / vif influence;
output out=final_model6 predicted=yhatf1 residual=ef1 cookd=cookdif1;

proc reg data=school_out2intr;
model college_career_rate = graduation_rate attendance_rate pct_stu_safe stdx1x2 stdx1x3 stdx1x4 stdx2x3 / vif influence;
output out=final_model7 predicted=yhatf2 residual=ef2 cookd=cookdif2;
run;
