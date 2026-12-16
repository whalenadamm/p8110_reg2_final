/* Applied Regression 2 
   Final Project        */
  
/* Import the data */
/* Data step standing in for the proc import of finalProject.csv (30 subjects x 3 waves, mock rows) */
data final;
infile datalines dsd truncover;
input id time txt :$12. health :$4. agegroup :$5.;
datalines;
1,1,Intervention,Poor,15-24
1,2,Intervention,Good,15-24
1,3,Intervention,Poor,15-24
2,1,Control,Poor,25-34
2,2,Control,Poor,25-34
2,3,Control,Good,25-34
3,1,Intervention,Poor,15-24
3,2,Intervention,Poor,15-24
3,3,Intervention,Good,15-24
4,1,Control,Poor,25-34
4,2,Control,Good,25-34
4,3,Control,Good,25-34
5,1,Intervention,Poor,15-24
5,2,Intervention,Good,15-24
5,3,Intervention,Poor,15-24
6,1,Control,Poor,25-34
6,2,Control,Poor,25-34
6,3,Control,Good,25-34
7,1,Intervention,Poor,15-24
7,2,Intervention,Good,15-24
7,3,Intervention,,15-24
8,1,Control,Poor,25-34
8,2,Control,Good,25-34
8,3,Control,Good,25-34
9,1,Intervention,Poor,15-24
9,2,Intervention,Poor,15-24
9,3,Intervention,Poor,15-24
10,1,Control,Poor,35+
10,2,Control,Good,35+
10,3,Control,Poor,35+
11,1,Intervention,Good,15-24
11,2,Intervention,Good,15-24
11,3,Intervention,Good,15-24
12,1,Control,Poor,25-34
12,2,Control,Poor,25-34
12,3,Control,Poor,25-34
13,1,Intervention,Poor,15-24
13,2,Intervention,Good,15-24
13,3,Intervention,Good,15-24
14,1,Control,Good,25-34
14,2,Control,Good,25-34
14,3,Control,,25-34
15,1,Intervention,Poor,15-24
15,2,Intervention,Good,15-24
15,3,Intervention,Good,15-24
16,1,Control,Poor,25-34
16,2,Control,Poor,25-34
16,3,Control,Good,25-34
17,1,Intervention,Poor,15-24
17,2,Intervention,Poor,15-24
17,3,Intervention,Good,15-24
18,1,Control,Poor,25-34
18,2,Control,Poor,25-34
18,3,Control,Good,25-34
19,1,Intervention,Good,15-24
19,2,Intervention,Poor,15-24
19,3,Intervention,Good,15-24
20,1,Control,Good,35+
20,2,Control,Poor,35+
20,3,Control,Poor,35+
21,1,Intervention,Good,15-24
21,2,Intervention,Good,15-24
21,3,Intervention,,15-24
22,1,Control,Good,25-34
22,2,Control,Poor,25-34
22,3,Control,Poor,25-34
23,1,Intervention,Poor,15-24
23,2,Intervention,Good,15-24
23,3,Intervention,Poor,15-24
24,1,Control,Poor,25-34
24,2,Control,Good,25-34
24,3,Control,Poor,25-34
25,1,Intervention,Good,15-24
25,2,Intervention,Good,15-24
25,3,Intervention,Poor,15-24
26,1,Control,Poor,25-34
26,2,Control,Poor,25-34
26,3,Control,Good,25-34
27,1,Intervention,Poor,15-24
27,2,Intervention,Poor,15-24
27,3,Intervention,Good,15-24
28,1,Control,Good,25-34
28,2,Control,Poor,25-34
28,3,Control,,25-34
29,1,Intervention,Good,15-24
29,2,Intervention,Good,15-24
29,3,Intervention,Good,15-24
30,1,Control,Poor,35+
30,2,Control,Poor,35+
30,3,Control,Good,35+
;
run;

/* Descriptive statistics at baseline*/
proc freq data = final;
where time = 1;
table txt health agegroup txt*(health agegroup)/ chisq measures;
run;

/* Frequency in the 35+ age group is small so will combine with 25-34 age group. Converting values to numeric for analysis */

data final;
set final;
if txt = "Control" then trt = 0;
else if txt = "Intervention" then trt = 1;
if health = "Good" then hlth = 1;
else if health = "Poor" then hlth = 0;
if agegroup = '15-24' then age = 1;
else if agegroup = '25-34' then age = 2;
else if agegroup = '35+' then age = 2;
run;

/* Descriptive statistics at baseline with new coded variables*/
proc freq data=final;
table trt*time/ chisq measures;
run;

proc freq data = final;
where time = 1;
table trt hlth age trt*(hlth age)/ chisq measures;
run;

 
/* Run GEE model with three way interaction between treatment, time, and age. Will use AR(1) correlation matrix for now */
proc genmod data=final descending;
class trt (ref = '0') time (ref = '1') id (ref = first) age (ref = '1')/param=ref;
model hlth = trt time age trt*time time*age trt*age trt*time*age /dist=bin link=logit type3 wald;
repeated subject=id /type=AR(1) modelse within=time;
run;

/* Three-way interaction and interaction between treatment and age are not significant, so will remove from the model. 
Will also remove time*age interaction from model since it does not add value to the model*/

/* Create final GEE model and test to see which correlation matrix is appropriate */
/* UN assumption */
proc genmod data=final descending;
class trt (ref = '0') time (ref = '1') id (ref = first) age (ref = '1')/param=ref;
model hlth = trt time age trt*time /dist=bin link=logit type3 wald;
repeated subject=id /type=un modelse within=time;
run;
/* QIC = 340.8317 */

/* CS assumption */
proc genmod data=final descending;
class trt (ref = '0') time (ref = '1') id (ref = first) age (ref = '1')/param=ref;
model hlth = trt time age trt*time /dist=bin link=logit type3 wald;
repeated subject=id /type=cs modelse within=time;
run;
/* QIC = 340.0733 */

/* AR(1) assumption */
proc genmod data=final descending;
class trt (ref = '0') time (ref = '1') id (ref = first) age (ref = '1')/param=ref;
model hlth = trt time age trt*time /dist=bin link=logit type3 wald;
repeated subject=id /type=AR(1) modelse within=time;
run;
/* QIC = 340.5094 */

/* Best to use model with CS as the correlation matrix, since that model has the smallest QIC*/

proc glm data=final ;
class trt (ref = '0') time (ref = '1') id (ref = first) age (ref = '1') hlth (ref = '0');
model hlth = trt time age trt*time;
lsmeans trt*time / slice=trt cl pdiff e;
lsmeans trt*time / cl pdiff e;
lsmeans trt / cl pdiff e;
lsmeans time / cl pdiff e;
lsmeans age / cl pdiff e;
run;

proc logistic data=final;
class trt (ref = '0') time (ref = '1') id (ref = first) age (ref = '1') hlth (ref = '0')/ param=glm;
model hlth = trt time age trt*time;
oddsratio trt;
lsmeans trt / e diff oddsratio cl adjust=bon;
run;