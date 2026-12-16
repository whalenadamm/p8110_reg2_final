***********************************
* P8110 Applied Regression II
* Fall 2020
* Final Project
* Group 5:
* 	Maya Bunyan (mb4650)
*	Lin Feng (lf2649)
*	Chuchu Mei (cm3930)
* 	Adam Whalen (amw2275)
***********************************;

***********************************
* Set Up and Univariate Analysis
***********************************;

/* This data set contains results of an RCT evaluating the 
effect of an educational intervention on the self-rated health
of women of childbearing age. */

/* Import the data and convert to numeric values for analysis */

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

data final;
set final;
	*treatment;
	if txt = "Intervention" then trt = 1;
	else if txt = "Control" then trt = 0;
	else trt = .;
	*health;
	if health = "Good" then hlth = 1;
	else if health = "Poor" then hlth = 0;
	else hlth = .;
	*agegroup;
	if agegroup = "15-24" then agecat = 1;
	else if agegroup = "25-34" then agecat = 2;
	else if agegroup = "35+" then agecat = 3;
	else agecat = .;
run;

/* Check for missingness; can we still use GEE? */
proc freq data = final;
table hlth*time;
run;
	/* Some missing data present, particularly for later observations. 
	But it's not substantial enough that we would need to use a mixed
	effects model. GEE should be fine. */

/* Check distribution of the covariates */
proc freq data = final;
tables agecat hlth;
run;
	/* The third age group is very small compared to the other two.
	We will condense into the second to prevent convergence issues. */

/* Condense age categories */
data final;
set final;
	if agecat = 1 then age = 1;
	else if agecat = 2 then age = 2;
	else if agecat = 3 then age = 2;
	else age = .;
run;

/* Check distribution of the adjusted variables */
proc freq data = final;
table trt*time / chisq measures;
run;

proc freq data = final;
where time = 1;
table trt hlth age trt*(hlth age) / chisq measures;
run;

/* Build univariate analysis tables */
proc tabulate data = final;
class time trt age;
table (all trt age), (time all)*(n colpctn);
run;

proc tabulate data = final;
class time hlth age;
table (all time age), (hlth all)*(n colpctn);
run;


***********************************
* Model Building and Analysis
***********************************;

/* Because we are measuring a binary outcome with repeated measures,
we will use a generalized estimating equation (GEE) model with a 
logit link and binary outcomne distribution. */

/* Start with fully saturated model, including three-way interaction.
We will initially use an AR(1) working correlation matrix, because our
theory is that measures that are closer in time will be more similar
than measures that are further apart. */

/* Initial model */
proc genmod data = final desc;
class time (ref = '1') id trt (ref = '0') 
	agecat (ref = '1') / param = glm;
model hlth = trt time age trt*time trt*age time*age 
	trt*time*age / dist = bin link = logit type3 wald;
repeated subject = id / type = ar(1) within = time modelse;
run;
	/* The three-way interaction term is not significant, so let's remove it. */

/* Model 2 */
proc genmod data = final desc;
class time (ref = '1') id trt (ref = '0') 
	agecat (ref = '1') / param = glm;
model hlth = trt time age trt*time trt*age time*age / dist = bin link = logit type3 wald;
repeated subject = id / type = ar(1) within = time modelse;
run;
	/* The interaction between age group and treatment is also not 
	statistically significant, so we will remove it. Additionally, 
	the interaction term between age and time does not meaningfully
	add any additional explanation for our causal theory, so we will
	remove that as well. We should be left only with main effects and
	the interaction between treatment and time. */
	
/* Now that we have a parsimonious model, we will evaluate the QIC 
for different working correlation matrices to determine the best fit.
Smaller QIC means better fit for the data. */

/* AR(1) WC Model */
proc genmod data = final desc;
class time (ref = '1') id trt (ref = '0') 
	agecat (ref = '1') / param = glm;
model hlth = trt time age trt*time / dist = bin link = logit type3 wald;
repeated subject = id / type = ar(1) within = time modelse;
run;
	*QIC: 340.5094;

/* Compound Symmetry WC Model */
proc genmod data = final desc;
class time (ref = '1') id trt (ref = '0') 
	agecat (ref = '1') / param = glm;
model hlth = trt time age trt*time / dist = bin link = logit type3 wald;
repeated subject = id / type = cs within = time modelse;
run;
	*QIC: 340.0733;

/* Unstructured WC Model */
proc genmod data = final desc;
class time (ref = '1') id trt (ref = '0') 
	agecat (ref = '1') / param = glm;
model hlth = trt time age trt*time / dist = bin link = logit type3 wald;
repeated subject = id / type = unstr within = time modelse;
run;
	*QIC: 340.8317;

/* The model using a compound symmetry working correlation matrix
had the smallest QIC, so we will use the results of that model
for our analysis as our final model. */
