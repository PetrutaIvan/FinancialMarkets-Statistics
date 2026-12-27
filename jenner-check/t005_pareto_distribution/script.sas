/* BET index closing prices (sample of the repo's bet.csv), inline instead of the local CSV path */
data date;
  infile datalines dsd truncover;
  input Date :ddmmyy10. Close;
  format Date ddmmyy10.;
datalines;
19/09/1997,1000
22/09/1997,991.13
23/09/1997,976.32
24/09/1997,935.84
25/09/1997,939.45
26/09/1997,940.95
29/09/1997,944.01
30/09/1997,955.85
1/10/1997,948.22
2/10/1997,915.7
3/10/1997,890.76
6/10/1997,884.78
7/10/1997,881.05
8/10/1997,917.48
9/10/1997,949.17
10/10/1997,969.11
13/10/1997,982.01
14/10/1997,1011.92
15/10/1997,1014.46
16/10/1997,1036.37
17/10/1997,1040.56
20/10/1997,1037.96
21/10/1997,1015.21
22/10/1997,983.41
23/10/1997,960.86
24/10/1997,934.82
27/10/1997,916.61
28/10/1997,834.76
29/10/1997,871.07
30/10/1997,910.38
31/10/1997,940.98
3/11/1997,913.67
4/11/1997,884.11
5/11/1997,877.36
6/11/1997,870.71
7/11/1997,857.18
10/11/1997,846.63
11/11/1997,837.08
12/11/1997,823.05
13/11/1997,800.74
14/11/1997,792.34
17/11/1997,792.08
18/11/1997,797.66
19/11/1997,777.53
20/11/1997,759.13
21/11/1997,755.85
24/11/1997,742.51
25/11/1997,701.04
26/11/1997,668.91
27/11/1997,678.17
28/11/1997,693.51
2/12/1997,692.61
3/12/1997,679.62
4/12/1997,673.46
5/12/1997,662.68
8/12/1997,650.64
9/12/1997,622.62
10/12/1997,622.47
11/12/1997,628.72
12/12/1997,649.94
15/12/1997,669.19
16/12/1997,691.03
17/12/1997,760.93
18/12/1997,791.71
19/12/1997,757.86
5/1/1998,746.42
6/1/1998,755.13
7/1/1998,780.17
8/1/1998,794.14
9/1/1998,782.58
12/1/1998,743.33
13/01/1998,714.54
14/01/1998,732.2
15/01/1998,698.21
16/01/1998,706.18
19/01/1998,715.79
20/01/1998,716.08
21/01/1998,714.88
22/01/1998,718.44
23/01/1998,711.6
26/01/1998,715.23
27/01/1998,718.08
28/01/1998,724.54
29/01/1998,720.85
30/01/1998,727.65
2/2/1998,720.86
3/2/1998,720.26
4/2/1998,713.16
5/2/1998,713.15
6/2/1998,717.24
;
run;



proc sort data=date;by date;
data date;set date;
logprice=log (close);
logreturn=logprice-lag (logprice);
run;


proc univariate data=date;
var logreturn;
histogram;
run;
quit;

data date_negativ;set date;
if logreturn<0;
x=-logreturn;

proc univariate data=date_negativ;
var x;
histogram;
run;



proc means data=date noprint;
output out=medii p10(logreturn) =q10 n(logreturn) =n mean(logreturn)=mu std(logreturn)=std;
run;

data date; if _n_=1 then set medii;set date;
run;


proc sort data=date;by logreturn;
data date;set date;
if logreturn ne . then p=1/n;
run;

data date;set date;
f_rep+p;
run;


proc sgplot data=date;
series y=f_rep x=logreturn;
run;
quit;



data pareto;set date;
if logreturn<q10;


data pareto;set pareto;
x=abs(logreturn);
ln_x=log(x);
ff_rep=1-f_rep;
ln_f_rep=log(f_rep);
run;
proc reg data=pareto outest=parms;
model ln_f_rep=ln_x;
run;
quit;

data parms (keep=c alpha);set parms;
alpha=-ln_x;
c=exp(intercept/alpha);
run;


data pareto; if _n_=1 then set parms; set pareto;
run;

data pareto;set pareto;
f_rep_pareto=(c/x)**alpha;
f_rep_normal=1-cdf('normal',x,mu,std);
run;

proc sgplot data=pareto;
series x=x y=f_rep;
series x=x y=f_rep_pareto;
series x=x y=f_rep_normal;
run;



