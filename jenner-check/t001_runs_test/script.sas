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

proc sort data=date;
	by date;
run;

data date;
	set date;
	logprice=log(close);
	lclose=lag(close);
	llogprice=lag(logprice);
	logreturn=logprice-lag(logprice);
run;

* ---------------------------------------------------------------------
* Keywords:    Wald-Wolfowitz test
* ---------------------------------------------------------------------
* Author:       Petruta Ivan 
* ---------------------------------------------------------------------
*******************************************************************************************************;

* ---------------------------------------------------------------------
* Quantlet:     runs_test
* ---------------------------------------------------------------------
* Description:  runs_test performs the The Wald-Wolfowitz test, 
				also known as the Runs test for randomness, 
				to test the hypothesis that a series of numbers is random.
* ---------------------------------------------------------------------
* Usage:        SAS 9.2, SAS 9.3, SAS 9.4, SAS University Edition
* ---------------------------------------------------------------------
* See also:     A run is a set of sequential values that are either all
				 above or below the mean.
 				To simplify computations, the data are first centered about 
 				their mean. 
 				To carry out the test, the total number of runs is computed 
 				along with the number of positive and negative values. 
 				A positive run is then a sequence of values greater than zero,
 				and a negative run is a sequence of values less than zero.
 				We can then test if the number of positive and negative runs 
 				are distributed equally in time.
				The test statistic is asymptotically normally distributed, 
				so this program computes Z, the large sample test statistic, as follows:
				
				Z = (R – E(R)) / sqrt(V(R))
				
				where R is number of runs. The expected value and variance of R are:
				
				E(R) = ( 2nm / (n + m) ) + 1
				V(R) = ( 2nm(2nm – n – m )) / ((n + m)2 (n + m – 1))
				
				where n is the number of positive values and m is the number of negative values. 
				Mendenhall, Scheaffer, and Wackerly (1986), Mathematical Statistics
				with Applications, 3rd Ed., Duxbury Press, CA.
				Wald, A. and Wolfowitz, J. (1940), "On a test whether two samples are from the
				same population," Ann. Math Statist. 11, 147-162. 
*----------------------------------------------------------------------
* Keywords:     Runs test, Wald-Wolfowitz test
*----------------------------------------------------------------------
* Inputs:       data - the input dataset
				x - the time series to be tested (e.g. logreturns)
* ---------------------------------------------------------------------
* Output:       The test statistics and p-value
* ---------------------------------------------------------------------
* Usage:         use %include "path\runs_test.sas"  	
				 invoke the macro like this: %runs_test(data=...., x=....) 
-----------------------------------------------------------------------
* Author:       Daniel Traian Pele    


	* ---------------------------------------------------------------------;
*******************************************************************************************************;
	%macro runs_test(data=, x=);
		*The MEAN=0 option in the PROC STANDARD step below centers the variable D about its mean. ;

	proc standard data=&data out=standard mean=0;
		var &x;
	run;

	*The following DATA step computes the total number of runs (RUNS), 
	the number of positive values (NUMPOS), and the number of negative values (NUMNEG). ;

	data runcount;
		set standard nobs=nobs;

		if &x=0 then
			delete;

		if &x>0 then
			n+1;

		if &x<0 then
			m+1;
		retain runs 0 numpos 0 numneg 0;
		previous=lag(&x);

		if _n_=1 then
			do;
				runs=1;
				prevpos=.;
				currpos=.;
				prevneg=.;
				currneg=.;
			end;
		else
			do;
				prevpos=(previous > 0);
				currpos=(&x > 0);
				prevneg=(previous < 0);
				currneg=(&x < 0);

				if _n_=2 and (currpos and prevpos) then
					numpos+1;
				else if _n_=2 and (currpos and prevneg) then
					numneg+1;
				else if _n_=2 and (currneg and prevpos) then
					numpos+1;
				else if _n_=2 and (currneg and prevneg) then
					numneg+1;

				if currpos and prevneg then
					do;
						runs+1;
						numpos+1;
					end;

				if currneg and prevpos then
					do;
						runs+1;
						numneg+1;
					end;
			end;
	run;

	data runcount;
		set runcount end=last;

		if last;
	run;

	*Finally, these steps compute and display the Wald-Wolfowitz (or Runs) 


				        test statistic and its p-value. ;

	data waldwolf;
		label z='Wald-Wolfowitz Z' pvalue='Pr > |Z|';
		set runcount;
		mu=((2*n*m) / (n + m) ) + 1;
		sigmasq=((2*n*m) * (2*n*m-(n+m)) ) / (((n+m)**2) * (n+m-1) );
		sigma=sqrt(sigmasq);
		drop sigmasq;

		if N GE 50 then
			Z=(Runs - mu) / sigma;
		else if Runs-mu LT 0 then
			Z=(Runs-mu+0.5)/sigma;
		else
			Z=(Runs-mu-0.5)/sigma;
		pvalue=2*(1-probnorm(abs(Z)));
	run;

	title 'Wald-Wolfowitz Test for Randomness';
	title2 'H0: The data are random';

	proc print data=waldwolf label noobs;
		var z pvalue;
		format pvalue pvalue.;
	run;

%mend;

%runs_test(data=date, x=logreturn);
