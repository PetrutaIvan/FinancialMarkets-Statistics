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
* Keywords:     Durbin-Watson test, Ljung-Box test,
				Breusch-Godfrey test.
* ---------------------------------------------------------------------
* Author:       Petruta Ivan 
* ---------------------------------------------------------------------
*******************************************************************************************************;
* ---------------------------------------------------------------------
* Quantlet:     Randomness_tests
* ---------------------------------------------------------------------
* Description:  Randomness_tests performs the following tests for the Random
				Walk Hypothesis: The Durbin-Watson test, the Ljung-Box test,
				the Breusch-Godfrey test.
* ---------------------------------------------------------------------
* Usage:        SAS 9.2, SAS 9.3, SAS 9.4, SAS University Edition
* ---------------------------------------------------------------------
* See also:     https://statcompute.wordpress.com

*----------------------------------------------------------------------
* Keywords:     Durbin-Watson test, Ljung-Box test,
				Breusch-Godfrey test.
*----------------------------------------------------------------------
* Inputs:       data - the input dataset
				x - the time series to be tested (e.g. logreturns)
* ---------------------------------------------------------------------
* Output:       The test statistics and p-value
* ---------------------------------------------------------------------
* Usage:         use %include "path\randomness_tests.sas"  	
				 invoke the macro like this: %randomness_tests(data=..., x=...) 
-----------------------------------------------------------------------
* Author:       Daniel Traian Pele    
* ---------------------------------------------------------------------;
*******************************************************************************************************;
%macro randomness_tests(data = , var = , lags =);
***********************************************************;
* SAS MACRO PERFORMING LJUNG-BOX TEST FOR INDEPENDENCE    *;
* ======================================================= *;
* INPUT PAREMETERS:                                       *;
*  DATA : INPUT SAS DATA TABLE                            *;
*  VAR  : THE TIME SERIES TO TEST FOR INDEPENDENCE        *;
*  LAGS : THE NUMBER OF LAGS BEING TESTED                 *;
* ======================================================= *;
* AUTHOR: WENSUI.LIU@53.COM                               *;
***********************************************************;
 
%local nlag; 
 
data _1 (keep = &var);
  set &data end = eof;
  if eof then do;
    call execute('%let nlag = '||put(_n_ - 1, 8.)||';');
  end;
run;
 
proc arima data = _last_;
  identify var = &var nlag = &nlag outcov = _2 noprint;
run;
quit;
 
%do i = 1 %to &lags;
  data _3;
    set _2;
    where lag > 0 and lag <= &i;
  run;
 
  proc sql noprint;
    create table
      _4 as
    select
      sum(corr * corr / n) * (&nlag + 1) * (&nlag + 3) as _chisq,
      1 - probchi(calculated _chisq, &i.)              as _p_chisq,
      &i                                               as _df
    from
      _last_;
  quit;
 
  %if &i = 1 %then %do;
  data _5;
    set _4;
  run;
  %end;
  %else %do;
  data _5;
    set _5 _4;
  run;
  %end;
%end;
 
title;
proc report data = _5 spacing = 1 headline nowindows split = "*";
  column(" * Ljung-Box test for white noise *
           * H0: Logreturns are uncorrelated upto lag &lags * "
          _chisq _df _p_chisq);
  define _chisq   / "Chi-Square" width = 20 format = 15.3;
  define _df      / "df"         width = 10 order;
  define _p_chisq / "P-Value"    width = 20 format = 15.3;
run;
 

********************************************************************;
* SAS MACRO PERFORMING BREUSCH-GODFREY TEST FOR SERIAL CORRELATION *;
* BY FOLLOWING THE LOGIC OF BGTEST() IN R LMTEST PACKAGE           *;
* ================================================================ *;
* INPUT PAREMETERS:                                                *;
*  DATA  : INPUT SAS DATA TABLE                                    *;               
*  X     : INDEPENDENT VARIABLES IN THE ORIGINAL REGRESSION MODEL  *;
*  ORDER : THE ORDER OF SERIAL CORRELATION                         *;
* ================================================================ *;
* AUTHOR: WENSUI.LIU@53.COM                                        *;
********************************************************************;
data &data;set &data;
x1=lag(&var);
run;

 proc reg data=&data noprint plots=none;
 model &var=x1;
 output out=results_reg residual=r;
 run;
 
 
data _1 (drop = _i);
  set results_reg (keep = r &var);
  %do i = 1 %to &lags;
    _lag&i._r = lag&i.(r);
  %end;
  _i + 1;
  _index = _i - &lags;
  if _index > 0 then output;
run;
 

proc reg data = _last_ noprint plots=none;
  model r = &var _lag:;
  output out = _2 p = yhat;
run;
 

proc sql noprint;
create table
  _result as
select
  (select count(*) from _2) * sum(yhat ** 2) / sum(r ** 2)   as _chisq,
  1 - probchi(calculated _chisq, &lags.)                     as _p_chisq,
  &lags                                                      as _df
from
  _2;
quit;
 
title;
proc report data = _last_ spacing = 1 headline nowindows split = "*";
  column(" * Breusch-Godfrey test for serial correlation
           * H0: there is no serial correlation of any order up to &lags * "
          _chisq _df _p_chisq);
  define _chisq   / "Chi-Square" width = 20 format = 15.3;
  define _df      / "df"         width = 10;
  define _p_chisq / "P-value"    width = 20 format = 15.3;
run;
 

proc rank data=&data out=rank_data ;
 var &var;
run;
 
* Calculate the square of the differences;
data numerator;
 set rank_data;
 d=dif(&var)**2;
run;

* Calculate the sum of the squared differences;
proc means data=numerator sum noprint;
 var d;
 output out=numerator2 sum=numerator;
run;

* Calculate the empirical variance of the values;
proc means data=rank_data var noprint; 
 var &var;
 output out=denumerator var=variance;
run;

* Calculate test statistic and p-values;
data neumann;
 merge numerator2 denumerator;

 format p_value_A p_value_B p_value_C pvalue8.;

 n=_FREQ_;
 rvn=numerator/((n-1)*variance);
 z=(rvn-2)/sqrt(4/n);

 p_value_A=2*probnorm(-abs(z));
 p_value_B=1-probnorm(z);
 p_value_C=probnorm(z);
run;
 

* Output results;
proc print split='*' noobs;
 var rvn z p_value_A p_value_B p_value_C;
 label rvn='von Neuman rank statistic*'
       z='Test statistic Z*'
       p_value_A='p-value A*'
	   p_value_B='p-value B*'
	   p_value_C='p-value C*';
 title 'von Neuman Rank Test';
run;
 
 
 %mend;




%randomness_tests(data = date, var = logreturn, lags = 12);
