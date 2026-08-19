%macro sim_binom(N=,K= , rr_trt=,lambda_baseline=,op=,mar_ni=, type=,miss=,seq=, se=)/minoperator;
/* N sample size                             *
 * repeat number for simulation K            *
 * group, treatment group-categorical with values   *
 * 1-test drug group  2-active comparator drug group *
 * rr_trt recurrent event rate ratio between test drug group and active comparator drug group *
 * lambda_baseline the mean recurrent event number assuming Poisson distribution              *  
 * mar_ni non-inferiority margin of rate ratio between test drug group and active comparator drug group *
 * op-overdispersion parameter in negative binomial model *
 * type-different types of NB model assumption violations *
 * miss-different types of missing patterns *
 * seq- separate different simulation types in the files generated within the macro * 
 * se-model based or sandwich (empirical robust) standard error estimator*/
 /*generate baseline event number in the past time duration with T=1 year */
 /*assume Poisson distribution with lamda=lambda_baseline */
%do m=1 %to &K;

data baseline_&m._&seq.;
   m1=&lambda_baseline.;
    %do j= 1 %to &N/2;
      group=1;
      num_bs=rand('POISSON',m1);
	  output;
   %end;
 %do j= &N/2+1 %to &N;
      group=2;
      num_bs=rand('POISSON',m1);
	  output;
   %end;
keep num_bs; 
keep group;
 run;
 
 
data event1_&m._&seq.;
  set baseline_&m._&seq.;
   rr1=&rr_trt.;
   if group eq 1 then group_i=1;
   else if group eq 2 then group_i=0;
 m_event=exp(-0.5+0.39*num_bs+group_i*log(rr1));
lrisk=log(365.25);
%if &type. eq negbio %then %do;
 alpha=1/&op;
 beta=m_event*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma=beta*rangam(seed,alpha);
num_event=rand('POISSON',gamma);
%end;
%else %if &type. eq pois %then %do;
num_event=rand('POISSON',m_event);
%end;
%else %if &type. eq rdiff0pois %then %do;
rr11=1.0*rr1;
rr12=1.0*rr1;
num_bs1=num_bs/2;
m_event1=exp(-0.5+0.39*num_bs1+group_i*log(rr11)-LOG(2));
num_event1=rand('POISSON',m_event1);
num_bs2=num_event1;
m_event2=exp(-0.5+0.39*num_bs2+group_i*log(rr12)-LOG(2));
num_event2=rand('POISSON',m_event2);
num_event=num_event2+num_event1;
%end;
%else %if &type. eq rdiff2pois %then %do;
rr11=1.2*rr1;
rr12=0.8*rr1;
num_bs1=num_bs/2;
m_event1=exp(-0.5+0.39*num_bs1+group_i*log(rr11)-LOG(2));
num_event1=rand('POISSON',m_event1);
num_bs2=num_event1;
m_event2=exp(-0.5+0.39*num_bs2+group_i*log(rr12)-LOG(2));
num_event2=rand('POISSON',m_event2);
num_event=num_event2+num_event1;
%end;
%else %if &type. eq rdiff1pois %then %do;
rr11=0.8*rr1;
rr12=1.2*rr1;
num_bs1=num_bs/2;
m_event1=exp(-0.5+0.39*num_bs1+group_i*log(rr11)-LOG(2));
num_event1=rand('POISSON',m_event1);
num_bs2=num_event1;
m_event2=exp(-0.5+0.39*num_bs2+group_i*log(rr12)-LOG(2));
num_event2=rand('POISSON',m_event2);
num_event=num_event2+num_event1;
%end;



%else %if &type. eq gammamix3 %then %do;
 %do j=1 %to &N;
 group2=rand('BERNOULLI',0.9);
 %end;
alpha=1/&op;
rr11=rr1*0.95;
rr12=rr1*1.45;
if group2 eq 1 then do;
 m_event1=exp(-0.5+0.39*num_bs+group_i*log(rr11));
 beta1=m_event1*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma=beta1*rangam(seed,alpha);
num_event=rand('POISSON',gamma); 
end;
else if group2 eq 0 then do;
 m_event2=exp(-0.5+0.39*num_bs+group_i*log(rr12));
 beta2=m_event2*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma=beta2*rangam(seed,alpha);
num_event=rand('POISSON',gamma); 
end;
%end;
%else %if &type. eq rdiff1 %then %do;
alpha=1/&op.;
rr11=0.8*rr1;
rr12=1.2*rr1;
num_bs1=num_bs/2;
 m_event1=exp(-0.5+0.39*num_bs1+group_i*log(rr11)-LOG(2));
  beta1=m_event1*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma1=beta1*rangam(seed,alpha);
num_event1=rand('POISSON',gamma1);
num_bs2=num_event1;
 m_event2=exp(-0.5+0.39*num_bs2+group_i*log(rr12)-LOG(2));
  beta2=m_event2*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma2=beta2*rangam(seed,alpha);
num_event2=rand('POISSON',gamma2);
num_event=num_event2+num_event1;
%end;
%else %if &type. eq rdiff2 %then %do;
alpha=1/&op.;
rr11=1.2*rr1;
rr12=0.8*rr1;
num_bs1=num_bs/2;
 m_event1=exp(-0.5+0.39*num_bs1+group_i*log(rr11)-LOG(2));
  beta1=m_event1*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma1=beta1*rangam(seed,alpha);
num_event1=rand('POISSON',gamma1);
num_bs2=num_event1;
 m_event2=exp(-0.5+0.39*num_bs2+group_i*log(rr12)-LOG(2));
  beta2=m_event2*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma2=beta2*rangam(seed,alpha);
num_event2=rand('POISSON',gamma2);
num_event=num_event2+num_event1;
%end;

%else %if &type. eq rdiff0 %then %do;
alpha=1/&op.;
rr11=1.0*rr1;
rr12=1.0*rr1;
num_bs1=num_bs/2;
m_event1=exp(-0.5+0.39*num_bs1+group_i*log(rr11)-LOG(2));
beta1=m_event1*&op.;  
seed=int(100000*RAND('UNIFORM'))+15678;
gamma1=beta1*rangam(seed,alpha);
num_event1=rand('POISSON',gamma1);
num_bs2=num_event1;
 m_event2=exp(-0.5+0.39*num_bs2+group_i*log(rr12)-LOG(2));
  beta2=m_event2*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma2=beta2*rangam(seed,alpha);
num_event2=rand('POISSON',gamma2);
num_event=num_event2+num_event1;
%end;

%else %if &type. eq rdiff00 %then %do;
alpha=1/&op.;
rr11=1.0*rr1;
rr12=1.0*rr1;
rr13=1.0*rr1;
num_bs1=num_bs/2;
 m_event1=exp(-0.5+0.39*num_bs1+group_i*log(rr11));
  beta1=m_event1*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma1=beta1*rangam(seed,alpha);
num_event1=rand('POISSON',gamma1);
num_bs2=num_event1;
 m_event2=exp(-0.5+0.39*num_bs2+group_i*log(rr12));
  beta2=m_event2*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma2=beta2*rangam(seed,alpha);
num_event2=rand('POISSON',gamma2);





num_event=num_event2+num_event1;
%end;



%else %if &type. eq gammamix2 %then %do;
 %do j=1 %to &N;
 group2=rand('BERNOULLI',0.9);
 %end;
alpha=1/&op;
rr11=rr1*0.9;
rr12=rr1*1.9;
if group2 eq 1 then do;
 m_event1=exp(-0.5+0.39*num_bs+group_i*log(rr11));
 beta1=m_event1*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma=beta1*rangam(seed,alpha);
num_event=rand('POISSON',gamma); 
end;
else if group2 eq 0 then do;
 m_event2=exp(-0.5+0.39*num_bs+group_i*log(rr12));
 beta2=m_event2*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma=beta2*rangam(seed,alpha);
num_event=rand('POISSON',gamma); 
end;
%end;
%else %if &type. eq gammamix1 %then %do;
 %do j=1 %to &N;
 group2=rand('BERNOULLI',0.9);
 %end;
alpha=1/&op;
rr11=rr1*1.2;
rr12=rr1*0.8;
if group2 eq 1 then do;
 m_event1=exp(-0.5+0.39*num_bs+group_i*log(rr11));
 beta1=m_event1*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma=beta1*rangam(seed,alpha);
num_event=rand('POISSON',gamma); 
end;
else if group2 eq 0 then do;
 m_event2=exp(-0.5+0.39*num_bs+group_i*log(rr12));
 beta2=m_event2*&op.;  
  seed=int(100000*RAND('UNIFORM'))+15678;
gamma=beta2*rangam(seed,alpha);
num_event=rand('POISSON',gamma); 
end;
%end;



%else %if &type. eq poismix1 %then %do;
 %do j=1 %to &N;
 group2=rand('BERNOULLI',0.5);
 %end;
rr11=rr1*1.2;
rr12=rr1*0.8;
 if group2 eq 1 then do;
 m_event1=exp(-0.5+0.39*num_bs+group_i*log(rr11));
num_event=rand('POISSON',m_event1);
end;
else if group2 eq 0 then do;
m_event2=exp(-0.5+0.39*num_bs+group_i*log(rr12));
num_event=rand('POISSON',m_event2);
end;
%end;
%else %if &type. eq poismix2 %then %do;
 %do j=1 %to &N;
 group2=rand('BERNOULLI',0.7);
 %end;
rr11=rr1*0.9;
rr12=rr1*1.233333333;
if group2 eq 1 then do;
 m_event1=exp(-0.5+0.39*num_bs+group_i*log(rr11));
num_event=rand('POISSON',m_event1);
end;
else if group2 eq 0 then do;
  m_event2=exp(-0.5+0.39*num_bs+group_i*log(rr12));
num_event=rand('POISSON',m_event2);
end;
%end;
%else %if &type. eq poismix3 %then %do;
 %do j=1 %to &N;
 group2=rand('BERNOULLI',0.9);
 %end;
rr12=rr1*0.55;
rr11=rr1*1.05;
if group2 eq 1 then do;
 m_event1=exp(-0.5+0.39*num_bs+group_i*log(rr11));

num_event=rand('POISSON',m_event1);
end;
else if group2 eq 0 then do;
  m_event2=exp(-0.5+0.39*num_bs+group_i*log(rr12));
num_event=rand('POISSON',m_event2);
end;

%end;


%if &type. eq poismix3 or &type. eq poismix1 or &type. eq poismix3 or &type. eq gammamix1 or &type. eq gammamix2 or &type. eq gammamix3 %then %do;
keep num_event lrisk num_bs group group2;
%end;
%else %do;
keep num_event lrisk num_bs group;
%end;
 run;  


proc sort data=event1_&m._&seq.;
by group;
run;


/*P-value for superiority test need to divide by 2 */
/*Estimate and 95% CI the same */
ODS SELECT NONE;
ODS listing;
ods output Estimates=est_group_&m._&seq.; 
PROC glimmix DATA=event1_&m._&seq.
 %if &se. eq sandwich %then %do;
  EMPIRICAL
  %END;
 %else  %if &se. eq hc3 %then %do;
  EMPIRICAL=HC3
  %END;
   ;
  CLASS group;
  MODEL num_event =group num_bs
  %if &type. eq rdiff0pois or &type. eq rdiff1pois or &type. eq rdiff2pois or &type. eq pois or &type. eq poismix1 or &type. eq poismix2 or &type. eq poismix3 %then %do;
  /DIST= Poisson link=log   offset=lrisk ;*TYPE3 WALD;
  %end;
  %else %do;
       /DIST= negbin link=log   offset=lrisk ;*TYPE3 WALD;
       %end;
  lsmeans group /  cl;     
 estimate 'test-active' group 1 -1  /exp cl;      
       run;
 %if &m. eq 1 %then %do;      
 data summary_&seq.;
   set est_group_&m._&seq.;      
where label eq 'test-active';  
upper=ExpUpper;
if upper lt 1 and upper ne . then ind_sup=1;
else if upper ge 1 then ind_sup=0;
marni=&mar_ni.;
if upper < marni and upper ne . then ind_ni=1;
else if upper ge marni then ind_ni=0;
order=1;
run;
%end;
%else  %if &m. ne 1 %then %do;      
 data summary_&seq.;
   set est_group_&m._&seq. summary_&seq.;      
where label eq 'test-active';  
upper=ExpUpper;
if upper lt 1 and upper ne . then ind_sup=1;
else if upper ge 1 then ind_sup=0;
marni=&mar_ni.;
if upper < marni and upper ne . then ind_ni=1;
else if upper ge marni then ind_ni=0;
order=1;
run;
%end;
%end;
proc sql noprint;
create table summary1_&seq. as 
  select sum(ind_ni)/sum(order) as pct_ni
	,sum(ind_sup)/sum(order) as pct_sup,label 
	from summary_&seq.
	where ind_ni ne . and ind_sup ne .
	group by label;
	quit;
%mend sim_binom;

%sim_binom(N=40,K=2, rr_trt=1.1,lambda_baseline=1.31,op=0.677,mar_ni=1.15,type=gammamix1,seq=1,se=hc3);
