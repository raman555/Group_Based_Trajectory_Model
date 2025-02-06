*****Group Based Trajectory Model
*****Stata version 17 Package: "traj"
***order: 0=intercept, 1=linear, 2=quadratic, 3=cubic
****Attrition Intention and/or actions is the outcome measured at wave 2 to wave 5
**********linear 2 groups
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(1 1) min(0) max(1)
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 
**********linear 3 groups 
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(1 1 1) min(0) max(1) 
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 
**********linear 4 groups 
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(1 1 1 1) min(0) max(1) 
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 
 
**********Quadratic 2 groups 
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(2 2) min(0) max(1)
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 
**********Quadratic 3 groups
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(2 2 2 ) min(0) max(1) 
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 
**********Quadratic 4 groups
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(2 2 2 2) min(0) max(1)
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 

***********cubic 2 groups
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(3 3) min(0) max(1)
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 
***********cubic 3 groups 
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(3 3 3) min(0) max(1)
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 
***********cubic 4 groups 
traj,  var( q2attprimoc_new q3attprimoc_new q4attprimoc_new q5attprimoc_new ) indep(time2 time3 time4 time5 ) model(logit) order(3 3 3 3) min(0) max(1) 
trajplot, xtitle(Time) xlabel( `=tm(2021m7)' `=tm(2021m12)' `=tm(2022m10)' `=tm(2024m2)', format(%tmMon_CCYY) angle(45))  ytitle(Attrition) ci 


***************Statistical Summary Table
********Note- Execute the below syntax after each traj syntax to get APP, OCC Add BIC values.
********Reference Article (https://andrewpwheeler.com/2016/10/06/group-based-trajectory-models-in-stata-some-graphs-and-fit-statistics/) 
preserve
    *updating code to drop missing assigned observations
    drop if missing(_traj_Group)
    *now lets look at the average posterior probability
	gen Mp = 0
	foreach i of varlist _traj_ProbG* {
	    replace Mp = `i' if `i' > Mp 
	}
    sort _traj_Group
    *and the odds of correct classification
    by _traj_Group: gen countG = _N
    by _traj_Group: egen groupAPP = mean(Mp)
    by _traj_Group: gen counter = _n
    gen n = groupAPP/(1 - groupAPP)
    gen p = countG/ _N
    gen d = p/(1-p)
    gen occ = n/d
    *Estimated proportion for each group
    scalar c = 0
    gen TotProb = 0
    foreach i of varlist _traj_ProbG* {
       scalar c = c + 1
       quietly summarize `i'
       replace TotProb = r(sum)/ _N if _traj_Group == c 
    }
	gen d_pp = TotProb/(1 - TotProb)
	gen occ_pp = n/d_pp
    *This displays the group number [_traj_~p], 
    *the count per group (based on the max post prob), [countG]
    *the average posterior probability for each group, [groupAPP]
    *the odds of correct classification (based on the max post prob group assignment), [occ] 
    *the odds of correct classification (based on the weighted post. prob), [occ_pp]
    *and the observed probability of groups versus the probability [p]
    *based on the posterior probabilities [TotProb]
    list _traj_Group countG groupAPP occ occ_pp p TotProb if counter == 1
    restore
******************End