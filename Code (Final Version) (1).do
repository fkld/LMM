use "/Users/chenghan/Library/CloudStorage/OneDrive-NationalUniversityofSingapore/Mark Muthiah and Friends/2 Research - Clinical & AI/1 Clinical/1 Research [Studies]/Cohort NHANES Sacropenia 40, 40-65 (Jingkai)/Others/nhanes_combined_1999_2023.dta"

rename dxdlale left_arm_lean_g
rename dxdrale right_arm_lean_g
rename dxdllle left_leg_lean_g
rename dxdrlle right_leg_lean_g

replace left_arm_lean_g = left_arm_lean_g / 1000
replace right_arm_lean_g = right_arm_lean_g / 1000
replace left_leg_lean_g = left_leg_lean_g / 1000
replace right_leg_lean_g = right_leg_lean_g / 1000

gen obesity_1 = .
replace obesity_1 = 0 if bmxbmi != . 
replace obesity_1 = 1 if bmxbmi >= 30 & bmxbmi != . & ridreth3 != 6
replace obesity_1 = 1 if bmxbmi >= 27.5 & bmxbmi != . & ridreth3 == 6

gen obesity_2 = .
replace obesity_2 = 0 if bmxwaist !=. 
replace obesity_2 = 1 if bmxwaist >= 102 & bmxwaist != . & ridreth3 != 6 & riagendr == 1
replace obesity_2 = 1 if bmxwaist >= 88 & bmxwaist != . & ridreth3 != 6 & riagendr == 2
replace obesity_2 = 1 if bmxwaist >= 90 & bmxwaist != . & ridreth3 == 6 & riagendr == 1
replace obesity_2 = 1 if bmxwaist >= 80 & bmxwaist != . & ridreth3 == 6 & riagendr == 2

gen obesity = .
replace obesity = 0 if bmxwaist !=. & bmxbmi != . 
replace obesity = 1 if obesity_1 == 1 & obesity_2 == 1
replace obesity = 1 if bmxbmi >= 40 & bmxbmi != .

gen alm_kg = .
replace alm_kg = left_arm_lean_g + left_leg_lean_g + right_arm_lean_g + right_leg_lean_g if left_arm_lean_g != . & right_arm_lean_g != . & left_leg_lean_g != . & right_leg_lean_g != .
gen almbmi = alm_kg/bmxbmi

gen sarcopenia = . 
replace sarcopenia = 0 if almbmi != .
replace sarcopenia = 1 if almbmi < 0.789 & riagendr == 1
replace sarcopenia = 1 if almbmi < 0.512 & riagendr == 2

gen mortality = .
replace mortality = 1 if inlist(ucod_leading, 1, 5, 7)              // Cardiovascular
replace mortality = 2 if ucod_leading == 2                          // Cancer
replace mortality = 3 if inlist(ucod_leading, 3, 4, 6, 8, 9, 10)    // Other causes

gen age_type = .
replace age_type = 1 if ridageyr >= 18 & ridageyr < 40
replace age_type = 2 if ridageyr >= 40 & ridageyr < 65

gen MET_Score = .
replace MET_Score = (paq605 * 8) + (pad630 * 4) + (pad645 * 4) + (pad660 * 8) + (pad675 * 5) if !missing(paq605) & !missing(pad630) & !missing(pad645) & !missing(pad660) & !missing(pad675)

gen activity_level = .
replace activity_level = 1 if MET_Score < 600 & MET_Score != .
replace activity_level = 2 if MET_Score >= 600 & MET_Score < 2400 & MET_Score != .
replace activity_level = 3 if MET_Score >= 2400 & MET_Score < 4200 & MET_Score != .
replace activity_level = 4 if MET_Score >= 4200 & MET_Score != .

**************************************************************************************************************************************************************
** Table 1: Baseline Characteristics
**************************************************************************************************************************************************************
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 

** For Young Adults
svy, subpop(if age_type == 1): proportion sarcopenia, over(income) // income 1 = 0 to 10000, income 2 = 10000 to 25000 income 3 = 25000 to 45000 income 4 = 45000 to 75000 income 5 = >75000
svy, subpop(if age_type == 1): proportion sarcopenia, over(ridreth1)
svy, subpop(if age_type == 1): proportion htn, over(sarcopenia) // 0 is non-HTN, 1 is HTN
svy, subpop(if age_type == 1): proportion diabetes, over(sarcopenia) // 0 is non diabetic, 1 is diabetic 
svy, subpop(if age_type == 1): proportion masld, over(sarcopenia) // 0 is non diabetic, 1 is diabetic 
svy, subpop(if age_type == 1): proportion smoker, over(sarcopenia)
svy, subpop(if age_type == 1): proportion hyperchol, over(sarcopenia)
svy, subpop(if age_type == 1): proportion riagendr, over(sarcopenia)
svy, subpop(if age_type == 1): proportion obesity, over(sarcopenia)

foreach var in htn diabetes masld smoker obesity hyperchol riagendr {
    di "===================="
    di "Survey-adjusted proportions for: `var'"
    svy, subpop(if age_type == 1): tab `var' sarcopenia, col 
	tab `var' sarcopenia if age_type == 1
    di "===================="
}

foreach var in ridageyr bmxbmi bmxwaist lbxpltsi hba1c lbdglusi lbdstbsi ///
               lbdldl lbdhdd lbxtc lbxtr lbxsassi lbxsatsi lbxsgtsi lbdvidms alm_kg {
    di "===================="
    di "Survey mean for: `var'"
    svy, subpop(if age_type == 1): mean `var', over(sarcopenia)
    tab sarcopenia if age_type == 1 & `var' != .
    di "Testing difference across clusters for: `var'"
    quietly svy, subpop(if age_type == 1): regress `var' i.sarcopenia
    testparm i.sarcopenia
    display "Survey-adjusted p-value = " %12.6e r(p)
}

svy, subpop(if age_type == 1): tab sarcopenia income, col 
tab income sarcopenia if age_type == 1

svy, subpop(if age_type == 1): tab ridreth1 sarcopenia, col 
tab ridreth1 sarcopenia if age_type == 1

** For Older Adults
svy, subpop(if age_type == 2): proportion sarcopenia, over(income) // income 1 = 0 to 10000, income 2 = 10000 to 25000 income 3 = 25000 to 45000 income 4 = 45000 to 75000 income 5 = >75000
svy, subpop(if age_type == 2): proportion sarcopenia, over(ridreth1)
svy, subpop(if age_type == 2): proportion htn, over(sarcopenia) // 0 is non-HTN, 1 is HTN
svy, subpop(if age_type == 2): proportion diabetes, over(sarcopenia) // 0 is non diabetic, 1 is diabetic 
svy, subpop(if age_type == 2): proportion masld, over(sarcopenia) // 0 is non diabetic, 1 is diabetic 
svy, subpop(if age_type == 2): proportion smoker, over(sarcopenia)
svy, subpop(if age_type == 2): proportion hyperchol, over(sarcopenia)
svy, subpop(if age_type == 2): proportion riagendr, over(sarcopenia)
svy, subpop(if age_type == 2): proportion obesity, over(sarcopenia)

foreach var in htn diabetes masld smoker obesity hyperchol riagendr {
    di "===================="
    di "Survey-adjusted proportions for: `var'"
    svy, subpop(if age_type == 2): tab `var' sarcopenia, col 
	tab `var' sarcopenia if age_type == 2
    di "===================="
}

foreach var in ridageyr bmxbmi bmxwaist lbxpltsi hba1c lbdglusi lbdstbsi ///
               lbdldl lbdhdd lbxtc lbxtr lbxsassi lbxsatsi lbxsgtsi lbdvidms alm_kg {
    di "===================="
    di "Survey mean for: `var'"
    svy, subpop(if age_type == 2): mean `var', over(sarcopenia)
    tab sarcopenia if age_type == 2 & `var' != .
    di "Testing difference across clusters for: `var'"
    quietly svy, subpop(if age_type == 2): regress `var' i.sarcopenia
    testparm i.sarcopenia
    display "Survey-adjusted p-value = " %12.6e r(p)
}

svy, subpop(if age_type == 2): tab sarcopenia income, col 
tab income sarcopenia if age_type == 2

svy, subpop(if age_type == 2): tab ridreth1 sarcopenia, col 
tab ridreth1 sarcopenia if age_type == 2

**************************************************************************************************************************************************************
** Table 2: Mortality Outcomes 
*************************************************************************************************************************************************************
*--------------------------------------------------
* Step 0: Prepare empty BH matrices
*--------------------------------------------------
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 
mata: 
bh_age1 = J(12,1,.)
bh_age2 = J(12,1,.)
st_matrix("bh_age1", bh_age1)
st_matrix("bh_age2", bh_age2)
end

*--------------------------------------------------
* Step 1: All-cause mortality (stcox)
*--------------------------------------------------
stset permth_int, failure(mortstat)

* ----- Age 1 -----
svy, subpop(if age_type==1): stcox i.sarcopenia
testparm i.sarcopenia
scalar p1 = r(p)

svy, subpop(if age_type==1): stcox i.sarcopenia i.ridreth1 riagendr ridageyr
testparm i.sarcopenia
scalar p2 = r(p)

svy, subpop(if age_type==1): stcox i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr
testparm i.sarcopenia
scalar p3 = r(p)

svy, subpop(if age_type==1): stcox i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr smoker
testparm i.sarcopenia
scalar p4 = r(p)

* ----- Age 2 -----
svy, subpop(if age_type==2): stcox i.sarcopenia
testparm i.sarcopenia
scalar p5 = r(p)

svy, subpop(if age_type==2): stcox i.sarcopenia i.ridreth1 riagendr ridageyr
testparm i.sarcopenia
scalar p6 = r(p)

svy, subpop(if age_type==2): stcox i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr
testparm i.sarcopenia
scalar p7 = r(p)

svy, subpop(if age_type==2): stcox i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr smoker
testparm i.sarcopenia
scalar p8 = r(p)

*--------------------------------------------------
* Step 2: CVD mortality (stcrreg)
*--------------------------------------------------
stset permth_int, failure(mortality==1)

* ----- Age 1 -----
stcrreg i.sarcopenia if age_type==1, compete(mortality=2,3)
testparm i.sarcopenia
scalar p9 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr ridageyr if age_type==1, compete(mortality=2,3)
testparm i.sarcopenia
scalar p10 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr if age_type==1, compete(mortality=2,3)
testparm i.sarcopenia
scalar p11 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr smoker if age_type==1, compete(mortality=2,3)
testparm i.sarcopenia
scalar p12 = r(p)

* ----- Age 2 -----
stcrreg i.sarcopenia if age_type==2, compete(mortality=2,3)
testparm i.sarcopenia
scalar p13 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr ridageyr if age_type==2, compete(mortality=2,3)
testparm i.sarcopenia
scalar p14 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr if age_type==2, compete(mortality=2,3)
testparm i.sarcopenia
scalar p15 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr smoker if age_type==2, compete(mortality=2,3)
testparm i.sarcopenia
scalar p16 = r(p)

*--------------------------------------------------
* Step 3: Cancer mortality (stcrreg)
*--------------------------------------------------
stset permth_int, failure(mortality==2)

* ----- Age 1 -----
stcrreg i.sarcopenia if age_type==1, compete(mortality=1,3)
testparm i.sarcopenia
scalar p17 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr ridageyr if age_type==1, compete(mortality=1,3)
testparm i.sarcopenia
scalar p18 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr if age_type==1, compete(mortality=1,3)
testparm i.sarcopenia
scalar p19 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr smoker if age_type==1, compete(mortality=1,3)
testparm i.sarcopenia
scalar p20 = r(p)

* ----- Age 2 -----
stcrreg i.sarcopenia if age_type==2, compete(mortality=1,3)
testparm i.sarcopenia
scalar p21 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr ridageyr if age_type==2, compete(mortality=1,3)
testparm i.sarcopenia
scalar p22 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr if age_type==2, compete(mortality=1,3)
testparm i.sarcopenia
scalar p23 = r(p)

stcrreg i.sarcopenia i.ridreth1 riagendr bmxbmi ridageyr smoker if age_type==2, compete(mortality=1,3)
testparm i.sarcopenia
scalar p24 = r(p)


* ---------- AGE 1 ----------
matrix pvals_age1 = (p1,p2,p3,p4,p9,p10,p11,p12,p17,p18,p19,p20)'
mata:
p = st_matrix("pvals_age1")
n = rows(p)

rank = J(n,1,1)
for (i=1; i<=n; i++) {
    r = 1
    for (j=1; j<=n; j++) {
        if (p[j,1] < p[i,1]) r++
    }
    rank[i,1] = r
}

bh = p :* n :/ rank

for (i=1; i<=n; i++) {
    if (bh[i,1] > 1) bh[i,1] = 1
}

st_matrix("bh_age1", bh)
end

* ---------- AGE 2 ----------
matrix pvals_age2 = (p5,p6,p7,p8,p13,p14,p15,p16,p21,p22,p23,p24)'
mata:
p = st_matrix("pvals_age2")
n = rows(p)

rank = J(n,1,1)
for (i=1; i<=n; i++) {
    r = 1
    for (j=1; j<=n; j++) {
        if (p[j,1] < p[i,1]) r++
    }
    rank[i,1] = r
}

bh = p :* n :/ rank

for (i=1; i<=n; i++) {
    if (bh[i,1] > 1) bh[i,1] = 1
}

st_matrix("bh_age2", bh)
end
*--------------------------------------------------
* STEP 0: Clear workspace
*--------------------------------------------------
clear
set obs 24

*--------------------------------------------------
* STEP 1: Define age, outcome, and model
*--------------------------------------------------
gen age = cond(_n<=12,1,2)

gen outcome = ""
replace outcome="All-cause" in 1/4
replace outcome="CVD"       in 5/8
replace outcome="Cancer"    in 9/12
replace outcome="All-cause" in 13/16
replace outcome="CVD"       in 17/20
replace outcome="Cancer"    in 21/24

gen model = ""
foreach i in 1 5 9 13 17 21 {
    replace model="M0" in `i'
    replace model="M1" in `=`i'+1'
    replace model="M2" in `=`i'+2'
    replace model="M3" in `=`i'+3'
}

*--------------------------------------------------
* STEP 2: Insert raw p-values
*--------------------------------------------------
gen p_raw = .

* Age 1
replace p_raw = p1  in 1
replace p_raw = p2  in 2
replace p_raw = p3  in 3
replace p_raw = p4  in 4
replace p_raw = p9  in 5
replace p_raw = p10 in 6
replace p_raw = p11 in 7
replace p_raw = p12 in 8
replace p_raw = p17 in 9
replace p_raw = p18 in 10
replace p_raw = p19 in 11
replace p_raw = p20 in 12

* Age 2
replace p_raw = p5  in 13
replace p_raw = p6  in 14
replace p_raw = p7  in 15
replace p_raw = p8  in 16
replace p_raw = p13 in 17
replace p_raw = p14 in 18
replace p_raw = p15 in 19
replace p_raw = p16 in 20
replace p_raw = p21 in 21
replace p_raw = p22 in 22
replace p_raw = p23 in 23
replace p_raw = p24 in 24

*--------------------------------------------------
* STEP 3: Drop any old BH variables
*--------------------------------------------------
capture drop p_bh p_bh2 bh1_* bh2_*

*--------------------------------------------------
* STEP 4: BH adjustment for Age 1 (manual ranking)
*--------------------------------------------------
matrix pvals_age1 = (p1,p2,p3,p4, p9,p10,p11,p12, p17,p18,p19,p20)'

mata:
p = st_matrix("pvals_age1")
n = rows(p)
rank = J(n,1,1)

for (i=1; i<=n; i++) {
    r = 1
    for (j=1; j<=n; j++) {
        if (p[j,1] < p[i,1]) r = r + 1
    }
    rank[i,1] = r
}

// BH calculation
bh = p :* n :/ rank

// cap at 1
for (i=1; i<=n; i++) if (bh[i,1] > 1) bh[i,1] = 1

st_matrix("bh_age1", bh)
end

matrix list bh_age1

*--------------------------------------------------
* STEP 5: BH adjustment for Age 2 (manual ranking)
*--------------------------------------------------
matrix pvals_age2 = (p5,p6,p7,p8, p13,p14,p15,p16, p21,p22,p23,p24)'

mata:
p = st_matrix("pvals_age2")
n = rows(p)
rank = J(n,1,1)

for (i=1; i<=n; i++) {
    r = 1
    for (j=1; j<=n; j++) {
        if (p[j,1] < p[i,1]) r = r + 1
    }
    rank[i,1] = r
}

// BH calculation
bh = p :* n :/ rank
for (i=1; i<=n; i++) if (bh[i,1] > 1) bh[i,1] = 1

st_matrix("bh_age2", bh)
end

matrix list bh_age2

* Create empty variable for all 24 observations
gen p_bh = .

* Age 1 (rows 1–12)
forvalues i=1/12 {
    replace p_bh = bh_age1[`i',1] in `i'
}

* Age 2 (rows 13–24)
forvalues i=1/12 {
    replace p_bh = bh_age2[`i',1] in `=`i'+12'
}
*--------------------------------------------------
* STEP 7: Format and list
*--------------------------------------------------
format p_raw p_bh %12.6e
sort age outcome model
list age outcome model p_raw p_bh, sepby(age outcome)
**************************************************************************************************************************************************************
** Figure 1: Prevalence of Sarcopenia between the two groups 
**************************************************************************************************************************************************************
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 

nptrend sarcopenia, group(age_type) carmitage 

svy, subpop(if age_type == 1): proportion sarcopenia, over(year) 

svy, subpop(if age_type == 2): proportion sarcopenia, over(year)

**************************************************************************************************************************************************************
** Figure 2: Prevalence of Sarcopenia based on Gender
**************************************************************************************************************************************************************
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 

nptrend sarcopenia if riagendr == 1, group(age_type) carmitage   // males
nptrend sarcopenia if riagendr == 2, group(age_type) carmitage   // females

svy, subpop(if age_type == 1): proportion sarcopenia if riagendr == 1, over(year) // young males
svy, subpop(if age_type == 1): proportion sarcopenia if riagendr == 2, over(year) // young females

svy, subpop(if age_type == 2): proportion sarcopenia if riagendr == 1, over(year) // Older males
svy, subpop(if age_type == 2): proportion sarcopenia if riagendr == 2, over(year) // Older females

**************************************************************************************************************************************************************
** Figure 3: Prevalence of Metabolic Dysfunction in Young and Older adults
**************************************************************************************************************************************************************
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 

svy, subpop(if age_type == 1 & sarcopenia == 0): proportion obesity 
svy, subpop(if age_type == 1 & sarcopenia == 1): proportion obesity
svy, subpop(if age_type == 2 & sarcopenia == 0): proportion obesity 
svy, subpop(if age_type == 2 & sarcopenia == 1): proportion obesity

svy, subpop(if age_type == 1 & sarcopenia == 0): proportion masld
svy, subpop(if age_type == 1 & sarcopenia == 1): proportion masld
svy, subpop(if age_type == 2 & sarcopenia == 0): proportion masld 
svy, subpop(if age_type == 2 & sarcopenia == 1): proportion masld

svy, subpop(if age_type == 1 & sarcopenia == 0): proportion htn
svy, subpop(if age_type == 1 & sarcopenia == 1): proportion htn
svy, subpop(if age_type == 2 & sarcopenia == 0): proportion htn
svy, subpop(if age_type == 2 & sarcopenia == 1): proportion htn

svy, subpop(if age_type == 1 & sarcopenia == 0): proportion hyperchol
svy, subpop(if age_type == 1 & sarcopenia == 1): proportion hyperchol
svy, subpop(if age_type == 2 & sarcopenia == 0): proportion hyperchol
svy, subpop(if age_type == 2 & sarcopenia == 1): proportion hyperchol

svy, subpop(if age_type == 1 & sarcopenia == 0): proportion diabetes
svy, subpop(if age_type == 1 & sarcopenia == 1): proportion diabetes
svy, subpop(if age_type == 2 & sarcopenia == 0): proportion diabetes
svy, subpop(if age_type == 2 & sarcopenia == 1): proportion diabetes

**************************************************************************************************************************************************************
** Prevalence of low muscle mass in obese patients
*************************************************************************************************************************************************************
*
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 
nptrend sarcopenia, group(age_type) carmitage 
svy, subpop(if age_type == 1): proportion sarcopenia, over(obesity) // low muscle mass for obese young adult patients
svy, subpop(if age_type == 2): proportion sarcopenia, over(obesity) // low muscle mass for obese middle-aged adult patients
svy, subpop(if age_type == 1 & obesity == 1): proportion sarcopenia, over(year) 
svy, subpop(if age_type == 2 & obesity == 1): proportion sarcopenia, over(year)

**************************************************************************************************************************************************************
** Supp Matt 1
*************************************************************************************************************************************************************
*
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 

svy, subpop(if age_type == 1 & sarcopenia == 0): proportion activity_level
svy, subpop(if age_type == 1 & sarcopenia == 1): proportion activity_level
svy, subpop(if age_type == 2 & sarcopenia == 0): proportion activity_level
svy, subpop(if age_type == 2 & sarcopenia == 1): proportion activity_level


**************************************************************************************************************************************************************
** Table 3 (Odds Ratio of metabolic disease and low muscle mass)
*************************************************************************************************************************************************************
*
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra)

svy, subpop(if age_type == 1): logistic obesity sarcopenia
test sarcopenia
scalar p1 = r(p)
svy, subpop(if age_type == 1): logistic obesity sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p2 = r(p)
svy, subpop(if age_type == 1): logistic obesity sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p3 = r(p)
svy, subpop(if age_type == 1): logistic obesity sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p4 = r(p)
* MASLD
svy, subpop(if age_type == 1): logistic masld sarcopenia
test sarcopenia
scalar p5 = r(p)
svy, subpop(if age_type == 1): logistic masld sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p6 = r(p)
svy, subpop(if age_type == 1): logistic masld sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p7 = r(p)
svy, subpop(if age_type == 1): logistic masld sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p8 = r(p)
* Hypertension
svy, subpop(if age_type == 1): logistic htn sarcopenia
test sarcopenia
scalar p9 = r(p)
svy, subpop(if age_type == 1): logistic htn sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p10 = r(p)
svy, subpop(if age_type == 1): logistic htn sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p11 = r(p)
svy, subpop(if age_type == 1): logistic htn sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p12 = r(p)
* Hypercholesterolemia
svy, subpop(if age_type == 1): logistic hyperchol sarcopenia
test sarcopenia
scalar p13 = r(p)
svy, subpop(if age_type == 1): logistic hyperchol sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p14 = r(p)
svy, subpop(if age_type == 1): logistic hyperchol sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p15 = r(p)
svy, subpop(if age_type == 1): logistic hyperchol sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p16 = r(p)
* Diabetes
svy, subpop(if age_type == 1): logistic diabetes sarcopenia
test sarcopenia
scalar p17 = r(p)
svy, subpop(if age_type == 1): logistic diabetes sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p18 = r(p)
svy, subpop(if age_type == 1): logistic diabetes sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p19 = r(p)
svy, subpop(if age_type == 1): logistic diabetes sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p20 = r(p)
preserve
clear
set obs 20

gen outcome = ""
gen p_raw = .

replace outcome = "obesity_M0"    in 1
replace outcome = "obesity_M1"    in 2
replace outcome = "obesity_M2"    in 3
replace outcome = "obesity_M3"    in 4
replace outcome = "masld_M0"      in 5
replace outcome = "masld_M1"      in 6
replace outcome = "masld_M2"      in 7
replace outcome = "masld_M3"      in 8
replace outcome = "htn_M0"        in 9
replace outcome = "htn_M1"        in 10
replace outcome = "htn_M2"        in 11
replace outcome = "htn_M3"        in 12
replace outcome = "hyperchol_M0"  in 13
replace outcome = "hyperchol_M1"  in 14
replace outcome = "hyperchol_M2"  in 15
replace outcome = "hyperchol_M3"  in 16
replace outcome = "diabetes_M0"   in 17
replace outcome = "diabetes_M1"   in 18
replace outcome = "diabetes_M2"   in 19
replace outcome = "diabetes_M3"   in 20

replace p_raw = p1   in 1
replace p_raw = p2   in 2
replace p_raw = p3   in 3
replace p_raw = p4   in 4
replace p_raw = p5   in 5
replace p_raw = p6   in 6
replace p_raw = p7   in 7
replace p_raw = p8   in 8
replace p_raw = p9   in 9
replace p_raw = p10  in 10
replace p_raw = p11  in 11
replace p_raw = p12  in 12
replace p_raw = p13  in 13
replace p_raw = p14  in 14
replace p_raw = p15  in 15
replace p_raw = p16  in 16
replace p_raw = p17  in 17
replace p_raw = p18  in 18
replace p_raw = p19  in 19
replace p_raw = p20  in 20

sort p_raw
gen rank = _n
gen m = _N
gen p_bh = p_raw * m / rank
replace p_bh = 1 if p_bh > 1

* enforce monotonicity
gsort -rank
replace p_bh = min(p_bh, p_bh[_n-1]) if _n > 1

sort outcome
list outcome p_raw p_bh, noobs
restore
svy, subpop(if age_type == 2): logistic obesity sarcopenia
test sarcopenia
scalar p1 = r(p)
svy, subpop(if age_type == 2): logistic obesity sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p2 = r(p)
svy, subpop(if age_type == 2): logistic obesity sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p3 = r(p)
svy, subpop(if age_type == 2): logistic obesity sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p4 = r(p)
* MASLD
svy, subpop(if age_type == 2): logistic masld sarcopenia
test sarcopenia
scalar p5 = r(p)
svy, subpop(if age_type == 2): logistic masld sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p6 = r(p)
svy, subpop(if age_type == 2): logistic masld sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p7 = r(p)
svy, subpop(if age_type == 2): logistic masld sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p8 = r(p)
* Hypertension
svy, subpop(if age_type == 2): logistic htn sarcopenia
test sarcopenia
scalar p9 = r(p)
svy, subpop(if age_type == 2): logistic htn sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p10 = r(p)
svy, subpop(if age_type == 2): logistic htn sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p11 = r(p)
svy, subpop(if age_type == 2): logistic htn sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p12 = r(p)
* Hypercholesterolemia
svy, subpop(if age_type == 2): logistic hyperchol sarcopenia
test sarcopenia
scalar p13 = r(p)
svy, subpop(if age_type == 2): logistic hyperchol sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p14 = r(p)
svy, subpop(if age_type == 2): logistic hyperchol sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p15 = r(p)
svy, subpop(if age_type == 2): logistic hyperchol sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p16 = r(p)
* Diabetes
svy, subpop(if age_type == 2): logistic diabetes sarcopenia
test sarcopenia
scalar p17 = r(p)
svy, subpop(if age_type == 2): logistic diabetes sarcopenia i.ridreth1 riagendr ridageyr
test sarcopenia
scalar p18 = r(p)
svy, subpop(if age_type == 2): logistic diabetes sarcopenia i.ridreth1 riagendr ridageyr bmxbmi
test sarcopenia
scalar p19 = r(p)
svy, subpop(if age_type == 2): logistic diabetes sarcopenia i.ridreth1 riagendr ridageyr bmxbmi smoker
test sarcopenia
scalar p20 = r(p)
preserve
clear
set obs 20

gen outcome = ""
gen p_raw = .

replace outcome = "obesity_M0"    in 1
replace outcome = "obesity_M1"    in 2
replace outcome = "obesity_M2"    in 3
replace outcome = "obesity_M3"    in 4
replace outcome = "masld_M0"      in 5
replace outcome = "masld_M1"      in 6
replace outcome = "masld_M2"      in 7
replace outcome = "masld_M3"      in 8
replace outcome = "htn_M0"        in 9
replace outcome = "htn_M1"        in 10
replace outcome = "htn_M2"        in 11
replace outcome = "htn_M3"        in 12
replace outcome = "hyperchol_M0"  in 13
replace outcome = "hyperchol_M1"  in 14
replace outcome = "hyperchol_M2"  in 15
replace outcome = "hyperchol_M3"  in 16
replace outcome = "diabetes_M0"   in 17
replace outcome = "diabetes_M1"   in 18
replace outcome = "diabetes_M2"   in 19
replace outcome = "diabetes_M3"   in 20

replace p_raw = p1   in 1
replace p_raw = p2   in 2
replace p_raw = p3   in 3
replace p_raw = p4   in 4
replace p_raw = p5   in 5
replace p_raw = p6   in 6
replace p_raw = p7   in 7
replace p_raw = p8   in 8
replace p_raw = p9   in 9
replace p_raw = p10  in 10
replace p_raw = p11  in 11
replace p_raw = p12  in 12
replace p_raw = p13  in 13
replace p_raw = p14  in 14
replace p_raw = p15  in 15
replace p_raw = p16  in 16
replace p_raw = p17  in 17
replace p_raw = p18  in 18
replace p_raw = p19  in 19
replace p_raw = p20  in 20

sort p_raw
gen rank = _n
gen m = _N
gen p_bh = p_raw * m / rank
replace p_bh = 1 if p_bh > 1

* enforce monotonicity
gsort -rank
replace p_bh = min(p_bh, p_bh[_n-1]) if _n > 1

sort outcome
list outcome p_raw p_bh, noobs
restore

**************************************************************************************************************************************************************
** Supp Matt 2
*************************************************************************************************************************************************************
*
sqreg almbmi year if age_type == 1 & riagendr == 1, quantiles(0.10 0.25 0.50 0.75 0.90 0.95 0.97 0.99) reps(200)
sqreg almbmi year if age_type == 1 & riagendr == 2, quantiles(0.10 0.25 0.50 0.75 0.90 0.95 0.97 0.99) reps(200)
sqreg almbmi year if age_type == 2 & riagendr == 1, quantiles(0.10 0.25 0.50 0.75 0.90 0.95 0.97 0.99) reps(200)
sqreg almbmi year if age_type == 2 & riagendr == 2, quantiles(0.10 0.25 0.50 0.75 0.90 0.95 0.97 0.99) reps(200)
**************************************************************************************************************************************************************
** Supp Matt 3
*************************************************************************************************************************************************************
*
svyset sdmvpsu [pweight=wtmec2yr], strata(sdmvstra) 

svy, subpop(if age_type == 1): mean alm_kg, over(year)
svy, subpop(if age_type == 2): mean alm_kg, over(year)

svy, subpop(if age_type == 1): mean bmxbmi, over(year)
svy, subpop(if age_type == 2): mean bmxbmi, over(year)