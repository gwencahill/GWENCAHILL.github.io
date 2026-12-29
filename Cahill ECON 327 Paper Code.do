
clear all
set more off
set seed 8673509

//set working directory
cd "/Users/gwendalyncahill/Desktop/STATA/ECON 327/ECON 327 Paper"
pwd

// load and format the IPUMS MEPS data
do "meps_00001.do"
describe
summarize



// 1. EXPLORE VARIABLES OF INTEREST FOR THE PAPER

sum health
tab health


sum covertype
tab covertype

sum covtypeage
tab covtypeage

preserve



// 2. DATA CLEANING
// dropping any observations that do not have the necessary values and seeing 
// total obs after

tab age
drop if age > 200 | age < 18
tab age

//histogram for summary stats
//hist age, width (5)

drop if !inlist(sex, 1, 2)

drop if ftotval > 999998
sum ftotval

//histogram for summary stats
//hist ftotval, width(20000) 

drop if  !inrange(educyr, 0, 17)

drop if  !inlist(covertype, 1, 2, 4)

drop if !inrange(health, 1, 5)

drop if hptotdis < 0

// first check of new data
sum age sex educyr ftotval health




// 3. MAKING REGRESSION VARIABLES AND DEFINING SAMPLE

// insurance dummy variables
gen private = (covertype == 1)
gen public = (covertype == 2)
label variable private "Private Coverage"
label variable public "Public-only Coverage"

// female dummy variable
gen female = (sex == 2)
label variable female "Female"

// age squared variable
gen age_sq = age^2
label variable age_sq "Age Squared"

// family Income per $10,000
gen income_10 = ftotval / 10000
label variable income_10 "Family Income ($10,000)"

// married Dummy Variable 
gen married = .
replace married = 1 if inlist(marstat, 10, 11, 12, 13)
replace married = 0 if inlist(marstat, 20, 30, 40, 50)
label variable married "Married"

//label/re-label the rest of the variables
label variable age "Age"
label variable educyr "Years of Education"
label variable health "Self-Reported Health Score"

//ensuring adult and year sample are in correct range
keep if inrange(age, 18, 85)
keep if inrange(year, 2019, 2023)

//ensuring observation are removed if they having missing values for controls
drop if missing(income_10, married, educyr)

//keep valid SAQ weights and survey-design info
keep if saqweight > 0 & !missing(saqweight)
keep if stratapld > 0 & !missing(stratapld)
keep if psupld > 0 & !missing(psupld)

//check sample size after removing all missing values
tab age

//identify individuals for study and has at least 2 obs
assert !missing(mepsid)
egen personid = group(mepsid)
isid personid year
bysort personid: gen n_obs = _N
keep if n_obs >=2

//check sample size after remquiring 2 observations
tab age

//declare panel and see final sample for study
xtset personid year
count
tab year
tab covertype
sum health age female income_10 educyr married

//see individual variation
xtsum health public private income_10 married







// 4. PREP OUTPUT AND SURVEY DESIGN
capture log close
log using "Cahill_327_Results.log", text replace
ssc install outreg2

// Count people who changed insurance type
sort personid year

by personid: gen switched = ///
    (covertype != covertype[_n-1]) if _n > 1

bysort personid: egen ever_switched = max(switched)

egen person_tag = tag(personid)

// Total people
count if person_tag == 1

// People who switched at least once
count if person_tag == 1 & ever_switched == 1

// Number and percentage who switched
tab ever_switched if person_tag == 1

//set the SAQ weight for Health variable
egen survey_psu = group(stratapld psupld)
svyset survey_psu [pweight = saqweight], strata(stratapld)





// 5. MODEL 1: UNADJUSTED POOLED OLS

svy: reg health public private
estimates store M1

lincom public - private

local difference : display %6.3f r(estimate)
local difference_se : display %6.3f r(se)

local stars ""
if r(p) < 0.10 local stars "*"
if r(p) < 0.05 local stars "**"
if r(p) < 0.01 local stars "***"

outreg2 using "Cahill_327_Results.xls", ///
    excel replace ctitle(Model 1) label se bracket dec(3) nor2 ///
    addtext(Public minus private, "`difference'`stars'", ///
            Difference SE, "[`difference_se']")

			
			

// 6. MODEL 2: ADJUSTED POOLED OLS

svy: reg health public private age age_sq female ///
    income_10 educyr married ib2019.year

estimates store M2

lincom public - private

local difference : display %6.3f r(estimate)
local difference_se : display %6.3f r(se)

local stars ""
if r(p) < 0.10 local stars "*"
if r(p) < 0.05 local stars "**"
if r(p) < 0.01 local stars "***"

outreg2 using "Cahill_327_Results.xls", ///
    excel append ctitle(Model 2) label se bracket dec(3) nor2 ///
    addtext(Public minus private, "`difference'`stars'", ///
            Difference SE, "[`difference_se']")


			
			
			
// 7. MODEL 3: INDIVIDUAL FE

xtreg health public private, fe vce(cluster personid)
estimates store M3

lincom public - private

local difference : display %6.3f r(estimate)
local difference_se : display %6.3f r(se)

local stars ""
if r(p) < 0.10 local stars "*"
if r(p) < 0.05 local stars "**"
if r(p) < 0.01 local stars "***"

outreg2 using "Cahill_327_Results.xls", ///
    excel append ctitle(Model 3) label se bracket dec(3) nor2 ///
    addtext(Public minus private, "`difference'`stars'", ///
            Difference SE, "[`difference_se']")

			
			
			
			

// 8. MODEL 4: INDIVIDUAL AND YEAR FE

xtreg health public private ib2019.year, ///
    fe vce(cluster personid)

estimates store M4

lincom public - private

local difference : display %6.3f r(estimate)
local difference_se : display %6.3f r(se)

local stars ""
if r(p) < 0.10 local stars "*"
if r(p) < 0.05 local stars "**"
if r(p) < 0.01 local stars "***"

outreg2 using "Cahill_327_Results.xls", ///
    excel append ctitle(Model 4) label se bracket dec(3) nor2 ///
    addtext(Public minus private, "`difference'`stars'", ///
            Difference SE, "[`difference_se']")

			
			
			
			
			

// 9. MODEL 5: ADJUSTED INDIVIDUAL AND YEAR FIXED EFFECTS

xtreg health public private income_10 married ///
    ib2019.year, fe vce(cluster personid)

estimates store M5

lincom public - private

local difference : display %6.3f r(estimate)
local difference_se : display %6.3f r(se)

local stars ""
if r(p) < 0.10 local stars "*"
if r(p) < 0.05 local stars "**"
if r(p) < 0.01 local stars "***"

outreg2 using "Cahill_327_Results.xls", ///
    excel append ctitle(Model 5) label se bracket dec(3) nor2 ///
    addtext(Public minus private, "`difference'`stars'", ///
            Difference SE, "[`difference_se']")
			
			
			
			
			
			

// 10. AUX REGRESSION 1: HOSPITAL DISCHARGES

log close
log using "Cahill_327_AuxResults.log", text replace

//only include people with a response with 2 obs per person
gen any_hospital = (hptotdis > 0) if !missing(hptotdis)
label variable any_hospital "Any Inpatient Hospital Discharge"
tab any_hospital
gen hospital_valid = !missing(any_hospital)
bysort personid: egen n_hospital = total(hospital_valid)

xtreg any_hospital public private income_10 married ///
    ib2019.year if hospital_valid == 1 & n_hospital >= 2, ///
    fe vce(cluster personid)

estimates store Hospital

lincom public - private

local difference : display %6.3f r(estimate)
local difference_se : display %6.3f r(se)

local stars ""
if r(p) < 0.10 local stars "*"
if r(p) < 0.05 local stars "**"
if r(p) < 0.01 local stars "***"

outreg2 using "Cahill_327_AuxResults.xls", ///
    excel replace ctitle(Hospital) label se bracket dec(3) nor2 ///
    addtext(Public minus private, "`difference'`stars'", ///
            Difference SE, "[`difference_se']")




// 11. AUX REGRESSION 2: OFFICE BASED PROVIDER VISITS			
			
gen any_office = (obtotvis > 0) if !missing(obtotvis)
label variable any_office "Any Office Based Provider Visit"
gen office_valid = !missing(any_office)
bysort personid: egen n_office= total(office_valid)

xtreg any_office public private income_10 married ///
    ib2019.year if office_valid == 1 & n_office >= 2, ///
    fe vce(cluster personid)

estimates store Office

lincom public - private

local difference : display %6.3f r(estimate)
local difference_se : display %6.3f r(se)

local stars ""
if r(p) < 0.10 local stars "*"
if r(p) < 0.05 local stars "**"
if r(p) < 0.01 local stars "***"

outreg2 using "Cahill_327_AuxResults.xls", ///
    excel append ctitle(Office Visits) label se bracket dec(3) nor2 ///
    addtext(Public minus private, "`difference'`stars'", ///
            Difference SE, "[`difference_se']")			
					

					
					
					
// 12. SUMMARY STATISTICS TABLE

// Create Excel workbook
putexcel set "Cahill_327_Summary_Statistics.xlsx", ///
    sheet("Summary statistics") replace

// Title
putexcel A1:F1, merge
putexcel A1 = ("Table 1. Summary Statistics")

// Column headings
putexcel A3 = ("Variable") ///
    B3 = ("N") ///
    C3 = ("Mean") ///
    D3 = ("Std. dev.") ///
    E3 = ("Minimum") ///
    F3 = ("Maximum")

// Write summary statistics
local row = 4

foreach variable in health public private age female ///
    income_10 educyr married any_hospital any_office {

    quietly summarize `variable'
    local description : variable label `variable'

    putexcel A`row' = ("`description'") ///
        B`row' = (r(N)) ///
        C`row' = (r(mean)) ///
        D`row' = (r(sd)) ///
        E`row' = (r(min)) ///
        F`row' = (r(max))

    local row = `row' + 1
}

// Count distinct individuals
quietly count if person_tag == 1
putexcel A14 = ("Distinct individuals") B14 = (r(N))

// Notes
putexcel A15:F15, merge
putexcel A15 = ///
    ("Notes: Statistics are unweighted. N counts person-year observations.")

putexcel A16:F16, merge
putexcel A16 = ("Binary-variable means are proportions.")
			
// TABLE FORMATTING

// Consistent font
putexcel A1:F19, font("Times New Roman", 11)

// Title and headings
putexcel A1:F1, bold
putexcel A3:F3, bold hcenter txtwrap
putexcel A3:F3, fpattern(solid, "230 230 230")

// Align variable names and numbers
putexcel A3:A15, left
putexcel B4:F15, hcenter

// Number formats
putexcel B4:B13, nformat("#,##0")
putexcel C4:D13, nformat("0.000")
putexcel E4:F13, nformat("0")
putexcel E9:F9, nformat("0.000")
putexcel B15, nformat("#,##0")

// Horizontal borders
putexcel A3:F3, border(top, thin)
putexcel A3:F3, border(bottom, thin)
putexcel A13:F13, border(bottom, thin)

// Distinct-person row
putexcel A14:B14, bold

// Notes
putexcel A17:F19, font("Times New Roman", 9) txtwrap

// Column widths
// Mata uses Stata's built-in Excel interface.
mata:
    summary_book = xl()
    summary_book.load_book("Cahill_327_Summary_Statistics.xlsx")
    summary_book.set_sheet("Summary statistics")
    summary_book.set_column_width(1, 1, 40)
    summary_book.set_column_width(2, 6, 13)
    summary_book.close_book()
end			
			
log close
restore



