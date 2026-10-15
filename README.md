# MPhil-Thesis---Manufacturing-Sector-Analysis
Analysis of firm and industry output across Pakistani cities using Census of Manufacturing Industries (CMI) data
/*===========================================================================
   PROJECT:    MPhil Thesis - Manufacturing Sector Analysis
   AUTHOR:     [Your Name]
   DATE:       2020
   PURPOSE:    Analysis of firm and industry output across Pakistani cities
               using Census of Manufacturing Industries (CMI) data
   SECTIONS:
               1. Data Preparation & Variable Generation
               2. Household Data Merging
               3. Variable Construction (Education, Income, HH Size)
               4. Regression Analysis (Wage Determinants)
===========================================================================*/


*===========================================================================
* SECTION 1: DATA PREPARATION & VARIABLE GENERATION (CMI DATA)
*===========================================================================

/*---------------------------------------------------------------------------
   Step 1: Extract city code from PROCESS_CODE
   PROCESS_CODE is a composite numeric identifier; we isolate digits
   at specific positions to identify the city of each manufacturing firm.
---------------------------------------------------------------------------*/

gen x1 = int(PROCESS_CODE / 10000)
gen x2 = int(PROCESS_CODE / 100000)
gen x3 = x2 * 10
gen city = x1 - x3

* Recode: retain only urban manufacturing centers (codes 2 and 3)
recode city (2 = 1) (3 = 1) (. = 0)
keep if city == 1

/*---------------------------------------------------------------------------
   Step 2: Extract province/city label from PROCESS_CODE
   Higher-order digits identify the district/division.
---------------------------------------------------------------------------*/

gen x4 = int(PROCESS_CODE / 10000000)

label define x4  ///
    101 "Sukkur"        ///
    142 "Peshawar"      ///
    201 "Karachi"       ///
    212 "Rawalpindi"    ///
    221 "Sargodha"      ///
    231 "Faisalabad"    ///
    241 "Gujranwala"    ///
    251 "Lahore"        ///
    272 "Multan"        ///
    291 "Bahawalpur"    ///
    333 "Hyderabad"     ///
    410 "Quetta"        ///
    611 "Islamabad"

label values x4 x4

/*---------------------------------------------------------------------------
   Step 3: Generate industry and firm output variables
   SEC5_COL10 contains a combined code; integer division separates levels.
---------------------------------------------------------------------------*/

gen industoutput = int(SEC5_COL10 / 100)   // 2-digit ISIC industry code
gen firmoutput   = int(SEC5_COL10)          // firm-level output identifier

* Filter to manufacturing industries only (ISIC Rev. 4: divisions 10-33)
keep if industoutput > 9 & industoutput < 34

* Label industry codes (ISIC Rev. 4 - Manufacturing)
label define industoutput                                        ///
    10 "Food Products Manufacture"                              ///
    11 "Beverages Manufacture"                                  ///
    12 "Tobacco Products Manufacture"                           ///
    13 "Textiles Manufacture"                                   ///
    14 "Wearing Apparel Manufacture"                            ///
    15 "Leather Products Manufacture"                           ///
    16 "Wood Products Manufacture"                              ///
    17 "Paper Products Manufacture"                             ///
    18 "Printing and Reproduction of Recorded Media"           ///
    19 "Coke and Refined Petroleum Products Manufacture"       ///
    20 "Chemicals and Chemical Products"                        ///
    21 "Basic Pharmaceutical Products"                          ///
    22 "Rubber and Plastics Products Manufacture"              ///
    23 "Other Non-Metallic Mineral Products Manufacture"       ///
    24 "Manufacture of Basic Metals"                            ///
    25 "Fabricated Metal Products"                              ///
    26 "Computer, Electronic, and Optical Products"            ///
    27 "Electrical Equipment Manufacture"                       ///
    28 "Machinery and Equipment n.e.c."                         ///
    29 "Motor Vehicles, Trailers, and Semi-Trailers"           ///
    30 "Other Transport Equipment"                              ///
    31 "Furniture Manufacture"                                  ///
    32 "Other Manufacturing"                                    ///
    33 "Repair and Installation of Machinery and Equipment"

label values industoutput industoutput

/*---------------------------------------------------------------------------
   Step 4: Weighted tabulations by industry and city
   Uses survey weights (WEIGHTS) to produce population-representative counts.
---------------------------------------------------------------------------*/

* Overall cross-tabulation: firm output by city
tab firmoutput x4 [fweight = WEIGHTS]

* Industry-specific tabulations (ISIC 10-19)
forvalues i = 10/19 {
    tab firmoutput x4 [fweight = WEIGHTS] if industoutput == `i'
}

* Targeted check: Food manufacturing in Sukkur (x4 == 101)
tab firmoutput x4 [fweight = WEIGHTS] if industoutput == 10 & x4 == 101

/*---------------------------------------------------------------------------
   Step 5: Gender analysis — average male workers by city
---------------------------------------------------------------------------*/

gen male = gender if gender == 1
egen avgmale = mean(male), by(x4)


*===========================================================================
* SECTION 2: HOUSEHOLD DATA MERGING
*===========================================================================

/*---------------------------------------------------------------------------
   Merge roster + education files (many-to-many on hhcode & idc)
   Key variables: hhcode (household code), idc (individual code)
---------------------------------------------------------------------------*/

* Open base roster file
use "Desktop/Econometrics-III-2016/roster.dta", clear

* Merge with education file
merge m:m hhcode idc using "Desktop/Econometrics-III-2016/education.dta"
drop _merge
save "roster_education.dta", replace

* Merge with employment file
merge m:m hhcode idc using "Desktop/Econometrics-III-2016/employment.dta"
drop _merge
save "roster_education_employment.dta", replace


*===========================================================================
* SECTION 3: VARIABLE CONSTRUCTION
*===========================================================================

use "Desktop/Econometrics-III-2016/roster_education_employment.dta", clear

/*---------------------------------------------------------------------------
   3a. Years of Education
   s2bq05 = reported years of schooling; recoded to standardized levels.
---------------------------------------------------------------------------*/

gen yrsedu = s2bq05
recode yrsedu (.  = 0)   ///   // missing → no education
              (11 = 12)  ///   // incomplete secondary → secondary
              (13 = 14)  ///   // incomplete intermediate → intermediate
              (15/18 = 16) /// // bachelor's range → 16 years
              (19 = 20)  ///   // incomplete postgrad → postgrad
              (20 = 0)         // miscoded → no education

/*---------------------------------------------------------------------------
   3b. Literacy
   Derived from Section 2A: Q1 (can read) and Q2 (can write).
   An individual is literate if they can read OR write.
---------------------------------------------------------------------------*/

tab s2aq01          // frequency check: can respondent read?
tab s2aq02          // frequency check: can respondent write?

gen literacy = 1 if s2aq01 == 1 | s2aq02 == 1
tab literacy, missing

* Recode missing as illiterate for individuals above age 15
recode literacy (. = 0) if age > 15

/*---------------------------------------------------------------------------
   3c. Household Income (sum of wages within household)
   Short method: collapse not required — use egen within hhcode.
---------------------------------------------------------------------------*/

rename s1bq08 wages

sort hhcode
by hhcode: egen hincm = sum(wages)    // total household wage income

/*---------------------------------------------------------------------------
   3d. Household Size (count of individuals per household)
---------------------------------------------------------------------------*/

by hhcode: egen hsize = count(idc)

/*---------------------------------------------------------------------------
   3e. Household Head Age
   Same technique as household size — replace idc with head age variable.
---------------------------------------------------------------------------*/

* by hhcode: egen hh_headage = max(age) if [head identifier condition]


*===========================================================================
* SECTION 4: REGRESSION ANALYSIS — WAGE DETERMINANTS
*===========================================================================

/*---------------------------------------------------------------------------
   Prepare regression variables
---------------------------------------------------------------------------*/

gen age2    = age * age              // quadratic age term (returns to experience)
gen lwages  = log(wages)             // log transformation to reduce skew
gen married = 1 if s1aq06 == 2      // marital status dummy
recode married (. = 0) if age > 14  // unmarried if missing and above 14

/*---------------------------------------------------------------------------
   Pre-regression diagnostics
---------------------------------------------------------------------------*/

* Summary statistics
sum wages age age2 married literacy hsize

* Check for outliers in wages
tab wages if wages > 150000

* Correlation matrix (check for multicollinearity)
corr wages age age2 married literacy hsize

/*---------------------------------------------------------------------------
   Model 1: OLS — Wages in levels
---------------------------------------------------------------------------*/

reg wages age age2 married literacy hsize

* Fitted values and scatter plot
predict yhat_levels
twoway (scatter wages age) (lfit wages age), ///
    title("Wages vs Age: Actual and Fitted") ///
    ytitle("Wages") xtitle("Age")

/*---------------------------------------------------------------------------
   Model 2: OLS — Log wages (preferred specification)
   Log transformation corrects for right-skewed wage distribution.
---------------------------------------------------------------------------*/

reg lwages age age2 literacy married hsize

predict yhat_log
predict uhat_log, residual         // residuals = actual - predicted log wages

* Residual plot: check for heteroskedasticity
graph twoway (scatter uhat_log yhat_log, yline(0)), ///
    title("Residuals vs Fitted Values") ///
    ytitle("Residuals") xtitle("Fitted Log Wages")

* Inspect high-residual observations
br hhcode wages yhat_log uhat_log if uhat_log > 20000 & wages > 0


*===========================================================================
* END OF DO FILE
*===========================================================================
