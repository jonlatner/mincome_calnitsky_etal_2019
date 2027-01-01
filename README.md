# mincome_calnitsky_etal_2019

[![DOI:10.7910/DVN/YQDAEC](http://img.shields.io/badge/DOI-10.7910/DVN/I8QMVS.425840-B31B1B.svg)](https://doi.org/10.7910/DVN/I8QMVS)

## Introduction

Repository for the codes used for the analyses of David Calnitsky, Evelyn Forget, &amp; Jonathan Latner (2019), "Life after Work: The Impact of Basic Income on Nonemployment Activities."

All analyses in the article were conducted using Stata. 

Complete Stata codes used are in separate .do -files.  The distinct files download the data, clean it, analyze it, and reproduce various tables and graphs.

The full article can be found at: https://doi.org/10.1017/ssh.2019.35

There are two "howevers" that users should know about:

1) there was 1 coding error in do_files/02_clean.do in lines 363/364 (and in do_files/03_descriptives_table_1.do in lines 102/103):

label define uemr_cat 1 "Family", add  
label define uemr_cat 2 "Job/work conditions", add

As one can see from how uemr_cat is created (lines 298/299), it should be:

label define uemr_cat 1 "Job/work conditions", add  
label define uemr_cat 2 "Family", add

The result is that the labels "Family" and "Job/work conditions" are swapped in Table 1 and Figures 1 to 4 of the original paper, and in the text that describes them. The estimates do not change, only the two labels. For example, the 11.3 percentage point effect for women (Figure 2) is for family reasons, not job/work conditions. The do files, the files balanced.dta and unbalanced.dta in data_files, and the files in tables are corrected. The files in graphs were made before this correction and still have the swapped labels.

2) On page 13 of the paper, the effects for "any reason" by payment level (5.4, 8.1, and 9.6 percentage points) are from before one family was dropped from the sample (famnum == 15459). The correct numbers are 5.6, 8.2, and 9.7. The code and Figure 4 are not affected.

Note on versions: The do files in this repository were corrected on January 1, 2027. The Harvard Dataverse repository (https://doi.org/10.7910/DVN/I8QMVS) still has the original 02_clean.do, with the swapped labels described in 1). The other changes made here on that date are technical and do not affect the results: the path for the tables folder is set in 02_clean.do, the codebook downloads in 01_create.do can replace existing files, and the agecat label in 06_did_bal_age_figure_3.do can be defined again.
