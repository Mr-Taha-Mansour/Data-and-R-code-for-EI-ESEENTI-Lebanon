Emotional intelligence, entrepreneurial self-efficacy and entrepreneurial intention
among business students in war-affected Lebanon: data and R code
====================================================================================

Article: Beyond behaviorist models in polycrisis: how self-efficacy links emotional
intelligence to entrepreneurial intention among students in war-affected Lebanon
(submitted to Education + Training).

Authors: Taha Mansour, Faculty of Economics and Business
Administration, Lebanese University, Beirut, Lebanon.
Contact: taha.mansour@st.ul.edu.lb

FILES
-----
data.csv                     Anonymized survey data: 465 undergraduate business students,
                             six branches of the Lebanese University, collected 10-20 May 2026.
                             No names, contact details or IP addresses were collected.
analysis_code.R              Code for every analysis reported in the article
                             (also printed as Appendix S1 of the supplementary material).
EI_ESE_ENTI_verification.R   Step-by-step script that re-runs all analyses, compares 46 results
                             with the values reported in the article (PASS/CHECK), and exports
                             the tables and Figure 1.
README.txt                   This file.

HOW TO RUN
----------
1. Install R (4.3 or later) and the packages lavaan, semTools, psych and writexl.
2. Put data.csv and the two scripts in the same folder and set it as the working directory.
3. Run EI_ESE_ENTI_verification.R. It takes a few minutes because of 5,000 bootstrap resamples.
   All 46 checks should report PASS. Results were produced with lavaan 0.6-17 and reproduced
   with R 4.6.1 and lavaan 0.7-3.

CODEBOOK (data.csv)
-------------------
All items: 1 = strongly disagree ... 5 = strongly agree.

SEA1-SEA4      Self-emotional appraisal (Wong and Law Emotional Intelligence Scale, WLEIS)
OEA1-OEA4      Others' emotional appraisal (WLEIS)
UOE1-UOE4      Use of emotion (WLEIS)
ROE1-ROE4      Regulation of emotion (WLEIS)
ESE1-ESE3      Entrepreneurial self-efficacy (Schjoedt and Craig, 2017)
ENTI1-ENTI6    Entrepreneurial intention (Linan and Chen, 2009)

C1_FEB         Family entrepreneurial background: 0 = no, 1 = yes
C2_PFFR        Perceived family financial readiness to support a start-up: 0 = no, 1 = yes
C3_PEE         Prior entrepreneurship education: 0 = no, 1 = yes
C4_Year        Academic year: 1, 2, 3
C5_B2          Branch dummy, Achrafieh (1 = yes)
C5_B3          Branch dummy, Tripoli (1 = yes)
C5_B4          Branch dummy, Aley (1 = yes)
C5_B5          Branch dummy, Nabatiyeh (1 = yes)
C5_B6          Branch dummy, Rashaya (1 = yes)
               (all five dummies = 0: Hadath, the reference branch)
C6_Gender      0 = male, 1 = female
C7_Age         1 = 18-21, 2 = 22-25, 3 = 26-29, 4 = 30 or older

Global_EI      Mean of the 16 EI items
Mean_ESE       Mean of the 3 ESE items
Mean_ENTI      Mean of the 6 ENTI items

War-exposure groups used in the article: higher exposure = Hadath, Nabatiyeh and Rashaya
(n = 266); lower exposure = Tripoli, Achrafieh and Aley (n = 199).

ETHICS
------
Approved by the Scientific Committee of the Faculty of Economics and Business Administration,
Lebanese University. Participation was voluntary and anonymous; informed consent was given
on the first page of the online questionnaire.

LICENSE
-------
Creative Commons Attribution 4.0 International (CC BY 4.0).
