/* importing data set */
data vehicle;
infile datalines dsd dlm=',' truncover;
informat Date_of_Birth ddmmyy8. DisbursalDate ddmmyy8.;
format Date_of_Birth DisbursalDate date9.;
input UniqueID disbursed_amount asset_cost ltv branch_id supplier_id manufacturer_id Current_pincode_ID Date_of_Birth Employment_Type:$13. DisbursalDate State_ID Employee_code_ID MobileNo_Avl_Flag Aadhar_flag PAN_flag VoterID_flag Driving_flag Passport_flag PERFORM_CNS_SCORE PERFORM_CNS_SCORE_DESCRIPTION:$30. PRI_NO_OF_ACCTS PRI_ACTIVE_ACCTS PRI_OVERDUE_ACCTS PRI_CURRENT_BALANCE PRI_SANCTIONED_AMOUNT PRI_DISBURSED_AMOUNT SEC_NO_OF_ACCTS SEC_ACTIVE_ACCTS SEC_OVERDUE_ACCTS SEC_CURRENT_BALANCE SEC_SANCTIONED_AMOUNT SEC_DISBURSED_AMOUNT PRIMARY_INSTAL_AMT SEC_INSTAL_AMT NEW_ACCTS_IN_LAST_SIX_MONTHS DELINQUENT_ACCTS_IN_LAST_SIX_MON AVERAGE_ACCT_AGE:$12. CREDIT_HISTORY_LENGTH:$12. NO_OF_INQUIRIES loan_default;
datalines;
420000,52122,74789,76.59,9,22807,51,1403,27-08-78,Self employed,18-08-18,4,1999,1,1,1,1,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 2mon,2,0
420001,45223,79845,93.51,67,22808,45,1468,16-10-82,Salaried,23-09-18,6,1999,1,0,1,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 4mon,2,0
420002,69628,66035,83.87,67,22808,51,1571,23-03-92,Salaried,28-09-18,9,1998,1,0,1,0,0,0,608,C-Very Low Risk,4,1,0,8316,126352,223852,0,0,0,0,0,0,5232,0,0,0,3yrs 9mon,1yrs 7mon,0,0
420003,40659,64630,74.95,78,22807,45,1554,20-01-82,Self employed,23-10-18,6,1999,1,0,0,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 8mon,0,0
420004,44532,67379,73.19,9,22808,51,1552,22-09-73,Salaried,20-10-18,6,1999,1,0,1,0,0,0,598,F-Low Risk,2,1,0,34152,39712,71882,0,0,0,0,0,0,1388,0,0,0,2yrs 5mon,2yrs 0mon,1,0
420005,60178,74307,82.13,67,22808,86,1490,22-06-89,,23-09-18,9,1999,1,0,0,1,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 7mon,1,0
420006,46070,65245,86.53,9,22808,86,1496,04-01-88,Salaried,22-10-18,4,1999,1,0,1,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 10mon,2,1
420007,61306,62144,90.97,78,22808,45,1430,02-09-76,Self employed,11-10-18,4,1999,1,1,0,1,0,0,641,A-Very Low Risk,4,1,0,77264,33996,110432,0,0,0,0,0,0,2388,0,0,0,0yrs 5mon,5yrs 8mon,1,0
420008,40152,70641,93.01,9,22808,51,1583,08-01-84,Salaried,27-10-18,9,1999,1,1,0,0,0,0,597,C-Very Low Risk,4,1,1,37616,31456,212384,0,0,0,0,0,0,2000,0,0,0,3yrs 2mon,1yrs 0mon,0,0
420009,45630,71488,70.5,9,22807,51,1537,14-01-89,Salaried,04-09-18,4,1999,1,1,0,0,0,0,503,C-Very Low Risk,1,1,0,6466,8009,35037,0,0,0,0,0,0,1817,0,0,0,3yrs 11mon,0yrs 1mon,0,1
420010,66984,55245,77.06,9,22808,45,1593,09-04-78,Self employed,20-10-18,9,1999,1,0,1,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 0mon,0,1
420011,41081,78354,63.01,9,22808,86,1440,11-02-81,,13-10-18,6,1999,1,1,1,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 8mon,0,0
420012,65644,72738,73.31,67,22808,45,1495,21-08-92,Salaried,11-09-18,9,1999,1,1,0,0,0,0,381,A-Very Low Risk,1,1,0,17558,17700,45558,0,0,0,0,0,0,1208,0,0,0,3yrs 9mon,5yrs 1mon,1,1
420013,50668,67262,93.91,9,22808,45,1518,23-02-91,Salaried,28-10-18,6,1998,1,1,0,1,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 3mon,1,1
420014,61600,67312,66.27,67,22808,45,1406,28-02-91,Salaried,16-10-18,6,1999,1,0,0,1,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 1mon,2,0
420015,48190,69881,81.56,78,22808,86,1553,13-06-87,Salaried,14-08-18,6,1998,1,1,0,0,0,0,362,F-Low Risk,2,1,1,37250,99104,75998,0,0,0,0,0,0,2760,0,0,0,1yrs 2mon,5yrs 8mon,2,0
420016,54517,74217,85.16,67,22807,86,1592,07-03-88,,17-09-18,4,1999,1,1,1,0,0,0,452,A-Very Low Risk,1,1,0,757,17569,31423,0,0,0,0,0,0,1646,0,0,0,3yrs 11mon,4yrs 6mon,0,1
420017,46742,70337,80.32,9,22807,86,1584,03-07-71,,15-08-18,4,1998,1,0,1,0,0,0,629,C-Very Low Risk,2,1,0,50842,33898,18018,0,0,0,0,0,0,766,0,0,0,3yrs 11mon,4yrs 9mon,2,0
420018,45561,56475,70.97,78,22807,51,1421,04-02-78,Salaried,27-09-18,4,1999,1,1,1,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 6mon,1,1
420019,61804,69174,63.94,9,22808,45,1535,23-06-91,Salaried,25-09-18,6,1999,1,1,0,0,0,0,801,C-Very Low Risk,2,1,1,37096,70276,68900,0,0,0,0,0,0,464,0,0,0,0yrs 4mon,0yrs 10mon,1,0
420020,62234,78851,79.82,67,22807,45,1494,21-08-73,Salaried,04-10-18,4,1999,1,1,1,1,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 2mon,2,1
420021,68591,59473,61.47,9,22808,45,1578,25-09-81,Salaried,11-09-18,6,1998,1,1,1,0,0,0,701,F-Low Risk,1,1,0,8863,38674,6530,0,0,0,0,0,0,1395,0,0,0,2yrs 6mon,0yrs 1mon,2,0
420022,44799,68055,87.94,9,22807,51,1445,07-05-81,,26-09-18,4,1999,1,1,1,0,0,0,489,A-Very Low Risk,4,1,1,118772,152844,81160,0,0,0,0,0,0,5188,0,0,0,1yrs 9mon,4yrs 7mon,2,0
420023,40988,74705,66.67,9,22807,45,1597,25-11-77,,16-08-18,9,1999,1,0,0,1,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 10mon,1,1
420024,44442,70310,87.73,9,22807,45,1492,20-04-86,Self employed,03-09-18,9,1998,1,1,1,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 2mon,0,0
420025,62905,79800,67.73,78,22807,45,1504,03-04-92,Self employed,06-09-18,6,1999,1,0,1,0,0,0,334,I-Medium Risk,3,1,1,48072,59895,4593,0,0,0,0,0,0,2853,0,0,0,0yrs 3mon,3yrs 7mon,2,0
420026,63582,63409,72.84,78,22808,51,1492,20-07-77,Salaried,01-08-18,6,1999,1,0,1,1,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 2mon,2,0
420027,44563,58606,81.3,78,22808,45,1415,27-01-82,Salaried,15-09-18,6,1998,1,0,0,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 3mon,0,1
420028,66458,78844,70.18,78,22808,86,1463,18-05-70,Salaried,27-09-18,9,1999,1,1,0,0,0,0,468,F-Low Risk,1,1,1,14266,5857,38814,0,0,0,0,0,0,1264,0,0,0,0yrs 9mon,0yrs 0mon,0,1
420029,56483,56199,76.86,67,22808,45,1593,16-06-85,Self employed,12-10-18,4,1999,1,1,1,0,0,0,0,No Bureau History Available,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0yrs 0mon,0yrs 1mon,2,0
;
run;

/*dropping variables with no predictive ability through judgemental approach */


/*processing AVERAGE_ACCT_AGE CREDIT_HISTORY_LENGTH into numeric inputs as months and Date of birth into Age*/

data vehicle1;
set vehicle;
month = substr(AVERAGE_ACCT_AGE,index(AVERAGE_ACCT_AGE,'m')-2,2);
year = substr(AVERAGE_ACCT_AGE,1,1);
Ave_Acc_Age = year*12 + month;

month1 = substr(CREDIT_HISTORY_LENGTH ,index(CREDIT_HISTORY_LENGTH ,'m')-2,2);
year1 = substr(CREDIT_HISTORY_LENGTH ,1,1);
Cre_His_Len = year1*12 + month1;

Age = year(DisbursalDate)-  year(Date_of_Birth);

drop AVERAGE_ACCT_AGE CREDIT_HISTORY_LENGTH month month1 year year1 Date_of_Birth;
run;




data vehicle2;
set vehicle1  ;
drop UniqueID branch_id  Current_pincode_ID Employee_code_ID DisbursalDate;
run;


proc print data = vehicle2 (obs=10);
run;
/*defining variables into numeric, categorical-ordinal binary*/

%let num = disbursed_amount asset_cost ltv Age PERFORM_CNS_SCORE PRI_NO_OF_ACCTS PRI_ACTIVE_ACCTS PRI_OVERDUE_ACCTS PRI_CURRENT_BALANCE PRI_SANCTIONED_AMOUNT PRI_DISBURSED_AMOUNT SEC_NO_OF_ACCTS SEC_ACTIVE_ACCTS SEC_OVERDUE_ACCTS SEC_CURRENT_BALANCE SEC_SANCTIONED_AMOUNT SEC_DISBURSED_AMOUNT PRIMARY_INSTAL_AMT SEC_INSTAL_AMT NEW_ACCTS_IN_LAST_SIX_MONTHS DELINQUENT_ACCTS_IN_LAST_SIX_MON Ave_Acc_Age Cre_His_Len NO_OF_INQUIRIES ;
%let category = Employment_Type  State_ID PERFORM_CNS_SCORE_DESCRIPTION;
%let binary =  Aadhar_flag PAN_flag VoterID_flag Driving_flag Passport_flag MobileNo_Avl_Flag ;

/* checking for missing variables */
proc means data = vehicle2 n nmiss min max mean median;
var &num;
run; 

proc freq data = vehicle2;
tables &category &binary;
run;

proc freq data = vehicle2;
tables loan_default;
run;

proc freq data = vehicle2;
tables supplier_id;
run;


/* imputing missing values for employment type and dropping mobile vlag since it is one for each one */
data vehicle3;
set vehicle2;
if Employment_Type =  "" then Employment_Type = "Missing";
if Employment_Type =  "Salaried" then Employ_Sal = 1;
else Employ_Sal = 0;
if Employment_Type =  "Self employed" then Employ_Self = 1;
else Employ_Self = 0;
if Employment_Type =  "Missing" then Employ_Mis = 1;
else Employ_Mis= 0;
run;

PROC UNIVARIATE DATA = vehicle3;
var PERFORM_CNS_SCORE ;
HISTOGRAM PERFORM_CNS_SCORE  / NORMAL;
RUN;
proc univariate data =  vehicle3;
var PERFORM_CNS_SCORE ;
where PERFORM_CNS_SCORE >= 300;
run;



/*from the data we can see the lowest score is 300 so all accounts that have scores less than this will
data*/
data vehicle4;
set vehicle3;
if PERFORM_CNS_SCORE < 300then Cns_Score = 400;
if PERFORM_CNS_SCORE < 300then Cred_Hist = 0;
else Cred_hist = 1;
if PERFORM_CNS_SCORE >= 300 then Cns_Score = PERFORM_CNS_SCORE ;
run;

proc freq data = vehicle4;
tables &category &binary;
run;

proc means data = vehicle4 n nmiss min max mean median;
var &num Cns_Score;
run; 



