1. prepare bunmd 

-- reads in whole bunmd
-- tabulates total immigrant applications
-- filters to our countries of interest
---> euro 8: poland, russia, germany, austria, italy, greece, hungary (am i forgetting one). no netherlands
---> ireland (just for comparison)
---> japan, china (again just for ocmparison)
(we'll have a country_group variable here euro, ireland, asia)

---> cleans names using existing function

---> restricts to full cases that have mother and father's name zip5, etc.


saves .csv so rest of pipeline can be quick

2. name classification

-- build ngram dictionaries
-- build bni (british name index)
-- use this to sort
-- build djn 

saves classification so doesn't need to be run again


3. figures and tables

Figure 1: bar graph (with just 3 bars)

Figure 2: over time

4. hidden changes analysis

idea here is to get material for appendix on estimating hidden changes.
we use several methods
1. non-changers with english-classified names (but who have maternal names that were non-English)
2. ratio method ROSS
3. our old method. not exactly sure what it was.

5. regressin analysis

Open Qs. Table 1 on changers? guy's original or pnas version?
