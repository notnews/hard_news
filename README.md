## Hard News: The Softening of Network Television News

Network television news is among the most frequently consumed news in the country. But there is little data on what is covered on network news. Or how the quality of network news has fared over the years. We exploit the Vanderbilt Television News Archive, the largest publicly available database of TV news, to learn about two important aspects of the production of news: geographic focus and political content. In our sample of regular ABC, CBS and NBC broadcasts, coders classified 34 of 813 segments (4.2%) as soft news in 1968–1977 and 113 of 801 (14.1%) in 2005–2019. The share classified as local rose from 2 of 68 (2.9%) in 2000 to 17 of 51 (33.3%) in 2019. These are shares of sampled segments. The denominator includes segments without an agreed label.

### Reading the figures

The original manuscript reports less than 5% soft news in 1968. Including specials gives 4 of 100. The plotted series and the regressions exclude specials, giving 4 of 45 (8.9%). All 55 specials that year were coded hard. The sample included specials through 1977 only.

The sampler favored longer recorded durations. In the full sample, the duration field exceeds three hours for 375 regular segments and 27 specials. For example, a range from 12:21:50 to 12:06:40 was recorded as 85,490 seconds. The sample percentages alone cannot establish the share of airtime.

Run `Rscript --vanilla scripts/network_sample.R` from the repository root to compare counts with and without specials from the released data. Scripts 06 and 07 regenerate the figures with tidyverse, scales, wesanderson and ggrepel. Script 09 regenerates the tables with tidyverse and texreg. The 1970–2014 table now uses the models fitted to those years. The original archive cleaning and recoding scripts require a separate `data/full_vandy.csv.zip` and assume a checkout named `notwork_news` under `githubdir`.

<p align="center">
<img src="figs/fig_prob_news_all.png" width="750">
</p>

### Data

* [Vanderbilt Broadcast TV News Archives](https://github.com/notnews/vandy_tv_news_abstracts)
* [Coding instrument](data/coding_instrument.docx)
* [Sample](data/sample_questions.csv)
* [Screenshots](data/screenshots/)
* [Gold standard coding](data/gold_standard/sample_questions_gold.csv)
* [Final data](data/final_data.csv)

### Scripts

* [Clean scraped data](scripts/01_clean_vandy.R)

* [Create Sample](scripts/02_sample_f8.R)
    - Stratified random sample by year
    - Weighted random sample by duration of the news segment

* [Recode Data](scripts/03_recode.R)

* [Assess Reliability and Quality of Data](scripts/04_quality_checks.R)

* [Summary statistics on full data set](scripts/05_data_description.R)

* [Coverage of soft news, by channel, by year, by weekday/weekend](scripts/06_soft.R)

* [Coverage of local, national, and foreign, by channel, by year, month, ](scripts/07_geo.R)

* [Coverage of topics in agg., by channel, year, etc.](scripts/08_topics.R)

* [Regression models](scripts/09_regression.R)


### Figures and Tables

* [Figures](figs/)
* [Tables](tabs/)

### Manuscript

* [Original PDF](ms/us_news.pdf) predates the corrections above and the revised tables.
* [Corrected manuscript source](ms/us_news.tex)
* [.bib](ms/us_news.bib)

### Authors

Gaurav Sood and Daniel Weitzel
