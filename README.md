# Disinformation-and-Regime-Survival.

Replication files for:

Sato, Yuko and Felix Wiebrecht. “Disinformation and Regime Survival.” Political Research Quarterly. 


The files include Rscripts to reproduce tables and figures in the article. 

The data folder contains all data including the ones used for the robustness checks. 

Please note that all findings are based on v13. of the Episodes of Regime Transformations Dataset and V-Dem data v13.

If you have questions about the code, please contact ysato@ku.edu.tr

——

R version 4.1.2 (2021-11-01)
Platform: x86_64-apple-darwin17.0 (64-bit)
Running under: macOS Ventura 13.6.6

Matrix products: default
LAPACK: /Library/Frameworks/R.framework/Versions/4.1/Resources/lib/libRlapack.dylib

locale:
[1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8

attached base packages:
[1] stats     graphics  grDevices utils     datasets  methods   base     

other attached packages:
 [1] modelr_0.1.11      vctrs_0.6.5        ggrepel_0.9.1      xtable_1.8-4      
 [5] psych_2.1.9        wbstats_1.0.4      sjPlot_2.8.10      sjmisc_2.8.9      
 [9] data.table_1.14.2  margins_0.3.26     ivreg_0.6-2        modelsummary_1.1.0
[13] jtools_2.2.1       stargazer_5.2.2    haven_2.5.2        lmtest_0.9-39     
[17] sandwich_3.0-1     zoo_1.8-12         rio_0.5.29         here_1.0.1        
[21] GJRM_0.2-6         mgcv_1.8-38        nlme_3.1-153       readxl_1.4.2      
[25] brglm_0.7.2        profileModel_0.6.1 lubridate_1.9.3    forcats_1.0.0     
[29] stringr_1.5.1      dplyr_1.1.2        purrr_1.0.1        readr_2.1.4       
[33] tidyr_1.3.0        tibble_3.2.1       ggplot2_3.4.2      tidyverse_2.0.0   

loaded via a namespace (and not attached):
  [1] backports_1.4.0     copula_1.1-1        VGAM_1.1-7          systemfonts_1.0.4  
  [5] splines_4.1.2       pspline_1.0-19      gmp_0.6-8           scam_1.2-13        
  [9] usethis_2.1.5       TH.data_1.1-0       digest_0.6.29       htmltools_0.5.5    
 [13] fansi_1.0.2         memoise_2.0.1       magrittr_2.0.3      sfsmisc_1.1-14     
 [17] remotes_2.4.2       tzdb_0.2.0          openxlsx_4.2.4      matrixStats_0.61.0 
 [21] stabledist_0.7-1    timechange_0.2.0    prettyunits_1.1.1   colorspace_2.0-2   
 [25] mitools_2.4         textshaping_0.3.6   xfun_0.28           callr_3.7.0        
 [29] crayon_1.4.2        lme4_1.1-27.1       survival_3.2-13     glue_1.6.2         
 [33] distr_2.9.1         gtable_0.3.0        emmeans_1.7.1-1     sjstats_0.18.1     
 [37] pkgbuild_1.3.0      car_3.0-12          evd_2.3-6.1         Rmpfr_0.8-9        
 [41] abind_1.4-5         scales_1.2.1        mvtnorm_1.1-3       DBI_1.2.2          
 [45] ggeffects_1.1.1     Rcpp_1.0.8          performance_0.10.0  magic_1.6-1        
 [49] tmvnsim_1.0-2       foreign_0.8-81      Formula_1.2-4       stats4_4.1.2       
 [53] prediction_0.3.14   survey_4.1-1        datawizard_0.6.3    RColorBrewer_1.1-2 
 [57] ellipsis_0.3.2      farver_2.1.0        pkgconfig_2.0.3     nnet_7.3-16        
 [61] utf8_1.2.2          tidyselect_1.2.0    rlang_1.1.1         effectsize_0.5     
 [65] cachem_1.0.6        munsell_0.5.0       cellranger_1.1.0    tools_4.1.2        
 [69] cli_3.6.1           generics_0.1.1      sjlabelled_1.1.8    devtools_2.4.3     
 [73] broom_1.0.5         fastmap_1.1.1       ragg_1.2.5          tables_0.9.10      
 [77] processx_3.5.2      fs_1.5.2            knitr_1.36          distrEx_2.9.0      
 [81] zip_2.2.0           pander_0.6.5        VineCopula_2.4.4    ismev_1.42         
 [85] compiler_4.1.2      rstudioapi_0.15.0   curl_5.0.0          testthat_3.1.1     
 [89] pcaPP_2.0-3         stringi_1.7.6       gsl_2.1-7.1         ps_1.6.0           
 [93] parameters_0.19.0   desc_1.4.0          startupmsg_0.9.6    lattice_0.20-45    
 [97] Matrix_1.5-3        nloptr_1.2.2.3      effects_4.2-0       pillar_1.9.0       
[101] lifecycle_1.0.3     trust_0.1-8         ADGofTest_0.3       estimability_1.3   
[105] insight_0.18.6      R6_2.5.1            sessioninfo_1.2.2   codetools_0.2-18   
[109] pkgload_1.2.4       boot_1.3-28         MASS_7.3-60.0.1     rprojroot_2.0.2    
[113] withr_2.5.0         mnormt_2.0.2        multcomp_1.4-18     bayestestR_0.13.0  
[117] parallel_4.1.2      hms_1.1.3           grid_4.1.2          coda_0.19-4        
[121] minqa_1.2.4         carData_3.0-4       vdemdata_13.0       numDeriv_2016.8-1.1
[125] gamlss.dist_6.0-5


