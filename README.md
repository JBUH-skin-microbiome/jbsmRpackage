# jbsmRpackage
JBUH Skin Microbiome Lab common R functions (phyloseq based).

## Install
```r
install.packages("devtools")
devtools::install_github("JBUH-skin-microbiome/jbsmRpackage")
library(jbsmRpackage)
```

Functions are collected from the lab analysis scripts (KitHubb/Functions_for_Microbiome 260622,
CA_HV_reseq_R, Swab_comparison) and grouped by category in `R/`.
Changes are marked `# [jbsm fix]` (error/bug fix) or `# [jbsm change]` (lab-requested change).

- Function list, sources and fixes: `docs/function_inventory.md`
- Rules for adding/changing functions: `AGENTS.md`

## Tutorial and Guide
Only for lab members
- KOR: https://www.notion.so/wait-a-minute/Protocol-Lab-packages-KOR-2e627c45489880479f86ddbae3d51403?source=copy_link
- ENG: https://www.notion.so/wait-a-minute/Protocol-Lab-packages-ENG-2e627c45489880b0b61bdcc26506aa30?source=copy_link
