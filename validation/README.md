# Comparison with the survey package on random designs

`random_designs.R` simulates designs and compares every estimate and standard error with
survey. Two runs, 600 designs asked for in each; the few not used are designs too small to
estimate. Differences are relative. Standard errors that are zero up to rounding in both
packages count as equal.

These runs had no BRR or Fay weights, because they need exactly two clusters in every
stratum. The package tests cover them.

```
designs used: 585 of 600  seed: 2026 
lonely_used
   adjust   average certainty      fail    remove 
      118       111       112       119       125 
feats
           clusters frac            clusters none             clusters pop 
                      98                      176                      144 
           elements frac            elements none             elements pop 
                      39                       65                       63 
         replicates JK1        replicates JK1 mse          replicates JKn  
                       8                       13                       27 
      replicates JKn mse    replicates bootstrap  replicates bootstrap mse 
                      14                        6                        6 
                   comparisons max_rel_diff worst_design
degf                       585     0.00e+00            1
mean                      1170     1.89e-14          140
mean se                   1170     2.21e-11          371
mean deff                 1064     4.42e-11          371
domain degf               1170     0.00e+00            1
total                     1170     2.03e-14          140
total se                  1170     2.49e-14          598
ratio                     1170     4.17e-14          261
ratio se                  1170     4.87e-15          598
prop                      3408     4.34e-16           92
prop se                   3408     3.32e-15          517
by mean                   4921     6.47e-14           49
by mean se                4916     2.83e-09          194
by total                  4921     4.53e-14          182
by total se               4916     5.55e-15          517
replicate mean              74     2.50e-16          269
replicate mean se           74     6.97e-11          515
replicate total se          74     8.89e-16          214
replicate prop se          216     2.54e-15          374
replicate ratio se          74     5.37e-15          264
overall maximum: 2.83e-09 
survey 4.5  duckdb 2.0.1 

designs used: 587 of 600  seed: 7 
lonely_used
   adjust   average certainty      fail    remove 
      119       111       111       124       122 
feats
           clusters frac            clusters none             clusters pop 
                     104                      177                      129 
           elements frac            elements none             elements pop 
                      42                       84                       51 
         replicates JK1        replicates JK1 mse          replicates JKn  
                      13                       12                       14 
      replicates JKn mse    replicates bootstrap  replicates bootstrap mse 
                      18                        9                        8 
                   comparisons max_rel_diff worst_design
degf                       587     0.00e+00            1
mean                      1174     9.82e-14          578
mean se                   1174     4.15e-11          236
mean deff                 1107     8.30e-11          236
domain degf               1174     0.00e+00            1
total                     1174     5.93e-14          578
total se                  1174     1.83e-14           65
ratio                     1174     4.83e-15          352
ratio se                  1174     5.02e-15          236
prop                      3440     4.33e-16          422
prop se                   3440     1.33e-14          589
by mean                   4887     3.80e-13          335
by mean se                4876     2.86e-10          588
by total                  4887     3.37e-13          576
by total se               4876     6.64e-15          540
replicate mean              74     3.86e-16          592
replicate mean se           74     1.54e-10           62
replicate total se          74     4.95e-16           94
replicate prop se          220     4.51e-14          589
replicate ratio se          74     1.62e-15          492
overall maximum: 2.86e-10 
survey 4.5  duckdb 2.0.1 
```
