S-PLUS : Copyright (c) 1988, 2001 Insightful Corp.
S : Copyright Lucent Technologies, Inc.
Professional Edition Version 6.0.2 Release 1 for Microsoft Windows : 200
1 
Working data will be in C:\Program Files\Insightful\splus6\users\rs62172
 
> describe(ce)
Problem: Couldn't find a function definition for "describe" 
Use traceback() to see the call stack
> page(ce)
> page(summary(ce))
> densityplot(RUnit ~ Mean, ce)
Problem in densityplot(RUnit ~ Mean, ce): formula should be in the form of ~x|g1*g2*... 
Use traceback() to see the call stack
> densityplot(~Mean | RUnit, ce)
> densityplot(~Mean | RUnit*Speed, ce)
> densityplot(~Var | RUnit*Speed, ce)
> xyplot(Var~Mean | RUnit*Speed, ce)
> xyplot(log(Var)~Mean | RUnit*Speed, ce)
> xyplot(log(Var)~log(Mean) | RUnit*Speed, ce)
> 

S-PLUS : Copyright (c) 1988, 2001 Insightful Corp.
S : Copyright Lucent Technologies, Inc.
Professional Edition Version 6.0.2 Release 1 for Microsoft Windows : 200
1 
Working data will be in C:\Program Files\Insightful\splus6\users\rs62172
 
> xyplot(log(Var)~log(Mean) | RUnit*Speed, ce)
> plot.ce_function(){}
> plot.ce_edit(plot.ce)
> plot.ce()
Problem in plot.ce(): Object "Var" not found 
Use traceback() to see the call stack
> plot.ce_edit(plot.ce)
> plot.ce()
Problem in .C("loess_raw",: span too small.  fewer data values than degrees of freedom., while calling subroutine loess_raw 
Use traceback() to see the call stack
> plot.ce_edit(plot.ce)
> plot.ce()
Problem in .C("loess_raw",: span too small.  fewer data values than degrees of freedom., while calling subroutine loess_raw 
Use traceback() to see the call stack
> plot.ce_edit(plot.ce)
> plot.ce()
Problem in .C("loess_raw",: span too small.  fewer data values than degrees of freedom., while calling subroutine loess_raw 
Use traceback() to see the call stack
> plot.ce_edit(plot.ce)
> plot.ce()
Problem in .C("loess_raw",: span too small.  fewer data values than degrees of freedom., while calling subroutine loess_raw 
Use traceback() to see the call stack
> plot.ce_edit(plot.ce)
> plot.ce()
Problem in .C("loess_raw",: span too small.  fewer data values than degrees of freedom., while calling subroutine loess_raw 
Use traceback() to see the call stack
> plot.ce_edit(plot.ce)
> plot.ce()
Problem in .C("loess_raw",: span too small.  fewer data values than degrees of freedom., while calling subroutine loess_raw 
Use traceback() to see the call stack
> plot.ce_edit(plot.ce)
> plot.ce()
> plot.ce_edit(plot.ce)
> plot.ce()
> plot.ce.line_plot.ce
> plot.ce.lo_plot.ce
> plot.ce.lo_edit(plot.ce.lo)
> plot.ce.lo()
Problem in .C("loess_raw",: span too small.  fewer data values than degrees of freedom., while calling subroutine loess_raw 
Use traceback() to see the call stack
> xyplot(fit2~fit1 | RUnit*Speed, ce)
> xyplot(resid2~resid1 | RUnit*Speed, ce)
Problem in eval(expr[[1]], data): Object "resid2" not found 
Use traceback() to see the call stack
> names(ce)
 [1] "Plot"       "Speed"      "TeethDr"    "TeethDn"    "Drill"      "MtrSpr"     "RUnit"      "Meter"      "Cells"      "Vac"       
[11] "DType"      "Mean"       "Var"        "fit1"       "fit2"       "residuals1" "residuals2"
> xyplot(residuals2~residuals1 | RUnit*Speed, ce)
> ce
     Plot Speed TeethDr TeethDn Drill MtrSpr RUnit Meter Cells Vac DType Mean  Var       fit1      fit2    residuals1   residuals2 
 1 C50103   5.0      29      25    19   28.0    BW   Vac    40  18  Pneu 0.45 0.03 -0.3965337 -1.885097 -0.4019739498 -1.621461107
 2 C61404   7.5      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.63 0.04 -0.3988262 -2.417216 -0.0632092637 -0.801659727
 3 C60701   5.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.56 0.04 -0.4765767 -2.376300 -0.1032418012 -0.842575850
 4 C51404   7.5      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.61 0.05 -0.3988262 -2.417216 -0.0954701259 -0.578516175
 5  C6084   7.5      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.64 0.05 -0.3988262 -2.417216 -0.0474609067 -0.578516175
 6  C6071   5.0      24      26    15   36.0   CNH   Vac    48  22  Mech 0.79 0.05 -0.2092528 -2.262356 -0.0264695137 -0.733376762
 7 C51301   5.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.60 0.06 -0.4765767 -2.376300 -0.0342489297 -0.437110742
 8 C50704   5.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.67 0.06 -0.4036013 -2.567441  0.0031237648 -0.245969807
 9  C5023   7.5      29      25    19   28.0    BW   Vac    40  18  Pneu 0.56 0.06 -0.3917586 -1.734872 -0.1880598843 -1.078538739
10 C61304   5.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.64 0.06 -0.4036013 -2.567441 -0.0426857713 -0.245969807
11 C50804   7.5      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.69 0.06 -0.3988262 -2.417216  0.0277625145 -0.396194619
12 C50101   5.0      29      25    19   28.0   MEP   Vac    40  18  Pneu 0.49 0.07 -0.4765767 -2.376300 -0.2367731938 -0.282960062
13 C40703   5.0      24      26    19   28.0    BW   Vac    40  16  Pneu 0.61 0.07 -0.3965337 -1.885097 -0.0977625754 -0.774163247
14 C60101   5.0      29      25    19   28.0   MEP   Vac    40  18  Pneu 0.47 0.07 -0.4765767 -2.376300 -0.2784458902 -0.282960062
15 C60205   7.5      29      25    19   28.0   LDM   Vac    40  18  Pneu 0.54 0.07 -0.2138918 -1.423329 -0.4022943137 -1.235931228
16 C50303   9.0      29      25    19   28.0    BW   Vac    40  18  Pneu 0.52 0.07 -0.3888935 -1.644737 -0.2650329378 -1.014522946
17 C50801   7.5      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.61 0.07 -0.4718016 -2.226075 -0.0224947632 -0.433184874
18 C50703   5.0      24      26    19   28.0    BW   Vac    40  18  Pneu 0.63 0.07 -0.3965337 -1.885097 -0.0655017132 -0.774163247
19  C6074   5.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.62 0.07 -0.4036013 -2.567441 -0.0744344696 -0.091819127
20 C40701   5.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.59 0.07 -0.4765767 -2.376300 -0.0510560480 -0.282960062
21  C5031   9.0      29      25    19   28.0   MEP   Vac    40  18  Pneu 0.48 0.08 -0.4689365 -2.135940 -0.2650326978 -0.389788368
22  C6094   9.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.64 0.08 -0.3959611 -2.327081 -0.0503259880 -0.198647433
23 C50701   5.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.63 0.08 -0.4765767 -2.376300  0.0145412345 -0.149428669
24 C51501   9.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.60 0.08 -0.4689365 -2.135940 -0.0418891465 -0.389788368
25  C5083   7.5      24      26    19   28.0    BW   Vac    40  18  Pneu 0.64 0.08 -0.3917586 -1.734872 -0.0545284917 -0.790856666
26 C50105   5.0      29      25    19    5.6   LDM Press     8  22  Pneu 0.55 0.08 -0.2186670 -1.573554 -0.3791700396 -0.952175023
27 C51502   9.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.61 0.08 -0.3685988 -1.655687 -0.1256974901 -0.870041435
28 C50201   7.5      29      25    19   28.0   MEP   Vac    40  18  Pneu 0.49 0.08 -0.4718016 -2.226075 -0.2415483293 -0.299653481
29 C51402   7.5      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.62 0.08 -0.3714639 -1.745822 -0.1065718879 -0.779906547
30 C60201   7.5      29      25    19   28.0   MEP   Vac    40  18  Pneu 0.48 0.08 -0.4718016 -2.226075 -0.2621676165 -0.299653481
31 C30701   5.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.60 0.09 -0.4765767 -2.376300 -0.0342489297 -0.031645633
32 C60301   9.0      29      25    19   28.0   MEP   Vac    40  18  Pneu 0.46 0.09 -0.4689365 -2.135940 -0.3075923122 -0.272005332
33 C51401   7.5      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.62 0.09 -0.4718016 -2.226075 -0.0062342424 -0.181870445
34 C50706   5.0      24      26    15   36.0   CNH   Vac    48  22  Mech 0.79 0.09 -0.2092528 -2.262356 -0.0264695137 -0.145590097
35  C5025   7.5      29      25    19    5.6   LDM Press     8  22  Pneu 0.53 0.09 -0.2138918 -1.423329 -0.4209864467 -0.984616800
36 C51304   5.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.70 0.09 -0.4036013 -2.567441  0.0469263874  0.159495301
37 C61301   5.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.60 0.09 -0.4765767 -2.376300 -0.0342489297 -0.031645633
     Plot Speed TeethDr TeethDn Drill MtrSpr RUnit Meter Cells Vac DType Mean  Var       fit1      fit2    residuals1   residuals2 
38 C40801   7.5      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.61 0.10 -0.4718016 -2.226075 -0.0224947632 -0.076509930
39 C50704   5.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.74 0.10 -0.4036013 -2.567441  0.1024962386  0.264855817
40 C50804   7.5      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.67 0.10 -0.3988262 -2.417216 -0.0016513707  0.114631005
41 C40706   5.0      24      26    15   36.0   CNH   Vac    48  22  Mech 0.79 0.10 -0.2092528 -2.262356 -0.0264695137 -0.040229581
42 C60906   9.0      24      26    15   36.0   CNH   Vac    48  22  Mech 0.79 0.10 -0.2016126 -2.021996 -0.0341097304 -0.280589280
43  C5035   9.0      29      25    19    5.6   LDM Press     8  22  Pneu 0.55 0.10 -0.2110267 -1.333194 -0.3868102563 -0.969391171
44 C60401   5.0      16      24    19   28.0   MEP   Vac    40  18  Pneu 0.84 0.10 -0.4765767 -2.376300  0.3022233069  0.073714882
45 C30706   5.0      24      26    15   36.0   CNH   Vac    48  22  Mech 0.89 0.11 -0.2092528 -2.262356  0.0927190036  0.055080599
46 C60305   9.0      29      25    19   28.0   LDM   Vac    40  18  Pneu 0.63 0.11 -0.2110267 -1.333194 -0.2510087151 -0.874080991
47 C60105   5.0      29      25    19   28.0   LDM   Vac    40  18  Pneu 0.62 0.11 -0.2186670 -1.573554 -0.2593688397 -0.633721292
48 C30704   5.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.72 0.11 -0.4036013 -2.567441  0.0750972644  0.360165997
49 C61504   9.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.66 0.11 -0.3959611 -2.327081 -0.0195543294  0.119806298
50 C30703   5.0      24      26    19   28.0    BW   Vac    40  18  Pneu 0.67 0.12 -0.3965337 -1.885097 -0.0039438202 -0.235166746
51 C50806   7.5      24      26    15   36.0   CNH   Vac    48  22  Mech 0.81 0.12 -0.2044777 -2.112131 -0.0062433469 -0.008132836
52 C61401   7.5      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.64 0.12 -0.4718016 -2.226075  0.0255144560  0.105811627
53  C5091   9.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.61 0.12 -0.4689365 -2.135940 -0.0253598445  0.015676740
54 C60203   7.5      29      25    19   28.0    BW   Vac    40  18  Pneu 0.50 0.12 -0.3917586 -1.734872 -0.3013885696 -0.385391558
55 C61402   7.5      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.67 0.13 -0.3714639 -1.745822 -0.0290136536 -0.294398732
56 C60303   9.0      29      25    19   28.0    BW   Vac    40  18  Pneu 0.55 0.13 -0.3888935 -1.644737 -0.2089434711 -0.395483738
57 C50501   7.5      16      24    19   28.0   MEP   Vac    40  18  Pneu 0.85 0.13 -0.4718016 -2.226075  0.3092826291  0.185854335
58 C40903   9.0      24      26    19   28.0    BW   Vac    40  16  Pneu 0.68 0.13 -0.3888935 -1.644737  0.0032310488 -0.395483738
59 C61501   9.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.59 0.13 -0.4689365 -2.135940 -0.0586962648  0.095719448
60 C60901   9.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.57 0.15 -0.4689365 -2.135940 -0.0931824409  0.238820291
61 C40702   5.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.68 0.15 -0.3762390 -1.896047 -0.0094234323 -0.001073076
62 C40802   7.5      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.67 0.16 -0.3714639 -1.745822 -0.0290136536 -0.086759367
63  C6082   7.5      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.66 0.16 -0.3714639 -1.745822 -0.0440515310 -0.086759367
64  C6075   5.0      24      26    19   28.0   LDM   Vac    40  18  Pneu 0.70 0.16 -0.2186670 -1.573554 -0.1380079827 -0.259027843
65  C5094   9.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.74 0.16 -0.3959611 -2.327081  0.0948560218  0.494499747
66 C40905   9.0      24      26    19    5.6   LDM Press     8  22  Pneu 0.77 0.17 -0.2110267 -1.333194 -0.0503380197 -0.438762920
67 C60806   7.5      24      26    15   36.0   CNH   Vac    48  22  Mech 0.82 0.17 -0.2044777 -2.112131  0.0060267457  0.340173858
68 C50401   5.0      16      24    19   28.0   MEP   Vac    40  18  Pneu 0.90 0.17 -0.4765767 -2.376300  0.3712161784  0.604343133
69  C6001   9.0      16      24    19   28.0   MEP   Vac    40  18  Pneu 0.93 0.18 -0.4689365 -2.135940  0.3963657845  0.421141848
70 C51302   5.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.73 0.18 -0.3762390 -1.896047  0.0615283036  0.181248481
71 C60103   5.0      29      25    19   28.0    BW   Vac    40  18  Pneu 0.53 0.18 -0.3965337 -1.885097 -0.2383445260  0.170298362
72 C50802   7.5      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.69 0.18 -0.3714639 -1.745822  0.0004002316  0.031023669
73 C61502   9.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.69 0.18 -0.3685988 -1.655687 -0.0024648497 -0.059111218
74 C50601   9.0      16      24    19   28.0   MEP   Vac    40  18  Pneu 0.88 0.18 -0.4689365 -2.135940  0.3411031058  0.421141848
      Plot Speed TeethDr TeethDn Drill MtrSpr RUnit Meter Cells Vac DType Mean  Var       fit1      fit2    residuals1   residuals2 
 75  C6073   5.0      24      26    19   28.0    BW   Vac    40  18  Pneu 0.62 0.18 -0.3965337 -1.885097 -0.0815020545  0.170298362
 76 C60902   9.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.66 0.19 -0.3685988 -1.655687 -0.0469166122 -0.005043997
 77 C60906   9.0      24      26    15   36.0   CNH   Vac    48  22  Mech 0.84 0.19 -0.2016126 -2.021996  0.0272592160  0.361264606
 78 C40806   7.5      24      26    15   36.0   CNH   Vac    48  22  Mech 0.81 0.19 -0.2044777 -2.112131 -0.0062433469  0.451399493
 79 C30702   5.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.67 0.20 -0.3762390 -1.896047 -0.0242385181  0.286608996
 80  C6095   9.0      24      26    19   28.0   LDM   Vac    40  18  Pneu 0.75 0.20 -0.2110267 -1.333194 -0.0766553280 -0.276243990
 81 C60501   7.5      16      24    19   28.0   MEP   Vac    40  18  Pneu 0.83 0.21 -0.4718016 -2.226075  0.2854719804  0.665427415
 82  C6072   5.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.69 0.21 -0.3762390 -1.896047  0.0051753671  0.335399161
 83 C50904   9.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.74 0.21 -0.3959611 -2.327081  0.0948560218  0.766433463
 84 C50702   5.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.83 0.22 -0.3762390 -1.896047  0.1899094703  0.381919176
 85 C51504   9.0      24      26    19   28.0   WBA   Vac    40  18  Pneu 0.64 0.23 -0.3959611 -2.327081 -0.0503259880  0.857405241
 86 C60605   9.0      16      24    19   28.0   LDM   Vac    40  18  Pneu 1.01 0.23 -0.2110267 -1.333194  0.2209770753 -0.136482048
 87 C40803   7.5      24      26    19   28.0    BW   Vac    40  16  Pneu 0.66 0.23 -0.3917586 -1.734872 -0.0237568330  0.265196008
 88  C5092   9.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.81 0.24 -0.3685988 -1.655687  0.1578778004  0.228570854
 89 C40805   7.5      24      26    19    5.6   LDM Press     8  22  Pneu 0.92 0.24 -0.2138918 -1.423329  0.1305102168 -0.003787547
 90 C40901   9.0      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.70 0.24 -0.4689365 -2.135940  0.1122615334  0.708823921
 91 C40902   9.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.70 0.24 -0.3685988 -1.655687  0.0119238878  0.228570854
 92 C60903   9.0      24      26    19   28.0    BW   Vac    40  18  Pneu 0.74 0.25 -0.3888935 -1.644737  0.0877884369  0.258442730
 93  C6055   7.5      16      24    19   28.0   LDM   Vac    40  18  Pneu 0.93 0.25 -0.2138918 -1.423329  0.1413211329  0.037034448
 94 C50705   5.0      24      26    19    5.6   LDM Press     8  22  Pneu 0.83 0.25 -0.2186670 -1.573554  0.0323373830  0.187259260
 95 C61302   5.0      24      26    19   28.0   GWC   Vac    40  18  Pneu 0.68 0.25 -0.3762390 -1.896047 -0.0094234323  0.509752548
 96  C6083   7.5      24      26    19   28.0    BW   Vac    40  18  Pneu 0.70 0.27 -0.3917586 -1.734872  0.0350836670  0.425538658
 97 C50603   9.0      16      24    19   28.0    BW   Vac    40  18  Pneu 0.91 0.27 -0.3888935 -1.644737  0.2945828502  0.335403771
 98  C6085   7.5      24      26    19   28.0   LDM   Vac    40  18  Pneu 0.85 0.28 -0.2138918 -1.423329  0.0513728962  0.150363133
 99  C5093   9.0      24      26    19   28.0    BW   Vac    40  18  Pneu 0.74 0.29 -0.3888935 -1.644737  0.0877884369  0.406862735
100 C40705   5.0      24      26    19    5.6   LDM Press     8  22  Pneu 0.94 0.32 -0.2186670 -1.573554  0.1567915575  0.434119338
101  C6081   7.5      24      26    19   28.0   MEP   Vac    40  18  Pneu 0.60 0.34 -0.4718016 -2.226075 -0.0390240652  1.147265502
102 C60405   5.0      16      24    19   28.0   LDM   Vac    40  18  Pneu 0.89 0.36 -0.2186670 -1.573554  0.1021331449  0.551902373
103  C6053   7.5      16      24    19   28.0    BW   Vac    40  18  Pneu 0.91 0.39 -0.3917586 -1.734872  0.2974479315  0.793263438
104  C5053   7.5      16      24    19   28.0    BW   Vac    40  18  Pneu 0.98 0.41 -0.3917586 -1.734872  0.3715559036  0.843273859
105 C50403   5.0      16      24    19   28.0    BW   Vac    40  18  Pneu 0.97 0.42 -0.3965337 -1.885097  0.3660745389  1.017596222
106 C50605   9.0      16      24    19   28.0   LDM Press    40  22  Pneu 1.08 0.50 -0.2110267 -1.333194  0.2879877856  0.640046741
107  C5085   7.5      24      26    19    5.6   LDM Press     8  22  Pneu 0.86 0.50 -0.2138918 -1.423329  0.0630689360  0.730181629
108 C50905   9.0      24      26    19    5.6   LDM Press     8  22  Pneu 1.07 0.52 -0.2110267 -1.333194  0.2786853929  0.679267455
109 C50505   7.5      16      24    19   28.0   LDM Press    40  22  Pneu 0.99 0.54 -0.2138918 -1.423329  0.2038414899  0.807142670
110 C30705   5.0      24      26    19   28.0   LDM   Vac    40  18  Pneu 1.07 0.59 -0.2186670 -1.573554  0.2863256097  1.045920879
111 C60603   9.0      16      24    19   28.0    BW   Vac    40  18  Pneu 0.79 0.59 -0.3888935 -1.644737  0.1531711961  1.117104349
      Plot Speed TeethDr TeethDn Drill MtrSpr RUnit Meter Cells Vac DType Mean  Var       fit1      fit2    residuals1   residuals2 
112 C60403   5.0      16      24    19   28.0    BW   Vac    40  18  Pneu 0.85 0.80 -0.3965337 -1.885097  0.2340148169  1.661953239
113 C50405   5.0      16      24    19   28.0   LDM Press    40  22  Pneu 1.21 0.93 -0.2186670 -1.573554  0.4092873208  1.500982928
> ce$LDM_rep(0,length(ce$RUnit))
> ce$LDM[ce$RUnit=="LDM"]_1
> table(ce$RUnit, ce$LDM)
     0  1 
 BW 22  0
CNH  9  0
GWC 16  0
LDM  0 22
MEP 28  0
WBA 16  0
> ce$BW_rep(0,length(ce$RUnit))
> ce$CNH_rep(0,length(ce$RUnit))
> ce$GWC_rep(0,length(ce$RUnit))
> ce$MEP_rep(0,length(ce$RUnit))
> ce$WBA_rep(0,length(ce$RUnit))
> ce$BW[ce$RUnit=="BW"]_1
> ce$CNH[ce$RUnit=="CNH"]_1
> ce$GWC[ce$RUnit=="GWC"]_1
> ce$MEP[ce$RUnit=="MEP"]_1
> ce$WBA[ce$RUnit=="WBA"]_1
> xyplot(fit2~fit1 | RUnit*Speed, ce)
Problem in abs(x): needed atomic data, got an object of class "list" 
Use traceback() to see the call stack
> names(ce)
 [1] "Plot"       "Speed"      "TeethDr"    "TeethDn"    "Drill"      "MtrSpr"     "RUnit"      "Meter"      "Cells"      "Vac"       
[11] "DType"      "Mean"       "Var"        "fit1"       "fit2"       "residuals1" "residuals2" "LDM"        "BW"         "CNH"       
[21] "GWC"        "MEP"        "WBA"        "fit1"       "fit2"       "residuals1" "residuals2"
> rm(ce$fit1)
Warning messages:
    object "ce$fit1" to be removed, but not found in database "C:\Program Files\Insightful\splus6\users\rs62172" in: remove(list)
> xyplot(fit2~fit1 | RUnit*Speed, ce)
> xyplot(residuals2~residuals1 | RUnit*Speed, ce)
> 
