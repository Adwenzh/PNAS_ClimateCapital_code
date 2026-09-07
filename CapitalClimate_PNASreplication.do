****Note: EPFR data in this package are perturbed, not the licensed data used in the article, and may not necessarily reproduce the reported results. Original data available under license from EPFR (https://isimarkets.com/epfr/).**

********Table 1. Impacts of climate policy on sustainable investments.********

use  ClimateCapital_did, clear
gen CP=(AnnETS>0|AnnTax>0)
reghdfe flow Ann, a(id class#w cid#w) cluster(cid)
outreg2 using Base.txt, dec(3) replace
reghdfe flow CP if sri==1, a(id class#w) cluster(cid)
outreg2 using Base.txt, dec(3) append
reghdfe flow CP if sri==0, a(id class#w) cluster(cid)
outreg2 using Base.txt, dec(3) append
reghdfe flow Ann Imp, a(id class#w cid#w) cluster(cid)
outreg2 using Base.txt, dec(3) append

*******Table 2. The state capacity channel.*******
**Measure state capacity by difference in emission reduction, renewable generation, and green innovation before and after climate policy****
use  ClimateCapital_did, clear
joinby iso year using Emission, unm(master)
gen CP=(AnnETS>0|AnnTax>0)
duplicates drop iso year, force
global emission co2_per_capita Renew cum_greentech
xtset cid year
									
foreach k in $emission		{									
											egen _`k'=mean(`k'),by(CP iso)
											gen _before`k'=_`k' if CP==0					/*emission growth before policy*/
											egen _before=mean(_before`k'),by(iso)
											gen D_`k'=(`k'-_before)	/_before						/*difference in emission growth before and after the policy:+more reduction*/
											replace D_`k'=0 if CP==0
											drop _*										
										}
****reverse the sign so that below median means more improvement in renewable energy and green technology***										
foreach k in Renew cum_greentech	{
																								replace D_`k'=-D_`k'
																								}										
keep iso year D_*
****Merge the state capacity measure with Fund flow data****
joinby iso year using ClimateCapital_did, unm(using)
capture erase StateChannel.txt
foreach h in $emission		{												
								sum D_`h'  if Ann==1, d
								gen _d=(D_`h'<r(p50))
								gen Int`h'=Ann*_d
								reghdfe flow Ann Int`h' if D_`h'!=., a(id class#w cid#w) cluster(cid)
								outreg2 using StateChannel.txt, dec(3) ctitle("`h'")
								drop _d
							}
							
***Table 3. The financial incentive channel.***
use  ClimateCapital_did, clear
gen CP=(AnnETS>0|AnnTax>0)
**Measure financial incentive by difference in emission reduction, renewable generation, and green innovation before and after climate policy****
global dif return return_sd
foreach k in $dif		{
									gen _tradition=`k' if sri==0
									egen _x=mean(_tradition), by(cid w)
									gen _dif=`i'-_x											/*difference between sri and traditional return/volatility*/
									gen _xb=_dif if CP==0
									egen _before=mean(_xb), by(cid)			/*difference before climate policy*/
									gen D_`k'=(_dif-_before)
									replace D_`k'=0 if CP==0
									drop _*
								}
***reverse the sign of the volatility so that higher difference indicates lower risk**								
replace D_return_sd=-D_return_sd

reghdfe return Ann, a(id class#w cid#w) cluster(cid)
outreg2 using ProfitChannel.txt, dec(3) ctitle("Return") replace
reghdfe return_sd Ann, a(id class#w cid#w) cluster(cid)
outreg2 using ProfitChannel.txt, dec(3) ctitle("Risk")							
foreach h in $dif		{
							sum D_`h' if Ann==1, d
							local a=r(p50)
							gen _d=(D_`h'>`a')
							gen Int`h'=Ann*_d
							reghdfe flow Ann Int`h', a(id class#w cid#w) cluster(cid)
							outreg2 using ProfitChannel.txt, dec(3) ctitle("`h'")
							drop _d
						}	
reghdfe flow Ann Int*, a(id class#w cid#w) cluster(cid)
outreg2 using ProfitChannel.txt, dec(3) ctitle("Both")								



*******Figure 1(a) Trends******
use Trend,clear
global f ytitle("Sustainable asset under management (Trillion $)",c(dkgreen)) xtitle("") ytitle("Traditional asset under management (Trillion $)",axis(2)) legend(label(1 "Sustainable (left)") label(2 "Traditional (right)") position(11) ring(0) col(1) region(col(white))) 
twoway(line EstAllocation Date if sri==1, lw(0.3) lc(dkgreen) yaxis(1)) (line EstAllocation Date  if sri==0, lw(0.5) lc(k) lp(shortdash) yaxis(2) ), $f
graph export Trend.svg, replace



***Figure 1(b) Heatmap of sri weight***
use  Share_Heatmap, clear
rename iso ADM0_A3
joinby ADM0_A3 using db, unm(master)
drop _merge
global share "Share of sustainable assets under management (%)"
format share %9.2f
grmap share using coord, id(id) fcolor(Greens2) clnumber(20) title("Share of sustainable assets under management (%)") ocolor(none ..) graphregion(icolor(gs15))
graph export $gdir\Map_Share.svg, replace

*******Figure 1(c) Dynamic effects******
use  ClimateCapital_did, clear
***earliest policy***
egen policydate=rowmin(IniAnnETSNational IniAnnETSSubnational IniAnnTaxNational IniAnnTaxSubnational)
gen policyyear=yofd(policydate)
gen eventy=y-policyyear
forvalues i=1/53	{
								local j=`i'-22
								gen _Ann`i'=sri*(eventy==`j')
								if `j'<0	{
												label var _Ann`i' "T`j'"
											}
								else if `j'==0	{
															label var _Ann`i' "T"
														}
								else		{
												label var _Ann`i' "T+`j'"
											}
								
							}
global f  mcolor(red) msymbol(D) msize(vsmall) recast(connected) lcolor(red) ciopts(recast(rline) lp(shortdash) color(gs12)) yline(0,lc(gs8) lp(shortdash)) ylab(, glc(gs14) glw(0.1))  xlabel(,angle(vertical) labsize(small)) graphregion(c(white)) ytitle("Impact of climate policy")
reghdfe flow _Ann* if (eventy>-4&eventy<8)|policydate==., a(id class#w cid#w) cluster(cid)
coefplot, keep(_Ann*) grid(none) vertical $f
graph export Dynamic_flow.svg,replace	


***********Supplementary Information**************

*****Table S1. Summary statistics.*****
use  ClimateCapital_did, clear
global list flow return return_sd
gen shock=(AnnETS>0|AnnTax>0)
foreach k in $list {	
						diff `k',p(shock) t(sri)
						matrix A=.,.,.,.,.\r(mean_t0),r(se_t0),r(mean_c0),r(se_c0),r(diff0)\r(mean_t1),r(se_t1),r(mean_c1),r(se_c1),r(diff1)\.,.,.,.,r(did)
						test _diff
						local a=r(p)
						ttest `k' if shock==0,by(sri)
						local b=r(p)
						ttest `k' if shock==1,by(sri)
						local c=r(p)
						matrix C=.,`b',`c',`a'
						matrix D=A,C'
						mat rownames D="`k'" "Before" "After" "DID"
						if strmatch("`k'","asset")==1	{
																matrix B=D
															}
													else	{
																matrix B=B\D
															}
					}
mat colnames B="Treatment:Mean" "SD" "Control:Mean" "SD" "Difference" "p-value" 
cd $rdir
putexcel set Result,sheet("Sum_DID",replace) modify
putexcel A1=matrix(B),names


*****Table S2. Robustness checks with alternative specifications.****
use  ClimateCapital_did, clear
**********Different fixed effects****
reghdfe flow Ann, a(id class#cid#w) cluster(cid)
outreg2 using Robust.txt, dec(3) addtext(SRI✕Class✕Economy,Y,Class✕Economy✕Week,Y)	
reghdfe flow Ann, a(id class#m cid#m) cluster(cid)
outreg2 using Robust.txt, dec(3) addtext(SRI✕Class✕Economy,Y,Class✕Month,Y,Economy✕Month, Y)
reghdfe flow Ann, a(id cid#w) cluster(cid)
outreg2 using Robust.txt, dec(3) addtext(SRI✕Class✕Economy,Y,Economy✕Week, Y)	
reghdfe flow Ann, a(id w) cluster(cid)
outreg2 using Robust.txt, dec(3) addtext(SRI✕Class✕Economy,Y,Week, Y)
*****Losse fixed effects to obtain coefficient for Sustainable indicator and policy indicator**
reghdfe flow Ann sri, a(class#cid class#w cid#w)
outreg2 using Robust.txt, dec(3) addtext(Class✕Week, Y, Economy✕Week, Y)
gen CP=(AnnETS>0|AnnTax>0)
reghdfe flow Ann sri CP, a(class#cid class#w)
outreg2 using Robust.txt, dec(3) addtext(Class✕Week,Y)  
****alternative standard error and clustering****
reghdfe flow Ann, a(id class#w cid#w) cluster(cid#year)
outreg2 using Robust.txt, dec(3) replace
reghdfe flow Ann CP, a(id class#w cid#w) vce(dkraay 4)
outreg2 using Robust.txt, dec(3)
****Tobit***
tobit flow Ann, ul(10000)
outreg2 using Robust.txt, dec(3)


****Table S3. Robustness checks across asset classes.****
use  ClimateCapital_did, clear
foreach s in Equity Bond {
							reghdfe flow Ann if AssetClass=="`s'", a(id cid#w) cluster(cid)
							outreg2 using Class.txt, dec(3) ctitle("`s'")
						}
reghdfe flow Ann L.flow L.return L.flow_sd L.return_sd, a(id class#cid#w) cluster(cid)
outreg2 using Class.txt, dec(3) ctitle("Full")


****Table S4. Stringency of climate policy.****						
use  ClimateCapital_did, clear
joinby iso year using CarbonCost_Tax, unm(master)
drop _merge
***Deal with EU members***
joinby iso using EUlist, unm(master)
replace iso="EUR" if (_merge==3&Date>join)
drop _merge
joinby iso year using CarbonCost_ETS, unm(master)
capture erase  Stringency.txt
global cost CarbonPriceTax CarbonPriceETS
foreach h in $cost	{
						preserve
						duplicates drop iso year, force
						sum `h', d
						restore
						gen _d=(`h'>r(p50))
						gen _Int=Ann*_d
						reghdfe flow Ann _Int*, a(id class#w cid#w) cluster(cid)
						outreg2 using Stringency.txt, dec(3) ctitle("`h'")
						drop _*
					}
***Decompose policy by adoption level/coverage***					
gen _onlySubNational=sri*((AnnETS_S>0&AnnETS_N==0)|(AnnTax_S>0&AnnTax_N==0))
gen _both=sri*((AnnETS==2|AnnTax==2)|(AnnETS_S>0&AnnTax_N>0)|(AnnTax_S>0&AnnETS_N>0))
reghdfe flow Ann _*National _both, a(id class#w cid#w) cluster(cid)
outreg2 using Stringency.txt, dec(3) ctitle("AdoptionLevel")