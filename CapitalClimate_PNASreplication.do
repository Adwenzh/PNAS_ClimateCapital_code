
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
****Merge the state capacity measure with 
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


*******Figure 1(a) Trends******
use WorldAggSRI,clear
gen sri=(Filters=="SRI/ESG Funds Only")
collapse (sum) EstAllocation FlowUSmill, by(sri Date)
gen y=yofd(Date)
global f ytitle("Sustainable asset under management (Trillion $)",c(dkgreen)) xtitle("") ytitle("Traditional asset under management (Trillion $)",axis(2)) legend(label(1 "Sustainable (left)") label(2 "Traditional (right)") position(11) ring(0) col(1) region(col(white))) 
twoway(line EstAllocation Date if sri==1, lw(0.3) lc(dkgreen) yaxis(1)) (line EstAllocation Date  if sri==0, lw(0.5) lc(k) lp(shortdash) yaxis(2) ), $f
graph export Trend.svg, replace



***Figure 1(a) Heatmap of sri weight***
use  ClimateCapital_did, clear
global key asset flow return
**Sustainable assets as the end of 2021**
gen latestAUM= EstAllocation if Date==22643
collapse (sum) latestAUM (mean) $key, by(sri iso)
***share of SRI**
replace latestAUM=latestAUM/1000
egen _x=sum( latestAUM), by(iso)
gen share= latestAUM/_x*100
keep if sri==1
collapse (mean) share $key latestAUM, by(iso)
rename iso ADM0_A3
joinby ADM0_A3 using db, unm(master)
drop _merge
global key asset share latestAUM
global asset "Sustainable asset growth (%)"
global latestAUM "Sustainable asset under management (B$)"
global share "Share of sustainable assets under management (%)"
foreach k in $key		{
									format `k' %9.2f
									grmap `k' using coord, id(id) fcolor(Greens2) clnumber(20) title(${`k'}) ocolor(none ..) graphregion(icolor(gs15))
									graph export $gdir\Map_`k'.svg, replace
								}
	