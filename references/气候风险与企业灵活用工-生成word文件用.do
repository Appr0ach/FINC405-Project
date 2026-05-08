xtset stock year
egen ind=group( 行业代码 )
egen pro=group( 省份 )
egen city=group( 所属地级市 )

///
winsor2 disaster Flexem1 Flexem2 CPU1 CPU2 clirisk1 clirisk2 employee Size Lev ROA Cashflow FIXED Indep Dual Top5 TobinQ FirmAge Mshare Mfee INST Occupy Growth ,replace cuts(1 99)

****剔除残缺值
foreach i in Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual {
	drop if `i'==.
}	

*描述性统计
local varlist "Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual"
estpost summarize `varlist', detail
esttab using 描述性统计1-气候风险与灵活用工.rtf, ///
	cells("count mean(fmt(4)) sd(fmt(4)) min(fmt(4)) p50(fmt(4)) max(fmt(4))") ///
	noobs compress replace title(esttab_Table: Descriptive statistics)

*相关系数检验
local varlist "Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual"
estpost correlate `varlist', matrix
esttab using 相关系数矩阵-气候风险与灵活用工.rtf, ///
	unstack not noobs compress nogaps replace star(* 0.1 ** 0.05 *** 0.01) ///
	b(%8.3f) p(%8.3f) title(esttab_Table: correlation coefficient matrix)

///基础回归
reghdfe Flexem1 clirisk1 ,absorb(i.year i.ind) vce(cluster stock)
estimates store A1
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Indep Dual Growth,absorb(i.year i.ind) vce(cluster stock)
estimates store A2
outreg2 [A1 A2] using 基本检验结果-气候风险与灵活用工.doc, replace tstat bdec(4) tdec(4) rdec(4) addtext("Industry FE","YES","Year FE","YES") r2 adjr2

///稳健性检验
reghdfe Flexem1 clirisk2 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
estimates store A1
reghdfe Flexem2 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
estimates store A2
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.stock) vce(cluster stock)
estimates store A3
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind i.city) vce(cluster stock)
estimates store A4
outreg2 [A1 A2 A3 A4] using 稳健性检验结果-气候风险与灵活用工.doc, replace tstat bdec(4) tdec(4) rdec(4) addtext("Industry FE","YES","Year FE","YES","City FE","YES","Stock FE","YES") r2 adjr2

///中介效应
reghdfe Mfee clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)

///异质性检验
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if SOE ==1,absorb(i.year i.ind) vce(cluster stock)
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if SOE ==0,absorb(i.year i.ind) vce(cluster stock)

bysort ind year:egen ESG=median( esg )
gen ifesg=0
replace ifesg=1 if esg>= ESG

reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if ifinst ==1,absorb(i.year i.ind) vce(cluster stock)
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if ifinst ==0,absorb(i.year i.ind) vce(cluster stock)
reghdfe Flexem1 c.clirisk1##i.ifinst employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
reghdfe Flexem1 c.clirisk1##i.SOE employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)

///稳健性检验
reghdfe Flexem1 clirisk2 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
reghdfe Flexem2 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.stock) vce(cluster stock)
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster ind)
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind i.city) vce(cluster stock)
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if year<=2019,absorb(i.year i.ind) vce(cluster stock)

///内生性检验
bysort ind year: egen 总=sum(clirisk1)
bysort ind year: egen 行业企业数=count(clirisk1)
gen 剔除本身的总=总-clirisk1
gen clirisk1_mean=剔除本身的总/(行业企业数-1)
gen clirisk1_iv=(clirisk1-clirisk1_mean)^3

egen cli=median( clirisk2 )
gen ifcli=0
replace ifcli=1 if clirisk2>=cli

set seed 10101
gen tmp = runiform()
sort tmp
psmatch2 ifcli employee Lev ROA INV Cashflow FIXED Growth Indep Dual, out(Flexem1) logit ate neighbor(1) common ties caliper(0.05)

xtset stock year
reghdfe clirisk1 disaster employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock) resid

reghdfe f.Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
estimates store A1
reghdfe clirisk1 clirisk1_iv employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
estimates store A2
ivreghdfe Flexem1 (clirisk1= clirisk1_iv ) employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) first vce(cluster stock)
estimates store A3
reghdfe Flexem1 _reghdfe_resid employee Lev ROA INV Cashflow FIXED Growth Indep Dual,absorb(i.year i.ind) vce(cluster stock)
estimates store A4
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if _weight !=.,absorb(i.year i.ind) vce(cluster stock)
estimates store A5
outreg2 [A1 A2 A3 A4 A5] using 内生性检验结果-气候风险与灵活用工.doc, replace tstat bdec(4) tdec(4) rdec(4) addtext("Industry FE","YES","Year FE","YES") r2 adjr2


///异质性检验 加上严重转型交易风险的异质性
egen life=group( lifecycle )
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if life ==1,absorb(i.year i.ind) vce(cluster stock)
estimates store A1
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if life ==2,absorb(i.year i.ind) vce(cluster stock)
estimates store A2
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if life ==3,absorb(i.year i.ind) vce(cluster stock)
estimates store A3

reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if 劳动密集型 ==1,absorb(i.year i.ind) vce(cluster stock)
estimates store A4
reghdfe Flexem1 clirisk1 employee Lev ROA INV Cashflow FIXED Growth Indep Dual if 劳动密集型 ==0,absorb(i.year i.ind) vce(cluster stock)
estimates store A5
outreg2 [A1 A2 A3 A4 A5] using 检验结果-气候风险与灵活用工.doc, replace tstat bdec(4) tdec(4) rdec(4) addtext("Industry FE","YES","Year FE","YES") r2 adjr2



