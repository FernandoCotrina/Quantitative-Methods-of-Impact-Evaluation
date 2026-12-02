clear all
set more off

global root    "C:\Users\josec\OneDrive - UDEP\Ciclo 2026-I\Tópicos en Desarrollo Económico\Assignments\Assignment_2"
global rawdata "$root\rawdata"
global output  "$root\output"
global intdata "$root\intdata"
global tables  "$output\tables"
global figures "$output\figures"

* Listas
local old_names `" "Peru" "Colombia" "Chile" "Ecuador" "Argentina" "Uruguay" "Paraguay" "Bolivia" "CostaRica" "ElSalvador" "Guatemala" "Honduras" "Mexico" "Nicaragua" "Panama" "'

local new_codes "PER COL CHL ECU ARG URY PRY BOL CRI SLV GTM HND MEX NIC PAN"

local years 2010 2012 2014 2017 2019 2021 2023

* Append
tempfile master
local first = 1

foreach y of local years {

    di as text "Procesando año `y'..."

    * --------------------------------------------------------
    * Años 2010-2019
    * --------------------------------------------------------

    if `y' <= 2019 {

        local n : word count `old_names'

        forvalues i = 1/`n' {

            local name : word `i' of `old_names'
            local code : word `i' of `new_codes'

            local files : dir "$rawdata/`y'" files "*`name'*.dta"

            foreach f of local files {

                di as result "  Abriendo: `f'"

                use "$rawdata/`y'/`f'", clear
				
				gen anio = `y'
			
                gen str3 country_code = "`code'"
                gen str30 country_name = "`name'"

                replace country_name = "Costa Rica"  if country_name == "CostaRica"
                replace country_name = "El Salvador" if country_name == "ElSalvador"

				if `first' == 1 {
					save `master', replace
					local first = 0
				}
				else {
					append using `master', force
					save `master', replace
				}
            }
        }
    }


    * --------------------------------------------------------
    * Años: 2021-2023
    * --------------------------------------------------------

    if `y' >= 2021 {

        foreach code of local new_codes {

            local files : dir "$rawdata/`y'" files "*`code'*.dta"

            foreach f of local files {

                di as result "  Abriendo: `f'"

                use "$rawdata/`y'/`f'", clear

				gen anio = `y'

                gen str3 country_code = "`code'"

                gen str30 country_name = ""

                replace country_name = "Peru"        if country_code == "PER"
                replace country_name = "Colombia"    if country_code == "COL"
                replace country_name = "Chile"       if country_code == "CHL"
                replace country_name = "Ecuador"     if country_code == "ECU"
                replace country_name = "Argentina"   if country_code == "ARG"
                replace country_name = "Uruguay"     if country_code == "URY"
                replace country_name = "Paraguay"    if country_code == "PRY"
                replace country_name = "Bolivia"     if country_code == "BOL"
                replace country_name = "Costa Rica"  if country_code == "CRI"
                replace country_name = "El Salvador" if country_code == "SLV"
                replace country_name = "Guatemala"   if country_code == "GTM"
                replace country_name = "Honduras"    if country_code == "HND"
                replace country_name = "Mexico"      if country_code == "MEX"
                replace country_name = "Nicaragua"   if country_code == "NIC"
                replace country_name = "Panama"      if country_code == "PAN"

				if `first' == 1 {
					save `master', replace
					local first = 0
				}
				else {
					append using `master', force
					save `master', replace
				}
            }
        }
    }
}

* --------------------------------------------------------
* GUARDAR BASE FINAL
* --------------------------------------------------------

use `master', clear

save "$intdata/lapop_panel.dta", replace

* --------------------------------------------------------
* --------------------------------------------------------
* --------------------------------------------------------
use "$intdata/lapop_panel.dta"

* --------------------------------------------------------
* ÍNDICE DE CONFIANZA INTERPERSONAL
* --------------------------------------------------------
gen conf = .
replace conf = 100 if it1 == 1
replace conf = 0 if !(it1 == 1)
replace conf = . if inlist(it1, .a, .b, .c)

label variable conf "Índice de Confianza Interpersonal"

* --------------------------------------------------------
* ÍNDICE DE RELIGIOSIDAD
* --------------------------------------------------------
gen religiosidad = .
replace religiosidad = (4 - q5b)*100 / 3 if inrange(q5b, 1, 4)

label variable religiosidad "Índice de Religiosidad"

* --------------------------------------------------------
* INDICADOR OBJETIVO DE COLOR DE PIEL
* --------------------------------------------------------
replace colorr = . if colorr > 11

bysort anio: egen min_colorr = min(colorr)
bysort anio: egen max_colorr = max(colorr)

gen color_piel = .
replace color_piel = (colorr - min_colorr) / (max_colorr - min_colorr) ///
    if !missing(colorr, min_colorr, max_colorr)
drop min_colorr max_colorr

label variable color_piel "Indicador objetivo de color de piel estandarizado"

order dis11 dis7a dis8a dis10a dis11a dis2 dis3 dis4 dis5


* --------------------------------------------------------
* AUTO-PERCEPCIÓN DE DISCRIMINACIÓN POR COLOR DE PIEL
* --------------------------------------------------------
gen discrim_piel = .

* Variables tipo Sí/No:
* 1 = Sí sufrió discriminación
* 2 = No sufrió discriminación

foreach v in dis2 dis3 dis4 dis5 dis7a dis8a dis9a dis10a dis11a {
    
    capture replace discrim_piel = 1 if `v' == 1
    
    capture replace discrim_piel = 0 if missing(discrim_piel) & `v' == 2
}

* Variable de frecuencia:
* dis11: 1 = Muchas veces, 2 = Algunas veces, 3 = Pocas veces, 4 = Nunca

capture replace discrim_piel = 1 if inrange(dis11, 1, 3)

capture replace discrim_piel = 0 if dis11 == 4

label define discrim_piel_lbl 0 "No sufrió discriminación" ///
                              1 "Sí sufrió discriminación", replace

label values discrim_piel discrim_piel_lbl

label variable discrim_piel "Auto-percepción de discriminación por color de piel"


* --------------------------------------------------------
* AUTO-IDENTIFICACIÓN ÉTNICA
* --------------------------------------------------------
gen etnia = .

replace etnia = 1 if etid == 1	// Blanca
replace etnia = 2 if inlist(etid, 2, 202)	// Mestiza
replace etnia = 3 if inlist(etid, 3, 10, 1110, 1111, 1112)	// Indígena
replace etnia = 4 if inlist(etid, 4, 5, 1113)	// Negra o mulata
replace etnia = 5 if inlist(etid, 6, 7, 1106)	// Otra
replace etnia = . if inlist(etid, 88, 98, 99, .a, .b, .c)

label define etnia_lbl ///
    1 "Blanca" ///
    2 "Mestiza" ///
    3 "Indígena" ///
    4 "Negra o mulata" ///
    5 "Otra", replace

label values etnia etnia_lbl
label variable etnia "Auto-identificación étnica"


* --------------------------------------------------------
* --------------------------------------------------------
* CONTROLES
* --------------------------------------------------------
* --------------------------------------------------------

	* Sexo
codebook q1
codebook q1tb
codebook q1tc_r

gen sexo_var = .

replace sexo_var = 1 if q1 == 1
replace sexo_var = 2 if q1 == 2
replace sexo_var = 1 if missing(sexo_var) & q1tb == 1
replace sexo_var = 2 if missing(sexo_var) & q1tb == 2
replace sexo_var = 1 if missing(sexo_var) & q1tc_r == 1
replace sexo_var = 2 if missing(sexo_var) & q1tc_r == 2

label define sexo_var_lbl ///
    1 "Hombre" ///
    2 "Mujer", replace

label values sexo_var sexo_var_lbl
label variable sexo_var "Sexo de la Persona"

	* Grupo Etario

gen grupo_etario = .

replace grupo_etario = 1 if inrange(q2,15,17)
replace grupo_etario = 2 if inrange(q2,18,29)
replace grupo_etario = 3 if inrange(q2,30,45)
replace grupo_etario = 4 if inrange(q2,46,60)
replace grupo_etario = 5 if inrange(q2,61,100) 
replace grupo_etario = . if missing(q2)
	
label define ge_lbl ///
	1 "<18 años" 2 "18-29 años" ///
	3 "30-45 años" 4 "46-60 años" ///
	5 ">61 años"

label values grupo_etario ge_lbl
label variable grupo_etario "Grupo Etario"

	* Grupo por Educación
order ed edr edre

codebook ed
codebook edr
codebook edre

* Generar variable
gen educ_level = .

* Para variable edr
replace educ_level = edr if inlist(edr,0,1,2,3)

* Para variable edre
replace educ_level = 0 if missing(educ_level) & edre == 0
replace educ_level = 1 if missing(educ_level) & inlist(edre, 1, 2)
replace educ_level = 2 if missing(educ_level) & inlist(edre, 3, 4)
replace educ_level = 3 if missing(educ_level) & inlist(edre, 5, 6)

* Para variable ed
replace educ_level = 0 if missing(educ_level) & ed == 0
replace educ_level = 1 if missing(educ_level) & inrange(ed, 1, 6)
replace educ_level = 2 if missing(educ_level) & inrange(ed, 7, 12)
replace educ_level = 3 if missing(educ_level) & ed >= 13 & ed < .

label define educ_level_lbl ///
    0 "Ninguna" ///
    1 "Primaria Completa o Incompleta" ///
    2 "Secundaria Completa o Incompleta" ///
    3 "Superior Completa o Incompleta", replace

label values educ_level educ_level_lbl
label variable educ_level "Nivel de educación"

tab anio conf, missing
tab anio religiosidad, missing
tab anio color_piel, missing
tab anio discrim_piel, missing
tab anio etnia, missing
tab anio sexo_var, missing
tab anio grupo_etario, missing
tab anio educ_level, missing


save "$output/lapop_panel_clean.dta", replace

* --------------------------------------------------------
* --------------------------------------------------------
* --------------------------------------------------------
clear
use "$output/lapop_panel_clean.dta"

* --------------------------------------------------------
* Anáñisis 
* --------------------------------------------------------

* Muestra balanceada
gen muestra_p1 = !missing(conf, religiosidad, country_code, anio)
tab muestra_p1

	* Gráfico Descriptivo por países
preserve
* mismo N para confianza y religiosidad
keep if !missing(conf, religiosidad, country_name, anio)

* Colapsar a promedio país-año
collapse (mean) conf religiosidad (count) N=conf, by(country_name anio)

tab country_name anio
summ N

* Loop de gráficos
foreach var in conf religiosidad {

    if "`var'" == "conf" {
        local y_title "Confianza Interpersonal"
        local graph_title "Promedio de Confianza Interpersonal por País y Año"
        local filename "confianza_pais_anio.png"
    }

    if "`var'" == "religiosidad" {
        local y_title "Religiosidad"
        local graph_title "Promedio de Religiosidad por País y Año"
        local filename "religiosidad_pais_anio.png"
    }

    twoway ///
        (bar `var' anio, ///
            fcolor(navy%70) ///
            lcolor(white) ///
            barwidth(0.6) ///
            base(0)) ///
        (scatter `var' anio, ///
            mcolor(none) ///
            mlabel(`var') ///
            mlabformat(%9.1f) ///
            mlabsize(vsmall) ///
            mlabposition(12) ///
            mlabcolor(navy)), ///
        by(country_name, ///
            title("`graph_title'") ///
            note("") ///
            legend(off)) ///
        ytitle("`y_title' promedio") ///
        xtitle("Año") ///
        ylabel(0(20)100, angle(0)) ///
        xlabel(2010 2012 2014 2016 2017 2018 2019 2021 2023, ///
            labsize(vsmall) angle(45))

    graph export "$figures/`filename'", replace
}
restore
	
	
preserve

keep if muestra_p1 == 1

collapse (mean) conf religiosidad [pw=wt], by(country_code anio)

graph bar conf religiosidad if anio == 2023, over(country_code, sort(1) label(angle(45))) ///
    ytitle("Promedio del indicador, escala 0-100") ///
    title("Confianza interpersonal y religiosidad por país") ///
    legend(order(1 "Confianza interpersonal" 2 "Religiosidad"))

graph export "$figures/conf_religiosidad_paises.png", replace

restore

encode country_code, gen(country_id)

	* Regresión Inical
reg conf religiosidad if muestra_p1 == 1

	* Regresión con clusterización país-año
egen cluster_pais_anio = group(country_code anio)

reg conf religiosidad ///
    i.grupo_etario i.sexo_var i.educ_level i.country_id  i.anio ///
    if muestra_p1 == 1, ///
    vce(cluster cluster_pais_anio)

	* Variable Binaria para indígena
gen indigena = .
replace indigena = 1 if etnia == 3
replace indigena = 0 if inlist(etnia, 1, 2, 4, 5)

label define indigena_lbl 0 "No indígena" 1 "Indígena", replace
label values indigena indigena_lbl
label variable indigena "Auto-identificación indígena"

gen muestra_p2 = !missing(discrim_piel, indigena, color_piel, country_code, anio)

	* Regresión: Discriminación-Etnicidad
reg discrim_piel indigena if muestra_p2 == 1

	* Regresión: Discriminación-Color de Piel
reg discrim_piel color_piel if muestra_p2 == 1

	* Regresión: Discriminación-Etnicidad-Color de Piel
reg discrim_piel indigena color_piel if muestra_p2 == 1


