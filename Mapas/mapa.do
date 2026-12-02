clear all
set more off, perm


global root    "C:\Users\josec\Desktop\Mapas"
global rawdata "$root\rawdata"
global output  "$root\output"
global intdata "$root\intdata"
global tables  "$output\tables"
global figures "$output\figures"


* Data distrital
preserve
shp2dta using "$rawdata\Distrito_INEI_2017", ///
	data("$intdata\mapa_data.dta") ///
	coor("$intdata\mapa_coords.dta") ///
	genid(map_id) genc(c) replace
restore

* Data distrito

import excel "$rawdata/data_distrital.xlsx", sheet("Hoja2") firstrow clear
gen distrito_id1 = _n

compress				/*Reducimos el espacio de variables para eficiencia*/

reclink Departamento Provincia Distrito using "$intdata/mapa_data.dta", ///
    idmaster(distrito_id1) idusing(distrito_id2) ///
    gen(sim_ies) minscore(.90)


*********** Mapas
spmap pct_superior_completa using "$intdata/mapa_coords.dta", id(map_id) ///
    clmethod(custom) clbreaks(0 2 4 8 16 60) ///
    fcolor("239 243 255" "198 219 239"  "107 174 214" "33 113 181" "8 48 107") ///
    ocolor(none ..) osize(none ..) ///
    ndfcolor(gs14) ndocolor(gs10) ///
    legend( ///
        title("% con educación superior completa", size(vsmall)) ///
        size(vsmall) ///
        pos(7) ring(0) ///
        cols(1) ///
        region(lcolor(none) fcolor(none)) ///
    ) ///
    title("Educación superior completa por distrito", size(medsmall)) ///
    note("Clasificación por quintiles", size(vsmall)) ///
    graphregion(color(white)) ///
    plotregion(color(white)) ///
    name(mapa_educacion, replace)

spmap pct_rural using "$intdata/mapa_coords.dta", id(map_id) ///
    clmethod(custom) clbreaks(0 20 40 60 80	100) ///
    fcolor("247 252 245" "199 233 192" "116 196 118" "49 163 84" "0 109 44") ///
    ocolor(none ..) osize(none ..) ///
    ndfcolor(gs14) ndocolor(gs10) ///
    legend( ///
        title("% Ruralidad", size(small)) ///
        size(small) ///
        pos(7) ring(0) ///
        cols(1) ///
        symxsize(*0.6) ///
        symysize(*0.6) ///
        keygap(*0.4) ///
        rowgap(*0.3) ///
        region(lcolor(none) fcolor(none)) ///
    ) ///
    title("Ruralidad por distrito", size(medsmall)) ///
    graphregion(color(white)) ///
    plotregion(color(white)) ///
    name(mapa_ruralidad, replace)
	
	