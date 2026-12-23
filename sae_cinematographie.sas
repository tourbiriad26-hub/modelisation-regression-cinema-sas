/** Importer le fichier Excel de la base de données **/
proc import datafile="\\ad.univ-lille.fr\Etudiants\Homedir-etu\272322\Documents\SAE_Herrmann_2\etablissements-cinematographiques.xlsx"
    out=cinema
    dbms=xlsx
    replace;
    getnames=yes;

run;

/** les variables inutiles ont été éliminées sur excel avant l'importation
- analyse déscriptive de la variable entrée_2022*/

proc means data=cinema;
	var entrees_2022;
run;

/**on fait une proc corr pour observer la corrélation entre les variables ( spécifiquement pour la variable entree 2022)
pour pouvoir choisir une variable indépendant x qui va nous permettre de faire une regression linéaire**/
proc corr data= cinema;
run;

/**pour avoir les R² pour pouvoir comparer les variables*/
proc reg data =cinema;
	model entrees_2022=pop_commune pop_UU ecrans fauteuils sem_activ seances entrees_2021 evolution_entrees nb_films_programmes nb_films_inedits nb_films_semaine_1 PdM_films_francais PdM_films_americains PdM_films_europeens PdM_autres_films films_AE PdM_AE/clb dwprob selection=rsquare start=1 stop=1;
run;
quit;

/**pour avoir à la fois le R² et aussi la stat F (on choisi les variables qui ont les valeur les plus elevée*/
proc reg data =cinema;
	model entrees_2022=pop_commune pop_UU ecrans fauteuils sem_activ seances entrees_2021 evolution_entrees nb_films_programmes nb_films_inedits nb_films_semaine_1 PdM_films_francais PdM_films_americains PdM_films_europeens PdM_autres_films films_AE PdM_AE/clb dwprob selection=stepwise details;
run;
quit;

/**Regression linéaire*/
proc reg data =cinema;
	model entrees_2022=fauteuils/clb dwprob;
	output out=residu r=res;
run;
quit;

proc univariate data=residu normal /*teste de normalité*/;
	var res;
run;


/**comme note résidus ne suit pas une loi normale, on va modifier notre variable dépendate Y, racine de Y, lnY*/
data cinema_2;
	set cinema;
	z1=sqrt(entrees_2022);
	z2=log(entrees_2022);
	z3=entrees_2022**(1/3);
run;


proc reg data =cinema_2;
	model z1=fauteuils/clb dwprob;
	output out=residu_1 r=res;
run;
quit;



proc univariate data=residu_1 normal /*teste de normalité*/;
	var res;
run;

/**les observations atypiques*/
proc reg data =cinema_2;
	model z1=fauteuils/r influence;
run;
quit;


/**on rajoute un nouvelle variable explicative*/
proc reg corr data =cinema;
	model entrees_2022= fauteuils ecrans seances nb_films_semaine_1 PdM_films_francais pop_commune PdM_films_americains PdM_films_europeens PdM_AE nb_films_programmes nb_films_inedits pop_UU sem_activ PdM_autres_films evolution_entrees films_AE/ vif dwprob influence r;
	output out=residu_3 r=res;
run;
quit;

proc reg data =cinema;
	model entrees_2022= fauteuils ecrans seances nb_films_semaine_1 PdM_films_francais pop_commune PdM_films_americains PdM_films_europeens PdM_AE nb_films_programmes nb_films_inedits pop_UU sem_activ PdM_autres_films evolution_entrees films_AE/ selection=stepwise sle=0.05 sls=0.05 details;
run;
quit;


/**après avoir choisi les variables, on fait la regression linéaire multiple*/
proc reg corr data =cinema;
	model entrees_2022= fauteuils pop_commune/ vif dwprob influence r;
	output out=residu_4 r=res;
run;
quit;

proc univariate data=residu_4 normal /*teste de normalité*/;
	var res;
run;


/**les résidus ne suivent pas la loi normale donc on va utiliser la racines carrée du nombre d'entrée en 2022*/
proc reg corr data =cinema_2;
	model z1= fauteuils pop_commune/ vif dwprob influence r;
	output out=residu_5 r=res;
run;
quit;

proc univariate data=residu_5 normal /*teste de normalité*/;
	var res;
run;

/**regression avec plusieur variable (nous on va prendre toutes les variables quantitatives*/
proc reg data =cinema;
	model entrees_2022= fauteuils ecrans seances nb_films_semaine_1 PdM_films_francais pop_commune PdM_films_americains PdM_films_europeens PdM_AE nb_films_programmes nb_films_inedits pop_UU sem_activ PdM_autres_films evolution_entrees films_AE/ vif dwprob influence r;
	output out=residu_7 r=res;
run;
quit;

proc univariate data=residu_7 normal /*teste de normalité*/;
	var res;
run;

/**pas de normalité, on utilise donc la colone de la racine*/
proc reg data =cinema_2;
	model z1= fauteuils ecrans seances nb_films_semaine_1 PdM_films_francais pop_commune PdM_films_americains PdM_films_europeens PdM_AE nb_films_programmes nb_films_inedits pop_UU sem_activ PdM_autres_films evolution_entrees films_AE/ vif dwprob influence r;
	output out=residu_8 r=res;
run;
quit;

proc univariate data=residu_8 normal /*teste de normalité*/;
	var res;
run;

/**toujours pas de normalité, on test avec z2*/
/*proc reg data =cinema_2;
	model z2= fauteuils ecrans seances nb_films_semaine_1 PdM_films_francais pop_commune PdM_films_americains PdM_films_europeens PdM_AE nb_films_programmes nb_films_inedits pop_UU sem_activ PdM_autres_films evolution_entrees films_AE/ vif dwprob influence r;
	output out=residu_9 r=res;
run;
quit;

proc univariate data=residu_9 normal /*teste de normalité*/;
	/*var res;*/
/*run;*/
/*finalement les residus de la racine du nombre d'entrées suivent une loi normale, donc pas besoin d'utiliser ln */
/**utilisation des procédures de sélection de variables pour le choix du modèle*/
proc reg corr data =cinema_2;
	model z1= fauteuils ecrans seances nb_films_semaine_1 PdM_films_francais pop_commune PdM_films_americains PdM_films_europeens PdM_AE nb_films_programmes nb_films_inedits pop_UU sem_activ PdM_autres_films evolution_entrees films_AE/ selection=stepwise sle=0.05 sls=0.05 details;
run;
quit;

/**methode de selection*/
proc reg corr data =cinema_2;
	model z1= fauteuils ecrans seances nb_films_semaine_1 PdM_films_francais pop_commune PdM_films_americains PdM_films_europeens PdM_AE nb_films_programmes nb_films_inedits pop_UU sem_activ PdM_autres_films evolution_entrees films_AE/ selection=adjrsq;
run;
quit;


/*Analyse sur le mdoele choisi*/
proc reg data =cinema_2 corr;
	model z1= fauteuils nb_films_semaine_1 pop_commune PdM_films_americains  nb_films_programmes nb_films_inedits pop_UU sem_activ/ vif dwprob influence r;
	output out=residu_11 r=res;
run;
quit;

proc univariate data=residu_11 normal /*teste de normalité*/;
	var res;
run;

/*modele a 7 variables*/
proc reg data =cinema_2 corr;
	model z1= fauteuils nb_films_semaine_1 pop_commune PdM_films_americains  nb_films_programmes  pop_UU sem_activ/ vif dwprob;
	output out=residu_11 r=res;
run;
quit;

proc univariate data=residu_11 normal /*teste de normalité*/;
	var res;
run;


/*modele à 1 facteur*/
proc glm data=cinema_2;
	class zone_commune;
	model entrees_2022=zone_commune;
	means zone_commune/ t clm /**pour les moyenne des modalitées*/ hovtest /**test de variance commune**/ cldiff lines;
run;
quit;


proc glm data=cinema_2;
	class zone_commune;
	model z1=zone_commune;
	means zone_commune/ t clm /**pour les moyenne des modalitées*/ hovtest /**test de variance commune**/ cldiff lines;
run;
quit;

/**derniere partie du travail*/
/** Importer le fichier Excel de la base de données **/
proc import datafile="\\ad.univ-lille.fr\Etudiants\Homedir-etu\272322\Documents\SAE_Herrmann_2\5_cinema.xlsx"
    out=cinema_normandie
    dbms=xlsx
    replace;
    getnames=yes;

run;

/**avec les donnée de la normandie */

proc reg data =cinema corr;
	model entrees_2022= fauteuils nb_films_semaine_1 pop_commune PdM_films_americains  nb_films_programmes  pop_UU sem_activ/ vif dwprob cli;
	output out=residu_15 r=res;
run;
quit;

proc univariate data=residu_15 normal /*teste de normalité*/;
	var res;
run;

data prediction;
	set cinema;
	entre_prediction= (-1)*38.84922+0.18169*fauteuils+0.41750*nb_films_semaine_1+0.00028385*pop_commune+1.22900*PdM_films_americains+0.11617*nb_films_programmes - 0.00000148*pop_UU+1.24368*sem_activ;
run;
