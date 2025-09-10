/*
Table des matières

1. Exécution de modèle de régression linéaire  
	1.1. Régression linéaire : un aperçu
	1.2. Examen préalable des variables
	1.3. Exécution de modèles de régression linéaire simples
	1.4. Tableau de sortie de régression pour plusieurs modèles
	1.5. Transfert des résultats de régression vers un fichier Word ou Excel
	1.6. Régression robuste
	1.7. Régression avec variables muettes/catégorielles
	1.8. Régression : interaction entre les mannequins
	1.9. Régression : interaction entre une variable muette et une variable continue
	1.10. Régression : interaction entre deux variables continues
	
2. Diagnostics d'hypothèses et dépannage de régression   
	2.1. Exploration des relations entre les variables dépendantes et indépendantes
	2.2. Vérification de la forme/linéarité fonctionnelle
	2.3. Test d'homoscédasticité
	2.4. Test de multicolinéarité
	2.5. Test du biais de variable omise
	2.6. Vérification des valeurs aberrantes
	2.7. Test de normalité
	2.8. Test conjoint (test F)
3. Régression : directives générales  
*/
********************************************************************************
* 0) Prérequis et paramétrage
********************************************************************************
set more off
capture log close
log using "regression_princeton.log", text replace

* Installer quelques paquets utiles si absents (acprplot pour les graphiques
* ajoutés, estout/esttab pour exporter les résultats)
capture ssc install acprplot
capture ssc install estout

********************************************************************************
* 1) Charger les données
********************************************************************************
clear all
set seed 12345

* Données d'exemple (Princeton) : variables principales
use "https://dss.princeton.edu/training/linreg1.dta", clear
bro
* Variables d'intérêt : csat, expense, percent, income, high, college, region
/*
csat : score moyen obtenu au test SAT (College Scholastic Assessment Test) par État.
expense : dépense publique par élève (en dollars, souvent par an).
percent : pourcentage d’élèves qui passent effectivement le SAT dans chaque État.
income : revenu moyen par habitant (souvent en milliers de dollars).
high : pourcentage d’adultes ayant terminé le lycée (high school).
college : pourcentage d’adultes ayant terminé l’université (college degree).
region : région géographique des États-Unis (souvent codée 1 = Northeast, 2 = Midwest, 3 = South, 4 = West).*/

********************************************************************************
* 2) Exploration descriptive
********************************************************************************
 describe csat expense percent income high college region
summarize csat expense percent income high college region, detail

* Table de fréquences pour une variable catégorielle
tabulate region

* Matrice de scatterplots pour visualiser les corrélations
graph matrix csat expense percent income high college, half
// graph export "graph_matrix.png", replace

********************************************************************************
* 3) Régression linéaire SIMPLE (csat ~ expense)
********************************************************************************
* Estimation OLS avec erreurs robustes (hétéroscédasticité prise en compte)
regress csat expense, robust
estimates store m_simple

* Prob > F = 0,0006 < 0,05 Il existe une relation statistiquement significative entre X et Y.
*  R² ajusté = 0,2015   : Le R² ajusté  montre la quantité de variance de Y expliquée par X. Dans ce cas, les dépenses expliquent 20 % de la variance des scores SAT.
* Root MSE = 59,814  : l'erreur quadratique moyenne est l'écart-type de la régression. Plus l'erreur est proche de zéro, meilleur est l'ajustement.
* Le coefficient estimé pour les dépenses est  de -0,0222756 . Cela signifie que pour chaque augmentation d'un point des dépenses, les scores SAT diminuent de 0,022 point.

* Nuage simple avec droite de régression
twoway (scatter csat expense) (lfit csat expense), ///
    title("csat ~ expense : nuage + droite")

* Prédictions et résidus
predict csat_hat, xb
predict resid_simple, resid

* Interprétation simple :
* - Coefficient de 'expense' = effet marginal estimé (par point de dépense).
* - R-squared = part de variance expliquée

********************************************************************************
* 4) Régression linéaire MULTIPLE
********************************************************************************
* Ajouter d'autres contrôles : percent, income, high, college
regress csat expense percent income high college, vce(robust)
estimates store m_multiple

// * Comparer les coefficients entre le modèle simple et multiple
// esttab m_simple m_multiple using "results_simple_vs_multiple.rtf", replace ///
//     se r2 label

* Predictions et diagnostics basiques
predict csat_hat_m, xb
predict resid_m, resid
rvfplot, yline(0) title("Residus vs Prédits (modele multiple)")

********************************************************************************
* 5) Variables indicatrices (dummies) - exemple : region
********************************************************************************
* Utiliser 'i.region' pour insérer automatiquement des dummies
regress csat expense percent income high college i.region, robust
estimates store m_region

* Si besoin : changer la catégorie de référence : ib2.region (ex : 2 comme réf)
* Exemple : regress csat expense percent income high college ib2.region, robust

********************************************************************************
* 6) Non-linéarités : ajout d'un terme quadratique
********************************************************************************
generate percent2 = percent^2
regress csat percent percent2, robust
estimates store m_quad

// * Added-variable plot / partial regression plot : si acprplot installé
// capture which acprplot
// if _rc == 0 {
//     acprplot percent, mlabel(state) title("ACPR plot pour 'percent'")
//     graph export "acpr_percent.png", replace
// } 
// else {
//     * sinon, utiliser avplot après une régression multiple (avplot est disponible)
//     regress csat expense percent income high college, robust
//     avplot percent
//     graph export "avplot_percent.png", replace
// }

********************************************************************************
* 7) Diagnostics des hypothèses OLS
********************************************************************************
* - Test d'hétéroscédasticité
estimates restore m_multiple
estat hettest // effectivement puisque déjà pris en compte par robust

/*
regress csat expense percent income high college region
Breusch-Pagan / Cook-Weisberg test for heteroskedasticity 
         Ho: Constant variance
         Variables: fitted values of csat

         chi2(1)      =     0.02
         Prob > chi2  =   0.8820
*/

* Durbin alternative / Breusch-Godfrey
estat durbinalt
estat bgodfrey, lags(1/4)

// ----------------------------------------------------------
* De manière générale, on peut faire.

	*** Breusch-Pagan / Cook-Weisberg
	hettest

	*** White test (test non paramétrique)
	estat imtest, white

* - Test de spécification

	* 1. Test de Ramsey RESET (ovtest)
	* Principe : vérifie si des variables importantes ont été omises.
	* Hypothèse nulle H0 : le modèle n’a pas de variables omises.
	* Interprétation :
	* - p-value > 0.05 → on ne rejette pas H0 → pas de variable omise détectée.
	* - p-value < 0.05 → on rejette H0 → risque de variables omises.

ovtest

	* 2. Test de Link : on s'attend à _hat sig. et _hatsq non sig.
	* Principe : teste la spécification du modèle.
	* Stata crée deux variables : _hat (valeurs ajustées) et _hatsq (leur carré).
	* Hypothèse nulle H0 : le modèle est correctement spécifié.
	* Interprétation : 
	* - Si _hatsq est non significatif (p-value > 0.05), alors le modèle est bien spécifié.
	* - Si _hatsq est significatif (p-value < 0.05), cela indique une erreur de spécification.

	linktest

* - Multicolinéarité : VIF (Variance Inflation Factors)
	estat vif
* alternativa : vif (commande directe)

* - Points influents : distances de Cook
	predict cooksd, cooksd
	gsort -cooksd
	list csat cooksd in 1/10
	
* Checking for outliers
	regress csat expense percent income high college i.region
	avplot percent
	avplot expense
* For checking the outliers for all variables of the model, type avplots after regression.
	avplots

* - Distribution des résidus ou tests de normalité
	predict residu, resid // pour obtenir le residu
	* Trois graphiques nous aideront à vérifier la normalité des résidus : kdensity , pnorm et qnorm .

	kdensity residu, normal

	pnorm residu

	qnorm residu

	hist residu, kdensity normal

	swilk residu // HO : Distribution normale

	sktest residu   // test de normalité basé sur skewness/kurtosis

 *- Test d'endogénéité et estimation par IV (si suspect d'endogénéité)
	* Exemple hypothétique : weight endogène, mpg instrument
	* Utiliser ivregress 2sls
	ivregress 2sls price (weight = mpg) length
	* Tester endogénéité (Hausman) :
	estat endogenous
* Sauvegarder les données avec prédictions et résidus
	preserve
	keep state csat csat_hat csat_hat_m resid_simple resid_m cooksd percent percent2
	save "states_with_residuals.dta", replace
	restore

********************************************************************************
* 10) Fin du script
********************************************************************************
log close
display "Script termine. Voir 'regression_princeton.log' et les graphiques exportes."

*-----------------------------------------------------------------

/* 
Régression : directives générales
Voici les lignes directrices générales pour la construction d’un modèle de régression suggérées par Gelman et Hill (2007) :

- Assurez-vous d'inclure tous les prédicteurs pertinents, basés sur votre question de recherche, votre théorie et vos connaissances sur le sujet.
- Combinez les prédicteurs qui ont tendance à mesurer la même chose (c'est-à-dire comme un indice).
- Envisager la possibilité d’ajouter des interactions (principalement pour les variables ayant des effets importants)
- Stratégie pour conserver ou supprimer des variables :
	-- Prédicteur non significatif et ayant le signe attendu -> Conserver
	-- Le prédicteur n'est pas significatif et n'a pas le signe attendu -> Supprimez-le
	-- Le prédicteur est significatif et a le signe attendu -> Gardez-le
	-- Le prédicteur est significatif mais n'a pas le signe attendu -> Révisez, vous aurez peut-être besoin de plus de variables, il peut interagir avec une autre variable dans le modèle ou il peut y avoir une erreur dans les données.
*/
* ----------------------------------------------------------------
* FIN du dofile
* ----------------------------------------------------------------
