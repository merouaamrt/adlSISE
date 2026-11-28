---
title: "Étude de cas : prédire une maladie cardiaque par analyse discriminante linéaire"
author: "Meroua Amirat, Yassine Zahi, Mounir Bekkar"
date: "Novembre 2026"
output: md_document
---



## 1. Contexte, objectif et données

Le jeu `heart_disease` (base de Cleveland, UCI Machine Learning Repository,
licence CC BY 4.0) décrit 303 patients qui ont passé une
coronarographie. L'objectif est de **prédire la présence d'une maladie
cardiaque** (variable `disease`, valeurs `no` / `yes`) à partir de
13 variables cliniques, avec la classe `ADL` du
package `adlSISE` (analyse discriminante linéaire prédictive).

Les variables explicatives sont :

| Variable | Type | Signification |
|---|---|---|
| `age` | numérique | âge en années |
| `sex` | qualitative | `female` / `male` |
| `cp` | qualitative | type de douleur thoracique |
| `trestbps` | numérique | pression artérielle au repos (mm Hg) |
| `chol` | numérique | cholestérol sérique (mg/dl) |
| `fbs` | qualitative | glycémie à jeun > 120 mg/dl |
| `restecg` | qualitative | électrocardiogramme au repos |
| `thalach` | numérique | fréquence cardiaque maximale atteinte |
| `exang` | qualitative | angine induite par l'effort |
| `oldpeak` | numérique | sous-décalage du segment ST à l'effort |
| `slope` | qualitative | pente du segment ST à l'effort |
| `ca` | numérique | nombre de gros vaisseaux colorés (0 à 3) |
| `thal` | qualitative | résultat de la scintigraphie au thallium |


``` r
# structure du jeu brut
str(heart_disease)
```

```
#> 'data.frame':	303 obs. of  14 variables:
#>  $ age     : num  63 67 67 37 41 56 62 57 63 53 ...
#>  $ sex     : Factor w/ 2 levels "female","male": 2 2 2 2 1 2 1 1 2 2 ...
#>  $ cp      : Factor w/ 4 levels "typical_angina",..: 1 4 4 3 2 2 4 4 4 4 ...
#>  $ trestbps: num  145 160 120 130 130 120 140 120 130 140 ...
#>  $ chol    : num  233 286 229 250 204 236 268 354 254 203 ...
#>  $ fbs     : Factor w/ 2 levels "no","yes": 2 1 1 1 1 1 1 1 1 2 ...
#>  $ restecg : Factor w/ 3 levels "normal","st_t_abnormality",..: 3 3 3 1 3 1 3 1 3 3 ...
#>  $ thalach : num  150 108 129 187 172 178 160 163 147 155 ...
#>  $ exang   : Factor w/ 2 levels "no","yes": 1 2 2 1 1 1 1 2 1 2 ...
#>  $ oldpeak : num  2.3 1.5 2.6 3.5 1.4 0.8 3.6 0.6 1.4 3.1 ...
#>  $ slope   : Factor w/ 3 levels "upsloping","flat",..: 3 2 2 3 1 1 3 1 2 3 ...
#>  $ ca      : num  0 3 2 0 0 0 2 0 1 0 ...
#>  $ thal    : Factor w/ 3 levels "normal","fixed_defect",..: 2 1 3 1 1 1 1 1 3 3 ...
#>  $ disease : Factor w/ 2 levels "no","yes": 1 2 2 1 1 1 2 1 2 2 ...
```

### Valeurs manquantes

`ADL` refuse les valeurs manquantes : on retire donc les lignes incomplètes
avec `na.omit()`.


``` r
manquantes <- colSums(is.na(heart_disease))
manquantes[manquantes > 0]
```

```
#>   ca thal 
#>    4    2
```

``` r
coeur <- na.omit(heart_disease)
```

Les 6 valeurs manquantes (variables `ca` et `thal`)
touchent 6 lignes, qui sont retirées : il
reste **297 patients**, soit
2,0 % de données en
moins. C'est peu, mais ce choix suppose que les données manquent « au hasard ».

### Une modalité très rare


``` r
table(coeur$restecg, coeur$disease)
```

```
#>                   
#>                    no yes
#>   normal           92  55
#>   st_t_abnormality  1   3
#>   lv_hypertrophy   67  79
```

La modalité `st_t_abnormality` de `restecg` ne compte que
4 patients. Son coefficient serait
estimé sur une poignée d'individus, donc très instable, et elle peut
disparaître entièrement d'un échantillon d'apprentissage (voir la section 3).
On **regroupe** donc les deux modalités anormales de `restecg` en une seule
(`abnormal`) ; `normal` reste la modalité de référence. C'est un choix de
cette étude de cas, pas une propriété du jeu.


``` r
# on garde la variable d'origine pour la vérification de la section 3
restecg_origine <- coeur$restecg
coeur$restecg <- factor(ifelse(coeur$restecg == "normal", "normal", "abnormal"),
                        levels = c("normal", "abnormal"))
table(coeur$disease)
```

```
#> 
#>  no yes 
#> 160 137
```

La cible est assez équilibrée : 46,1 % de
patients malades.

## 2. Découpage apprentissage / test

On réserve 30 % des patients pour le test, en tirant séparément dans chaque
classe (découpage **stratifié**) pour conserver les proportions. La graine est
fixée pour que le résultat soit reproductible.


``` r
set.seed(2024)
# 30 % de chaque classe va dans l'échantillon de test (R de base)
indices_test <- unlist(lapply(split(seq_len(nrow(coeur)), coeur$disease),
                              function(i) sample(i, size = round(0.3 * length(i)))))
test <- coeur[indices_test, ]
app  <- coeur[-indices_test, ]

variables <- setdiff(names(coeur), "disease")
X_app <- app[, variables];  y_app <- app$disease
X_test <- test[, variables]; y_test <- test$disease

knitr::kable(rbind(Apprentissage = table(y_app), Test = table(y_test)))
```



|              |  no| yes|
|:-------------|---:|---:|
|Apprentissage | 112|  96|
|Test          |  48|  41|

L'apprentissage compte 208 patients et le test 89. Le
test n'est utilisé qu'à la fin, pour évaluer le modèle choisi.

## 3. Vérification : faut-il vraiment regrouper `restecg` ?

On ajuste le modèle complet sur l'apprentissage avec les trois modalités
d'origine de `restecg`, puis on lance une validation croisée à 5 plis en
notant les avertissements éventuels.


``` r
X_essai <- X_app
X_essai$restecg <- droplevels(restecg_origine[-indices_test])
table(X_essai$restecg, y_app)
```

```
#>                   y_app
#>                    no yes
#>   normal           67  39
#>   st_t_abnormality  1   1
#>   lv_hypertrophy   44  56
```

``` r
m_essai <- ADL$new()$fit(X_essai, y_app)          # l'ajustement fonctionne
m_essai$coefficients["restecg_st_t_abnormality", ]
```

```
#>        no       yes 
#> -7.385158 -6.400822
```

``` r
avertissements <- character(0)
cv_essai <- withCallingHandlers(
  m_essai$cross_validate(X_essai, y_app, folds = 5, seed = 1),
  warning = function(w) {
    avertissements <<- c(avertissements, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
unique(avertissements)
```

```
#> [1] "Modalite inconnue pour restecg : traitee comme la reference."
```



**L'ajustement fonctionne** : la modalité est présente chez
2 patients de l'apprentissage et reçoit un coefficient. Le
problème vient de la **validation croisée** : dans 1 pli, tous les patients `st_t_abnormality` tombent dans la partie test, et le modèle du pli est appris sans la modalité. Avec les versions précédentes du package, la colonne indicatrice de ce pli était entièrement nulle, la matrice de covariance intra-classes n'était plus inversible et c'est ce pli qui faisait échouer le calcul. Depuis la correction de l'`Encodeur` (les modalités absentes de l'apprentissage sont ignorées), le calcul aboutit : les patients concernés sont classés comme s'ils avaient la modalité de référence, avec l'avertissement ci-dessus (erreur de validation croisée : 20,2 %).

Même sans erreur, un coefficient appris sur 2 patients n'a
pas de sens statistique : le **regroupement reste justifié** pour la
stabilité et pour l'interprétation. La suite utilise `restecg` regroupée.

## 4. Un premier modèle : `$fit()`, `$print()` et `$summary()`

On ajuste d'abord le modèle sur toutes les variables, sans sélection.


``` r
m_complet <- ADL$new(priors = "proportional", selection = "none")
m_complet$fit(X_app, y_app)
m_complet$print()
```

```
#> Analyse Discriminante Lineaire
#> 
#> Observations : 208 
#> Variables    : 13 
#> Classes      : no (112), yes (96) 
#> 
#> Fonctions de classement :
#>                                 no         yes
#> constant               -126.651962 -129.136709
#> age                       0.988669    0.967633
#> sex_male                  5.717717    7.046512
#> cp_atypical_angina       21.187309   21.424444
#> cp_non_anginal           22.609925   22.093114
#> cp_asymptomatic          26.152464   27.237104
#> trestbps                  0.433599    0.451806
#> chol                      0.036626    0.038287
#> fbs_yes                  -2.643871   -3.086251
#> restecg_abnormal         -3.411615   -2.963908
#> thalach                   0.678043    0.654725
#> exang_yes                 7.997043    9.006376
#> oldpeak                  -0.527448   -0.212636
#> slope_flat               10.116266   10.922735
#> slope_downsloping        11.377626   10.967118
#> ca                       -1.181983   -0.033863
#> thal_fixed_defect         3.434708    4.339585
#> thal_reversible_defect   -1.415481    0.498483
```

**Lecture de `$print()`.** L'affichage court rappelle le nombre de patients,
le nombre de variables d'origine (13), les classes avec
leurs effectifs, puis les **fonctions de classement** : une colonne par
classe, une ligne par variable après recodage des qualitatives en
indicatrices 0/1 (d'où 17 lignes en plus de
la constante). Un patient est affecté à la classe dont le score
(constante + somme des coefficients × valeurs) est le plus élevé.


``` r
m_complet$summary()
```

```
#> ==================================================
#>   Analyse Discriminante Lineaire - Resume
#> ==================================================
#> 
#> Observations : 208 
#> Classes      : no (112), yes (96) 
#> Priors       : no = 0.5385, yes = 0.4615 
#> 
#> --- Evaluation globale ---
#> Lambda de Wilks      : 0.480465
#> F de Rao             : 12.0853   ddl = (17, 190)   p-value = < 2.2e-16
#> Khi-deux de Bartlett : 144.7675   ddl = 17   p-value = < 2.2e-16
#> 
#> --- Fonctions de classement et pertinence des variables ---
#>                               no       yes Wilks.L Partial.L       F   p.value
#> age                     0.988669  0.967633 0.48195   0.99692  0.5865 4.447e-01
#> sex_male                5.717717  7.046512 0.49642   0.96786  6.3103 1.284e-02
#> cp_atypical_angina     21.187309 21.424444 0.48062   0.99967  0.0618 8.040e-01
#> cp_non_anginal         22.609925 22.093114 0.48135   0.99817  0.3485 5.557e-01
#> cp_asymptomatic        26.152464 27.237104 0.48416   0.99237  1.4617 2.282e-01
#> trestbps                0.433599  0.451806 0.48481   0.99104  1.7186 1.915e-01
#> chol                    0.036626  0.038287 0.48085   0.99921  0.1501 6.988e-01
#> fbs_yes                -2.643871 -3.086251 0.48170   0.99744  0.4871 4.861e-01
#> restecg_abnormal       -3.411615 -2.963908 0.48292   0.99491  0.9714 3.256e-01
#> thalach                 0.678043  0.654725 0.48897   0.98261  3.3625 6.826e-02
#> exang_yes               7.997043  9.006376 0.48891   0.98273  3.3388 6.923e-02
#> oldpeak                -0.527448 -0.212636 0.48518   0.99029  1.8628 1.739e-01
#> slope_flat             10.116266 10.922735 0.48659   0.98740  2.4238 1.212e-01
#> slope_downsloping      11.377626 10.967118 0.48086   0.99918  0.1554 6.939e-01
#> ca                     -1.181983 -0.033863 0.53212   0.90292 20.4276 1.087e-05
#> thal_fixed_defect       3.434708  4.339585 0.48252   0.99573  0.8143 3.680e-01
#> thal_reversible_defect -1.415481  0.498483 0.51332   0.93599 12.9942 3.991e-04
#> constante : no = -126.651962, yes = -129.136709 
#> 
#> --- Matrice de confusion (donnees d'apprentissage) ---
#>        predit
#> observe  no yes
#>     no  100  12
#>     yes  19  77
#> 
#> Taux d'erreur en resubstitution : 0.1490
#> (estimation optimiste : utilisez $cross_validate() pour une mesure honnete)
```

**Lecture de `$summary()`.** Le résumé détaillé ajoute :

- les **probabilités a priori** (ici proportionnelles aux effectifs) ;
- l'**évaluation globale** : lambda de Wilks, F de Rao et khi-deux de
  Bartlett, qui testent l'égalité des centres de classes (détaillés en
  section 10) ;
- pour chaque variable, les coefficients des deux fonctions et les **tests
  partiels** (`Wilks.L`, `Partial.L`, F, p-value) : ce que la variable
  apporte en plus de toutes les autres ;
- la **matrice de confusion** sur l'apprentissage et le taux d'erreur en
  resubstitution
  (14,9 %), signalé comme
  optimiste : il est mesuré sur les patients qui ont servi à estimer le
  modèle.

## 5. Trois modèles et choix par validation croisée répétée

On compare le modèle complet à deux modèles avec sélection pas à pas
(forward et backward, seuil alpha = 0,05). Une seule validation croisée
dépend du découpage en plis : on la **répète 10 fois** (graines 1 à 10, 5
plis à chaque fois) et on résume les 10 taux d'erreur par leur moyenne et
leur écart-type. La sélection de variables est refaite dans chaque pli.


``` r
specs <- c("Sans sélection" = "none", "Forward" = "forward", "Backward" = "backward")
modeles <- lapply(specs, function(s) {
  ADL$new(priors = "proportional", selection = s, alpha = 0.05)$fit(X_app, y_app)
})

# validation croisée répétée : 10 répétitions de 5 plis (mêmes plis pour les 3 modèles)
repetitions <- 1:10
cv_rep <- sapply(modeles, function(m) {
  sapply(repetitions, function(r) m$cross_validate(X_app, y_app, folds = 5, seed = r)$error)
})

taux_err <- function(cm) 1 - sum(diag(cm)) / sum(cm)
comparaison <- data.frame(
  Modèle = names(modeles),
  `Variables retenues` = sapply(modeles, function(m) length(m$selected_variables)),
  `Erreur resubstitution` = sapply(modeles, function(m) taux_err(m$confusion)),
  `Erreur VC (moyenne)` = colMeans(cv_rep),
  `Erreur VC (écart-type)` = apply(cv_rep, 2, sd),
  check.names = FALSE, row.names = NULL)
tab(comparaison)
```



|Modèle         | Variables retenues| Erreur resubstitution| Erreur VC (moyenne)| Erreur VC (écart-type)|
|:--------------|------------------:|---------------------:|-------------------:|----------------------:|
|Sans sélection |                 17|                0,1490|              0,1942|                 0,0144|
|Forward        |                  7|                0,1683|              0,2120|                 0,0141|
|Backward       |                  7|                0,1683|              0,2101|                 0,0111|



**Choix du modèle.** On retient le modèle de plus faible erreur moyenne en
validation croisée, sauf si un modèle plus simple fait presque aussi bien
(à moins d'un écart-type : règle dite « d'un écart-type »). Le test n'est pas
utilisé pour choisir : sinon il ne serait plus indépendant.

Le modèle de plus faible erreur est « Sans sélection »
(19,4 % ± 1,4 %). Les autres modèles font moins bien (21,2 % pour forward, 21,0 % pour backward), avec un écart supérieur à l'écart-type des répétitions : aucun modèle plus simple ne fait presque aussi bien.
Sur les 10 répétitions (mêmes plis pour tous les modèles), le modèle complet fait mieux que forward 7 fois sur 10. Le modèle retenu est **« Sans sélection »**.

### Variables retenues par la sélection


``` r
for (nom in names(modeles)) {
  cat(nom, ":", paste(modeles[[nom]]$selected_variables, collapse = ", "), "\n\n")
}
```

```
#> Sans sélection : age, sex_male, cp_atypical_angina, cp_non_anginal, cp_asymptomatic, trestbps, chol, fbs_yes, restecg_abnormal, thalach, exang_yes, oldpeak, slope_flat, slope_downsloping, ca, thal_fixed_defect, thal_reversible_defect 
#> 
#> Forward : thal_reversible_defect, ca, exang_yes, cp_asymptomatic, slope_flat, sex_male, thalach 
#> 
#> Backward : sex_male, cp_asymptomatic, thalach, exang_yes, slope_flat, ca, thal_reversible_defect
```

``` r
memes <- setequal(modeles[["Forward"]]$selected_variables,
                  modeles[["Backward"]]$selected_variables)
memes
```

```
#> [1] TRUE
```

**Forward et backward donnent exactement le même modèle** sur l'apprentissage : les mêmes 7 variables, seulement trouvées dans un ordre différent. Leurs erreurs de validation croisée diffèrent un peu, car dans chaque pli la sélection est refaite sur un sous-échantillon et les deux méthodes n'y aboutissent pas toujours au même résultat.

**La sélection porte sur les indicatrices, pas sur les variables
d'origine.** Chaque modalité (hors référence) d'une variable qualitative est
une colonne 0/1 testée séparément. Garder certaines indicatrices et pas les
autres revient à **regrouper des modalités** :


``` r
categories <- Filter(Negate(is.null), Encodeur$new()$fit(X_app)$categories)
retenues <- modeles[["Forward"]]$selected_variables
for (v in names(categories)) {
  niv <- categories[[v]]
  gardees <- niv[-1][paste0(v, "_", niv[-1]) %in% retenues]
  if (length(gardees) == 0) {
    cat("- `", v, "` : aucune indicatrice retenue, la variable sort du modèle.\n", sep = "")
  } else if (length(gardees) < length(niv) - 1) {
    autres <- setdiff(niv, gardees)
    cat("- `", v, "` : ", if (length(gardees) > 1) "seules les indicatrices " else "seule l'indicatrice ",
        paste0("« ", gardees, " »", collapse = ", "),
        if (length(gardees) > 1) " sont gardées" else " est gardée",
        " ; cela revient à regrouper ", v, " en ",
        paste0("« ", gardees, " »", collapse = " / "), " contre « autres » (",
        paste(autres, collapse = ", "), ").\n", sep = "")
  } else {
    cat("- `", v, "` : ", if (length(niv) > 2) paste0("ses ", length(niv) - 1, " indicatrices sont gardées")
        else "son unique indicatrice est gardée", ", la variable est conservée entière.\n", sep = "")
  }
}
```

- `sex` : son unique indicatrice est gardée, la variable est conservée entière.
- `cp` : seule l'indicatrice « asymptomatic » est gardée ; cela revient à regrouper cp en « asymptomatic » contre « autres » (typical_angina, atypical_angina, non_anginal).
- `fbs` : aucune indicatrice retenue, la variable sort du modèle.
- `restecg` : aucune indicatrice retenue, la variable sort du modèle.
- `exang` : son unique indicatrice est gardée, la variable est conservée entière.
- `slope` : seule l'indicatrice « flat » est gardée ; cela revient à regrouper slope en « flat » contre « autres » (upsloping, downsloping).
- `thal` : seule l'indicatrice « reversible_defect » est gardée ; cela revient à regrouper thal en « reversible_defect » contre « autres » (normal, fixed_defect).

Par exemple, garder seulement `cp_asymptomatic` revient à opposer les
patients sans douleur thoracique (`asymptomatic`) à tous les autres types de
douleur, qui partagent alors le même effet. Le regroupement est cohérent avec
les données : dans l'apprentissage,
71 % des patients
`asymptomatic` sont malades, contre
25 % pour les autres
types de douleur. Mais c'est un regroupement fait par l'algorithme, sans
validation clinique : il faut le lire comme tel.

### Historique de la sélection


``` r
tab(modeles[["Forward"]]$selection_history, row.names = FALSE)
```



| step|variable               | Wilks.L| R2.partiel|       F| p.value|
|----:|:----------------------|-------:|----------:|-------:|-------:|
|    1|thal_reversible_defect |  0,7819|     0,2181| 57,4749|  0,0000|
|    2|ca                     |  0,6617|     0,1537| 37,2184|  0,0000|
|    3|exang_yes              |  0,5815|     0,1212| 28,1450|  0,0000|
|    4|cp_asymptomatic        |  0,5553|     0,0451|  9,5914|  0,0022|
|    5|slope_flat             |  0,5367|     0,0335|  6,9947|  0,0088|
|    6|sex_male               |  0,5151|     0,0403|  8,4313|  0,0041|
|    7|thalach                |  0,5047|     0,0201|  4,0975|  0,0443|

``` r
h_back <- modeles[["Backward"]]$selection_history
if (is.null(h_back)) cat("Aucune variable retirée.\n") else tab(h_back, row.names = FALSE)
```



| step|variable           | Wilks.L| R2.partiel|      F| p.value|
|----:|:------------------|-------:|----------:|------:|-------:|
|    1|cp_atypical_angina |  0,4806|     0,0003| 0,0618|  0,8040|
|    2|chol               |  0,4810|     0,0008| 0,1532|  0,6959|
|    3|slope_downsloping  |  0,4815|     0,0011| 0,2103|  0,6471|
|    4|age                |  0,4828|     0,0025| 0,4928|  0,4835|
|    5|fbs_yes            |  0,4845|     0,0035| 0,6777|  0,4114|
|    6|thal_fixed_defect  |  0,4862|     0,0035| 0,6906|  0,4070|
|    7|restecg_abnormal   |  0,4879|     0,0036| 0,7036|  0,4026|
|    8|cp_non_anginal     |  0,4923|     0,0089| 1,7667|  0,1853|
|    9|oldpeak            |  0,4964|     0,0082| 1,6347|  0,2025|
|   10|trestbps           |  0,5047|     0,0166| 3,3593|  0,0683|

Le forward ajoute 7 variables
une à une (celle qui fait le plus baisser le lambda de Wilks, tant que sa
p-value reste sous 0,05). Le backward part des
17 indicatrices et variables et en retire
10, de la moins utile à la plus
utile.

## 6. Évaluation du modèle retenu sur le jeu de test


``` r
cm_app <- meilleur$confusion                      # apprentissage : propriété $confusion
pred_test <- meilleur$predict(X_test)
cm_test <- table(observe = y_test, predit = pred_test)
cm_app
```

```
#>        predit
#> observe  no yes
#>     no  100  12
#>     yes  19  77
```

``` r
cm_test
```

```
#>        predit
#> observe no yes
#>     no  44   4
#>     yes  5  36
```

``` r
# sensibilité et spécificité ("yes" = malade = classe positive)
vp <- cm_test["yes", "yes"]; fn <- cm_test["yes", "no"]
vn <- cm_test["no", "no"];   fp <- cm_test["no", "yes"]
erreur_test <- (fp + fn) / sum(cm_test)
sensibilite <- vp / (vp + fn)
specificite <- vn / (vn + fp)
ic <- binom.test(fp + fn, sum(cm_test))$conf.int   # intervalle de confiance à 95 %
cv_meilleur <- cv_rep[, nom_meilleur]
```

(Lignes : classe observée ; colonnes : classe prédite.)

Sur le test, le taux d'erreur est de **10,1 %**
(9 erreurs sur 89 patients). La **sensibilité** vaut
87,8 % (36 malades détectés sur 41) et la
**spécificité** 91,7 % (44 patients sains reconnus sur
48). Le test est petit : l'intervalle de confiance à 95 % de
l'erreur va de 4,7 % à 18,3 %.


``` r
tab(data.frame(
  Estimation = c("Resubstitution (apprentissage)",
                 "Validation croisée 10 × 5 plis (apprentissage, moyenne)", "Test"),
  `Taux d'erreur` = c(taux_err(cm_app), mean(cv_meilleur), erreur_test),
  check.names = FALSE))
```



|Estimation                                              | Taux d'erreur|
|:-------------------------------------------------------|-------------:|
|Resubstitution (apprentissage)                          |        0,1490|
|Validation croisée 10 × 5 plis (apprentissage, moyenne) |        0,1942|
|Test                                                    |        0,1011|

L'erreur de resubstitution (14,9 %) est **optimiste** :
le modèle est évalué sur les patients qui ont servi à estimer ses
coefficients. La validation croisée (chaque patient est prédit par un modèle
qui ne l'a pas vu) et le test mesurent la capacité à prédire de nouveaux
patients.
Ici, l'erreur de test (10,1 %) est plus basse que la validation croisée (19,4 %) : ce n'est pas contradictoire. Avec 89 patients, l'erreur de test varie beaucoup d'un découpage à l'autre (voir l'intervalle de confiance) et ce découpage-ci a pu être favorable. La validation croisée répétée, qui utilise tous les patients d'apprentissage à tour de rôle, est l'estimation la plus stable.

### Probabilités a posteriori de quelques patients du test

`$predict_proba()` donne, pour chaque patient, la probabilité de chaque
classe. On en montre cinq : les deux plus nets, le plus incertain, et deux
autres (dont une erreur s'il y en a).


``` r
proba <- meilleur$predict_proba(X_test)
p_yes <- proba[, "yes"]
erreurs <- which(pred_test != y_test)
choix <- unique(c(which.min(p_yes), which.max(p_yes), which.min(abs(p_yes - 0.5)),
                  utils::head(erreurs, 1), seq_along(p_yes)))[1:5]
exemples <- data.frame(Observé = y_test[choix], `P(no)` = proba[choix, "no"],
                       `P(yes)` = proba[choix, "yes"], Prédit = pred_test[choix],
                       check.names = FALSE, row.names = NULL)
tab(exemples, digits = 3)
```



|Observé | P(no)| P(yes)|Prédit |
|:-------|-----:|------:|:------|
|no      | 0,996|  0,004|no     |
|yes     | 0,001|  0,999|yes    |
|no      | 0,504|  0,496|no     |
|no      | 0,370|  0,630|yes    |
|no      | 0,845|  0,155|no     |

Les deux premiers patients sont classés avec une quasi-certitude
(P(yes) = 0,004 et 0,999). Le
troisième est le plus incertain du test (P(yes) = 0,496) :
la décision (classe de plus forte probabilité, soit un seuil de 0,5) se joue
presque à pile ou face, et un médecin traiterait ce cas avec prudence.
Le patient de la ligne 4 est une erreur : observé « no », il reçoit une probabilité de maladie de 0,630 et est classé « yes ».
Sur le
test, 14 patients ont une probabilité entre
0,3 et 0,7. Les probabilités sont donc plus informatives que la seule classe
prédite.


``` r
op <- par(mar = c(4.5, 4.5, 3, 1))
cassures <- seq(0, 1, by = 0.05)
hist(p_yes[y_test == "no"], breaks = cassures, col = grDevices::adjustcolor("#2c7fb8", 0.5),
     border = "white", ylim = c(0, max(table(cut(p_yes, cassures))) + 3),
     xlab = "P(maladie) prédite", ylab = "Nombre de patients",
     main = "Probabilités a posteriori sur le test")
hist(p_yes[y_test == "yes"], breaks = cassures, add = TRUE,
     col = grDevices::adjustcolor("#d95f0e", 0.5), border = "white")
abline(v = 0.5, lty = 2)
legend("topleft", inset = c(0.12, 0), bty = "n", fill = grDevices::adjustcolor(c("#2c7fb8", "#d95f0e"), 0.5),
       legend = c("observé : sain (no)", "observé : malade (yes)"))
```

![Probabilité a posteriori de maladie sur le test, selon la classe observée.](figures/distribution-proba-1.png)

``` r
par(op)
```

81 % des patients sains ont une
probabilité de maladie inférieure à 0,2 et
73 % des malades une probabilité
supérieure à 0,8 ; les 9 erreurs sont les patients situés du
mauvais côté du seuil 0,5.

### Courbe ROC

La décision « classe la plus probable » revient à un seuil de 0,5 sur
P(yes). En faisant varier ce seuil, on obtient la courbe ROC : sensibilité en
fonction de 1 − spécificité.


``` r
seuils <- sort(unique(c(0, p_yes, 1)), decreasing = TRUE)
sens <- sapply(seuils, function(s) mean(p_yes[y_test == "yes"] >= s))
fpr  <- sapply(seuils, function(s) mean(p_yes[y_test == "no"] >= s))
# AUC = probabilité qu'un malade ait un score plus élevé qu'un patient sain
auc <- mean(outer(p_yes[y_test == "yes"], p_yes[y_test == "no"], ">") +
            0.5 * outer(p_yes[y_test == "yes"], p_yes[y_test == "no"], "=="))
op <- par(mar = c(4.5, 4.5, 3, 1), pty = "s")
plot(fpr, sens, type = "s", lwd = 2, col = "#1f4e79", xlim = c(0, 1), ylim = c(0, 1),
     xlab = "1 - spécificité", ylab = "Sensibilité",
     main = paste0("Courbe ROC (AUC = ", num(auc, 3), ")"))
abline(0, 1, lty = 3, col = "grey50")
points(1 - specificite, sensibilite, pch = 19, cex = 1.4, col = "#d95f0e")
text(1 - specificite, sensibilite, "seuil 0,5", pos = 1)
```

![Courbe ROC du modèle retenu sur le jeu de test.](figures/roc-1.png)

``` r
par(op)
```

L'aire sous la courbe (AUC) vaut **0,946** : un patient malade
tiré au hasard a une probabilité de 94,6 % d'avoir un score plus élevé
qu'un patient sain tiré au hasard (0,5 = hasard, 1 = séparation parfaite). Le
point orange est le seuil de 0,5 utilisé par `$predict()` ; baisser le seuil
détecterait plus de malades, au prix de plus de fausses alertes (voir la
section 8).

### Les individus sur l'axe discriminant : `$plot()`


``` r
meilleur$plot()
```

![Distribution des deux classes sur l'axe discriminant (apprentissage).](figures/plot-axe-1.png)

Avec deux classes, il n'y a qu'**un seul axe discriminant** : la
combinaison linéaire des variables qui sépare le mieux les malades des
sains. `$plot()` montre la distribution de chaque classe sur cet axe ; leur
recouvrement, au centre, correspond aux patients difficiles à classer. Avec
trois classes ou plus, `$plot()` afficherait le nuage des individus sur les
deux premiers axes, avec la part du pouvoir discriminant de chaque axe
(valeurs propres de W<sup>-1</sup>B, dans `$eigenvalues`). Les coordonnées
des individus sont disponibles dans `$coordinates`.

## 7. Un patient fictif

On applique le modèle à un nouveau patient (fictif) : homme de 58 ans, sans
douleur thoracique typique (`asymptomatic`), angine à l'effort, deux
vaisseaux colorés et un défaut réversible à la scintigraphie.


``` r
patient <- data.frame(age = 58, sex = "male", cp = "asymptomatic", trestbps = 140,
                      chol = 260, fbs = "no", restecg = "abnormal", thalach = 130,
                      exang = "yes", oldpeak = 2, slope = "flat", ca = 2,
                      thal = "reversible_defect")
meilleur$predict(patient)
```

```
#> [1] yes
#> Levels: no yes
```

``` r
round(meilleur$predict_proba(patient), 4)
```

```
#>          no    yes
#> [1,] 0.0031 0.9969
```



Le modèle le classe **malade** avec
une probabilité de maladie de 99,7 %. Ce profil cumule plusieurs
des facteurs les plus discriminants (voir la section 10) :
la prédiction est très nette.
Il suffit d'un `data.frame` avec les mêmes colonnes que l'apprentissage ; les
variables qualitatives peuvent être données en texte, l'`Encodeur` refait le
même recodage qu'au `$fit()`.

## 8. Choix des probabilités a priori

Par défaut, les priors sont **proportionnels** aux effectifs de
l'apprentissage. On les compare à des priors **uniformes** (0,5 / 0,5) et,
pour la discussion, à des priors qui favorisent la maladie (0,3 / 0,7).


``` r
spec_meilleur <- specs[[nom_meilleur]]
priors_essais <- list(Proportionnels = "proportional", Uniformes = "uniform",
                      `Favorables à « yes » (0,3 / 0,7)` = c(0.3, 0.7))
res_priors <- t(sapply(priors_essais, function(pr) {
  m <- ADL$new(priors = pr, selection = spec_meilleur)$fit(X_app, y_app)
  cm <- table(y_test, m$predict(X_test))
  c(`P(yes) a priori` = unname(m$priors["yes"]), `Erreur test` = taux_err(cm),
    Sensibilité = cm["yes", "yes"] / sum(cm["yes", ]),
    Spécificité = cm["no", "no"] / sum(cm["no", ]),
    `Prédictions changées` = sum(m$predict(X_test) != pred_test))
}))
tab(res_priors, digits = 3)
```



|                                 | P(yes) a priori| Erreur test| Sensibilité| Spécificité| Prédictions changées|
|:--------------------------------|---------------:|-----------:|-----------:|-----------:|--------------------:|
|Proportionnels                   |           0,462|       0,101|       0,878|       0,917|                    0|
|Uniformes                        |           0,500|       0,112|       0,878|       0,896|                    1|
|Favorables à « yes » (0,3 / 0,7) |           0,700|       0,146|       0,902|       0,812|                    6|

Les classes étant presque équilibrées
(46,2 % de malades), passer des priors proportionnels
aux priors uniformes ne modifie que
1 prédiction du test.
Le choix des priors compte davantage dans un **diagnostic médical** : un faux
négatif (malade non détecté) est bien plus grave qu'un faux positif, qui
mène seulement à des examens complémentaires. Augmenter le prior de la
maladie déplace la frontière de décision : avec 0,3 / 0,7, la sensibilité
passe de 87,8 % à
90,2 % et la spécificité de
91,7 % à 81,2 %.
C'est le même compromis que de baisser le seuil sur la courbe ROC.

## 9. Vérifications : `MASS::lda` et `MASS::qda`

### Mêmes résultats que `MASS::lda`

On vérifie que `adlSISE` donne les mêmes résultats que la référence
`MASS::lda` sur les mêmes données : mêmes variables (recodées en indicatrices
avec `Encodeur`, comme le fait `ADL`) et mêmes probabilités a priori
(proportions de l'apprentissage, valeur par défaut de `lda`).


``` r
enc <- Encodeur$new()
M_app  <- enc$fit_transform(X_app)
M_test <- enc$transform(X_test)
colonnes <- meilleur$selected_variables

ajust_lda <- MASS::lda(M_app[, colonnes, drop = FALSE], grouping = y_app)
pred_lda <- predict(ajust_lda, M_test[, colonnes, drop = FALSE])

ecart_proba <- max(abs(unname(pred_lda$posterior) - unname(proba)))
memes_classes <- all(as.character(pred_lda$class) == as.character(pred_test))
ecart_proba
```

```
#> [1] 6.77236e-15
```

``` r
memes_classes
```

```
#> [1] TRUE
```

Sur les 89 patients du test, l'écart maximal entre les
probabilités a posteriori de `ADL` et de `lda` est
inférieur à 10<sup>-10</sup> (erreur d'arrondi machine)
et les classes prédites sont
identiques pour tous les patients.

### L'hypothèse d'égalité des covariances : comparaison avec `MASS::qda`

L'ADL suppose la **même matrice de covariance dans chaque classe**.
L'analyse discriminante quadratique (`MASS::qda`) estime une matrice par
classe et lève cette hypothèse. Si les covariances étaient très différentes,
la QDA devrait mieux prédire.


``` r
ajust_qda <- tryCatch(MASS::qda(M_app[, colonnes, drop = FALSE], grouping = y_app),
                      error = function(e) conditionMessage(e))
qda_ok <- !is.character(ajust_qda)
if (qda_ok) {
  err_qda_test <- mean(predict(ajust_qda, M_test[, colonnes, drop = FALSE])$class != y_test)
  # leave-one-out sur l'apprentissage (option CV = TRUE de MASS)
  loo_qda <- mean(MASS::qda(M_app[, colonnes, drop = FALSE], y_app, CV = TRUE)$class != y_app)
  loo_lda <- mean(MASS::lda(M_app[, colonnes, drop = FALSE], y_app, CV = TRUE)$class != y_app)
  tab(data.frame(Méthode = c("ADL (covariance commune)", "QDA (une covariance par classe)"),
                 `Erreur leave-one-out` = c(loo_lda, loo_qda),
                 `Erreur test` = c(erreur_test, err_qda_test), check.names = FALSE))
} else {
  ajust_qda
}
```



|Méthode                         | Erreur leave-one-out| Erreur test|
|:-------------------------------|--------------------:|-----------:|
|ADL (covariance commune)        |               0,1875|      0,1011|
|QDA (une covariance par classe) |               0,2260|      0,1461|

La QDA fait **moins bien** que l'ADL (22,6 % contre 18,8 % en leave-one-out, 14,6 % contre 10,1 % sur le test). Avec 17 variables, elle estime deux matrices de covariance (306 paramètres) sur 208 patients et sur-apprend. L'hypothèse de covariance commune n'est sans doute pas exactement vraie, mais elle **ne pénalise pas la prédiction** : l'ADL est le meilleur compromis ici.

## 10. Interprétation

### Qualité globale : lambda de Wilks, F de Rao, khi-deux de Bartlett


``` r
w <- meilleur$wilks
unlist(w)
```

```
#>           lambda                F              df1              df2 
#>     4.804655e-01     1.208529e+01     1.700000e+01     1.900000e+02 
#>          p_value         bartlett      bartlett_df bartlett_p_value 
#>     3.053101e-22     1.447675e+02     1.700000e+01     2.576383e-22
```

Le lambda de Wilks du modèle « Sans sélection » vaut
0,4805 : c'est le rapport des déterminants des covariances
intra-classes et totale. Plus il est proche de 0, plus les classes sont
séparées ; proche de 1, elles ne le sont pas. Le F de Rao vaut
12,09 avec 17 et 190 degrés de
liberté (p-value < 0,001), et le khi-deux de Bartlett
144,77 (p-value < 0,001) : les classes
« malade » et « sain » diffèrent de façon très significative sur l'ensemble
des variables.
Avec **deux classes, le F de Rao est exact** (il coïncide avec le test du T² de Hotelling) ; il n'est approché que pour 4 classes ou plus, avec au moins 3 variables. Le khi-deux de Bartlett, lui, reste une approximation pour grands échantillons.

### Pertinence de chaque variable

Pour chaque variable, `$variable_tests` donne le lambda de Wilks du modèle
privé de la variable (`Wilks.L`), le lambda partiel (`Partial.L`, plus il est
petit, plus la variable apporte), la statistique F et sa p-value.


``` r
vt <- meilleur$variable_tests
tab(vt[order(-vt$F), ])
```



|                       | Wilks.L| Partial.L|       F| p.value|
|:----------------------|-------:|---------:|-------:|-------:|
|ca                     |  0,5321|    0,9029| 20,4276|  0,0000|
|thal_reversible_defect |  0,5133|    0,9360| 12,9942|  0,0004|
|sex_male               |  0,4964|    0,9679|  6,3103|  0,0128|
|thalach                |  0,4890|    0,9826|  3,3625|  0,0683|
|exang_yes              |  0,4889|    0,9827|  3,3388|  0,0692|
|slope_flat             |  0,4866|    0,9874|  2,4238|  0,1212|
|oldpeak                |  0,4852|    0,9903|  1,8628|  0,1739|
|trestbps               |  0,4848|    0,9910|  1,7186|  0,1915|
|cp_asymptomatic        |  0,4842|    0,9924|  1,4617|  0,2282|
|restecg_abnormal       |  0,4829|    0,9949|  0,9714|  0,3256|
|thal_fixed_defect      |  0,4825|    0,9957|  0,8143|  0,3680|
|age                    |  0,4819|    0,9969|  0,5865|  0,4447|
|fbs_yes                |  0,4817|    0,9974|  0,4871|  0,4861|
|cp_non_anginal         |  0,4813|    0,9982|  0,3485|  0,5557|
|slope_downsloping      |  0,4809|    0,9992|  0,1554|  0,6939|
|chol                   |  0,4808|    0,9992|  0,1501|  0,6988|
|cp_atypical_angina     |  0,4806|    0,9997|  0,0618|  0,8040|


``` r
# barres horizontales classées par F ; couleur selon la significativité
vt_ordre <- vt[order(vt$F), ]
couleurs <- ifelse(vt_ordre$p.value < 0.05, "#1f4e79", "#b0bcc8")
op <- par(mar = c(4.5, 11, 3, 1))
barplot(vt_ordre$F, names.arg = rownames(vt_ordre), horiz = TRUE, las = 1,
        col = couleurs, border = NA, xlab = "Statistique F",
        main = "Pertinence des variables")
legend("bottomright", bty = "n", fill = c("#1f4e79", "#b0bcc8"),
       legend = c("significative (p < 0,05)", "non significative"))
```

![Statistique F de chaque variable (bleu : significative à 5 %).](figures/graphique-F-1.png)

``` r
par(op)
```

Sur les 17 variables du modèle, 3 sont
significatives à 5 %. Les plus discriminantes (F le plus grand) sont
ca, thal_reversible_defect, sex_male. Ces
tests sont *partiels* : ils mesurent ce que chaque variable apporte **en plus
des autres**. Deux variables corrélées peuvent donc paraître peu utiles
alors qu'elles le sont chacune isolément.
C'est pourquoi la sélection forward retient des variables (exang_yes, cp_asymptomatic, slope_flat, thalach) qui ne sont pas significatives dans ce tableau, où toutes les autres variables sont présentes.

### Coefficients (fonctions de classement)

`$coefficients` contient une fonction de classement par classe : un patient
est affecté à la classe dont le score est le plus élevé. Comme les
probabilités a posteriori sont obtenues par softmax des scores, la
**différence des coefficients** « yes » − « no » est directement la
contribution de la variable au logarithme de la cote de maladie
(*log-odds*) ; son exponentielle est un **rapport de cotes**.


``` r
coef <- meilleur$coefficients
tab_coef <- data.frame(no = coef[, "no"], yes = coef[, "yes"],
                       `yes - no` = coef[, "yes"] - coef[, "no"],
                       `rapport de cotes` = exp(coef[, "yes"] - coef[, "no"]),
                       check.names = FALSE)
tab(tab_coef)
```



|                       |        no|       yes| yes - no| rapport de cotes|
|:----------------------|---------:|---------:|--------:|----------------:|
|constant               | -126,6520| -129,1367|  -2,4847|           0,0833|
|age                    |    0,9887|    0,9676|  -0,0210|           0,9792|
|sex_male               |    5,7177|    7,0465|   1,3288|           3,7765|
|cp_atypical_angina     |   21,1873|   21,4244|   0,2371|           1,2676|
|cp_non_anginal         |   22,6099|   22,0931|  -0,5168|           0,5964|
|cp_asymptomatic        |   26,1525|   27,2371|   1,0846|           2,9584|
|trestbps               |    0,4336|    0,4518|   0,0182|           1,0184|
|chol                   |    0,0366|    0,0383|   0,0017|           1,0017|
|fbs_yes                |   -2,6439|   -3,0863|  -0,4424|           0,6425|
|restecg_abnormal       |   -3,4116|   -2,9639|   0,4477|           1,5647|
|thalach                |    0,6780|    0,6547|  -0,0233|           0,9770|
|exang_yes              |    7,9970|    9,0064|   1,0093|           2,7438|
|oldpeak                |   -0,5274|   -0,2126|   0,3148|           1,3700|
|slope_flat             |   10,1163|   10,9227|   0,8065|           2,2400|
|slope_downsloping      |   11,3776|   10,9671|  -0,4105|           0,6633|
|ca                     |   -1,1820|   -0,0339|   1,1481|           3,1523|
|thal_fixed_defect      |    3,4347|    4,3396|   0,9049|           2,4716|
|thal_reversible_defect |   -1,4155|    0,4985|   1,9140|           6,7799|



**Lire une variable numérique.** Pour `` ca ``, la différence
« yes − no » est de 1,1481 : à valeurs égales des autres
variables, une unité de plus multiplie la cote de maladie par
3,152
(elle augmente le risque).
Les coefficients dépendent de l'unité de la variable : on ne compare pas
directement `age`, `chol` et `oldpeak` sans tenir compte de leurs échelles.

**Lire une variable qualitative.** Une variable qualitative est recodée en
indicatrices 0/1, une par modalité, **sauf la modalité de référence** (la
première). Le coefficient de `` thal_reversible_defect `` donne l'effet de la modalité
« reversible_defect » de `` thal `` *par rapport à* la référence
« normal » : sa différence « yes − no » est de 1,9140,
soit un rapport de cotes de 6,780 entre un patient
de modalité « reversible_defect » et un patient de modalité « normal », toutes
choses égales par ailleurs. Changer de modalité de référence changerait les
coefficients, pas les prédictions.

### Limites de la méthode

- **Normalité** : l'analyse discriminante linéaire suppose que, dans chaque
  classe, les variables suivent une loi normale. Des variables comme `ca` (un
  comptage de 0 à 3), `oldpeak` (positive, souvent proche de 0) ou `chol`
  sont loin de cette hypothèse.
- **Covariances égales** : non testée formellement, mais la comparaison avec la QDA (section 9) montre que lever l'hypothèse n'améliore pas la prédiction.
- **Variables qualitatives codées en 0/1** : elles sont traitées comme des
  variables numériques dans un modèle prévu pour des variables continues.
  L'hypothèse de normalité ne peut pas y être vraie ; la méthode reste
  utilisable, mais ses tests (F, Wilks) sont alors approximatifs. La
  sélection, qui travaille indicatrice par indicatrice, regroupe des
  modalités sans le dire (section 5).
- **Modalités rares** : une modalité très rare (comme `st_t_abnormality`)
  donne un coefficient instable, d'où le regroupement fait plus haut.
- **Valeurs manquantes** : les lignes incomplètes ont été retirées, ce qui
  suppose qu'elles ne sont pas systématiquement différentes des autres.

## 11. Conclusion

Sur les 297 patients complets de la base de Cleveland, l'analyse
discriminante linéaire de `adlSISE` prédit la présence d'une maladie
cardiaque avec une erreur d'environ **19 %** en
validation croisée répétée (estimation prudente) et de
10,1 % sur un jeu de test de 89 patients
(AUC = 0,946). Le modèle retenu est « Sans sélection » :
la sélection forward ou backward (qui donnent ici le même modèle) simplifie le modèle mais augmente l'erreur de validation croisée de façon stable d'une répétition à l'autre ; on garde donc toutes les variables.
Les prédictions coïncident avec celles de `MASS::lda`.
La QDA ne fait pas mieux, ce qui conforte l'hypothèse de covariance commune pour la prédiction.
Pour un usage médical, il faudrait privilégier la sensibilité, en augmentant
le prior de la maladie ou en baissant le seuil de décision. Les limites de
l'étude sont la taille modeste du test, les hypothèses de normalité non
vérifiées et l'élimination des lignes incomplètes.

*Document généré avec R 4.6.1 et adlSISE 0.0.0.9000.*
