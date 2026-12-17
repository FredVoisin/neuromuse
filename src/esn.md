# Le réseau à états d'écho (`esn`)

*Echo state network* de Herbert Jaeger (2001, 2002 ; Jaeger & Haas 2004) : un réseau récurrent dont **seule la lecture est apprise**. Classe `esn` (`src/esn.lisp`, sous-classe de `ann`), exemple `examples/esn-mso.lisp`.

## 1. Le principe

Un réservoir de neurones, reliés entre eux au hasard, est tiré une fois pour toutes et ne bouge plus. Il transforme la suite d'entrées en une suite d'états riches, qui gardent une trace du passé récent. Un simple réglage linéaire, la matrice de lecture `W_out`, apprend à en tirer la sortie voulue. Comme `W_out` se calcule en une seule résolution (régression ridge), il n'y a pas de rétropropagation à travers le temps, à la différence de `rmlp`.

**« Seule la lecture est apprise » : que veut dire « lecture » ?** C'est la matrice `W_out`, la façon de lire la sortie à partir de l'état du réservoir (en anglais *readout*). Dans un réseau récurrent classique comme `rmlp`, l'apprentissage modifie tous les poids : ceux de l'entrée, ceux qui relient les neurones entre eux, ceux de la sortie. Ici les poids se partagent en deux groupes :

- **poids fixes** : `W_in` et `W` (le réservoir) sont tirés au hasard à la création, puis ne bougent plus. Le réservoir joue le rôle d'un instrument qui transforme la suite d'entrées en états riches, chacun mêlant l'entrée présente et la trace du passé récent ;
- **poids appris** : `W_out` seul est ajusté, de façon que la combinaison des états donne la sortie voulue. Comme `y` est linéaire en `W_out`, cela se résout directement sur les états enregistrés, sans itérations.

Le pari est que, si le réservoir est assez grand et mélange assez bien, ses états contiennent déjà ce qu'il faut : `W_out` apprend lesquels regarder, et avec quel poids.

```
x(n+1) = (1 − fuite)·x(n) + fuite·tanh( W_in·[1 ; u(n+1)] + W·x(n) )
y(n)   = W_out·[1 ; u(n) ; x(n)]
```

## 2. Le flux des données dans le temps

![Flux des données dans un echo state network : entrée, réservoir, sortie à trois instants successifs](../img/esn-flux.svg)

Les colonnes sont les instants, de gauche à droite. À chaque pas, deux flèches arrivent dans le réservoir : l'entrée `u(n)` par `W_in`, et l'état précédent `x(n−1)` par `W` (flèche horizontale). C'est cette seconde flèche qui donne sa mémoire au réseau. La sortie `y(n)` est lue sur l'état par `W_out`, la seule matrice apprise (en vert).

## 3. Comment `u(n)` et `y(n)` sont reliés au réservoir

**Les mêmes cellules servent à l'entrée et à la sortie.** Le réservoir n'a pas de zone d'entrée et de zone de sortie : chaque neurone reçoit l'entrée, et chaque neurone est lu pour la sortie. La différence est dans les poids, pas dans les cellules (poids d'entrée fixes, poids de sortie appris). Le schéma le montre en dessinant le réservoir comme une seule boîte `x(n)`, qui représente le vecteur de tous les neurones. D'autres implémentations n'injectent l'entrée que dans une partie des neurones, ou n'en lisent qu'une partie ; `esn` ne le fait pas.

| Connexion | Matrice | Ce qui est relié |
|---|---|---|
| entrée vers neurones | `W_in` | tout vers tout (dense) |
| neurone vers neurone | `W` | environ 10 % des paires (creux, `:creux 0.1`) |
| neurones vers sortie | `W_out` | tout vers tout (dense) |

Avec 200 neurones et 3 cellules d'entrée, chaque neurone reçoit les 3 entrées et le biais, mais seulement une vingtaine d'autres neurones, tirés au hasard une fois pour toutes. Cette limite concerne la récurrence à l'intérieur du réservoir (`W`), pas la sortie : `W_out` lit les 200 neurones.

**Entrée vers réservoir.** `u(n)` est relié à chaque neurone du réservoir par `W_in`, une matrice pleine `taille × (1 + in-size)` : la première colonne est le biais, car on injecte `[1 ; u(n)]`. Les poids sont tirés uniformément dans `[−echelle-entree, echelle-entree]` et ne changent plus. Comme ils diffèrent d'un neurone à l'autre, chaque neurone reçoit sa propre combinaison de l'entrée, qui s'ajoute à ce que lui envoient les autres neurones par `W`. Le réservoir contient ainsi de nombreuses versions différentes de l'entrée, que `W` mélange ensuite dans le temps.

**Réservoir vers sortie.** `y(n)` est une lecture linéaire de `[1 ; u(n) ; x(n)]` : chaque neurone du réservoir est relié à chaque sortie par un poids de `W_out`. Le vecteur lu contient aussi le biais et l'entrée `u(n)` elle-même, d'où une connexion directe de l'entrée vers la sortie (terme linéaire qui court-circuite le réservoir). Le schéma ne la dessine pas.

**Pas de retour de la sortie vers le réservoir.** La classe n'a pas de matrice `W_back` (retour de `y` vers le réservoir, prévu par Jaeger 2001 et non implémenté). En mode `generer` (boucle fermée), `y(n)` est réinjecté comme entrée suivante `u(n+1)` et repasse donc par `W_in`.

## 4. La fuite (`fuite`, *leaking rate*)

La fuite α, entre 0 et 1, règle la vitesse à laquelle chaque neurone oublie son état précédent : il garde la fraction `(1−α)` de son ancienne valeur et prend la fraction `α` de la nouvelle.

- **α = 1** (valeur par défaut) : pas de fuite. L'état est entièrement remplacé à chaque pas, le réservoir réagit vite et sa mémoire ne vient que des connexions récurrentes `W`.
- **α petit** (0,1 à 0,3) : l'état évolue lentement. Chaque neurone est un filtre passe-bas, qui lisse l'entrée et garde sa trace pendant environ `1/α` pas.

On choisit α selon l'échelle de temps du signal. Un signal lent ou échantillonné finement (audio, capteurs, geste) demande une fuite faible, pour que le réservoir ne suive pas le bruit d'un pas à l'autre. Pour une suite d'événements où chaque pas est une note, `α = 1` convient en général.

La fuite agit aussi sur la stabilité : la matrice effective du réservoir est `(1−α)·I + α·W`, donc réduire α rend la dynamique plus calme, ce qui aide parfois en boucle fermée.

C'est le même principe que la trace synaptique de la fiche *Bioinspired Crossmodal Tactile Sensory Nerve* : une fuite appliquée à chaque neurone du réservoir.

## 5. Les paramètres

| Paramètre | Défaut | Rôle |
|---|---|---|
| `:taille` | 100 | nombre de neurones du réservoir |
| `:rayon-spectral` | 0.9 | rayon spectral voulu de `W` : règle la durée de la mémoire (≤ 1 pour que l'état oublie sa condition initiale, c'est l'« écho ») |
| `:creux` | 0.1 | part de connexions non nulles de `W` |
| `:fuite` | 1.0 | taux de fuite, voir section 4 |
| `:echelle-entree` | 1.0 | amplitude de `W_in` |
| `:regularisation` | 1d-6 | terme ridge ajouté à la diagonale |
| `:lavage` | 0 | nombre de premiers pas de chaque séquence écartés de la régression |

## 6. Utilisation

```lisp
(make-esn mon-esn 1 1 :taille 200 :rayon-spectral .95 :lavage 100)

;; entrées et buts : listes de séquences, chacune une liste de trames (listes de nombres)
(train-esn mon-esn entrees buts :verbose t)   ; l'état est remis à zéro avant chaque séquence

(run-esn mon-esn :in (list 0.3))              ; un pas ; la lecture est dans (output mon-esn)

(generer mon-esn 100 :amorce (list (list 0.3)))   ; boucle fermée, exige out-size = in-size
```

Conventions de la bibliothèque : `learn` fait un pas et accumule les statistiques de la régression, `resoudre` en tire `W_out` et met l'erreur d'apprentissage dans `(current-error self)`. Les accumulateurs sont une mémoire temporaire, non sauvegardée, et les données restent hors du réseau. Comme les `make-mlp`, `make-esn` renvoie le code qui construit l'instance.

## 7. L'exemple de la double sinusoïde

`examples/esn-mso.lisp` : `mso(n) = sin(0.2 n) + sin(0.311 n)`, prédiction à un pas, puis génération libre.

```lisp
(load "examples/esn-mso.lisp")
(esn-mso-demo)    ; &key taille 200, rayon .95, pas 2000, essai 500, graine 1, regularisation 1d-6
```

Résultats (200 neurones, 2000 pas, graine 1) :

| Mesure | Valeur |
|---|---|
| erreur d'apprentissage | 0.00052 |
| prédiction à un pas, NRMSE | 0.0007 (prédiction naïve « même valeur » : 0.2621) |
| boucle fermée, erreur absolue au pas 1 / 10 / 30 / 100 | 0.0002 / 0.0367 / 0.3410 / 0.8701 |
| propriété d'écho (deux états initiaux opposés, écart après 200 pas) | ~2e-15 |

Deux précautions apprises en testant :

- Le test doit commencer par un échauffement de l'état (200 pas ici). Sans lui, l'erreur de test est dix fois plus forte que l'erreur d'apprentissage, simplement parce que le réservoir démarre à zéro.
- En boucle fermée, la régularisation compte. Avec `1d-8`, la génération diverge sur certaines graines (jusqu'à 8.8e10) ; avec `1d-6`, sur cinq graines, aucune divergence. D'où la valeur par défaut.

## 8. Ce qui n'est pas fait

`save`, la vue GUI, les serveurs UDP/OSC, le retour de la sortie vers le réservoir (`W_back`), la lecture sur des états d'ordre 2. Pas de test dans `tests/neuromuse.lisp`.

## 9. Références

- Jaeger H., *The "echo state" approach to analysing and training recurrent neural networks*, GMD Report 148, 2001.
- Jaeger H., *Tutorial on training recurrent neural networks, covering BPPT, RTRL, EKF and the "echo state network" approach*, GMD Report 159, 2002.
- Jaeger H. & Haas H., *Harnessing nonlinearity: predicting chaotic systems and saving energy in wireless communication*, Science 304, 2004.
- Dans ce dépôt : [mlp-recurrents.md](mlp-recurrents.md) (les réseaux récurrents appris par rétropropagation, avec lesquels `esn` contraste).
