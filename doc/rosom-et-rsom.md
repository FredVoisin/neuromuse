# Cartes auto-organisatrices récurrentes : `rosom` et `rsom`

*Décembre 2026. Code : `src/rosom.lisp`, `src/rsom.lisp` ; tests : `tests/neuromuse.lisp` (sous-tests « rosom … »
et « rsom … »).*

Une SOM ordinaire ignore l'ordre de ses entrées : présentées dans un autre ordre, les mêmes trames donnent les mêmes
gagnants. neuromuse a deux façons de lui donner une mémoire du passé récent, qui viennent de deux familles de travaux
finlandais des années 1997-2003 :

- le **`rosom`** (*recurrent oscillatory SOM*, Kaipainen et al.) ajoute à chaque cellule un **contexte** : l'activité
  de la carte au pas précédent, et un compteur de temps qui oscille. Il vise le *quand* autant que le *quoi* :
  reconnaître une périodicité et s'y synchroniser ;
- la **`rsom`** (*recurrent SOM*, Varsta, Koskela et al.) fait **intégrer** à chaque cellule son écart à l'entrée, avec
  une fuite. Une cellule représente alors un passé récent plutôt qu'une trame isolée.

Ce document décrit ce que fait chaque version, ce qui change de l'une à l'autre, ce qui a été corrigé en décembre
2026, et ce qui reste à faire.

## 1. La famille

```
som                                 (ann)  carte de Kohonen
|-- rosom   :model :cirm-2004        le code écrit au CIRM en 2004 (défaut, inchangé)
|           :model :kaipainen-2003   le même, avec la fonction de transfert de 2003
|           :model :kaipainen-1997   l'article de 1997 (MAICS-97), une seule carte
`-- rsom    :fuite a                 Varsta et al. 1997, Koskela et al. ; fuite 1 = la som
```

Les trois versions du `rosom` sont **une seule classe** avec un slot `model` : elles partagent la forme du réseau
(`net` = `(neurones-de-contenu neurones-de-contexte)`), `init`, la fenêtre et les serveurs UDP/OSC. Les choisir
par un slot plutôt que par des sous-classes permet de rejouer une ancienne pièce (`:cirm-2004`) et de comparer les
modèles sur les mêmes données en changeant un seul réglage.

La `rsom` est une **sous-classe** de `som`, parce qu'elle garde tout de la `som` sauf la règle du gagnant et la
cible de l'apprentissage.

## 2. Les sources

| Référence | Ce qu'on en tire | Dans neuromuse |
|---|---|---|
| Kaipainen, Papadopoulos & Karhu, « Recurrent Oscillatory Self-organizing Map: Learning and Entrainment to Multiple Periodicities », MAICS-97 (AAAI), p. 35-40 | les équations 1 à 10 du premier ROSOM | `:kaipainen-1997` |
| Kaipainen, Papadopoulos & Karhu, « Recurrent Oscillatory Self-organizing Map: Adapting to Complex Environmental Periodicities », *Lecture Notes in Computer Science*, 1997 (résumé d'une page) | la synchronisation n'a lieu que si la durée de cycle initiale est assez proche de la période des données, et si cette période ne dépasse pas le nombre de cellules | section 5 |
| Kaipainen, Papadopoulos & Karhu, « MuSeq recurrent oscillatory self-organizing map », WSOM'97 | la même famille (MuSeq) | non lu |
| Kaipainen & Karhu, « Bringing Knowing-When and Knowing-What Together… (ROSOM) », *Minds and Machines* 10 : 203-229, 2000 | la version intermédiaire | **à trouver** |
| Kaipainen & Ilmonen, « Period detection and representation by recurrent oscillatory self-organizing map », *Neurocomputing* 55 (3-4) : 699-710, 2003 | la version de référence | **à trouver** ; connue par Hynna & Kaipainen |
| Hynna & Kaipainen, « Activation-Based Recursive Self-Organizing Maps: A General Formulation and Empirical Results » | la forme générale (ARSOM) ; la fonction de transfert TF1, « essentially the same as that used in the ROSOM model of [Kaipainen & Ilmonen 2003], minus the oscillatory component » | `:kaipainen-2003` |
| Varsta, Millán & Heikkonen, ICANN'97 ; Koskela, Varsta, Heikkonen & Kaski, « Temporal Sequence Processing using Recurrent SOM » | la RSOM : intégrateur à fuite sur le vecteur d'écart, règle d'apprentissage | `rsom` |
| Varsta, Heikkonen, Lampinen & Millán, « Temporal Kohonen Map and the Recurrent Self-Organizing Map: Analytical and Experimental Comparison », *Neural Processing Letters* 13 : 237-251, 2001 | pourquoi la RSOM corrige la TKM (Chappell & Taylor 1993) | piste, section 8 |

## 3. Le `rosom` de 2004 (`:model :cirm-2004`, défaut)

### Ce qu'il fait

Deux cartes de même taille, n cellules : une carte de **contenu**, dont les poids w_k ont la dimension de l'entrée,
et une carte de **contexte**, dont les poids v_k ont n composantes, une par cellule. Chaque cellule k tient, dans
`input-context`, un triplet `(A Z c)` :

- A_k : le nombre de pas depuis sa dernière victoire (1 au départ) ;
- Z_k : sa période propre (1 au départ) ;
- c_k : sa valeur de contexte, min(1, A_k/Z_k), et 1/A_k (l'âge qu'elle avait) au pas où elle gagne.

Le vecteur des c_k forme le contexte C présenté à la carte de contexte. À chaque pas (`learn`) :

1. **Réponse** de chaque cellule (`rosom-gagnant`) :

   ```
   r_k = max(0, 1 - |x - w_k|)^content-on  x  max(0, 1 - |C - v_k|)^context-on  x  (1 - 1/A_k)
   ```

   Ici |.| est la distance euclidienne, plus un bruit uniforme de largeur `temp-som` (contenu) ou `temp-rosom`
   (contexte). Le troisième facteur rend une cellule qui vient de gagner (A = 1) muette au pas suivant.
2. **Gagnant** : la cellule de plus forte réponse. Quand aucune n'est positive, c'est la cellule la plus proche de
   l'entrée sur la carte de contenu. C'est toujours le cas au premier pas, où A = 1 partout.
3. **Compteurs** (`conteur`) : le gagnant repasse à A = 1, les autres vieillissent d'un pas.
4. **Apprentissage** : le gagnant et ses voisins (`voisins`, gaussienne de largeur 2 x `radius`) tirent leurs poids
   de contenu vers x et leurs poids de contexte vers C, au taux `learn-fact`.
5. **Entraînement** des périodes, au taux `entrainement-rate` : toutes les périodes Z augmentent de ce taux, puis
   celles des voisins sont tirées vers la période du gagnant.

### Ce qui a été corrigé en décembre 2026

Le comportement est identique au bit près à celui d'avant dès qu'une réponse est positive. Vérifié sur 300 pas avec
bruit : mêmes gagnants, mêmes poids des deux cartes, même contexte.

| Avant | Maintenant | Pourquoi |
|---|---|---|
| `learn` choisissait le gagnant par la réponse, `find-winner` par l'activation x·w sans contexte | une seule fonction, `rosom-gagnant`, pour les deux | les deux pouvaient désigner deux cellules différentes pour la même entrée |
| facteurs 1 - d non bornés | bornés à 0 | deux distances supérieures à 1 donnaient un produit positif : une cellule loin de l'entrée sur les deux cartes pouvait gagner |
| sans réponse positive, une cellule **tirée au hasard** | la cellule la plus proche de l'entrée (hasard seulement entre ex æquo exacts) | le gagnant au hasard n'apprenait rien de l'entrée |
| une ligne imprimée à chaque `learn` | seulement si `verbose` | |
| le gagnant n'était rangé nulle part | son rang dans `winner` (`learn` et `find-winner`) | lire `(winner r)` évite de recalculer toutes les distances, et de retirer le bruit |
| `init` modifiait en place la liste `topology`, partagée avec l'initform de `som` | `init` copie la liste d'abord ; l'initform de `som` est une liste neuve par instance | après un seul `rosom` de 9 cellules, toute nouvelle `som` avait une grille de dimension 9 |
| les serveurs UDP/OSC rangeaient `(car (id (winner ann)))` | `rang-gagnant` | `id` n'a pas de méthode sur un entier : les serveurs échouaient sur un `rosom` |

### Ses limites (non corrigées : c'est le comportement de 2004)

- **Les distances ne sont pas normalisées.** Dès que la dimension de l'entrée ou le nombre de cellules grandit, |x - w|
  et |C - v| dépassent 1 et la réponse est nulle partout. Le gagnant est alors toujours le plus proche en contenu, et
  le `rosom` se comporte comme une `som` de contenu sans contexte. Mesuré avec 64 cellules et des entrées de 64
  dimensions : aucune réponse positive en 400 pas.
- **Les périodes n'apprennent pas de période.** Z ne fait qu'augmenter (tous les Z de `entrainement-rate` à chaque
  pas), et les voisins sont tirés vers le Z du gagnant, jamais vers l'âge A auquel il a gagné. Rien ne relie Z à la
  période observée des données.
- Le voisinage n'utilise ni `grid-distance` ni les options `:lattice`/`:boundary` de `topology` (grille carrée bornée
  seulement), contrairement à la `som`.

## 4. Le `rosom` de 2003 (`:model :kaipainen-2003`)

### Ce qui change par rapport à 2004

Hynna & Kaipainen décrivent la réponse d'une cellule comme le produit d'une réponse de contenu et d'une réponse de
contexte (leurs éq. 1-3), chacune donnée par la même fonction de transfert. Pour le ROSOM de 2003, c'est TF1 :

```
TF1(v, w, rho) = (1 - |v - w| / 2)^rho      avec |v| = |w| = 1, composantes >= 0
```

| | `:cirm-2004` | `:kaipainen-2003` |
|---|---|---|
| entrée x | telle quelle | ramenée à une longueur de 1 (`vecteur-unite`) |
| contexte C | tel quel | ramené à une longueur de 1 |
| poids, pour la distance | tels quels | ramenés à une longueur de 1 au moment du calcul |
| réponse de contenu | max(0, 1 - \|x - w\|)^content-on | (1 - \|x - w\|/2)^content-on |
| réponse de contexte | max(0, 1 - \|C - v\|)^context-on | (1 - \|C - v\|/2)^context-on |
| cible de l'apprentissage | x et C | x et C normalisés : les poids restent près de la sphère unité |
| réponse possible | souvent nulle partout en grande dimension | toujours dans [0, 1] |

Deux vecteurs de longueur 1 sont à moins de 2 l'un de l'autre : la réponse ne s'annule qu'en un point. Mesuré avec 64
cellules et des entrées de 64 dimensions : seul le premier pas, où A = 1 partout, est sans réponse positive (30 pas
sur 30 pour 2004 dans ce test ; 1 sur 400 contre 400 sur 400 sur un essai plus long). C'est le test
« rosom :kaipainen-2003 ».

### Ce qui reste celui de 2004

Hynna & Kaipainen retirent volontairement la **composante oscillante** du ROSOM de 2003. Leur article ne dit donc ni
comment l'état de chaque cellule oscille, ni comment la période s'ajuste. En attendant l'article, `:kaipainen-2003`
garde tout le reste de 2004 : le facteur (1 - 1/A), le contexte min(1, A/Z), les compteurs, l'entraînement des
périodes et le voisinage.

`:kaipainen-2003` est donc **une étape**. Quand l'article de 2003 sera lu, ce qui vient encore de 2004 sera remplacé
par l'oscillation et la détection de période de 2003, et le comportement de `:kaipainen-2003` changera. Il faudra le
noter dans `CLAUDE.md` et ici, avec la date.

## 5. Le `rosom` de 1997 (`:model :kaipainen-1997`)

Le premier ROSOM, d'après l'article de MAICS-97. Les équations, avec leur numéro dans l'article, sont recopiées dans
le commentaire au-dessus de `etat-rosom-1997` (`src/rosom.lisp`).

### Ce qui change par rapport à 2004

| | `:cirm-2004` | `:kaipainen-1997` |
|---|---|---|
| cartes | deux (contenu, contexte), deux distances | **une seule** sur U = (x', γS') ; les poids sur x restent dans les neurones de contenu, ceux sur S dans les neurones de contexte, donc `net` garde sa forme |
| distance | euclidienne | Manhattan moyenne sur les I + k composantes (éq. 2) ; R = 1 - d (éq. 1) |
| état d'une cellule | min(1, A/Z) | **S(A), qui oscille** (éq. 4) : un maximum à chaque cycle, le premier plus marqué, amorti ; S(0) = 0 |
| gagnant | max r_k | max R·S^ε (éq. 3 ; ε = `drive`) |
| âges | le gagnant repasse à 1, les autres +1 | le gagnant repasse à τ·A_K (`tau-age`, `age-optimal`), les autres vieillissent d'**une cadence globale** T (éq. 5-6) |
| période | une période Z par cellule, qui ne fait qu'augmenter | **une cadence T pour toute la carte** (1/T = durée d'un cycle en pas), ajustée par T ← T - η(1 - e)·T(A_gagnant - A_K)R (éq. 7-8) : un gagnant trop vieux allonge le cycle, un gagnant trop jeune le raccourcit |
| erreur | aucune | erreur lissée e = Θe + (1 - Θ)d (`inertie-erreur`) |
| apprentissage | taux et rayon fixes | β = `learn-fact` × e, σ = `radius` × e, plus un bruit N (`bruit-poids`) (éq. 9-10) |

Choisi ici, faute d'indication dans l'article : la normalisation de x et de S (`normalisation`, `:somme` par défaut),
η = 0,1 (`vitesse-cadence`), l'âge initial A_K, e(0) = 1, et la cadence bornée à ]0, 1]. Le signe de l'éq. 10, (W - U)
dans l'article, est lu comme une coquille (les poids s'éloigneraient de l'entrée).

### Où il en est

Les équations sont vérifiées une à une (test « rosom :kaipainen-1997 ») et relues sur l'image des pages de l'article
(éq. 4, 7, 8 : le code les suit, y compris η(1 - e)).

**Sans bruit, la cadence se fige.** R = 1 - d est une moyenne sur I + k composantes et ne varie que de quelques
pour cent d'une cellule à l'autre, alors que S saute d'environ 30 % autour de son maximum. C'est donc S qui choisit le
gagnant : la cellule d'âge 1. Dès que la durée de cycle est un nombre entier de pas, chaque gagnant a exactement l'âge
optimal A_K = 1, le terme (A_gagnant - A_K) de l'éq. 8 est nul et la cadence ne bouge plus.

**Avec le bruit N de l'éq. 9 (`bruit-poids`), la carte s'entraîne vers la période des données.** Reproduction de
l'expérience de la figure 4 : 36 cellules, un tracé ABACABAD synthétique de 23 points à 4 traits de proximité
1/(1 + 4h), γ = 0,5, β = 5 % de l'erreur (`learn-fact` 0,05), `radius` 3, 200 époques, durées de cycle initiales de 10
à 50 par pas de 2,5, 3 graines. Durée de cycle finale :

| `bruit-poids` v | Cycle initial 10 | Cycles initiaux 12,5 à 50 |
|---|---|---|
| 0 | 10 | croît avec la valeur initiale : 22-24 au départ de 12,5, puis jusqu'à 33, borné par le nombre de cellules |
| 0,005 | 10 | 24 à 33, comme sans bruit |
| **0,01** | 10 | **22 à 29, presque tous entre 24 et 26** (une graine : 13) |
| 0,02 | 10 | 15 à 25, dispersé ; certaines cartes ne se fixent plus |

L'article obtient 23 (10 simulations sur 17), 12, la demi-période (3), et une fois 1/4 de période. Ici, avec v =
0,01, la plupart des cartes vont vers la période des données, sans la trouver exactement, et ni la demi-période ni le
quart n'apparaissent. Le départ à 10 ne bouge jamais. L'article ne donne ni v, ni ε, ni le rayon : ce sont des
choix de cette reproduction.

**Un pas de décalage, que les équations imposent.** Le gagnant passe à l'âge τA_K = 0 (éq. 5), et le choix du
pas suivant lit l'état du pas précédent (éq. 3). Une cellule regagne donc après 1/T + 1 pas : la suite des gagnants a
une période d'un pas de plus que la durée de cycle (vérifié sur toutes les simulations ci-dessus). On ne sait pas si
la « durée de cycle » de la figure 4 compte ce pas.

Le modèle est donc **en partie validé**. Le défaut de `bruit-poids` reste 0, l'article ne donnant pas de valeur.

## 6. La `rsom`

### Ce qu'elle fait

Chaque cellule k garde un vecteur y_k, son écart à l'entrée intégré avec une fuite a (slot `fuite`, 0,8 par défaut) :

```
y_k(n) = (1 - a) y_k(n-1) + a (x(n) - w_k)        gagnant = argmin |y_k|        w_k += lf · h_k · y_k
```

h_k est la gaussienne du voisinage de la `som`. La règle d'apprentissage est la descente du gradient de
Σ h_k |y_k|² (Koskela et al., éq. 2 avec y).

### Ce qui change par rapport à la `som`

| | `som` | `rsom` |
|---|---|---|
| ce que compare le gagnant | \|x - w_k\| (ou la `distance` choisie) | \|y_k\|, l'écart intégré |
| cible de l'apprentissage | x - w_k | y_k |
| mémoire | aucune | `ecarts-integres` (y au pas n), `ecarts-avant` (y au pas n - 1) |
| un pas de temps | chaque appel | chaque **nouvelle entrée** : `(setf input)` la marque, et le premier `find-winner` qui suit (celui de `learn`) fait avancer y. Les appels suivants sur la même entrée refont ce pas sans avancer une seconde fois, comme `meme-pas` pour le `rmlp` |
| entre deux séquences | rien | `oublier-ecarts` remet y à zéro (`init` aussi) |

Tout le reste vient de la `som` : `init`, la topologie (`:lattice`, `:boundary`), `voisins`, `grid-distance`,
`neighbourhood-width` et `error-scaling`, la fenêtre (`(distance neuron)` = |y|, `(output neuron)` = x·w),
`activation-state`, `etat-symbolique`, `edges`, les serveurs UDP/OSC. Le slot `distance` ne sert pas (|y| est
euclidienne, comme dans l'article), ni `temp`, ni `stdp`. `save` écrit maintenant la classe de l'instance et, pour une
`rsom`, sa `fuite`, mais pas les y.

### Mesuré

- Avec une fuite de 1, y = x - w : les poids sont **ceux de la `som` au bit près** (test « rsom »).
- La tâche synthétique de Koskela et al. (section 3.1) : 5 symboles bruités (1, 6, 11, 16, 21), 25 cellules. Une
  carte voit une paire ordonnée (a, b) quand elle donne à b un gagnant différent selon le a qui le précède.

  | Fuite | Rayon | Pas | Paires distinguées (sur 25) |
  |---|---|---|---|
  | 1,0 (la `som`) | 2 → 0,3 | 4 000 | 5 (3 graines) |
  | 0,9 | 2 constant | 20 000 | 14 |
  | 0,8 | 2 constant | 20 000 | 17-18 |
  | 0,8 | 2 → 0,3 | 4 000 | 20-22 (3 graines) |
  | 0,8 | 3 → 0,1 | 50 000 | 23 (2 graines) |

  L'article atteint 25. L'écart vient peut-être du calendrier du rayon et du taux, que l'article ne donne pas en
  détail.

## 7. Tableau d'ensemble

| | Mémoire | Contexte | Période | Gagnant | Normalisation | Statut |
|---|---|---|---|---|---|---|
| `rosom :cirm-2004` | âge A et période Z par cellule | min(1, A/Z), carte de contexte | Z par cellule, ne fait qu'augmenter | max produit contenu x contexte x (1 - 1/A) | aucune | historique, corrigé, inchangé quand une réponse existe |
| `rosom :kaipainen-2003` | idem | idem | idem (2004 en attendant l'article) | idem, avec TF1 | vecteurs unité, d/2 | réponse toujours définie ; oscillation de 2003 à venir |
| `rosom :kaipainen-1997` | âge A par cellule, état S(A) oscillant | S de toutes les cellules dans l'entrée U | une cadence T globale, adaptée | max R·S^ε | `:somme`, `:max` ou aucune | équations vérifiées ; avec du bruit sur les poids, entraînement vers la période des données (pas exactement) |
| `rsom` | écart intégré y par cellule | implicite dans y | aucune | min \|y\| | aucune | validée (fuite 1 = `som`, tâche des paires) |

## 8. À venir

Chaque piste est indiquée avec ce qu'elle changerait dans le code. Aucune n'est commencée.

**`rosom`**

1. **L'article de 2003** (Kaipainen & Ilmonen) : remplacer dans `:kaipainen-2003` ce qui vient encore de 2004. Il
   s'agit de l'état oscillant et de la détection de période (probablement une phase et une fréquence par cellule,
   d'après Huang et al., qui citent « a SOM with explicit phase variables for each node »), et peut-être de la règle
   d'apprentissage du contexte. Les slots du modèle 1997 (âges, états) pourront sans doute resservir.
2. **L'article de 2000** (Kaipainen & Karhu, *Minds and Machines*) : s'il diffère de 1997 et de 2003, une valeur
   `:kaipainen-2000` de plus. Il pourrait aussi éclairer l'entraînement que `:kaipainen-1997` ne reproduit pas.
3. **`:kaipainen-1997`** : il s'entraîne avec du bruit sur les poids, mais vers 24-26 plutôt que vers 23, et sans
   les attracteurs de demi-période. À essayer : ε, γ et le rayon (que l'article ne donne pas), un R calculé sur la
   seule partie entrée, ou une valeur par défaut de `bruit-poids`. Le bruit pourrait aussi venir d'ailleurs que des
   poids (de l'âge du gagnant, par exemple), pour casser le verrouillage sur un cycle entier.
4. **Les fonctions de transfert des ARSOM** (Hynna & Kaipainen, tableau 1) : un slot `transfert` qui choisirait TF1
   (2003), les trois fonctions fondées sur le cosinus (TF2-TF4, sans normalisation des vecteurs) ou TF5 =
   exp(-ρ|v - w|²), celle de la RecSOM de Voegtlin. Ce serait le même produit contenu x contexte, avec une autre
   fonction.
5. **Le voisinage de la `som`** pour toutes les versions : passer par `grid-distance` et `topology`, pour les grilles
   hexagonales et le tore.

**`rsom`**

6. **La TKM** (Chappell & Taylor 1993) comme variante de comparaison : intégrer la distance au carré au lieu du
   vecteur, U_k(n) = d·U_k(n-1) - ½|x - w_k|², et choisir le gagnant par max U. Varsta et al. 2001 montrent que sa
   règle d'apprentissage (vers la dernière entrée) n'est pas cohérente avec ce critère, ce qui est justement l'intérêt
   de la comparaison.
7. **Atteindre les 25 paires** de Koskela et al. : calendriers du rayon et du taux, nombre de pas.
8. **Sauver la mémoire** (les y) avec `save`, si un usage en temps réel doit reprendre une séquence en cours.

## 9. Compatibilité

- `:cirm-2004` reste le défaut et rend, au bit près, ce que rendait le code de 2004 dès qu'une réponse est positive.
  Les anciennes pièces se rejouent donc sans réglage. Le premier pas d'un apprentissage, et les pas où aucune réponse
  n'est positive, ne sont plus tirés au hasard (section 3).
- Une `som` sauvée garde sa forme de fichier. Seule différence : `make-instance` y nomme maintenant la classe de
  l'instance (`som` ou `rsom`), et non toujours `som`.
- `(winner r)` contient toujours un rang, pour la `som`, le `rosom` et la `rsom`.
