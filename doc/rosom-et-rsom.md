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
|           :model :kaipainen-2003   l'article de 2003, dont le code de 2004 est une transcription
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
| Kaipainen & Ilmonen, « Period detection and representation by recurrent oscillatory self-organizing map », *Neurocomputing* 55 (3-4) : 699-710, 2003 | les équations 1 à 8 du ROSOM qu'a transcrit le code de 2004 : réponse, contexte de phase, détection de période, entraînement | `:kaipainen-2003` |
| Hynna & Kaipainen, « Activation-Based Recursive Self-Organizing Maps: A General Formulation and Empirical Results » | la forme générale (ARSOM) ; la fonction de transfert TF1, « essentially the same as that used in the ROSOM model of [Kaipainen & Ilmonen 2003], minus the oscillatory component » | `:transfert :hynna` |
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

   Ici |.| est la distance euclidienne, plus un bruit uniforme de largeur `noise-som` (contenu) ou `noise-rosom`
   (contexte), réglables comme les autres bruits par `noiser` ([temperature.md](temperature.md)). Le troisième facteur rend une
   cellule qui vient de gagner (A = 1) muette au pas suivant.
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
  période observée des données. Mesuré sur une sinusoïde (section 4) : après 2 400 pas, toutes les périodes valent
  1 + 2 400 × 0,1 = 241, quelle que soit la période des données.
- **Ce sont des écarts à l'article de 2003**, dont ce code est une transcription (section 4) : l'article donne la
  détection de période (Z_gagnant = A_gagnant) et un contexte qui expire au lieu d'être bloqué à 1, et n'augmente pas
  toutes les périodes à chaque pas.
- Le voisinage n'utilise ni `grid-distance` ni les options `:lattice`/`:boundary` de `topology` (grille carrée bornée
  seulement), contrairement à la `som`.

## 4. Le `rosom` de 2003 (`:model :kaipainen-2003`)

D'après Kaipainen & Ilmonen 2003, lu le 12 décembre 2026. Une première version de `:kaipainen-2003`, écrite le même
jour avant d'avoir l'article, ne reprenait que la fonction de transfert décrite par Hynna & Kaipainen ; elle reste
disponible par `:transfert :hynna`, mais le reste du modèle a changé (section 9).

### Les équations de l'article

Chaque cellule i a des poids de contenu W_i (vers l'entrée P, composantes dans ]0, 1[), des poids de contexte V_i (une
composante par cellule), un compteur A_i (pas depuis sa dernière victoire) et une période Z_i. Le contexte est la
**phase** de chaque cellule dans son cycle :

```
S_i = A_i / Z_i,  remis à 0 s'il dépasse 1 (« expired anticipation »)
```

Une cellule proche de 0 vient de gagner, une cellule proche de 1 devrait gagner bientôt, 0 au-delà : l'attente a
expiré.

| Éq. | | |
|---|---|---|
| 1 | réponse | g_i = a_i^κ b_i^λ (1 - 1/A_i), a_i = 1 - ‖W_i - P‖, b_i = 1 - ‖V_i - S(t-1)‖ ; κ = `content-on`, λ = `context-on` |
| 2 | gagnant | max g_i |
| 3-5 | poids | W et V tirés vers P et S, taux α = `learn-fact`, voisinage gaussien |
| 6 | **détection de période** | **Z_gagnant = A_gagnant** : chaque victoire referme une période |
| 7 | remise à zéro | A_gagnant = 0 |
| 8 | entraînement | Z_i += β q(i, gagnant) (Z_gagnant - Z_i), β = `entrainement-rate` |

L'article donne quatre modes (tableau 1) : apprendre et réagir (α = β = 0,1, κ = λ = 1), réagir (α = β = 0), rappel
sans entrée (κ = 0 : le contexte seul choisit le gagnant), et SOM (λ = 0).

### Ce qui change par rapport au code de 2004

Le code de 2004 en est une transcription, à trois écarts près :

| | `:cirm-2004` | `:kaipainen-2003` |
|---|---|---|
| contexte d'une cellule | min(1, A/Z), bloqué à 1 ; 1/A pour le gagnant | A/Z, **remis à 0 au-delà de 1** ; 0 pour le gagnant (`conteur-2003`) |
| période du gagnant | inchangée | **Z_gagnant = A_gagnant** (éq. 6) |
| entraînement | toutes les Z + `entrainement-rate`, puis voisins vers Z_gagnant | voisins vers Z_gagnant seulement (éq. 8) |
| distance dans 1 - d | ‖v - w‖ | ‖v - w‖ / √dimension (`:transfert :rms`) |

Le reste est commun : le facteur réfractaire (1 - 1/A), les deux cartes, l'apprentissage des poids, le voisinage.

### Ce qui est choisi ici

- **La norme ‖·‖.** L'article ne dit pas comment la borner. Prise telle quelle, comme en 2004, elle dépasse 1 dès que la
  dimension grandit (le contexte a une composante par cellule, de 100 à 225 dans l'article), et la réponse s'annule
  partout. Le slot `transfert` choisit :
  - `:rms` (défaut) : ‖v - w‖ / √dimension, toujours dans [0, 1] puisque l'article borne P, V et S à ]0, 1[ ;
  - `:hynna` : TF1 de Hynna & Kaipainen, 1 - ‖v' - w'‖/2 sur des vecteurs ramenés à une longueur de 1, les poids
    appris vers l'entrée et le contexte normalisés. Inutilisable sur une entrée d'un seul canal, comme les sinusoïdes
    de l'article : un nombre positif normalisé vaut toujours 1.
- V est appris vers S(t - 1), le contexte qui a servi à choisir le gagnant (l'éq. 4 écrit S(t)).
- Le voisinage est celui du code de 2004, exp(-r²/(2 `radius`)²), soit σ = 2 `radius` dans l'éq. 5.
- Les périodes partent à 1, comme en 2004. L'article ne donne pas leur valeur initiale.

### Mesuré

- **Détection de période** (article, 3.2) : 100 cellules, une sinusoïde à un canal de période T, 2 400 pas en mode
  « apprendre et réagir », rayon 3 → 0,5, 2 graines. Période médiane des cellules, et part des cellules à ±10 % de T :

  | T | 40 | 60 | 80 | 100 | 120 | 140 | 160 |
  |---|---|---|---|---|---|---|---|
  | `:kaipainen-2003` | 80 (0-42 %) | 60 (67-75 %) | 79-80 (93-94 %) | 98-99 (82-87 %) | 118 (52-73 %) | 138 (65-71 %) | 156-158 (53-58 %) |
  | `:cirm-2004` | 241 (0 %) | 241 | 241 | 241 | 241 | 241 | 241 |

  De 60 à 160, la période est trouvée à 2 % près. À 40, les cellules gagnent un cycle sur deux et prennent 80 ;
  l'article donne aussi une plage de détection limitée. Test « rosom :kaipainen-2003 : détection de période » : 49
  cellules, T = 30, 1 200 pas.
- **Montée et descente d'une sinusoïde** (article, 3.1 et figure 1) : 60 pas, 100 cellules, puis une période en mode
  « réagir ». Distance moyenne sur la grille entre les gagnants de deux valeurs égales, l'une montante, l'autre
  descendante : 2,5 à 3,5 cases sans contexte (λ = 0, la SOM de l'article), 3,2 à 5,9 avec (λ = 1, 3 graines). Le
  contexte sépare les deux sens, mais nettement sur deux graines sur trois seulement.
- **Réponse en grande dimension** : 64 cellules, entrées de 64 dimensions ; seul le premier pas (A = 1 partout) est
  sans réponse positive (test « rosom :kaipainen-2003 : réponses toujours dans [0, 1] »), contre tous pour 2004.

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
| apprentissage | taux et rayon fixes | β = `learn-fact` × e, σ = `radius` × e, plus un bruit N (`temperature`) (éq. 9-10) |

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

**Avec le bruit N de l'éq. 9 (`temperature`), la carte s'entraîne vers la période des données.** Reproduction de
l'expérience de la figure 4 : 36 cellules, un tracé ABACABAD synthétique de 23 points à 4 traits de proximité
1/(1 + 4h), γ = 0,5, β = 5 % de l'erreur (`learn-fact` 0,05), `radius` 3, 200 époques, durées de cycle initiales de 10
à 50 par pas de 2,5, 3 graines. Durée de cycle finale :

| `temperature` v | Cycle initial 10 | Cycles initiaux 12,5 à 50 |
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

Le modèle est donc **en partie validé**. Le défaut de `temperature` reste 0, l'article ne donnant pas de valeur.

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
euclidienne, comme dans l'article), ni `noise`, ni `stdp`. `save` écrit maintenant la classe de l'instance et, pour une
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
| `rosom :kaipainen-2003` | idem | phase A/Z, remise à 0 au-delà de 1 | Z_gagnant = A_gagnant, voisins accordés | idem | d/√dim (`:rms`) ou TF1 (`:hynna`) | détecte la période d'une sinusoïde (60 à 160 pas) |
| `rosom :kaipainen-1997` | âge A par cellule, état S(A) oscillant | S de toutes les cellules dans l'entrée U | une cadence T globale, adaptée | max R·S^ε | `:somme`, `:max` ou aucune | équations vérifiées ; avec du bruit sur les poids, entraînement vers la période des données (pas exactement) |
| `rsom` | écart intégré y par cellule | implicite dans y | aucune | min \|y\| | aucune | validée (fuite 1 = `som`, tâche des paires) |

## 8. À venir

Chaque piste est indiquée avec ce qu'elle changerait dans le code. Aucune n'est commencée.

**`rosom`**

1. **`:kaipainen-2003`** : reproduire le mode rappel (κ = 0, la carte rejoue la forme d'onde sans entrée, figure 4 de
   l'article) et la sinusoïde à deux composantes (périodes 40 et 60, l'article trouve leur PPCM, 120) ; essayer
   des périodes initiales autres que 1.
2. **L'article de 2000** (Kaipainen & Karhu, *Minds and Machines*) : s'il diffère de 1997 et de 2003, une valeur
   `:kaipainen-2000` de plus. Il pourrait aussi éclairer l'entraînement que `:kaipainen-1997` ne reproduit pas.
3. **`:kaipainen-1997`** : il s'entraîne avec du bruit sur les poids, mais vers 24-26 plutôt que vers 23, et sans
   les attracteurs de demi-période. À essayer : ε, γ et le rayon (que l'article ne donne pas), un R calculé sur la
   seule partie entrée, ou une valeur par défaut de `temperature`. Le bruit pourrait aussi venir d'ailleurs que des
   poids (de l'âge du gagnant, par exemple), pour casser le verrouillage sur un cycle entier.
4. **Les fonctions de transfert des ARSOM** (Hynna & Kaipainen, tableau 1) : le slot `transfert` existe (`:rms`,
   `:hynna` = TF1) ; y ajouter les trois fonctions fondées sur le cosinus (TF2-TF4, sans normalisation des vecteurs)
   et TF5 = exp(-ρ|v - w|²), celle de la RecSOM de Voegtlin.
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
- `:kaipainen-2003` a changé le 12 décembre 2026, le jour même de son ajout, quand l'article a été lu : d'abord le
  code de 2004 avec la fonction de transfert de Hynna & Kaipainen, puis le modèle de l'article (contexte qui expire,
  détection de période, entraînement de l'éq. 8, distance `:rms`). Pour retrouver la fonction de transfert de la
  première version, `:transfert :hynna` ; le reste n'est plus disponible.
