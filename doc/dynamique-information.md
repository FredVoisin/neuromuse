# Dynamique de l'information : surprise, incertitude, information prédictive

*Décembre 2026. Code : `src/information.lisp` (fonctions pures, la structure `observer`, `symboliser` ; dans
`src/maths.lisp` jusqu'au 16 décembre 2026), `src/read-write.lisp` (`etat-symbolique`), `src/observateur.lisp` (l'agent
`observateur`), `src/info.lisp` (un réseau qui s'observe) ; tests : `tests/neuromuse.lisp` (sous-tests « dynamique de
l'information » et « observateur »).*

D'après S. A. Abdallah & M. D. Plumbley, « Information Dynamics and the Perception of Temporal Structure », dans
J. Mayor, N. Ruh & K. Plunkett (éd.), *Connectionist Models of Behaviour and Cognition II*, World Scientific, 2009,
p. 179-190.

## L'idée

Un auditeur suit une suite d'événements avec un modèle probabiliste qu'il apprend en écoutant ; à chaque événement
on peut mesurer ce qu'il vit :

| Mesure | Définition | Ce qu'elle dit |
|---|---|---|
| **incertitude** | H(X\|z), l'entropie de sa prédiction | à quel point il hésite avant l'événement |
| **surprise** | −log p(x\|z) | à quel point l'événement le surprend |
| **information prédictive** | KL( p(Y\|x) ‖ p(Y\|z) ), Y l'événement suivant | ce que l'événement lui apprend sur la suite |

et, pour un modèle stationnaire de matrice de transition P :

| Mesure | Définition | Ce qu'elle dit |
|---|---|---|
| **taux d'entropie** | H(P) = Σ_a π_a H(P[a,·]) | l'imprévisibilité moyenne |
| **taux d'information prédictive (PIR)** | H(P²) − H(P) | ce que le présent apporte sur l'avenir, connaissant le passé |

Le PIR est nul pour une suite parfaitement prévisible comme pour un bruit blanc, et maximal entre les deux : un
candidat pour l'« intérêt » d'une suite (la courbe de Wundt). Appliquées à *Two Pages* et *Gradus* de Philip Glass,
ces mesures retrouvent les frontières de forme et les moments jugés les plus surprenants par un expert. Toutes sont en
nats (logarithme naturel).

## Entropie et taux d'entropie : la différence

**`entropie`** mesure l'incertitude d'**une distribution de probabilités** — un seul tirage, sans notion de temps :

H(p) = − Σ_x p(x) log p(x)

« Si je tire un symbole selon p, à quel point suis-je incertain du résultat ? ». Par exemple,
`(entropie '(.25 .25 .25 .25))` = log 4 ≈ 1,386 nats : quatre issues équiprobables.

**`taux-entropie`** mesure l'incertitude **par pas de temps** d'une **suite**, quand on connaît ce qui précède. Pour
une chaîne de Markov de matrice P, P[a][b] = p(b | a) :

H(P) = Σ_a π_a · H(P[a,·])

la **moyenne** des entropies des lignes de P (« ce qui vient après a », pour chaque état a), pondérée par π_a, la
proportion du temps passée en a à long terme (`distribution-stationnaire`). « En moyenne, connaissant le symbole
d'avant, à quel point suis-je incertain du suivant ? » : c'est l'entropie conditionnelle H(X_t | X_{t−1}) en régime
établi. Dans le code, `taux-entropie` appelle `entropie` sur chaque ligne de P et en fait la moyenne pondérée par π.

**Les poids, pour une suite observée** (`information-sequence`, décembre 2026). Sur une suite finie, deux pondérations
se présentent, et chacune a un défaut si on l'emploie partout :

- pour le **taux d'entropie**, chaque état est pesé par la **fréquence de ses transitions observées** (`poids-etats`).
  Le résultat est exactement l'entropie conditionnelle empirique de la suite, H(paires) − H(premiers éléments), la
  même que le mode `conditional` d'`entropy` dans refrains. Avec la distribution stationnaire, un symbole vu seulement
  à la fin (sa ligne de P n'est pas observée) faisait monter le taux : 0,198 bit au lieu de 0,143 pour `abab…abc` ;
- pour le **PIR**, les poids restent la **distribution stationnaire** de P, comme chez Abdallah & Plumbley, pour les
  deux termes H(P²) et H(P) : c'est ce qui garantit un PIR positif ou nul. Les fréquences observées donnent des PIR
  négatifs sur des suites courtes (−0,09 bit pour `abac abac abac`). La ligne d'un symbole jamais suivi de rien est
  d'abord remplacée par la fréquence des symboles, comme si la suite repartait (`completer-lignes-non-observees`) ;
  remplie uniformément, elle dépendrait de la taille de l'alphabet.

`distribution-stationnaire` itère la chaîne « paresseuse » (P + I)/2, qui a la même distribution stationnaire que P.
L'itération de P elle-même oscille quand P est périodique (a → b ou c → a), et le PIR d'un cycle comme `abac abac`
valait alors 0,167 nat au lieu de 0. Avant décembre 2026, `taux-information-predictive` prenait de plus pour H(P²) la
distribution stationnaire de P² et non celle de P, qui diffère pour une chaîne périodique.

**Exemple** : le cycle 0 1 2 3 0 1 2 3…

- l'**entropie des symboles** est maximale : chacun apparaît un quart du temps, `(entropie '(.25 .25 .25 .25))` ≈
  1,386 nats ;
- le **taux d'entropie est nul** : connaissant le symbole d'avant, le suivant est certain (chaque ligne de P est
  (0 1 0 0) ou l'équivalent, d'entropie 0).

Les deux ne coïncident que pour une suite **sans mémoire** (un bruit blanc, où le passé n'apprend rien : les deux
valent ≈ 1,386). Dès qu'une suite a de la structure temporelle, le taux d'entropie est plus faible que l'entropie :
l'écart mesure ce que le passé permet de prévoir.

Les autres mesures s'y rattachent :

- l'**incertitude** que rend `ecouter` à chaque événement est l'**entropie** d'une seule ligne, la prédiction faite
  *à ce moment-là*, après le symbole z ;
- le **PIR** est une **différence de deux taux d'entropie**, H(P²) − H(P) : l'incertitude sur le symbole
  d'après-demain sachant celui d'hier, moins l'incertitude sur celui de demain sachant celui d'aujourd'hui.

## Les fonctions (`src/information.lisp`)

Fonctions pures, qui ne lisent aucun slot de réseau ; elles reprennent `transition-matrix` (les comptes de
transition), `multiply-two-matrices` (P²) et `inventaire-h` (coder une suite quelconque).

```lisp
;; une suite entière, modèle estimé sur toute la suite
(information-sequence '(a b c d a b c d ...))      ; -> (values taux-d-entropie PIR)

;; un auditeur qui apprend en écoutant : une mesure par événement
(dynamique-information suite :alpha .1 :oubli .97)
;; -> ((surprise incertitude info-predictive) ...) et l'observateur

;; en temps réel, un événement à la fois : la structure OBSERVER
(let ((obs (make-observer 12 :alpha .1 :oubli .98)))
  (ecouter obs 3))                                 ; -> (values surprise incertitude info-predictive)

;; un réseau qui prédit lui-même la suite est son propre auditeur
(surprise-prediction sorties-du-reseau indice-reel)   ; -> -log p(reel)
```

Les éléments d'une suite peuvent être quelconques (symboles, nombres, listes, motifs) : `coder-sequence` les numérote
dans l'ordre de première apparition. `alpha` lisse les probabilités (au début, tout est possible) ; `oubli` (< 1)
fait décroître les comptes anciens, pour un auditeur qui s'adapte aux changements. Également disponibles :
`normaliser-comptes`, `entropie`, `probabilites-transition`, `distribution-stationnaire`, `poids-etats`,
`completer-lignes-non-observees`, `taux-entropie`, `taux-information-predictive`.

**Les mêmes calculs dans refrains.** La bibliothèque [refrains](https://github.com/FredVoisin/refrains), qui analyse
des suites de symboles, a les mêmes fonctions depuis décembre 2026, en bits : `information-dynamics` (une valeur par
événement, comme `dynamique-information`) et le mode `pir` d'`entropy`. Elles donnent les mêmes valeurs que neuromuse
(vérifié à 10⁻⁶ bit près sur des cycles, des bruits, des cycles bruités et l'exemple d'Aralla). Le système `neuromuse`
garde les siennes pour se charger seul ; le code qui dépend déjà de refrains peut appeler les fonctions de refrains.

**Vérifié** (tests) : un cycle a une entropie et un PIR nuls ; un bruit blanc a une entropie maximale et un PIR
presque nul ; un cycle plus ou moins bruité a un PIR maximal entre les deux (0,23 très bruité, 0,29 à mi-chemin,
0,14 presque parfait) ; la surprise d'un motif répété tombe de 0,82 à 0,04 nats, remonte à 2,46 au changement de
motif, puis redescend pendant que l'auditeur apprend.

## L'agent `observateur` (`src/observateur.lisp`)

La structure `observer` (`information.lisp`) est le modèle ; la classe **`observateur`** en fait un **agent** : depuis
le 16 décembre 2026, c'est le mode `:observateur` de la classe `agent` (`(make-agent :mode :observateur ...)`, ou
`make-instance 'observateur`, ou `make-observateur`), et non plus une sous-classe d'`ann` : il n'a ni poids ni couches,
il compte des transitions. Il a un nom, `input`/`output`, `learn` (écouter un événement), `epoch`, `history`, `clear`,
et les threads et serveurs des réseaux. `output` contient les mesures du dernier événement, (surprise incertitude
info-prédictive), et `history` toutes les précédentes, la plus récente en tête.

```lisp
(make-observateur auditeur :taille 16 :alpha .1 :oubli .98)
(dolist (note '(60 62 64 60 62 64 60 62 64 67))
  (setf (input auditeur) note)
  (learn auditeur)
  (print (output auditeur)))
```

Ce qu'il écoute vient :

- **de sa `source`**, si elle n'est pas NIL, le plus souvent un réseau : `(make-observateur obs :source pinson-som)`,
  puis `(learn obs)` à chaque pas, après `find-winner`. La source n'est qu'une référence : l'observateur n'embarque pas
  le réseau qu'il écoute et ne lui propage aucun réglage ;
- **sinon de son `input`**, un événement quelconque (une note, une trame…).

Ce qu'il écoute est ramené à un symbole par le générique **`symboliser`** (`information.lisp`) : le nombre arrondi ;
le symbole de l'élément d'une suite d'un seul élément ; l'indice du plus grand pour une trame ; l'`etat-symbolique`
d'un réseau (ci-dessous) ou d'un autre observateur ; tout autre objet, lui-même. Le slot `fonction-symbole` (NIL par
défaut) le remplace par une fonction de son choix, par exemple une SOM qui quantifie les trames, ou le code binaire de
la couche cachée d'un mlp :

```lisp
(make-observateur obs-cachee :source mon-mlp
                  :fonction-symbole (lambda (r) (mapcar #'round (first (couches-cachees r)))))
```

Les symboles sont numérotés dans l'ordre d'apparition, jusqu'à `taille` ; `alpha` (lissage) et `oubli` (s'adapter aux
changements) se règlent aussi en cours de route. **Attention au lissage** : `alpha` s'ajoute à chacune des `taille`
cases d'une prédiction, soit une masse `alpha` × `taille` réservée à l'imprévu ; avec une grande `taille`, prendre un
`alpha` petit, ou même la suite la plus régulière restera un peu surprenante.

**En OSC** : chaque message reçu (`osc-input-server`) est un événement, aussitôt écouté ; les mesures partent à
`/neuromuse/information` (`osc-output-server`) ; les réglages passent par le contrôle générique
(`/neuromuse/control/oubli 0.95`, `/neuromuse/control/alpha 0.1`, `/neuromuse/control/clear`). Les mêmes serveurs
existent en UDP texte. Vérifié en local : 60 notes envoyées par OSC, une note hors de la ritournelle donne une
surprise de 5,3 nats, renvoyée à `/neuromuse/information`.

```lisp
(setf (superdaemon auditeur) t (latence auditeur) 0.02)
(start-daemon auditeur "auditeur-in"  (lambda () (osc-input-server auditeur 9031 512)))
(start-daemon auditeur "auditeur-out" (lambda () (osc-output-server auditeur "127.0.0.1" 9032)))
(start-daemon auditeur "auditeur-ctl" (lambda () (osc-control-server auditeur 9033 512)))
```

## Un réseau qui s'observe lui-même (`src/info.lisp`)

Un réseau peut porter ses propres observateurs, dans son slot `observateurs` : `ajouter-observateur` en crée un dont la
source est le réseau, nommé d'après lui (`MON-RMLP/OBS`, `MON-RMLP/OBS-2`…, renommés avec le réseau quand un agent
l'embarque), et `retirer-observateur` les enlève.

```lisp
(ajouter-observateur mon-rmlp :alpha .1)              ; sa sortie la plus forte, à chaque pas
(ajouter-observateur mon-rmlp :alpha .1 :moments '(:run)
                     :fonction-symbole (lambda (r) (mapcar #'round (first (couches-cachees r)))))
(setf (info-mesures mon-rmlp) t)
(run-mlp mon-rmlp)
(derniere-info mon-rmlp :incertitude)                ; une valeur par observateur
```

Après chaque pas du réseau (les mêmes que ceux qu'enregistre `info`, voir [info-etat.md](info-etat.md)), ses
observateurs l'écoutent : tous les pas, ou seulement ceux de leur slot `moments` (`(:run)`, `(:learn)`). Leurs mesures
restent dans leur `output` et leur `history` ; si `info-mesures` du réseau n'est pas NIL, elles s'ajoutent aussi à
chaque enregistrement de `info`, sous `:observateurs` (leurs noms), `:surprise`, `:incertitude` et `:info-predictive`
(une valeur par observateur, NIL pour celui qui n'a pas écouté à ce pas ou n'avait encore rien à mesurer), et se lisent
avec `serie-info` (`(serie-info mon-rmlp :surprise 0)`, ou par le nom de l'observateur) ou `info-reseaux` depuis
l'agent. Une erreur en écoutant ne casse pas le pas du réseau : elle reste dans `(erreur observateur)` (c'est le cas
d'un `rosom`, qui n'a pas encore d'`etat-symbolique`).

Un observateur ne change rien au réseau : avec ou sans lui, l'apprentissage et le jeu sont identiques au bit près
(vérifié par les tests, sur un `rmlp` avec bruit sur les poids). Un agent qui embarque le réseau ne propage rien à ses
observateurs : leurs réglages (`alpha`, `oubli`, `taille`) sont les leurs.

Deux sens de « s'observer » : un observateur markovien de ses propres états dit à quel point le réseau est prévisible
vu du dehors ; un réseau qui prédit la suite est aussi son propre modèle, et `surprise-prediction` mesure sa surprise
devant ce qui arrive vraiment (ci-dessous, « Usages possibles »).

**Attention aux pas** : une boucle qui appelle `learn` puis `run-mlp` à chaque instant fait écouter l'observateur deux
fois par instant ; `:moments '(:run)` ne garde que le jeu.

## L'état discret d'un réseau : `etat-symbolique` (`src/read-write.lisp`)

Pour suivre un réseau, on le résume à chaque pas par son **état discret**, `etat-symbolique` : une méthode par
classe, qui ne fait que lire l'état déjà calculé (comme `activation-state` pour `trace-activation`) ; il faut donc
avoir appelé avant `run-mlp`, `find-winner`, `rappeler`…

| Classe | `etat-symbolique` : l'état discret | Ce que mesure la surprise |
|---|---|---|
| `som` | le neurone gagnant (lu dans la distance de chaque neurone, écrite par `find-winner`) | l'imprévu de la **trajectoire** sur la carte |
| `mlp`, `rmlp`, `transformer` (et par défaut, tout `ann`) | l'indice de la sortie la plus forte ; 0/1 pour une seule sortie | l'imprévu de la **décision** du réseau |
| `perceptron` | le motif entier de ses sorties 0/1 (sorties indépendantes) | l'imprévu de la **classification** |
| `auto-assoc`, `hopfield` et ses variantes | le motif rappelé, arrondi | l'imprévu des **souvenirs** rappelés |
| `hopfield-moderne` | l'indice du motif appris vers lequel le rappel s'est tourné (attention maximale) | l'imprévu de la **suite des souvenirs** |
| `rosom` | — (erreur claire, comme `activation-state` : son réseau a deux cartes) | — |
| `observateur` | le dernier symbole qu'il a écouté (on peut observer un observateur) | l'imprévu de ce qu'il entend |

**Vérifié** : un `observateur` dont la source est une SOM à qui l'on présente deux stimuli en alternance trouve deux
gagnants, et l'alternance, une fois apprise, ne le surprend plus (surprise de 4,2 au début, 0,06 à la fin) ; suivant
une mémoire moderne qui rappelle trois motifs en boucle, il la trouve vite prévisible.

## Usages possibles

- **Analyser** les suites de gestes d'un chant (primitives des agents-gestes), les trajectoires d'une SOM sur un
  chant (`examples/pinson_som.lisp`, `labouche_som.lisp`), comparer le PIR de chants réels et de chants joués par un
  agent : une mesure de la « vie » d'un chant, qui manque aux mesures de ressemblance.
- **Jouer** : un `observateur` écoute un musicien (les notes envoyées par Pd) ou un autre agent (sa sortie OSC) et
  renvoie sa surprise comme signal de contrôle ; en boucle, cette surprise peut régler la température d'un
  `hopfield-boltzmann` ou d'un générateur pour garder le PIR dans une zone intéressante (ni trop prévisible, ni trop
  chaotique : la courbe de Wundt devenue asservissement).
- **Évoluer** : un terme de fitness d'« intérêt » pour la programmation génétique.
- **Les réseaux prédictifs comme auditeurs** : un `rmlp` ou un `transformer` qui prédit la trame suivante est lui-même
  un modèle probabiliste de la suite ; `surprise-prediction` mesure sa propre surprise, sans observateur markovien.
