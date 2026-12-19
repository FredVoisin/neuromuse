# Mesurer l'état d'un réseau à chaque pas : `info`

*Décembre 2026. Code : `src/info.lisp` (les couches de chaque classe, les moments, la lecture) et `src/information.lisp` (les mesures, fonctions pures) ; slots `info`, `info-mesures`, `info-max` de la classe `ann`
(`src/neuromuse-main.lisp`) ; tests : `tests/neuromuse.lisp` (sous-test « info »).*

Un réseau qui joue ou qui apprend peut décrire son propre état à chaque pas : à quel point ses couches cachées sont
saturées, sur combien de cellules son activité se répartit, etc. Ces valeurs sont faites pour être relues par l'agent
qui embarque le réseau, ou envoyées ailleurs (Pd, Max) par qui les lit.

## Sommaire

1. [En bref](#1-en-bref)
2. [Les trois slots](#2-les-trois-slots)
3. [Un enregistrement](#3-un-enregistrement)
4. [Les mesures](#4-les-mesures)
5. [Les couches de chaque classe](#5-les-couches-de-chaque-classe)
6. [Quand un pas est enregistré](#6-quand-un-pas-est-enregistré)
7. [Lire les mesures, depuis un agent](#7-lire-les-mesures-depuis-un-agent)
8. [Ajouter une mesure](#8-ajouter-une-mesure)
9. [Précautions de lecture](#9-précautions-de-lecture)
10. [Pas encore fait](#10-pas-encore-fait)

## 1. En bref

```lisp
(make-mlp m 3 2 8)
(setf (info-mesures m) t)          ; toutes les mesures ; NIL (défaut) : aucune
(setf (input m) '(.1 .5 .9))
(run-mlp m)
(derniere-info m)
;; => (:MOMENT :RUN :EPOQUE 0 :TEMPS 1234.56d0 :COUCHES ("cachee-1" "sortie")
;;     :H-BINAIRE (0.98 0.97) :H-REPARTITION (0.99 0.97) :ACTIVITE (0.49 0.47) :SATURATION (0.0 0.0))
(derniere-info m :h-binaire)       ; => (0.98 0.97), une valeur par couche
```

## 2. Les trois slots

| Slot | Défaut | Rôle |
|---|---|---|
| `info-mesures` | NIL | NIL : rien n'est calculé, `info` reste NIL. T : toutes les mesures connues. Une liste de noms : seulement celles-là, p. ex. `'(:h-binaire :saturation)`. Un nom inconnu est refusé. Le remettre à NIL vide `info`. |
| `info` | NIL | Les enregistrements, le plus récent en tête (comme `history-error`). |
| `info-max` | 1 | Le nombre d'enregistrements gardés : 1, l'état du dernier pas ; NIL, sans limite (attention à la mémoire sur un agent qui joue longtemps). |

`info-mesures` et `info-max` ont un initarg (`:info-mesures`, `:info-max`) et sont réglables à tout moment, à la REPL
ou par le serveur de contrôle OSC (`/neuromuse/control info-max 100`). `info` n'en a pas : `save` ne l'écrit pas, pas
plus que les activations des couches cachées (`couches-cachees`, voir plus bas).

## 3. Un enregistrement

Une plist :

| Clé | Valeur |
|---|---|
| `:moment` | `:run` (un pas de jeu) ou `:learn` (un pas d'apprentissage) |
| `:epoque` | `(epoch ann)` à ce moment |
| `:temps` | l'heure, en secondes (`get-internal-real-time`, double précision) |
| `:couches` | les noms des couches mesurées, dans l'ordre (section 5) |
| une clé par mesure | la liste des valeurs, une par couche ; NIL quand la mesure n'a pas de sens pour la couche |
| `:observateurs`, `:surprise`, `:incertitude`, `:info-predictive` | seulement si le réseau porte des observateurs (section 7) : leurs noms, puis leurs mesures, une valeur par observateur |

Si une mesure échoue, le pas n'est pas interrompu : l'enregistrement porte `:erreur` et le message.

## 4. Les mesures

Chaque couche a un **domaine**, déduit de sa fonction de transfert :

| Domaine | Fonctions | Lecture |
|---|---|---|
| `:unite` | `logistic`, `binary`, `boltzmann` | valeurs dans [0, 1], lues comme la probabilité que la cellule soit allumée |
| `:bipolaire` | `sigmoide`, `sign`, `tanh` | valeurs dans [−1, 1], ramenées à [0, 1] par (x + 1)/2 |
| `:distribution` | poids d'attention du `transformer` | une distribution de probabilité |
| `:reel` | `relu`, `softplus`, `linear`, et le reste | valeurs quelconques |

Les quatre mesures de départ, pour une couche de n cellules d'activations a_1 … a_n (p_j leur lecture en
probabilités pour `:unite` et `:bipolaire`) :

| Mesure | Définition | NIL pour |
|---|---|---|
| `:h-binaire` | entropie binaire moyenne, en bits par cellule : (1/n) Σ_j [−p_j log₂ p_j − (1 − p_j) log₂ (1 − p_j)]. 0 quand toutes les cellules sont saturées à 0 ou 1, 1 quand toutes sont à 1/2 : à quel point les cellules sont indécises | `:reel`, `:distribution` |
| `:h-repartition` | entropie de la répartition de l'activité sur les cellules, divisée par log n : q_j = p_j / Σ_k p_k (avec \|a_j\| à la place de p_j pour `:reel`, et la distribution elle-même pour `:distribution`), puis (−Σ_j q_j log q_j) / log n. 0 = toute l'activité sur une cellule, 1 = également répartie. Pour une tête d'attention : à quel point elle regarde large | moins de 2 cellules |
| `:activite` | moyenne des p_j (des a_j pour `:reel`) : la part de la couche qui est allumée | — |
| `:saturation` | part des cellules avec p_j < 0,05 ou p_j > 0,95 | `:reel`, `:distribution` |

## 5. Les couches de chaque classe

Seul ce que le réseau garde déjà de son dernier pas est mesuré : rien n'est recalculé.

| Classe | Couches (noms dans `:couches`) |
|---|---|
| `mlp`, `rmlp` | `cachee-1`, `cachee-2`… puis `sortie`. Les activations cachées du dernier `run-mlp` ou `learn` sont désormais gardées dans le slot `couches-cachees` (elles n'existaient qu'en variables locales). Pour `learn`, ce sont celles du pas, calculées avant la correction des poids, comme `(output mlp)`. |
| `transformer` | à la dernière position, l'instant présent : `bloc-k`, la couche cachée du FFN du bloc k (slot `couches-cachees`) ; `attention-k-t`, les poids d'attention de la tête t du bloc k (domaine `:distribution`) ; `sortie` |
| `lenet` | une couche par module de `couches-effectives` (`conv-1`, `pool-2`…, la dernière est la convolution de sortie), lue dans `cartes` : en dimension 1 les canaux de la dernière position, en dimension 2 toute la grille. Domaine : la fonction de la convolution ; celui de l'entrée pour `:pool` et `:global` |
| `neocognitron` | idem (`s-1`, `c-2`…) : cellules S `:reel`, cellules C `:unite` (ψ = φ/(α + φ)) |
| `som`, `rsom` | `carte` : l'activité de chaque cellule, normalisée comme dans la fenêtre Ltk, 1 − (d − d_min)/(d_max − d_min) : 1 pour le gagnant, 0 pour la cellule la plus loin, d'après les distances que `find-winner` (ou `learn`) a laissées dans les neurones (pour la `rsom`, \|y\|). Domaine `:unite` par convention |
| `rosom` | `contexte` : la valeur de contexte de chaque cellule (troisième élément de `input-context`), `:reel`. Les réponses des cellules ne sont pas gardées, et les recalculer referait les tirages de `noise-som`/`noise-rosom` |
| `perceptron`, `auto-assoc`, `hopfield` et ses variantes | `sortie` : l'état des cellules. `perceptron` : domaine de sa `out-fun` ; `auto-assoc` : `:bipolaire` (tanh) ; Hopfield : `:unite` |

## 6. Quand un pas est enregistré

Après chaque appel des fonctions de pas, par une méthode `:around` :

| Moment | Fonctions |
|---|---|
| `:learn` | `learn` (toutes les classes), `backpropagate` (`transformer`, `lenet`) |
| `:run` | `run-mlp`, `run-perceptron`, `run-auto-assoc`, `run-hopfield`, `rappeler`, `run-transformer`, `run-lenet`, `run-neocognitron`, `find-winner` (`som`, `rsom`, `rosom`), `run-esn` (depuis le 17 décembre 2026) |

**Un pas qui en appelle d'autres sur le même réseau ne compte qu'une fois** : un `learn` qui appelle `find-winner` ou
`backpropagate`, un `rappeler` qui itère `run-hopfield`, donnent un seul enregistrement. Les boucles qui appellent ces
fonctions (`train-*`, `generate`, `rejouer`, les serveurs UDP/OSC) enregistrent donc un pas par appel.

**Les mesures ne changent rien au réseau** : elles lisent son état sans tirer au hasard. Avec ou sans elles,
l'apprentissage et le jeu sont identiques au bit près (vérifié par les tests, sur un `rmlp` avec bruit sur les poids).
Quand `info-mesures` vaut NIL, le seul coût est un test par pas.

Après le pas et avant l'enregistrement, les **observateurs** du réseau l'écoutent (section 7).

## 7. Lire les mesures, depuis un agent

| Fonction | Rend |
|---|---|
| `(derniere-info ann)` | le dernier enregistrement |
| `(derniere-info ann :h-binaire)` | ses valeurs pour une mesure, une par couche |
| `(serie-info ann :h-binaire "cachee-1")` | les valeurs d'une mesure pour une couche (son nom ou son rang), du plus ancien au plus récent, sur les enregistrements gardés (`info-max`) |
| `(info-reseaux agent motif)` | le dernier enregistrement de chaque réseau d'un `agent` qui correspond à `motif` (voir `chemin-correspond-p`), en `(chemin . enregistrement)` |
| `(couches-info ann)` | les couches mesurables au dernier pas, en `(nom domaine valeurs)`, sans rien enregistrer |

Un `agent` a son propre `info-mesures`, qui descend à tous ses réseaux comme `temperature` (règle `t` dans
`*propagation-defaut*`) : `(setf (info-mesures agent) '(:h-binaire))` règle tous les réseaux embarqués.
`info-max` ne descend pas : il se règle réseau par réseau, ou avec `regler-reseaux`.

**Un réseau qui s'observe.** Un réseau peut porter des observateurs (`ajouter-observateur`, slot `observateurs`, voir
[dynamique-information.md](dynamique-information.md)) : après chacun de ses pas, ils l'écoutent et mesurent la
surprise, l'incertitude et l'information prédictive de son état discret (sa sortie la plus forte par défaut, ou ce que
donne leur `fonction-symbole`, p. ex. le code binaire d'une couche cachée). Si `info-mesures` n'est pas NIL, ces
valeurs s'ajoutent à l'enregistrement, une par observateur, et `(serie-info ann :incertitude 0)` en donne la suite
pour le premier observateur (ou par son nom, `"MON-RMLP/OBS"`). Contrairement aux mesures de la section 4, elles
dépendent de tous les pas précédents : c'est un modèle appris en écoutant.

## 8. Ajouter une mesure

Une mesure est une fonction de `(domaine valeurs)` qui rend un nombre, ou NIL :

```lisp
(definir-mesure-info :maximum
  (lambda (domaine valeurs)
    (declare (ignore domaine))
    (reduce #'max valeurs)))

(setf (info-mesures m) '(:maximum :h-binaire))
```

Les mesures connues sont dans `*mesures-info*`, dans l'ordre de leur définition ; `t` les demande toutes.

## 9. Précautions de lecture

- **L'entropie binaire est une mesure de saturation.** Pour une cellule logistique, a = 1/(1 + e^(−z/pente)) : son
  entropie ne dépend que de |z|/pente. Sa valeur absolue dépend donc de la pente de la fonction de transfert et de la
  taille des poids appris autant que de ce que le réseau traite. Comparer des pas d'un même réseau a un sens, comparer
  deux réseaux appris différemment en a peu. En régime très saturé, elle compte surtout les quelques cellules proches
  de leur seuil ; en régime peu contrasté, elle mesure plutôt la force moyenne des sommes pondérées.
- **L'entropie de répartition suit surtout le nombre de cellules allumées** dans une couche logistique saturée :
  à lire avec `:activite`.
- **`som` : l'activité est une normalisation par convention** (celle de la fenêtre Ltk) : son entropie binaire et sa
  saturation dépendent de cette convention.

## 10. Pas encore fait

- **L'information mutuelle** (entre cellules et sortie, entre couches, entre cellules et une grandeur donnée par
  l'agent) : elle ne se calcule pas sur un instant mais sur une suite d'instants, une fenêtre glissante d'états
  (comme les observateurs, qui gardent un modèle d'un pas à l'autre).
- **L'envoi en OSC** des enregistrements : il sera géré par l'agent ou le programme qui les lit.
- Une classe sans méthode `couches-info` propre est mesurée sur sa sortie (`output`) ; une classe qui garde d'autres
  états ajoute une méthode `couches-info`.
