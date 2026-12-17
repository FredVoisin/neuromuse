# Le bruit : `net-temp` et `temp`

*Décembre 2026. Code : `noise`, `bruiter-connexions`, `remplacer-au-hasard` (`src/maths.lisp`) et les méthodes de
chaque classe ; test : `tests/neuromuse.lisp` (sous-test « bruit »).*

Tout réseau de neuromuse a deux réglages de bruit, hérités de la classe `ann` :

- **`net-temp`, le bruit des connexions.** À chaque pas, les poids utilisés reçoivent un tirage au hasard. Le tirage
  ne vaut que pour ce pas : les poids appris ne changent pas.
- **`temp`, le bruit des sorties.** Ce que le réseau rend est rendu au hasard, en partie.

Les deux valent 0 par défaut, et alors rien n'est tiré : le calcul est exactement celui d'un réseau sans bruit. On
les règle au REPL, `(setf (net-temp r) 0.05)`, ou en direct par OSC, `/neuromuse/control net-temp 0.05`. Un `agent`
les propage aux réseaux qu'il contient (`src/agent.lisp`).

Quelques classes ont d'autres réglages de bruit : le `rosom` (`temp-som`, `temp-rosom`, `bruit-poids`) et le `rmlp`
(`bruit-forcage`). `noiser` les règle tous de la même façon, chaque réseau prenant ceux qu'il lit (voir
plus bas).

## Ce que fait chaque classe

| Classe | `net-temp` (connexions) | `temp` (sorties) |
|---|---|---|
| `mlp`, `rmlp` | chaque poids reçoit un tirage uniforme entre −p et +p ; pendant `learn`, entre −(`learn-fact` × p) et +(`learn-fact` × p) | chaque sortie (la couche de sortie seulement) est remplacée, avec la probabilité p, par une valeur au hasard entre 0 et 1 |
| `perceptron` | chaque poids reçoit un tirage entre −p et +p, aussi pendant l'apprentissage | passé à `out-fun` : ignoré par `binary` (le défaut), température du perceptron probabiliste avec `boltzmann` |
| `transformer`, `lenet` | idem | idem |
| `neocognitron` | idem | idem, sur la réponse de chaque plan |
| `som` | chaque terme entrée × poids, et chaque poids comparé à l'entrée, reçoit un tirage entre −p et +p | voir plus bas |
| `rsom` | chaque poids reçoit un tirage entre −p et +p dans le calcul des écarts intégrés | — |
| `hopfield`, `hopfield-creux`, `hopfield-sequence` | chaque connexion existante (poids non nul) reçoit un tirage entre −p et +p, à chaque pas du rappel | chaque cellule est tirée à pile ou face avec la probabilité p |
| `hopfield-moderne` | les motifs gardés, qui sont les poids de sa couche d'attention, reçoivent un tirage entre −p et +p | idem |
| `hopfield-boltzmann` | comme `hopfield` | la température de Boltzmann du rappel de Glauber (inchangé) |
| `hopfield-continu` | comme `hopfield`, tiré une fois pour toute la relaxation | chaque cellule de l'état final est remplacée, avec la probabilité p, par une valeur au hasard entre 0 et 1 |
| `auto-assoc` | comme `hopfield` | chaque cellule est remplacée, avec la probabilité p, par une valeur au hasard entre −1 et 1 (le domaine de `tanh`) |
| `esn` | chaque poids de `W_in`, chaque connexion existante de `W` et chaque poids de `W_out` reçoivent un tirage entre −p et +p, à chaque pas de `run-esn` et de `learn` | chaque sortie reçoit un bruit gaussien d'écart type p (la lecture est linéaire, sans domaine borné) |
| `rosom` | — | `temp` sur `activation` (ce que lisent les serveurs) ; et pour le gagnant ses réglages à lui : `temp-som` et `temp-rosom`, ou `bruit-poids` pour le modèle `:kaipainen-1997` |

`temp` a donc une loi par famille : remplacement au hasard pour les sorties bornées, Boltzmann pour
`hopfield-boltzmann` et le perceptron probabiliste, bruit gaussien additif pour la sortie linéaire de l'`esn`.

## Deux règles

**Le bruit ne crée pas de connexion.** Dans les Hopfield et l'`esn`, seules les connexions existantes sont bruitées
(`bruiter-connexions`). Un `hopfield-creux` reste creux, et la diagonale d'un Hopfield reste nulle. Le réservoir de
l'`esn`, qui n'a que 10 % de connexions, ne devient pas dense : il resterait sinon dix fois plus lent, et ce ne serait
plus le même réservoir.

**À bruit nul, rien ne change.** Avec `net-temp` et `temp` à 0, aucun tirage n'est fait : la suite des nombres au
hasard n'avance pas, et une graine donne le même résultat qu'avant décembre 2026. C'est vérifié par le test, et
avant/après le changement sur toutes les classes touchées.

## La `som` : `net-temp`, et `temp` pour les pièces anciennes

Jusqu'en décembre 2026, la `som` ignorait `net-temp` et utilisait `temp` pour un bruit de connexions : un tirage
uniforme entre −`temp`/2 et +`temp`/2 sur chaque terme entrée × poids. Elle lit maintenant `net-temp`, comme les
autres classes, avec la même loi qu'elles (entre −p et +p).

`temp` reste pris en compte pour les pièces anciennes : quand `net-temp` est nul, la `som` utilise `temp` comme avant,
avec sa loi et ses tirages. Une `som` réglée par `temp` rejoue donc bit pour bit. Quand les deux sont réglés,
`net-temp` l'emporte. Le `rosom` n'a pas changé.

## Régler le bruit de n'importe quel réseau : `noiser`

*Code : `src/bruit.lisp`.*

`(noise-settings r)` dit quels réglages de bruit le réseau `r` lit, en mots-clés :

| Classe | `noise-settings` |
|---|---|
| la plupart (`mlp`, `transformer`, `lenet`, `neocognitron`, `som`, Hopfield, `auto-assoc`, `esn`) | `:net-temp :temp` |
| `perceptron` | `:net-temp`, plus `:temp` si `out-fun` n'est pas `binary` |
| `rmlp` | `:net-temp :temp :bruit-forcage` (ce dernier n'agit qu'avec `forcage`) |
| `rsom` | `:net-temp` |
| `rosom` | `:temp :temp-som :temp-rosom`, ou `:temp :bruit-poids` pour le modèle `:kaipainen-1997` |
| `agent` | `:net-temp :temp`, qu'il propage, et ceux de tous ses réseaux |

`(noiser r :net-temp 0.05 :temp-som 0.1 ...)` règle sur `r` ceux de ces réglages qu'il lit, et ignore les autres
avec un avertissement. Il rend `r`, et en second la liste des réglages ignorés. Les clés peuvent être des chaînes : en
OSC, `/neuromuse/control noiser net-temp 0.05 temp-som 0.1` ; la casse et les accents sont ignorés. La requête
`/neuromuse/control état noise-settings` répond la liste des réglages lus.

Une valeur peut être une fonction de la valeur actuelle : `(noiser r :temp (lambda (x) (* x 0.5)))` divise
`temp` par deux. Sur un agent, chaque réseau applique la fonction à sa propre valeur :
`(noiser agent :temp-som (lambda (x) (* x 0.5)))` divise par deux le `temp-som` de chaque `rosom`, quelle qu'en
soit la valeur. La fonction est appliquée une fois, au moment du réglage ; on ne peut pas l'envoyer en OSC.

Pour un `agent` :
- `net-temp` et `temp` sont réglés sur l'agent lui-même, qui les propage à ses réseaux selon ses règles de propagation
  (`:arret`, `:facteur`...), comme `(setf (net-temp agent) ...)` ;
- les autres réglages vont, tels quels, à chacun de ses réseaux qui les lit, et aux agents qu'il contient ;
- un réglage qu'aucun réseau ne lit est ignoré, avec un avertissement.

Dans le code de 2001-2003 (`legacy/`), `noiser` était l'ancien nom de `noise`, qui bruite une valeur : un fichier
ancien qui l'appelle doit être corrigé en `noise` avant d'être rejoué.

Une classe qui lit un autre réglage de bruit, dans neuromuse ou ailleurs, ajoute une méthode à `noise-settings` ; le
réglage doit être le nom d'un accesseur qu'on peut régler par `setf`.

## Un bruit qui change pendant le jeu : le programme `noiser-fct`

`noiser-fct` est un programme de bruit : des réglages, chacun avec une fonction du réseau. Au début de chaque pas, chaque
fonction reçoit le réseau et rend la valeur du réglage :

```lisp
(setf (noiser-fct r) (list :net-temp (lambda (r) (/ 0.1 (1+ (epoch r))))))   ; un recuit selon l'époque
(setf (noiser-fct r) (list :temp (lambda (r) (* 0.2 (current-error r)))))    ; le bruit suit l'erreur
(setf (noiser-fct r) nil)                                                    ; plus de programme
```

- **Le pas** est celui des mesures d'état (doc/info-etat.md) : `learn`, `run-mlp`, `find-winner`, `run-esn`… Un pas qui
  en appelle un autre sur le même réseau (un `learn` qui appelle `run-mlp`) ne compte qu'une fois.
- **Une fonction qui rend `nil`** laisse le réglage tel quel : un programme peut n'agir que dans certains cas.
- **Les clés** sont celles de `noiser` : un réglage que le réseau ne lit pas est retiré du programme, avec un
  avertissement ; une valeur qui n'est pas une fonction (une lambda, `#'f` ou le nom d'une fonction) est une erreur.
- **Une fonction qui signale une erreur** est retirée du programme, avec un avertissement, et le pas continue : une
  erreur ne casse pas un pas en concert.
- **Sur un agent**, `(setf (noiser-fct agent) ...)` donne à chacun de ses réseaux les entrées qu'il lit, y compris
  `net-temp` et `temp`, sans passer par les règles de propagation. Chaque fonction reçoit alors le réseau, pas l'agent.
  Le programme d'un réseau est remplacé par celui que l'agent lui donne.
- **Sans programme** (le défaut), rien n'est appelé et le pas est le même qu'avant.
- Le programme n'a pas d'initarg et `save` ne l'écrit pas : une lambda ne se relit pas. Il ne se règle pas en OSC.

## Ce qui n'est pas fait

- **Le choix de la loi.** Elle est fixée par classe. Un réglage `loi-bruit` (uniforme, gaussien, multiplicatif
  w (1 + ε), qui garde les poids nuls à zéro sans règle à part) reste à faire.
- **Le moment du bruit.** Pour le `mlp`, le `transformer` et le `lenet`, le bruit pendant `learn` est proportionnel à
  `learn-fact` ; pour l'`esn`, il est le même pendant `run-esn` et `learn` ; les mémoires associatives ne bruitent
  que le rappel. Un réglage commun (pendant le jeu, pendant l'apprentissage, les deux) reste à faire.
- **Le bruit d'état** de Jaeger pour l'`esn` (un bruit sur l'état du réservoir pendant l'apprentissage, pour une boucle
  fermée plus robuste).
- **Le `rosom`** : `temp-som` et `temp-rosom` ne sont pas encore rapprochés de `net-temp`.
