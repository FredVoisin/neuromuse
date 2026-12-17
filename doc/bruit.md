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
| `rosom` | — | ses deux réglages à lui, `temp-som` et `temp-rosom` |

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

## Ce qui n'est pas fait

- **Le choix de la loi.** Elle est fixée par classe. Un réglage `loi-bruit` (uniforme, gaussien, multiplicatif
  w (1 + ε), qui garde les poids nuls à zéro sans règle à part) reste à faire.
- **Le moment du bruit.** Pour le `mlp`, le `transformer` et le `lenet`, le bruit pendant `learn` est proportionnel à
  `learn-fact` ; pour l'`esn`, il est le même pendant `run-esn` et `learn` ; les mémoires associatives ne bruitent
  que le rappel. Un réglage commun (pendant le jeu, pendant l'apprentissage, les deux) reste à faire.
- **Le bruit d'état** de Jaeger pour l'`esn` (un bruit sur l'état du réservoir pendant l'apprentissage, pour une boucle
  fermée plus robuste).
- **Savoir ce qu'une classe lit.** Une fonction qui dise quels réglages de bruit un réseau prend en compte, pour la
  requête OSC `état` et pour un agent.
- **Le `rosom`** : `temp-som` et `temp-rosom` ne sont pas encore rapprochés de `net-temp`.
