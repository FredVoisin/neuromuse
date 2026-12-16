# Le réseau à états d'écho (`esn`)

*Décembre 2026. Code : `src/esn.lisp` ; exemple : `examples/esn-mso.lisp`.*

Un *echo state network* (Jaeger 2001, 2002) est un réseau récurrent dont **on n'apprend que la lecture**. Le
**réservoir** est tiré au hasard une fois pour toutes, puis laissé tel quel : ce sont N neurones `tanh` reliés de façon
creuse. Il garde en mémoire un écho des entrées récentes, et une simple régression linéaire apprend à lire cet écho.
L'apprentissage n'a donc ni rétropropagation à travers le temps ni descente de gradient : une seule résolution suffit.

C'est l'autre façon de donner de la mémoire à un réseau, à côté du `rmlp`. Le `rmlp` apprend tous ses poids, mais sur
un seul pas (voir [mlp-recurrents.md](mlp-recurrents.md), section 5) ; l'`esn` n'apprend rien dans sa récurrence, mais
sa lecture voit tout l'état du réservoir.

## Les équations

```
x(n+1) = (1 - fuite) x(n) + fuite tanh( W-in [1 ; u(n+1)] + W x(n) )
y(n)   = W-out [1 ; u(n) ; x(n)]
```

- `u` est l'entrée, `x` l'état du réservoir, `y` la sortie.
- `W-in` est tirée uniformément dans [−`echelle-entree`, `echelle-entree`].
- `W`, le réservoir, n'a qu'une part `creux` de connexions non nulles. Elle est ramenée au **rayon spectral**
  `rayon-spectral`, estimé par itérations de puissance. Un rayon inférieur à 1 fait oublier à l'état sa condition
  initiale : c'est la **propriété d'écho**. Plus il est proche de 1, plus la mémoire est longue.
- `W-out` est la seule matrice apprise, par **régression ridge** : W-out = B (A + λI)⁻¹, avec A = Σ z zᵀ, B = Σ y zᵀ
  et z = [1 ; u ; x]. Le système est résolu par Cholesky. λ est le slot `regularisation`.

`net` vaut `(W-in W W-out)`. Les calculs sont en double précision.

## Construire, apprendre, jouer

```lisp
(make-esn mon-esn 1 1 :taille 200 :rayon-spectral .95 :lavage 100)

(train-esn mon-esn entrees buts :verbose t)   ; listes de séquences, une trame = une liste de nombres
(run-esn mon-esn :in '(0.3))                  ; un pas ; la prédiction est dans (output mon-esn)
(generer mon-esn 100 :amorce amorce)          ; boucle fermée : la sortie redevient l'entrée
```

Comme pour les autres architectures de neuromuse, `learn` fait **un pas** sur `(input self)` et `(goal self)`, et rend
le réseau. Mais ici, un pas ne touche pas à `W-out`. Il fait avancer le réservoir et **accumule** A et B ; c'est
`resoudre` qui calcule ensuite `W-out` et met l'erreur d'apprentissage (racine de l'erreur quadratique moyenne) dans
`current-error`. `train-esn` enchaîne le tout : il appelle `clear`, puis, pour chaque séquence, `vider-etat` suivi
d'un `learn` par trame, et enfin `resoudre`.

| Slot | Défaut | Rôle |
|---|---|---|
| `taille` | 100 | nombre de neurones du réservoir |
| `rayon-spectral` | 0,9 | rayon spectral de W : la durée de la mémoire |
| `creux` | 0,1 | part de connexions non nulles de W |
| `fuite` | 1,0 | taux de fuite : 1 = pas de fuite, plus petit = état plus lent |
| `echelle-entree` | 1,0 | amplitude de W-in |
| `regularisation` | 10⁻⁶ | λ de la régression ridge |
| `lavage` | 0 | premiers pas de chaque séquence écartés de la régression, le temps que l'état oublie son départ |

D'autres fonctions sont utiles :
- `vider-etat` remet l'état à zéro, ou à un vecteur donné, entre deux séquences indépendantes ; il garde les poids.
- `clear` oublie en plus les statistiques accumulées.
- `generer` exige autant de sorties que d'entrées.

## Un exemple mesuré

`examples/esn-mso.lisp` prédit une somme de deux sinusoïdes de fréquences incommensurables, sin(0,2 n) + sin(0,311 n).
C'est le *multiple superimposed oscillators* des démonstrations de Jaeger. Le réservoir a 200 neurones, l'apprentissage
dure 2000 pas, dont 100 de lavage, et le test 500 pas.

```lisp
(load "examples/esn-mso.lisp")
(esn-mso-demo)                 ; graine 1, rayon spectral 0,95
(esn-mso-demo :rayon 0.5)
```

La NRMSE est l'erreur divisée par l'écart type du signal. Pour comparaison, la prédiction naïve y(n+1) = y(n) donne
une NRMSE de 0,262.

| Réglage | NRMSE à un pas | Boucle fermée, erreur au pas 10 | au pas 30 | au pas 100 |
|---|---|---|---|---|
| rayon 0,95, graine 1 | 0,0007 | 0,037 | 0,34 | 0,87 |
| rayon 0,95, graine 2 | 0,0006 | 0,046 | 0,27 | 0,26 |
| rayon 0,5, graine 1 | 0,0003 | 0,006 | 0,030 | 0,002 |

La prédiction à un pas est presque exacte. En boucle fermée, l'erreur s'accumule. Sur ces trois essais, le rayon 0,5
tient mieux que le rayon 0,95 : ce signal demande peu de mémoire. Ce ne sont que trois essais, pas une règle.

La propriété d'écho se vérifie : partis de deux états opposés (tout à 1, tout à −1), sous la même entrée, les deux
réservoirs ne diffèrent plus que de 10⁻¹⁵ après 200 pas. L'exemple tourne en environ une seconde.

## Ce qui n'est pas fait

- `save`, une vue dans la fenêtre graphique, les serveurs UDP/OSC.
- Le retour de la sortie vers le réservoir, la matrice W-back de Jaeger 2001.
- Une lecture sur des états d'ordre 2 (x²).
- Un sous-test dans `tests/neuromuse.lisp`.

## Références

- H. Jaeger, *The "echo state" approach to analysing and training recurrent neural networks*, GMD Report 148, 2001.
- H. Jaeger, *Tutorial on training recurrent neural networks, covering BPPT, RTRL, EKF and the "echo state network"
  approach*, GMD Report 159, 2002.
- H. Jaeger et H. Haas, « Harnessing nonlinearity: predicting chaotic systems and saving energy in wireless
  communication », *Science* 304, 2004.
- M. Lukoševičius, « A practical guide to applying echo state networks », in *Neural Networks: Tricks of the Trade*,
  2ᵉ éd., Springer, 2012.
