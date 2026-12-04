# Libérer les ports UDP encore ouverts par SBCL

Quand on relance un agent ou un serveur OSC, on voit parfois cette erreur :
`Socket error in "bind": EADDRINUSE (Address already in use)`. Le port (9010, 9011…) est encore tenu par
l'image Lisp. Cette fiche explique comment le libérer.

## Le principe

neuromuse n'a pas de registre global des sockets. Chaque socket UDP **appartient à un fil (thread) serveur** :

- `osc-input-server` et `osc-control-server` (`src/osc.lisp`) ouvrent une socket, l'écoutent tant que
  `(superdaemon ann)` est vrai, puis la ferment dans un `unwind-protect` ;
- `osc-output-server` n'écoute rien : il ne tient aucun port.

Pour libérer un port, il faut donc **faire sortir le fil qui l'écoute**. La socket se ferme alors d'elle-même.
Un fil d'écoute est bloqué dans `socket-receive`, et il ne relit `superdaemon` qu'après avoir reçu un paquet :
mettre `superdaemon` à `NIL` ne suffit pas s'il ne reçoit plus rien.

## 1. Voir qui tient quel port

Dans un terminal :

```
lsof -nP -iUDP | grep sbcl
```

Dans SLIME, la liste des fils de l'image :

```lisp
(mapcar #'sb-thread:thread-name (sb-thread:list-all-threads))
```

Noms des fils créés par neuromuse :

| Fil | Créé par | Port tenu |
|---|---|---|
| `"agent-oiseau entree"` | `lancer-agent-osc`, `lancer-agent-syrinx` | `entree` (9010 par défaut) |
| `"agent-oiseau controle"` | idem | `controle` (9011) |
| `"agent-oiseau sortie"` | idem | aucun (il envoie, vers 9012 ou 9001) |
| `"osc-player-…"` | `play-osc` (qui appelle `play-events-osc`) | aucun |
| le nom donné à `mk-process` | un serveur lancé à la main | le port passé au serveur |

## 2. Arrêter proprement les agents connus

```lisp
(mapc (lambda (e) (arreter-agent-osc (first e))) *agents-osc*)
```

`*agents-osc*` garde chaque agent lancé, avec ses ports d'écoute. `arreter-agent-osc` met `superdaemon` à
`NIL`, puis envoie un petit message sur chaque port d'écoute. Les fils sortent alors de leur attente, voient
qu'ils doivent s'arrêter et ferment leur socket.

Pour un réseau dont on a lancé les serveurs à la main, l'équivalent :

```lisp
(setf (superdaemon net) nil)
(send-osc (list "/stop") "127.0.0.1" 9011)   ; un paquet par port d'écoute, pour réveiller le fil
```

## 3. Si `*agents-osc*` est vide mais que des fils tournent encore

C'est le cas quand l'agent a été perdu (variable écrasée) ou que le fichier a été rechargé. On termine alors
les fils directement :

```lisp
(dolist (th (sb-thread:list-all-threads))
  (let ((n (sb-thread:thread-name th)))
    (when (and n (search "agent-oiseau" n))
      (sb-thread:terminate-thread th))))
```

`terminate-thread` déroule le fil, donc l'`unwind-protect` ferme bien la socket. Le filtre sur le nom laisse
tranquilles les fils de SLIME et le finaliseur. Pour un serveur lancé à la main, remplacer `"agent-oiseau"`
par le nom donné à `mk-process`.

Si un fil bloqué dans `socket-receive` ne s'arrête pas, lui envoyer un paquet quelconque pour le réveiller :

```lisp
(send-osc (list "/stop") "127.0.0.1" 9010)
(send-osc (list "/stop") "127.0.0.1" 9011)
```

Puis vérifier avec `lsof` (étape 1) que les ports sont libres.

## 4. En dernier recours : redémarrer l'image

```
M-x slime-restart-inferior-lisp
```

Le processus SBCL se termine et le système libère tous ses ports. Il faut ensuite recharger le système
(`,cd ~/projets/neuromuse/`, puis `(asdf:load-system …)`).

C'est **la seule solution** si un port est tenu alors qu'aucun fil ne l'écoute plus : socket orpheline,
laissée par un fil tué avant que les serveurs ne ferment leur socket dans un `unwind-protect` (voir
[opensoundcontrol.md](opensoundcontrol.md), section 5). Plus aucun objet Lisp ne la référence, on ne peut
donc plus la fermer de l'intérieur.

## Pour éviter d'en arriver là

- Arrêter un agent avec `arreter-agent-osc` (ou `oublier-agent`, qui l'appelle) avant de le remplacer ou de
  recharger son fichier.
- Garder l'objet rendu par `charger-agent` dans une variable (`defparameter *a* …`) : sans référence, on ne
  peut plus l'arrêter proprement.
- Ne pas lancer deux agents sur les mêmes ports. Pour en faire tourner plusieurs, passer d'autres ports :
  `(lancer-agent-osc a :entree 9110 :controle 9111)`.
