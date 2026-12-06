# FoLoSo

**Fortran Logistics Software** : un simulateur de halle logistique. Un pont roulant décharge des trains de bobines, les range, les prépare et les recharge. Tout le calcul est en Fortran. Une page web montre la halle et anime le pont.

![La halle au repos : 7 zones de rangement, les postes de cerclage et d'emballage, la voie ferrée](docs/capture-halle.png)

## Ce que c'est

Un projet personnel, pour le plaisir et pour pratiquer le Fortran moderne sur un sujet concret.

La halle, les vitesses, les tailles et les règles sont inventées. Rien ne vient d'un site réel. Les règles d'empilement des bobines s'inspirent de guides publics d'entreposage.

C'est une maquette : le modèle est simple, et il grandit lot par lot.

## Ce qui est fait

- **Trajets du pont.** Chaque trajet est calculé par un A* sur une grille 3D. Les trois axes bougent en même temps. Un changement de direction coûte du temps, davantage avec une bobine lourde : le pont va droit et ne zigzague pas.
- **Train.** Un train de 10 wagons arrive plein. Le pont le décharge, puis le recharge.
- **Bobines.** Trois tailles : petite (1,4 m de diamètre), moyenne (2 m), grosse (2,6 m). Elles sont couchées sur l'arrondi.
- **Zones de rangement.** Sept zones, chacune prévue pour une taille. 219 berceaux au sol.
- **Deux niveaux.** Une bobine peut se poser dans le creux entre deux bobines du sol, si celles-ci sont de la taille de la zone. Une bobine qui en porte une autre ne se prend pas.
- **Cerclage et emballage.** Douze postes, plus quatre postes de vérification. Une bobine est cerclée, puis emballée, dans cet ordre. Seule une bobine emballée part sur le train.
- **Vérification par un humain.** Un bonhomme entre par la porte piétonne, marche jusqu'à la zone choisie et vérifie ses bobines. Tant qu'il y est, la zone est fermée : le pont la contourne, et rien ne s'y prend ni ne s'y pose.
- **Mouvements à la main.** Un clic sur une bobine, un clic sur sa destination. Le programme refuse ce que les règles interdisent, et dit pourquoi.
- **Vues.** Le plan vu de dessus, une vue de travée (une rangée vue de côté), la hauteur du crochet pendant le mouvement.
- **Historique.** Chaque mouvement est noté. L'état de la halle est gardé sur disque d'un lancement à l'autre.

![Une préparation en cours : le pont porte une bobine vers l'emballage](docs/capture-preparation.png)

![Un déchargement : le pont range une grosse bobine, des bobines emballées attendent en stock](docs/capture-dechargement.png)

![Un humain travaille dans la zone M2, fermée et hachurée en rouge : le pont la contourne pour décharger](docs/capture-contournement.png)

## Ce qui vient

- La durée des traitements, avec une horloge de simulation.
- Plusieurs humains, dans plusieurs zones à la fois.
- Les camions, sur trois places, pour les départs vers un client ou un autre site.
- Les portes : ouvertes ou fermées, et leur pilotage.
- Les chemins piétons, interdits de survol.
- Les feux tricolores, qui bloquent une zone quand quelqu'un y entre.
- Plusieurs ponts sur les mêmes rails.
- Les accélérations du pont, et le diamètre de la charge près des piles.
- Des calculs sur carte graphique.

## Installer et lancer

Il faut trois outils :

| Outil | Rôle | Version essayée |
|---|---|---|
| [gfortran](https://gcc.gnu.org/fortran/) | Compiler le Fortran | 13.3 et 14.2 |
| [Node.js](https://nodejs.org/) | Le serveur de la page, sans aucune dépendance | 22 et 26 |
| [just](https://github.com/casey/just) | Lancer les commandes du projet | 1.21 et 1.59 |

Puis, dans le dossier du projet :

```bash
just run
```

Et dans un navigateur : `http://localhost:4300`.

| Commande | Effet |
|---|---|
| `just` | Affiche la liste des commandes |
| `just build` | Compile le programme `pont` |
| `just run` | Compile, puis lance le serveur |
| `just clean` | Supprime ce que la compilation a produit |

Le projet est développé sous Linux (Debian 13). Un script `build.ps1` existe pour Windows, il n'a pas été essayé depuis les premiers lots.

## Comment c'est fait

Le Fortran calcule, le serveur garde l'état, la page dessine.

| Fichier | Rôle |
|---|---|
| `src/const.f90` | Toutes les valeurs du modèle : halle, vitesses, zones, postes, portes, bobines |
| `src/kinds.f90` | La précision des nombres réels |
| `src/hall.f90` | La grille 3D de la halle et la carte des hauteurs |
| `src/heap.f90` | Un tas binaire, pour la recherche de trajet |
| `src/astar.f90` | La recherche du trajet le plus rapide |
| `src/stock.f90` | Les places (wagons, berceaux, creux, postes), les zones fermées et les règles de prise et de pose |
| `src/planner.f90` | Les mouvements : décharger, préparer, charger, mouvement à la main |
| `src/json.f90` | L'écriture des nombres en JSON |
| `src/main.f90` | La lecture de la ligne de commande |
| `server.js` | Le serveur : état, historique, humain en halle, appel du programme Fortran |
| `web/index.html` | La page, en un seul fichier et sans framework |
| `justfile` | Les commandes du projet |

Pour changer la halle, il suffit de modifier `src/const.f90` et de recompiler : le serveur et la page lisent la géométrie auprès du programme Fortran.

### Le programme Fortran

Il s'utilise aussi seul. Toutes ses réponses sont en JSON.

| Commande | Réponse |
|---|---|
| `pont layout` | La géométrie de la halle |
| `pont unload <état>` | Les mouvements d'un déchargement |
| `pont prepare <état>` | Les mouvements d'une préparation : cerclage, emballage, retour en stock |
| `pont load <état>` | Les mouvements d'un chargement |
| `pont move <état> <de> n <vers> m` | Un mouvement choisi, ou un refus avec sa raison |
| `pont path <état> x1 y1 x2 y2` | Un trajet à vide entre deux points |

`<état>` est un fichier texte, décrit en tête de `src/stock.f90`.

### La recherche de trajet

- La halle est découpée en cases de 50 cm. Le pont a 26 voisins possibles à chaque pas.
- Le coût d'un pas est un temps : celui de l'axe le plus lent. S'y ajoute une pénalité à chaque changement de direction.
- Un état de la recherche est une case et la direction par laquelle on y arrive.
- Une première passe part du but et mesure le temps jusqu'à chaque case, obstacles contournés. La recherche s'en sert pour estimer le temps restant sans jamais le surestimer : le trajet trouvé est le moins coûteux.

## Licence

MIT. Voir le fichier `LICENSE`.
