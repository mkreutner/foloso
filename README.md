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
- **Horloge et durée des traitements.** Le simulateur a son horloge, affichée en chiffres ou sur un cadran à aiguilles. Elle tourne à la vitesse choisie, avec une pause. Un cerclage ou un emballage prend du temps : la bobine ne change d'état qu'à la fin, et le pont attend au-dessus du poste s'il arrive trop tôt.
- **Suivi et informations.** Une liste suit chaque traitement, en cours ou terminé, avec son heure de fin. Un panneau décrit ce qui est sous la souris : bobine, poste, zone, wagon, porte, pont.
- **Le pont pas à pas.** Le Fortran calcule le plan d'une opération, mais le pont n'exécute qu'un mouvement à la fois. Pendant qu'il travaille, on peut encore terminer ou prolonger un traitement, déclarer une anomalie, ou arrêter l'opération. Si la halle a changé, le plan est refait à partir de la halle telle qu'elle est. Le pont ne part chercher une bobine en traitement que pour arriver à la fin du traitement.
- **Prise manuelle du pont.** Un pavé de boutons, le clavier ou une manette de jeu USB de type Super Nintendo, pour conduire le pont soi-même : avancer et reculer le pont, déplacer le chariot à gauche et à droite, monter, descendre, prendre, lâcher. Les sens sont ceux du pontier, pas ceux de l'écran. Le pont s'arrête de lui-même devant un obstacle et à l'entrée d'une zone fermée. Chaque prise et chaque pose est jugée par le Fortran, avec les règles de l'automatique.
- **Une vraie date et une vraie heure.** L'horloge de la simulation affiche une date et une heure réelles, qu'on règle quand on veut. L'historique et le suivi sont datés de même.
- **Panne électrique du pont.** Déclenchée par le bouton "Incident", ou au hasard selon un réglage. Le pont se fige, charge suspendue, pendant que l'horloge et les traitements continuent. La durée prévue s'affiche dans le suivi ; on peut la raccourcir ou la prolonger. À la remise en marche, le pont reprend son mouvement.
- **Chute de la charge.** Déclenchée par le bouton "Incident" quand le pont porte une bobine, ou au hasard selon un réglage. La bobine reste au sol, là où elle tombe : c'est un rebut et un obstacle pour le pont. Le bouton "Débarrasser la bobine tombée" la porte en zone des rebuts, et rien d'autre ; on peut aussi la ramasser en prise manuelle. Tant qu'une bobine est au sol, "Préparer" est refusé. Une bobine heurtée passe en anomalie "choc" : un humain décide de son sort.
- **Collision en prise manuelle.** Une case "Sécurité anti-collision", cochée par défaut, arrête le pont devant un obstacle. Décochée, il le heurte : les bobines touchées passent en anomalie "choc". Collision légère (à vide, allure lente) : le pont rentre seul au garage, pour quelques heures de contrôle. Collision grave (avec une bobine, ou plus vite) : la bobine tombe, le pont est remorqué, pour des jours de réparation. Le suivi permet de le remettre en service plus tôt, et les durées se règlent dans les paramètres.
- **Pilotage d'un traitement et anomalies.** Depuis le suivi, un traitement en cours peut être terminé, prolongé, ou mis en anomalie : cerclage détendu, télescopage, spires lâches, bords abîmés, emballage endommagé. La bobine est alors bloquée jusqu'à ce qu'un humain entre dans la zone et décide : conforme, à retraiter, à reconditionner, déclassée ou rebut. Une décision n'est pas définitive : un humain présent dans une zone peut juger n'importe laquelle de ses bobines, et revoir un sort déjà fixé.
- **Zone des rebuts.** Neuf postes, pour des bobines de toute taille. Seule une bobine au rebut y est admise, et "Préparer" commence par les y porter.
- **Garage du pont.** Un bouton range le pont à sa place de repos, crochet en haut, là où il ne survole aucune zone.
- **Train à berces.** Un wagon porte plusieurs berces, une bobine par berce. Dans la halle par défaut : cinq wagons de sept berces, soit 35 bobines par train.
- **Arrivées et départs du train.** Un train arrive plein, d'un fournisseur ou de plusieurs, ou bien vide. Il repart quand on le décide : vide, plein ou à moitié. On peut le vider puis le recharger, et cocher les destinataires qu'il accepte.
- **Partenaires.** Fournisseurs, clients, autres sites et aciérie sont dans un fichier `namelist`, `partenaires.nml`. Un train vient d'un fournisseur ; chaque bobine part chez un destinataire. Un client se livre par train, par camion, ou les deux ; un autre site par camion seulement.
- **Camions.** Un camion arrive sur une des trois places pour un destinataire. Le pont y charge les bobines emballées de ce destinataire, puis le camion part. Le camion de l'aciérie emporte les rebuts. Le train ne prend que les bobines d'un client livré par train.
- **Toute la halle dans un fichier.** Dimensions, pont, train, bobines, zones, postes et portes sont décrits dans un fichier `namelist`, `halle.nml`. Aucune de ces valeurs n'est dans le code : on change de halle sans recompiler, avec le bouton "Recharger la halle". Le Fortran contrôle le fichier et dit ce qui cloche.
- **Réglages sans recompiler.** La durée dépend du traitement, de la taille de la bobine et du poste. Ces valeurs sont dans un fichier `namelist`, que le Fortran relit à chaque opération. Une page de paramétrage les modifie.
- **Vérification par un humain.** Un bonhomme entre par la porte piétonne, marche jusqu'à la zone choisie et vérifie ses bobines. Tant qu'il y est, la zone est fermée : le pont la contourne, et rien ne s'y prend ni ne s'y pose.
- **Mouvements à la main.** Un clic sur une bobine, un clic sur sa destination. Le programme refuse ce que les règles interdisent, et dit pourquoi.
- **Vues.** Le plan vu de dessus, une vue de travée (une rangée vue de côté), la hauteur du crochet pendant le mouvement.
- **Historique.** Chaque mouvement est noté. L'état de la halle est gardé sur disque d'un lancement à l'autre.

![Une préparation en cours : le pont porte une bobine vers l'emballage](docs/capture-preparation.png)

![Un déchargement : le pont range une grosse bobine, des bobines emballées attendent en stock](docs/capture-dechargement.png)

![Un humain travaille dans la zone M2, fermée et hachurée en rouge : le pont la contourne pour décharger](docs/capture-contournement.png)

## Ce qui vient

- Un éditeur de halle, puis des règles et du déroulement des opérations.
- Le pont qui fait autre chose pendant qu'un traitement se termine.
- L'arrivée des trains à des heures données.
- Plusieurs humains, dans plusieurs zones à la fois.
- Plusieurs ponts dans une même halle.
- Les incidents des camions.
- La sortie des rebuts par bande transporteuse ou convoyeur.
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
| `src/const.f90` | Les types (zone, poste, porte), les états d'une bobine et les tailles maximales des tableaux |
| `src/site.f90` | La halle, lue et contrôlée depuis un fichier `namelist` |
| `src/kinds.f90` | La précision des nombres réels |
| `src/partners.f90` | Les partenaires, lus et contrôlés depuis un fichier `namelist` |
| `src/hall.f90` | La grille 3D de la halle et la carte des hauteurs |
| `src/heap.f90` | Un tas binaire, pour la recherche de trajet |
| `src/astar.f90` | La recherche du trajet le plus rapide |
| `src/stock.f90` | Les places (berces de wagon et de camion, berceaux, creux, postes), les zones fermées, les destinations et les règles de prise et de pose |
| `src/planner.f90` | Les mouvements : décharger, préparer, charger le train ou un camion, mouvement à la main |
| `src/json.f90` | L'écriture des nombres en JSON |
| `src/config.f90` | Les réglages lus dans un fichier `namelist` : durée des traitements |
| `src/main.f90` | La lecture de la ligne de commande |
| `server.js` | Le serveur : état, historique, humain en halle, appel du programme Fortran |
| `web/index.html` | La page, en un seul fichier et sans framework |
| `web/parametres.html` | La page de paramétrage : les traitements, et le rechargement de la halle |
| `config/halle.nml` | La halle par défaut. Le simulateur travaille sur une copie, `data/halle.nml` |
| `config/partenaires.nml` | Les partenaires par défaut. Le simulateur travaille sur une copie, `data/partenaires.nml` |
| `config/traitements.nml` | Les traitements par défaut. Le simulateur travaille sur une copie, `data/traitements.nml` |
| `justfile` | Les commandes du projet |

Pour changer la halle, il suffit de modifier `data/halle.nml` dans un éditeur de texte, puis de cliquer "Recharger la halle" dans la page de paramétrage : rien à recompiler. Tant qu'on n'a pas rechargé, la halle en service ne change pas. Si le fichier est refusé, elle reste en place et la raison s'affiche. Si le nombre de places change, la halle repart vide. Le serveur et la page lisent la géométrie auprès du programme Fortran. Pour changer la durée des traitements, il n'y a rien à recompiler : la page de paramétrage suffit.

### Le programme Fortran

Il s'utilise aussi seul. Toutes ses réponses sont en JSON.

| Commande | Réponse |
|---|---|
| `pont layout` | La géométrie de la halle |
| `pont config` | Les réglages lus dans le fichier de configuration |
| `pont partners` | La liste des partenaires |
| `pont truck <état> n` | Les mouvements du chargement du camion de la place n |
| `pont check <état> <place> n [<place> m]` | Juge une prise, ou une prise suivie d'une pose, sans calculer de trajet |
| `pont unload <état>` | Les mouvements d'un déchargement |
| `pont prepare <état>` | Les mouvements d'une préparation : cerclage, emballage, retour en stock |
| `pont load <état>` | Les mouvements d'un chargement |
| `pont move <état> <de> n <vers> m [durée]` | Un mouvement choisi, ou un refus avec sa raison. La durée, facultative, impose celle du traitement |
| `pont path <état> x1 y1 x2 y2` | Un trajet à vide entre deux points |
| `pont park <état>` | Le trajet du pont jusqu'à son garage |

`<état>` est un fichier texte, décrit en tête de `src/stock.f90`. Le fichier de la halle est décrit par ses commentaires, dans `config/halle.nml` ; son nom vient de la variable d'environnement `FOLOSO_HALL`, à défaut `data/halle.nml`. Le fichier des partenaires est décrit en tête de `src/partners.f90` ; son nom vient de `FOLOSO_PARTNERS`, à défaut `data/partenaires.nml`. Le fichier des traitements est décrit en tête de `src/config.f90` ; son nom vient de `FOLOSO_CONFIG`, à défaut `data/traitements.nml`.

### La recherche de trajet

- La halle est découpée en cases de 50 cm. Le pont a 26 voisins possibles à chaque pas.
- Le coût d'un pas est un temps : celui de l'axe le plus lent. S'y ajoute une pénalité à chaque changement de direction.
- Un état de la recherche est une case et la direction par laquelle on y arrive.
- Une première passe part du but et mesure le temps jusqu'à chaque case, obstacles contournés. La recherche s'en sert pour estimer le temps restant sans jamais le surestimer : le trajet trouvé est le moins coûteux.

## Licence

MIT. Voir le fichier `LICENSE`.
