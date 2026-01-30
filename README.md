# Newtonoid - OCaml Arkanoid Clone

**Newtonoid** est une reproduction du célèbre jeu d'arcade *Arkanoid*, développée en OCaml dans le cadre du module de Programmation Fonctionnelle.

Ce projet se distingue par son approche purement fonctionnelle pour la gestion de l'état du jeu et l'utilisation de structures de données avancées pour l'optimisation physique.

## Fonctionnalités Clés

* **Architecture Réactive (Flux) :** L'état du jeu n'est pas global mais représenté par un flux infini d'états calculés itérativement ($S_{t+1} = update(S_t, input)$).
* **Moteur Physique :** Simulation de la gravité, de la conservation du mouvement et gestion des impulsions lors des contacts raquette/balle.
* **Optimisation Spatiale :** Utilisation d'un **Quadtree** pour la détection de collision (algorithme Circle-AABB), réduisant la complexité de $O(N)$ à une recherche logarithmique locale.
* **Gameplay Complet :**
    * 3 types de briques (Normal, Hard, Bonus) avec scores et couleurs variés.
    * Gestion des vies et écran de Game Over.
    * Condition de victoire lorsque toutes les briques sont détruites.

## Structure du Projet

Le code est organisé de manière modulaire:

* `lib/` : Contient la logique métier (bibliothèque `libnewtonoid`).
    * `iterator.ml` : Moteur de flux générique.
    * `quadtree.ml` : Structure de données spatiale récursive.
    * `game.ml` : Logique principale, physique et états du jeu.
    * `geometry.ml` : Calculs vectoriels.
* `bin/` : Contient l'exécutable et l'interface graphique.
    * `newtonoid.ml` : Point d'entrée, gestion de la boucle de rendu et des entrées souris.

## Installation et Lancement

### Prérequis
* **OCaml** (version 4.11.0 recommandée)
* **Dune**
* **Graphics**

### Exécution

    dune exec bin/newtonoid.exe

## Contrôles

* **Souris (Axe X) :** Déplacer la raquette gauche/droite.
* **Objectif :** Détruire toutes les briques sans laisser la balle tomber. Vous disposez de 3 vies.
