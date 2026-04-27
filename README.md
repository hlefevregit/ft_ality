# ft_ality

Mini moteur de **détection de combos** en **OCaml**, avec visualisation SDL d’un automate fini.

Le programme lit un fichier de grammaire (ex: `grammars/mk9.grm`), construit un automate à partir des séquences, puis détecte les moves en temps réel selon les touches pressées.

---

## ✨ Aperçu

- Parsing d’une grammaire simple (`mapping` + `règles`).
- Construction d’un automate de transitions.
- Exécution interactive au clavier.
- Affichage graphique des états/transitions via **Tsdl**.
- Sorties terminal lisibles (mappings, touches reconnues, moves détectés).

---

## 🧰 Prérequis

- OCaml
- `ocamlfind`
- Bibliothèque OCaml: `tsdl`
- SDL2 installé sur le système

### Debian / Ubuntu (exemple)

```bash
sudo apt update
sudo apt install ocaml ocaml-findlib libsdl2-dev
opam install tsdl
```

> Selon ton environnement OCaml (`opam`/système), adapte les commandes si nécessaire.

---

## 🚀 Compilation

Depuis la racine du projet:

```bash
make
```

Le binaire généré est: `./ft_ality`

---

## ▶️ Lancement

```bash
./ft_ality grammars/mk9.grm
```

Si aucun fichier n’est fourni:

```bash
Usage: ./ft_ality <grammar_file>
Exemple: ./ft_ality grammars/mk9.grm
```

---

## 🎮 Utilisation

1. Le terminal affiche les mappings chargés.
2. Une fenêtre SDL s’ouvre avec l’automate.
3. Appuie sur les touches définies dans la grammaire.
4. Les moves détectés s’affichent dans le terminal.
5. Ferme la fenêtre pour quitter.

Exemple avec `mk9.grm`:

- `j` → `[FP]`
- `l` → `[BP]`
- Séquence `j` puis `l` déclenche `Double Punch (Everyone)`.

---

## 🧩 Format de grammaire (`.grm`)

Le fichier contient deux types de lignes:

### 1) Mapping touche → symbole

```txt
j:[FP]
a:Left
s:Down
```

### 2) Règle séquence → nom de move

```txt
[FP],[BP]:Double Punch (Everyone)
Down,Down,Right,[FK]:Superman (Raiden)
```

Règles:

- La partie gauche et droite sont séparées par `:`.
- Les séquences utilisent `,` entre symboles.
- Les lignes invalides/vides sont ignorées.

---

## 🏗️ Architecture rapide

- `src/types.ml` : types partagés (`grammar`, `automaton`, etc.)
- `src/parser.ml` : lecture + parsing du `.grm`
- `src/automaton.ml` : entraînement et exécution de l’automate
- `src/display.ml` : rendu SDL (nœuds, flèches, layout)
- `src/run.ml` : boucle interactive clavier + détection
- `src/main.ml` : point d’entrée (chargement + lancement)

---

## 🧹 Makefile utile

```bash
make        # build
make clean  # supprime .cmi/.cmx/.o
make fclean # clean + binaire
make re     # rebuild complet
```

---

## 📌 Notes

- Le reset de l’automate se fait automatiquement si un symbole ne correspond à aucune transition depuis l’état courant.
- Plusieurs moves peuvent être associés à un même état final.

---

Bon entraînement 🥋