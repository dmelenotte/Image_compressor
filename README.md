# 🖼️ Image Compressor – Projet Haskell avec Stack

## 📖 Description
Ce projet est un **compresseur d’images** écrit en **Haskell**.  
Il permet de réduire la taille des images tout en préservant une qualité visuelle acceptable, en utilisant différentes techniques de traitement (quantification, clustering, etc.).

Le projet est construit avec **Stack**, l’outil officiel de build Haskell, pour assurer une gestion propre des dépendances et un environnement reproductible.

---


## 🚀 Installation et exécution

### 🧰 Prérequis
- [Haskell Stack](https://docs.haskellstack.org/en/stable/install_and_upgrade/)
- GHC (installé automatiquement par Stack)

### 🔧 Installation
Clone le dépôt et installe les dépendances :
```bash
git clone https://github.com/dmelenotte/Image_compressor.git
cd Image_compressor
stack setup
stack build
```

---

## 🚀 Exécution

### ▶️ Lancer le programme

Pour exécuter le programme principal après la compilation :

# Compilation complète
```bash
make
```
*
# Lancer le programme après build
```bash
./imageCompressor ./images/input.png ./images/output.png
```

# Nettoyer le binaire
```bash
make clean
```

# Supprimer complètement tous les fichiers de build
```bash
make fclean
```

# Reconstruire à partir de zéro
```bash
make re
```
