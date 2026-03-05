# Compilateur Ocaml - ROY Nicolas

## Syntaxe du Langage

### Types de Données

Le langage supporte quatre types de base :
- `int` : nombres entiers
- `bool` : booléens (true/false)
- `string` : chaînes de caractères
- `void` : type vide (pour les fonctions sans retour)

### Structure d'un Programme

Un programme est composé d'une ou plusieurs fonctions. Dont la fonction `main` (point d'entré).

### Déclaration de Variables

Les variables sont déclarées avec le mot-clé `var` :
```
var x = 10;
var nom = "Alice";
var estVrai = true;
```

### Opérateurs Arithmétiques

- Addition : `+`
- Soustraction : `-`
- Multiplication : `*`
- Division : `/`
- Modulo : `%`

### Opérateurs de Comparaison

- Égalité : `==`
- Différence : `!=`
- Inférieur : `<`
- Inférieur ou égal : `<=`
- Supérieur : `>`
- Supérieur ou égal : `>=`

### Opérateurs Logiques

- ET logique : `&&`
- OU logique : `||`
- NON logique : `!`

### Opérateurs Composés

- `+=` : addition et affectation
- `-=` : soustraction et affectation
- `*=` : multiplication et affectation
- `/=` : division et affectation
- `%=` : modulo et affectation

### Structures de Contrôle

#### Condition if-else
```
if (condition) {
    // instructions si vrai
} else {
    // instructions si faux
}
```

#### Boucle while
```
while (condition) {
    // instructions répétées
}
```

### Fonctions

#### Déclaration
```
function type_retour nom(type1 param1, type2 param2) {
    // instructions
    return valeur;
}
```


### Fonctions Prédéfinies

#### Sortie
- `print_int(int x)` : affiche un entier
- `print_bool(bool b)` : affiche un booléen
- `print_string(string s)` : affiche une chaîne
- `print_newline()` : affiche un saut de ligne

#### Entrée
- `read_int()` : lit un entier depuis l'entrée standard
- `read_bool()` : lit un booléen depuis l'entrée standard
- `read_string()` : lit une chaîne depuis l'entrée standard
