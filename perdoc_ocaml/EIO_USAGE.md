# Utilisation de Eio dans Perdoc

Ce document explique comment Eio est utilisé dans ce projet et les différences par rapport à la version Lwt.

## Introduction à Eio

Eio est une bibliothèque moderne pour la programmation concurrente en OCaml. Elle fournit :

- Un modèle de concurrence basé sur les fibres (lightweight threads)
- Une API synchrone qui ressemble à du code impératif traditionnel
- Une intégration avec le système de fichiers et les E/S
- Une meilleure performance que Lwt pour de nombreuses charges de travail

## Configuration de l'environnement Eio

Dans ce projet, nous utilisons `Eio_main.run` comme point d'entrée principal :

```ocaml
let main () =
  Eio_main.run @@ fun env ->
  (* env est de type Eio.Stdenv.t *)
  (* Votre code ici *)
```

L'environnement `env` contient :
- `fs` : système de fichiers
- `net` : réseau (non utilisé dans ce projet)
- `clock` : horloge pour les opérations temporelles
- `process_mgr` : gestion des processus
- `debug` : outils de débogage

## Opérations de système de fichiers

### Lecture de fichiers

**Avec Lwt** :
```ocaml
let%lwt content = Lwt_io.(with_file ~mode:Input filename read)
```

**Avec Eio** :
```ocaml
let fs = Eio.Stdenv.fs env in
let content = Eio.Path.load fs filename
```

### Écriture de fichiers

**Avec Lwt** :
```ocaml
let%lwt () = Lwt_io.with_file ~mode:Output filename (fun ch ->
  Lwt_io.write ch content
)
```

**Avec Eio** :
```ocaml
let fs = Eio.Stdenv.fs env in
Eio.Path.save fs filename content
```

### Opérations sur les répertoires

**Avec Lwt** :
```ocaml
let%lwt files = Lwt_unix.files_of_directory dirname
```

**Avec Eio** :
```ocaml
let fs = Eio.Stdenv.fs env in
let files = Eio.Path.read_dir fs dirname
```

## Gestion des erreurs

Eio utilise le type `result` standard d'OCaml pour la gestion des erreurs :

```ocaml
type ('a, 'e) result = Ok of 'a | Error of 'e
```

Exemple dans notre code :

```ocaml
let add_command_walk_tree env db filename tags =
  (* ... code ... *)
  match result with
  | Ok () -> Ok ()
  | Error e -> Error e
```

## Concurrence avec Eio

Eio utilise des fibres pour la concurrence. Les fibres sont des threads légers qui sont gérés par le runtime Eio.

Pour exécuter du code concurrent :

```ocaml
Eio.Fiber.both
  (fun () -> operation1 ())
  (fun () -> operation2 ())
```

Dans notre projet, nous n'avons pas encore pleinement exploité la concurrence Eio, mais cela pourrait être ajouté pour des opérations comme :
- Traitement parallèle de plusieurs fichiers
- Requêtes de base de données concurrentes
- Extraction de texte en parallèle

## Migration depuis Lwt

Les principales différences à noter :

1. **Pas de monade** : Plus besoin de `let%lwt` ou `Lwt.return`
2. **API synchrone** : Le code ressemble à du code impératif traditionnel
3. **Gestion des erreurs** : Utilisation de `result` au lieu de `Lwt.t`
4. **Système de fichiers** : Utilisation de `Eio.Path` au lieu de `Lwt_unix` et `Lwt_io`

## Exemple complet

Voici un exemple complet montrant la différence :

**Version Lwt** :
```ocaml
let process_file filename =
  let%lwt stat = Lwt_unix.stat filename in
  if stat.st_kind = S_REG then
    let%lwt content = Lwt_io.(with_file ~mode:Input filename read) in
    let%lwt result = process_content content in
    Lwt.return (Ok result)
  else
    Lwt.return (Error "Not a regular file")
```

**Version Eio** :
```ocaml
let process_file env filename =
  let fs = Eio.Stdenv.fs env in
  let stat = Eio.Path.stat fs filename in
  if stat.kind = `Regular then
    let content = Eio.Path.load fs filename in
    let result = process_content content in
    Ok result
  else
    Error "Not a regular file"
```

## Performance

Eio offre généralement de meilleures performances que Lwt pour plusieurs raisons :

1. **Moins de surcharge** : Pas besoin de créer des promesses et de les résoudre
2. **Allocation réduite** : Moins d'objets intermédiaires
3. **Meilleure planification** : Le runtime Eio est optimisé pour les fibres

## Ressources supplémentaires

- [Documentation officielle Eio](https://ocaml-multicore.github.io/eio/)
- [Tutoriel Eio](https://ocaml-multicore.github.io/eio/eio/Eio/Tutorial/index.html)
- [Exemples Eio](https://github.com/ocaml-multicore/eio/tree/main/examples)

## Prochaines étapes pour ce projet

Pour tirer pleinement parti de Eio, nous pourrions :

1. Ajouter du traitement parallèle pour les opérations de fichiers
2. Implémenter des requêtes de base de données concurrentes
3. Utiliser les pools de fibres pour les opérations intensives
4. Ajouter des timeouts et des annulations pour les opérations longues
