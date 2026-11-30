# Macro en Scala 3

## Exécution avec `scala-cli`

```bash
scala-cli run .
```

## Inspection de l'arbre après expansion de la macro (`postInlining`)

Pour observer l'arbre syntaxique réécrit par le compilateur après l'expansion de `optimiser`:

```bash
scala-cli clean . && scala-cli compile . --scalac-option -Xprint:postInlining
```
