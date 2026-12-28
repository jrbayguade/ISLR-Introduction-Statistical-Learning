# Aprenentatge estadístic

Exercicis i pràctiques d'aprenentatge estadístic (UNIR), amb Python i Jupyter a VS Code.

## Entorn

El projecte fa servir **un sol intèrpret**: `./env/bin/python` (Python 3.11).

La carpeta `env/` no es puja a git. Es reconstrueix a partir d'`environment.yml`.

### Primera vegada en un ordinador nou

```bash
conda env create -p ./env -f environment.yml
```

### A VS Code

1. `Ctrl+Shift+P` → **Python: Select Interpreter** → `./env/bin/python`.
2. En un notebook, a dalt a la dreta: **Select Kernel** → `env`.

VS Code recorda la tria, o sigui que normalment només cal fer-ho una vegada.

### Cal fer `conda activate`?

- **A VS Code, no.** Els notebooks, l'execució i el depurador fan servir directament l'intèrpret triat.
- **En un terminal, sí**, si hi vols fer servir `python`, `pip` o `jupyter`. Des de l'arrel del projecte:

```bash
conda activate ./env
```

Els terminals nous de VS Code solen activar-lo sols. Per comprovar-ho, `which python` ha d'acabar en `aprendizaje_estadistico/env/bin/python`.

### Afegir un paquet

1. Afegeix-lo a `environment.yml`.
2. Actualitza l'entorn:

```bash
conda env update -p ./env -f environment.yml
```

No cal crear cap altre entorn ni cap `.venv`.

## Estructura

| Carpeta | Contingut |
|---|---|
| `ISLR_book/` | Exercicis del llibre *An Introduction to Statistical Learning* |
| `actividad_1/`, `actividad_2/` | Activitats avaluables |
| `t1/` … `t10/` | Material per temes (notebooks i scripts R) |
| `kaggle/` | Competicions de Kaggle (cadascuna amb el seu repositori git) |
| `data_sources/` | Dades compartides |
| `output/` | Figures generades (no es pugen a git) |

Els mòduls `adspy_shared_utilities*.py` són a `t4/`; els notebooks d'altres temes els importen des d'allà.

## Problemes coneguts

- `t5/Trees_UNIR.ipynb`: l'última cel·la fa servir una variable `model` que no està definida.
- `t8/Multi_Layer_Perceptron_UNIR.ipynb`: falta el fitxer de dades `CommViolPredUnnormalizedData.txt`.
