# Àlies de compatibilitat: el notebook K_means_and_hierarchical_UNIR.ipynb
# importa `from adspy_shared_utilities8 import plot_labelled_scatter`,
# però totes les funcions viuen al fitxer original adspy_shared_utilities.py.
from adspy_shared_utilities import (  # noqa: F401
    load_crime_dataset,
    plot_decision_tree,
    plot_feature_importances,
    plot_labelled_scatter,
    plot_class_regions_for_classifier,
    plot_class_regions_for_classifier_subplot,
    plot_fruit_knn,
    plot_two_class_knn,
)
