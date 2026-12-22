from flamapy.core.manifest import OperationCapability, PluginManifest
from flamapy.core.models.language_level import ALL_MINOR_LEVELS, LanguageLevel, MajorLevel

# The metamodel itself understands the full UVL language; its own (tree-level)
# operations run on any model.
# Costs are estimated milliseconds from the 2026-12-20 calibration: 1,597 models (the SoSyM
# benchmark corpus plus betty synthetic models, 3-18,616 features) on Linux, 300 s cap per step.
# Each value is the 90th percentile of its size bin, counting a failure as the cap, and never
# decreases with the size; the failure curves give the share of the bin that did not finish.
MANIFEST = PluginManifest(
    name='fm',
    calibration='2026-12-20',
    extension='fm',
    supported_level=LanguageLevel(MajorLevel.TYPE, set(ALL_MINOR_LEVELS)),
    operations={
        # FMCoreFeatures reads the tree only (mandatory chains from the root) and ignores
        # the cross-tree constraints: an estimate, never chosen by the planner unless the
        # caller allows approximate results.
        'core_features': OperationCapability(
            exact=False,
            cost_curve=((100, 1), (200, 2), (500, 14), (2000, 60), (5000, 190), (10000, 880),
                        (18616, 2300))),
        # FMAtomicSets groups mandatory features with their parents and ignores the
        # cross-tree constraints, which can merge sets: an estimate as well.
        'atomic_sets': OperationCapability(
            exact=False,
            cost_curve=((1000, 1), (2000, 2), (5000, 5), (10000, 10), (18616, 150))),
        # The estimated number of configurations is, by definition, an estimate (2 ms at
        # 10,000 features, measured on 2026-11-08; not in the 2026-12-20 run).
        'estimated_number_of_configurations': OperationCapability(exact=False, cost=2),
    },
)
