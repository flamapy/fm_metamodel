from typing import cast

from flamapy.core.models import VariabilityModel
from flamapy.core.transformations import ModelToModel

from flamapy.metamodels.fm_metamodel.models import FeatureModel, Feature
from .refactoring_exception import RefactoringException
from .tree_edition import delete, edit_feature


class DeletionFeature(ModelToModel):
    """Given a feature diagram T and a feature F, this algorithm computes T(-F)
    whose products are precisely those products of T with do not contain F.

    The algorithm is an adaptation from:
        [Broek2008 @ SPLC: Elimination of constraints from feature trees].
    """

    @staticmethod
    def get_source_extension() -> str:
        return 'fm'

    @staticmethod
    def get_destination_extension() -> str:
        return 'fm'

    def __init__(self, source_model: VariabilityModel) -> None:
        self.feature_model = cast(FeatureModel, source_model)
        self.feature: Feature | None = None

    def set_feature(self, feature: Feature) -> None:
        self.feature = feature

    def transform(self) -> FeatureModel | None:
        """The model with only the products without the feature, or None if there are none.

        The features that can no longer be selected leave the tree and the constraints."""
        if self.feature is None:
            raise RefactoringException("Feature to delete must be set before transformation.")
        name = self.feature.name
        if self.feature_model.get_feature_by_name(name) is None:
            return self.feature_model
        return self.feature_model if edit_feature(self.feature_model, name, delete) else None
