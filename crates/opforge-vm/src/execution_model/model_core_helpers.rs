use super::*;

impl HierarchyExecutionModel {
    pub(super) fn interned_id(&self, value_lower: &str) -> Option<u32> {
        self.core.interned_ids.get(value_lower).copied()
    }

    pub(super) fn scoped_owner_lookup_order(
        &self,
        resolved: &ResolvedHierarchy,
    ) -> crate::runtime_model_core::ScopedOwnerOrder {
        RuntimeModelCore::scoped_owner_ids(resolved, |name| self.interned_id(name))
    }

    pub(super) fn encode_candidates(
        &self,
        resolved: &ResolvedHierarchy,
        mnemonic: &str,
        candidates: &[VmEncodeCandidate],
    ) -> Result<Option<Vec<u8>>, RuntimeBridgeError> {
        self.core.encode_candidates(resolved, mnemonic, candidates)
    }

    pub(super) fn enforce_candidate_budget(
        &self,
        candidates: &[VmEncodeCandidate],
    ) -> Result<(), RuntimeBridgeError> {
        self.core.enforce_candidate_budget(candidates)
    }

    pub(super) fn budget_error(name: &str, limit: usize, observed: usize) -> RuntimeBridgeError {
        RuntimeModelCore::budget_error(name, limit, observed)
    }
}
