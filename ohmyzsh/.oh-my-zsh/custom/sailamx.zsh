# Open a bash shell in the Horizon pod on staging or production.
# The cluster details are private: set them in local.zsh next to this file
# (untracked, see local.zsh.example):
#   K8S_STAGING_NAMESPACE, K8S_PRODUCTION_NAMESPACE, K8S_HORIZON_SELECTOR

gosailstagehorizon() {
 : "${K8S_STAGING_NAMESPACE:?not set, see local.zsh.example}" "${K8S_HORIZON_SELECTOR:?not set, see local.zsh.example}"
 kubectl -n "$K8S_STAGING_NAMESPACE" exec -it "$(kubectl -n "$K8S_STAGING_NAMESPACE" get pod --selector="$K8S_HORIZON_SELECTOR" -o jsonpath='{.items..metadata.name}' | cut -d ' ' -f 1)" -- bash
}

gosailprodhorizon() {
 : "${K8S_PRODUCTION_NAMESPACE:?not set, see local.zsh.example}" "${K8S_HORIZON_SELECTOR:?not set, see local.zsh.example}"
 kubectl -n "$K8S_PRODUCTION_NAMESPACE" exec -it "$(kubectl -n "$K8S_PRODUCTION_NAMESPACE" get pod --selector="$K8S_HORIZON_SELECTOR" -o jsonpath='{.items..metadata.name}' | cut -d ' ' -f 1)" -- bash
}
