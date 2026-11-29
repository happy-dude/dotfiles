version:
# Since 19.2 omp no longer publishes a JSON Schema for editors.
if builtins.compareVersions version "19.2.0" >= 0
then null
else if builtins.compareVersions version "18.2.5" >= 0
then "packages/tui/src/theme/theme-schema.json"
else "packages/coding-agent/src/modes/theme/theme-schema.json"
