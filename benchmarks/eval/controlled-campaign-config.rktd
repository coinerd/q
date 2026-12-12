;; v1.03.00 W3 frozen campaign configuration. No secret is stored here.
;; Authorization and thresholds: .planning/v10300-research/W3-AUTHORIZATION.md
(hasheq 'provider-alias "glm-5.3-flash"
        'provider-name "openai-compatible"
        'model "glm-5.3-flash"
        'reasoning "default-no-override"
        'base-url "https://api.z.ai/api/coding/paas/v4"
        'max-tokens 131072
        'tool-set '("read" "edit" "write" "bash")
        'per-run (hasheq 'input-tokens 200000
                         'output-tokens 8000
                         'provider-quota 20
                         'spend-usd 3.0
                         'retries 3
                         'wall-ms 1200000)
        'campaign (hasheq 'input-tokens 600000
                          'output-tokens 48000
                          'provider-quota 120
                          'spend-usd 5.0
                          'retries 12
                          'wall-ms 5400000)
        'price-table (hash "glm-5.3-flash" (cons 10.0 40.0))
        'a3-flags (hasheq 'task-ledger-enabled? #t
                          'context-selection-authority-enabled? #t
                          'compaction-entity-preservation-enabled? #t
                          'memory-staleness-filter-enabled? #t
                          'contribution-acceptance-enabled? #t))
