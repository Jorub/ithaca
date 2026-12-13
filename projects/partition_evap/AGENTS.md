# ET agreement project instructions

Read `README.md` and `CONTRIBUTING.md` before editing this project.

- Use `analysis_settings.R` for ensemble membership and coverage. Do not repeat
  product counts or pair-count thresholds inside analysis or figure scripts.
- Preserve existing data, masks, private server configuration and baseline outputs.
- The full runner recomputes every stage; do not introduce reuse of prior tests or
  skip-completed behavior without an explicit request.
- Keep execution scripts readable and their calculations visible. Use the
  repository's data.table style and avoid unnecessary abstraction.
- Production calculations require server data. Run offline synthetic checks only
  unless the owner explicitly authorizes a production run in the current environment.
- Discuss scientific-definition changes and consequential workflow choices first.
  Routine edits within agreed scope do not require repeated confirmation.
- Report what changed, which checks ran and what remains unverified. Do not claim
  a successful synthetic check proves production results or numerical KS accuracy.
- Do not commit or push without an explicit instruction.
