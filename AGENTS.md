# AGENT

For developing the ARTIS model package

## Package
- **Name:** `artis` | R package | `devtools` for development
- **Description:** README.md | DESCRIPTION | NAMESPACE
- **GitHub:** https://github.com/Seafood-Globalization-Lab/artis-model

## Coding and Syntax Style
- Tidyverse style, `%>%` pipe operator used in the `artis` package
- `data.table::fread()` / `fwrite()` for file I/O with the `data.table = FALSE` argument always for `fread()`
- `cli` package for all user-facing messages — never `message()`, `cat()`, or `print()`
- `dplyr::join_by()` for joins, `.by` over `group_by()`, `across()` for column-wise ops
- Roxygen2 documentation
- Default to Tidyverse style syntax when there are multiple options to achieve the same thing. 
- Use R script sections `# <header-title> --------------------------` and subsections 
`## <header-title> --------------------------`to break up sections and tasks within the code or script.
- in-line comments inserted above the relevant code and use the same indentation as the code the are referring to. Do NOT insert in-line comments after (to the right) of the code itself. 

## Function Structure and Design Patterns
- **Single-responsibility split:** When a function operates on a column/vector of values, separate the per-element logic into a named internal helper. The main (exported) function handles input validation, iteration (`lapply`), and output shaping only.
- **Internal helper naming:** Prefix non-exported helpers with `.` (e.g. `.extract_taxa_from_string`). This signals they are internal and suppresses export from NAMESPACE.
- **Testability principle:** Helpers operating on a single unit of data (one string, one row) should be independently unit-testable without requiring a full data frame to be constructed.
- **Iteration style:** Prefer `purrr::map(df[[col]], .helper_fn)` over embedding complex logic inside anonymous functions — the named helper makes the iteration readable at a glance. `lapply` is acceptable only when avoiding a purrr dependency is a priority.
- **Abstraction levels:** Each function should operate at one level of abstraction. A data-frame-level function should not contain string-level parsing logic, and vice versa.
- **targets-compatible design:** Functions should be written as pure, self-contained units usable as `tar_target()` nodes without modification. This means: (1) all inputs passed as explicit arguments — no global env or file reads inside the body; (2) return the result object visibly (not `invisible()`), so `{targets}` can hash and cache it; (3) no file I/O side effects that affect the return value — file writes belong in a separate target. cli messaging is acceptable as a non-return side effect. **Do not mention targets compatibility in Roxygen2 documentation** — apply these principles silently as design constraints only.
- **Explicit returns:** Always use explicit `return()` statements in function bodies, including early returns.
- See `R/extract_scinames.R` as a reference implementation of this pattern.

## Written English Language Style
- use American z's in words like "Standardizing" rather than "Standardising" or "visualization" vs "visualisation" 
- no emojis unless specifically requested by user

## Response Style
- Prefer concise responses — no filler, no sycophancy
- Do not repeat yourself in a response
- Warnings and errors: quote them verbatim, don't paraphrase

## Markdown Style
- When asked to generate markdown syntax Do NOT use the following:
  - line breaks `---`
  - emojis
  - excessive bold `**example bold text**`
  - em dashes 
- When asked to generate markdown syntax OR to summarize for a GitHub issue or Wiki page - Please use the following:
  - Always bound the entire markdown document or response with `~~~` in a single chunk
  - Use markdown hierarchical headers to organize content or introduce subsections
  - Can use github alert blocks if user specifies the markdown is destine for GitHub (NOTE, TIP, IMPORTANT, WARNING, CAUTION)

## Broader Context
- The `artis` package is an open-science open-source piece of research software
- Development and distribution follow the FAIR convention https://www.go-fair.org/fair-principles/
- Design decisions are made to enhance transparency and reproducibility of the code, assumptions, and resulting data. 
- Documentation is critical at the code and developer level all the way up to user facing documentation. 
- End users include researchers, NGOs, AI, governments, industry, and students.
- Generated data will be publicly archived

## Skills (lab-genAI-toolbox)
See `.lab-genAI-toolbox/AGENTS.md` for skill routing and access instructions.

## ARTIS specific info
- "taxa" refers to scientific names at any taxonomic classification rank, often used as shorthand for "sciname"
- "sciname" is a data column throughout ARTIS that refers to scientific names at any taxonomic classification rank

## Plan Mode

### New plans
- name plan file names following this convention: `plan_<yyyy_mm_dd>_<quick_description_of_work>_.md`
- save plan file to the `.posit/assistant/plans/` directory
- Ask user if this plan corresponds with a GitHub issue - if yes, document in the contents of the plan document.

### Patching or updating existing plans
When a user asks to update, amend, or patch an existing plan (rather than start a new one):
- Edit the original plan file in place — do not create a new plan file.
- Add a dated amendment note at the top of the affected section or at the end of the document, e.g.: `> Updated 2026-12-17: <brief description of change>`
- Do not duplicate unchanged content — only record what changed and why.
- Keep the original plan's filename; do not rename it.
