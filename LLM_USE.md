# LLM Use Disclosure

This file discloses the use of LLM tools in the development of SWB2, following USGS guidance on disclosing LLM use in scientific information products (see [Disclosing Artificial Intelligence Use in USGS Scientific Information Products](https://www.usgs.gov/office-of-science-quality-and-integrity/example-ai-disclosure-statements-usgs-scientific)).

## Statement

LLM-based coding tools were employed in places to generate and revise code, tests, build configuration, and documentation for SWB2. Use is recorded in commit trailers beginning 2027-01-01 (see "Commit trailers" below); earlier work is not covered. The tool used was Kiro CLI, which, with automatic model selection, chooses among large language models from Anthropic (Claude) and OpenAI (GPT). The models listed in Kiro's model selector on 2026-12-31 were: Claude Opus 5.5, Claude Sonnet 5.5, Claude Haiku 5.5, Claude Opus 5, Claude Sonnet 5, Claude Opus 4.8, Claude Opus 4.6, Claude Sonnet 4.6, Claude Opus 4.5, Claude Sonnet 4.5, Claude Haiku 4.5, and GPT 5.6 Sol, GPT 5.6 Terra, and GPT 5.6 Luna. The model that handled any given request is selected by the service and is not recorded, so individual outputs cannot be attributed to a particular model. All code was reviewed, tested, and validated by the authors to ensure correctness and reproducibility.

Any use of trade, firm, or product names is for descriptive purposes only and does not imply endorsement by the U.S. Government.

## Commit trailers

Commits made with LLM assistance carry a trailer at the end of the commit message:

```
fix: handle int64 time variables in netCDF reader

LLM-Assisted: Kiro CLI 3.14.0
```

- The trailer names the tool and its version at the time of the commit. The commit date records the date of use, and the commit message records the purpose.
- LLM tools are never listed as an author or co-author. Do not use a `Co-Authored-By` trailer for LLM tools.
- The trailer must be the last paragraph of the message, separated from the body by a blank line, so that git recognizes it as a trailer.
- Trailers are used from 2027-01-01. Earlier commits may or may not carry one.

To list LLM-assisted commits:

```bash
git log --format='%h %ad %s' --date=short --grep='^LLM-Assisted:'
```

## Contributions from others

Contributors who submit code written or modified with LLM tools must disclose the tool name, version, the date of use, and the purpose of its use, and must have reviewed, tested, and validated the code themselves. LLM tools cannot be listed as authors. See `CONTRIBUTING.md` for the current status of pull requests.
