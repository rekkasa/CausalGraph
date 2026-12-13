# Bundled schema provenance

## CausalJSON 0.2

- File: `causaljson-0.2.schema.json`
- Source: <https://opencausal.org/causaljson/0.2/causaljson.schema.json>
- Canonical `$id`: <https://opencausal.org/causaljson/0.2/causaljson.schema.json>
- Retrieved: 2026-12-13
- SHA-256: `12367e7ccc3c5f2dcd52058b98adf936faac8cc5fbcf1dbaffc4487b95d475ab`
- Schema dialect: JSON Schema draft 2020-12

The file is bundled verbatim so exported bundles can be validated against the
same pinned schema on every machine. It is not modified.

The Open Causal data-standard page and terms of use consulted on the retrieval
date did not state an explicit licence for the schema file itself. Copyright
remains with the Open Causal project; the file is included here as the
normative validation artefact for the format. If Open Causal publishes a
licence for the schema, record it here and review the redistribution terms.

`jsonvalidate` (drafts 04, 06 and 07) and `rjsoncons`/jsoncons (draft 07) cannot
validate draft 2020-12. OmopCausalGraph therefore uses its own validator for the
keyword subset present in this pinned schema. The validator fails closed when it
meets a schema keyword it does not implement, so a future schema revision cannot
be validated silently. Development checks also compared accepted and rejected
documents with Python `jsonschema` 4.x, which supports draft 2020-12.

## Companion documents

`phenotypes-v1.schema.json` and `package-state-v1.schema.json` are authored by
this package under its Apache-2.0 licence. Both use draft 2020-12 and the same
keyword subset supported by the internal validator. Their `$id` URLs are
documentary identifiers; the files are bundled under `inst/schema/`.
