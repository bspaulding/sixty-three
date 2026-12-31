// Elm tests cannot read files, so this writes the shared sample messages into an
// Elm module. `npm test` runs it every time and the output is not committed, so
// the Elm copy cannot drift from contract/messages.json.
import { readFileSync, writeFileSync } from "node:fs";

const source = new URL("../../contract/messages.json", import.meta.url);
const target = new URL("../tests/ContractSamples.elm", import.meta.url);

// The file's text is embedded as is, not parsed and re-serialized, which would
// round the large integers in the sample random generator state.
const escapes = { "\\": "\\\\", '"': '\\"', "\n": "\\n", "\r": "\\r", "\t": "\\t" };
const literal = readFileSync(source, "utf8").replace(/[\\"\n\r\t]/g, (c) => escapes[c]);

writeFileSync(
  target,
  `module ContractSamples exposing (messages)

-- Generated from contract/messages.json by scripts/generate-contract-samples.js.
-- Do not edit.


messages : String
messages =
    "${literal}"
`
);
