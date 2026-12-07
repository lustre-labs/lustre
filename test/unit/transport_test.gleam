// IMPORTS ---------------------------------------------------------------------

import gleam/dict
import gleam/dynamic/decode
import gleam/json
import gleam/string
import lustre/element/html
import lustre/internals/mutable_map
import lustre/runtime/transport
import lustre_test
import simplifile

// VERSION TESTS ---------------------------------------------------------------

pub fn version_matches_gleam_toml_test() {
  use <- lustre_test.test_filter("version_matches_gleam_toml_test")

  // The client runtime compares the version it was built from with the version
  // a server component is running, so the constant must be bumped whenever the
  // version in `gleam.toml` is!
  let assert Ok(config) = simplifile.read("gleam.toml")
  let assert Ok(#(_, rest)) = string.split_once(config, "\nversion = \"")
  let assert Ok(#(version, _)) = string.split_once(rest, "\"")

  assert transport.version == version
}

pub fn mount_includes_version_test() {
  use <- lustre_test.test_filter("mount_includes_version_test")

  let mount =
    transport.mount(
      open_shadow_root: True,
      will_adopt_styles: True,
      observed_attributes: [],
      observed_properties: [],
      requested_contexts: [],
      provided_contexts: dict.new(),
      vdom: html.div([], []),
      memos: mutable_map.new(),
    )

  let version =
    transport.client_message_to_json(mount)
    |> json.to_string
    |> json.parse(decode.at(["version"], decode.string))

  assert version == Ok(transport.version)
}
