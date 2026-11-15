{ inputs, ... }:
{
  # OmO extension: live workflow DAGs in a Herdr side pane (github:jc01rho/omo-herdr-dag).
  #
  # The upstream installer copies the extension under ~/.omo/agent/herdr-dag/
  # behind a generation directory (generation-XXXXXX + current.json) so Senpi
  # reloads fresh transitive modules on self-update. Under Nix the flake input's
  # store path already changes on every update, so the entry wrapper points
  # straight at the pinned source and we skip that stateful layout entirely.
  #
  # The entry file must stay named `omo-herdr-dag.js` (not `herdr-dag.js`):
  # Senpi treats any loaded `herdr-*.js` as a user Herdr reporter and then skips
  # its built-in agent presence.
  #
  # Language defaults to English (the source ships no locale.json); override with
  # OMO_HERDR_DAG_LANG=ko|zh-cn if desired.
  home.file.".omo/agent/extensions/omo-herdr-dag.js".text = ''
    // managed by omo-herdr-dag
    export { default } from '${inputs.omo-herdr-dag}/extension.mjs';
  '';
}
