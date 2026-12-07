open Changelog_shared

type membership = {
  user_id : Camavel_shared.Ids.User_id.t;
  channel_id : Releases_contract.Channel_id.t;
  role : Releases_contract.channel_role;
}

let same_channel (m : membership) (r : Releases_contract.release_dto) =
  Releases_contract.Channel_id.equal m.channel_id r.channel_id

let view membership_opt (r : Releases_contract.release_dto) =
  match membership_opt with
  | None ->
      Camavel.Gate.deny "Channel membership is required to view release notes."
  | Some m ->
      Camavel.Gate.allow_if (same_channel m r)
        ~reason:"Cross-channel release access is forbidden."

let update membership_opt (r : Releases_contract.release_dto) =
  match membership_opt with
  | None ->
      Camavel.Gate.deny
        "Channel membership is required to update release notes."
  | Some m ->
      Camavel.Gate.allow_if (same_channel m r)
        ~reason:"Cross-channel release updates are forbidden."

let publish membership_opt (r : Releases_contract.release_dto) =
  match membership_opt with
  | None ->
      Camavel.Gate.deny
        "Channel membership is required to publish release notes."
  | Some m ->
      Camavel.Gate.allow_if
        (same_channel m r && m.role = Releases_contract.Maintainer)
        ~reason:"Only channel maintainers may publish releases."
