open Changelog_shared

type membership = {
  user_id : Camavel_shared.Ids.User_id.t;
  channel_id : Releases_contract.Channel_id.t;
  role : Releases_contract.channel_role;
}

val view :
  membership option -> Releases_contract.release_dto -> Camavel.Gate.decision

val update :
  membership option -> Releases_contract.release_dto -> Camavel.Gate.decision

val publish :
  membership option -> Releases_contract.release_dto -> Camavel.Gate.decision
