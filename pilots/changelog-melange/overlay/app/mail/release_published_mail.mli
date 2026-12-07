type payload = {
  release_id : Changelog_shared.Releases_contract.Release_id.t;
  channel_slug : string;
  semver_tag : string;
  title : string;
  recipient_email : string;
  release_url : string;
}

val mailable : payload Camavel.Mail.Mailable.t
