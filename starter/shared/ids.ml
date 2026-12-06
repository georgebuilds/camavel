module type BRANDED_ID = Camavel_shared.Id.BRANDED_ID

module User_id = Camavel_shared.Id.User_id
module Post_id = Camavel_shared.Id.Post_id

module Attachment_id = Camavel_shared.Id.Make (struct
  let brand = "AttachmentId"
end)

module Team_slug = Camavel_shared.Id.Team_slug
module Job_id = Camavel_shared.Id.Job_id
module Int32_count = Camavel_shared.Id.Int32_count
