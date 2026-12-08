module type BRANDED_ID = Camavel_shared.Id.BRANDED_ID

module User_id = Camavel_shared.Id.User_id
module Job_id : BRANDED_ID
module Int32_count = Camavel_shared.Id.Int32_count
