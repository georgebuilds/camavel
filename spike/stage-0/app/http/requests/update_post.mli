val decode_and_validate :
  Yojson.Safe.t ->
  (Domain.Posts.validated_patch, Domain.Validation.Field_errors.t) result
