let test_aws_sigv4_get_object_vector () =
  let credentials : Camavel_driver_s3.S3_driver.credentials =
    {
      access_key_id = "AKIAIOSFODNN7EXAMPLE";
      secret_access_key = "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY";
      region = "us-east-1";
    }
  in
  let empty_sha256 = Camavel_driver_s3.S3_driver.sha256_hex "" in
  Alcotest.(check string)
    "empty payload sha256"
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    empty_sha256;
  let auth =
    Camavel_driver_s3.S3_driver.sign_sigv4_authorization ~credentials
      ~amz_date:"20130524T000000Z" ~date_stamp:"20130524" ~http_method:"GET"
      ~canonical_uri:"/test.txt" ~payload_sha256_hex:empty_sha256
      ~host:"examplebucket.s3.amazonaws.com"
  in
  let expected =
    "AWS4-HMAC-SHA256 \
     Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request, \
     SignedHeaders=host;x-amz-content-sha256;x-amz-date, \
     Signature=df548e2ce037944d03f3e68682813b093763996d597cf890ca3d9037fd231eb4"
  in
  Alcotest.(check string) "exact sigv4 authorization header" expected auth

let () =
  Alcotest.run "camavel_driver_s3"
    [
      ( "sigv4",
        [
          Alcotest.test_case "canonical SigV4 signing vector" `Quick
            test_aws_sigv4_get_object_vector;
        ] );
    ]
