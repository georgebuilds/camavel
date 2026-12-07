let loaded = ref false

let ensure_preloaded () =
  if not !loaded then (
    loaded := true;
    List.iter
      (fun candidate ->
        try
          ignore
            (Dl.dlopen ~filename:candidate
               ~flags:[ Dl.RTLD_GLOBAL; Dl.RTLD_NOW ])
        with _ -> ())
      [
        "libargon2.so.1";
        "libargon2.so";
        "/usr/local/lib/libargon2.so.1";
        "/usr/local/lib/libargon2.so";
        "/opt/homebrew/opt/argon2/lib/libargon2.1.dylib";
        "/opt/homebrew/lib/libargon2.1.dylib";
        "libargon2.1.dylib";
        "libargon2.dylib";
      ])

let () = ensure_preloaded ()
