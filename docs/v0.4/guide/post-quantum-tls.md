---
title: Post-quantum TLS
description: "Post-quantum TLS for Camavel apps: put your app behind a proxy that supports X25519MLKEM768, and check a site with OpenSSL. Camavel's own TLS driver does not support it yet."
---

# Post-quantum TLS

Camavel's TLS driver does not support ML-KEM yet. To offer hybrid post-quantum key exchange, put your app behind a proxy that supports X25519MLKEM768. The proxy uses it when the visitor's browser supports it too.

This helps protect traffic recorded today from being decrypted by a future quantum computer. It covers the connection between the browser and the proxy. It does not change your certificate, sign-in or signed data.

## Check a site

To check a site, run this with OpenSSL 3.5 or later:

```bash
openssl s_client -connect example.com:443 -servername example.com \
  -groups X25519MLKEM768 </dev/null 2>&1 | grep "Negotiated TLS1.3 group"
```

A site that supports it prints `Negotiated TLS1.3 group: X25519MLKEM768`.

See [Deployment and operations](/v0.4/guide/deployment-and-operations) for the rest of the production setup.
