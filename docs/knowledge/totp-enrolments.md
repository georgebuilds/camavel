---
type: "architecture"
title: "TOTP enrolments"
description: "How an authenticator app's algorithm is recorded, why SHA-1 stays the default, and how a SHA-256 offer is confirmed."
tags: ["camavel", "authentication", "totp", "security"]
---

# TOTP enrolments

`Camavel.Auth.Totp.Enrolment` holds a secret with its algorithm, digits, and period. The stored form is `v1:<algorithm>:<digits>:<period>:<Base32 secret>`, in the encrypted column that held the secret alone before. The starters do not store TOTP secrets.

- `Totp.legacy_config` (SHA-1, 6 digits, 30 seconds, window 1) is the meaning of a stored secret without a configuration. It is written out separately from `Totp.default_config`. Neither may change: applications omit `?config` when they verify a stored secret, so another default would stop those users from signing in.
- `of_storage` reads a Base32 secret alone as `legacy_config`, so existing rows do not need a migration. Base32 does not contain `:`, so the two forms cannot be confused.
- `of_storage` accepts only the exact text that `to_storage` writes for `v1`. Errors are fixed values without any part of the stored text, because it contains the secret.
- The window is not stored. It is a choice of the server at verification, not a property of the user's app.

## Algorithm

SHA-1 stays the default. Some authenticator apps ignore the `algorithm` parameter of the QR code, and their codes would always fail against another algorithm. HMAC-SHA-1 does not depend on collision resistance.

`Enrolment.confirm` supports an application that offers SHA-256 or SHA-512. It checks the first code with the offered algorithm and with SHA-1, and records the one that matches. A code that matches both is refused, because recording the wrong algorithm would lock the user out. Sign-in uses `Enrolment.verify_at_step`, which tries only the recorded algorithm.

`confirm` returns the time step of the code, so that the application can store it and refuse the same code at sign-in.
