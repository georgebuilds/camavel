---
type: "architecture"
title: "TOTP enrolments"
description: "How an authenticator app's algorithm is recorded, why SHA-1 stays the default, and how a SHA-256 offer is confirmed."
tags: ["camavel", "authentication", "totp", "security"]
---

# TOTP enrolments

`Camavel.Auth.Totp.Enrolment` holds a secret with its algorithm, digits, and period. The stored form is `v1:<algorithm>:<digits>:<period>:<Base32 secret>`, in the encrypted column that held the secret alone before. The starters do not store TOTP secrets.

- `Totp.legacy_config` (SHA-1, 6 digits, 30 seconds, window 1) is the meaning of a stored secret without a configuration. It is written out separately from `Totp.default_config`. Neither may change: applications omit `?config` when they verify a stored secret, so another default would stop those users from signing in.
- `of_storage` reads a Base32 secret alone as `legacy_config`, so rows that used the default settings do not need a migration. A secret alone does not show its settings, so an application that used others must keep its own reader for those rows or rewrite them in the `v1` form. Base32 does not contain `:`, so the two forms cannot be confused.
- Raw secret bytes need a format column. They can start with `v1:`, so their content does not show the format. A writer that replaces a secret sets the column in the same statement. A conversion of earlier rows compares the format and the ciphertext that it read, so that it cannot overwrite a secret that was replaced in the meantime. The guide describes the rollout.
- `of_storage` accepts only the exact text that `to_storage` writes for `v1`. Errors are fixed values without any part of the stored text, because it contains the secret.
- A reader from before 0.4.0 cannot read `v1`. After the first `v1` row is written, every release must have the new reader, also one that is rolled back to.
- `of_storage` does not check the length of a secret, because a limit would lock out users with a short imported one. `generate_secret` creates at least 16 bytes.
- The window is not stored. It is a choice of the server at verification, not a property of the user's app.

## Algorithm

SHA-1 stays the default. Some authenticator apps ignore the `algorithm` parameter of the QR code, and their codes would always fail against another algorithm. HMAC-SHA-1 does not depend on collision resistance.

`Enrolment.confirm` supports an application that offers SHA-256 or SHA-512. It checks the first code with the offered algorithm and with SHA-1, and records the one that matches. A code that matches both is refused, because recording the wrong algorithm would lock the user out. Sign-in uses `Enrolment.verify_at_step`, which tries only the recorded algorithm.

With the default window, `confirm` accepts up to six different codes, compared with up to three for one algorithm, so the application must limit the attempts. It does not detect an app that ignores the digits or the period.

## Replay

`confirm` and `verify_at_step` return the time step of the code, and the application stores it as the last used step. A code can be the same in two steps of one window. `Totp.verify_at_step` therefore returns the latest matching step, so that the stored step blocks the code for the whole window. It does this for all callers, because it accepts the same codes as before for the same arguments, and only the returned step differs. After the application stores that step, the codes of all earlier steps are refused, also those that were not used. The same digits can be correct again in a later step outside the window that was checked.

The application must store the step with one atomic update that accepts `NULL` or a lower step for the checked enrolment, and sign in only when one row changed. `last_used_step < ?` alone does not change a row with `NULL`, which would lock out the first sign-in. The confirmation uses up the offer and inserts the enrolment with its step in one transaction, so that a repeated confirmation cannot move the step back.

`packages/camavel/test/totp_double` tests this with a copy of the source and a replacement for the hash library, which avoids a test hook in the public API.
