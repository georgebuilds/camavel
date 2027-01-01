---
type: "architecture"
title: "OAuth accounts"
description: "How a provider user is matched to an account, and which provider names are refused."
tags: ["camavel", "oauth", "oidc", "security"]
---

# OAuth accounts

`oauth_identities` finds an account by provider name and subject. It does not store the issuer. OpenID Connect Core section 2 makes a subject unique only within its issuer, so a name must stay with one provider. `camavel_socialite` does not store accounts, but its `User.t` has the same two values.

## Provider names

- `Provider.oidc_discover` and `Camavel_socialite.Provider.custom` refuse `google` and `github`. `Oauth_client.create` refuses them in a record of another kind.
- `Oauth_client.create` and `Camavel_socialite.create` bind each name to one identity source until the process ends. The source is the issuer, or the `userinfo_endpoint` when ID tokens are not used. The state is global to the process, because Camavel does not have a list of providers, and a check that an application must call would miss the applications that need it.
- The same name and source can be used again, for example with another client ID, because the subjects then come from one issuer.
- Configurations with `allow_insecure_http_for_tests` are left out of the comparison. Test suites start local providers on new ports under one name.
- The database schema did not change. A changed issuer behind an existing name, and two processes with one database, are therefore not detected. The section "Give each provider its own name" of the social login guide lists all such cases.
