---
type: "architecture"
title: "OAuth accounts"
description: "How a provider user is matched to an account, and which provider names are refused."
tags: ["camavel", "oauth", "oidc", "security"]
---

# OAuth accounts

`oauth_identities` finds an account by provider name and subject. It does not store the issuer. OpenID Connect Core section 2 makes a subject unique only within its issuer, so a name must stay with one provider. `camavel_socialite` does not store accounts, but its `User.t` has the same two values.

## Subjects

A subject is a case-sensitive string, and OpenID Connect Core section 5.3.2 requires an exact comparison of the UserInfo response with the ID token. Subjects are therefore never trimmed.

- A subject that is only whitespace is refused like an empty one. A provider does not identify a person with it, and earlier releases refused it in both places.
- Outer whitespace is accepted, because the specification allows it. It causes a warning without the value, so that an operator can find accounts that an earlier release stored without the whitespace. There is not a fallback to the trimmed value, because it would again join two users.
- `camavel_driver_oauth` takes the OIDC user from the ID token alone, so it does not have two subjects to compare. Without ID tokens it reads `id` from the UserInfo response.
- `camavel_socialite` takes the user from the UserInfo response. With `Standard_oidc`, it compares `sub` with the ID token when there is one, without verifying the signature: the token comes from the token endpoint over TLS (section 3.1.3.7, step 6). A token without a single, readable string `sub` is refused, because the comparison is mandatory. So is an `id_token` member that is empty, `null`, or not a string. `Token.t` cannot tell it from a missing one, so `exchange_code` checks the response first.
- Both subjects must be strings that are not repeated. Readers disagree about which of two equal names counts. Without an ID token, `camavel_socialite` accepts a whole number for `sub`, for compatibility with providers that only have a UserInfo endpoint. GitHub IDs have their own reader and did not change.
- `camavel_socialite` needs `logs` as a direct dependency for the warning. `camavel_db` already installs it, so the set of installed packages did not change.

## Provider names

- `Provider.oidc_discover` and `Camavel_socialite.Provider.custom` refuse `google` and `github`. `Oauth_client.create` refuses them in a record of another kind.
- `Oauth_client.create` and `Camavel_socialite.create` bind each name to one identity source until the process ends. The source is the issuer, or the `userinfo_endpoint` together with the `token_endpoint` when ID tokens are not used. The token endpoint is included because several token services can share one UserInfo endpoint. The two kinds are tagged, so an issuer and a UserInfo endpoint with one URL are different sources. The state is global to the process, because Camavel does not have a list of providers, and a check that an application must call would miss the applications that need it.
- The same name and source can be used again, for example with another client ID, because the subjects then come from one issuer.
- A source on a loopback address over plain HTTP is left out of the comparison when `allow_insecure_http_for_tests` is set, because test suites start local providers on new ports under one name. The callback address does not matter. A source on another host is always compared.
- A restart clears the names. It does not make stored rows safe for another provider.
- The database schema did not change. A changed issuer behind an existing name, and two processes with one database, are therefore not detected. The section "Give each provider its own name" of the social login guide lists all such cases.

## Accounts stored by earlier releases

Camavel cannot correct these rows, because the table does not show which ones are wrong. `docs/guide/correct-social-accounts.md` has the steps. Its SQLite scripts start with `.bail on`, and the command keeps `-bail`, because without either one SQLite continues after an error and can store a part of the changes.

- Rows under a name that two providers used can belong to either one. Dates, email addresses, user lists, and old sign-in logs do not prove which. A subject is unique only within its issuer, and a log shows the account that the lookup opened, not its owner. Such rows are disabled with an unused provider name, and are not enabled again. A moved row stops one identity and does not block the account: a password, another linked provider, an API token, a session, or a reset link from the wrong person still opens it. All access to an affected account is therefore on hold until the owner is proven, and everything that the wrong person could have added is removed before access returns. Camavel does not have a hold, so the application adds it, or keeps its sign-in routes off. The owner then links each provider with a new row. The current email address and password of an affected account are not a proof, because a wrong sign-in could have changed and verified them. Recovery therefore uses `Require_explicit_link` for every provider, also for providers with reliable email addresses, and an independent proof of ownership. Rows can be moved to a new name only when the name had one issuer for the whole time.
- The new name must be unused, in every configuration and in the table. Otherwise the rows would open accounts for the users of an active provider.
- A subject stored without its outer whitespace can be the exact subject of another user. That user reaches the account until the row is corrected, and the warning in the log can come later.
- A session does not depend on the identity that created it. The sessions of every account that a shared name or subject could open must end, also when the owner is known and the row stays. Cookie sessions can only end together, with a new key.
- Each script writes its checks to a temporary table with a `CHECK` constraint, because this works the same in SQLite and PostgreSQL. The client must stop at the first error (`ON_ERROR_STOP`, `-bail`). SQLite would otherwise continue the transaction after a failed statement and commit the rest.
- Both corrections need all instances stopped. After a rollback, the affected providers stay off, because an earlier release shortens subjects and accepts a shared name again.
