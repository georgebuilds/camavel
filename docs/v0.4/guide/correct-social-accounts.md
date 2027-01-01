---
title: Correct social sign-in accounts
description: "Move, disable, and correct stored social sign-in accounts after an upgrade to Camavel 0.4.0, for PostgreSQL and SQLite, and end the sessions that they opened."
---

# Correct social sign-in accounts

Most applications do not need this page. Use it only when [the upgrade to `0.4.0`](/v0.4/guide/upgrading#upgrading-a-0-3-application-to-0-4-0) sends you here, because one of these is true, now or at any earlier time:

- One provider name was used for two providers or issuers, or `google` or `github` was used for another provider. Start with [Provider names](#provider-names).
- A user ID from a `userinfo_endpoint` starts or ends with whitespace. Start with [Subject identifiers](#subject-identifiers).

**If both apply to a provider,** do [Provider names](#provider-names) first, and then [Subject identifiers](#subject-identifiers) with the new name. Rows that you disabled in the first procedure do not need the second one. Keep sign-in with this provider off until both are finished.

The scripts use `oauth_identities`, the table of `camavel_driver_oauth`, and the `users` and `sessions` tables of the starters. `camavel_socialite` does not have a table. If your application stores its accounts in another table, change the names in the scripts.

Each script has a copy for PostgreSQL and one for SQLite. Both make all of their changes or none, if you run them as shown. Try the script on a copy of the database first.

## Provider names

`oauth_identities` does not contain the issuer, so first decide which case you have:

- **The name always belonged to one provider.** Use this case only if you know that the name had the same issuer on every instance, for the whole time. Then all rows belong to that provider. Move them to its new name, for example `acme`.
- **The name belonged to two providers, or you are not sure.** The same subject can exist at both providers, and both people could then use one account. This also applies if you now remove one of the two providers. Disable all rows: move them to a name that no provider uses, for example `disabled-google`.

### Move the rows to another name

1. Stop all instances of the application, so that a sign-in that is still in progress cannot write a row. Make a backup.
2. Choose a new name that is not in use. Search for it in the configuration of every application that uses this database, also in the code. The script checks that the table does not contain it. If you disable rows, never give this name to a provider.
3. Save this script as `move-identities.sql`. Everywhere in the script, replace `'disabled-google'` with the new name, and then `'google'`, with its quotes, with the earlier one:

::: code-group

```sql [PostgreSQL]
BEGIN;
CREATE TEMP TABLE upgrade_check (step TEXT, ok BOOLEAN NOT NULL CHECK (ok));
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities WHERE provider = 'google';

INSERT INTO upgrade_check SELECT 'there are rows to move',
  EXISTS (SELECT 1 FROM affected);
INSERT INTO upgrade_check SELECT 'the new name is not in use',
  NOT EXISTS (SELECT 1 FROM oauth_identities WHERE provider = 'disabled-google');

UPDATE oauth_identities SET provider = 'disabled-google'
WHERE id IN (SELECT id FROM affected)
  AND NOT EXISTS
    (SELECT 1 FROM oauth_identities WHERE provider = 'disabled-google');
INSERT INTO upgrade_check SELECT 'every row has the new name',
  (SELECT count(*) FROM affected) =
  (SELECT count(*) FROM oauth_identities WHERE provider = 'disabled-google');

DELETE FROM sessions WHERE user_id IN (SELECT user_id FROM affected);
INSERT INTO upgrade_check SELECT 'their sessions are gone',
  NOT EXISTS (SELECT 1 FROM sessions
              WHERE user_id IN (SELECT user_id FROM affected));
COMMIT;
```

```sql [SQLite]
.bail on
BEGIN;
CREATE TEMP TABLE upgrade_check (step TEXT, ok BOOLEAN NOT NULL CHECK (ok));
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities WHERE provider = 'google';

INSERT INTO upgrade_check SELECT 'there are rows to move',
  EXISTS (SELECT 1 FROM affected);
INSERT INTO upgrade_check SELECT 'the new name is not in use',
  NOT EXISTS (SELECT 1 FROM oauth_identities WHERE provider = 'disabled-google');

UPDATE oauth_identities SET provider = 'disabled-google'
WHERE id IN (SELECT id FROM affected)
  AND NOT EXISTS
    (SELECT 1 FROM oauth_identities WHERE provider = 'disabled-google');
INSERT INTO upgrade_check SELECT 'every row has the new name',
  (SELECT count(*) FROM affected) =
  (SELECT count(*) FROM oauth_identities WHERE provider = 'disabled-google');

DELETE FROM sessions WHERE user_id IN (SELECT user_id FROM affected);
INSERT INTO upgrade_check SELECT 'their sessions are gone',
  NOT EXISTS (SELECT 1 FROM sessions
              WHERE user_id IN (SELECT user_id FROM affected));
COMMIT;
```

:::

4. Run it so that the first error stops it. Without this, both programs continue after an error, and SQLite could then store a part of the changes. Keep `-bail` in the SQLite command, also with `.bail on` in the script:

```bash
psql -v ON_ERROR_STOP=1 -f move-identities.sql "$DATABASE_URL"   # PostgreSQL
sqlite3 -bail app.db < move-identities.sql                       # SQLite
```

If a check fails, the program reports a failed `CHECK` constraint, and the database does not change. If the new name is in use, choose another one.

5. [End the sessions](#end-the-sessions) that are not in the `sessions` table.
6. Check that `SELECT count(*) FROM oauth_identities WHERE provider = 'google'` returns `0`. Then start only instances with the new names.

If you go back to an earlier release, keep the new names and keep social sign-in with these providers off. With the old names, it would mix the accounts again. A restart is not a correction either: Camavel remembers names only until the process ends, and the stored rows do not change.

## End the sessions

A session stays valid when its identity changes. A person who reached the account of somebody else through a shared name or a shortened ID therefore stays signed in. End the sessions of every account that such an identity could open, also when you know the owner and the identity stays. The script does this for the `sessions` table of the starters. If you store sessions in another place, do it there while the application is stopped:

- **Redis or Valkey:** call `Redis_session_store.revoke_user_sessions` for each `user_id`.
- **`SESSION_DRIVER=cookie`:** the server cannot end the session of one user. Change the key of the cookie codec, which ends all sessions. In the starters, it comes from `APP_KEY`, so check first what else depends on that key.
- **Another store:** end all sessions if you cannot find them by user.

Also end all sessions if identities were unlinked while the name was shared, because the table does not show those accounts any more.

Then look at what a wrong sign-in could have changed in each of these accounts: API tokens, other linked providers, the email address, and the password.

## Enable a disabled account again

This applies to every account that a shared name or a shortened ID could open. If you corrected its row instead of disabling it, do only steps 1 and 2. The users keep their accounts, but must prove that they own both the account and the provider user.

::: danger The current email address and password of the account are not a proof
A person who reached the account through a wrong sign-in could have changed both, and the new address can be verified. This is also true if the provider checks email addresses reliably: it then confirms the address of the wrong person. Do not link an affected account because of its email address.
:::

Before you turn social sign-in on again, use `Require_explicit_link` for **every** provider, and keep it until all affected accounts are finished. With `Auto_link_verified_only`, a sign-in with the same verified email address links the account without these steps. With `camavel_socialite`, your own code links accounts, so make sure that it does not use the email address for these accounts.

Then do this for each affected account:

1. **You verify the account.** Compare its email address and password hash with a backup from before the name was shared or the wrong sign-in was possible. If you do not have such a backup, or if one of them changed, or if the account was created later, treat both as unproven.
2. **You verify the owner.** If the email address and the password did not change, a sign-in with that password, or a reset through that address, is sufficient. Otherwise, ask for a proof that does not come from the account or from the provider sign-in, such as an invoice, a contract, or a contact address that you stored in another system. Then set the verified email address and a new password, and end the sessions of the account again. If there is no such proof, leave the account disabled.
3. **The user links the provider** with `Link_existing_account`, under its new name, while signed in to the verified account.
4. **You delete the disabled row** of that user.

Do not move a disabled row back. The date, the email address, a list of the provider's users, and an old sign-in log do not prove who owns it. Such a log shows which account the earlier release opened, and that can be the wrong one.

If two people used one account, decide with its verified owner what happens to the data.

## Subject identifiers

Releases before `0.4.0` removed whitespace at the start and end of a user ID from a `userinfo_endpoint`, and stored the shortened ID.

::: danger An account with a shortened ID can open for another person
The stored ID can be the exact ID of a different user. For example, an account stored as `4711` for the user ` 4711` opens for the user `4711`. The warning in the log appears only when the user ` 4711` signs in, which can be later. Check the provider before you start `0.4.0`, and keep it off until its accounts are correct.
:::

### Find an affected account

The stored rows do not show that an ID was shortened. Look in the user list of the provider for IDs with outer whitespace. If the list is complete, also for deleted users, and has never had such an ID, you do not need to do anything. An incomplete list does not show this. If you cannot find out, treat all rows of this provider as uncertain, and disable them in step 2 below. Otherwise, look for the shortened form of each one in `provider_user_id`.

If `0.4.0` has already run with the provider, this query also lists the new identities together with the earlier account:

::: code-group

```sql [PostgreSQL]
SELECT fresh.provider, fresh.id AS new_identity, fresh.user_id AS new_user,
       earlier.id AS earlier_identity, earlier.user_id AS earlier_user
FROM oauth_identities AS fresh
LEFT JOIN oauth_identities AS earlier
  ON earlier.provider = fresh.provider
 AND earlier.provider_user_id = trim(fresh.provider_user_id, E' \t\n\f\r')
WHERE fresh.provider_user_id <> trim(fresh.provider_user_id, E' \t\n\f\r');
```

```sql [SQLite]
SELECT fresh.provider, fresh.id AS new_identity, fresh.user_id AS new_user,
       earlier.id AS earlier_identity, earlier.user_id AS earlier_user
FROM oauth_identities AS fresh
LEFT JOIN oauth_identities AS earlier
  ON earlier.provider = fresh.provider
 AND earlier.provider_user_id = trim(fresh.provider_user_id, ' ' || char(9, 10, 12, 13))
WHERE fresh.provider_user_id <> trim(fresh.provider_user_id, ' ' || char(9, 10, 12, 13));
```

:::

An identity without an earlier account does not need a correction. A user whose sign-in was refused is not in the result.

### Correct it

1. Stop all instances of the application, so that a sign-in that is still in progress, or an earlier release, cannot read or write a row. Make a backup.
2. For each affected row, check that the provider has, and had, only one user with this ID when you ignore outer whitespace. Otherwise, or if you cannot find out, the row does not show whose account it is. Disable these rows all at once, with [the script for provider names](#move-the-rows-to-another-name). Use a new name that is not in use, such as `disabled-acme`, and select only these rows for the table `affected`:

```sql
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities
  WHERE provider = 'acme' AND provider_user_id IN ('4711', '4712');
```

The users then [prove their identity](#enable-a-disabled-account-again). If you find more rows later, use another new name for them. After this step, the provider can still have rows with its earlier name, so the count in step 6 of that procedure is not `0`.

3. If the user of a remaining row has a new account, move the data that you want to keep to the earlier one.
4. Give the earlier identity the exact ID. Save this script as `correct-identity.sql`, and run it [with the same options](#move-the-rows-to-another-name). If there is not a new identity, leave out the `DELETE` from `oauth_identities`, and change `2` to `1`:

::: code-group

```sql [PostgreSQL]
BEGIN;
CREATE TEMP TABLE upgrade_check (step TEXT, ok BOOLEAN NOT NULL CHECK (ok));
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities
  WHERE provider = 'acme'
    AND ((id = '<earlier identity>' AND provider_user_id = '4711')
      OR provider_user_id = ' 4711');

INSERT INTO upgrade_check SELECT 'the identities did not change',
  (SELECT count(*) FROM affected) = 2;

DELETE FROM oauth_identities
WHERE id = '<new identity>'
  AND provider = 'acme' AND provider_user_id = ' 4711';
UPDATE oauth_identities SET provider_user_id = ' 4711'
WHERE id = '<earlier identity>'
  AND provider = 'acme' AND provider_user_id = '4711';
INSERT INTO upgrade_check SELECT 'the earlier identity has the exact ID',
  EXISTS (SELECT 1 FROM oauth_identities
          WHERE id = '<earlier identity>'
            AND provider = 'acme' AND provider_user_id = ' 4711');

DELETE FROM sessions WHERE user_id IN (SELECT user_id FROM affected);
INSERT INTO upgrade_check SELECT 'their sessions are gone',
  NOT EXISTS (SELECT 1 FROM sessions
              WHERE user_id IN (SELECT user_id FROM affected));
COMMIT;
```

```sql [SQLite]
.bail on
BEGIN;
CREATE TEMP TABLE upgrade_check (step TEXT, ok BOOLEAN NOT NULL CHECK (ok));
CREATE TEMP TABLE affected AS
  SELECT id, user_id FROM oauth_identities
  WHERE provider = 'acme'
    AND ((id = '<earlier identity>' AND provider_user_id = '4711')
      OR provider_user_id = ' 4711');

INSERT INTO upgrade_check SELECT 'the identities did not change',
  (SELECT count(*) FROM affected) = 2;

DELETE FROM oauth_identities
WHERE id = '<new identity>'
  AND provider = 'acme' AND provider_user_id = ' 4711';
UPDATE oauth_identities SET provider_user_id = ' 4711'
WHERE id = '<earlier identity>'
  AND provider = 'acme' AND provider_user_id = '4711';
INSERT INTO upgrade_check SELECT 'the earlier identity has the exact ID',
  EXISTS (SELECT 1 FROM oauth_identities
          WHERE id = '<earlier identity>'
            AND provider = 'acme' AND provider_user_id = ' 4711');

DELETE FROM sessions WHERE user_id IN (SELECT user_id FROM affected);
INSERT INTO upgrade_check SELECT 'their sessions are gone',
  NOT EXISTS (SELECT 1 FROM sessions
              WHERE user_id IN (SELECT user_id FROM affected));
COMMIT;
```

:::

5. [End the sessions](#end-the-sessions) that are not in the `sessions` table. This also applies to accounts whose owner you know, because another person could have used the shortened ID before.
6. Start only instances with `0.4.0`.

### If you go back to an earlier release

Keep the provider off. An earlier release shortens the ID again, so the user ` 4711` would not find the corrected row, and could open the account of the user `4711`.
