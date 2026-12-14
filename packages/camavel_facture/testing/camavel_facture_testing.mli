(** Offline test helpers and deterministic Stripe API fake for
    [camavel_facture].

    Shipped as the findlib sublibrary [camavel_facture.testing] so
    [camavel_test] in the core framework does not depend on the optional billing
    package.

    Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
    Holdings Inc. *)

module Fake_stripe = Fake_stripe
