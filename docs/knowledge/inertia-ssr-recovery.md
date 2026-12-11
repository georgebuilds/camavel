---
type: "architecture"
title: "Inertia SSR Recovery"
description: "How the SSR circuit breaker handles interrupted recovery probes."
tags: ["camavel", "inertia", "ssr"]
---

# Inertia SSR Recovery

After the cooldown, one render can probe the SSR sidecar. A successful probe closes the breaker. A failed probe opens it for another cooldown.

Cancellation releases the probe slot so the next eligible render can try again. Cleanup uses compare-and-set against the exact acquired probe state to preserve concurrent state changes.
