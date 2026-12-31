---
type: "architecture"
title: "Task Scheduling"
description: "How cron steps select values within a scheduler field."
tags: ["camavel", "scheduler", "cron"]
---

# Task Scheduling

`Camavel.Schedule.Cron.parse` accepts positive steps representable by an OCaml integer. A step is relative to the start of its range. For example, `9-17/2` selects 9, 11, 13, 15, and 17. A step greater than the range selects only its first value.

The parser iterates over the bounded field and tests each offset from the start. This keeps iteration bounded even when an accepted step is as large as `max_int`.

`schedule:work` runs each minute's tick in its own fiber, so a task that runs past a minute boundary does not delay later tasks. All ticks share one semaphore of `max_concurrency` tasks. An in-process set skips a `Without_overlapping` task whose earlier run is still running or waiting for a slot.

The minute slot identifies the scheduled occurrence. A task waiting for a concurrency slot receives its full overlap lease when it starts. Running tasks renew their leases every third of the lease interval. A database failure counts as a failed task. Only a confirmed competing claim counts as an overlap skip. For dates beyond the last explicit IANA transition, the scheduler expands recurring TZif month-week-weekday rules through the supported date range. It rejects unsupported footer rules at timezone load.
