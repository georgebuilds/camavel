---
type: "architecture"
title: "Task Scheduling"
description: "How cron steps select values within a scheduler field."
tags: ["camavel", "scheduler", "cron"]
---

# Task Scheduling

`Camavel.Schedule.Cron.parse` accepts positive steps representable by an OCaml integer. A step is relative to the start of its range. For example, `9-17/2` selects 9, 11, 13, 15, and 17. A step greater than the range selects only its first value.

The parser iterates over the bounded field and tests each offset from the start. This keeps iteration bounded even when an accepted step is as large as `max_int`.
