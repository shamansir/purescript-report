# Timestamps

Dates, times and scheduling are separate entities, as in Org. They are the `Stamp` tags of `purescript-doc` and are rendered as Org timestamps in Org.

- `\at{date}`: a moment.
- `\scheduled{date}`: scheduled to.
- `\deadline{date}`: the deadline.
- `\closed{date}`: closed at (inactive timestamp in Org).
- `\at{date}{date}`: range, the same for all of them.
- `\scheduled[repeater]{date}`: with the repeater and/or the warning period, as in Org: `+1w`, `++1d`, `.+1m`, `-2d`, `+1w -2d`; the units are `h`, `d`, `w`, `m`, `y`.

The date is `YYYY-MM-DD` with the optional time `HH:MM`. The Org weekday is accepted and skipped (`2024-05-01 Wed 10:30`), a single-digit hour is accepted too (`9:05`, rendered back as `09:05`). A wrong date or repeater keeps the command as it is.

```
released \at{1993-12-10}
\at{2024-05-01 10:30}{2024-05-01 12:00}
\scheduled[+1w]{2024-05-01 10:30}
\deadline[-2d]{2024-05-03}
\closed{2024-05-02 18:00}
```

In Org:

```
<1993-12-10 Fri>
<2024-05-01 Wed 10:30>--<2024-05-01 Wed 12:00>
SCHEDULED: <2024-05-01 Wed 10:30 +1w>
DEADLINE: <2024-05-03 Fri -2d>
CLOSED: [2024-05-02 Thu 18:00]
```

In plain text: `scheduled 2024-05-01 10:30 – 2024-05-02 (+1w)`.
