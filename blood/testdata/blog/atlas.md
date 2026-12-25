---
external: false
title: "Printer's guide to <PETG> & \"PLA\""
date: 2025-12-31
tags: [network, printing, network, "on"]
description: |
  A printer & a router
  "Mañana" <週末>
canonicalUrl: https://example.org/original?x=1&y=2
ogImagePath: /images/gear 100%.png
---
## Main

A **printer** with [a network](#setup) and a reference[^one] and [another][^one].

## Setup

[Back home](https://BITZNBREWZ.xyz:443/?from=post#orrery-portal).
![**Ready** & waiting](/images/gear%20100%25.png "preview")

## Setup

- [x] Connect the *printer*.
- [ ] Check the `VLAN`.
  - Look at [tags](/tags/printing/#main).

| Device | Watts |
| :----- | ----: |
| Printer | 200 |

```print-spec
printer: Prusa CORE One
material: PETG
nozzle_mm: 0.4
layer_height_mm: 0.2
infill_percent: 15
print_time: 2h 14m
filament_g: 48
notes: Gyroid infill, textured PEI sheet
```

```vlan-table
- id: 10
  name: Trusted
  subnet: 10.0.10.0/24
  gateway: 10.0.10.1
  purpose: Workstations
- id: 30
  name: IoT
  subnet: 10.0.30.0/24
  purpose: Printers & sensors
```

```callout tip
## Setup

Use **PETG** for rack brackets near warm switches.[^one]

[^one]: A [separate](/#theme-toggle) scope.
```

```gcode
G28 ; Home all axes
G1 X10.5 Y20.0 Z0.2 F1500
G1X10Y30E4F800
```

```bash
echo "$HOME" # print a path
```

```python
def repeat(n: int):
    return "ok" * n
```

```typescript
const ok: boolean = true;
```

```js
let s = "<script>";
let answer = 42 // comment <tag>
```

```yaml
material: PETG
draft: true
```

```json
{"count": 3, "title": "you & me"}
```

```diff
- disconnected
+ connected
```

[^one]: This [link](#setup-3) references another note[^two].

[^two]: Back to the first note[^one].
