# Get Started

``` r

library(csquares)
```

## Introduction

The c-squares code always start with 4 digits which are conform the
World Meteorological Organization (WMO) 10° by 10° squares.

- First digit (Global Quadrant): Shows which quarter of the globe the
  square is in:
  - 1 = Northeast (North latitude, East longitude)
  - 3 = Southeast (South latitude, East longitude)
  - 5 = Southwest (South latitude, West longitude)
  - 7 = Northwest (North latitude, West longitude)
- Second digit (Latitude): The tens place of the latitude (0 to 8,
  representing 0° to 80°).
- Third and fourth digits (Longitude): The hundreds and tens places of
  the longitude (00 to 17, representing 000° to 170°).

This is illustrated in the figure below:

![](csquares_files/figure-html/unnamed-chunk-2-1.png)

### Nested Codes

By appending three digit codes, separated by a colon (“:”), nested cells
can be defined.

- First digit of the cycle (Intermediate Quadrant): Divides the current
  square into four smaller sub-squares (1, 2, 3, or 4) based on whether
  the next latitude and longitude digits are low (0–4) or high (5–9):
  - 1 = Low latitude, Low longitude
  - 2 = Low latitude, High longitude
  - 3 = High latitude, Low longitude
  - 4 = High latitude, High longitude
- Second digit of the cycle: The next digit of the latitude.
- Third digit of the cycle: The next digit of the longitude.

Example: To narrow `"1316"` down to a 1° × 1° square starting at 32° N,
165° E, you add a cycle: `"1316:225"` (quadrant 2 because latitude 2 is
low and longitude 5 is high). Adding another cycle like `"1316:225:469"`
zooms in to a 0.1° × 0.1° square at 32.6° N, 165.9° E.

By adding only the first digit of a cycle, you divide the parent cell in
half. For example, `"1316:2"` would represent 30° N, 165° E.

### Advantages

Using c-squares codes allows you to process data without needing GIS
software. Data-sets can be queried based on simple text strings instead
of computationally heavy geometric calculations.

Compared to other abstract encoding systems it is human-readable.
Coordinates and grid cell sizes can easily be derived from the code.

Furthermore, you can easily zoom out to group data into larger squares
just by trimming characters off the end of the code.

## `csquares` Objects

The csquares package has defined a `csquares` class. Objects that are of
this class contain a `character` vector or is a `character` vector
itself, where the characters represent valid
[csquares](https://en.wikipedia.org/wiki/C-squares) codes. The advantage
of having a distinct class for these objects is that you automatically
inherit all methods that are available for parent classes. The
`csquares` object can essentially inherit from the following classes
(arranged from simplest to most complex):

- `character` vectors;
- `data.frame`;
- spatial classes:
  - sf
    ([`sf::st_sf()`](https://r-spatial.github.io/sf/reference/sf.html));
  - stars
    ([`stars::st_as_stars()`](https://r-spatial.github.io/stars/reference/st_as_stars.html)).

It is important to realise that `csquares` objects can have varying
parents, which is visualised in the diagram below. What you can do with
`csquares` objects in part depends on its parent. Let’s start with
showing how `csquares` objects are created and how they will inherit
properties from the different parents listed above.

![](data:image/svg+xml;base64,PHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHhtbG5zOnhsaW5rPSJodHRwOi8vd3d3LnczLm9yZy8xOTk5L3hsaW5rIiB3aWR0aD0iMjgzcHQiIGhlaWdodD0iNDI5cHQiIHZpZXdib3g9IjAuMDAgMC4wMCAyODIuNjkgNDI5LjQwIj48ZyBpZD0iZ3JhcGgwIiBjbGFzcz0iZ3JhcGgiIHRyYW5zZm9ybT0ic2NhbGUoMSAxKSByb3RhdGUoMCkgdHJhbnNsYXRlKDQgNDI1LjQpIj48dGl0bGU+Qy1zcXVhcmVzIHNjaGVtYXRpYzwvdGl0bGU+Cjxwb2x5Z29uIGZpbGw9IiNmZmZmZmYiIHN0cm9rZT0idHJhbnNwYXJlbnQiIHBvaW50cz0iLTQsNCAtNCwtNDI1LjQgMjc4LjY5MjEsLTQyNS40IDI3OC42OTIxLDQgLTQsNCI+PC9wb2x5Z29uPjxnIGlkPSJjbHVzdDEiIGNsYXNzPSJjbHVzdGVyIj48dGl0bGU+Y2x1c3Rlcl9kZmM8L3RpdGxlPgo8cG9seWdvbiBmaWxsPSIjZTBmZmZmIiBzdHJva2U9IiMwMDAwMDAiIHBvaW50cz0iOTMuMjI0NCwtNjQgOTMuMjI0NCwtMjQyIDIyOS4yMjQ0LC0yNDIgMjI5LjIyNDQsLTY0IDkzLjIyNDQsLTY0Ij48L3BvbHlnb24+PHRleHQgdGV4dC1hbmNob3I9Im1pZGRsZSIgeD0iMTYxLjIyNDQiIHk9Ii0yMjUuNCIgZm9udC1mYW1pbHk9IkhlbHZldGljYSxzYW5zLVNlcmlmIiBmb250LXNpemU9IjE0LjAwIiBmaWxsPSIjMDAwMDAwIj5kYXRhLmZyYW1lIGNzcXVhcmU8L3RleHQ+PC9nPjxnIGlkPSJjbHVzdDIiIGNsYXNzPSJjbHVzdGVyIj48dGl0bGU+Y2x1c3Rlcl9jaGFyPC90aXRsZT4KPHBvbHlnb24gZmlsbD0iI2UwZmZmZiIgc3Ryb2tlPSIjMDAwMDAwIiBwb2ludHM9IjExNC4yMjQ0LC0yNTAgMTE0LjIyNDQsLTQxMy40IDI0NC4yMjQ0LC00MTMuNCAyNDQuMjI0NCwtMjUwIDExNC4yMjQ0LC0yNTAiPjwvcG9seWdvbj48dGV4dCB0ZXh0LWFuY2hvcj0ibWlkZGxlIiB4PSIxNzkuMjI0NCIgeT0iLTM5Ni44IiBmb250LWZhbWlseT0iSGVsdmV0aWNhLHNhbnMtU2VyaWYiIGZvbnQtc2l6ZT0iMTQuMDAiIGZpbGw9IiMwMDAwMDAiPmNoYXJhY3RlciBjc3F1YXJlPC90ZXh0PjwvZz48IS0tIGNzcXVhcmVzIC0tPjxnIGlkPSJub2RlMSIgY2xhc3M9Im5vZGUgY3NxdWFyZV9ub2RlcyI+PHRpdGxlPmNzcXVhcmVzPC90aXRsZT4KPHBvbHlnb24gZmlsbD0iIzk4ZmI5OCIgc3Ryb2tlPSIjMDAwMDAwIiBwb2ludHM9IjIwNy41MTU3LC0zNiAxMzQuOTMzMSwtMzYgMTM0LjkzMzEsMCAyMDcuNTE1NywwIDIwNy41MTU3LC0zNiI+PC9wb2x5Z29uPjx0ZXh0IHRleHQtYW5jaG9yPSJtaWRkbGUiIHg9IjE3MS4yMjQ0IiB5PSItMTMuOCIgZm9udC1mYW1pbHk9IkhlbHZldGljYSxzYW5zLVNlcmlmIiBmb250LXNpemU9IjE0LjAwIiBmaWxsPSIjMDAwMDAwIj5jc3F1YXJlczwvdGV4dD48L2c+PCEtLSBzdHJ1Y3N0cnMgLS0+PGcgaWQ9Im5vZGUyIiBjbGFzcz0ibm9kZSBjc3F1YXJlX25vZGVzIj48dGl0bGU+c3RydWNzdHJzPC90aXRsZT4KPGcgaWQ9ImFfbm9kZTIiPjxhIHhsaW5rOmhyZWY9IiN1c2luZy1zcGF0aW90ZW1wb3JhbC1hcnJheXMtc3RhcnMiIHhsaW5rOnRpdGxlPSJ7Jmx0O3N0YXJzJmd0O3N0YXJzOjpzdGFyc3wmbHQ7c3RhcnNjc3EmZ3Q7Y3NxdWFyZXN9Ij4KICAgICAgICAgIDxwb2x5Z29uIGZpbGw9IiNmZmZmZmYiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIwLC03Mi41IDAsLTEyMi4xIDg0LjQ0ODgsLTEyMi4xIDg0LjQ0ODgsLTcyLjUgMCwtNzIuNSI+PC9wb2x5Z29uPjx0ZXh0IHRleHQtYW5jaG9yPSJtaWRkbGUiIHg9IjQyLjIyNDQiIHk9Ii0xMDUuNSIgZm9udC1mYW1pbHk9IkhlbHZldGljYSxzYW5zLVNlcmlmIiBmb250LXNpemU9IjE0LjAwIiBmaWxsPSIjMDAwMDAwIj5zdGFyczo6c3RhcnM8L3RleHQ+PHBvbHlsaW5lIGZpbGw9Im5vbmUiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIwLC05Ny4zIDg0LjQ0ODgsLTk3LjMgIj48L3BvbHlsaW5lPjx0ZXh0IHRleHQtYW5jaG9yPSJtaWRkbGUiIHg9IjQyLjIyNDQiIHk9Ii04MC43IiBmb250LWZhbWlseT0iSGVsdmV0aWNhLHNhbnMtU2VyaWYiIGZvbnQtc2l6ZT0iMTQuMDAiIGZpbGw9IiMwMDAwMDAiPmNzcXVhcmVzPC90ZXh0PjwvYT4KICAgICAgPC9nPjwvZz48IS0tIHN0cnVjc3RycyYjNDU7Jmd0O2NzcXVhcmVzIC0tPjxnIGlkPSJlZGdlNSIgY2xhc3M9ImVkZ2UiPjx0aXRsZT5zdHJ1Y3N0cnM6c3RhcnNjc3EtJmd0O2NzcXVhcmVzPC90aXRsZT4KPHBhdGggZmlsbD0ibm9uZSIgc3Ryb2tlPSIjMDAwMDAwIiBkPSJNODQuMjI0NCwtODUuM0M5My45NDg0LC04NS4zIDgzLjM3NzgsLTcxLjc3MDEgODkuMjI0NCwtNjQgOTguNDc0NCwtNTEuNzA2OCAxMTIuMDI4LC00Mi4yMzA0IDEyNS40NjI2LC0zNS4xNjI5IiAvPjxwb2x5Z29uIGZpbGw9IiMwMDAwMDAiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIxMjcuMjQ0NywtMzguMTg3NiAxMzQuNjkwMSwtMzAuNjQ5OSAxMjQuMTY5MiwtMzEuODk5NCAxMjcuMjQ0NywtMzguMTg3NiI+PC9wb2x5Z29uPjwvZz48IS0tIHN0cnVjZGYgLS0+PGcgaWQ9Im5vZGUzIiBjbGFzcz0ibm9kZSBjc3F1YXJlX25vZGVzIj48dGl0bGU+c3RydWNkZjwvdGl0bGU+CjxnIGlkPSJhX25vZGUzIj48YSB4bGluazpocmVmPSIjdXNpbmctZGF0YS1mcmFtZXMiIHhsaW5rOnRpdGxlPSJ7Jmx0O2RmJmd0O2RhdGEuZnJhbWV8Jmx0O2RmY3NxJmd0O2NzcXVhcmVzfSI+CiAgICAgICAgICA8cG9seWdvbiBmaWxsPSIjZmZmZmZmIiBzdHJva2U9IiMwMDAwMDAiIHBvaW50cz0iMTM3Ljc3MTQsLTE1OS4xIDEzNy43NzE0LC0yMDguNyAyMjAuNjc3NCwtMjA4LjcgMjIwLjY3NzQsLTE1OS4xIDEzNy43NzE0LC0xNTkuMSI+PC9wb2x5Z29uPjx0ZXh0IHRleHQtYW5jaG9yPSJtaWRkbGUiIHg9IjE3OS4yMjQ0IiB5PSItMTkyLjEiIGZvbnQtZmFtaWx5PSJIZWx2ZXRpY2Esc2Fucy1TZXJpZiIgZm9udC1zaXplPSIxNC4wMCIgZmlsbD0iIzAwMDAwMCI+ZGF0YS5mcmFtZTwvdGV4dD48cG9seWxpbmUgZmlsbD0ibm9uZSIgc3Ryb2tlPSIjMDAwMDAwIiBwb2ludHM9IjEzNy43NzE0LC0xODMuOSAyMjAuNjc3NCwtMTgzLjkgIj48L3BvbHlsaW5lPjx0ZXh0IHRleHQtYW5jaG9yPSJtaWRkbGUiIHg9IjE3OS4yMjQ0IiB5PSItMTY3LjMiIGZvbnQtZmFtaWx5PSJIZWx2ZXRpY2Esc2Fucy1TZXJpZiIgZm9udC1zaXplPSIxNC4wMCIgZmlsbD0iIzAwMDAwMCI+Y3NxdWFyZXM8L3RleHQ+PC9hPgogICAgICA8L2c+PC9nPjwhLS0gc3RydWNkZiYjNDU7Jmd0O2NzcXVhcmVzIC0tPjxnIGlkPSJlZGdlMyIgY2xhc3M9ImVkZ2UiPjx0aXRsZT5zdHJ1Y2RmOmRmY3NxLSZndDtjc3F1YXJlczwvdGl0bGU+CjxwYXRoIGZpbGw9Im5vbmUiIHN0cm9rZT0iIzAwMDAwMCIgZD0iTTE3OS4yMjQ0LC0xNTguOUMxNzkuMjI0NCwtMTQyLjYxNDMgMTgzLjExMDcsLTEzOC44NDc1IDE4NC4yMjQ0LC0xMjIuNiAxODYuMDA1NSwtOTYuNjE2NSAxODcuNzk5NywtODkuNzk3OSAxODQuMjI0NCwtNjQgMTgzLjQxMjcsLTU4LjE0MyAxODIuMDQ1OCwtNTEuOTgzIDE4MC40OTU2LC00Ni4xNDIzIiAvPjxwb2x5Z29uIGZpbGw9IiMwMDAwMDAiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIxODMuNzMzLC00NC43MzkgMTc3LjU4NzgsLTM2LjEwODUgMTc3LjAwOTcsLTQ2LjY4NzUgMTgzLjczMywtNDQuNzM5Ij48L3BvbHlnb24+PC9nPjwhLS0gc3RydWNzZiAtLT48ZyBpZD0ibm9kZTQiIGNsYXNzPSJub2RlIGNzcXVhcmVfbm9kZXMiPjx0aXRsZT5zdHJ1Y3NmPC90aXRsZT4KPGcgaWQ9ImFfbm9kZTQiPjxhIHhsaW5rOmhyZWY9IiN1c2luZy1zaW1wbGUtZmVhdHVyZXMtc2YiIHhsaW5rOnRpdGxlPSJ7Jmx0O3NmJmd0O3NmOjpzZnwmbHQ7c2Zjc3EmZ3Q7Y3NxdWFyZXN9Ij4KICAgICAgICAgIDxwb2x5Z29uIGZpbGw9IiNmZmZmZmYiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIxMDIuODI4OSwtNzIuNSAxMDIuODI4OSwtMTIyLjEgMTc1LjYxOTksLTEyMi4xIDE3NS42MTk5LC03Mi41IDEwMi44Mjg5LC03Mi41Ij48L3BvbHlnb24+PHRleHQgdGV4dC1hbmNob3I9Im1pZGRsZSIgeD0iMTM5LjIyNDQiIHk9Ii0xMDUuNSIgZm9udC1mYW1pbHk9IkhlbHZldGljYSxzYW5zLVNlcmlmIiBmb250LXNpemU9IjE0LjAwIiBmaWxsPSIjMDAwMDAwIj5zZjo6c2Y8L3RleHQ+PHBvbHlsaW5lIGZpbGw9Im5vbmUiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIxMDIuODI4OSwtOTcuMyAxNzUuNjE5OSwtOTcuMyAiPjwvcG9seWxpbmU+PHRleHQgdGV4dC1hbmNob3I9Im1pZGRsZSIgeD0iMTM5LjIyNDQiIHk9Ii04MC43IiBmb250LWZhbWlseT0iSGVsdmV0aWNhLHNhbnMtU2VyaWYiIGZvbnQtc2l6ZT0iMTQuMDAiIGZpbGw9IiMwMDAwMDAiPmNzcXVhcmVzPC90ZXh0PjwvYT4KICAgICAgPC9nPjwvZz48IS0tIHN0cnVjZGYmIzQ1OyZndDtzdHJ1Y3NmIC0tPjxnIGlkPSJlZGdlNiIgY2xhc3M9ImVkZ2UiPjx0aXRsZT5zdHJ1Y2RmOmRmLSZndDtzdHJ1Y3NmOnNmPC90aXRsZT4KPHBhdGggZmlsbD0ibm9uZSIgc3Ryb2tlPSIjMDAwMDAwIiBkPSJNMTM4LjIyNDQsLTE5NS45QzEyNC4zNTkyLC0xOTUuOSAxMzQuNzE4NCwtMTU0Ljc2OTcgMTM4LjE5NjUsLTEzMi4yNzU1IiAvPjxwb2x5Z29uIGZpbGw9IiMwMDAwMDAiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIxNDEuNjgwOCwtMTMyLjYwNjEgMTM5LjIyNDQsLTEyMi4zIDEzNC43MTc3LC0xMzEuODg4NSAxNDEuNjgwOCwtMTMyLjYwNjEiPjwvcG9seWdvbj48L2c+PCEtLSBzdHJ1Y3NmJiM0NTsmZ3Q7Y3NxdWFyZXMgLS0+PGcgaWQ9ImVkZ2U0IiBjbGFzcz0iZWRnZSI+PHRpdGxlPnN0cnVjc2Y6c2Zjc3EtJmd0O2NzcXVhcmVzPC90aXRsZT4KPHBhdGggZmlsbD0ibm9uZSIgc3Ryb2tlPSIjMDAwMDAwIiBkPSJNMTM5LjIyNDQsLTcyLjNDMTM5LjIyNDQsLTYyLjM5MjEgMTQzLjIyNzcsLTUyLjY5OTkgMTQ4LjQwMjQsLTQ0LjMxMDQiIC8+PHBvbHlnb24gZmlsbD0iIzAwMDAwMCIgc3Ryb2tlPSIjMDAwMDAwIiBwb2ludHM9IjE1MS4yODMxLC00Ni4yOTgyIDE1NC4xMDAyLC0zNi4wODQ3IDE0NS41Mjg4LC00Mi4zMTIyIDE1MS4yODMxLC00Ni4yOTgyIj48L3BvbHlnb24+PC9nPjwhLS0gc3RydWNjaGFyIC0tPjxnIGlkPSJub2RlNSIgY2xhc3M9Im5vZGUgY3NxdWFyZV9ub2RlcyI+PHRpdGxlPnN0cnVjY2hhcjwvdGl0bGU+CjxnIGlkPSJhX25vZGU1Ij48YSB4bGluazpocmVmPSIjdXNpbmctY2hhcmFjdGVycyIgeGxpbms6dGl0bGU9InsmbHQ7Y2hhcmFjdGVyJmd0O2NoYXJhY3RlcnwmbHQ7Y2hhcmNzcSZndDtjc3F1YXJlc30iPgogICAgICAgICAgPHBvbHlnb24gZmlsbD0iI2ZmZmZmZiIgc3Ryb2tlPSIjMDAwMDAwIiBwb2ludHM9IjE0Mi4wNTMzLC0yNTguNSAxNDIuMDUzMywtMzA4LjEgMjE2LjM5NTUsLTMwOC4xIDIxNi4zOTU1LC0yNTguNSAxNDIuMDUzMywtMjU4LjUiPjwvcG9seWdvbj48dGV4dCB0ZXh0LWFuY2hvcj0ibWlkZGxlIiB4PSIxNzkuMjI0NCIgeT0iLTI5MS41IiBmb250LWZhbWlseT0iSGVsdmV0aWNhLHNhbnMtU2VyaWYiIGZvbnQtc2l6ZT0iMTQuMDAiIGZpbGw9IiMwMDAwMDAiPmNoYXJhY3RlcjwvdGV4dD48cG9seWxpbmUgZmlsbD0ibm9uZSIgc3Ryb2tlPSIjMDAwMDAwIiBwb2ludHM9IjE0Mi4wNTMzLC0yODMuMyAyMTYuMzk1NSwtMjgzLjMgIj48L3BvbHlsaW5lPjx0ZXh0IHRleHQtYW5jaG9yPSJtaWRkbGUiIHg9IjE3OS4yMjQ0IiB5PSItMjY2LjciIGZvbnQtZmFtaWx5PSJIZWx2ZXRpY2Esc2Fucy1TZXJpZiIgZm9udC1zaXplPSIxNC4wMCIgZmlsbD0iIzAwMDAwMCI+Y3NxdWFyZXM8L3RleHQ+PC9hPgogICAgICA8L2c+PC9nPjwhLS0gc3RydWNjaGFyJiM0NTsmZ3Q7Y3NxdWFyZXMgLS0+PGcgaWQ9ImVkZ2UyIiBjbGFzcz0iZWRnZSI+PHRpdGxlPnN0cnVjY2hhcjpjaGFyY3NxLSZndDtjc3F1YXJlczwvdGl0bGU+CjxwYXRoIGZpbGw9Im5vbmUiIHN0cm9rZT0iIzAwMDAwMCIgZD0iTTIxNi4yMjQ0LC0yNzEuM0MyNjIuMzcwOCwtMjcxLjMgMzExLjg0NTQsLTIyMC4yMjg5IDIzMy4yMjQ0LC02NCAyMjkuMDIxLC01NS42NDc0IDIyMi41MDQsLTQ4LjQzMSAyMTUuMjQ2NiwtNDIuMzUxOCIgLz48cG9seWdvbiBmaWxsPSIjMDAwMDAwIiBzdHJva2U9IiMwMDAwMDAiIHBvaW50cz0iMjE3LjIzNDcsLTM5LjQ2NjYgMjA3LjE1NTQsLTM2LjIwMTcgMjEyLjk5ODcsLTQ1LjAzOTUgMjE3LjIzNDcsLTM5LjQ2NjYiPjwvcG9seWdvbj48L2c+PCEtLSBzdHJ1Y2NoYXImIzQ1OyZndDtzdHJ1Y2RmIC0tPjxnIGlkPSJlZGdlNyIgY2xhc3M9ImVkZ2UiPjx0aXRsZT5zdHJ1Y2NoYXI6Y2hhcmNzcS0mZ3Q7c3RydWNkZjpkZmNzcTwvdGl0bGU+CjxwYXRoIGZpbGw9Im5vbmUiIHN0cm9rZT0iIzAwMDAwMCIgZD0iTTE3OS4yMjQ0LC0yNTguM0MxNzkuMjI0NCwtMjI5Ljg3MDEgMjEwLjUzMjgsLTIzNS45MjcgMjIwLjIyNDQsLTIwOS4yIDIyNC4xMDk3LC0xOTguNDg1NSAyMzAuNDg4MywtMTg0Ljg3MzMgMjI4LjcwODUsLTE3Ny40MTIxIiAvPjxwb2x5Z29uIGZpbGw9IiMwMDAwMDAiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIyMzAuNTE2OSwtMTc0LjQxMzIgMjIwLjIyNDQsLTE3MS45IDIyNi43MDMyLC0xODAuMjgzMSAyMzAuNTE2OSwtMTc0LjQxMzIiPjwvcG9seWdvbj48L2c+PCEtLSBzdHJ1Y2NoYXImIzQ1OyZndDtzdHJ1Y3NmIC0tPjxnIGlkPSJlZGdlOCIgY2xhc3M9ImVkZ2UiPjx0aXRsZT5zdHJ1Y2NoYXI6Y2hhcmNzcS0mZ3Q7c3RydWNzZjpzZmNzcTwvdGl0bGU+CjxwYXRoIGZpbGw9Im5vbmUiIHN0cm9rZT0iIzAwMDAwMCIgZD0iTTE0Mi4yMjQ0LC0yNzEuM0MxMjMuODMwMywtMjcxLjMgOTEuODY1OCwtMTMwLjE2MjQgOTcuODg4MiwtOTMuNzc1NCIgLz48cG9seWdvbiBmaWxsPSIjMDAwMDAwIiBzdHJva2U9IiMwMDAwMDAiIHBvaW50cz0iMTAwLjg1ODEsLTk1LjYyNzIgMTAzLjIyNDQsLTg1LjMgOTQuOTM0NSwtOTEuODk3NSAxMDAuODU4MSwtOTUuNjI3MiI+PC9wb2x5Z29uPjwvZz48IS0tIHZjdHIgLS0+PGcgaWQ9Im5vZGU2IiBjbGFzcz0ibm9kZSBjc3F1YXJlX25vZGVzIj48dGl0bGU+dmN0cjwvdGl0bGU+Cjxwb2x5Z29uIGZpbGw9IiNmZmZmZmYiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIyMzUuOTQyLC0zODAuNiAxMjIuNTA2OCwtMzgwLjYgMTIyLjUwNjgsLTM0NC42IDIzNS45NDIsLTM0NC42IDIzNS45NDIsLTM4MC42Ij48L3BvbHlnb24+PHRleHQgdGV4dC1hbmNob3I9Im1pZGRsZSIgeD0iMTc5LjIyNDQiIHk9Ii0zNTguNCIgZm9udC1mYW1pbHk9IkhlbHZldGljYSxzYW5zLVNlcmlmIiBmb250LXNpemU9IjE0LjAwIiBmaWxsPSIjMDAwMDAwIj52Y3Ryczo6dmN0cnNfdmN0cjwvdGV4dD48L2c+PCEtLSB2Y3RyJiM0NTsmZ3Q7c3RydWNjaGFyIC0tPjxnIGlkPSJlZGdlMSIgY2xhc3M9ImVkZ2UiPjx0aXRsZT52Y3RyLSZndDtzdHJ1Y2NoYXI6Y2hhcmFjdGVyPC90aXRsZT4KPHBhdGggZmlsbD0ibm9uZSIgc3Ryb2tlPSIjMDAwMDAwIiBkPSJNMTc5LjIyNDQsLTM0NC41QzE3OS4yMjQ0LC0zMzYuODI4NyAxNzkuMjI0NCwtMzI3LjU2NDkgMTc5LjIyNDQsLTMxOC40NDQzIiAvPjxwb2x5Z29uIGZpbGw9IiMwMDAwMDAiIHN0cm9rZT0iIzAwMDAwMCIgcG9pbnRzPSIxODIuNzI0NSwtMzE4LjMgMTc5LjIyNDQsLTMwOC4zIDE3NS43MjQ1LC0zMTguMyAxODIuNzI0NSwtMzE4LjMiPjwvcG9seWdvbj48L2c+PC9nPjwvc3ZnPg==)

### Constructors

#### Using characters

The simplest way of creating a `csquares` object, is by coercing other
objects with
[`as_csquares()`](https://pepijn-devries.github.io/csquares/reference/as_csquares.md).
The example below shows how to create a `csquares` object from a vector
of `characters`:

``` r

csquares_char <- as_csquares(c("1000", "3000", "5000", "7000"))
```

The resulting object will also inherit the `character` class.

#### Using data.frames

Perhaps a more useful format is a `data.frame`, as you can add data
associated with the spatial squares. You can cast the previous object to
a `data.frame` and it will automatically inherit the `csquares` class:

``` r

csquares_df <- as.data.frame(csquares_char)

class(csquares_df)
#> [1] "csquares"   "data.frame"
```

This means that you can apply all operations that you could apply to a
normal `data.frame`. This includes [tidyverse](https://tidyverse.org/)
operations as explained in more detail in then [Tidy
Operators](#tidy-ops) section. For example, you can add columns with
data:

``` r

library(dplyr)

csquares_df <-
  csquares_df |>
  mutate(dummy = 1:4)
```

You can also cast a plain `data.frame` to a csquares object. In that
case, your `data.frame` should already contain a column with c-squares
codes. All you have to do is specify which column this is:

``` r

orca_csq <- as_csquares(orca, csquares = "csquares")
```

#### Using Simple Features (sf)

Remember that c-squares encode geographic rectangles, so it makes sense
to include this spatial information in the `data.frame`. This is
achieved by coercing a `csquares` `data.frame` to a simple features
(`sf`) object. It too will automatically inherit the `csquares` class:

``` r

library(sf)
csquares_sf <- st_as_sf(csquares_df)
```

The object `csquares_sf` now has a column holding the c-squares codes
and a column containing the corresponding geometric features. Both
should represent the same spatial object. But be careful! Not all
methods are aware of this, so modifying the geometric column might break
this association.

#### Using Spatiotemporal Arrays (stars)

`csquares` objects inheriting from the `stars` are a little trickier.
This is because there are more constraints: You cannot include just any
c-squares at any location with varying resolutions. At the moment
`csquares` only support regular linear grids where each grid cell size
is the same as that of the associated c-squares. To create a `csquares`
`stars` object, you have to provide a bounding box and a resolution in
degrees:

``` r

library(stars)

csquares_stars <- new_csquares(csquares_sf, resolution = 10L)
```

Even though we use the `csquares_sf` object to create the grid, it
doesn’t include any of the columns from the `sf` object in the resulting
`stars` object. That is because only the bounding box of `csquares_sf`
is used to create `csquares_stars`. You can add information to the grid
by matching the c-squares codes:

``` r

## create an empty column:
csquares_stars[["dummy"]] <- NA
csquares_stars[["dummy"]] <-
  csquares_df[["dummy"]] [
    match(csquares_stars[["csquares"]], csquares_df[["csquares"]])
  ]
```

Or simply use
[`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html):

``` r

csquares_stars <-
  left_join(csquares_stars,
            data.frame(csquares = "1000", foo = "bar"),
            by = "csquares")
```

### Validation

When creating a `csquares` object with `as_csquares`, it is not allowed
to pass illegal codes, or codes with wildcards (see
`vignette("wildcards")`). It will throw an error. You could try to work
around this and create a fake `csquares` object by assigning the class
manually to an illegal code. However, if you test its validity you will
see that it is not going to fly:

``` r

## Let's create a fake csquares object with a code that is merely impossible:
fake_csquares <- "1099"
class(fake_csquares) <- "csquares"

## Of course this isn't valid
validate_csquares(fake_csquares)
#> [1] FALSE

## This one is:
validate_csquares(csquares_char)
#> [1] TRUE
```

Note that when inheriting from the `character` class, you can
[`?substr`](https://rdrr.io/r/base/substr.html) the code. But you have
to be careful, a substring is not automatically a valid c-squares code.

``` r

as_csquares("1500:225:372") |>
  substr(0, 11) |>
  validate_csquares()
#> [1] FALSE

as_csquares("1500:225:372") |>
  substr(0, 10) |>
  validate_csquares()
#> [1] TRUE
```

## Tidyverse Operators

`csquares` objects can inherit properties from different parents as
illustrated in the section [Constructors](#constructors). When a
`csquares` object inherits from the class
[`data.frame()`](https://rdrr.io/r/base/data.frame.html), you can apply
many [tidyverse](https://tidyverse.org/) operations while preserving the
`csquares` properties of the object. When you create a `csquares` object
from a [`character()`](https://rdrr.io/r/base/character.html), you
cannot use tidyverse operations as it doesn’t inherit the
[`data.frame()`](https://rdrr.io/r/base/data.frame.html) class. You can
check which ancestors your object has by calling
[`class()`](https://rdrr.io/r/base/class.html) as shown in the example
below.

``` r

## Required libraries
library(csquares)
library(dplyr)
library(sf)
library(ggplot2)

## create a simple csquares object:
char_csq <- as_csquares(c("1000", "3000"))

## This simple objects has "character" as parent class.
## So tidyverse is out of the question here.
class(char_csq)
#> [1] "csquares"   "character"  "vctrs_vctr"
```

So let’s start by creating a `csquares` object that does inherit from
the [`data.frame()`](https://rdrr.io/r/base/data.frame.html) class. It
will be used in examples shown in this vignette.

``` r

## create a csquares object with geometries:
orca_csq  <- orca |> as_csquares(csquares = "csquares")

## It inherits the class data.frame.
class(orca_csq)
#> [1] "csquares"   "data.frame"
```

All tidyverse (and base) methods implemented in the csquares package end
with the suffix `.csquares`. You should never call these functions
directly as this will likely produce errors. Instead, load the packages
that implement the generic method (e.g., `dplyr` for
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) and
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html);
`tidyr` for
[`pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html);
`sf` for
[`st_as_sf()`](https://pepijn-devries.github.io/csquares/reference/st_as_sf.md)
etc.). Then call the method without the `.csquares` suffix as shown in
the examples below. As you call the method on `csquares` objects, the
correct implementation of the generic method will be dispatched
automatically.

The example below shows how you can mutate a column in a `csquares`
object, then group by a specific column and summarise it. The c-squares
properties are grouped automatically. If the `csquares` object inherits
spatial features, the geometries are recalculated after summarising.

``` r

orca_sum <-
  orca_csq |>
## Add geometries to the object
  st_as_sf() |>
  ## use `mutate` to create a column that contains the csquares' quadrant
  mutate(quadrant = recode_values(
           substr(csquares |> as.character(), 1L, 1L),
           "1" ~ "NE", "3" ~ "SE", "5" ~ "SW", "7" ~ "NW")) |>
  ## grouping by the column with logical values and summarising
  ## will reduce the number of rows to 4 (one for each quadrant)
  group_by(quadrant) |>
  summarise(realms = sum(orcinus_orca), .groups = "keep")

load(system.file("world.rdata", package = "csquares"))

## Note that csquares are automatically concatted and
## geometries recalculated
ggplot(orca_sum) +
  geom_sf(aes(fill = realms)) +
  geom_sf_text(aes(label = quadrant)) +
  geom_sf(data = world, color = "#00000044") +
  coord_sf() +
  labs(title = "Realm count per quadrant", x = NULL, y = NULL)
```

![](csquares_files/figure-html/mutate-1.png)

Printing the summarised object shows that there are only two rows left.
One for each value in the grouped column.

``` r

orca_sum
#> Simple feature collection with 4 features and 3 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -180 ymin: -90 xmax: 180 ymax: 90
#> Geodetic CRS:  WGS 84
#> # A tibble: 4 × 4
#> # Groups:   quadrant [4]
#>   quadrant realms csquares                                                  geom
#> * <chr>     <int> <csquares>                                       <POLYGON [°]>
#> 1 NE            6 1004:1|1004:2|1004:4|1005:1|1005:2|… ((10 35, 5 35, 0 35, 0 4…
#> 2 NW          101 7000:1|7000:2|7001:1|7001:2|7001:3|… ((-180 10, -180 15, -180…
#> 3 SE           76 3000:1|3000:2|3000:3|3000:4|3001:1|… ((0 -55, 0 -50, 0 -45, 0…
#> 4 SW           26 5000:1|5000:2|5000:3|5000:4|5001:1|… ((-180 -85, -180 -80, -1…
```

### Join

Joining `csquares` objects is pretty straightforward and is only allowed
on objects that inherit from the `data.frame` class. An exception are
`csquares` objects that inherit from the `stars` class
([`stars::st_as_stars()`](https://r-spatial.github.io/stars/reference/st_as_stars.html)).
On those objects you are allowed to perform left joins, all other joins
are impossible. See also
[`?join`](https://pepijn-devries.github.io/csquares/reference/tidyjoins.md).

Below you see how you can simply join a `data.frame` to a `csquares`
object by the c-squares code.

``` r

df <- data.frame(foo = "bar", csquares = "3603:3")

left_join(orca_csq, df, by = "csquares") |> print(max = 30)
#>         csquares orcinus_orca  foo
#> 1  S60 E 30 (5°)        FALSE  bar
#> 2  S60 W 40 (5°)        FALSE <NA>
#> 3  N10 W 90 (5°)         TRUE <NA>
#> 4  N 0 W 40 (5°)        FALSE <NA>
#> 5  S10 W 70 (5°)         TRUE <NA>
#> 6  N 0 W100 (5°)         TRUE <NA>
#> 7  N40 E 30 (5°)        FALSE <NA>
#> 8  N 0 W100 (5°)         TRUE <NA>
#> 9  S 0 W 10 (5°)        FALSE <NA>
#> 10 S40 E130 (5°)         TRUE <NA>
#>  [ reached 'max' / getOption("max.print") -- omitted 2048 rows ]
right_join(orca_csq, df, by = "csquares")
#>        csquares orcinus_orca foo
#> 1 S60 E 30 (5°)        FALSE bar
```

You are also allowed to join a `csquares` object to another `csquares`
by another column that does not represent the c-squares codes:

``` r

csq <- data.frame(orcinus_orca = FALSE, csquares = "3603:3") |>
  as_csquares(csquares = "csquares")

left_join(orca_csq, csq, by = "orcinus_orca") |> print(max = 30)
#>       csquares.x orcinus_orca    csquares.y
#> 1  S60 E 30 (5°)        FALSE S60 E 30 (5°)
#> 2  S60 W 40 (5°)        FALSE S60 E 30 (5°)
#> 3  N10 W 90 (5°)         TRUE         empty
#> 4  N 0 W 40 (5°)        FALSE S60 E 30 (5°)
#> 5  S10 W 70 (5°)         TRUE         empty
#> 6  N 0 W100 (5°)         TRUE         empty
#> 7  N40 E 30 (5°)        FALSE S60 E 30 (5°)
#> 8  N 0 W100 (5°)         TRUE         empty
#> 9  S 0 W 10 (5°)        FALSE S60 E 30 (5°)
#> 10 S40 E130 (5°)         TRUE         empty
#>  [ reached 'max' / getOption("max.print") -- omitted 2048 rows ]
```

Note that the resulting `csquares` object has two columns with c-squares
codes. Only the column from the left-hand table in the join is used for
further operations. However, you should wonder if this join is
meaningful when mismatching c-squares codes are the result.

### Further reading

For some additional `csquares` specific examples check out
[`?tidyverse`](https://pepijn-devries.github.io/csquares/reference/tidyverse.md)
and
[`?join`](https://pepijn-devries.github.io/csquares/reference/tidyjoins.md).
For extensive documentation on tidy operations, consult the [tidyverse
website](https://tidyverse.org/).
