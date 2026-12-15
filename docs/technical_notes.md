---
title: Technical notes
author: Your name here
date: 2026-12-01
---

(This doesn't have to be the structure you use, just some guidelines)

## Data

-OSM data often failed when trying to load in, especially when rendering notebook.
So, I loaded it in once and saved it to the repository and could call it without having to
access OSM network every time, saved as .rds, as suggested by ChatGPT

- Narrowed study area from Baltimore County + City to just Baltimore City to get a more detailed
view in maps

-OSM fishing locations were sparsely mapped in the study area so I shifted focus to swimming pools

-Distance to water data was calculated based on distance to Open Water classified pixels in the NCLD
data and to stream pixels of the Chesapeake Bay Hyper-res Hydrography data, all at 10m spatial 
resolution

-note OSM pools may be public or private, not perfect to describe public access

-note OSM is not comprehensive, so some features that truly exist may be missing from data

-Looked at swimming pools as raw counts per tract for choropleth mapping and categorization 
but also looked at pool per 1000 people in a tract

## Code

- spacing out lines of code within code blocks can improve readability

-In distance to water data, had to change GEOID to character in order to join using
tract from BaltoCoCity_Tracts

-used dplyr::mutate to create new fields

-tigris::tracts is reliable for reading in boundary files

-used labeller argument of facet to force chart titles/labels

-wanted to facet a series of demographic variable choropleths but could not get separate scales,
single, same scale did not work for all variables, learn how to do this

## Potential improvements / possible next steps

- expanding analysis to a larger study area, perhaps including the counties surrounding
Baltimore City

-Finding another source of swimming pool data, perhaps a government source of public pools or
using finer resolution land cover data to identify water

-Determine if pools are public or private to get a better understanding of access

-Represent the fact that most of Baltimore City's natural waterbodies are not suitable for all
kinds of recreation/use because of environmental hazards and health concerns

-Could incorporate waterfront parks into analysis

-Deeper analysis using pools per 1000 people as this is probably a better measure
of access than raw counts

## Other notes

-be sure to use help() to learn about packages and functions

-legend for categories not always necessary, especially when few categories

-keep continuity of colors for categories (i.e. swimming pool tract categories)

-I prefer charts with minimal ticks, background lines, etc.
