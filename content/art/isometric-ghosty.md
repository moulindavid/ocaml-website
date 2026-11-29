---
title: Isometric Ghosty
date: 2026-11-29
tags:
  - pixel
  - isometric
---

Ghosty was drawn facing the camera, for a flat 2D view. I wanted to see him in an isometric world, so here are some notes on how isometric pixel art works.

## The 2:1 line

Real isometric projection uses 30° lines. In pixel art, a 30° line looks messy because its steps are not regular (top line). Instead we use a 2:1 line: 2 pixels across, 1 pixel up, again and again (bottom line). It is about 26.5° and the steps are always clean.

<p style="text-align:center"><img src="/art/isometric-ghosty/iso_lines.gif" alt="A 30 degree line next to a 2:1 line" style="image-rendering:pixelated"></p>

## The tile

Everything is built from 2:1 lines. Four of them make a diamond, which is the floor tile. I used a 64x32 tile, so it is as wide as one Ghosty frame. Then you push the diamond down to get a block. The left and right sides get two different shades, so the light always comes from the same side.

<p style="text-align:center"><img src="/art/isometric-ghosty/iso_tile.gif" alt="A diamond tile drawn with 2:1 lines, then extruded into a block" style="image-rendering:pixelated"></p>

## Turning Ghosty

In isometric, the character can face 8 directions instead of left and right only. I drew 5 of them (front, the 3 views turning to the right, and back), then mirrored 3 of them to get the left side.

<p style="text-align:center"><img src="/art/isometric-ghosty/8_directions_no_movement.png" alt="Ghosty in 8 directions" style="image-rendering:pixelated"></p>

<p style="text-align:center"><img src="/art/isometric-ghosty/iso_ghosty_turn.gif" alt="Ghosty turning on a tile" style="image-rendering:pixelated"></p>

## Standing on the grid

Ghosty has no feet, only tentacles. The tips of the tentacles go on the center of the tile, and a small 2:1 shadow under him shows where he stands. Tiles and characters are drawn from back to front, so the closer ones overlap the farther ones.

<p style="text-align:center"><img src="/art/isometric-ghosty/iso_ghosty_grid.png" alt="Four Ghostys facing different directions on a 3x3 isometric grid" style="image-rendering:pixelated"></p>

The next step is to give each direction its own idle animation.
