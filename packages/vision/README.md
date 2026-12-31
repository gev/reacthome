# reacthome-vision

This Haskell package exports Glue scenes as SVG and GLB. The `equipment` link points to `../../../korolab-equipment/glue`. Cabal discovers the package through `packages/*/*.cabal`.

## Export the catalog

Run the following command from the root of `reacthome`.

```sh
./export.sh
```

The script runs `vision-export` once for all 24 entries in `equipment/catalog.glue`. Each entry in `models` provides a name and a solid. The exporter checks for duplicate filenames and path separators before writing anything. It trims and lowercases each name, preserving internal spaces. DIM12 yields `tmp/dim12.svg` and `tmp/dim12.glb`.

The Flutter gallery and batch export use the same geometry, names and order. Flutter selects a palette for the current theme. Batch export uses the defaults in `catalog.models`, with black switch and outlet faces, ivory Glass button lighting and white AT light strips.

`packages/vision/export.sh` points to the same script. Haskell generates SVG directly. GLB export and the integration tests require `rsvg-convert` from librsvg on your PATH.

## Cabal commands

Run these commands from the repository root to export the catalog, export one model or run the tests.

```sh
cabal run vision-export -- --all packages/vision/equipment tmp
cabal run vision-export -- packages/vision/equipment dins.dim12 dim12 tmp/dim12.svg
cabal test vision-test
```

Batch export accepts `--all ROOT OUTPUT_DIR`. Single-file export accepts `ROOT MODULE SYMBOL OUTPUT`. The output extension selects SVG or GLB.

## Implementation

`Vision.Glue` registers `vision.sections` and `vision.images` and evaluates the requested Glue module in memory. `Vision.Scene` defines extrusions, solids of revolution and placements. `Vision.Svg` projects faces onto the XY plane from +Z and sorts them by average depth. This assumes the faces can be ordered by that measure.

`Vision.Glb` triangulates concave end caps, reuses identical meshes and writes glTF 2.0 in meters. For `revolve-z`, it connects the rings with 96 sectors and interpolates normals around each ring. SVG uses exact circles for the same profile. The GLB exporter builds a texture from the same surface artwork used by SVG and embeds it as a single PNG. Export the model again after changing its labels.

## Geometry and artwork

For rectangular `extrude-x` profiles, `:radius-z` rounds the vertical edges. The SVG projection clips the artwork with a rounded rectangle. The GLB mesh uses eight segments per corner, with matching vertices on both caps and smooth normals across each curve.

On an `extrude-x` face, `edge-yz` accepts a `:relief` list of recessed contours. Each contour has a circular or polygonal `:outline`, a `:depth` in millimeters and a `:color`. The optional `:wall` color defaults to the face color of the contour. Use `:metallic true` for metal inserts. U runs along X from the left edge and V follows the profile edge. The same `:pitch` repeats the artwork and geometry.

Nested contours measure depth from the original surface. A smaller depth raises an insert within a recess. Keep sibling contours disjoint and inside their parent. On rounded boxes, use the straight part of a vertical side. The 3D mesh includes the walls and floors. Flat previews and SVG project the contours in order.

Use `extrude-z` for a solid with a shaped perimeter and through holes. Supply an XY `:outline`, a positive `:height` and a wall `:color`. Each entry in the optional `:holes` list, like the outline, can be a polygon or a circle such as `(:center (0 0) :radius 2)`. Keep each hole strictly inside the outline and separate from the others. Coordinates are in millimeters, with Y pointing up. The extrusion starts at Z = 0. The optional `:top` and `:bottom` colors default to the wall color. The top `:marking` starts at minimum X and maximum Y, with V pointing down. The underside `:bottom-marking` starts at minimum X and minimum Y, with V pointing up. U follows X on both faces.

For drawing and marking layers, use `#RRGGBB` or `#RRGGBBAA` with the alpha byte last. Translucent ink blends over the face color. Solids remain opaque.

For a rectangular extrusion, pair `:openings-z` with `:inside`. Each opening is a polygon in the top face's coordinates. The same pattern cuts through the opposite face. The inner assembly uses local coordinates and moves with the enclosure. SVG clips the inner assembly to the openings. GLB uses a double-sided alpha mask on the shell and reuses the meshes of repeated inner parts.

`vision.images` resolves JPEG and PNG assets by their paths relative to the Glue root. Use `:image (texture-asset "screens/home.jpg")` on an extrusion edge. The optional `:inset (left top right bottom)` values are in millimeters. SVG embeds the image bytes in a data URI. GLB includes the image in its texture atlas. Both exports center the image inside the specified rectangle and preserve its aspect ratio.

## Materials

For a polished metal finish, set `:metallic true` on `revolve-z`. Flutter shades the cap and rim as the camera moves. GLB uses a metallic material with low roughness. The flat projection keeps the original colors.

Set `:material "glass"` on an `edge-yz` of an `extrude-x` profile for a polished face. The default is `"matte"`. Flutter computes the highlight from the light direction, surface normal and camera position. GLB assigns a low roughness to the glass face. SVG and flat previews contain only the original artwork.

Use `:material "anodized-aluminum"` for a colored finish or `:material "aluminum"` for exposed metal. The parameter that selects a finish depends on the surface.

| Surface | Parameter | Applies to |
| --- | --- | --- |
| `edge-yz` | `:material` | The outgoing face of `extrude-x` or band of `revolve-z`. The last band closes the front disc. |
| `extrude-x` | `:end-material` | Both end caps and rounded corners |
| `extrude-z` | `:material` | Both caps and all walls, including the walls of holes |
| `extrude-z` | `:top-material` | The upper cap only, independent of the `:top` color |
| Relief contour | `:material`, `:wall-material` | The floor and an optional override for the walls |

The `"plastic"`, `"copper"` and `"steel"` finishes also work on nested contours. For a recessed copper contact in a plastic housing, use `:material "copper" :wall-material "plastic"`. The walls inherit the floor material if you omit `:wall-material`. Flutter and GLB use the same metallic and roughness factors. Flat previews and SVG preserve the declared colors.

## Tests

The tests compare each catalog entry with its direct import. They check bounds, terminal placement, orientation, contact counts, markings and the structure of the exported GLB.
