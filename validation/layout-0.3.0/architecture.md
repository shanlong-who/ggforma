# Composition internals in ggforma 0.3.0

## From inputs to a drawing

1. `align_forma()` sizes single panels in physical slots. The panel mode of
   `ggplus()` waits for Grid to allocate space and deducts the requested
   gaps. Both use `alignment_inputs()` and the same panel solver.
2. `forma_adapter()` wraps an original input in an internal S3 object.
   Preparation runs before sizing. Each measurement opens a fresh scratch
   device and uses a viewport of exactly the requested size. Only the final
   measurement needs to retain the drawing for flexible panels.
3. A measurement supplies four finite edges in millimetres, in left, right,
   bottom, top order. A fixed table can initially supply the aspect ratio,
   insets and table instead. The shared validator checks measurements and
   capture results before the solver uses them.
4. The solver intersects the relevant panel intervals within each group.
   It adjusts drawing sizes up to twelve times and places the final
   capture by offset. The supported fixed-aspect pair fits the constrained
   panel analytically and adjusts its flexible neighbour. Preserve the
   padding when converting both positions back to slot coordinates.
5. A fixed slot checks its actual allocation at draw time. An adaptive grid
   repeats sizing for each placement. Only successfully prepared inputs
   persist in that grid. A failed Base callback can be retried without
   repeating earlier successful recordings.
6. A checked export builds the composition on the target device, draws
   once, closes the device, checks the temporary file and finishes the
   optional report before renaming. The file stays in the destination
   directory throughout the operation. The default rejects existing paths.

## Physical bounds

Check both axes before fitting and after positioning each flexible
panel, even for one-axis alignment. Reject an overrun above 0.001 mm
in an exact-sized slot. Outer cell allocation allows 0.1 mm for device
rounding. Neither limit depends on the requested alignment tolerance.
Check stored plans again at placement when geometry is available.

The supported fixed table has full respect and a single flexible row
and column for the panel. Resolve the actual tracks again at the fitted
size. A different track arrangement needs cell layout. These checks
apply to managed data panels and do not inspect arbitrary annotations.

## Internal methods

| Input | Measurement | Final drawing |
| --- | --- | --- |
| Base formula, function or recording | Locate one echoed panel | Capture the replay from the canvas |
| Lattice trellis | Locate the single filling panel | Capture the measured trellis |
| ggplot2 or gtable | Probe the panel track or extract fixed constraints | Place the table |
| Grid with specified insets | Subtract insets from slot dimensions | Place the supplied grob |
| Assembled composition | Inspect managed placements during the checked draw | Build through patchwork |

The private generics are `adapter_capabilities()`, `adapter_prepare()`,
`adapter_measure()` and `adapter_render()`. Add contract tests for each
new input, including a failed preparation, repeated use, resizing, invalid
geometry and missing or ambiguous panels. New methods must avoid changing
the original plot class, the caller's device state or global options.

## Report lifetime

Each detailed draw creates a session and instruments a local copy of the
assembled tree. Each visit to a managed slot or grid reserves its own
entries. A repeated plot can therefore have several page positions. A
marker records completion after its child draws. A table probe can supply
actual panel coordinates. Other drawings use measured or supplied edges
projected from the placed slot. Coordinates start at the lower left.

Reports store values only. Join devices and solver results to the layout
using `occurrence_id` within one report. A group-local index or display
label cannot identify a placement on its own. An unambiguous diagnostic
can carry an occurrence ID. A failure before placement can have no ID.
Incomplete rows deliberately have missing page coordinates.

The default path bypasses detailed tree instrumentation. A detailed
draw visits managed children already present in the assembled tree,
including a native ggplot root. Page bounds enclose all four transformed
corners. The report cannot discover children created later by user code.
Diagnose missing metadata on old fixed slots and require a rebuild for
incompatible Base recordings before attempting any callback again.

Use only ggforma dimensions in diagnostic columns. Keep original device
condition classes for callers and preserve the primary error if report
assembly fails. A device that never opens has no measured dimensions.
Its empty device table still has the same columns.

## Boundaries

A report describes drawing geometry. It cannot establish that all glyphs,
marks or native plots are present. Keep independent file checks in the
validation suite. General facet matching, free scales, pagination and a
public extension registry remain outside the package interface.
