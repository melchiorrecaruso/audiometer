# LFM schema of TBGRAPlotter

The published properties below are frozen: names, order, types, defaults and
enumeration values are stored in the LFM files of the applications.
`tests/regression/plotstreaming` fails if they change. New properties may be
added with a default that keeps the behavior of existing files. Never change
a default: a property with the default value is not written, so existing files
would load the new one.

`TCustomBGRAPlot` and `TCustomBGRAPlotter` publish nothing: the properties of
the plotter are `protected` there. A specialized diagram derives from
`TCustomBGRAPlotter`, publishes (or makes `public`) only what defines it, and
sets the rest in code:

```pascal
TMyDiagram = class(TCustomBGRAPlotter)
published
  property Title;
  property Sides: integer read FSides write SetSides default 3;
end;
```

Source compatibility: the LFM files do not change, but code that reaches these
properties through a variable of type `TCustomBGRAPlot` or
`TCustomBGRAPlotter` no longer compiles. Declare it as `TBGRAPlotter`, or
publish the properties in a class of your own.

Every LCL control also publishes, unavoidably, the properties of `TComponent`
and `TControl` (`Name`, `Tag`, `Left`, `Top`, `Width`, `Height`, `Cursor`,
`Hint`, `AnchorSide*`, `Help*`).

Notes on streaming:

- "always stored": written even with the initial value (a zero limit too).
- "conditional": fonts only if `ParentFont` is False, `LabelFormat` only if
  changed, `Shapes` only if not empty; the LCL ones follow the LCL rules.
- `TBCColor` writes `Color` (`'#RRGGBBAA'`) and `KindName`, always, except in
  an inherited form when equal to the ancestor.
- An empty string is not written: `Ticks.LabelFormat` and
  `TextStyle.Font.Name` cannot be stored empty.
- Custom scale functions are not stored (`Viewport.SetCustomScale`).

## LCL properties published by TBGRAPlotter

`Align`, `Anchors`, `BorderSpacing`, `Constraints`, `ParentShowHint`, `Color`, `Font`, `ParentColor`, `ParentFont`, `PopupMenu`, `ShowHint`, `Visible`, `Enabled`.

## Events

| Event | Type |
| --- | --- |
| `OnClick` | `TNotifyEvent` |
| `OnDblClick` | `TNotifyEvent` |
| `OnMouseDown` | `TMouseEvent` |
| `OnMouseMove` | `TMouseMoveEvent` |
| `OnMouseUp` | `TMouseEvent` |
| `OnMouseEnter` | `TNotifyEvent` |
| `OnMouseLeave` | `TNotifyEvent` |
| `OnMouseWheel` | `TMouseWheelEvent` |
| `OnResize` | `TNotifyEvent` |
| `OnShapeClick` | `TBGRAPlotShapeClickEvent` |
| `OnDrawPlot` | `TBGRAPlotDrawEvent` |
| `OnDrawOverlay` | `TBGRAPlotDrawEvent` |
| `OnRenderError` | `TBGRAPlotRenderErrorEvent` |
| `OnViewportChanged` | `TNotifyEvent` |
| `OnCursorMove` | `TBGRAPlotCursorEvent` |
| `OnWorldMouseMove` | `TBGRAPlotMouseEvent` |

## Plotter

| Property | Type | Default | Stored |
| --- | --- | --- | --- |
| `Border` | `TBGRAPlotBorder` |  |  |
| `Border.Size` | `LongInt` | `10` |  |
| `Border.Radius` | `Single` | `0` |  |
| `Interaction` | `TBGRAPlotInteraction` |  |  |
| `Interaction.Enabled` | `Boolean` | `True` |  |
| `Interaction.AllowZoom` | `Boolean` | `True` |  |
| `Interaction.AllowPan` | `Boolean` | `True` |  |
| `Interaction.LimitToHome` | `Boolean` | `True` |  |
| `Interaction.Crosshair` | `Boolean` | `False` |  |
| `Interaction.ShowValueOnClick` | `Boolean` | `True` |  |
| `Viewport` | `TBGRAPlotView` |  |  |
| `Viewport.XMin` | `Double` | always stored |  |
| `Viewport.YMin` | `Double` | always stored |  |
| `Viewport.XMax` | `Double` | always stored |  |
| `Viewport.YMax` | `Double` | always stored |  |
| `Viewport.X2Min` | `Double` | always stored |  |
| `Viewport.Y2Min` | `Double` | always stored |  |
| `Viewport.X2Max` | `Double` | always stored |  |
| `Viewport.Y2Max` | `Double` | always stored |  |
| `Viewport.Aspect` | `TBGRAPlotAspect` | `paFree` |  |
| `Shapes` | `TBGRAPlotShapes` |  | conditional |
| `ValueTip` | `TBGRAPlotValueTip` |  |  |
| `ValueTip.Color` | `TBCColor` |  |  |
| `ValueTip.BorderColor` | `TBCColor` |  |  |
| `ValueTip.TextColor` | `TBCColor` |  |  |
| `ValueTip.Padding` | `Single` | `4` |  |
| `ValueTip.Radius` | `Single` | `3` |  |
| `ValueTip.BorderWidth` | `Single` | `1` |  |
| `ValueTip.Offset` | `Single` | `8` |  |
| `ValueTip.Marker` | `TBGRAPlotValueTipMarker` |  |  |
| `ValueTip.Marker.Color` | `TBCColor` |  |  |
| `ValueTip.Marker.BorderColor` | `TBCColor` |  |  |
| `ValueTip.Marker.Size` | `Single` | `8` |  |
| `ValueTip.Marker.BorderWidth` | `Single` | `1.5` |  |
| `ValueTip.Font` | `TFont` |  | conditional |
| `ValueTip.ParentFont` | `Boolean` | `True` |  |
| `Title` | `TBGRAPlotTitle` |  |  |
| `Title.Text` | `AnsiString` |  |  |
| `Title.Alignment` | `TAlignment` | `taCenter` |  |
| `Title.Font` | `TFont` |  | conditional |
| `Title.ParentFont` | `Boolean` | `True` |  |
| `Legend` | `TBGRAPlotLegend` |  |  |
| `Legend.Visible` | `Boolean` | `True` |  |
| `Legend.Position` | `TBCAlignment` | `bcaRightTop` |  |
| `Legend.Color` | `TBCColor` |  |  |
| `Legend.BorderColor` | `TBCColor` |  |  |
| `Legend.Font` | `TFont` |  | conditional |
| `Legend.ParentFont` | `Boolean` | `True` |  |
| `PlotColor` | `TBCColor` |  |  |
| `PlotMargin` | `LongInt` | `2` |  |
| `PrimaryAxes` | `TBGRAPlotPrimaryAxes` |  |  |
| `SecondaryAxes` | `TBGRAPlotSecondaryAxes` |  |  |

## PrimaryAxes and SecondaryAxes

Same properties; defaults of the primary axes. In `SecondaryAxes`, `X.Visible`,
`Y.Visible`, `X.GridVisible` and `Y.GridVisible` default to `False`.

| Property | Type | Default | Stored |
| --- | --- | --- | --- |
| `Font` | `TFont` |  | conditional |
| `ParentFont` | `Boolean` | `True` |  |
| `Line` | `TBGRAPlotAxisLine` |  |  |
| `Line.Color` | `TBCColor` |  |  |
| `Line.Width` | `Single` | `1` |  |
| `Line.Style` | `TFPPenStyle` | `psSolid` |  |
| `Line.TickLength` | `Single` | `4` |  |
| `Grid` | `TBGRAPlotGrid` |  |  |
| `Grid.Color` | `TBCColor` |  |  |
| `Grid.MinorColor` | `TBCColor` |  |  |
| `Grid.Width` | `Single` | `1` |  |
| `Grid.Style` | `TFPPenStyle` | `psSolid` |  |
| `TitleColor` | `TBCColor` |  |  |
| `X` | `TBGRAPlotXAxis` |  |  |
| `X.Visible` | `Boolean` | `True` |  |
| `X.Ticks` | `TBGRAPlotAxisTicks` |  |  |
| `X.Ticks.Count` | `LongInt` | `6` |  |
| `X.Ticks.Interval` | `Double` | `0` |  |
| `X.Ticks.IntegerOnly` | `Boolean` | `False` |  |
| `X.Ticks.LabelFormat` | `AnsiString` |  | conditional |
| `X.Ticks.TimeLabels` | `Boolean` | `False` |  |
| `X.Constraints` | `TBGRAPlotAxisConstraints` |  |  |
| `X.Constraints.Min` | `Double` | `0` |  |
| `X.Constraints.Max` | `Double` | `0` |  |
| `X.Constraints.UseMin` | `Boolean` | `False` |  |
| `X.Constraints.UseMax` | `Boolean` | `False` |  |
| `X.Scale` | `TBGRAPlotScaleKind` | `psLinear` |  |
| `X.Inverted` | `Boolean` | `False` |  |
| `X.GridVisible` | `Boolean` | `True` |  |
| `X.MinorGridVisible` | `Boolean` | `False` |  |
| `X.Title` | `TBGRAPlotXAxisTitle` |  |  |
| `X.Title.Text` | `AnsiString` |  |  |
| `X.Title.Units` | `AnsiString` |  |  |
| `X.Title.Orientation` | `TBGRAPlotCaptionOrientation` | `pcoHorizontal` |  |
| `X.Title.Alignment` | `TAlignment` | `taCenter` |  |
| `Y` | `TBGRAPlotYAxis` |  |  |
| `Y.Visible` | `Boolean` | `True` |  |
| `Y.Ticks` | `TBGRAPlotAxisTicks` |  |  |
| `Y.Ticks.Count` | `LongInt` | `6` |  |
| `Y.Ticks.Interval` | `Double` | `0` |  |
| `Y.Ticks.IntegerOnly` | `Boolean` | `False` |  |
| `Y.Ticks.LabelFormat` | `AnsiString` |  | conditional |
| `Y.Ticks.TimeLabels` | `Boolean` | `False` |  |
| `Y.Constraints` | `TBGRAPlotAxisConstraints` |  |  |
| `Y.Constraints.Min` | `Double` | `0` |  |
| `Y.Constraints.Max` | `Double` | `0` |  |
| `Y.Constraints.UseMin` | `Boolean` | `False` |  |
| `Y.Constraints.UseMax` | `Boolean` | `False` |  |
| `Y.Scale` | `TBGRAPlotScaleKind` | `psLinear` |  |
| `Y.Inverted` | `Boolean` | `False` |  |
| `Y.GridVisible` | `Boolean` | `True` |  |
| `Y.MinorGridVisible` | `Boolean` | `False` |  |
| `Y.Title` | `TBGRAPlotYAxisTitle` |  |  |
| `Y.Title.Text` | `AnsiString` |  |  |
| `Y.Title.Units` | `AnsiString` |  |  |
| `Y.Title.Orientation` | `TBGRAPlotCaptionOrientation` | `pcoVertical` |  |
| `Y.Title.Alignment` | `TTextLayout` | `tlCenter` |  |

## Items of Shapes

| Property | Type | Default | Stored |
| --- | --- | --- | --- |
| `Kind` | `TBGRAPlotShapeKind` | always stored |  |
| `Vertices` | `TBGRAPlotVertices` |  |  |
| `Vertices[].X` | `Double` | `0` |  |
| `Vertices[].Y` | `Double` | `0` |  |
| `Text` | `AnsiString` |  |  |
| `LegendText` | `AnsiString` |  |  |
| `Visible` | `Boolean` | `True` |  |
| `Selectable` | `Boolean` | `True` |  |
| `IncludeInAutoScale` | `Boolean` | `True` |  |
| `Layer` | `TBGRAPlotShapeLayer` | `slBackground` |  |
| `ZOrder` | `LongInt` | `0` |  |
| `XAxis` | `TBGRAPlotXAxisKind` | `xaPrimary` |  |
| `YAxis` | `TBGRAPlotYAxisKind` | `yaPrimary` |  |
| `Coordinates` | `TBGRAPlotCoordinates` | `pcData` |  |
| `Stroke` | `TBGRAPlotShapeStroke` |  |  |
| `Stroke.Color` | `TBCColor` |  |  |
| `Stroke.Width` | `Single` | `1` |  |
| `Stroke.Style` | `TFPPenStyle` | `psSolid` |  |
| `Fill` | `TBGRAPlotShapeFill` |  |  |
| `Fill.Visible` | `Boolean` | `False` |  |
| `Fill.Color` | `TBCColor` |  |  |
| `Fill.Style` | `TFPBrushStyle` | `bsSolid` |  |
| `Fill.BackgroundColor` | `TBCColor` |  |  |
| `Fill.PatternSize` | `Single` | `8` |  |
| `Fill.PatternWidth` | `Single` | `1` |  |
| `Marker` | `TBGRAPlotShapeMarker` |  |  |
| `Marker.Shape` | `TBGRAPlotMarker` | `pmCircle` |  |
| `Marker.Size` | `Single` | `5` |  |
| `Marker.OnVertices` | `Boolean` | `False` |  |
| `Arrows` | `TBGRAPlotShapeArrows` |  |  |
| `Arrows.AtStart` | `TBGRAPlotArrow` | `paNone` |  |
| `Arrows.AtEnd` | `TBGRAPlotArrow` | `paNone` |  |
| `Arrows.Size` | `Single` | `10` |  |
| `TextStyle` | `TBGRAPlotShapeTextStyle` |  |  |
| `TextStyle.Alignment` | `TAlignment` | `taLeftJustify` |  |
| `TextStyle.Layout` | `TTextLayout` | `tlTop` |  |
| `TextStyle.OffsetX` | `Single` | `0` |  |
| `TextStyle.OffsetY` | `Single` | `0` |  |
| `TextStyle.Rotation` | `Single` | `0` |  |
| `TextStyle.Font` | `TBGRAPlotShapeFont` |  |  |
| `TextStyle.Font.Name` | `AnsiString` |  | conditional |
| `TextStyle.Font.Height` | `Single` | `13` | conditional |
| `TextStyle.Font.Style` | `TFontStyles` | always stored | conditional |
| `TextStyle.ParentFont` | `Boolean` | `True` |  |
| `Geometry` | `TBGRAPlotShapeGeometry` |  |  |
| `Geometry.CornerRadius` | `Single` | `0` |  |
| `Geometry.ArcStart` | `Single` | `0` |  |
| `Geometry.ArcSweep` | `Single` | `90` |  |
| `Geometry.DimensionOffset` | `Single` | `20` |  |

## Enumerations

| Type | Values |
| --- | --- |
| `TBGRAPlotAspect` | `paFree`, `paEqual` |
| `TBGRAPlotShapeKind` | `shLine`, `shPolyline`, `shPolygon`, `shRectangle`, `shEllipse`, `shPoint`, `shText`, `shInfiniteLine`, `shArc`, `shBezier`, `shDimension` |
| `TBGRAPlotShapeLayer` | `slBackground`, `slForeground` |
| `TBGRAPlotXAxisKind` | `xaPrimary`, `xaSecondary` |
| `TBGRAPlotYAxisKind` | `yaPrimary`, `yaSecondary` |
| `TBGRAPlotCoordinates` | `pcData`, `pcPlotArea`, `pcControl` |
| `TBGRAPlotMarker` | `pmCircle`, `pmSquare`, `pmDiamond`, `pmTriangle`, `pmTriangleDown`, `pmCross`, `pmPlus`, `pmStar` |
| `TBGRAPlotArrow` | `paNone`, `paTriangle`, `paOpen`, `paBar`, `paTick` |
| `TBGRAPlotScaleKind` | `psLinear`, `psLog10`, `psLn`, `psDecibel`, `psDecibelPower`, `psReciprocal`, `psCustom` |
| `TBGRAPlotCaptionOrientation` | `pcoVertical`, `pcoHorizontal` |
