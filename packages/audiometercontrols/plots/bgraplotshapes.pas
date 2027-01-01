// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotShapes;

{$mode objfpc}{$H+}

interface

uses Classes, BGRAGraphics, BCColors, BGRAPlotTypes, BGRAPlotTransform, BGRAPlotCanvas;

type
  { shArc: part of the ellipse inscribed in the first two vertices, from
    Geometry.ArcStart for Geometry.ArcSweep degrees (counterclockwise in
    data coordinates).
    shBezier: cubic segments; vertices start, control, control, end,
    control, control, end... (3n+1).
    shDimension: dimension between the first two vertices, drawn
    Geometry.DimensionOffset pixels aside with its value (or Text). }
  TBGRAPlotShapeKind = (shLine, shPolyline, shPolygon, shRectangle,
    shEllipse, shPoint, shText, shInfiniteLine, shArc, shBezier, shDimension);

  TBGRAPlotShapeLayer = (slBackground, slForeground);

  TBGRAPlotVertex = class(TCollectionItem)
  private
    FX, FY: double;
    procedure SetX(V: double);
    procedure SetY(V: double);
  public
    procedure Assign(Source: TPersistent); override;
  published
    property X: double read FX write SetX;
    property Y: double read FY write SetY;
  end;

  TBGRAPlotVertices = class(TOwnedCollection)
  protected
    procedure Update(Item: TCollectionItem); override;
  public
    constructor Create(AOwner: TPersistent);
    procedure AddPoint(X, Y: double);
    function Points: TBGRAPlotPoints;
  end;

  TBGRAPlotShape = class;

  { Group of properties of a shape. The values live in the shape, so that
    drawing and hit testing read one place; a group only publishes them. }
  TBGRAPlotShapePart = class(TPersistent)
  private
    FShape: TBGRAPlotShape;
  protected
    function GetOwner: TPersistent; override;
    function GetMetric(AIndex: integer): single;
    procedure SetMetric(AIndex: integer; Value: single);
    function GetColor(AIndex: integer): TBCColor;
    procedure SetColor(AIndex: integer; V: TBCColor);
    { Copies the values of this group from ASource to the shape. }
    procedure CopyFrom(ASource: TBGRAPlotShape); virtual; abstract;
  public
    constructor Create(AShape: TBGRAPlotShape);
    procedure Assign(Source: TPersistent); override;
  end;

  { Outline of areas, lines and markers. Color with alpha; alpha 0 hides
    the stroke. Width in pixels at 96 DPI. }
  TBGRAPlotShapeStroke = class(TBGRAPlotShapePart)
  private
    function GetStyle: TPenStyle;
    procedure SetStyle(V: TPenStyle);
  protected
    procedure CopyFrom(ASource: TBGRAPlotShape); override;
  published
    property Color: TBCColor index 0 read GetColor write SetColor;
    property Width: single index 12 read GetMetric write SetMetric default 1;
    property Style: TPenStyle read GetStyle write SetStyle default psSolid;
  end;

  { Inside of polygons, rectangles, ellipses, markers and text boxes.
    Colors with alpha. Hatch patterns use BackgroundColor between the
    lines; PatternSize and PatternWidth in pixels at 96 DPI. }
  TBGRAPlotShapeFill = class(TBGRAPlotShapePart)
  private
    function GetVisible: boolean;
    procedure SetVisible(V: boolean);
    function GetStyle: TBrushStyle;
    procedure SetStyle(V: TBrushStyle);
  protected
    procedure CopyFrom(ASource: TBGRAPlotShape); override;
  published
    property Visible: boolean read GetVisible write SetVisible default False;
    property Color: TBCColor index 1 read GetColor write SetColor;
    property Style: TBrushStyle read GetStyle write SetStyle default bsSolid;
    property BackgroundColor: TBCColor index 2 read GetColor write SetColor;
    property PatternSize: single index 0 read GetMetric write SetMetric default 8;
    property PatternWidth: single index 1 read GetMetric write SetMetric default 1;
  end;

  { Marker of points and, with OnVertices, of the vertices of lines,
    polylines, polygons and Bezier curves (end points). Outline from Stroke,
    inside from Fill. Size in pixels at 96 DPI. }
  TBGRAPlotShapeMarker = class(TBGRAPlotShapePart)
  private
    function GetShapeKind: TBGRAPlotMarker;
    procedure SetShapeKind(V: TBGRAPlotMarker);
    function GetOnVertices: boolean;
    procedure SetOnVertices(V: boolean);
  protected
    procedure CopyFrom(ASource: TBGRAPlotShape); override;
  published
    property Shape: TBGRAPlotMarker read GetShapeKind write SetShapeKind default
      pmCircle;
    property Size: single index 6 read GetMetric write SetMetric default 5;
    property OnVertices: boolean read GetOnVertices write SetOnVertices default False;
  end;

  { Ends of lines, polylines, arcs, Bezier curves and dimensions. Size in
    pixels at 96 DPI. }
  TBGRAPlotShapeArrows = class(TBGRAPlotShapePart)
  private
    function GetArrow(AIndex: integer): TBGRAPlotArrow;
    procedure SetArrow(AIndex: integer; V: TBGRAPlotArrow);
  protected
    procedure CopyFrom(ASource: TBGRAPlotShape); override;
  published
    property AtStart: TBGRAPlotArrow index 0 read GetArrow write SetArrow default paNone;
    property AtEnd: TBGRAPlotArrow index 1 read GetArrow write SetArrow default paNone;
    property Size: single index 10 read GetMetric write SetMetric default 10;
  end;

  { Own font of texts and dimensions, used when TextStyle.ParentFont is
    False; setting it makes ParentFont False. Height in pixels at 96 DPI. }
  TBGRAPlotShapeFont = class(TBGRAPlotShapePart)
  private
    function GetName: string;
    procedure SetName(const V: string);
    function GetHeight: single;
    procedure SetHeight(V: single);
    function GetStyle: TFontStyles;
    procedure SetStyle(V: TFontStyles);
    function FontStored: boolean;
    function StyleStored: boolean;
  protected
    procedure CopyFrom(ASource: TBGRAPlotShape); override;
  published
    property Name: string read GetName write SetName stored FontStored;
    property Height: single read GetHeight write SetHeight stored FontStored default 13;
    property Style: TFontStyles read GetStyle write SetStyle stored StyleStored;
  end;

  { Layout of Text (shText and shDimension). Color from Stroke. Offsets in
    pixels at 96 DPI from the anchor, rotation in degrees. }
  TBGRAPlotShapeTextStyle = class(TBGRAPlotShapePart)
  private
    FFont: TBGRAPlotShapeFont;
    function GetAlignment: TAlignment;
    procedure SetAlignment(V: TAlignment);
    function GetLayout: TTextLayout;
    procedure SetLayout(V: TTextLayout);
    function GetParentFont: boolean;
    procedure SetParentFont(V: boolean);
    procedure SetFont(V: TBGRAPlotShapeFont);
  protected
    procedure CopyFrom(ASource: TBGRAPlotShape); override;
  public
    constructor Create(AShape: TBGRAPlotShape);
    destructor Destroy; override;
  published
    property Alignment: TAlignment read GetAlignment write SetAlignment default
      taLeftJustify;
    property Layout: TTextLayout read GetLayout write SetLayout default tlTop;
    property OffsetX: single index 2 read GetMetric write SetMetric default 0;
    property OffsetY: single index 3 read GetMetric write SetMetric default 0;
    property Rotation: single index 5 read GetMetric write SetMetric default 0;
    property Font: TBGRAPlotShapeFont read FFont write SetFont;
    { True: the plot font. }
    property ParentFont: boolean read GetParentFont write SetParentFont default True;
  end;

  { Parameters of some kinds: CornerRadius of rectangles (pixels at 96
    DPI); ArcStart and ArcSweep of arcs (degrees, counterclockwise, sweep
    within 360); DimensionOffset of dimensions (pixels at 96 DPI, positive
    on the left of first->second vertex). }
  TBGRAPlotShapeGeometry = class(TBGRAPlotShapePart)
  protected
    procedure CopyFrom(ASource: TBGRAPlotShape); override;
  published
    property CornerRadius: single index 7 read GetMetric write SetMetric default 0;
    property ArcStart: single index 8 read GetMetric write SetMetric default 0;
    property ArcSweep: single index 9 read GetMetric write SetMetric default 90;
    property DimensionOffset: single index 11 read GetMetric write SetMetric default 20;
  end;

  TBGRAPlotShape = class(TCollectionItem)
  private
    FVertices: TBGRAPlotVertices;
    FKind: TBGRAPlotShapeKind;
    FColors: array[0..2] of TBCColor; // stroke, fill, fill background
    FStrokeStyle: TPenStyle;
    FFillStyle: TBrushStyle;
    { Index: 0 pattern size, 1 pattern width, 2-3 text offset, 4 font
      height, 5 text rotation, 6 marker size, 7 corner radius, 8 arc start,
      9 arc sweep, 10 arrow size, 11 dimension offset, 12 stroke width. }
    FMetrics: array[0..12] of single;
    FStroke: TBGRAPlotShapeStroke;
    FFill: TBGRAPlotShapeFill;
    FMarkerPart: TBGRAPlotShapeMarker;
    FArrowsPart: TBGRAPlotShapeArrows;
    FTextStyle: TBGRAPlotShapeTextStyle;
    FGeometry: TBGRAPlotShapeGeometry;
    FMarker: TBGRAPlotMarker;
    FVertexMarkers: boolean;
    FArrows: array[0..1] of TBGRAPlotArrow; // start, end
    FTextFontName: string;
    FTextFontStyle: TFontStyles;
    FTextUsePlotFont: boolean;
    FTextAlignment: TAlignment;
    FTextLayout: TTextLayout;
    FLayer: TBGRAPlotShapeLayer;
    FXAxis: TBGRAPlotXAxisKind;
    FYAxis: TBGRAPlotYAxisKind;
    FCoordinates: TBGRAPlotCoordinates;
    FLegendText: string;
    FVisible, FFillVisible, FSelectable, FAutoScale: boolean;
    FZOrder: integer;
    FText: string;
    procedure SetVertices(V: TBGRAPlotVertices);
    procedure SetKind(V: TBGRAPlotShapeKind);
    procedure SetColor(AIndex: integer; V: TBCColor);
    function GetColor(AIndex: integer): TBCColor;
    procedure ColorChanged(Sender: TObject);
    procedure SetVisible(V: boolean);
    procedure SetAutoScale(Value: boolean);
    procedure SetFillVisible(V: boolean);
    procedure SetZOrder(V: integer);
    procedure SetText(const V: string);
    function GetMetric(AIndex: integer): single;
    procedure SetMetric(AIndex: integer; Value: single);
    procedure SetStrokeStyle(Value: TPenStyle);
    procedure SetFillStyle(Value: TBrushStyle);
    procedure SetTextFontName(const Value: string);
    procedure SetTextFontStyle(Value: TFontStyles);
    procedure SetTextUsePlotFont(Value: boolean);
    procedure SetTextAlignment(Value: TAlignment);
    procedure SetTextLayout(Value: TTextLayout);
    procedure SetLayer(Value: TBGRAPlotShapeLayer);
    procedure SetXAxis(Value: TBGRAPlotXAxisKind);
    procedure SetYAxis(Value: TBGRAPlotYAxisKind);
    procedure SetMarker(Value: TBGRAPlotMarker);
    procedure SetCoordinates(Value: TBGRAPlotCoordinates);
    procedure SetLegendText(const Value: string);
    procedure SetVertexMarkers(Value: boolean);
    function GetArrow(AIndex: integer): TBGRAPlotArrow;
    procedure SetArrow(AIndex: integer; Value: TBGRAPlotArrow);
    procedure SetStroke(V: TBGRAPlotShapeStroke);
    procedure SetFill(V: TBGRAPlotShapeFill);
    procedure SetMarkerPart(V: TBGRAPlotShapeMarker);
    procedure SetArrowsPart(V: TBGRAPlotShapeArrows);
    procedure SetTextStyle(V: TBGRAPlotShapeTextStyle);
    procedure SetGeometry(V: TBGRAPlotShapeGeometry);
    { Screen geometry of a dimension: extension lines A1-A2 and B1-B2,
      dimension line DA-DB, outward unit normal N. False if degenerate. }
    function DimensionGeometry(const T: TBGRAPlotTransform; AScale: double;
      out A1, A2, B1, B2, DA, DB, N: TBGRAPlotPoint): boolean;
    procedure DrawDimension(ACanvas: TBGRAPlotCanvas; AScale: double);
    function Above(Other: TBGRAPlotShape): boolean;
  public
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    procedure AddPoint(X, Y: double);
    procedure Draw(ACanvas: TBGRAPlotCanvas; AScale: double);
    function Bounds(out B: TBGRAPlotBounds): boolean;
    { The line in data coordinates: vertices of lines and polylines,
      samples of arcs and Bezier curves; empty for other kinds. }
    function Path: TBGRAPlotPoints;
    { Text of a dimension: Text, or the distance of its two points. }
    function DimensionText: string;
    function HitTest(const P: TBGRAPlotPoint; Tolerance: double): boolean;
    function HitTestPixels(const Transform: TBGRAPlotTransform;
      const Pixel: TBGRAPlotPoint; TolerancePixels: double;
      AScale: double = 1): boolean;
  published
    property Kind: TBGRAPlotShapeKind read FKind write SetKind;
    property Vertices: TBGRAPlotVertices read FVertices write SetVertices;
    { Content of shText and shDimension (empty: the measured distance). }
    property Text: string read FText write SetText;
    { Label in the plot legend; empty: not listed. }
    property LegendText: string read FLegendText write SetLegendText;
    property Visible: boolean read FVisible write SetVisible default True;
    { False: no value tip and no OnShapeClick. }
    property Selectable: boolean read FSelectable write FSelectable default True;
    property IncludeInAutoScale: boolean read FAutoScale write SetAutoScale default True;
    property Layer: TBGRAPlotShapeLayer read FLayer write SetLayer default slBackground;
    property ZOrder: integer read FZOrder write SetZOrder default 0;
    { X coordinates on the primary (bottom) or secondary (top) axis. }
    property XAxis: TBGRAPlotXAxisKind read FXAxis write SetXAxis default xaPrimary;
    { Y coordinates on the primary (left) or secondary (right) axis. }
    property YAxis: TBGRAPlotYAxisKind read FYAxis write SetYAxis default yaPrimary;
    { pcPlotArea, pcControl: vertices are fractions 0..1 (X from the left,
      Y from the bottom) of the plot area or of the control, for notes that
      stay in place while zooming; excluded from AutoScale and from the
      value tip. A text with Fill.Visible gets a box. }
    property Coordinates: TBGRAPlotCoordinates
      read FCoordinates write SetCoordinates default pcData;
    property Stroke: TBGRAPlotShapeStroke read FStroke write SetStroke;
    property Fill: TBGRAPlotShapeFill read FFill write SetFill;
    property Marker: TBGRAPlotShapeMarker read FMarkerPart write SetMarkerPart;
    property Arrows: TBGRAPlotShapeArrows read FArrowsPart write SetArrowsPart;
    property TextStyle: TBGRAPlotShapeTextStyle read FTextStyle write SetTextStyle;
    property Geometry: TBGRAPlotShapeGeometry read FGeometry write SetGeometry;
  end;

  TBGRAPlotShapes = class(TOwnedCollection)
  private
    FOnChange: TNotifyEvent;
    function GetItem(AIndex: integer): TBGRAPlotShape;
    procedure DrawOrdered(ACanvas: TBGRAPlotCanvas; AScale: double;
      FilterLayer: boolean; ALayer: TBGRAPlotShapeLayer);
  protected
    procedure Update(Item: TCollectionItem); override;
  public
    constructor Create(AOwner: TPersistent);
    function Add(AKind: TBGRAPlotShapeKind): TBGRAPlotShape;
    function AddLine(X1, Y1, X2, Y2: double): TBGRAPlotShape; overload;
    function AddLine(const S: TBGRAPlotSegment): TBGRAPlotShape; overload;
    function AddInfiniteLine(X1, Y1, X2, Y2: double): TBGRAPlotShape;
    function AddPolygon(const Points: array of TBGRAPlotPoint): TBGRAPlotShape;
    function AddText(X, Y: double; const Text: string): TBGRAPlotShape;
    { Arc of the ellipse centered at (CX, CY); angles in degrees. }
    function AddArc(CX, CY, RX, RY, StartDeg, SweepDeg: double): TBGRAPlotShape;
    { Cubic Bezier curve(s): 3n+1 points. }
    function AddBezier(const Points: array of TBGRAPlotPoint): TBGRAPlotShape;
    { Dimension with arrows at both ends; empty AText shows the distance. }
    function AddDimension(X1, Y1, X2, Y2: double; AOffset: single = 20;
      const AText: string = ''): TBGRAPlotShape;
    { Extent of the visible shapes included in AutoScale, whatever their
      axes. }
    function Bounds(out B: TBGRAPlotBounds): boolean; overload;
    function Bounds(out B: TBGRAPlotBounds;
      const ScaleX, ScaleY: TBGRAPlotScale): boolean; overload;
    { Range of the shapes on AAxis included in AutoScale; shapes outside the
      domain of their scales are ignored. }
    function Extent(AAxis: TBGRAPlotViewAxis; const AScales: TBGRAPlotScales;
      out ALo, AHi: double): boolean;
    function AddCircle(CX, CY, Radius: double): TBGRAPlotShape; overload;
    function AddCircle(const C: TBGRAPlotCircle): TBGRAPlotShape; overload;
    procedure Draw(ACanvas: TBGRAPlotCanvas; AScale: double);
    procedure DrawLayer(ACanvas: TBGRAPlotCanvas; AScale: double;
      ALayer: TBGRAPlotShapeLayer);
    function ShapeAt(const P: TBGRAPlotPoint; Tolerance: double): TBGRAPlotShape;
    function ShapeAtPixels(const Transform: TBGRAPlotTransform;
      const Pixel: TBGRAPlotPoint; TolerancePixels: double;
      AScale: double = 1): TBGRAPlotShape; overload;
    { Each shape is tested with the transform of its axes. }
    function ShapeAtPixels(const Transforms: TBGRAPlotTransformSet;
      const Pixel: TBGRAPlotPoint; TolerancePixels: double;
      AScale: double = 1): TBGRAPlotShape; overload;
    { Also shapes in plot area or control coordinates. }
    function ShapeAtPixels(const Frames: TBGRAPlotFrames;
      const Pixel: TBGRAPlotPoint; TolerancePixels: double;
      AScale: double = 1): TBGRAPlotShape; overload;
    property Items[AIndex: integer]: TBGRAPlotShape read GetItem; default;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

function PlotPointInPolygon(const P: TBGRAPlotPoint;
  const Points: array of TBGRAPlotPoint): boolean;
function PlotSegmentDistance(const P, A, B: TBGRAPlotPoint): double;

implementation

uses SysUtils, Math, BGRABitmapTypes, BGRAPlotMath;

function PlotSegmentDistance(const P, A, B: TBGRAPlotPoint): double;
begin
  Result := BGRAPlotMath.PlotSegmentDistance(P, A, B);
end;

function PlotPointInPolygon(const P: TBGRAPlotPoint;
  const Points: array of TBGRAPlotPoint): boolean;
begin
  Result := BGRAPlotMath.PlotPointInPolygon(P, Points);
end;

procedure TBGRAPlotVertex.SetX(V: double);
begin
  if not PlotFinite(V) then raise EBGRAPlotError.Create('Vertex must be finite');
  FX := V;
  Changed(False);
end;

procedure TBGRAPlotVertex.SetY(V: double);
begin
  if not PlotFinite(V) then raise EBGRAPlotError.Create('Vertex must be finite');
  FY := V;
  Changed(False);
end;

procedure TBGRAPlotVertex.Assign(Source: TPersistent);
begin
  if Source is TBGRAPlotVertex then
  begin
    FX := TBGRAPlotVertex(Source).FX;
    FY := TBGRAPlotVertex(Source).FY;
    Changed(False);
  end
  else
    inherited Assign(Source);
end;

constructor TBGRAPlotVertices.Create(AOwner: TPersistent);
begin
  inherited Create(AOwner, TBGRAPlotVertex);
end;

procedure TBGRAPlotVertices.Update(Item: TCollectionItem);
begin
  inherited Update(Item);
  if GetOwner is TBGRAPlotShape then TBGRAPlotShape(GetOwner).Changed(False);
end;

procedure TBGRAPlotVertices.AddPoint(X, Y: double);
var
  V: TBGRAPlotVertex;
begin
  if not PlotPointFinite(PlotPoint(X, Y)) then
    raise EBGRAPlotError.Create('Vertex must be finite');
  BeginUpdate;
  try
    V := TBGRAPlotVertex(Add);
    V.X := X;
    V.Y := Y;
  finally
    EndUpdate;
  end;
end;

function TBGRAPlotVertices.Points: TBGRAPlotPoints;
var
  I: integer;
begin
  Result := nil;
  SetLength(Result, Count);
  for I := 0 to Count - 1 do Result[I] :=
      PlotPoint(TBGRAPlotVertex(Items[I]).X, TBGRAPlotVertex(Items[I]).Y);
end;

{ TBGRAPlotShapePart }

const
  DefaultMetrics: array[0..12] of single =
    (8, 1, 0, 0, 13, 0, 5, 0, 0, 90, 10, 20, 1);
  DefaultFontName = 'default';

constructor TBGRAPlotShapePart.Create(AShape: TBGRAPlotShape);
begin
  inherited Create;
  FShape := AShape;
end;

function TBGRAPlotShapePart.GetOwner: TPersistent;
begin
  Result := FShape;
end;

procedure TBGRAPlotShapePart.Assign(Source: TPersistent);
begin
  if Source = Self then Exit;
  if (Source <> nil) and (Source.ClassType = ClassType) then
  begin
    CopyFrom(TBGRAPlotShapePart(Source).FShape);
    FShape.Changed(False);
  end
  else
    inherited Assign(Source);
end;

function TBGRAPlotShapePart.GetMetric(AIndex: integer): single;
begin
  Result := FShape.FMetrics[AIndex];
end;

procedure TBGRAPlotShapePart.SetMetric(AIndex: integer; Value: single);
begin
  FShape.SetMetric(AIndex, Value);
end;

function TBGRAPlotShapePart.GetColor(AIndex: integer): TBCColor;
begin
  Result := FShape.FColors[AIndex];
end;

procedure TBGRAPlotShapePart.SetColor(AIndex: integer; V: TBCColor);
begin
  FShape.FColors[AIndex].Assign(V);
end;

procedure CopyColor(Dest, Source: TBCColor; AOnChange: TNotifyEvent);
begin
  Dest.OnChange := nil;
  Dest.Assign(Source);
  Dest.OnChange := AOnChange;
end;

{ TBGRAPlotShapeStroke }

function TBGRAPlotShapeStroke.GetStyle: TPenStyle;
begin
  Result := FShape.FStrokeStyle;
end;

procedure TBGRAPlotShapeStroke.SetStyle(V: TPenStyle);
begin
  FShape.SetStrokeStyle(V);
end;

procedure TBGRAPlotShapeStroke.CopyFrom(ASource: TBGRAPlotShape);
begin
  CopyColor(FShape.FColors[0], ASource.FColors[0], @FShape.ColorChanged);
  FShape.FMetrics[12] := ASource.FMetrics[12];
  FShape.FStrokeStyle := ASource.FStrokeStyle;
end;

{ TBGRAPlotShapeFill }

function TBGRAPlotShapeFill.GetVisible: boolean;
begin
  Result := FShape.FFillVisible;
end;

procedure TBGRAPlotShapeFill.SetVisible(V: boolean);
begin
  FShape.SetFillVisible(V);
end;

function TBGRAPlotShapeFill.GetStyle: TBrushStyle;
begin
  Result := FShape.FFillStyle;
end;

procedure TBGRAPlotShapeFill.SetStyle(V: TBrushStyle);
begin
  FShape.SetFillStyle(V);
end;

procedure TBGRAPlotShapeFill.CopyFrom(ASource: TBGRAPlotShape);
begin
  CopyColor(FShape.FColors[1], ASource.FColors[1], @FShape.ColorChanged);
  CopyColor(FShape.FColors[2], ASource.FColors[2], @FShape.ColorChanged);
  FShape.FFillVisible := ASource.FFillVisible;
  FShape.FFillStyle := ASource.FFillStyle;
  FShape.FMetrics[0] := ASource.FMetrics[0];
  FShape.FMetrics[1] := ASource.FMetrics[1];
end;

{ TBGRAPlotShapeMarker }

function TBGRAPlotShapeMarker.GetShapeKind: TBGRAPlotMarker;
begin
  Result := FShape.FMarker;
end;

procedure TBGRAPlotShapeMarker.SetShapeKind(V: TBGRAPlotMarker);
begin
  FShape.SetMarker(V);
end;

function TBGRAPlotShapeMarker.GetOnVertices: boolean;
begin
  Result := FShape.FVertexMarkers;
end;

procedure TBGRAPlotShapeMarker.SetOnVertices(V: boolean);
begin
  FShape.SetVertexMarkers(V);
end;

procedure TBGRAPlotShapeMarker.CopyFrom(ASource: TBGRAPlotShape);
begin
  FShape.FMarker := ASource.FMarker;
  FShape.FVertexMarkers := ASource.FVertexMarkers;
  FShape.FMetrics[6] := ASource.FMetrics[6];
end;

{ TBGRAPlotShapeArrows }

function TBGRAPlotShapeArrows.GetArrow(AIndex: integer): TBGRAPlotArrow;
begin
  Result := FShape.FArrows[AIndex];
end;

procedure TBGRAPlotShapeArrows.SetArrow(AIndex: integer; V: TBGRAPlotArrow);
begin
  FShape.SetArrow(AIndex, V);
end;

procedure TBGRAPlotShapeArrows.CopyFrom(ASource: TBGRAPlotShape);
begin
  FShape.FArrows := ASource.FArrows;
  FShape.FMetrics[10] := ASource.FMetrics[10];
end;

{ TBGRAPlotShapeFont }

function TBGRAPlotShapeFont.GetName: string;
begin
  Result := FShape.FTextFontName;
end;

procedure TBGRAPlotShapeFont.SetName(const V: string);
begin
  FShape.SetTextFontName(V);
end;

function TBGRAPlotShapeFont.GetHeight: single;
begin
  Result := FShape.FMetrics[4];
end;

procedure TBGRAPlotShapeFont.SetHeight(V: single);
begin
  FShape.SetMetric(4, V);
end;

function TBGRAPlotShapeFont.GetStyle: TFontStyles;
begin
  Result := FShape.FTextFontStyle;
end;

procedure TBGRAPlotShapeFont.SetStyle(V: TFontStyles);
begin
  FShape.SetTextFontStyle(V);
end;

function TBGRAPlotShapeFont.FontStored: boolean;
begin
  Result := not FShape.FTextUsePlotFont;
end;

function TBGRAPlotShapeFont.StyleStored: boolean;
begin
  Result := not FShape.FTextUsePlotFont and (FShape.FTextFontStyle <> []);
end;

procedure TBGRAPlotShapeFont.CopyFrom(ASource: TBGRAPlotShape);
begin
  FShape.FTextFontName := ASource.FTextFontName;
  FShape.FTextFontStyle := ASource.FTextFontStyle;
  FShape.FMetrics[4] := ASource.FMetrics[4];
end;

{ TBGRAPlotShapeTextStyle }

constructor TBGRAPlotShapeTextStyle.Create(AShape: TBGRAPlotShape);
begin
  inherited Create(AShape);
  FFont := TBGRAPlotShapeFont.Create(AShape);
end;

destructor TBGRAPlotShapeTextStyle.Destroy;
begin
  FFont.Free;
  inherited Destroy;
end;

function TBGRAPlotShapeTextStyle.GetAlignment: TAlignment;
begin
  Result := FShape.FTextAlignment;
end;

procedure TBGRAPlotShapeTextStyle.SetAlignment(V: TAlignment);
begin
  FShape.SetTextAlignment(V);
end;

function TBGRAPlotShapeTextStyle.GetLayout: TTextLayout;
begin
  Result := FShape.FTextLayout;
end;

procedure TBGRAPlotShapeTextStyle.SetLayout(V: TTextLayout);
begin
  FShape.SetTextLayout(V);
end;

function TBGRAPlotShapeTextStyle.GetParentFont: boolean;
begin
  Result := FShape.FTextUsePlotFont;
end;

procedure TBGRAPlotShapeTextStyle.SetParentFont(V: boolean);
begin
  FShape.SetTextUsePlotFont(V);
end;

procedure TBGRAPlotShapeTextStyle.SetFont(V: TBGRAPlotShapeFont);
begin
  FFont.Assign(V);
end;

procedure TBGRAPlotShapeTextStyle.CopyFrom(ASource: TBGRAPlotShape);
begin
  FShape.FTextAlignment := ASource.FTextAlignment;
  FShape.FTextLayout := ASource.FTextLayout;
  FShape.FTextUsePlotFont := ASource.FTextUsePlotFont;
  FShape.FMetrics[2] := ASource.FMetrics[2];
  FShape.FMetrics[3] := ASource.FMetrics[3];
  FShape.FMetrics[5] := ASource.FMetrics[5];
  FFont.CopyFrom(ASource);
end;

{ TBGRAPlotShapeGeometry }

procedure TBGRAPlotShapeGeometry.CopyFrom(ASource: TBGRAPlotShape);
begin
  FShape.FMetrics[7] := ASource.FMetrics[7];
  FShape.FMetrics[8] := ASource.FMetrics[8];
  FShape.FMetrics[9] := ASource.FMetrics[9];
  FShape.FMetrics[11] := ASource.FMetrics[11];
end;

{ TBGRAPlotShape }

constructor TBGRAPlotShape.Create(ACollection: TCollection);
var
  I: integer;
begin
  inherited Create(ACollection);
  FVertices := TBGRAPlotVertices.Create(Self);
  FColors[0] := TBCColor.Create(clBlack, 255);
  FColors[1] := TBCColor.Create(TColor($00A0D0A0), 60);
  FColors[2] := TBCColor.Create(clBlack, 0);
  for I := 0 to High(FColors) do FColors[I].OnChange := @ColorChanged;
  FVisible := True;
  FSelectable := True;
  FAutoScale := True;
  FFillStyle := bsSolid;
  FMetrics := DefaultMetrics;
  FTextUsePlotFont := True;
  FTextFontName := DefaultFontName;
  FStroke := TBGRAPlotShapeStroke.Create(Self);
  FFill := TBGRAPlotShapeFill.Create(Self);
  FMarkerPart := TBGRAPlotShapeMarker.Create(Self);
  FArrowsPart := TBGRAPlotShapeArrows.Create(Self);
  FTextStyle := TBGRAPlotShapeTextStyle.Create(Self);
  FGeometry := TBGRAPlotShapeGeometry.Create(Self);
end;

destructor TBGRAPlotShape.Destroy;
var
  I: integer;
begin
  FGeometry.Free;
  FTextStyle.Free;
  FArrowsPart.Free;
  FMarkerPart.Free;
  FFill.Free;
  FStroke.Free;
  for I := 0 to High(FColors) do FColors[I].Free;
  FVertices.Free;
  inherited Destroy;
end;

procedure TBGRAPlotShape.Assign(Source: TPersistent);
var
  S: TBGRAPlotShape;
  I: integer;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotShape then
  begin
    S := TBGRAPlotShape(Source);
    FKind := S.FKind;
    for I := 0 to High(FColors) do
    begin
      FColors[I].OnChange := nil;
      FColors[I].Assign(S.FColors[I]);
      FColors[I].OnChange := @ColorChanged;
    end;
    FStrokeStyle := S.FStrokeStyle;
    FFillStyle := S.FFillStyle;
    FMetrics := S.FMetrics;
    FMarker := S.FMarker;
    FVertexMarkers := S.FVertexMarkers;
    FArrows := S.FArrows;
    FTextFontName := S.FTextFontName;
    FTextFontStyle := S.FTextFontStyle;
    FTextUsePlotFont := S.FTextUsePlotFont;
    FTextAlignment := S.FTextAlignment;
    FTextLayout := S.FTextLayout;
    FLayer := S.FLayer;
    FXAxis := S.FXAxis;
    FCoordinates := S.FCoordinates;
    FLegendText := S.FLegendText;
    FYAxis := S.FYAxis;
    FVisible := S.FVisible;
    FFillVisible := S.FFillVisible;
    FZOrder := S.FZOrder;
    FText := S.FText;
    FSelectable := S.FSelectable;
    FAutoScale := S.FAutoScale;
    FVertices.Assign(S.FVertices);
    Changed(False);
  end
  else
    inherited Assign(Source);
end;

procedure TBGRAPlotShape.SetVertices(V: TBGRAPlotVertices);
begin
  FVertices.Assign(V);
end;

procedure TBGRAPlotShape.SetKind(V: TBGRAPlotShapeKind);
begin
  FKind := V;
  Changed(False);
end;

function TBGRAPlotShape.GetColor(AIndex: integer): TBCColor;
begin
  Result := FColors[AIndex];
end;

procedure TBGRAPlotShape.SetColor(AIndex: integer; V: TBCColor);
begin
  FColors[AIndex].Assign(V);
end;

procedure TBGRAPlotShape.ColorChanged(Sender: TObject);
begin
  Changed(False);
end;

procedure TBGRAPlotShape.SetVisible(V: boolean);
begin
  FVisible := V;
  Changed(False);
end;

procedure TBGRAPlotShape.SetAutoScale(Value: boolean);
begin
  if FAutoScale = Value then Exit;
  FAutoScale := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetFillVisible(V: boolean);
begin
  FFillVisible := V;
  Changed(False);
end;

procedure TBGRAPlotShape.SetZOrder(V: integer);
begin
  FZOrder := V;
  Changed(False);
end;

procedure TBGRAPlotShape.SetText(const V: string);
begin
  FText := V;
  Changed(False);
end;

function TBGRAPlotShape.GetMetric(AIndex: integer): single;
begin
  Result := FMetrics[AIndex];
end;

procedure TBGRAPlotShape.SetMetric(AIndex: integer; Value: single);
begin
  if not PlotFinite(Value) or ((AIndex in [0, 1]) and
    ((Value <= 0) or (Value > 2048))) or ((AIndex in [2, 3]) and
    (Abs(Value) > 1000000)) or ((AIndex = 4) and ((Value <= 0) or (Value > 10000))) or
    ((AIndex = 6) and ((Value <= 0) or (Value > 1000000))) or
    ((AIndex = 7) and ((Value < 0) or (Value > 1000000))) or
    ((AIndex in [8, 11]) and (Abs(Value) > 1000000)) or
    ((AIndex = 9) and (Abs(Value) > 360)) or ((AIndex = 10) and
    ((Value <= 0) or (Value > 10000))) or ((AIndex = 12) and
    ((Value < 0) or (Value > 10000))) then
    raise EBGRAPlotError.Create('Invalid shape style dimension');
  if (FMetrics[AIndex] = Value) and not ((AIndex = 4) and FTextUsePlotFont) then Exit;
  FMetrics[AIndex] := Value;
  if AIndex = 4 then FTextUsePlotFont := False; // font height
  Changed(False);
end;

procedure TBGRAPlotShape.SetStrokeStyle(Value: TPenStyle);
begin
  if FStrokeStyle = Value then Exit;
  FStrokeStyle := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetFillStyle(Value: TBrushStyle);
begin
  if FFillStyle = Value then Exit;
  FFillStyle := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetTextFontName(const Value: string);
begin
  if (FTextFontName = Value) and not FTextUsePlotFont then Exit;
  FTextFontName := Value;
  FTextUsePlotFont := False;
  Changed(False);
end;

procedure TBGRAPlotShape.SetTextFontStyle(Value: TFontStyles);
begin
  if (FTextFontStyle = Value) and not FTextUsePlotFont then Exit;
  FTextFontStyle := Value;
  FTextUsePlotFont := False;
  Changed(False);
end;

procedure TBGRAPlotShape.SetTextUsePlotFont(Value: boolean);
begin
  if FTextUsePlotFont = Value then Exit;
  FTextUsePlotFont := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetTextAlignment(Value: TAlignment);
begin
  if FTextAlignment = Value then Exit;
  FTextAlignment := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetTextLayout(Value: TTextLayout);
begin
  if FTextLayout = Value then Exit;
  FTextLayout := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetLayer(Value: TBGRAPlotShapeLayer);
begin
  if FLayer = Value then Exit;
  FLayer := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetCoordinates(Value: TBGRAPlotCoordinates);
begin
  if FCoordinates = Value then Exit;
  FCoordinates := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetLegendText(const Value: string);
begin
  if FLegendText = Value then Exit;
  FLegendText := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetMarker(Value: TBGRAPlotMarker);
begin
  if FMarker = Value then Exit;
  FMarker := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetVertexMarkers(Value: boolean);
begin
  if FVertexMarkers = Value then Exit;
  FVertexMarkers := Value;
  Changed(False);
end;

function TBGRAPlotShape.GetArrow(AIndex: integer): TBGRAPlotArrow;
begin
  Result := FArrows[AIndex];
end;

procedure TBGRAPlotShape.SetArrow(AIndex: integer; Value: TBGRAPlotArrow);
begin
  if FArrows[AIndex] = Value then Exit;
  FArrows[AIndex] := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetStroke(V: TBGRAPlotShapeStroke);
begin
  FStroke.Assign(V);
end;

procedure TBGRAPlotShape.SetFill(V: TBGRAPlotShapeFill);
begin
  FFill.Assign(V);
end;

procedure TBGRAPlotShape.SetMarkerPart(V: TBGRAPlotShapeMarker);
begin
  FMarkerPart.Assign(V);
end;

procedure TBGRAPlotShape.SetArrowsPart(V: TBGRAPlotShapeArrows);
begin
  FArrowsPart.Assign(V);
end;

procedure TBGRAPlotShape.SetTextStyle(V: TBGRAPlotShapeTextStyle);
begin
  FTextStyle.Assign(V);
end;

procedure TBGRAPlotShape.SetGeometry(V: TBGRAPlotShapeGeometry);
begin
  FGeometry.Assign(V);
end;

function TBGRAPlotShape.Path: TBGRAPlotPoints;
var
  V: TBGRAPlotPoints;
  CX, CY, RX, RY, A0, Sweep, T, U: double;
  I, J, N, Segments: integer;
begin
  Result := nil;
  V := FVertices.Points;
  case FKind of
    shLine: if Length(V) >= 2 then Result := [V[0], V[1]];
    shPolyline: Result := V;
    shArc:
      if Length(V) >= 2 then
      begin
        CX := (V[0].X + V[1].X) / 2;
        CY := (V[0].Y + V[1].Y) / 2;
        RX := Abs(V[1].X - V[0].X) / 2;
        RY := Abs(V[1].Y - V[0].Y) / 2;
        if (RX <= 0) or (RY <= 0) or (FMetrics[9] = 0) then Exit;
        A0 := DegToRad(FMetrics[8]);
        Sweep := DegToRad(FMetrics[9]);
        N := Max(8, Ceil(Abs(FMetrics[9]) / 360 * 256));
        SetLength(Result, N + 1);
        for I := 0 to N do
        begin
          T := A0 + Sweep * I / N;
          Result[I] := PlotPoint(CX + RX * Cos(T), CY + RY * Sin(T));
        end;
      end;
    shBezier:
    begin
      Segments := (Length(V) - 1) div 3;
      if Segments < 1 then Exit;
      SetLength(Result, Segments * 32 + 1);
      Result[0] := V[0];
      for J := 0 to Segments - 1 do
        for I := 1 to 32 do
        begin
          T := I / 32;
          U := 1 - T;
          Result[J * 32 + I] :=
            PlotPoint(V[3 * J].X * U * U * U + 3 * V[3 * J + 1].X *
            U * U * T + 3 * V[3 * J + 2].X * U * T * T + V[3 * J + 3].X *
            T * T * T, V[3 * J].Y * U * U * U + 3 * V[3 * J + 1].Y *
            U * U * T + 3 * V[3 * J + 2].Y * U * T * T + V[3 * J + 3].Y * T * T * T);
        end;
    end;
  end;
end;

function TBGRAPlotShape.DimensionText: string;
var
  V: TBGRAPlotPoints;
begin
  if FText <> '' then Exit(FText);
  V := FVertices.Points;
  if Length(V) < 2 then Exit('');
  Result := FormatFloat('0.###', Hypot(V[1].X - V[0].X, V[1].Y - V[0].Y));
end;

function TBGRAPlotShape.DimensionGeometry(const T: TBGRAPlotTransform;
  AScale: double; out A1, A2, B1, B2, DA, DB, N: TBGRAPlotPoint): boolean;
var
  V: TBGRAPlotPoints;
  A, B: TBGRAPlotPoint;
  L, Off, Gap, Ext, Sg: double;
begin
  Result := False;
  V := FVertices.Points;
  if (Length(V) < 2) or not T.ValidPoint(V[0]) or not T.ValidPoint(V[1]) then Exit;
  A := T.WorldToScreen(V[0]);
  B := T.WorldToScreen(V[1]);
  L := Hypot(B.X - A.X, B.Y - A.Y);
  if L < 1 then Exit;
  { Left of A->B on the screen (Y down): for a horizontal A->B, upwards. }
  N := PlotPoint((B.Y - A.Y) / L, -(B.X - A.X) / L);
  Off := FMetrics[11] * AScale;
  Gap := 2 * AScale;
  Ext := 4 * AScale;
  if Off < 0 then Sg := -1
  else
    Sg := 1;
  A1 := PlotPoint(A.X + N.X * Sg * Gap, A.Y + N.Y * Sg * Gap);
  B1 := PlotPoint(B.X + N.X * Sg * Gap, B.Y + N.Y * Sg * Gap);
  A2 := PlotPoint(A.X + N.X * (Off + Sg * Ext), A.Y + N.Y * (Off + Sg * Ext));
  B2 := PlotPoint(B.X + N.X * (Off + Sg * Ext), B.Y + N.Y * (Off + Sg * Ext));
  DA := PlotPoint(A.X + N.X * Off, A.Y + N.Y * Off);
  DB := PlotPoint(B.X + N.X * Off, B.Y + N.Y * Off);
  N := PlotPoint(N.X * Sg, N.Y * Sg);
  Result := True;
end;

procedure TBGRAPlotShape.SetXAxis(Value: TBGRAPlotXAxisKind);
begin
  if FXAxis = Value then Exit;
  FXAxis := Value;
  Changed(False);
end;

procedure TBGRAPlotShape.SetYAxis(Value: TBGRAPlotYAxisKind);
begin
  if FYAxis = Value then Exit;
  FYAxis := Value;
  Changed(False);
end;

function TBGRAPlotShape.Above(Other: TBGRAPlotShape): boolean;
begin
  if Other = nil then Exit(True);
  Result := (FLayer > Other.FLayer) or ((FLayer = Other.FLayer) and
    (FZOrder >= Other.FZOrder));
end;

procedure TBGRAPlotShape.AddPoint(X, Y: double);
begin
  FVertices.AddPoint(X, Y);
end;

function TBGRAPlotShape.Bounds(out B: TBGRAPlotBounds): boolean;
var
  P: TBGRAPlotPoint;
  Points: TBGRAPlotPoints;
begin
  B := PlotBounds(0, 0, 0, 0);
  if FKind = shInfiniteLine then Exit(False); // no finite extent for AutoScale
  if FKind in [shArc, shBezier] then Points := Path
  else
    Points := FVertices.Points;
  if FKind in [shPoint, shText] then SetLength(Points, Min(1, Length(Points)));
  if FKind in [shLine, shRectangle, shEllipse, shDimension] then
    SetLength(Points, Min(2, Length(Points)));
  Result := Length(Points) > 0;
  if not Result then Exit;
  B := PlotBounds(Points[0].X, Points[0].Y, Points[0].X, Points[0].Y);
  for P in Points do
  begin
    B.XMin := Min(B.XMin, P.X);
    B.XMax := Max(B.XMax, P.X);
    B.YMin := Min(B.YMin, P.Y);
    B.YMax := Max(B.YMax, P.Y);
  end;
end;

procedure TBGRAPlotShape.Draw(ACanvas: TBGRAPlotCanvas; AScale: double);
var
  P, Line: TBGRAPlotPoints;
  B: TBGRAPlotBounds;
  I: integer;

  procedure ApplyFont;
  begin
    ACanvas.Font.Color := ACanvas.Pen.Color;
    if not FTextUsePlotFont then
    begin
      ACanvas.Font.Name := FTextFontName;
      ACanvas.Font.Height := Max(1, Round(FMetrics[4] * AScale));
      ACanvas.Font.Style := FTextFontStyle;
    end;
  end;

begin
  Line := nil;
  if not FVisible then Exit;
  P := FVertices.Points;
  if Length(P) = 0 then Exit;
  ACanvas.SaveState;
  try
    ACanvas.XAxis := FXAxis;
    ACanvas.YAxis := FYAxis;
    ACanvas.Coordinates := FCoordinates;
    ACanvas.Pen.Color := FColors[0].ToBGRA;
    ACanvas.Pen.Width := FMetrics[12] * AScale;
    ACanvas.Pen.Style := FStrokeStyle;
    ACanvas.MarkerSize := FMetrics[6] * AScale;
    ACanvas.Marker := FMarker;
    ACanvas.Pen.Visible := ACanvas.Pen.Color.alpha > 0;
    ACanvas.Brush.Visible := FFillVisible;
    ACanvas.Brush.Color := FColors[1].ToBGRA;
    ACanvas.Brush.Style := FFillStyle;
    ACanvas.Brush.BackgroundColor := FColors[2].ToBGRA(clNone);
    ACanvas.Brush.PatternSize := FMetrics[0];
    ACanvas.Brush.PatternWidth := FMetrics[1];
    case FKind of
      shLine: if Length(P) >= 2 then ACanvas.Line(P[0].X, P[0].Y, P[1].X, P[1].Y);
      shInfiniteLine: if Length(P) >= 2 then ACanvas.InfiniteLine(P[0], P[1]);
      shPolyline: ACanvas.Polyline(P);
      shPolygon: ACanvas.Polygon(P);
      shRectangle: if Length(P) >= 2 then
          if FMetrics[7] > 0 then
            ACanvas.RoundRect(P[0].X, P[0].Y, P[1].X, P[1].Y, FMetrics[7] * AScale)
          else
            ACanvas.Rectangle(P[0].X, P[0].Y, P[1].X, P[1].Y);
      shEllipse: if (Length(P) >= 2) and Bounds(B) and (B.XMax > B.XMin) and
          (B.YMax > B.YMin) then
          ACanvas.Ellipse((B.XMin + B.XMax) / 2, (B.YMin + B.YMax) /
            2, (B.XMax - B.XMin) / 2,
            (B.YMax - B.YMin) / 2);
      shArc: if (Length(P) >= 2) and (FMetrics[9] <> 0) and
          (P[0].X <> P[1].X) and (P[0].Y <> P[1].Y) then
          ACanvas.Arc((P[0].X + P[1].X) / 2, (P[0].Y + P[1].Y) / 2,
            Abs(P[1].X - P[0].X) / 2, Abs(P[1].Y - P[0].Y) / 2,
            DegToRad(FMetrics[8]), DegToRad(FMetrics[9]));
      shBezier:
        for I := 0 to (Length(P) - 1) div 3 - 1 do
          ACanvas.Bezier(P[3 * I], P[3 * I + 1], P[3 * I + 2], P[3 * I + 3]);
      shPoint: ACanvas.DrawPoint(P[0].X, P[0].Y);
      shText: begin
        ApplyFont;
        ACanvas.Font.Alignment := FTextAlignment;
        ACanvas.Font.Layout := FTextLayout;
        ACanvas.Font.Rotation := DegToRad(FMetrics[5]);
        ACanvas.TextOut(P[0].X, P[0].Y, FText, FMetrics[2], FMetrics[3]);
      end;
      shDimension: begin
        ApplyFont;
        DrawDimension(ACanvas, AScale);
      end;
    end;
    { Vertex markers: data points of lines, polygons and Bezier ends. }
    if FVertexMarkers then
      case FKind of
        shLine, shPolyline, shPolygon: ACanvas.DrawMarkers(P);
        shBezier: begin
          SetLength(Line, (Length(P) - 1) div 3 + 1);
          for I := 0 to High(Line) do Line[I] := P[3 * I];
          ACanvas.DrawMarkers(Line);
        end;
      end;
    Line := Path;
    if Length(Line) >= 2 then
    begin
      ACanvas.ArrowHead(Line[0], Line[1], FArrows[0], FMetrics[10] * AScale);
      ACanvas.ArrowHead(Line[High(Line)], Line[High(Line) - 1], FArrows[1],
        FMetrics[10] * AScale);
    end;
  finally
    ACanvas.RestoreState;
  end;
end;

procedure TBGRAPlotShape.DrawDimension(ACanvas: TBGRAPlotCanvas; AScale: double);
var
  A1, A2, B1, B2, DA, DB, N, M: TBGRAPlotPoint;
  Angle, Gap: double;
  W: TBGRAPlotPoint;

  function F(const Q: TBGRAPlotPoint): TPointF;
  begin
    Result := PointF(Q.X, Q.Y);
  end;

begin
  if not DimensionGeometry(ACanvas.Transform, AScale, A1, A2, B1, B2, DA, DB, N) then
    Exit;
  if FMetrics[11] <> 0 then
  begin
    ACanvas.PixelLine(F(A1), F(A2));
    ACanvas.PixelLine(F(B1), F(B2));
  end;
  ACanvas.PixelLine(F(DA), F(DB));
  ACanvas.PixelArrowHead(F(DA), F(DB), FArrows[0], FMetrics[10] * AScale);
  ACanvas.PixelArrowHead(F(DB), F(DA), FArrows[1], FMetrics[10] * AScale);
  { Value along the line, upright, on the outer side. }
  Angle := ArcTan2(-(DB.Y - DA.Y), DB.X - DA.X);
  if Angle > Pi / 2 then Angle := Angle - Pi
  else if Angle <= -Pi / 2 then Angle := Angle + Pi;
  Gap := 2 * AScale;
  M := PlotPoint((DA.X + DB.X) / 2 + N.X * Gap, (DA.Y + DB.Y) / 2 + N.Y * Gap);
  ACanvas.Font.Rotation := Angle;
  ACanvas.Font.Alignment := taCenter;
  { The text grows away from the line: its "up" is (-sin, -cos). }
  if -Sin(Angle) * N.X - Cos(Angle) * N.Y >= 0 then ACanvas.Font.Layout := tlBottom
  else
    ACanvas.Font.Layout := tlTop;
  try
    W := ACanvas.ScreenToWorld(PointF(M.X, M.Y));
  except
    on E: EBGRAPlotError do Exit;
  end;
  ACanvas.TextOut(W.X, W.Y, DimensionText);
end;

function TBGRAPlotShape.HitTest(const P: TBGRAPlotPoint; Tolerance: double): boolean;
var
  V: TBGRAPlotPoints;
  B: TBGRAPlotBounds;
  I: integer;
  NX, NY: double;
begin
  Result := False;
  if not FVisible or not FSelectable or not PlotPointFinite(P) or not PlotFinite(Tolerance) or
    (Tolerance < 0) then Exit;
  V := FVertices.Points;
  if Length(V) = 0 then Exit;
  if (FKind = shPolygon) and (Length(V) < 3) then Exit;
  if FKind = shInfiniteLine then
  begin
    if (Length(V) < 2) or ((V[0].X = V[1].X) and (V[0].Y = V[1].Y)) then Exit;
    Exit(PlotDistance(P, PlotProjection(P, V[0], V[1])) <= Tolerance);
  end;
  if FKind in [shLine, shDimension] then SetLength(V, Min(2, Length(V)));
  if FKind in [shArc, shBezier] then V := Path;
  if FKind in [shPoint, shText] then
    Exit(Hypot(P.X - V[0].X, P.Y - V[0].Y) <= Tolerance);
  if (FKind = shPolygon) and FFillVisible and (FFillStyle <> bsClear) and
    PlotPointInPolygon(P, V) then Exit(True);
  if (FKind in [shRectangle, shEllipse]) and (Length(V) >= 2) and Bounds(B) then
  begin
    if FKind = shRectangle then
    begin
      if FFillVisible and (FFillStyle <> bsClear) and (P.X >= B.XMin) and
        (P.X <= B.XMax) and (P.Y >= B.YMin) and (P.Y <= B.YMax) then Exit(True);
      V := [PlotPoint(B.XMin, B.YMin), PlotPoint(B.XMax, B.YMin),
        PlotPoint(B.XMax, B.YMax), PlotPoint(B.XMin, B.YMax),
        PlotPoint(B.XMin, B.YMin)];
    end
    else
    begin
      if (B.XMax = B.XMin) or (B.YMax = B.YMin) then Exit;
      NX := (P.X - (B.XMin + B.XMax) / 2) / ((B.XMax - B.XMin) / 2);
      NY := (P.Y - (B.YMin + B.YMax) / 2) / ((B.YMax - B.YMin) / 2);
      if FFillVisible and (FFillStyle <> bsClear) and (Sqr(NX) + Sqr(NY) <= 1) then
        Exit(True);
      // Conservative world-space radial tolerance, independent of screen zoom.
      Exit(Abs(Hypot(NX, NY) - 1) * Min(B.XMax - B.XMin, B.YMax - B.YMin) /
        2 <= Tolerance);
    end;
  end;
  for I := 1 to High(V) do if PlotSegmentDistance(P, V[I - 1], V[I]) <= Tolerance then
      Exit(True);
  if (FKind = shPolygon) and (Length(V) > 2) then
    Result := PlotSegmentDistance(P, V[High(V)], V[0]) <= Tolerance;
end;

function TBGRAPlotShape.HitTestPixels(const Transform: TBGRAPlotTransform;
  const Pixel: TBGRAPlotPoint; TolerancePixels: double; AScale: double): boolean;
var
  V: TBGRAPlotPoints;
  B: TBGRAPlotBounds;
  I: integer;
  Center: TBGRAPlotPoint;
  Segment: TBGRAPlotSegment;
  RX, RY: double;
  A1, A2, B1, B2, DA, DB, N: TBGRAPlotPoint;

  function HitEdge(const A, B: TBGRAPlotPoint; Depth: integer = 0): boolean;
  var
    SA, SB, M, SM: TBGRAPlotPoint;
  begin
    Result := False;
    if not Transform.ValidPoint(A) or not Transform.ValidPoint(B) then Exit;
    SA := Transform.WorldToScreen(A);
    SB := Transform.WorldToScreen(B);
    M := BGRAPlotMath.PlotMidpoint(A, B);
    SM := Transform.WorldToScreen(M);
    if (Depth < 12) and (PlotSegmentDistance(SM, SA, SB) > 0.25) then
      Result := HitEdge(A, M, Depth + 1) or HitEdge(M, B, Depth + 1)
    else
      Result := PlotSegmentDistance(Pixel, SA, SB) <= TolerancePixels;
  end;

  function EllipsePoint(T: double): TBGRAPlotPoint;
  begin
    Result := PlotPoint(Center.X + RX * Cos(T), Center.Y + RY * Sin(T));
  end;

  function HitEllipse(A, B: double; Depth: integer): boolean;
  var
    SA, SB, SM: TBGRAPlotPoint;
    M: double;
  begin
    M := (A + B) / 2;
    SA := Transform.WorldToScreen(EllipsePoint(A));
    SB := Transform.WorldToScreen(EllipsePoint(B));
    SM := Transform.WorldToScreen(EllipsePoint(M));
    if (Depth < 12) and (PlotSegmentDistance(SM, SA, SB) > 0.25) then
      Result := HitEllipse(A, M, Depth + 1) or HitEllipse(M, B, Depth + 1)
    else
      Result := PlotSegmentDistance(Pixel, SA, SB) <= TolerancePixels;
  end;

begin
  Result := False;
  if not FVisible or not FSelectable or not PlotPointFinite(Pixel) or
    not PlotFinite(TolerancePixels) or (TolerancePixels < 0) or not
    PlotFinite(AScale) or (AScale <= 0) then Exit;
  V := FVertices.Points;
  if Length(V) = 0 then Exit;
  if FKind in [shLine, shRectangle, shEllipse] then SetLength(V, Min(2, Length(V)));
  if FKind in [shArc, shBezier] then V := Path;
  try
    if FKind = shDimension then
    begin
      { The dimension line and its extension lines, on the screen. }
      if DimensionGeometry(Transform, AScale, A1, A2, B1, B2, DA, DB, N) then
        Result := (PlotSegmentDistance(Pixel, DA, DB) <= TolerancePixels) or
          (PlotSegmentDistance(Pixel, A1, A2) <= TolerancePixels) or
          (PlotSegmentDistance(Pixel, B1, B2) <= TolerancePixels);
      Exit;
    end;
    if FKind = shInfiniteLine then
    begin
      if (Length(V) >= 2) and PlotClipInfiniteLine(V[0], V[1],
        Transform.WorldBounds, Segment) then
        Result := HitEdge(Segment.A, Segment.B);
      Exit;
    end;
    if FKind in [shPolygon, shRectangle, shEllipse] then
      for I := 0 to High(V) do if not Transform.ValidPoint(V[I]) then Exit;
    if FFillVisible and (FFillStyle <> bsClear) then
    begin
      if (FKind = shPolygon) and BGRAPlotMath.PlotPointInPolygon(
        Transform.ScreenToWorld(Pixel), V, 0) then Exit(True);
      if (FKind in [shRectangle, shEllipse]) and
        HitTest(Transform.ScreenToWorld(Pixel), 0) then Exit(True);
    end;
    if FKind in [shPoint, shText] then
    begin
      if Transform.ValidPoint(V[0]) then
      begin
        Center := Transform.WorldToScreen(V[0]);
        if FKind = shText then
        begin
          Center.X := Center.X + FMetrics[2] * AScale;
          Center.Y := Center.Y + FMetrics[3] * AScale;
        end;
        Result := BGRAPlotMath.PlotDistance(Pixel, Center) <= TolerancePixels;
      end;
      Exit;
    end;
    if (FKind = shPolygon) and (Length(V) < 3) then Exit;
    if FKind in [shRectangle, shEllipse] then
    begin
      if (Length(V) < 2) or not Bounds(B) then Exit;
      if FKind = shEllipse then
      begin
        RX := (B.XMax - B.XMin) / 2;
        RY := (B.YMax - B.YMin) / 2;
        if (RX <= 0) or (RY <= 0) then Exit;
        Center := PlotPoint(B.XMin + RX, B.YMin + RY);
        for I := 0 to 7 do if HitEllipse(I * Pi / 4, (I + 1) * Pi / 4, 0) then
            Exit(True);
        Exit;
      end;
      V := [PlotPoint(B.XMin, B.YMin), PlotPoint(B.XMax, B.YMin),
        PlotPoint(B.XMax, B.YMax), PlotPoint(B.XMin, B.YMax), PlotPoint(B.XMin, B.YMin)];
    end;
    for I := 1 to High(V) do if HitEdge(V[I - 1], V[I]) then Exit(True);
    if FKind = shPolygon then Result := HitEdge(V[High(V)], V[0]);
  except
    on E: EBGRAPlotError do Result := False;
  end;
end;

constructor TBGRAPlotShapes.Create(AOwner: TPersistent);
begin
  inherited Create(AOwner, TBGRAPlotShape);
end;

procedure TBGRAPlotShapes.Update(Item: TCollectionItem);
begin
  inherited Update(Item);
  if Assigned(FOnChange) then FOnChange(Self);
end;

function TBGRAPlotShapes.GetItem(AIndex: integer): TBGRAPlotShape;
begin
  Result := TBGRAPlotShape(inherited Items[AIndex]);
end;

function TBGRAPlotShapes.Add(AKind: TBGRAPlotShapeKind): TBGRAPlotShape;
begin
  Result := TBGRAPlotShape(inherited Add);
  Result.Kind := AKind;
end;

function TBGRAPlotShapes.AddLine(const S: TBGRAPlotSegment): TBGRAPlotShape;
begin
  Result := AddLine(S.A.X, S.A.Y, S.B.X, S.B.Y);
end;

function TBGRAPlotShapes.AddCircle(const C: TBGRAPlotCircle): TBGRAPlotShape;
begin
  Result := AddCircle(C.Center.X, C.Center.Y, C.Radius);
end;

function TBGRAPlotShapes.AddInfiniteLine(X1, Y1, X2, Y2: double): TBGRAPlotShape;
begin
  if not PlotPointFinite(PlotPoint(X1, Y1)) or not PlotPointFinite(PlotPoint(X2, Y2)) or
    ((X1 = X2) and (Y1 = Y2)) then
    raise EBGRAPlotError.Create('An infinite line needs two distinct finite points');
  BeginUpdate;
  try
    Result := Add(shInfiniteLine);
    Result.AddPoint(X1, Y1);
    Result.AddPoint(X2, Y2);
  finally
    EndUpdate;
  end;
end;

function TBGRAPlotShapes.AddLine(X1, Y1, X2, Y2: double): TBGRAPlotShape;
begin
  Result := Add(shLine);
  Result.AddPoint(X1, Y1);
  Result.AddPoint(X2, Y2);
end;

function TBGRAPlotShapes.AddPolygon(const Points: array of TBGRAPlotPoint):
TBGRAPlotShape;
var
  P: TBGRAPlotPoint;
begin
  Result := Add(shPolygon);
  for P in Points do Result.AddPoint(P.X, P.Y);
end;

function TBGRAPlotShapes.AddText(X, Y: double; const Text: string): TBGRAPlotShape;
begin
  if not PlotPointFinite(PlotPoint(X, Y)) then
    raise EBGRAPlotError.Create('Text anchor must be finite');
  Result := Add(shText);
  Result.AddPoint(X, Y);
  Result.Text := Text;
  Result.Layer := slForeground;
  Result.IncludeInAutoScale := False;
end;

function TBGRAPlotShapes.AddArc(CX, CY, RX, RY, StartDeg, SweepDeg: double):
TBGRAPlotShape;
begin
  if not PlotPointFinite(PlotPoint(CX, CY)) or not PlotFinite(RX) or
    not PlotFinite(RY) or (RX <= 0) or (RY <= 0) or not PlotFinite(StartDeg) or
    not PlotFinite(SweepDeg) or (Abs(SweepDeg) > 360) or (Abs(StartDeg) > 1000000) then
    raise EBGRAPlotError.Create(
      'Arc requires a finite center, positive radii and a sweep within 360 degrees');
  BeginUpdate;
  try
    Result := Add(shArc);
    Result.AddPoint(CX - RX, CY - RY);
    Result.AddPoint(CX + RX, CY + RY);
    Result.Geometry.ArcStart := StartDeg;
    Result.Geometry.ArcSweep := SweepDeg;
  finally
    EndUpdate;
  end;
end;

function TBGRAPlotShapes.AddBezier(
  const Points: array of TBGRAPlotPoint): TBGRAPlotShape;
var
  P: TBGRAPlotPoint;
begin
  if (Length(Points) < 4) or ((Length(Points) - 1) mod 3 <> 0) then
    raise EBGRAPlotError.Create('A Bezier curve needs 3n+1 points');
  for P in Points do if not PlotPointFinite(P) then
      raise EBGRAPlotError.Create('Bezier points must be finite');
  BeginUpdate;
  try
    Result := Add(shBezier);
    for P in Points do Result.AddPoint(P.X, P.Y);
  finally
    EndUpdate;
  end;
end;

function TBGRAPlotShapes.AddDimension(X1, Y1, X2, Y2: double;
  AOffset: single; const AText: string): TBGRAPlotShape;
begin
  if not PlotPointFinite(PlotPoint(X1, Y1)) or not
    PlotPointFinite(PlotPoint(X2, Y2)) then
    raise EBGRAPlotError.Create('Dimension points must be finite');
  BeginUpdate;
  try
    Result := Add(shDimension);
    Result.AddPoint(X1, Y1);
    Result.AddPoint(X2, Y2);
    Result.Geometry.DimensionOffset := AOffset;
    Result.Text := AText;
    Result.Arrows.AtStart := paTriangle;
    Result.Arrows.AtEnd := paTriangle;
    Result.Layer := slForeground;
    Result.IncludeInAutoScale := False;
  finally
    EndUpdate;
  end;
end;

function TBGRAPlotShapes.AddCircle(CX, CY, Radius: double): TBGRAPlotShape;
begin
  if not PlotPointFinite(PlotPoint(CX, CY)) or not PlotFinite(Radius) or
    (Radius <= 0) or not PlotPointFinite(PlotPoint(CX - Radius, CY - Radius)) or
    not PlotPointFinite(PlotPoint(CX + Radius, CY + Radius)) then
    raise EBGRAPlotError.Create('Circle requires a finite center and positive radius');
  BeginUpdate;
  try
    Result := Add(shEllipse);
    Result.AddPoint(CX - Radius, CY - Radius);
    Result.AddPoint(CX + Radius, CY + Radius);
  finally
    EndUpdate;
  end;
end;

function TBGRAPlotShapes.Bounds(out B: TBGRAPlotBounds): boolean;
begin
  Result := Bounds(B, psLinear, psLinear);
end;

function TBGRAPlotShapes.Bounds(out B: TBGRAPlotBounds;
  const ScaleX, ScaleY: TBGRAPlotScale): boolean;
var
  I: integer;
  S: TBGRAPlotBounds;
begin
  Result := False;
  B := PlotBounds(0, 0, 0, 0);
  for I := 0 to Count - 1 do
    if (Items[I].Coordinates = pcData) and Items[I].Visible and
      Items[I].IncludeInAutoScale and Items[I].Bounds(S) and
      ScaleX.Valid(S.XMin) and ScaleX.Valid(S.XMax) and ScaleY.Valid(S.YMin) and
      ScaleY.Valid(S.YMax) then
    begin
      if not Result then B := S
      else
      begin
        B.XMin := Min(B.XMin, S.XMin);
        B.XMax := Max(B.XMax, S.XMax);
        B.YMin := Min(B.YMin, S.YMin);
        B.YMax := Max(B.YMax, S.YMax);
      end;
      Result := True;
    end;
end;

function TBGRAPlotShapes.Extent(AAxis: TBGRAPlotViewAxis;
  const AScales: TBGRAPlotScales; out ALo, AHi: double): boolean;
const
  XOf: array[TBGRAPlotXAxisKind] of TBGRAPlotViewAxis = (vaX, vaX2);
  YOf: array[TBGRAPlotYAxisKind] of TBGRAPlotViewAxis = (vaY, vaY2);
var
  I: integer;
  S: TBGRAPlotBounds;
  SX, SY: TBGRAPlotViewAxis;
  Lo, Hi: double;
begin
  Result := False;
  ALo := 0;
  AHi := 0;
  for I := 0 to Count - 1 do
  begin
    if Items[I].Coordinates <> pcData then Continue;
    SX := XOf[Items[I].XAxis];
    SY := YOf[Items[I].YAxis];
    if not ((SX = AAxis) or (SY = AAxis)) then Continue;
    if not (Items[I].Visible and Items[I].IncludeInAutoScale and Items[I].Bounds(S)) then
      Continue;
    { The whole shape must be drawable on its two axes. }
    if not (AScales[SX].Valid(S.XMin) and AScales[SX].Valid(S.XMax) and
      AScales[SY].Valid(S.YMin) and AScales[SY].Valid(S.YMax)) then Continue;
    if SX = AAxis then
    begin
      Lo := S.XMin;
      Hi := S.XMax;
    end
    else
    begin
      Lo := S.YMin;
      Hi := S.YMax;
    end;
    if Result then
    begin
      ALo := Min(ALo, Lo);
      AHi := Max(AHi, Hi);
    end
    else
    begin
      ALo := Lo;
      AHi := Hi;
    end;
    Result := True;
  end;
end;

procedure TBGRAPlotShapes.DrawOrdered(ACanvas: TBGRAPlotCanvas;
  AScale: double; FilterLayer: boolean; ALayer: TBGRAPlotShapeLayer);
var
  Order: array of integer;
  I, J, K: integer;
begin
  Order := nil;
  SetLength(Order, Count);
  for I := 0 to Count - 1 do
  begin
    K := I;
    J := I;
    while (J > 0) and not Items[K].Above(Items[Order[J - 1]]) do
    begin
      Order[J] := Order[J - 1];
      Dec(J);
    end;
    Order[J] := K;
  end;
  for I := 0 to Count - 1 do
    if not FilterLayer or (Items[Order[I]].Layer = ALayer) then
      Items[Order[I]].Draw(ACanvas, AScale);
end;

procedure TBGRAPlotShapes.Draw(ACanvas: TBGRAPlotCanvas; AScale: double);
begin
  DrawOrdered(ACanvas, AScale, False, slBackground);
end;

procedure TBGRAPlotShapes.DrawLayer(ACanvas: TBGRAPlotCanvas;
  AScale: double; ALayer: TBGRAPlotShapeLayer);
begin
  DrawOrdered(ACanvas, AScale, True, ALayer);
end;

function TBGRAPlotShapes.ShapeAtPixels(const Transform: TBGRAPlotTransform;
  const Pixel: TBGRAPlotPoint; TolerancePixels: double; AScale: double): TBGRAPlotShape;
var
  T: TBGRAPlotTransformSet;
begin
  T[xaPrimary, yaPrimary] := Transform;
  T[xaPrimary, yaSecondary] := Transform;
  T[xaSecondary, yaPrimary] := Transform;
  T[xaSecondary, yaSecondary] := Transform;
  Result := ShapeAtPixels(T, Pixel, TolerancePixels, AScale);
end;

function TBGRAPlotShapes.ShapeAtPixels(const Frames: TBGRAPlotFrames;
  const Pixel: TBGRAPlotPoint; TolerancePixels: double; AScale: double): TBGRAPlotShape;
var
  I: integer;
  Hit: boolean;
begin
  Result := nil;
  for I := 0 to Count - 1 do
  begin
    case Items[I].Coordinates of
      pcPlotArea: Hit := Items[I].HitTestPixels(Frames.PlotArea,
          Pixel, TolerancePixels, AScale);
      pcControl: Hit := Items[I].HitTestPixels(Frames.Control, Pixel,
          TolerancePixels, AScale);
      else
        Hit := Items[I].HitTestPixels(Frames.Data[Items[I].XAxis, Items[I].YAxis],
          Pixel, TolerancePixels, AScale);
    end;
    if Hit and Items[I].Above(Result) then Result := Items[I];
  end;
end;

function TBGRAPlotShapes.ShapeAtPixels(const Transforms: TBGRAPlotTransformSet;
  const Pixel: TBGRAPlotPoint; TolerancePixels: double; AScale: double): TBGRAPlotShape;
var
  I: integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
    if (Items[I].Coordinates = pcData) and Items[I].HitTestPixels(
      Transforms[Items[I].XAxis, Items[I].YAxis], Pixel, TolerancePixels, AScale) and
      Items[I].Above(Result) then
      Result := Items[I];
end;

function TBGRAPlotShapes.ShapeAt(const P: TBGRAPlotPoint;
  Tolerance: double): TBGRAPlotShape;
var
  I: integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do if Items[I].HitTest(P, Tolerance) then
      if Items[I].Above(Result) then Result := Items[I];
end;

end.
