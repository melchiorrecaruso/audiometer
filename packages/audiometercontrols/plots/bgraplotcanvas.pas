// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotCanvas;

{$mode objfpc}{$H+}

interface

uses Classes, Types, BGRABitmap, BGRABitmapTypes, BGRAGraphics, BGRAPlotTypes,
  BGRAPlotTransform, BGRAPlotColorMap;

type
  TBGRAPlotMatrixSampling = (msNearest, msMaximum);

  { Markers use continuous strokes. Filled markers use the brush color
    without its pattern; line markers (cross, plus, star) only use the pen. }
  TBGRAPlotMarker = (pmCircle, pmSquare, pmDiamond, pmTriangle, pmTriangleDown,
    pmCross, pmPlus, pmStar);

  { Line ending: none, filled triangle, open V, bar across the line, oblique
    tick (architectural dimensions). }
  TBGRAPlotArrow = (paNone, paTriangle, paOpen, paBar, paTick);

  { Value types: SaveState takes independent snapshots of the drawing styles. }
  TBGRAPlotPen = record
    Color: TBGRAPixel;
    Width: single;             // physical pixels; caller applies DPI scaling
    Visible: boolean;
    Style: TPenStyle;
    Cap: TPenEndCap;
    Join: TPenJoinStyle;
  end;

  TBGRAPlotBrush = record
    Color, BackgroundColor: TBGRAPixel;
    Visible: boolean;
    Style: TBrushStyle;
    PatternSize, PatternWidth: single; // logical pixels, scaled by PixelScale
  end;

  TBGRAPlotFont = record
    Name: string;
    Height: integer;
    Color: TBGRAPixel;
    Style: TFontStyles;
    Alignment: TAlignment;
    Layout: TTextLayout;
    Rotation: double;
  end;

  TBGRAPlotCanvasState = record
    Pen: TBGRAPlotPen;
    Brush: TBGRAPlotBrush;
    Font: TBGRAPlotFont;
    MarkerSize: single;
    Marker: TBGRAPlotMarker;
    Position: TBGRAPlotPoint;
    HasPosition: boolean;
    PixelScale: double;
    Clip: TRect;
    XAxis: TBGRAPlotXAxisKind;
    YAxis: TBGRAPlotYAxisKind;
    Coordinates: TBGRAPlotCoordinates;
  end;

  { Immediate-mode, non-owning mathematical canvas. Never share a
    bitmap between active canvases. Use try/finally around BeginDraw/EndDraw. }
  TBGRAPlotCanvas = class
  private
    FBitmap: TBGRABitmap;
    FTransform: TBGRAPlotTransform;
    FTransforms: TBGRAPlotTransformSet;
    FHasSecondary: boolean;
    FXAxis: TBGRAPlotXAxisKind;
    FYAxis: TBGRAPlotYAxisKind;
    FOriginalClip, FPlotClip: TRect;
    FAreaTransform, FControlTransform: TBGRAPlotTransform;
    FCoordinates: TBGRAPlotCoordinates;
    FOriginalPen: TBGRAPlotPen;
    FOriginalCustomPen: TBGRAPenStyle;
    FOriginalFont: TBGRAPlotFont;
    FPosition: TBGRAPlotPoint;
    FHasPosition: boolean;
    FPixelScale: double;
    FPatternTexture: TBGRABitmap;
    FCachedBrush: TBGRAPlotBrush;
    FCachedPatternScale: double;
    FStack: array of TBGRAPlotCanvasState;
    function PatternTexture: TBGRABitmap;
    procedure PaintPolygon(const Points: array of TPointF; AOutline: boolean);
    procedure PaintRoundRect(const R: TRectF; Radius: single);
    procedure PaintEllipse(X, Y, RX, RY: single; AllowPattern: boolean);
    procedure PaintMarker(X, Y: single);
    procedure SetPixelScale(Value: double);
    procedure SetXAxis(Value: TBGRAPlotXAxisKind);
    procedure SetYAxis(Value: TBGRAPlotYAxisKind);
    procedure SelectTransform;
    procedure SetCoordinates(Value: TBGRAPlotCoordinates);
    procedure RestoreBitmapState;
    procedure RequireActive;
    procedure ValidateStyle;
    function Map(const P: TBGRAPlotPoint): TPointF;
    function ClipBounds: TBGRAPlotBounds;
    function InsideClip(const P: TBGRAPlotPoint; const B: TBGRAPlotBounds): boolean;
    procedure AppendEdge(const A, B: TBGRAPlotPoint; var Points: ArrayOfTPointF;
      var Count: integer; Depth: integer = 0);
    function StrokeColor: TBGRAPixel;
    function FillColor: TBGRAPixel;
    procedure FillRange(X1, X2, Lower, Upper: double);
  public
    Pen: TBGRAPlotPen;
    Brush: TBGRAPlotBrush;
    Font: TBGRAPlotFont;
    MarkerSize: single;        // diameter in physical pixels
    Marker: TBGRAPlotMarker;
    constructor Create;
    destructor Destroy; override;
    procedure BeginDraw(ABitmap: TBGRABitmap; const AWorld: TBGRAPlotBounds;
      const AViewport: TRect; AAspect: TBGRAPlotAspect;
      const AScaleX, AScaleY: TBGRAPlotScale; AInvertX: boolean = False;
      AInvertY: boolean = False); overload;
    { Linear scales. }
    procedure BeginDraw(ABitmap: TBGRABitmap; const AWorld: TBGRAPlotBounds;
      const AViewport: TRect; AAspect: TBGRAPlotAspect = paFree); overload;
    procedure EndDraw;
    { Ranges of the secondary axes for this session (X2 in
      ASecondary.XMin..XMax, Y2 in YMin..YMax); call after BeginDraw.
      SaveState/RestoreState retain the axis selection, not these ranges or scales. }
    procedure SetSecondary(const ASecondary: TBGRAPlotBounds;
      const AScaleX2, AScaleY2: TBGRAPlotScale; AInvertX2: boolean = False;
      AInvertY2: boolean = False);
    procedure SaveState;
    procedure RestoreState;
    function WorldToScreen(const P: TBGRAPlotPoint): TPointF;
    function ScreenToWorld(const P: TPointF): TBGRAPlotPoint;
    procedure MoveTo(X, Y: double);
    procedure LineTo(X, Y: double);
    procedure Line(X1, Y1, X2, Y2: double); overload;
    procedure Line(const A, B: TBGRAPlotPoint); overload;
    procedure Line(const S: TBGRAPlotSegment); overload;
    procedure InfiniteLine(const A, B: TBGRAPlotPoint);
    procedure Polyline(const Points: array of TBGRAPlotPoint);
    procedure Polygon(const Points: array of TBGRAPlotPoint);
    procedure Rectangle(X1, Y1, X2, Y2: double);
    procedure Ellipse(CX, CY, RX, RY: double); overload;
    procedure Ellipse(const E: TBGRAPlotEllipse); overload;
    procedure Circle(CX, CY, Radius: double); overload;
    procedure Circle(const C: TBGRAPlotCircle); overload;
    { Marker (Marker, MarkerSize) at a point, or at each point. }
    procedure DrawPoint(X, Y: double);
    procedure DrawMarkers(const Points: array of TBGRAPlotPoint);
    { Rectangle with corners rounded by ARadius physical pixels. }
    procedure RoundRect(X1, Y1, X2, Y2: double; ARadius: single);
    { Arrow head at Tip, pointing away from From (world points; From only
      gives the direction). ASize: length in physical pixels. }
    procedure ArrowHead(const Tip, From: TBGRAPlotPoint; AStyle: TBGRAPlotArrow;
      ASize: single);
    { Drawing in physical pixels, for decorations that keep their size and
      proportions on any scale: pen line and arrow head. }
    procedure PixelLine(const A, B: TPointF);
    procedure PixelMarker(X, Y: single);
    { Rectangle with the brush and the pen, corners rounded by ARadius. }
    procedure PixelRectangle(const R: TRectF; ARadius: single = 0);
    { Text with Font at a pixel position (alignment, layout and rotation as
      TextOut); with a visible brush, on a filled box. }
    procedure PixelText(X, Y: single; const S: string);
    function TextExtent(const S: string): TSize;
    procedure PixelArrowHead(const Tip, From: TPointF; AStyle: TBGRAPlotArrow;
      ASize: single);
    procedure Arc(CX, CY, RX, RY, StartAngle, SweepAngle: double); overload;
    procedure Arc(const A: TBGRAPlotArc); overload;
    procedure Bezier(const P0, P1, P2, P3: TBGRAPlotPoint); overload;
    procedure Bezier(const B: TBGRAPlotBezier); overload;
    procedure TextOut(X, Y: double; const S: string; OffsetX: double = 0;
      OffsetY: double = 0);
    procedure DrawBitmap(ABitmap: TBGRABitmap; const Bounds: TBGRAPlotBounds);
    procedure DrawBitmapRegion(ABitmap: TBGRABitmap; const SourceRect: TRect;
      const Bounds: TBGRAPlotBounds);
    { Fast solid ranges in world coordinates, using Brush.Color/Visible only.
      Width=0 draws one physical pixel column (precomputed min/max envelope).
      Arrays must have equal lengths. Invalid/nonfinite entries are gaps. }
    procedure RangeBars(const X, Lower, Upper: array of double; Width: double);
    procedure DrawMatrix(const Values: array of single;
      Rows, Columns, Stride: integer; const Bounds: TBGRAPlotBounds;
      AColorMap: TBGRAPlotColorMap; RangeMin, RangeMax: double;
      Sampling: TBGRAPlotMatrixSampling = msNearest);
    property Transform: TBGRAPlotTransform read FTransform;
    { Axes of the following drawing calls; saved by SaveState. }
    property XAxis: TBGRAPlotXAxisKind read FXAxis write SetXAxis;
    { Coordinates of the following drawing calls: data on XAxis/YAxis, or
      fractions 0..1 of the plot area or of the whole bitmap (which also
      lifts the clipping to the plot area); saved by SaveState. }
    property Coordinates: TBGRAPlotCoordinates read FCoordinates write SetCoordinates;
    property YAxis: TBGRAPlotYAxisKind read FYAxis write SetYAxis;
    property PixelScale: double read FPixelScale write SetPixelScale;
  end;

implementation

uses SysUtils, Math, BGRAPath, BGRAPlotMath;

procedure TBGRAPlotCanvas.Line(const A, B: TBGRAPlotPoint);
begin
  Line(A.X, A.Y, B.X, B.Y);
end;

procedure TBGRAPlotCanvas.InfiniteLine(const A, B: TBGRAPlotPoint);
var
  S: TBGRAPlotSegment;
begin
  RequireActive;
  if PlotClipInfiniteLine(A, B, FTransform.WorldBounds, S) then Line(S);
end;

procedure TBGRAPlotCanvas.Line(const S: TBGRAPlotSegment);
begin
  Line(S.A, S.B);
end;

procedure TBGRAPlotCanvas.Circle(const C: TBGRAPlotCircle);
begin
  Circle(C.Center.X, C.Center.Y, C.Radius);
end;

procedure TBGRAPlotCanvas.Ellipse(const E: TBGRAPlotEllipse);
begin
  Ellipse(E.Center.X, E.Center.Y, E.RadiusX, E.RadiusY);
end;

procedure TBGRAPlotCanvas.Arc(const A: TBGRAPlotArc);
begin
  Arc(A.Ellipse.Center.X, A.Ellipse.Center.Y, A.Ellipse.RadiusX, A.Ellipse.RadiusY,
    A.StartAngle, A.SweepAngle);
end;

procedure TBGRAPlotCanvas.Bezier(const B: TBGRAPlotBezier);
begin
  Bezier(B.P0, B.P1, B.P2, B.P3);
end;

constructor TBGRAPlotCanvas.Create;
begin
  inherited Create;
  Pen.Color := BGRA(0, 0, 0);
  Pen.Width := 1;
  Pen.Visible := True;
  Pen.Style := psSolid;
  Pen.Cap := pecRound;
  Pen.Join := pjsRound;
  Font.Name := 'sans';
  Font.Height := 12;
  Font.Color := BGRA(0, 0, 0);
  Font.Alignment := taLeftJustify;
  Font.Layout := tlTop;
  Brush.Style := bsSolid;
  Brush.BackgroundColor := BGRAPixelTransparent;
  Brush.PatternSize := 8;
  Brush.PatternWidth := 1;
  Brush.Color := BGRAPixelTransparent;
  Brush.Visible := False;
  MarkerSize := 5;
  FPixelScale := 1;
end;

destructor TBGRAPlotCanvas.Destroy;
begin
  // Caller must keep the target alive until EndDraw (or canvas destruction).
  if FBitmap <> nil then
    RestoreBitmapState;
  FPatternTexture.Free;
  inherited Destroy;
end;

procedure TBGRAPlotCanvas.SetPixelScale(Value: double);
begin
  if not PlotFinite(Value) or (Value <= 0) then
    raise EBGRAPlotError.Create('Pixel scale must be positive');
  FPixelScale := Value;
end;

procedure TBGRAPlotCanvas.RequireActive;
begin
  if FBitmap = nil then
    raise EBGRAPlotError.Create('No active BeginDraw/EndDraw session');
end;

procedure TBGRAPlotCanvas.ValidateStyle;
begin
  if not PlotFinite(Pen.Width) or (Pen.Width < 0) or (Pen.Width > 1000000) then
    raise EBGRAPlotError.Create('Invalid pen width');
  if not PlotFinite(MarkerSize) or (MarkerSize <= 0) or (MarkerSize > 1000000) then
    raise EBGRAPlotError.Create('Invalid marker size');
  FBitmap.PenStyle := Pen.Style;
  FBitmap.LineCap := Pen.Cap;
  FBitmap.JoinStyle := Pen.Join;
end;

function TBGRAPlotCanvas.Map(const P: TBGRAPlotPoint): TPointF;
var
  Q: TBGRAPlotPoint;
begin
  Q := FTransform.WorldToScreen(P);
  // Drawing paths are clipped before conversion to renderer coordinates.
  if (Abs(Q.X) > 10000000) or (Abs(Q.Y) > 10000000) then
    raise EBGRAPlotError.Create('Pixel coordinate exceeds safe renderer range');
  Result := PointF(Q.X, Q.Y);
end;

function TBGRAPlotCanvas.ClipBounds: TBGRAPlotBounds;
var
  R: TRect;
  A, B: TBGRAPlotPoint;
  Margin: double;
begin
  Result := FTransform.WorldBounds;
  R := FBitmap.ClipRect;
  Margin := Max(Pen.Width, MarkerSize) + 2;
  try
    A := FTransform.ScreenToWorld(PlotPoint(R.Left - Margin, R.Bottom + Margin));
    B := FTransform.ScreenToWorld(PlotPoint(R.Right + Margin, R.Top - Margin));
    { Inverted axes swap the corners. }
    Result := PlotBounds(Min(A.X, B.X), Min(A.Y, B.Y), Max(A.X, B.X), Max(A.Y, B.Y));
  except
    on E: EBGRAPlotError do ; // At the log domain limit, keep the exact world bounds.
  end;
end;

function TBGRAPlotCanvas.InsideClip(const P: TBGRAPlotPoint;
  const B: TBGRAPlotBounds): boolean;
begin
  Result := (P.X >= B.XMin) and (P.X <= B.XMax) and (P.Y >= B.YMin) and
    (P.Y <= B.YMax);
end;

function TBGRAPlotCanvas.StrokeColor: TBGRAPixel;
begin
  if Pen.Visible and (Pen.Width > 0) then Result := Pen.Color
  else
    Result := BGRAPixelTransparent;
end;

function TBGRAPlotCanvas.FillColor: TBGRAPixel;
begin
  if Brush.Visible and (Brush.Style <> bsClear) then Result := Brush.Color
  else
    Result := BGRAPixelTransparent;
end;

function TBGRAPlotCanvas.PatternTexture: TBGRABitmap;
var
  Size: integer;
  Width: double;
begin
  if not PlotFinite(Brush.PatternSize) or not PlotFinite(Brush.PatternWidth) or
    (Brush.PatternSize <= 0) or (Brush.PatternWidth <= 0) or
    (Brush.PatternSize * FPixelScale > 2048) or
    (Brush.PatternWidth * FPixelScale > 2048) then
    raise EBGRAPlotError.Create('Invalid brush pattern dimensions');
  if (FPatternTexture = nil) or (FCachedPatternScale <> FPixelScale) or
    (FCachedBrush.Style <> Brush.Style) or (FCachedBrush.Color <> Brush.Color) or
    (FCachedBrush.BackgroundColor <> Brush.BackgroundColor) or
    (FCachedBrush.PatternSize <> Brush.PatternSize) or
    (FCachedBrush.PatternWidth <> Brush.PatternWidth) then
  begin
    Size := Max(1, Round(Brush.PatternSize * FPixelScale));
    Width := Brush.PatternWidth * FPixelScale;
    FreeAndNil(FPatternTexture);
    FPatternTexture := FBitmap.CreateBrushTexture(Brush.Style, Brush.Color,
      Brush.BackgroundColor, Size, Size, Width) as TBGRABitmap;
    FCachedBrush := Brush;
    FCachedPatternScale := FPixelScale;
  end;
  Result := FPatternTexture;
end;

procedure TBGRAPlotCanvas.PaintEllipse(X, Y, RX, RY: single; AllowPattern: boolean);
begin
  if AllowPattern and Brush.Visible and not (Brush.Style in [bsSolid, bsClear]) then
  begin
    FBitmap.FillEllipseAntialias(X, Y, RX, RY, PatternTexture);
    FBitmap.EllipseAntialias(X, Y, RX, RY, StrokeColor, Pen.Width, BGRAPixelTransparent);
  end
  else if StrokeColor.alpha = 0 then
    { Without an outline the fill reaches the geometric edge (the outlined
      variant fills inside the pen, half its width inwards). }
    FBitmap.FillEllipseAntialias(X, Y, RX, RY, FillColor)
  else
    FBitmap.EllipseAntialias(X, Y, RX, RY, StrokeColor, Pen.Width, FillColor);
end;

procedure TBGRAPlotCanvas.BeginDraw(ABitmap: TBGRABitmap;
  const AWorld: TBGRAPlotBounds; const AViewport: TRect; AAspect: TBGRAPlotAspect);
begin
  BeginDraw(ABitmap, AWorld, AViewport, AAspect, psLinear, psLinear);
end;

procedure TBGRAPlotCanvas.BeginDraw(ABitmap: TBGRABitmap;
  const AWorld: TBGRAPlotBounds; const AViewport: TRect; AAspect: TBGRAPlotAspect;
  const AScaleX, AScaleY: TBGRAPlotScale; AInvertX, AInvertY: boolean);
var
  T: TBGRAPlotTransform;
  R, C: TRect;
  P: TBGRAPlotPixelRect;
begin
  if FBitmap <> nil then
    raise EBGRAPlotError.Create('BeginDraw sessions cannot be nested');
  if ABitmap = nil then
    raise EBGRAPlotError.Create('Target bitmap is nil');
  if (ABitmap.Width <= 0) or (ABitmap.Height <= 0) then
    raise EBGRAPlotError.Create('Target bitmap is empty');
  T := Default(TBGRAPlotTransform);
  T.Configure(AWorld, AViewport, AAspect, AScaleX, AScaleY, AInvertX, AInvertY);
  P := T.PixelRect;
  // Integer raster clip, right/bottom exclusive: the pixels entirely inside
  // the plot area (pixel X covers X - 0.5..X + 0.5). Fractional aspect
  // boundaries are rounded inwards: no drawing in the letterbox margins.
  R := PlotAreaPixels(P);
  C := ABitmap.ClipRect;
  if not IntersectRect(R, R, C) then R := Rect(0, 0, 0, 0);
  FOriginalClip := C;
  FOriginalPen.Style := ABitmap.PenStyle;
  FOriginalCustomPen := Copy(ABitmap.CustomPenStyle);
  FOriginalPen.Cap := ABitmap.LineCap;
  FOriginalPen.Join := ABitmap.JoinStyle;
  FOriginalFont.Name := ABitmap.FontName;
  FOriginalFont.Height := ABitmap.FontHeight;
  FOriginalFont.Style := ABitmap.FontStyle;
  FTransform := T;
  FTransforms[xaPrimary, yaPrimary] := T;
  FAreaTransform := T.Fractions;
  FControlTransform := Default(TBGRAPlotTransform);
  FControlTransform.Configure(PlotBounds(0, 0, 1, 1),
    Rect(0, 0, ABitmap.Width, ABitmap.Height));
  FHasSecondary := False;
  FXAxis := xaPrimary;
  FYAxis := yaPrimary;
  FCoordinates := pcData;
  FHasPosition := False;
  SetLength(FStack, 0);
  FPlotClip := R;
  FBitmap := ABitmap;
  FBitmap.ClipRect := R;
end;

procedure TBGRAPlotCanvas.EndDraw;
var
  Unbalanced: boolean;
begin
  RequireActive;
  Unbalanced := Length(FStack) <> 0;
  RestoreBitmapState;
  FBitmap := nil;
  FHasSecondary := False;
  FXAxis := xaPrimary;
  FYAxis := yaPrimary;
  FHasPosition := False;
  SetLength(FStack, 0);
  if Unbalanced then
    raise EBGRAPlotError.Create('Unbalanced SaveState/RestoreState');
end;

procedure TBGRAPlotCanvas.SetSecondary(const ASecondary: TBGRAPlotBounds;
  const AScaleX2, AScaleY2: TBGRAPlotScale; AInvertX2, AInvertY2: boolean);
var
  T: TBGRAPlotTransformSet;
begin
  RequireActive;
  T[xaPrimary, yaPrimary] := FTransforms[xaPrimary, yaPrimary];
  T[xaPrimary, yaSecondary] := T[xaPrimary, yaPrimary].WithY(
    ASecondary.YMin, ASecondary.YMax, AScaleY2, AInvertY2);
  T[xaSecondary, yaPrimary] := T[xaPrimary, yaPrimary].WithX(
    ASecondary.XMin, ASecondary.XMax, AScaleX2, AInvertX2);
  T[xaSecondary, yaSecondary] := T[xaSecondary, yaPrimary].WithY(
    ASecondary.YMin, ASecondary.YMax, AScaleY2, AInvertY2);
  FTransforms := T;
  FHasSecondary := True;
  SelectTransform;
end;

procedure TBGRAPlotCanvas.SelectTransform;
begin
  case FCoordinates of
    pcData: FTransform := FTransforms[FXAxis, FYAxis];
    pcPlotArea: FTransform := FAreaTransform;
    pcControl: FTransform := FControlTransform;
  end;
  if FCoordinates = pcControl then FBitmap.ClipRect := FOriginalClip
  else
    FBitmap.ClipRect := FPlotClip;
  FHasPosition := False;
end;

procedure TBGRAPlotCanvas.SetCoordinates(Value: TBGRAPlotCoordinates);
begin
  RequireActive;
  FCoordinates := Value;
  SelectTransform;
end;

procedure TBGRAPlotCanvas.SetXAxis(Value: TBGRAPlotXAxisKind);
begin
  RequireActive;
  if (Value = xaSecondary) and not FHasSecondary then
    raise EBGRAPlotError.Create('Secondary axes are not configured');
  FXAxis := Value;
  SelectTransform;
end;

procedure TBGRAPlotCanvas.SetYAxis(Value: TBGRAPlotYAxisKind);
begin
  RequireActive;
  if (Value = yaSecondary) and not FHasSecondary then
    raise EBGRAPlotError.Create('Secondary axes are not configured');
  FYAxis := Value;
  SelectTransform;
end;

procedure TBGRAPlotCanvas.RestoreBitmapState;
begin
  FBitmap.ClipRect := FOriginalClip;
  FBitmap.CustomPenStyle := FOriginalCustomPen;
  FBitmap.PenStyle := FOriginalPen.Style;
  FBitmap.LineCap := FOriginalPen.Cap;
  FBitmap.JoinStyle := FOriginalPen.Join;
  FBitmap.FontName := FOriginalFont.Name;
  FBitmap.FontHeight := FOriginalFont.Height;
  FBitmap.FontStyle := FOriginalFont.Style;
end;

procedure TBGRAPlotCanvas.SaveState;
var
  N: integer;
begin
  RequireActive;
  N := Length(FStack);
  SetLength(FStack, N + 1);
  FStack[N].Pen := Pen;
  FStack[N].Brush := Brush;
  FStack[N].Font := Font;
  FStack[N].MarkerSize := MarkerSize;
  FStack[N].Marker := Marker;
  FStack[N].Position := FPosition;
  FStack[N].HasPosition := FHasPosition;
  FStack[N].PixelScale := FPixelScale;
  FStack[N].Clip := FBitmap.ClipRect;
  FStack[N].XAxis := FXAxis;
  FStack[N].Coordinates := FCoordinates;
  FStack[N].YAxis := FYAxis;
end;

procedure TBGRAPlotCanvas.RestoreState;
var
  N: integer;
begin
  RequireActive;
  N := Length(FStack) - 1;
  if N < 0 then raise EBGRAPlotError.Create('RestoreState stack is empty');
  FXAxis := FStack[N].XAxis;
  FYAxis := FStack[N].YAxis;
  FCoordinates := FStack[N].Coordinates;
  SelectTransform; // resolve the saved axes against the current session
  Pen := FStack[N].Pen;
  Brush := FStack[N].Brush;
  Font := FStack[N].Font;
  MarkerSize := FStack[N].MarkerSize;
  Marker := FStack[N].Marker;
  FPosition := FStack[N].Position;
  FHasPosition := FStack[N].HasPosition;
  FPixelScale := FStack[N].PixelScale;
  FBitmap.ClipRect := FStack[N].Clip;
  SetLength(FStack, N);
end;

function TBGRAPlotCanvas.WorldToScreen(const P: TBGRAPlotPoint): TPointF;
begin
  RequireActive;
  Result := Map(P);
end;

function TBGRAPlotCanvas.ScreenToWorld(const P: TPointF): TBGRAPlotPoint;
begin
  RequireActive;
  Result := FTransform.ScreenToWorld(PlotPoint(P.X, P.Y));
end;

procedure TBGRAPlotCanvas.MoveTo(X, Y: double);
begin
  RequireActive;
  FPosition := PlotPoint(X, Y);
  FHasPosition := FTransform.ValidPoint(FPosition);
end;

procedure TBGRAPlotCanvas.LineTo(X, Y: double);
begin
  RequireActive;
  if FHasPosition then Line(FPosition.X, FPosition.Y, X, Y);
  MoveTo(X, Y);
end;

procedure TBGRAPlotCanvas.AppendEdge(const A, B: TBGRAPlotPoint;
  var Points: ArrayOfTPointF; var Count: integer; Depth: integer);
var
  M: TBGRAPlotPoint;
  P, Q, S: TPointF;
  DX, DY, Distance, Len: double;
begin
  Q := Map(B);
  if not FTransform.IsLinear and (Depth < 16) then
  begin
    M := PlotPoint(A.X / 2 + B.X / 2, A.Y / 2 + B.Y / 2);
    P := Map(A);
    S := Map(M);
    DX := Q.X - P.X;
    DY := Q.Y - P.Y;
    Len := Hypot(DX, DY);
    if Len > 0 then Distance := Abs(DX * (P.Y - S.Y) - (P.X - S.X) * DY) / Len
    else
      Distance := 0;
    if Distance > 0.25 then
    begin
      AppendEdge(A, M, Points, Count, Depth + 1);
      AppendEdge(M, B, Points, Count, Depth + 1);
      Exit;
    end;
  end;
  if Count >= 1048576 then raise EBGRAPlotError.Create(
      'Path tessellation budget exceeded');
  if Count = Length(Points) then SetLength(Points, Max(16, Count * 2));
  Points[Count] := Q;
  Inc(Count);
end;

procedure TBGRAPlotCanvas.Line(X1, Y1, X2, Y2: double);
begin
  Polyline([PlotPoint(X1, Y1), PlotPoint(X2, Y2)]);
end;

procedure TBGRAPlotCanvas.Polyline(const Points: array of TBGRAPlotPoint);
var
  I, N: integer;
  P: ArrayOfTPointF;
  A, B, Last: TBGRAPlotPoint;
  Bounds: TBGRAPlotBounds;

  procedure Flush;
  begin
    if N >= 2 then FBitmap.DrawPolyLineAntialias(Slice(P, N), Pen.Color, Pen.Width);
    N := 0;
  end;

begin
  P := nil;
  RequireActive;
  ValidateStyle;
  if not Pen.Visible or (Pen.Width = 0) or (Length(Points) < 2) then Exit;
  Bounds := ClipBounds;
  SetLength(P, Max(16, Length(Points)));
  N := 0;
  Last := PlotPoint(0, 0);
  for I := 1 to High(Points) do
  begin
    A := Points[I - 1];
    B := Points[I];
    if not FTransform.ValidPoint(A) or not FTransform.ValidPoint(B) or
      not PlotClipSegment(A, B, Bounds) then
    begin
      Flush;
      Continue;
    end;
    // Keep joins within visible runs, but never bridge gaps or offscreen excursions.
    if (N > 0) and ((A.X <> Last.X) or (A.Y <> Last.Y)) then Flush;
    if N = 0 then
    begin
      P[0] := Map(A);
      N := 1;
    end;
    AppendEdge(A, B, P, N);
    Last := B;
  end;
  Flush;
end;

procedure TBGRAPlotCanvas.Polygon(const Points: array of TBGRAPlotPoint);
var
  I, N: integer;
  P: ArrayOfTPointF;
  Clipped, Outline: TBGRAPlotPoints;
  Bounds: TBGRAPlotBounds;
  NeedsClip: boolean;
  OldFill: TFillMode;
begin
  P := nil;
  Outline := nil;
  RequireActive;
  ValidateStyle;
  if Length(Points) < 3 then Exit;
  // Invalid closed geometry is omitted as a whole; never bridge over NaN.
  for I := 0 to High(Points) do
    if not FTransform.ValidPoint(Points[I]) then Exit;
  Bounds := ClipBounds;
  NeedsClip := False;
  for I := 0 to High(Points) do
    if not InsideClip(Points[I], Bounds) then NeedsClip := True;
  if NeedsClip then Clipped := PlotClipPolygon(Points, Bounds)
  else
  begin
    SetLength(Clipped, Length(Points));
    for I := 0 to High(Points) do Clipped[I] := Points[I];
  end;
  if Length(Clipped) < 3 then Exit;
  SetLength(P, Length(Clipped));
  N := 1;
  P[0] := Map(Clipped[0]);
  for I := 1 to High(Clipped) do AppendEdge(Clipped[I - 1], Clipped[I], P, N);
  AppendEdge(Clipped[High(Clipped)], Clipped[0], P, N);
  SetLength(P, N);
  OldFill := FBitmap.FillMode;
  FBitmap.FillMode := fmAlternate;
  try
    PaintPolygon(P, not NeedsClip);
    if NeedsClip then
    begin
      // Clip-generated closing edges belong to the fill, not to the outline.
      SetLength(Outline, Length(Points) + 1);
      for I := 0 to High(Points) do Outline[I] := Points[I];
      Outline[High(Outline)] := Points[0];
      Polyline(Outline);
    end;
  finally
    FBitmap.FillMode := OldFill;
  end;
end;

procedure TBGRAPlotCanvas.Rectangle(X1, Y1, X2, Y2: double);
begin
  Polygon([PlotPoint(X1, Y1), PlotPoint(X2, Y1), PlotPoint(X2, Y2),
    PlotPoint(X1, Y2)]);
end;

procedure TBGRAPlotCanvas.Ellipse(CX, CY, RX, RY: double);
var
  P, Q: TBGRAPlotPoint;
  Points: TBGRAPlotPoints;
  Bounds: TBGRAPlotBounds;
  I, N: integer;
  A, Extent: double;
begin
  Points := nil;
  RequireActive;
  ValidateStyle;
  if not (PlotFinite(RX) and PlotFinite(RY)) or (RX <= 0) or (RY <= 0) then
    raise EBGRAPlotError.Create('Ellipse radii must be finite and positive');
  if not FTransform.ValidPoint(PlotPoint(CX, CY)) then Exit;
  Bounds := ClipBounds;
  if (CX + RX < Bounds.XMin) or (CX - RX > Bounds.XMax) or
    (CY + RY < Bounds.YMin) or (CY - RY > Bounds.YMax) then Exit;
  if not FTransform.ValidPoint(PlotPoint(CX - RX, CY - RY)) or not
    FTransform.ValidPoint(PlotPoint(CX + RX, CY + RY)) then Exit;
  P := FTransform.WorldToScreen(PlotPoint(CX - RX, CY - RY));
  Q := FTransform.WorldToScreen(PlotPoint(CX + RX, CY + RY));
  Extent := Max(Abs(Q.X - P.X), Abs(Q.Y - P.Y));
  if not FTransform.IsLinear or (Extent > 10000) or (Abs(P.X) > 1000000) or
    (Abs(P.Y) > 1000000) or (Abs(Q.X) > 1000000) or (Abs(Q.Y) > 1000000) then
  begin
    N := Max(128, Ceil(Min(65536, 2 * Pi * Sqrt(Extent))));
    SetLength(Points, N);
    for I := 0 to N - 1 do
    begin
      A := 2 * Pi * I / N;
      Points[I] := PlotPoint(CX + RX * Cos(A), CY + RY * Sin(A));
    end;
    Polygon(Points);
    Exit;
  end;
  P := FTransform.WorldToScreen(PlotPoint(CX, CY));
  Q := FTransform.WorldToScreen(PlotPoint(CX + RX, CY + RY));
  PaintEllipse(P.X, P.Y, Abs(Q.X - P.X), Abs(Q.Y - P.Y), True);
end;

procedure TBGRAPlotCanvas.Circle(CX, CY, Radius: double);
begin
  Ellipse(CX, CY, Radius, Radius);
end;

procedure TBGRAPlotCanvas.DrawPoint(X, Y: double);
var
  P: TPointF;
begin
  RequireActive;
  ValidateStyle;
  if not FTransform.ValidPoint(PlotPoint(X, Y)) or not
    InsideClip(PlotPoint(X, Y), ClipBounds) then Exit;
  P := Map(PlotPoint(X, Y));
  PaintMarker(P.X, P.Y);
end;

procedure TBGRAPlotCanvas.DrawMarkers(const Points: array of TBGRAPlotPoint);
var
  B: TBGRAPlotBounds;
  P: TPointF;
  I: integer;
begin
  RequireActive;
  ValidateStyle;
  B := ClipBounds;
  for I := 0 to High(Points) do
    if FTransform.ValidPoint(Points[I]) and InsideClip(Points[I], B) then
    begin
      P := Map(Points[I]);
      PaintMarker(P.X, P.Y);
    end;
end;

procedure TBGRAPlotCanvas.PaintMarker(X, Y: single);
var
  R, H: single;
  Fill: TBGRAPixel;

  procedure Shape(const Points: array of TPointF);
  begin
    FBitmap.DrawPolygonAntialias(Points, StrokeColor, Pen.Width, Fill);
  end;

  procedure Stroke(DX, DY: single);
  begin
    FBitmap.DrawLineAntialias(X - DX, Y - DY, X + DX, Y + DY, StrokeColor, Pen.Width);
  end;

begin
  R := MarkerSize / 2;
  FBitmap.PenStyle := psSolid;
  try
    Fill := FillColor;
    H := R * 0.866;
    case Marker of
      pmCircle: PaintEllipse(X, Y, R, R, False);
      pmSquare: Shape([PointF(X - R * 0.85, Y - R * 0.85),
          PointF(X + R * 0.85, Y - R * 0.85), PointF(X + R * 0.85, Y + R * 0.85),
          PointF(X - R * 0.85, Y + R * 0.85)]);
      pmDiamond: Shape([PointF(X, Y - R), PointF(X + R, Y), PointF(X, Y + R),
          PointF(X - R, Y)]);
      pmTriangle: Shape([PointF(X, Y - R), PointF(X + H, Y + R / 2),
          PointF(X - H, Y + R / 2)]);
      pmTriangleDown: Shape([PointF(X, Y + R), PointF(X + H, Y - R / 2),
          PointF(X - H, Y - R / 2)]);
      pmCross: begin
        Stroke(R * 0.707, R * 0.707);
        Stroke(R * 0.707, -R * 0.707);
      end;
      pmPlus: begin
        Stroke(R, 0);
        Stroke(0, R);
      end;
      pmStar: begin
        Stroke(0, R);
        Stroke(H, R / 2);
        Stroke(H, -R / 2);
      end;
    end;
  finally
    FBitmap.PenStyle := Pen.Style;
  end;
end;

procedure TBGRAPlotCanvas.RoundRect(X1, Y1, X2, Y2: double; ARadius: single);
var
  P, Q: TPointF;
  L, T, R, B, M, Rad: single;
  C: TRect;
begin
  RequireActive;
  ValidateStyle;
  if not PlotFinite(ARadius) or (ARadius < 0) then
    raise EBGRAPlotError.Create('Invalid corner radius');
  if not (FTransform.ValidPoint(PlotPoint(X1, Y1)) and
    FTransform.ValidPoint(PlotPoint(X2, Y2))) then Exit;
  { Monotonic scales keep rectangles axis-aligned on the screen. }
  with FTransform.WorldToScreen(PlotPoint(X1, Y1)) do P := PointF(X, Y);
  with FTransform.WorldToScreen(PlotPoint(X2, Y2)) do Q := PointF(X, Y);
  L := Min(P.X, Q.X);
  R := Max(P.X, Q.X);
  T := Min(P.Y, Q.Y);
  B := Max(P.Y, Q.Y);
  { Far outside corners do not change the visible part. }
  C := FBitmap.ClipRect;
  M := ARadius + Pen.Width + 2;
  if (R < C.Left - M) or (L > C.Right + M) or (B < C.Top - M) or (T > C.Bottom + M) then
    Exit;
  L := Max(L, C.Left - M);
  R := Min(R, C.Right + M);
  T := Max(T, C.Top - M);
  B := Min(B, C.Bottom + M);
  Rad := Min(ARadius, Min(R - L, B - T) / 2);
  PaintRoundRect(RectF(L, T, R, B), Rad);
end;

procedure TBGRAPlotCanvas.PixelLine(const A, B: TPointF);
begin
  RequireActive;
  ValidateStyle;
  if not Pen.Visible or (Pen.Width = 0) then Exit;
  if (Abs(A.X) > 10000000) or (Abs(A.Y) > 10000000) or (Abs(B.X) > 10000000) or
    (Abs(B.Y) > 10000000) then Exit;
  FBitmap.DrawLineAntialias(A.X, A.Y, B.X, B.Y, Pen.Color, Pen.Width);
end;

procedure TBGRAPlotCanvas.PixelArrowHead(const Tip, From: TPointF;
  AStyle: TBGRAPlotArrow; ASize: single);
var
  UX, UY, L, W: single;
  Base: TPointF;
begin
  RequireActive;
  ValidateStyle;
  if (AStyle = paNone) or not Pen.Visible or (Pen.Color.alpha = 0) then Exit;
  if not PlotFinite(ASize) or (ASize <= 0) or (ASize > 100000) then
    raise EBGRAPlotError.Create('Invalid arrow size');
  if (Abs(Tip.X) > 10000000) or (Abs(Tip.Y) > 10000000) then Exit;
  UX := Tip.X - From.X;
  UY := Tip.Y - From.Y;
  L := Hypot(UX, UY);
  if not PlotFinite(L) or (L <= 0) then Exit;
  UX := UX / L;
  UY := UY / L;
  Base := PointF(Tip.X - UX * ASize, Tip.Y - UY * ASize);
  W := ASize * 0.35;
  FBitmap.PenStyle := psSolid;
  try
    case AStyle of
      paTriangle: FBitmap.FillPolyAntialias(
          [Tip, PointF(Base.X - UY * W, Base.Y + UX * W), PointF(Base.X +
          UY * W, Base.Y - UX * W)], Pen.Color);
      paOpen: FBitmap.DrawPolyLineAntialias(
          [PointF(Base.X - UY * W, Base.Y + UX * W), Tip, PointF(Base.X +
          UY * W, Base.Y - UX * W)], Pen.Color, Max(Pen.Width, 1));
      paBar: FBitmap.DrawLineAntialias(Tip.X - UY * ASize / 2, Tip.Y + UX * ASize / 2,
          Tip.X + UY * ASize / 2, Tip.Y - UX * ASize / 2, Pen.Color, Max(Pen.Width, 1));
      paTick: FBitmap.DrawLineAntialias(
          Tip.X - (UX + UY) * ASize * 0.354, Tip.Y - (UY - UX) * ASize * 0.354,
          Tip.X + (UX + UY) * ASize * 0.354, Tip.Y + (UY - UX) * ASize * 0.354,
          Pen.Color, Max(Pen.Width, 1));
    end;
  finally
    FBitmap.PenStyle := Pen.Style;
  end;
end;

procedure TBGRAPlotCanvas.ArrowHead(const Tip, From: TBGRAPlotPoint;
  AStyle: TBGRAPlotArrow; ASize: single);
var
  Near, P, Q: TBGRAPlotPoint;
  TipPx: TPointF;
  DX, DY, L: double;
begin
  RequireActive;
  if (AStyle = paNone) or not FTransform.ValidPoint(Tip) then Exit;
  if not InsideClip(Tip, ClipBounds) then Exit;
  { Direction of the line at the tip: on nonlinear scales the chord to a far
    From would not be tangent. }
  Near := PlotPoint(Tip.X + (From.X - Tip.X) * 1e-3, Tip.Y + (From.Y - Tip.Y) * 1e-3);
  if not FTransform.ValidPoint(Near) then Exit;
  { Only the direction is needed: Near may map outside the renderer range on a
    deep zoom, so normalize in double and pass a point 1 px behind the tip.
    TipPx is rounded to single: its difference from Q is not a direction. }
  TipPx := Map(Tip);
  P := FTransform.WorldToScreen(Tip);
  Q := FTransform.WorldToScreen(Near);
  DX := P.X - Q.X;
  DY := P.Y - Q.Y;
  L := Hypot(DX, DY);
  if not PlotFinite(L) or (L <= 0) then Exit;
  PixelArrowHead(TipPx, PointF(TipPx.X - DX / L, TipPx.Y - DY / L), AStyle, ASize);
end;

procedure TBGRAPlotCanvas.Arc(CX, CY, RX, RY, StartAngle, SweepAngle: double);
var
  I, N: integer;
  A, Radius: double;
  P, Q: TBGRAPlotPoint;
  Points: TBGRAPlotPoints;
  ScreenPoints: ArrayOfTPointF;
  Swap: TPointF;
begin
  Points := nil;
  RequireActive;
  ValidateStyle;
  if not (PlotFinite(RX) and PlotFinite(RY) and PlotFinite(StartAngle) and
    PlotFinite(SweepAngle)) or (RX <= 0) or (RY <= 0) or (Abs(SweepAngle) > 2 * Pi) then
    raise EBGRAPlotError.Create('Invalid arc (maximum sweep is 2*pi)');
  if (SweepAngle = 0) or not PlotPointFinite(PlotPoint(CX, CY)) then Exit;
  { The screen path below assumes upright axes. }
  if not FTransform.IsLinear or FTransform.InvertX or FTransform.InvertY then
    N := Max(32, Ceil(Abs(SweepAngle) / (2 * Pi) * 2048))
  else
  begin
    P := FTransform.WorldToScreen(PlotPoint(CX, CY));
    Q := FTransform.WorldToScreen(PlotPoint(CX + RX, CY + RY));
    Radius := Max(Abs(Q.X - P.X), Abs(Q.Y - P.Y));
    A := ArcTan2(Sin(StartAngle), Cos(StartAngle));
    if SweepAngle < 0 then A := A + SweepAngle;
    if (Abs(P.X) <= 1000000) and (Abs(P.Y) <= 1000000) and
      (Radius <= 1000000) and ((single(A) <> single(A + Abs(SweepAngle))) or
      (Abs(SweepAngle) > Pi)) then
    begin
      // BGRAPath uses screen Y down; reverse clockwise paths to preserve dash phase.
      ScreenPoints := ComputeArcRad(P.X, P.Y, Abs(Q.X - P.X),
        Abs(Q.Y - P.Y), A, A + Abs(SweepAngle));
      if SweepAngle < 0 then
        for I := 0 to Length(ScreenPoints) div 2 - 1 do
        begin
          Swap := ScreenPoints[I];
          ScreenPoints[I] := ScreenPoints[High(ScreenPoints) - I];
          ScreenPoints[High(ScreenPoints) - I] := Swap;
        end;
      if Pen.Visible and (Pen.Width > 0) then
        FBitmap.DrawPolyLineAntialias(ScreenPoints, Pen.Color, Pen.Width);
      Exit;
    end;
    // Retain Double for distant geometry and sweeps rounded to zero in Single.
    N := Max(1, Ceil(Min(65536, Abs(SweepAngle) * Sqrt(Max(1, Radius)))));
  end;
  N := Min(N, 65536);
  SetLength(Points, N + 1);
  for I := 0 to N do
  begin
    A := StartAngle + SweepAngle * I / N;
    Points[I] := PlotPoint(CX + RX * Cos(A), CY + RY * Sin(A));
  end;
  Polyline(Points);
end;

procedure TBGRAPlotCanvas.Bezier(const P0, P1, P2, P3: TBGRAPlotPoint);
var
  Curve: TCubicBezierCurve;
  Points: ArrayOfTPointF;
  WorldPoints: TBGRAPlotPoints;
  N: integer;

  function SafePoint(const P: TBGRAPlotPoint): boolean;
  var
    Q: TBGRAPlotPoint;
  begin
    Q := FTransform.WorldToScreen(P);
    Result := (Abs(Q.X) <= 1000000) and (Abs(Q.Y) <= 1000000);
  end;

  function Mid(const A, B: TBGRAPlotPoint): TBGRAPlotPoint;
  begin
    Result := PlotPoint(A.X / 2 + B.X / 2, A.Y / 2 + B.Y / 2);
  end;

  function Eval(const A, B, C, D: TBGRAPlotPoint; T: double): TBGRAPlotPoint;
  var
    U: double;
  begin
    U := 1 - T;
    Result := PlotPoint(A.X * U * U * U + 3 * B.X * U * U * T + 3 *
      C.X * U * T * T + D.X * T * T * T, A.Y * U * U * U + 3 * B.Y *
      U * U * T + 3 * C.Y * U * T * T + D.Y * T * T * T);
  end;

  procedure Flatten(const A, B, C, D: TBGRAPlotPoint; Depth: integer);
  var
    AB, BC, CD, ABC, BCD, M: TBGRAPlotPoint;
    P, Q, U, V: TBGRAPlotPoint;
    DX, DY, L, Error: double;

    function Distance(const S: TBGRAPlotPoint): double;
    begin
      if L > 0 then Result := Abs((DX / L) * (P.Y - S.Y) - (P.X - S.X) * (DY / L))
      else
        Result := Hypot(S.X - P.X, S.Y - P.Y);
    end;

  begin
    P := FTransform.WorldToScreen(A);
    Q := FTransform.WorldToScreen(D);
    U := FTransform.WorldToScreen(B);
    V := FTransform.WorldToScreen(C);
    DX := Q.X - P.X;
    DY := Q.Y - P.Y;
    L := Hypot(DX, DY);
    Error := Max(Distance(U), Distance(V));
    AB := Mid(A, B);
    BC := Mid(B, C);
    CD := Mid(C, D);
    ABC := Mid(AB, BC);
    BCD := Mid(BC, CD);
    M := Mid(ABC, BCD);
    // Under log mapping, transformed control points alone do not describe the
    // transformed world-space Bezier. Inspect actual curve samples as well.
    Error := Max(Error, Distance(FTransform.WorldToScreen(M)));
    Error := Max(Error, Distance(FTransform.WorldToScreen(Eval(A, B, C, D, 0.25))));
    Error := Max(Error, Distance(FTransform.WorldToScreen(Eval(A, B, C, D, 0.75))));
    if (Depth < 16) and (Error > 0.25) then
    begin
      Flatten(A, AB, ABC, M, Depth + 1);
      Flatten(M, BCD, CD, D, Depth + 1);
    end
    else
    begin
      if N = Length(WorldPoints) then SetLength(WorldPoints, Max(16, N * 2));
      WorldPoints[N] := D;
      Inc(N);
    end;
  end;

begin
  RequireActive;
  ValidateStyle;
  if not (FTransform.ValidPoint(P0) and FTransform.ValidPoint(P1) and
    FTransform.ValidPoint(P2) and FTransform.ValidPoint(P3)) then Exit;
  if FTransform.IsLinear and SafePoint(P0) and SafePoint(P1) and
    SafePoint(P2) and SafePoint(P3) then
  begin
    Curve := BezierCurve(Map(P0), Map(P1), Map(P2), Map(P3));
    Points := ComputeBezierCurve(Curve, 0.25);
  end
  else
  begin
    SetLength(WorldPoints, 16);
    WorldPoints[0] := P0;
    N := 1;
    Flatten(P0, P1, P2, P3, 0);
    SetLength(WorldPoints, N);
    Polyline(WorldPoints);
    Exit;
  end;
  if Pen.Visible and (Pen.Width > 0) then
    FBitmap.DrawPolyLineAntialias(Points, Pen.Color, Pen.Width);
end;

procedure TBGRAPlotCanvas.TextOut(X, Y: double; const S: string;
  OffsetX: double; OffsetY: double);
var
  P: TBGRAPlotPoint;
begin
  RequireActive;
  if not PlotFinite(OffsetX) or not PlotFinite(OffsetY) or
    (Abs(OffsetX) > 1000000) or (Abs(OffsetY) > 1000000) then
    raise EBGRAPlotError.Create('Invalid plot font');
  if not FTransform.ValidPoint(PlotPoint(X, Y)) then Exit;
  P := FTransform.WorldToScreen(PlotPoint(X, Y));
  if (Abs(P.X) > 10000000) or (Abs(P.Y) > 10000000) then Exit;
  PixelText(P.X + OffsetX * FPixelScale, P.Y + OffsetY * FPixelScale, S);
end;

function TBGRAPlotCanvas.TextExtent(const S: string): TSize;
begin
  RequireActive;
  if (Font.Height <= 0) or (Font.Height > 10000) then
    raise EBGRAPlotError.Create('Invalid plot font');
  FBitmap.FontName := Font.Name;
  FBitmap.FontHeight := Font.Height;
  FBitmap.FontStyle := Font.Style;
  Result := FBitmap.TextSize(S);
end;

procedure TBGRAPlotCanvas.PixelText(X, Y: single; const S: string);
var
  P: TBGRAPlotPoint;
  Size: TSize;
  DY, CosR, SinR, U0, Pad: double;
  Box: array[0..3] of TPointF;

  function Corner(U, V: double): TPointF;
  begin
    { U along the text, V downwards in the text. }
    Result := PointF(P.X + U * CosR + V * SinR, P.Y - U * SinR + V * CosR);
  end;

begin
  RequireActive;
  if (Font.Height <= 0) or (Font.Height > 10000) or not PlotFinite(Font.Rotation) then
    raise EBGRAPlotError.Create('Invalid plot font');
  P := PlotPoint(X, Y);
  if not PlotPointFinite(P) or (Abs(P.X) > 10000000) or (Abs(P.Y) > 10000000) then Exit;
  Size := TextExtent(S);
  CosR := Cos(Font.Rotation);
  SinR := Sin(Font.Rotation);
  DY := 0;
  if Font.Layout = tlCenter then DY := -Size.cy / 2
  else if Font.Layout = tlBottom then DY := -Size.cy;
  P.X := P.X + DY * SinR;
  P.Y := P.Y + DY * CosR;
  if Brush.Visible and (Brush.Style <> bsClear) and (S <> '') then
  begin
    case Font.Alignment of
      taCenter: U0 := -Size.cx / 2;
      taRightJustify: U0 := -Size.cx;
      else
        U0 := 0;
    end;
    Pad := 3 * FPixelScale;
    Box[0] := Corner(U0 - Pad, -Pad);
    Box[1] := Corner(U0 + Size.cx + Pad, -Pad);
    Box[2] := Corner(U0 + Size.cx + Pad, Size.cy + Pad);
    Box[3] := Corner(U0 - Pad, Size.cy + Pad);
    if Brush.Style = bsSolid then FBitmap.FillPolyAntialias(Box, Brush.Color)
    else
      FBitmap.FillPolyAntialias(Box, PatternTexture);
  end;
  FBitmap.TextOutAngle(P.X, P.Y, Round(Frac(Font.Rotation / (2 * Pi)) * 3600),
    S, Font.Color, Font.Alignment);
end;

procedure TBGRAPlotCanvas.PixelMarker(X, Y: single);
begin
  RequireActive;
  ValidateStyle;
  PaintMarker(X, Y);
end;

procedure TBGRAPlotCanvas.PixelRectangle(const R: TRectF; ARadius: single);
var
  P: array[0..3] of TPointF;
begin
  RequireActive;
  ValidateStyle;
  if not PlotFinite(ARadius) or (ARadius < 0) then
    raise EBGRAPlotError.Create('Invalid corner radius');
  if ARadius > 0 then
  begin
    PaintRoundRect(R, ARadius);
    Exit;
  end;
  P[0] := PointF(R.Left, R.Top);
  P[1] := PointF(R.Right, R.Top);
  P[2] := PointF(R.Right, R.Bottom);
  P[3] := PointF(R.Left, R.Bottom);
  PaintPolygon(P, True);
end;

procedure TBGRAPlotCanvas.PaintPolygon(const Points: array of TPointF; AOutline: boolean);
begin
  if Brush.Visible and not (Brush.Style in [bsSolid, bsClear]) then
  begin
    FBitmap.FillPolyAntialias(Points, PatternTexture);
    if AOutline then FBitmap.DrawPolygonAntialias(Points, StrokeColor, Pen.Width);
  end
  else if not AOutline or (StrokeColor.alpha = 0) then
  begin
    if FillColor.alpha > 0 then FBitmap.FillPolyAntialias(Points, FillColor);
  end
  else
    FBitmap.DrawPolygonAntialias(Points, StrokeColor, Pen.Width, FillColor);
end;

procedure TBGRAPlotCanvas.PaintRoundRect(const R: TRectF; Radius: single);
begin
  if Brush.Visible and not (Brush.Style in [bsSolid, bsClear]) then
  begin
    FBitmap.FillRoundRectAntialias(R.Left, R.Top, R.Right, R.Bottom, Radius, Radius,
      PatternTexture);
    FBitmap.RoundRectAntialias(R.Left, R.Top, R.Right, R.Bottom, Radius, Radius,
      StrokeColor, Pen.Width);
  end
  else if StrokeColor.alpha = 0 then
    FBitmap.FillRoundRectAntialias(R.Left, R.Top, R.Right, R.Bottom, Radius, Radius, FillColor)
  else
    FBitmap.RoundRectAntialias(R.Left, R.Top, R.Right, R.Bottom, Radius, Radius,
      StrokeColor, Pen.Width, FillColor);
end;

procedure TBGRAPlotCanvas.DrawBitmap(ABitmap: TBGRABitmap;
  const Bounds: TBGRAPlotBounds);
begin
  if ABitmap = nil then raise EBGRAPlotError.Create('Bitmap source is nil');
  DrawBitmapRegion(ABitmap, Rect(0, 0, ABitmap.Width, ABitmap.Height), Bounds);
end;

procedure TBGRAPlotCanvas.DrawBitmapRegion(ABitmap: TBGRABitmap;
  const SourceRect: TRect; const Bounds: TBGRAPlotBounds);
var
  T: TBGRAPlotTransform;
  R: TRect;
  X, Y, SX, SY: integer;
  P: TBGRAPlotPoint;
  XMap: array of integer;
begin
  XMap := nil;
  RequireActive;
  if (ABitmap = nil) or (ABitmap = FBitmap) then
    raise EBGRAPlotError.Create('Bitmap source must be a separate valid bitmap');
  if (SourceRect.Left < 0) or (SourceRect.Top < 0) or
    (SourceRect.Right > ABitmap.Width) or (SourceRect.Bottom > ABitmap.Height) or
    (SourceRect.Right <= SourceRect.Left) or (SourceRect.Bottom <= SourceRect.Top) then
    raise EBGRAPlotError.Create('Invalid source rectangle');
  T := Default(TBGRAPlotTransform);
  T.Configure(Bounds, Rect(0, 0, 1, 1)); // validate without changing session
  if (ABitmap.Width = 0) or (ABitmap.Height = 0) then Exit;
  R := FBitmap.ClipRect;
  SetLength(XMap, Max(0, R.Right - R.Left));
  // Separable axis mapping: expensive inverse log transforms are O(W+H),
  // not O(W*H). The raster remains nearest-cell sampled in world coordinates.
  for X := R.Left to R.Right - 1 do
  begin
    P := FTransform.ScreenToWorld(PlotPoint(X, R.Top));
    if (P.X < Bounds.XMin) or (P.X >= Bounds.XMax) then XMap[X - R.Left] := -1
    else
      XMap[X - R.Left] := SourceRect.Left + Floor(
        (P.X - Bounds.XMin) / (Bounds.XMax - Bounds.XMin) *
        (SourceRect.Right - SourceRect.Left));
  end;
  for Y := R.Top to R.Bottom - 1 do
  begin
    P := FTransform.ScreenToWorld(PlotPoint(R.Left, Y));
    if (P.Y < Bounds.YMin) or (P.Y >= Bounds.YMax) then Continue;
    SY := SourceRect.Bottom - 1 - Floor((P.Y - Bounds.YMin) /
      (Bounds.YMax - Bounds.YMin) * (SourceRect.Bottom - SourceRect.Top));
    for X := R.Left to R.Right - 1 do
    begin
      SX := XMap[X - R.Left];
      if SX >= 0 then FBitmap.DrawPixel(X, Y, ABitmap.GetPixel(SX, SY),
          dmDrawWithTransparency);
    end;
  end;
end;

procedure TBGRAPlotCanvas.FillRange(X1, X2, Lower, Upper: double);
var
  B: TBGRAPlotBounds;
  P, Q: TBGRAPlotPoint;
  R, C: TRect;
begin
  B := ClipBounds;
  if (X2 < B.XMin) or (X1 >= B.XMax) or (Upper < B.YMin) or (Lower > B.YMax) then
    Exit;
  { Clip in world space before mapping: safe for log axes and large levels. }
  X1 := Max(X1, B.XMin);
  X2 := Min(X2, B.XMax);
  Lower := Max(Lower, B.YMin);
  Upper := Min(Upper, B.YMax);
  P := FTransform.WorldToScreen(PlotPoint(X1, Upper));
  Q := FTransform.WorldToScreen(PlotPoint(X2, Lower));
  { Top-left and bottom-right corners, also on inverted axes. }
  if P.X > Q.X then
  begin
    X1 := P.X;
    P.X := Q.X;
    Q.X := X1;
  end;
  if P.Y > Q.Y then
  begin
    X1 := P.Y;
    P.Y := Q.Y;
    Q.Y := X1;
  end;
  C := FBitmap.ClipRect;
  R.Left := Max(C.Left, Round(P.X));
  R.Right := Min(C.Right, Max(R.Left + 1, Round(Q.X)));
  R.Top := Max(C.Top, Min(C.Bottom - 1, Round(P.Y)));
  R.Bottom := Min(C.Bottom, Max(R.Top + 1, Round(Q.Y) + 1));
  if (R.Right > R.Left) and (R.Bottom > R.Top) then
    FBitmap.FillRect(R.Left, R.Top, R.Right, R.Bottom, Brush.Color, dmDrawWithTransparency);
end;

procedure TBGRAPlotCanvas.RangeBars(const X, Lower, Upper: array of double;
  Width: double);
var
  I: integer;
  X1, X2: double;
begin
  RequireActive;
  if (Length(X) <> Length(Lower)) or (Length(X) <> Length(Upper)) or
    not PlotFinite(Width) or (Width < 0) then
    raise EBGRAPlotError.Create('Invalid range arrays or width');
  if not Brush.Visible then Exit;
  for I := 0 to High(X) do
    if PlotFinite(X[I]) and PlotFinite(Lower[I]) and PlotFinite(Upper[I]) and
      (Lower[I] <= Upper[I]) then
    begin
      X1 := X[I] - Width / 2;
      X2 := X[I] + Width / 2;
      if PlotFinite(X1) and PlotFinite(X2) then FillRange(X1, X2, Lower[I], Upper[I]);
    end;
end;

procedure TBGRAPlotCanvas.DrawMatrix(const Values: array of single;
  Rows, Columns, Stride: integer; const Bounds: TBGRAPlotBounds;
  AColorMap: TBGRAPlotColorMap; RangeMin, RangeMax: double;
  Sampling: TBGRAPlotMatrixSampling);
var
  T: TBGRAPlotTransform;
  R: TRect;
  X, Y, Row, Col, J, K: integer;
  P, Q: TBGRAPlotPoint;
  XFirst, XLast: array of integer;
  FirstRow, LastRow: integer;
  V, Peak: single;
  HasValue: boolean;

  procedure CellRange(A, B, Lo, Hi: double; Count: integer; out First, Last: integer);
  var
    U, W: double;
  begin
    First := 0;
    Last := -1;
    if (B <= Lo) or (A >= Hi) then Exit;
    U := EnsureRange((Max(A, Lo) - Lo) / (Hi - Lo), 0, 1);
    W := EnsureRange((Min(B, Hi) - Lo) / (Hi - Lo), 0, 1);
    First := EnsureRange(Floor(U * Count), 0, Count - 1);
    Last := EnsureRange(Ceil(W * Count) - 1, First, Count - 1);
  end;

begin
  XFirst := nil;
  XLast := nil;
  RequireActive;
  if (Rows <= 0) or (Columns <= 0) or (Stride < Columns) or
    (int64(Rows - 1) * Stride + Columns > Length(Values)) or (AColorMap = nil) then
    raise EBGRAPlotError.Create('Invalid matrix dimensions, stride or palette');
  T := Default(TBGRAPlotTransform);
  T.Configure(Bounds, Rect(0, 0, 1, 1));
  AColorMap.Map(0, RangeMin, RangeMax); // validate even if the matrix is offscreen
  R := FBitmap.ClipRect;
  if Sampling = msMaximum then
  begin
    { Sample every cell covered by the pixel footprint, not just its centre.
      Cached separable X ranges also support log axes and clipped viewports. }
    SetLength(XFirst, Max(0, R.Right - R.Left));
    SetLength(XLast, Length(XFirst));
    for X := R.Left to R.Right - 1 do
    begin
      P := FTransform.ScreenToWorld(PlotPoint(X - 0.5, R.Top));
      Q := FTransform.ScreenToWorld(PlotPoint(X + 0.5, R.Top));
      CellRange(Min(P.X, Q.X), Max(P.X, Q.X), Bounds.XMin, Bounds.XMax, Columns,
        XFirst[X - R.Left], XLast[X - R.Left]);
    end;
    for Y := R.Top to R.Bottom - 1 do
    begin
      P := FTransform.ScreenToWorld(PlotPoint(R.Left, Y + 0.5));
      Q := FTransform.ScreenToWorld(PlotPoint(R.Left, Y - 0.5));
      CellRange(Min(P.Y, Q.Y), Max(P.Y, Q.Y), Bounds.YMin, Bounds.YMax, Rows, FirstRow, LastRow);
      if LastRow < FirstRow then Continue;
      for X := R.Left to R.Right - 1 do
      begin
        K := X - R.Left;
        if XLast[K] < XFirst[K] then Continue;
        HasValue := False;
        Peak := 0;
        for Row := FirstRow to LastRow do
          for J := XFirst[K] to XLast[K] do
          begin
            V := Values[Row * Stride + J];
            if PlotFinite(V) then
            begin
              if not HasValue or (V > Peak) then Peak := V;
              HasValue := True;
            end;
          end;
        if HasValue then V := Peak
        else
          V := NaN;
        FBitmap.DrawPixel(X, Y, AColorMap.Map(V, RangeMin, RangeMax), dmDrawWithTransparency);
      end;
    end;
    Exit;
  end;
  for Y := R.Top to R.Bottom - 1 do
    for X := R.Left to R.Right - 1 do
    begin
      P := FTransform.ScreenToWorld(PlotPoint(X, Y));
      if (P.X < Bounds.XMin) or (P.X >= Bounds.XMax) or (P.Y < Bounds.YMin) or
        (P.Y >= Bounds.YMax) then Continue;
      { Just below the maximum the ratio can round to 1. }
      Col := Min(Columns - 1, Floor((P.X - Bounds.XMin) /
        (Bounds.XMax - Bounds.XMin) * Columns));
      Row := Min(Rows - 1, Floor((P.Y - Bounds.YMin) /
        (Bounds.YMax - Bounds.YMin) * Rows));
      FBitmap.DrawPixel(X, Y, AColorMap.Map(Values[Row * Stride + Col],
        RangeMin, RangeMax),
        dmDrawWithTransparency);
    end;
end;

end.
