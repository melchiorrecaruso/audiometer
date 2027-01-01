program test_plot_axes;

{$mode objfpc}{$H+}

uses Interfaces, Forms, SysUtils, Types, Graphics, BGRABitmap, BGRABitmapTypes,
  BGRAPlotter, BGRAPlotTypes, BGRAPlotTransform, BGRAPlotCanvas;

type
  TTestPlot = class(TBGRAPlotter)
    function RasterRect(W, H, DPI: integer): TRect;
  end;

function TTestPlot.RasterRect(W, H, DPI: integer): TRect;
begin
  Result := PlotAreaPixels(TransformsFor(W, H, DPI / 96)[xaPrimary, yaPrimary].PixelRect);
end;

{ Check both ends of all four axes halfway along the outward tick. Identify
  each pair by its line color, independently of fonts and widgetset metrics. }
procedure CheckCorners(Plot: TTestPlot; DPI, TickLength: integer);
const
  W = 640;
  H = 480;
var
  B: TBGRABitmap;
  R: TRect;
  PW, SW, HalfTick, L, T, Right, Bottom: integer;

  procedure CheckTick(PX, PY: integer; Primary: boolean);
  var
    P: TBGRAPixel;
    Found: boolean;
  begin
    P := B.GetPixel(PX, PY);
    if Primary then Found := (P.red > 200) and (P.blue < 50)
    else Found := (P.blue > 200) and (P.red < 50);
    if Found <> (TickLength > 0) then
      raise Exception.CreateFmt('Unexpected corner pixel at (%d,%d), DPI %d, TickLength %d',
        [PX, PY, DPI, TickLength]);
  end;

begin
  Plot.PrimaryAxes.Line.TickLength := TickLength;
  Plot.SecondaryAxes.Line.TickLength := TickLength;
  R := Plot.RasterRect(W, H, DPI);
  PW := Round(Plot.PrimaryAxes.Line.Width * DPI / 96);
  SW := Round(Plot.SecondaryAxes.Line.Width * DPI / 96);
  HalfTick := Round(4 * DPI / 96); // probe halfway along an 8px tick
  { One central pixel of each perpendicular axis stroke (outside R). }
  L := R.Left - 1 - (PW - 1) div 2;
  Right := R.Right + (SW - 1) div 2;
  T := R.Top - 1 - (SW - 1) div 2;
  Bottom := R.Bottom + (PW - 1) div 2;
  B := Plot.RenderToBitmap(W, H, DPI);
  try
    CheckTick(L, R.Bottom + PW + HalfTick, True);
    CheckTick(Right, R.Bottom + PW + HalfTick, True);
    CheckTick(L, R.Top - SW - HalfTick, False);
    CheckTick(Right, R.Top - SW - HalfTick, False);
    CheckTick(R.Left - PW - HalfTick, T, True);
    CheckTick(R.Left - PW - HalfTick, Bottom, True);
    CheckTick(R.Right + SW + HalfTick, T, False);
    CheckTick(R.Right + SW + HalfTick, Bottom, False);
  finally
    B.Free;
  end;
end;

procedure CheckAxisValues(Plot: TTestPlot);
var
  LabelValue: string;
begin
  Plot.PrimaryAxes.X.Ticks.IntegerOnly := True;
  if Length(Plot.PrimaryAxes.X.TickValues(0, 1e22)) < 2 then
    raise Exception.Create('Missing integer ticks for a large linear range');
  Plot.PrimaryAxes.X.Ticks.IntegerOnly := False;
  Plot.PrimaryAxes.Y.Ticks.TimeLabels := True;
  LabelValue := Plot.PrimaryAxes.Y.LabelText(-59.9999);
  if LabelValue <> '-1:00' then
    raise Exception.Create('Time label did not carry to the next minute: ' + LabelValue);
  LabelValue := Plot.PrimaryAxes.Y.LabelText(180000000000.0);
  if LabelValue <> '3000000000:00' then
    raise Exception.Create('Incorrect minutes for a long time range: ' + LabelValue);
  Plot.PrimaryAxes.Y.Ticks.TimeLabels := False;
end;

{ For interior rectangles on linear axes, world and pixel drawing must
  produce the same fill and outline, including patterned brushes. }
procedure CheckCanvasRectangles;
var
  C: TBGRAPlotCanvas;
  World, Pixels: TBGRABitmap;
  A, B: TPointF;
  Style: TBrushStyle;
  Radius, X, Y: integer;
begin
  World := TBGRABitmap.Create(64, 64);
  Pixels := TBGRABitmap.Create(64, 64);
  C := TBGRAPlotCanvas.Create;
  try
    C.Brush.Visible := True;
    C.Brush.Color := BGRAWhite;
    C.Brush.BackgroundColor := BGRA(30, 30, 30);
    C.Pen.Width := 2;
    for Style in [bsSolid, bsCross] do
      for Radius in [0, 4] do
      begin
        C.Brush.Style := Style;
        World.FillTransparent;
        Pixels.FillTransparent;
        C.BeginDraw(World, PlotBounds(0, 0, 64, 64), Rect(0, 0, 64, 64));
        try
          A := C.WorldToScreen(PlotPoint(10, 52));
          B := C.WorldToScreen(PlotPoint(50, 16));
          if Radius = 0 then C.Rectangle(10, 52, 50, 16)
          else C.RoundRect(10, 52, 50, 16, Radius);
        finally
          C.EndDraw;
        end;
        C.BeginDraw(Pixels, PlotBounds(0, 0, 64, 64), Rect(0, 0, 64, 64));
        try
          C.PixelRectangle(RectF(A, B), Radius);
        finally
          C.EndDraw;
        end;
        if World.GetPixel(32, 32).alpha = 0 then raise Exception.Create('Missing rectangle fill');
        for Y := 0 to 63 do
          for X := 0 to 63 do
            if World.GetPixel(X, Y) <> Pixels.GetPixel(X, Y) then
              raise Exception.CreateFmt('Rectangle mismatch at (%d,%d), radius %d, style %d',
                [X, Y, Radius, Ord(Style)]);
      end;
  finally
    C.Free;
    Pixels.Free;
    World.Free;
  end;
end;

procedure CheckCircleMarkerStyle;
var
  B: TBGRABitmap;
  C: TBGRAPlotCanvas;
  X, Y: integer;
begin
  B := TBGRABitmap.Create(64, 32);
  C := TBGRAPlotCanvas.Create;
  try
    C.BeginDraw(B, PlotBounds(0, 0, 64, 32), Rect(0, 0, 64, 32));
    try
      C.Marker := pmCircle;
      C.MarkerSize := 24;
      C.Brush.Visible := True;
      C.Brush.Color := BGRAWhite;
      C.Pen.Width := 3;
      C.PixelMarker(16, 16);
      C.Brush.Style := bsCross;
      C.Pen.Style := psDash;
      C.PixelMarker(48, 16);
      if B.PenStyle <> psDash then raise Exception.Create('Marker changed bitmap pen style');
      if B.GetPixel(48, 16) <> BGRAWhite then raise Exception.Create('Missing marker fill');
      for Y := 0 to 31 do
        for X := 0 to 31 do
          if B.GetPixel(X, Y) <> B.GetPixel(X + 32, Y) then
            raise Exception.Create('Circle marker depends on dash or pattern');
    finally
      C.EndDraw;
    end;
  finally
    C.Free;
    B.Free;
  end;
end;

procedure CheckClippedPolygon;
var
  B: TBGRABitmap;
  C: TBGRAPlotCanvas;
begin
  B := TBGRABitmap.Create(64, 64);
  C := TBGRAPlotCanvas.Create;
  try
    { The reciprocal Y axis cannot be extrapolated past its asymptote. This
      forces clipping to the world bounds, so a false closing edge is visible. }
    C.BeginDraw(B, PlotBounds(0, 1, 48, 100), Rect(8, 8, 56, 56),
      paFree, psLinear, psReciprocal);
    try
      C.Brush.Visible := True;
      C.Brush.Color := BGRAWhite;
      C.Pen.Color := BGRABlack;
      C.Pen.Width := 4;
      C.Polygon([PlotPoint(12, 1.25), PlotPoint(72, 1.25),
        PlotPoint(72, 5), PlotPoint(12, 5)]);
      if B.GetPixel(20, 32) <> BGRABlack then raise Exception.Create('Missing real outline');
      if B.GetPixel(55, 32) <> BGRAWhite then raise Exception.Create('False edge at clip limit');
      if B.GetPixel(56, 32).alpha <> 0 then raise Exception.Create('Fill outside viewport');
    finally
      C.EndDraw;
    end;
  finally
    C.Free;
    B.Free;
  end;
end;

procedure CheckSecondarySession;
var
  B: TBGRABitmap;
  C: TBGRAPlotCanvas;
  ExpectedY: single;
begin
  B := TBGRABitmap.Create(100, 100);
  C := TBGRAPlotCanvas.Create;
  try
    C.BeginDraw(B, PlotBounds(0, 0, 10, 10), Rect(0, 0, 100, 100));
    try
      ExpectedY := C.WorldToScreen(PlotPoint(5, 0.5)).Y; // 5% of the primary range
      C.SetSecondary(PlotBounds(0, 0, 100, 100), psLinear, psLinear);
      C.YAxis := yaSecondary;
      C.SaveState;
      C.Coordinates := pcControl;
      C.YAxis := yaPrimary;
      C.SetSecondary(PlotBounds(0, 0, 100, 1000), psLinear, psLinear);
      C.RestoreState;
      if (C.Coordinates <> pcData) or (C.YAxis <> yaSecondary) then
        raise Exception.Create('RestoreState lost axis selection');
      if Abs(C.WorldToScreen(PlotPoint(5, 50)).Y - ExpectedY) > 0.001 then
        raise Exception.Create('RestoreState reverted secondary range');
    finally
      C.EndDraw;
    end;
  finally
    C.Free;
    B.Free;
  end;
end;

procedure CheckNavigationDefault;
var
  Plot: TBGRAPlotter;
begin
  Plot := TBGRAPlotter.Create(nil);
  try
    Plot.Viewport.SetRanges(PlotBounds(0, 0, 8, 8), PlotBounds(0, 0, 8, 8));
    Plot.SetHomeView;
    Plot.ZoomAt(PlotPoint(4, 4), 2);
    Plot.PanBy(20, -20);
    if (Plot.Viewport.XMax <> 8) or (Plot.Viewport.YMin <> 0) then
      raise Exception.Create('Pan did not stop at home bounds');
    Plot.ZoomAt(PlotPoint(4, 4), 0.25);
    if (Plot.Viewport.XMin <> 0) or (Plot.Viewport.YMax <> 8) then
      raise Exception.Create('Zoom out did not stop at home bounds');
    Plot.Interaction.LimitToHome := False;
    Plot.PanBy(8, 0);
    if Plot.Viewport.XMax <> 16 then raise Exception.Create('Cannot pan beyond home after opt-out');
  finally
    Plot.Free;
  end;
end;

{ A short centered title and the upper Y tick labels occupy different
  columns. Showing the Y axes must not push the plot below the title. }
procedure CheckTitleSpacing;
var
  Plot: TTestPlot;
  DPI, Top: integer;
begin
  Plot := TTestPlot.Create(nil);
  try
    Plot.Title.Text := 'Title';
    Plot.SecondaryAxes.X.Visible := False;
    for DPI in [96, 192] do
    begin
      Plot.PrimaryAxes.Y.Visible := False;
      Plot.SecondaryAxes.Y.Visible := False;
      Top := Plot.RasterRect(640, 480, DPI).Top;
      Plot.PrimaryAxes.Y.Visible := True;
      Plot.SecondaryAxes.Y.Visible := True;
      if Plot.RasterRect(640, 480, DPI).Top <> Top then
        raise Exception.Create('Unexpected gap between title and plot');
    end;
  finally
    Plot.Free;
  end;
end;

procedure Run;
var
  Plot: TTestPlot;
  DPI: integer;
begin
  CheckNavigationDefault;
  CheckTitleSpacing;
  CheckCanvasRectangles;
  CheckClippedPolygon;
  CheckCircleMarkerStyle;
  CheckSecondarySession;
  Plot := TTestPlot.Create(nil);
  try
    CheckAxisValues(Plot);
    Plot.SecondaryAxes.X.Visible := True;
    Plot.SecondaryAxes.Y.Visible := True;
    Plot.PrimaryAxes.Line.Color.Assign(clRed);
    Plot.SecondaryAxes.Line.Color.Assign(clBlue);
    Plot.PrimaryAxes.Line.Width := 1;
    Plot.SecondaryAxes.Line.Width := 3;
    Plot.Viewport.SetRanges(PlotBounds(0, 0, 10, 10), PlotBounds(10, -4, 20, 6));
    Plot.SecondaryAxes.X.Inverted := True;
    Plot.PrimaryAxes.Y.Inverted := True;
    Plot.PrimaryAxes.X.Ticks.Interval := 1;
    Plot.PrimaryAxes.Y.Ticks.Interval := 1;
    Plot.SecondaryAxes.X.Ticks.Interval := 1;
    Plot.SecondaryAxes.Y.Ticks.Interval := 1;
    for DPI in [96, 192] do
    begin
      CheckCorners(Plot, DPI, 8);
      CheckCorners(Plot, DPI, 0);
    end;
  finally
    Plot.Free;
  end;
end;

begin
  Application.Initialize;
  try
    Run;
    WriteLn('Plot axis checks passed');
  except
    on E: Exception do
    begin
      WriteLn(StdErr, E.Message);
      Halt(1);
    end;
  end;
end.
