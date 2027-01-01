program test_plot_axes;

{$mode objfpc}{$H+}

uses Interfaces, Classes, Forms, Controls, SysUtils, Types, Math, Graphics, BGRABitmap, BGRABitmapTypes,
  LCLIntf, InterfaceBase, LCLPlatformDef, TypInfo, BGRAPlotter, BGRAPlotTypes, BGRAPlotTransform, BGRAPlotCanvas, BGRAPlotShapes,
  BGRAPlotAxis, BGRAPlotColorMap;

type
  TTestPlot = class(TBGRAPlotter)
    function RasterRect(W, H, DPI: integer): TRect;
    { Paint as for WM_PAINT; True if something darker than the white
      background was drawn. Needs a parent with a handle. }
    function PaintOnce: boolean;
  end;

  { Event handlers that count their calls and can fail. }
  TEvents = class
    Views, Draws, Overlays, Errors, Clicks, Changes: integer;
    FailDraw, FailOverlay: boolean;
    LastError: string;
    procedure ViewportChanged(Sender: TObject);
    procedure ShapesChanged(Sender: TObject);
    procedure DrawPlot(Sender: TObject; ACanvas: TBGRAPlotCanvas);
    procedure DrawOverlay(Sender: TObject; ACanvas: TBGRAPlotCanvas);
    procedure RenderError(Sender: TObject; E: Exception);
    procedure ShapeClick(Sender: TObject; AShape: TBGRAPlotShape;
      const P: TBGRAPlotPoint);
  end;

procedure TEvents.ViewportChanged(Sender: TObject);
begin
  Inc(Views);
end;

procedure TEvents.ShapesChanged(Sender: TObject);
begin
  Inc(Changes);
end;

procedure TEvents.DrawPlot(Sender: TObject; ACanvas: TBGRAPlotCanvas);
begin
  Inc(Draws);
  if not FailDraw then Exit;
  ACanvas.SaveState; // left open: must not hide the error below
  raise Exception.Create('draw failed');
end;

procedure TEvents.DrawOverlay(Sender: TObject; ACanvas: TBGRAPlotCanvas);
begin
  Inc(Overlays);
  if FailOverlay then raise Exception.Create('overlay failed');
end;

procedure TEvents.RenderError(Sender: TObject; E: Exception);
begin
  Inc(Errors);
  LastError := E.Message;
end;

procedure TEvents.ShapeClick(Sender: TObject; AShape: TBGRAPlotShape;
  const P: TBGRAPlotPoint);
begin
  Inc(Clicks);
  raise Exception.Create('click failed');
end;

function TTestPlot.PaintOnce: boolean;
var
  Bmp: Graphics.TBitmap;
  B: TBGRABitmap;
  X, Y: integer;
begin
  Result := False;
  B := nil;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.SetSize(ClientWidth, ClientHeight);
    Canvas.Handle := Bmp.Canvas.Handle;
    try
      Paint;
    finally
      Canvas.Handle := 0;
    end;
    B := TBGRABitmap.Create(Bmp);
    for Y := 0 to B.Height - 1 do
      for X := 0 to B.Width - 1 do
        if B.GetPixel(X, Y).green < 128 then Result := True;
  finally
    B.Free;
    Bmp.Free;
  end;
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

{ The arrow direction is sampled near the tip. With a deep zoom that sample
  maps far outside the renderer range; the arrow must still be drawn.
  Coincident endpoints have no direction: nothing must be drawn. }
procedure CheckArrowHeadDeepZoom;
var
  B: TBGRABitmap;
  C: TBGRAPlotCanvas;
  X, Y: integer;
begin
  B := TBGRABitmap.Create(64, 64);
  C := TBGRAPlotCanvas.Create;
  try
    C.Pen.Color := BGRABlack;
    C.BeginDraw(B, PlotBounds(0, 0, 64, 64), Rect(0, 0, 64, 64));
    try
      C.ArrowHead(PlotPoint(50, 32), PlotPoint(10, 32), paTriangle, 12);
      if B.GetPixel(45, 32).alpha = 0 then raise Exception.Create('Missing arrow behind tip');
      if B.GetPixel(55, 32).alpha <> 0 then raise Exception.Create('Arrow points backwards');
    finally
      C.EndDraw;
    end;
    B.FillTransparent;
    C.BeginDraw(B, PlotBounds(0, 0, 1e-6, 1e-6), Rect(0, 0, 64, 64));
    try
      C.ArrowHead(PlotPoint(5e-7, 5e-7), PlotPoint(1000, 1000), paTriangle, 12);
      if B.GetPixel(36, 28).alpha = 0 then raise Exception.Create('Missing deep zoom arrow');
    finally
      C.EndDraw;
    end;
    B.FillTransparent;
    C.BeginDraw(B, PlotBounds(0, 0, 64, 64), Rect(0, 0, 64, 64));
    try
      { 32.1 is not exact in single precision. }
      C.ArrowHead(PlotPoint(32.1, 32), PlotPoint(32.1, 32), paTriangle, 12);
      for Y := 0 to 63 do
        for X := 0 to 63 do
          if B.GetPixel(X, Y).alpha <> 0 then
            raise Exception.Create('Arrow drawn for coincident endpoints');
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

{ Shift+drag box zoom. On Win32 the LCL releases the mouse capture before
  MouseUp and WM_CAPTURECHANGED arrives in between: the zoom must still
  complete. Losing the capture without a release (Alt+Tab, another window
  taking the mouse) must instead drop the drag. }
procedure CheckBoxZoomCapture;
var
  Form, Other: TForm;
  Plot: TTestPlot;
  T: TBGRAPlotTransform;
  A, B: TBGRAPlotPoint;
  X0, Y0, X1, Y1: integer;
  Taken: THandle;

  procedure Reset;
  begin
    Plot.Viewport.SetRanges(PlotBounds(0, 0, 100, 100), PlotBounds(0, 0, 100, 100));
    Plot.SetHomeView;
  end;

  { Capture released by the system: on Win32 SetCaptureControl(nil) sends
    WM_CAPTURECHANGED synchronously. }
  procedure LoseCapture;
  begin
    Plot.MouseCapture := False;
    Plot.CaptureChanged;
  end;

  procedure CheckHome(const Step: string);
  begin
    if (Plot.Viewport.XMin <> 0) or (Plot.Viewport.XMax <> 100) or
      (Plot.Viewport.YMin <> 0) or (Plot.Viewport.YMax <> 100) then
      raise Exception.Create('View changed after capture loss (' + Step + ')');
  end;

  procedure CheckZoomed(const Error: string);
  begin
    if (Abs(Plot.Viewport.XMin - Min(A.X, B.X)) > 1e-6) or
      (Abs(Plot.Viewport.XMax - Max(A.X, B.X)) > 1e-6) or
      (Abs(Plot.Viewport.YMin - Min(A.Y, B.Y)) > 1e-6) or
      (Abs(Plot.Viewport.YMax - Max(A.Y, B.Y)) > 1e-6) then
      raise Exception.Create(Error);
  end;

begin
  { Capturing the mouse needs a window handle. }
  Form := TForm.CreateNew(nil);
  Other := TForm.CreateNew(nil);
  Plot := TTestPlot.Create(nil);
  try
    Form.SetBounds(0, 0, 400, 300);
    Plot.SetBounds(0, 0, 400, 300);
    Plot.Parent := Form;
    Reset;
    T := Plot.GetTransform;
    X0 := Round(T.PixelRect.Left + (T.PixelRect.Right - T.PixelRect.Left) * 0.25);
    X1 := Round(T.PixelRect.Left + (T.PixelRect.Right - T.PixelRect.Left) * 0.75);
    Y0 := Round(T.PixelRect.Top + (T.PixelRect.Bottom - T.PixelRect.Top) * 0.25);
    Y1 := Round(T.PixelRect.Top + (T.PixelRect.Bottom - T.PixelRect.Top) * 0.75);
    A := T.ScreenToWorld(PlotPoint(X0, Y0));
    B := T.ScreenToWorld(PlotPoint(X1, Y1));

    { Win32 sequence: capture released before MouseUp. }
    Plot.MouseDown(mbLeft, [ssShift, ssLeft], X0, Y0);
    Plot.MouseMove([ssShift, ssLeft], X1, Y1);
    LoseCapture;
    Plot.MouseUp(mbLeft, [ssShift], X1, Y1);
    CheckZoomed('Box zoom cancelled by capture release before MouseUp');

    { Genuine capture loss during a box zoom: no zoom afterwards. }
    Reset;
    Plot.MouseDown(mbLeft, [ssShift, ssLeft], X0, Y0);
    Plot.MouseMove([ssShift, ssLeft], X1, Y1);
    LoseCapture;
    CheckHome('box');
    Plot.MouseMove([ssShift], (X0 + X1) div 2, Y1);
    CheckHome('box, move');
    Plot.MouseUp(mbLeft, [ssShift], (X0 + X1) div 2, Y1);
    CheckHome('box, release');

    { The same, but the mouse leaves the plot before the release. }
    Plot.MouseDown(mbLeft, [ssShift, ssLeft], X0, Y0);
    Plot.MouseMove([ssShift, ssLeft], X1, Y1);
    LoseCapture;
    Plot.MouseLeave;
    Plot.MouseUp(mbLeft, [ssShift], X1, Y1);
    CheckHome('box, leave, release');

    { Genuine capture loss during a pan: later moves do not pan. }
    Plot.Interaction.LimitToHome := False;
    Plot.MouseDown(mbLeft, [ssLeft], X0, Y0);
    LoseCapture;
    Plot.MouseMove([], X1, Y1);
    CheckHome('pan, move');
    Plot.MouseUp(mbLeft, [], X1, Y1);
    CheckHome('pan, release');

    { Another window takes the capture: it must keep it when the drag is
      dropped, and the next drag must capture the mouse again. Only on
      Win32: the other widgetsets handle a capture between two windows in
      their own way. }
    if WidgetSet.LCLPlatform = lpWin32 then
    begin
      Reset;
      Plot.MouseDown(mbLeft, [ssShift, ssLeft], X0, Y0);
      Plot.MouseMove([ssShift, ssLeft], X1, Y1);
      LCLIntf.SetCapture(Other.Handle);
      Plot.CaptureChanged; // Win32 has already sent it
      Taken := LCLIntf.GetCapture;
      if (Taken = 0) or Plot.MouseCapture then
        raise Exception.Create('The other window did not take the capture');
      Plot.MouseLeave;
      if LCLIntf.GetCapture <> Taken then
        raise Exception.Create('Dropping the drag released the capture of another window');
      Plot.MouseDown(mbLeft, [ssShift, ssLeft], X0, Y0);
      if not Plot.MouseCapture then
        raise Exception.Create('Mouse not captured again after a capture loss');
      Plot.MouseMove([ssShift, ssLeft], X1, Y1);
      Plot.MouseUp(mbLeft, [ssShift], X1, Y1);
      CheckZoomed('Box zoom not applied after a capture loss');
      LCLIntf.ReleaseCapture;
    end;
  finally
    Plot.Free;
    Other.Free;
    Form.Free;
  end;
end;

function SqrtFwd(AValue: double): double;
begin
  Result := Sqrt(AValue);
end;

function SqrtInv(AValue: double): double;
begin
  Result := AValue * AValue;
end;

function CbrtFwd(AValue: double): double;
begin
  Result := Power(AValue, 1 / 3);
end;

function CbrtInv(AValue: double): double;
begin
  Result := AValue * AValue * AValue;
end;

{ Changing the scale kind, the aspect or the custom functions of an axis at
  run time makes the current view the home view: a home including 0 must not
  break navigation after switching to a log scale. Zoom and pan keep it. }
procedure CheckHomeAfterScaleChange;
var
  Plot: TBGRAPlotter;
  Rejected: boolean;

  procedure CheckX(const Step: string; XMin, XMax: double);
  begin
    if (Abs(Plot.Viewport.XMin - XMin) > 1e-9) or
      (Abs(Plot.Viewport.XMax - XMax) > 1e-9) then
      raise Exception.CreateFmt('%s: X view %g..%g, expected %g..%g',
        [Step, Plot.Viewport.XMin, Plot.Viewport.XMax, XMin, XMax]);
  end;

  procedure Navigate(const Step: string);
  begin
    try
      Plot.ZoomAt(PlotPoint(Plot.Viewport.XMin * 1.5, 4), 2);
      Plot.ZoomAt(PlotPoint(Plot.Viewport.XMin * 1.5, 4), 0.1);
      Plot.PanBy(0.1, 1);
      Plot.PanBy(-100, -100);
      Plot.NavigateToBounds(Plot.Viewport.Bounds);
      Plot.Interaction.LimitToHome := False;
      Plot.Interaction.LimitToHome := True;
    except
      on E: Exception do
        raise Exception.Create(Step + ': navigation failed: ' + E.Message);
    end;
  end;

begin
  Plot := TBGRAPlotter.Create(nil);
  try
    Plot.Viewport.SetRanges(PlotBounds(0, 0, 8, 8), PlotBounds(0, 0, 8, 8));
    Plot.SetHomeView;

    { A view including 0 is not valid for log10: the view rejects the change
      and nothing moves. }
    Rejected := False;
    try
      Plot.PrimaryAxes.X.Scale := psLog10;
    except
      on EBGRAPlotError do Rejected := True;
    end;
    if not Rejected or (Plot.Viewport.ScaleX <> psLinear) then
      raise Exception.Create('Log scale accepted on a view including 0');
    Navigate('rejected log');
    Plot.ResetView;
    CheckX('rejected log, reset', 0, 8);

    { Home 0..8 linear, current view 1..8: switch X to log10. }
    Plot.Viewport.SetRanges(PlotBounds(1, 0, 8, 8), PlotBounds(0, 0, 8, 8));
    Plot.PrimaryAxes.X.Scale := psLog10;
    Navigate('log');
    Plot.ResetView;
    Plot.ZoomAt(PlotPoint(2, 4), 2); // Sqrt(2)..4, half of the home span
    Plot.PanBy(100, 0);
    CheckX('log, pan limit', Sqrt(8), 8);
    Plot.ResetView;
    if Plot.Viewport.ScaleX <> psLog10 then
      raise Exception.Create('ResetView reverted the log scale');
    CheckX('log, reset', 1, 8);

    { Ordinary zoom and pan do not move home. }
    Plot.ZoomAt(PlotPoint(2, 4), 4);
    Plot.PanBy(0.1, 0);
    Plot.ResetView;
    CheckX('log, reset after zoom', 1, 8);

    { Back to linear: home is the view at the switch. }
    Plot.ZoomAt(PlotPoint(2, 4), 2);
    Plot.PrimaryAxes.X.Scale := psLinear;
    Plot.PanBy(-100, 0);
    Plot.ResetView;
    if Plot.Viewport.ScaleX <> psLinear then
      raise Exception.Create('ResetView reverted the linear scale');
    CheckX('linear, reset', Sqrt(2), 4);
    Navigate('linear');

    { Custom functions set after the home view (e.g. after LFM loading). }
    Plot.Viewport.SetRanges(PlotBounds(0, 0, 8, 8), PlotBounds(0, 0, 8, 8));
    Plot.SetHomeView;
    Plot.ZoomAt(PlotPoint(4, 4), 2);
    Plot.Viewport.SetCustomScale(vaX, @SqrtFwd, @SqrtInv);
    Navigate('custom');
    Plot.ResetView;
    if (Plot.Viewport.ScaleX <> psCustom) or
      (Pointer(Plot.Viewport.Scales[vaX].ForwardFunc) <> Pointer(@SqrtFwd)) then
      raise Exception.Create('ResetView lost the custom scale');
    CheckX('custom, reset', 2, 6);

    { Other custom functions: the kind stays psCustom. }
    Plot.NavigateToBounds(PlotBounds(3, 3, 5, 5));
    Plot.Viewport.SetCustomScale(vaX, @CbrtFwd, @CbrtInv);
    Plot.ZoomAt(PlotPoint(4, 4), 2);
    Plot.ResetView;
    if (Pointer(Plot.Viewport.Scales[vaX].ForwardFunc) <> Pointer(@CbrtFwd)) or
      (Pointer(Plot.Viewport.Scales[vaX].InverseFunc) <> Pointer(@CbrtInv)) then
      raise Exception.Create('ResetView reverted the custom functions');
    CheckX('custom functions, reset', 3, 5);

    { Aspect (equal aspect needs linear scales). }
    Plot.PrimaryAxes.X.Scale := psLinear;
    Plot.Viewport.Aspect := paEqual;
    Navigate('aspect');
    Plot.ResetView;
    if Plot.Viewport.Aspect <> paEqual then
      raise Exception.Create('ResetView reverted the aspect');
  finally
    Plot.Free;
  end;
end;

{ Equal scales compare equal, so setting the same view is not a change. }
procedure CheckScaleEquality;
var
  Plot: TBGRAPlotter;
  Events: TEvents;
  A, B: TBGRAPlotScale;
begin
  A := psLinear;
  B := A;
  if not (A = B) then raise Exception.Create('Copied scale is not equal');
  B := psLog10;
  if A = B then raise Exception.Create('Different scale kinds are equal');
  A := PlotCustomScale(@SqrtFwd, @SqrtInv);
  B := PlotCustomScale(@SqrtFwd, @SqrtInv);
  if not (A = B) then raise Exception.Create('Same custom scales are not equal');
  B := PlotCustomScale(@CbrtFwd, @SqrtInv);
  if A = B then raise Exception.Create('Different forward functions are equal');
  B := PlotCustomScale(@SqrtFwd, @CbrtInv);
  if A = B then raise Exception.Create('Different inverse functions are equal');
  Events := TEvents.Create;
  Plot := TBGRAPlotter.Create(nil);
  try
    Plot.Viewport.Configure(PlotBounds(0, 0, 8, 8), paFree, psLinear, psLinear);
    Plot.SetHomeView;
    Plot.OnViewportChanged := @Events.ViewportChanged;
    Plot.ResetView;
    Plot.Viewport.Configure(PlotBounds(0, 0, 8, 8), paFree, psLinear, psLinear);
    if Events.Views <> 0 then
      raise Exception.Create('OnViewportChanged without a change');
    Plot.ZoomAt(PlotPoint(4, 4), 2);
    Plot.ResetView;
    if Events.Views <> 2 then raise Exception.Create('Missing OnViewportChanged');
  finally
    Plot.Free;
    Events.Free;
  end;
end;

{ TextStyle.Rotation is in degrees: at 90 the box of the text is the one of
  the horizontal text with the sides swapped. }
procedure CheckTextRotation;
var
  Plot: TBGRAPlotter;
  Shape: TBGRAPlotShape;
  Flat, Turned: TPoint;

  function TextBox(Degrees: single): TPoint;
  var
    B: TBGRABitmap;
    C: TBGRAPlotCanvas;
    R: TRect;
  begin
    Shape.TextStyle.Rotation := Degrees;
    B := TBGRABitmap.Create(200, 200);
    C := TBGRAPlotCanvas.Create;
    try
      C.BeginDraw(B, PlotBounds(0, 0, 200, 200), Rect(0, 0, 200, 200));
      try
        Shape.Draw(C, 1);
      finally
        C.EndDraw;
      end;
      R := B.GetImageBounds;
      Result := Point(R.Right - R.Left, R.Bottom - R.Top);
    finally
      C.Free;
      B.Free;
    end;
  end;

begin
  Plot := TBGRAPlotter.Create(nil);
  try
    Shape := Plot.Shapes.AddText(100, 100, 'Rotated text');
    Shape.TextStyle.Alignment := taCenter;
    Flat := TextBox(0);
    Turned := TextBox(90);
    if (Flat.X < 2 * Flat.Y) or (Abs(Turned.X - Flat.Y) > 4) or
      (Abs(Turned.Y - Flat.X) > 4) then
      raise Exception.CreateFmt('Text box %dx%d at 0 degrees, %dx%d at 90',
        [Flat.X, Flat.Y, Turned.X, Turned.Y]);
  finally
    Plot.Free;
  end;
end;

{ A failing drawing handler: Paint shows the error and reports it once,
  exports raise it, and the next successful paint starts again. }
procedure CheckRenderError;
var
  Form: TForm;
  Plot: TTestPlot;
  Events: TEvents;
  Raised: string;

  procedure Paint(const Step: string; ADraws, AErrors: integer);
  begin
    try
      if not Plot.PaintOnce then raise Exception.Create('nothing drawn');
    except
      on E: Exception do
        raise Exception.Create('Paint failed (' + Step + '): ' + E.Message);
    end;
    if (Events.Draws <> ADraws) or (Events.Errors <> AErrors) then
      raise Exception.CreateFmt('%s: %d draws and %d errors, expected %d and %d',
        [Step, Events.Draws, Events.Errors, ADraws, AErrors]);
  end;

begin
  Form := TForm.CreateNew(nil);
  Events := TEvents.Create;
  Plot := TTestPlot.Create(nil);
  try
    Plot.SetBounds(0, 0, 200, 150);
    Plot.Parent := Form;
    Form.Show; // GTK3 has no client area before
    Application.ProcessMessages;
    Plot.OnDrawPlot := @Events.DrawPlot;
    Plot.OnDrawOverlay := @Events.DrawOverlay;
    Plot.OnRenderError := @Events.RenderError;
    Events.FailDraw := True;
    Paint('first error', 1, 1);
    if Events.LastError <> 'draw failed' then
      raise Exception.Create('Original error hidden by: ' + Events.LastError);
    Paint('repaint', 1, 1); // no new rendering until something changes
    Plot.InvalidatePlot;
    Paint('same error', 2, 1);
    Raised := '';
    try
      Plot.RenderToBitmap(200, 150).Free;
    except
      on E: Exception do Raised := E.Message;
    end;
    if Raised <> 'draw failed' then
      raise Exception.Create('RenderToBitmap did not raise the original error');
    Events.FailDraw := False;
    Plot.InvalidatePlot;
    Paint('recovered', 4, 1);
    Events.FailDraw := True;
    Plot.InvalidatePlot;
    Paint('error after recovery', 5, 2);
    Events.FailDraw := False;
    Events.FailOverlay := True;
    Plot.InvalidatePlot;
    Events.Overlays := 0;
    Paint('overlay error', 6, 3);
    Paint('same overlay error', 6, 3);
    Events.FailOverlay := False;
    Paint('overlay recovered', 6, 3);
    Events.FailOverlay := True;
    Paint('overlay error after recovery', 6, 4);
    { Unlike the content, the overlay is drawn again at every paint. }
    if Events.Overlays <> 4 then
      raise Exception.CreateFmt('%d overlay calls, expected 4', [Events.Overlays]);
  finally
    Plot.Free;
    Events.Free;
    Form.Free;
  end;
end;

{ An exception in OnShapeClick must not leave a pan active, and a pan needs
  the left button. }
procedure CheckClickError;
var
  Form: TForm;
  Plot: TTestPlot;
  Events: TEvents;
  P: TBGRAPlotPoint;
  X, Y: integer;
  Raised: string;
  Pan: boolean;

  procedure CheckView(const Step: string);
  begin
    if (Plot.Viewport.XMin <> 0) or (Plot.Viewport.XMax <> 8) then
      raise Exception.Create('Unexpected pan: ' + Step);
  end;

begin
  Form := TForm.CreateNew(nil);
  Events := TEvents.Create;
  Plot := TTestPlot.Create(nil);
  try
    Plot.SetBounds(0, 0, 400, 300);
    Form.SetBounds(0, 0, 400, 300);
    Plot.Parent := Form;
    Form.Show; // GTK3 has no client area before
    Application.ProcessMessages;
    Plot.Interaction.LimitToHome := False;
    Plot.Viewport.SetRanges(PlotBounds(0, 0, 8, 8), PlotBounds(0, 0, 8, 8));
    Plot.Shapes.AddText(4, 4, 'x');
    Plot.OnShapeClick := @Events.ShapeClick;
    P := Plot.GetTransform.WorldToScreen(PlotPoint(4, 4));
    X := Round(P.X);
    Y := Round(P.Y);
    Plot.MouseDown(mbLeft, [ssLeft], X, Y);
    Plot.MouseMove([], X + 30, Y);
    CheckView('left button not pressed');
    Raised := '';
    try
      Plot.MouseUp(mbLeft, [], X, Y);
    except
      on E: Exception do Raised := E.Message;
    end;
    if Raised <> 'click failed' then
      raise Exception.Create('OnShapeClick error not raised: ' + Raised);
    Plot.MouseMove([], X + 30, Y);
    CheckView('after a click error');
    Plot.MouseMove([ssLeft], X + 30, Y);
    CheckView('drag still active after a click error');

    { A press that lost the capture is not a click any more, even if the
      button is released where it was pressed. }
    Events.Clicks := 0;
    for Pan in boolean do
    begin
      Plot.Interaction.AllowPan := Pan;
      Plot.MouseDown(mbLeft, [ssLeft], X, Y);
      Plot.MouseCapture := False;
      Plot.CaptureChanged;
      Plot.MouseMove([], X + 30, Y);
      Plot.MouseUp(mbLeft, [], X, Y);
      if Events.Clicks <> 0 then
        raise Exception.Create('Click after a capture loss, AllowPan=' + BoolToStr(Pan, True));
    end;
  finally
    Plot.Free;
    Events.Free;
    Form.Free;
  end;
end;

procedure CheckPlotMargin;
var
  Form: TForm;
  Plot: TTestPlot;
  Events: TEvents;
  Left: double;
  Rejected: integer;
  M: longint;
begin
  Form := TForm.CreateNew(nil);
  Events := TEvents.Create;
  Plot := TTestPlot.Create(nil);
  try
    Plot.SetBounds(0, 0, 400, 300);
    Plot.Parent := Form;
    Form.Show; // GTK3 has no client area before
    Application.ProcessMessages;
    Plot.OnDrawPlot := @Events.DrawPlot;
    if GetPropInfo(Plot, 'PlotMargin')^.Default <> Plot.PlotMargin then
      raise Exception.Create('Wrong default of PlotMargin');
    Plot.PaintOnce;
    Left := Plot.GetTransform.PixelRect.Left;
    Plot.PlotMargin := 20;
    if Plot.GetTransform.PixelRect.Left <= Left then
      raise Exception.Create('PlotMargin does not move the plot area');
    Plot.PaintOnce;
    if Events.Draws <> 2 then raise Exception.Create('PlotMargin does not redraw the plot');
    Plot.PlotMargin := 20;
    Plot.PaintOnce;
    if Events.Draws <> 2 then raise Exception.Create('Unchanged PlotMargin redraws the plot');
    Rejected := 0;
    for M in TIntegerDynArray.Create(-1, 1001) do
      try
        Plot.PlotMargin := M;
      except
        on EBGRAPlotError do Inc(Rejected);
      end;
    if (Rejected <> 2) or (Plot.PlotMargin <> 20) then
      raise Exception.Create('Invalid PlotMargin accepted');
  finally
    Plot.Free;
    Events.Free;
    Form.Free;
  end;
end;

{ Nearest sampling of a pixel just below the maximum of the matrix, where
  the cell index rounds to the number of cells. }
procedure CheckMatrixEdge;
const
  Values: array[0..5] of single = (0.2, 0.4, 0.6, 0.8, 0, 0); // 2x2 and a tail
  Steps: array[0..1] of double = (1, 1e-12); // to the maximum: far, rounding
var
  B: TBGRABitmap;
  C: TBGRAPlotCanvas;
  Map: TBGRAPlotColorMap;
  P: TBGRAPlotPoint;
  DX, DY: double;
begin
  B := TBGRABitmap.Create(64, 64);
  C := TBGRAPlotCanvas.Create;
  Map := TBGRAPlotColorMap.Create;
  try
    Map.Palette := ppGray;
    C.BeginDraw(B, PlotBounds(0, 0, 1, 1), Rect(0, 0, 64, 64));
    try
      P := C.Transform.ScreenToWorld(PlotPoint(20, 20));
      for DX in Steps do
        for DY in Steps do
        begin
          B.FillTransparent;
          { The pixel is always in the last cell, 0.8. }
          C.DrawMatrix(Values, 2, 2, 2, PlotBounds(P.X - 1e6, P.Y - 1e6,
            P.X + DX, P.Y + DY), Map, 0, 1);
          if B.GetPixel(20, 20) <> Map.Map(0.8, 0, 1) then
            raise Exception.CreateFmt('Wrong matrix cell at the edge (%g, %g)', [DX, DY]);
        end;
    finally
      C.EndDraw;
    end;
  finally
    Map.Free;
    C.Free;
    B.Free;
  end;
end;

const
  MaxScaleCalls = 20000;

var
  ScaleCalls: integer = 0;

{ Halt: the search ignores exceptions of the scale and would not stop. }
procedure CountScaleCall;
begin
  Inc(ScaleCalls);
  if ScaleCalls <= MaxScaleCalls then Exit;
  WriteLn(StdErr, 'Tick search does not end: too many calls of the scale');
  Halt(1);
end;

function TinyFwd(AValue: double): double;
begin
  CountScaleCall;
  Result := AValue * 1e-323;
end;

function TinyInv(AValue: double): double;
begin
  CountScaleCall;
  Result := AValue / 1e-323;
end;

{ Ranges that used to have no ticks, only one, or equal ones. }
procedure CheckTickRanges;
const
  LeastDouble: double = 4.9406564584124654e-324;
var
  Axis: TBGRAPlotAxis;
  Smallest, Zero: double;

  procedure CheckTicks(AMin, AMax: double; const Scale: TBGRAPlotScale;
    Least, Most: integer);
  var
    T: TBGRAPlotTicks;
    I: integer;
  begin
    T := Axis.TickValues(AMin, AMax, Scale);
    if (Length(T) < Least) or (Length(T) > Most) then
      raise Exception.CreateFmt('%d ticks for %g..%g, expected %d..%d',
        [Length(T), AMin, AMax, Least, Most]);
    for I := 0 to High(T) do
      if not PlotFinite(T[I]) or (T[I] < AMin - Abs(AMin) * 1e-9) or
        (T[I] / 4 - AMax / 4 > Abs(AMax / 4) * 1e-9) or ((I > 0) and (T[I] <= T[I - 1])) then
        raise Exception.CreateFmt('Invalid tick %d for %g..%g', [I, AMin, AMax]);
  end;

begin
  Axis := TBGRAPlotAxis.Create;
  try
    CheckTicks(0.001, 1000, psReciprocal, 3, 7);
    CheckTicks(1, 100, psReciprocal, 5, 6);
    CheckTicks(250, 400, psReciprocal, 5, 6);
    CheckTicks(0, 1e280, psLinear, 3, 7);
    CheckTicks(-1e308, 1e308, psLinear, 3, 7);
    CheckTicks(0, 1.7e308, psLinear, 3, 7);
    { Five units in the last place: a step of 5e291, not of 2e291. }
    CheckTicks(1.6011500273155980e307, 1.6011500273155992e307, psLinear, 2, 4);
    { The step is smaller than the distance of two Double values. }
    CheckTicks(4.0965479899265621e-301, 4.0965479899265637e-301, psLinear, 2, 4);
    { The scale space is too small to divide. }
    CheckTicks(0, 1, PlotCustomScale(@TinyFwd, @TinyInv), 0, 7);
    { Decades where Math.Power overflows on Win64. }
    CheckTicks(1e250, 1e305, psLog10, 5, 7);
    CheckTicks(1e300, 1e305, psLog10, 5, 7);
    CheckTicks(1e304, MaxDouble, psLog10, 4, 7);
    CheckTicks(1e300, 1e305, psReciprocal, 2, 7);
    CheckTicks(1e307, MaxDouble, PlotCustomScale(@SqrtFwd, @SqrtInv), 3, 7);
    if not SameValue(PlotPow10(308) / 1e308, 1, 1e-12) or
      not SameValue(PlotPow10(-300) / 1e-300, 1, 1e-12) or
      not IsInfinite(PlotPow10(308, 2)) or not IsInfinite(PlotPow10(309)) then
      raise Exception.Create('Wrong power of ten');
    { Double on both sides: on i386 function results and literals have 80 bits. }
    Smallest := PlotPow10(-324, 5);
    Zero := PlotPow10(-400, 5);
    if (Smallest <> LeastDouble) or
      not SameValue(PlotPow10(-300, 5) / 5e-300, 1, 1e-12) or (Zero <> 0) then
      raise Exception.Create('Wrong small power of ten');
    { The difference overflows only by rounding. }
    Axis.Ticks.Count := 22;
    CheckTicks(-2.9937604643020797e292, 1.7976931348623155e308, psLinear, 18, 18);
    Axis.Ticks.Count := 2;
    CheckTicks(-1.7e308, 1.7e308, psLinear, 3, 7);
  finally
    Axis.Free;
  end;
end;

{ The minor grid of a log axis in the last decades of Double. }
procedure CheckMinorGridDecades;
var
  Plot: TTestPlot;
  B: TBGRABitmap;
  P: TBGRAPixel;
  R: TRect;
  X, Lines: integer;
begin
  Plot := TTestPlot.Create(nil);
  B := nil;
  try
    Plot.Viewport.Configure(PlotBounds(1e300, 0, 1e305, 8), paFree, psLog10, psLinear);
    Plot.PrimaryAxes.X.GridVisible := True;
    Plot.PrimaryAxes.X.MinorGridVisible := True;
    Plot.PrimaryAxes.Y.GridVisible := False;
    Plot.PrimaryAxes.Grid.Color.Assign(clRed);
    Plot.PrimaryAxes.Grid.MinorColor.Assign(clLime);
    R := Plot.RasterRect(800, 300, 96);
    B := Plot.RenderToBitmap(800, 300);
    Lines := 0;
    for X := R.Left to R.Right - 1 do
    begin
      P := B.GetPixel(X, (R.Top + R.Bottom) div 2);
      if (P.green > P.red + 60) and (P.green > P.blue + 60) then Inc(Lines);
    end;
    { 2..9 of five decades; antialiasing can widen them. }
    if Lines < 30 then
      raise Exception.CreateFmt('%d pixels of minor grid, expected at least 30', [Lines]);
  finally
    B.Free;
    Plot.Free;
  end;
end;

{ Inverse of the logarithmic scales near the end of the Double range, where
  Math.Power overflows on Win64 for integer exponents. }
procedure CheckLargeInverse;

  procedure CheckInverse(const Name: string; const Scale: TBGRAPlotScale;
    Value, Expected: double);
  var
    V: double;
  begin
    try
      V := Scale.Inverse(Value);
    except
      on E: Exception do
        raise Exception.CreateFmt('Inverse %s of %g: %s', [Name, Value, E.Message]);
    end;
    if not SameValue(V / Expected, 1, 1e-10) then
      raise Exception.CreateFmt('Inverse %s of %g is %g', [Name, Value, V]);
  end;

var
  Scale: TBGRAPlotScale;
  Rejected: boolean;
begin
  CheckInverse('log10', psLog10, 200, 1e200);
  CheckInverse('log10', psLog10, 256, 1e256);
  CheckInverse('log10', psLog10, 301, 1e301);
  CheckInverse('log10', psLog10, 308, 1e308);
  CheckInverse('log10', psLog10, 300.5, 3.1622776601683795e300);
  CheckInverse('dB', psDecibel, 6000, 1e300);
  CheckInverse('dB power', psDecibelPower, 3000, 1e300);
  CheckInverse('ln', psLn, 600, 3.7730203009299397e260);
  CheckInverse('ln', psLn, 709, 8.2184074615549724e307);
  Scale := psLog10;
  Rejected := False;
  try
    Scale.Inverse(309);
  except
    on EBGRAPlotError do Rejected := True;
  end;
  if not Rejected then raise Exception.Create('Inverse above the Double range accepted');
end;

{ Selectable also applies to the search in world coordinates. }
procedure CheckShapeSelectable;
var
  Plot: TBGRAPlotter;
  Shape: TBGRAPlotShape;
begin
  Plot := TBGRAPlotter.Create(nil);
  try
    Shape := Plot.Shapes.AddLine(0, 0, 8, 8);
    if Plot.Shapes.ShapeAt(PlotPoint(4, 4), 0.1) <> Shape then
      raise Exception.Create('Shape not found');
    Shape.Selectable := False;
    if Plot.Shapes.ShapeAt(PlotPoint(4, 4), 0.1) <> nil then
      raise Exception.Create('ShapeAt found a shape that is not selectable');
  finally
    Plot.Free;
  end;
end;

{ Setting a font property to its current value still stops following the
  plot font, which changes the drawing. A change of value and ParentFont is
  one change. }
procedure CheckShapeFontChange;
var
  Shapes: TBGRAPlotShapes;
  Shape: TBGRAPlotShape;
  Events: TEvents;

  procedure CheckCount(const Name: string; Expected: integer);
  begin
    if Shape.TextStyle.ParentFont or (Events.Changes <> Expected) then
      raise Exception.CreateFmt('%d changes notified by %s, expected %d',
        [Events.Changes, Name, Expected]);
    Events.Changes := 0;
  end;

  procedure CheckChange(const Name: string);
  begin
    if Shape.TextStyle.ParentFont or (Events.Changes = 0) then
      raise Exception.Create('No change notified by Font.' + Name);
    Shape.TextStyle.ParentFont := True;
    Events.Changes := 0;
  end;

begin
  Events := TEvents.Create;
  Shapes := TBGRAPlotShapes.Create(nil);
  try
    Shape := Shapes.AddText(1, 1, 'x');
    Shapes.OnChange := @Events.ShapesChanged;
    Shape.TextStyle.Font.Name := Shape.TextStyle.Font.Name;
    CheckChange('Name');
    Shape.TextStyle.Font.Style := Shape.TextStyle.Font.Style;
    CheckChange('Style');
    Shape.TextStyle.Font.Height := Shape.TextStyle.Font.Height;
    CheckChange('Height');
    Shape.TextStyle.Font.Name := 'Other';
    CheckCount('new Name and ParentFont', 1);
    Shape.TextStyle.Font.Name := 'Other';
    CheckCount('same Name', 0);
    Shape.TextStyle.Font.Name := 'Another';
    CheckCount('new Name', 1);
    Shape.TextStyle.ParentFont := True;
    Events.Changes := 0;
    Shape.TextStyle.Font.Style := [fsBold];
    CheckCount('new Style and ParentFont', 1);
    Shape.TextStyle.Font.Style := [fsBold];
    CheckCount('same Style', 0);
    Shape.TextStyle.Font.Style := [];
    CheckCount('new Style', 1);
    Shape.TextStyle.ParentFont := True;
    Events.Changes := 0;
    Shape.TextStyle.Font.Height := 20;
    CheckCount('new Height and ParentFont', 1);
    Shape.TextStyle.Font.Height := 20;
    CheckCount('same Height', 0);
    Shape.TextStyle.Font.Height := 21;
    CheckCount('new Height', 1);
  finally
    Shapes.Free;
    Events.Free;
  end;
end;

procedure Run;
var
  Plot: TTestPlot;
  DPI: integer;
begin
  CheckNavigationDefault;
  CheckHomeAfterScaleChange;
  CheckBoxZoomCapture;
  CheckTitleSpacing;
  CheckCanvasRectangles;
  CheckClippedPolygon;
  CheckCircleMarkerStyle;
  CheckSecondarySession;
  CheckArrowHeadDeepZoom;
  CheckScaleEquality;
  CheckTextRotation;
  CheckRenderError;
  CheckClickError;
  CheckPlotMargin;
  CheckMatrixEdge;
  CheckTickRanges;
  CheckMinorGridDecades;
  CheckLargeInverse;
  CheckShapeSelectable;
  CheckShapeFontChange;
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
