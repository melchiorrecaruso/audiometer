// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotTransform;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses Types, BGRAPlotTypes;

type
  { Value type: copying a transform also copies its complete configuration.
    Configure is transactional. Equal metric aspect is linear-only. }
  TBGRAPlotTransform = record
  private
    FWorld, FScaledWorld: TBGRAPlotBounds;
    FScaleX, FScaleY: TBGRAPlotScale;
    FViewport: TRect;
    FPixelRect: TBGRAPlotPixelRect;
    FAspect: TBGRAPlotAspect;
    FInvertX, FInvertY: boolean;
    FConfigured: boolean;
    procedure RequireConfigured;
  public
    { AInvertX: X grows from right to left; AInvertY: Y grows downwards. }
    procedure Configure(const AWorld: TBGRAPlotBounds; const AViewport: TRect;
      AAspect: TBGRAPlotAspect; const AScaleX, AScaleY: TBGRAPlotScale;
      AInvertX: boolean = False; AInvertY: boolean = False); overload;
    { Linear scales. }
    procedure Configure(const AWorld: TBGRAPlotBounds; const AViewport: TRect;
      AAspect: TBGRAPlotAspect = paFree); overload;
    { Same pixel area and X axis, another Y range: the transform of the
      secondary Y axis. }
    function WithY(AYMin, AYMax: double; const AScaleY: TBGRAPlotScale;
      AInverted: boolean): TBGRAPlotTransform;
    { Same pixel area and Y axis, another X range (secondary X axis). }
    function WithX(AXMin, AXMax: double; const AScaleX: TBGRAPlotScale;
      AInverted: boolean): TBGRAPlotTransform;
    { Fractions 0..1 of the same pixel area (X from the left, Y from the
      bottom), linear and upright. }
    function Fractions: TBGRAPlotTransform;
    { Both scales are linear: straight lines stay straight. }
    function IsLinear: boolean;
    function ValidPoint(const P: TBGRAPlotPoint): boolean;
    function WorldToScreen(const P: TBGRAPlotPoint): TBGRAPlotPoint;
    function ScreenToWorld(const P: TBGRAPlotPoint): TBGRAPlotPoint;
    property WorldBounds: TBGRAPlotBounds read FWorld;
    property Viewport: TRect read FViewport;
    property PixelRect: TBGRAPlotPixelRect read FPixelRect;
    property Aspect: TBGRAPlotAspect read FAspect;
    property ScaleX: TBGRAPlotScale read FScaleX;
    property ScaleY: TBGRAPlotScale read FScaleY;
    property InvertX: boolean read FInvertX;
    property InvertY: boolean read FInvertY;
  end;

  { Transforms of the four axis pairs, see TCustomBGRAPlot.GetTransforms. }
  TBGRAPlotTransformSet = array[TBGRAPlotXAxisKind, TBGRAPlotYAxisKind] of
    TBGRAPlotTransform;

  { Transforms of every coordinate system of a plot: data on each axis
    pair, fractions of the plot area and of the control. }
  TBGRAPlotFrames = record
    Data: TBGRAPlotTransformSet;
    PlotArea, Control: TBGRAPlotTransform;
  end;

{ Pixels entirely inside ARect (right/bottom exclusive); pixel X covers
  X - 0.5..X + 0.5. }
function PlotAreaPixels(const ARect: TBGRAPlotPixelRect): TRect;

implementation

uses Math;

procedure TBGRAPlotTransform.RequireConfigured;
begin
  if not FConfigured then
    raise EBGRAPlotError.Create('Plot transform is not configured');
end;

procedure TBGRAPlotTransform.Configure(const AWorld: TBGRAPlotBounds;
  const AViewport: TRect; AAspect: TBGRAPlotAspect);
begin
  Configure(AWorld, AViewport, AAspect, psLinear, psLinear);
end;

procedure TBGRAPlotTransform.Configure(const AWorld: TBGRAPlotBounds;
  const AViewport: TRect; AAspect: TBGRAPlotAspect;
  const AScaleX, AScaleY: TBGRAPlotScale; AInvertX, AInvertY: boolean);
var
  DX, DY, W, H, S: double;
  Scaled: TBGRAPlotBounds;
  R: TBGRAPlotPixelRect;
begin
  if not (PlotFinite(AWorld.XMin) and PlotFinite(AWorld.YMin) and
    PlotFinite(AWorld.XMax) and PlotFinite(AWorld.YMax)) then
    raise EBGRAPlotError.Create('World bounds must be finite');
  if (AWorld.XMax <= AWorld.XMin) or (AWorld.YMax <= AWorld.YMin) then
    raise EBGRAPlotError.Create('World bounds must increase');
  if not (AScaleX.Valid(AWorld.XMin) and AScaleX.Valid(AWorld.XMax) and
    AScaleY.Valid(AWorld.YMin) and AScaleY.Valid(AWorld.YMax)) then
    raise EBGRAPlotError.Create('World bounds are outside the scale domain');
  if (AAspect = paEqual) and not (AScaleX.IsLinear and AScaleY.IsLinear) then
    raise EBGRAPlotError.Create('Equal metric aspect requires linear scales');
  Scaled := PlotBounds(AScaleX.Forward(AWorld.XMin), AScaleY.Forward(AWorld.YMin),
    AScaleX.Forward(AWorld.XMax), AScaleY.Forward(AWorld.YMax));
  DX := Scaled.XMax - Scaled.XMin;
  DY := Scaled.YMax - Scaled.YMin;
  if not (PlotFinite(DX) and PlotFinite(DY)) or (DX <= 0) or (DY <= 0) then
    raise EBGRAPlotError.Create('World bounds must have finite positive spans');
  W := double(AViewport.Right) - AViewport.Left;
  H := double(AViewport.Bottom) - AViewport.Top;
  if (W <= 0) or (H <= 0) then
    raise EBGRAPlotError.Create('Viewport must have positive dimensions');
  { Pixel centers are at integer coordinates (as in BGRABitmap): pixel X
    covers X - 0.5..X + 0.5. The world limits map to the outer edges of the
    viewport pixels, so the plot area is exactly AViewport.Left..Right - 1. }
  R.Left := AViewport.Left - 0.5;
  R.Top := AViewport.Top - 0.5;
  R.Right := AViewport.Right - 0.5;
  R.Bottom := AViewport.Bottom - 0.5;
  if AAspect = paEqual then
  begin
    S := Min(W / DX, H / DY);
    if not PlotFinite(S) or (S <= 0) then
      raise EBGRAPlotError.Create('Aspect scale is not representable');
    R.Left := AViewport.Left - 0.5 + (W - DX * S) / 2;
    R.Right := R.Left + DX * S;
    R.Top := AViewport.Top - 0.5 + (H - DY * S) / 2;
    R.Bottom := R.Top + DY * S;
  end;
  if (R.Right <= R.Left) or (R.Bottom <= R.Top) then
    raise EBGRAPlotError.Create('Effective viewport is degenerate');
  FWorld := AWorld;
  FScaledWorld := Scaled;
  FScaleX := AScaleX;
  FScaleY := AScaleY;
  FViewport := AViewport;
  FPixelRect := R;
  FAspect := AAspect;
  FInvertX := AInvertX;
  FInvertY := AInvertY;
  FConfigured := True;
end;

{ Scale-space limits of a secondary range. }
procedure ScaledRange(AMin, AMax: double; const AScale: TBGRAPlotScale;
  out Lo, Hi: double);
begin
  if not (PlotFinite(AMin) and PlotFinite(AMax)) then
    raise EBGRAPlotError.Create('World bounds must be finite');
  if AMax <= AMin then raise EBGRAPlotError.Create('World bounds must increase');
  if not (AScale.Valid(AMin) and AScale.Valid(AMax)) then
    raise EBGRAPlotError.Create('World bounds are outside the scale domain');
  Lo := AScale.Forward(AMin);
  Hi := AScale.Forward(AMax);
  if not PlotFinite(Hi - Lo) or (Hi - Lo <= 0) then
    raise EBGRAPlotError.Create('World bounds must have finite positive spans');
end;

function TBGRAPlotTransform.WithX(AXMin, AXMax: double;
  const AScaleX: TBGRAPlotScale; AInverted: boolean): TBGRAPlotTransform;
var
  Lo, Hi: double;
begin
  RequireConfigured;
  ScaledRange(AXMin, AXMax, AScaleX, Lo, Hi);
  Result := Self;
  Result.FWorld.XMin := AXMin;
  Result.FWorld.XMax := AXMax;
  Result.FScaledWorld.XMin := Lo;
  Result.FScaledWorld.XMax := Hi;
  Result.FScaleX := AScaleX;
  Result.FInvertX := AInverted;
end;

function TBGRAPlotTransform.WithY(AYMin, AYMax: double;
  const AScaleY: TBGRAPlotScale; AInverted: boolean): TBGRAPlotTransform;
var
  Lo, Hi: double;
begin
  RequireConfigured;
  ScaledRange(AYMin, AYMax, AScaleY, Lo, Hi);
  Result := Self;
  Result.FWorld.YMin := AYMin;
  Result.FWorld.YMax := AYMax;
  Result.FScaledWorld.YMin := Lo;
  Result.FScaledWorld.YMax := Hi;
  Result.FScaleY := AScaleY;
  Result.FInvertY := AInverted;
end;

function TBGRAPlotTransform.Fractions: TBGRAPlotTransform;
begin
  RequireConfigured;
  Result := Self;
  Result.FWorld := PlotBounds(0, 0, 1, 1);
  Result.FScaledWorld := Result.FWorld;
  Result.FScaleX := psLinear;
  Result.FScaleY := psLinear;
  Result.FInvertX := False;
  Result.FInvertY := False;
end;

function TBGRAPlotTransform.IsLinear: boolean;
begin
  Result := FScaleX.IsLinear and FScaleY.IsLinear;
end;

function TBGRAPlotTransform.ValidPoint(const P: TBGRAPlotPoint): boolean;
begin
  Result := FScaleX.Valid(P.X) and FScaleY.Valid(P.Y);
end;

function TBGRAPlotTransform.WorldToScreen(const P: TBGRAPlotPoint): TBGRAPlotPoint;
var
  FX, FY: double;
begin
  RequireConfigured;
  if not ValidPoint(P) then raise EBGRAPlotError.Create('Point outside scale domain');
  { Fractions of the scaled ranges, from the left and from the bottom. }
  FX := (FScaleX.Forward(P.X) - FScaledWorld.XMin) /
    (FScaledWorld.XMax - FScaledWorld.XMin);
  FY := (FScaleY.Forward(P.Y) - FScaledWorld.YMin) /
    (FScaledWorld.YMax - FScaledWorld.YMin);
  if FInvertX then FX := 1 - FX;
  if FInvertY then FY := 1 - FY;
  Result.X := FPixelRect.Left + FX * (FPixelRect.Right - FPixelRect.Left);
  Result.Y := FPixelRect.Bottom - FY * (FPixelRect.Bottom - FPixelRect.Top);
  if not PlotPointFinite(Result) then
    raise EBGRAPlotError.Create('Transformed point is not representable');
end;

function TBGRAPlotTransform.ScreenToWorld(const P: TBGRAPlotPoint): TBGRAPlotPoint;
var
  FX, FY: double;
begin
  RequireConfigured;
  if not PlotPointFinite(P) then
    raise EBGRAPlotError.Create('Point must be finite');
  FX := (P.X - FPixelRect.Left) / (FPixelRect.Right - FPixelRect.Left);
  FY := (FPixelRect.Bottom - P.Y) / (FPixelRect.Bottom - FPixelRect.Top);
  if FInvertX then FX := 1 - FX;
  if FInvertY then FY := 1 - FY;
  Result.X := FScaleX.Inverse(FScaledWorld.XMin + FX *
    (FScaledWorld.XMax - FScaledWorld.XMin));
  Result.Y := FScaleY.Inverse(FScaledWorld.YMin + FY *
    (FScaledWorld.YMax - FScaledWorld.YMin));
  if not PlotPointFinite(Result) then
    raise EBGRAPlotError.Create('Inverse point is not representable');
end;

function PlotAreaPixels(const ARect: TBGRAPlotPixelRect): TRect;
const
  Eps = 1e-6;
begin
  Result := Rect(Ceil(ARect.Left + 0.5 - Eps), Ceil(ARect.Top + 0.5 - Eps),
    Floor(ARect.Right - 0.5 + Eps) + 1, Floor(ARect.Bottom - 0.5 + Eps) + 1);
end;

end.
