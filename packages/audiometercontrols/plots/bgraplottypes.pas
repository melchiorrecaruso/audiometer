// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotTypes;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses SysUtils;

type
  EBGRAPlotError = class(Exception);

  TBGRAPlotPoint = record
    X, Y: double;
  end;
  TBGRAPlotPoints = array of TBGRAPlotPoint;

  TBGRAPlotSegment = record
    A, B: TBGRAPlotPoint;
  end;

  TBGRAPlotCircle = record
    Center: TBGRAPlotPoint;
    Radius: double;
  end;

  TBGRAPlotEllipse = record
    Center: TBGRAPlotPoint;
    RadiusX, RadiusY: double;
  end;

  TBGRAPlotArc = record
    Ellipse: TBGRAPlotEllipse;
    StartAngle, SweepAngle: double;
  end;

  TBGRAPlotBezier = record
    P0, P1, P2, P3: TBGRAPlotPoint;
  end;

  TBGRAPlotBounds = record
    XMin, YMin, XMax, YMax: double;
  end;

  TBGRAPlotPixelRect = record
    Left, Top, Right, Bottom: double;
  end;

  { Mapping of an axis from data values to the screen.
    psLinear: x.
    psLog10: log10 x (x > 0); ticks at 1, 2, 5 or powers of ten.
    psLn: ln x (x > 0); same geometry as psLog10, ticks and labels in ln x.
    psDecibel: 20 log10 x, amplitude ratios (x > 0); ticks and labels in dB.
    psDecibelPower: 10 log10 x, power ratios (x > 0); ticks and labels in dB.
    psReciprocal: -1/x (x > 0): x grows to the right/top, compressed at
      large values, e.g. temperature in an Arrhenius plot.
    psCustom: functions set with TBGRAPlotView.SetCustomScale; linear until
      they are set. }
  TBGRAPlotScaleKind = (psLinear, psLog10, psLn, psDecibel, psDecibelPower,
    psReciprocal, psCustom);

  { Forward must be strictly increasing on its domain and return NaN (or
    raise) outside it; Inverse is its inverse. }
  TBGRAPlotScaleFunc = function(AValue: double): double;

  { A scale: its kind and, for psCustom, its functions. An assignment from
    TBGRAPlotScaleKind gives the built-in scale. }
  TBGRAPlotScale = record
    Kind: TBGRAPlotScaleKind;
    ForwardFunc, InverseFunc: TBGRAPlotScaleFunc;
    { Value in scale space; raises EBGRAPlotError outside the domain. }
    function Forward(AValue: double): double;
    { Value from scale space; raises EBGRAPlotError when not representable. }
    function Inverse(AValue: double): double;
    { AValue is in the domain of the scale. }
    function Valid(AValue: double): boolean;
    function IsLinear: boolean;
    { Ticks and labels are in scale space (ln, dB) rather than data values. }
    function LabelsInScaleSpace: boolean;
  end;

  TBGRAPlotAspect = (paFree, paEqual);

  { Vertical axis of a shape or drawing: the primary Y axis (left) or the
    secondary one (right, Viewport.Y2Min..Y2Max). }
  TBGRAPlotYAxisKind = (yaPrimary, yaSecondary);

  { Horizontal axis of a shape or drawing: the primary X axis (bottom) or
    the secondary one (top, Viewport.X2Min..X2Max). }
  TBGRAPlotXAxisKind = (xaPrimary, xaSecondary);

  { Axis of the viewport: primary X and Y, secondary X and Y. }
  TBGRAPlotViewAxis = (vaX, vaY, vaX2, vaY2);
  TBGRAPlotViewAxes = set of TBGRAPlotViewAxis;

  { Coordinates of a shape: data values on its axes, or fractions 0..1 of
    the plot area or of the whole control (X from the left, Y from the
    bottom), for notes anchored to the screen. }
  TBGRAPlotCoordinates = (pcData, pcPlotArea, pcControl);
  TBGRAPlotScales = array[TBGRAPlotViewAxis] of TBGRAPlotScale;

function PlotPoint(X, Y: double): TBGRAPlotPoint;
function PlotBounds(XMin, YMin, XMax, YMax: double): TBGRAPlotBounds;
function PlotSegment(const A, B: TBGRAPlotPoint): TBGRAPlotSegment;
function PlotCircle(CX, CY, Radius: double): TBGRAPlotCircle;
function PlotEllipse(CX, CY, RX, RY: double): TBGRAPlotEllipse;
function PlotFinite(AValue: double): boolean;
{ AMantissa * 10^N, with AMantissa >= 1; Infinity above the Double range. It
  never raises: on Win64 Math.Power(10, N) overflows from N = 256. }
function PlotPow10(N: integer; AMantissa: double = 1): double;
function PlotPointFinite(const P: TBGRAPlotPoint): boolean;
function PlotScaleForward(Value: double; const Scale: TBGRAPlotScale): double;
function PlotScaleInverse(Value: double; const Scale: TBGRAPlotScale): double;
function PlotCustomScale(AForward, AInverse: TBGRAPlotScaleFunc): TBGRAPlotScale;

operator := (AKind: TBGRAPlotScaleKind) R: TBGRAPlotScale;
operator =(const A, B: TBGRAPlotScale) R: boolean;

implementation

uses Math;

function PlotPoint(X, Y: double): TBGRAPlotPoint;
begin
  Result.X := X;
  Result.Y := Y;
end;

function PlotBounds(XMin, YMin, XMax, YMax: double): TBGRAPlotBounds;
begin
  Result.XMin := XMin;
  Result.YMin := YMin;
  Result.XMax := XMax;
  Result.YMax := YMax;
end;

function PlotSegment(const A, B: TBGRAPlotPoint): TBGRAPlotSegment;
begin
  Result.A := A;
  Result.B := B;
end;

function PlotCircle(CX, CY, Radius: double): TBGRAPlotCircle;
begin
  Result.Center := PlotPoint(CX, CY);
  Result.Radius := Radius;
end;

function PlotEllipse(CX, CY, RX, RY: double): TBGRAPlotEllipse;
begin
  Result.Center := PlotPoint(CX, CY);
  Result.RadiusX := RX;
  Result.RadiusY := RY;
end;

function PlotFinite(AValue: double): boolean;
begin
  Result := not (IsNan(AValue) or IsInfinite(AValue));
end;

function PlotPow10(N: integer; AMantissa: double): double;
begin
  if N > 308 then Exit(Infinity);
  { The mantissa first: 10^N alone can underflow to 0. }
  if N < -200 then Exit(Power(10, N + 200) * AMantissa * Power(10, -200));
  { Power squares the base once more than needed. }
  if N > 200 then Result := Power(10, 200) * Power(10, N - 200)
  else
    Result := Power(10, N);
  if Result > MaxDouble / AMantissa then Result := Infinity
  else
    Result := Result * AMantissa;
end;

function PlotPointFinite(const P: TBGRAPlotPoint): boolean;
begin
  Result := PlotFinite(P.X) and PlotFinite(P.Y);
end;

operator := (AKind: TBGRAPlotScaleKind) R: TBGRAPlotScale;
begin
  R.Kind := AKind;
  R.ForwardFunc := nil;
  R.InverseFunc := nil;
end;

operator =(const A, B: TBGRAPlotScale) R: boolean;
begin
  R := (A.Kind = B.Kind) and (Pointer(A.ForwardFunc) = Pointer(B.ForwardFunc)) and
    (Pointer(A.InverseFunc) = Pointer(B.InverseFunc));
end;

function PlotCustomScale(AForward, AInverse: TBGRAPlotScaleFunc): TBGRAPlotScale;
begin
  if Assigned(AForward) <> Assigned(AInverse) then
    raise EBGRAPlotError.Create('A custom scale needs both functions');

  Result.Kind := psCustom;
  Result.ForwardFunc := AForward;
  Result.InverseFunc := AInverse;
end;

{ 10^V, or e^V, within the Double range. }
function SafePower(Base, V: double): double;
begin
  if not PlotFinite(V) or (V * Log10(Base) > 308.2547155599167) or (V * Log10(Base) < -324) then
    raise EBGRAPlotError.Create('Inverse scale is outside Double range');

  try
    { Power squares the base once more than needed for an integer V, which on
      Win64 overflows with valid results from about 1e222. }
    if (Frac(V) = 0) and (V * Log10(Base) > 200) then
      Result := Power(Base, V / 2) * Power(Base, V / 2)
    else
      Result := Power(Base, V);
  except
    on E: EMathError do raise EBGRAPlotError.Create(
        'Inverse scale is not representable');
  end;
end;

function TBGRAPlotScale.IsLinear: boolean;
begin
  Result := (Kind = psLinear) or ((Kind = psCustom) and not Assigned(ForwardFunc));
end;

function TBGRAPlotScale.LabelsInScaleSpace: boolean;
begin
  Result := Kind in [psLn, psDecibel, psDecibelPower];
end;

function TBGRAPlotScale.Valid(AValue: double): boolean;
begin
  if not PlotFinite(AValue) then Exit(False);

  case Kind of
    psLinear: Result := True;
    psCustom:
      if not Assigned(ForwardFunc) then
        Result := True
      else
        try
          Result := PlotFinite(ForwardFunc(AValue));
        except
          Result := False;
        end;
    else
      Result := AValue > 0;
  end;
end;

function TBGRAPlotScale.Forward(AValue: double): double;
begin
  if not Valid(AValue) then
    raise EBGRAPlotError.Create('Value outside scale domain');

  case Kind of
    psLinear:       Result := AValue;
    psLog10:        Result := Log10(AValue);
    psLn:           Result := Ln(AValue);
    psDecibel:      Result := 20 * Log10(AValue);
    psDecibelPower: Result := 10 * Log10(AValue);
    psReciprocal:   Result := -1 / AValue;
  else
    if not Assigned(ForwardFunc) then
      Result := AValue
    else
      Result := ForwardFunc(AValue);
  end;
end;

function TBGRAPlotScale.Inverse(AValue: double): double;
begin
  if not PlotFinite(AValue) then
    raise EBGRAPlotError.Create('Inverse scale is not representable');

  case Kind of
    psLinear:       Result := AValue;
    psLog10:        Result := SafePower(10, AValue);
    psLn:           Result := SafePower(Exp(1), AValue);
    psDecibel:      Result := SafePower(10, AValue / 20);
    psDecibelPower: Result := SafePower(10, AValue / 10);
    psReciprocal:
    begin
      if AValue >= 0 then
        raise EBGRAPlotError.Create('Inverse scale is outside the domain');

      Result := -1 / AValue;
    end;
    else
      if not Assigned(InverseFunc) then
        Result := AValue
      else
        try
          Result := InverseFunc(AValue);
        except
          on E: EBGRAPlotError do raise;
          on E: Exception do raise EBGRAPlotError.Create('Inverse scale is not representable');
        end;
  end;

  if not Valid(Result) then
    raise EBGRAPlotError.Create('Inverse scale is not representable');
end;

function PlotScaleForward(Value: double; const Scale: TBGRAPlotScale): double;
begin
  Result := Scale.Forward(Value);
end;

function PlotScaleInverse(Value: double; const Scale: TBGRAPlotScale): double;
begin
  Result := Scale.Inverse(Value);
end;

end.
