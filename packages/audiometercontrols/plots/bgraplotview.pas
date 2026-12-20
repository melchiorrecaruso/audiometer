// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotView;

{$mode objfpc}{$H+}

interface

uses Classes, BGRAPlotTypes;

type
  { Persistent viewport configuration, independent of controls and rendering.
    Owner is non-owning and only consulted for LFM loading state.
    Secondary axes: mouse navigation moves them together with the primary
    ones; setting the primary bounds from code leaves them unchanged. }
  TBGRAPlotView = class(TPersistent)
  private
    FBounds: TBGRAPlotBounds;
    { X2 in XMin..XMax, Y2 in YMin..YMax. }
    FSecondary: TBGRAPlotBounds;
    FOwner: TComponent;
    FAspect: TBGRAPlotAspect;
    FScales: TBGRAPlotScales;
    FInverted: TBGRAPlotViewAxes;
    FOnChange: TNotifyEvent;
    function IsLoading: boolean;
    function GetScaleKind(Index: integer): TBGRAPlotScaleKind;
    procedure SetScaleKind(Index: integer; Value: TBGRAPlotScaleKind);
    function GetScale(AAxis: TBGRAPlotViewAxis): TBGRAPlotScale;
    function GetAxisScaleKind(AAxis: TBGRAPlotViewAxis): TBGRAPlotScaleKind;
    procedure SetAxisScaleKind(AAxis: TBGRAPlotViewAxis; Value: TBGRAPlotScaleKind);
    function GetAxisInverted(AAxis: TBGRAPlotViewAxis): boolean;
    procedure SetAxisInverted(AAxis: TBGRAPlotViewAxis; Value: boolean);
    function GetLimit(Index: integer): double;
    procedure SetLimit(Index: integer; Value: double);
    procedure SetAspect(Value: TBGRAPlotAspect);
    procedure SetInverted(Value: TBGRAPlotViewAxes);
    { Validates everything first, then commits with a single OnChange. }
    procedure Apply(const ABounds, ASecondary: TBGRAPlotBounds;
      AAspect: TBGRAPlotAspect; const AScales: TBGRAPlotScales;
      AInverted: TBGRAPlotViewAxes);
    procedure Changed;
  public
    constructor Create(AOwner: TComponent = nil);
    procedure Configure(const ABounds: TBGRAPlotBounds; AAspect: TBGRAPlotAspect;
      const AScaleX, AScaleY: TBGRAPlotScale); overload;
    { Linear scales. }
    procedure Configure(const ABounds: TBGRAPlotBounds;
      AAspect: TBGRAPlotAspect = paFree); overload;
    { Range and scale of the secondary X axis. }
    procedure ConfigureX2(AX2Min, AX2Max: double; const AScaleX2: TBGRAPlotScale);
      overload;
    procedure ConfigureX2(AX2Min, AX2Max: double); overload;
    { Range and scale of the secondary Y axis. }
    procedure ConfigureY2(AY2Min, AY2Max: double; const AScaleY2: TBGRAPlotScale);
      overload;
    procedure ConfigureY2(AY2Min, AY2Max: double); overload;
    { Custom scale of an axis, e.g. SetCustomScale(vaX, @SqrtFwd, @SqrtInv).
      The functions are not streamed: set them again after loading (the
      axis is linear until then). The current limits must be in the domain. }
    procedure SetCustomScale(AAxis: TBGRAPlotViewAxis;
      AForward, AInverse: TBGRAPlotScaleFunc);
    { Primary and secondary ranges together (X2 in ASecondary.XMin..XMax,
      Y2 in ASecondary.YMin..YMax). }
    procedure SetRanges(const ABounds, ASecondary: TBGRAPlotBounds);
    procedure Assign(Source: TPersistent); override;
    procedure SetBounds(const Value: TBGRAPlotBounds);
    property Bounds: TBGRAPlotBounds read FBounds write SetBounds;
    { X2 in XMin..XMax, Y2 in YMin..YMax. }
    property SecondaryBounds: TBGRAPlotBounds read FSecondary;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { Complete scales, including custom functions. }
    property Scales[AAxis: TBGRAPlotViewAxis]: TBGRAPlotScale read GetScale;
    { Kind of scale and orientation of one axis. TBGRAPlotter publishes them
      in each axis (e.g. PrimaryAxes.X.Scale and PrimaryAxes.X.Inverted). }
    property ScaleKinds[AAxis: TBGRAPlotViewAxis]: TBGRAPlotScaleKind
      read GetAxisScaleKind write SetAxisScaleKind;
    property AxisInverted[AAxis: TBGRAPlotViewAxis]: boolean
      read GetAxisInverted write SetAxisInverted;
    property ScaleX: TBGRAPlotScaleKind index 0 read GetScaleKind write SetScaleKind;
    property ScaleY: TBGRAPlotScaleKind index 1 read GetScaleKind write SetScaleKind;
    property ScaleX2: TBGRAPlotScaleKind index 2 read GetScaleKind write SetScaleKind;
    property ScaleY2: TBGRAPlotScaleKind index 3 read GetScaleKind write SetScaleKind;
    { Inverted axes: X grows from right to left, Y from top to bottom
      (e.g. depth). Each secondary axis has its own setting. }
    property Inverted: TBGRAPlotViewAxes read FInverted write SetInverted;
  published
    { Visible ranges: they change with zoom and pan. Scales and orientation
      are streamed by the axes of TBGRAPlotter. Always stored (nodefault):
      without it a limit set to 0 would not be written, and would load as
      the initial 10. }
    property XMin: double index 0 read GetLimit write SetLimit nodefault;
    property YMin: double index 1 read GetLimit write SetLimit nodefault;
    property XMax: double index 2 read GetLimit write SetLimit nodefault;
    property YMax: double index 3 read GetLimit write SetLimit nodefault;
    property X2Min: double index 4 read GetLimit write SetLimit nodefault;
    property Y2Min: double index 5 read GetLimit write SetLimit nodefault;
    property X2Max: double index 6 read GetLimit write SetLimit nodefault;
    property Y2Max: double index 7 read GetLimit write SetLimit nodefault;
    property Aspect: TBGRAPlotAspect read FAspect write SetAspect default paFree;
  end;

implementation

uses Types, BGRAPlotTransform;

function SameBounds(const A, B: TBGRAPlotBounds): boolean;
begin
  Result := (A.XMin = B.XMin) and (A.YMin = B.YMin) and (A.XMax = B.XMax) and
    (A.YMax = B.YMax);
end;

constructor TBGRAPlotView.Create(AOwner: TComponent);
begin
  inherited Create;
  FOwner := AOwner;
  FBounds := PlotBounds(0, 0, 10, 10);
  FSecondary := PlotBounds(0, 0, 10, 10);
end;

function TBGRAPlotView.IsLoading: boolean;
begin
  Result := (FOwner <> nil) and (csLoading in FOwner.ComponentState);
end;

procedure TBGRAPlotView.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

{ Index 0..3: primary bounds, 4..7: secondary bounds, both in the field
  order XMin, YMin, XMax, YMax. }
function TBGRAPlotView.GetLimit(Index: integer): double;
var
  B: TBGRAPlotBounds;
begin
  if Index < 4 then B := FBounds
  else
    B := FSecondary;
  case Index mod 4 of
    0: Result := B.XMin;
    1: Result := B.YMin;
    2: Result := B.XMax;
    else
      Result := B.YMax;
  end;
end;

procedure TBGRAPlotView.SetLimit(Index: integer; Value: double);
var
  B: array[0..1] of TBGRAPlotBounds;
begin
  // LFM can stream individual limits in either order. Runtime setters validate
  // before committing; use Configure/SetRanges for atomic domain changes.
  if not PlotFinite(Value) then raise EBGRAPlotError.Create('View limit must be finite');
  B[0] := FBounds;
  B[1] := FSecondary;
  case Index mod 4 of
    0: B[Index div 4].XMin := Value;
    1: B[Index div 4].YMin := Value;
    2: B[Index div 4].XMax := Value;
    3: B[Index div 4].YMax := Value;
  end;
  if IsLoading then
  begin
    FBounds := B[0];
    FSecondary := B[1];
    Changed;
  end
  else
    SetRanges(B[0], B[1]);
end;

procedure TBGRAPlotView.Apply(const ABounds, ASecondary: TBGRAPlotBounds;
  AAspect: TBGRAPlotAspect; const AScales: TBGRAPlotScales;
  AInverted: TBGRAPlotViewAxes);
var
  T: TBGRAPlotTransform;
  A: TBGRAPlotViewAxis;
  Same: boolean;
begin
  T := Default(TBGRAPlotTransform);
  T.Configure(ABounds, Rect(0, 0, 100, 100), AAspect, AScales[vaX], AScales[vaY]);
  T.WithX(ASecondary.XMin, ASecondary.XMax, AScales[vaX2], vaX2 in AInverted);
  T.WithY(ASecondary.YMin, ASecondary.YMax, AScales[vaY2], vaY2 in AInverted);
  Same := SameBounds(FBounds, ABounds) and SameBounds(FSecondary, ASecondary) and
    (FAspect = AAspect) and (FInverted = AInverted);
  for A := Low(A) to High(A) do Same := Same and (FScales[A] = AScales[A]);
  if Same then Exit;
  FBounds := ABounds;
  FSecondary := ASecondary;
  FAspect := AAspect;
  FScales := AScales;
  FInverted := AInverted;
  Changed;
end;

procedure TBGRAPlotView.SetInverted(Value: TBGRAPlotViewAxes);
begin
  if IsLoading then
  begin
    FInverted := Value;
    Changed;
  end
  else
    Apply(FBounds, FSecondary, FAspect, FScales, Value);
end;

procedure TBGRAPlotView.SetBounds(const Value: TBGRAPlotBounds);
begin
  Apply(Value, FSecondary, FAspect, FScales, FInverted);
end;

procedure TBGRAPlotView.SetRanges(const ABounds, ASecondary: TBGRAPlotBounds);
begin
  Apply(ABounds, ASecondary, FAspect, FScales, FInverted);
end;

procedure TBGRAPlotView.Configure(const ABounds: TBGRAPlotBounds;
  AAspect: TBGRAPlotAspect; const AScaleX, AScaleY: TBGRAPlotScale);
var
  S: TBGRAPlotScales;
begin
  S := FScales;
  S[vaX] := AScaleX;
  S[vaY] := AScaleY;
  Apply(ABounds, FSecondary, AAspect, S, FInverted);
end;

procedure TBGRAPlotView.Configure(const ABounds: TBGRAPlotBounds;
  AAspect: TBGRAPlotAspect);
begin
  Configure(ABounds, AAspect, psLinear, psLinear);
end;

procedure TBGRAPlotView.ConfigureX2(AX2Min, AX2Max: double;
  const AScaleX2: TBGRAPlotScale);
var
  B: TBGRAPlotBounds;
  S: TBGRAPlotScales;
begin
  B := FSecondary;
  B.XMin := AX2Min;
  B.XMax := AX2Max;
  S := FScales;
  S[vaX2] := AScaleX2;
  Apply(FBounds, B, FAspect, S, FInverted);
end;

procedure TBGRAPlotView.ConfigureX2(AX2Min, AX2Max: double);
begin
  ConfigureX2(AX2Min, AX2Max, psLinear);
end;

procedure TBGRAPlotView.ConfigureY2(AY2Min, AY2Max: double;
  const AScaleY2: TBGRAPlotScale);
var
  B: TBGRAPlotBounds;
  S: TBGRAPlotScales;
begin
  B := FSecondary;
  B.YMin := AY2Min;
  B.YMax := AY2Max;
  S := FScales;
  S[vaY2] := AScaleY2;
  Apply(FBounds, B, FAspect, S, FInverted);
end;

procedure TBGRAPlotView.ConfigureY2(AY2Min, AY2Max: double);
begin
  ConfigureY2(AY2Min, AY2Max, psLinear);
end;

procedure TBGRAPlotView.SetCustomScale(AAxis: TBGRAPlotViewAxis;
  AForward, AInverse: TBGRAPlotScaleFunc);
var
  S: TBGRAPlotScales;
begin
  S := FScales;
  S[AAxis] := PlotCustomScale(AForward, AInverse);
  Apply(FBounds, FSecondary, FAspect, S, FInverted);
end;

function TBGRAPlotView.GetScale(AAxis: TBGRAPlotViewAxis): TBGRAPlotScale;
begin
  Result := FScales[AAxis];
end;

function TBGRAPlotView.GetScaleKind(Index: integer): TBGRAPlotScaleKind;
begin
  Result := FScales[TBGRAPlotViewAxis(Index)].Kind;
end;

procedure TBGRAPlotView.SetScaleKind(Index: integer; Value: TBGRAPlotScaleKind);
var
  S: TBGRAPlotScales;
  A: TBGRAPlotViewAxis;
begin
  A := TBGRAPlotViewAxis(Index);
  if FScales[A].Kind = Value then Exit; // keeps the custom functions
  S := FScales;
  S[A] := Value;
  if IsLoading then
  begin
    FScales := S;
    Changed;
  end
  else
    Apply(FBounds, FSecondary, FAspect, S, FInverted);
end;

function TBGRAPlotView.GetAxisScaleKind(AAxis: TBGRAPlotViewAxis): TBGRAPlotScaleKind;
begin
  Result := FScales[AAxis].Kind;
end;

procedure TBGRAPlotView.SetAxisScaleKind(AAxis: TBGRAPlotViewAxis;
  Value: TBGRAPlotScaleKind);
begin
  SetScaleKind(Ord(AAxis), Value);
end;

function TBGRAPlotView.GetAxisInverted(AAxis: TBGRAPlotViewAxis): boolean;
begin
  Result := AAxis in FInverted;
end;

procedure TBGRAPlotView.SetAxisInverted(AAxis: TBGRAPlotViewAxis; Value: boolean);
begin
  if Value then SetInverted(FInverted + [AAxis])
  else
    SetInverted(FInverted - [AAxis]);
end;

procedure TBGRAPlotView.SetAspect(Value: TBGRAPlotAspect);
begin
  if IsLoading then
  begin
    FAspect := Value;
    Changed;
  end
  else
    Apply(FBounds, FSecondary, Value, FScales, FInverted);
end;

procedure TBGRAPlotView.Assign(Source: TPersistent);
var
  S: TBGRAPlotView;
begin
  if Source is TBGRAPlotView then
  begin
    S := TBGRAPlotView(Source);
    Apply(S.FBounds, S.FSecondary, S.FAspect, S.FScales, S.FInverted);
  end
  else
    inherited Assign(Source);
end;

end.
