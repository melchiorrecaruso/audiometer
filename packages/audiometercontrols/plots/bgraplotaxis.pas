// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotAxis;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, BGRAPlotTypes;

type
  TBGRAPlotTicks = array of double;

  { Range of values that the axis shows, like LCL size constraints. An
    enabled limit replaces the data bound in AutoScale (fit) and is never
    exceeded by zoom and pan. }
  TBGRAPlotAxisConstraints = class(TPersistent)
  private
    FMin, FMax: double;
    FUseMin, FUseMax: boolean;
    FOnChange: TNotifyEvent;
    procedure SetLimit(Index: integer; V: double);
    function GetLimit(Index: integer): double;
    procedure SetUse(Index: integer; V: boolean);
    function GetUse(Index: integer): boolean;
    procedure Changed;
  public
    procedure Assign(Source: TPersistent); override;
    { AMin/AMax replaced by the enabled limits. }
    procedure Apply(var AMin, AMax: double);
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Min: double index 0 read GetLimit write SetLimit;
    property Max: double index 1 read GetLimit write SetLimit;
    property UseMin: boolean index 0 read GetUse write SetUse default False;
    property UseMax: boolean index 1 read GetUse write SetUse default False;
  end;

  { Text of the axis caption: "Title [Units]". The plotter extends it with
    position and color. }
  TBGRAPlotAxisTitle = class(TPersistent)
  private
    FText, FUnits: string;
    FOnChange: TNotifyEvent;
    procedure SetText(const V: string);
    procedure SetUnits(const V: string);
  protected
    procedure Changed;
  public
    constructor Create; virtual;
    procedure Assign(Source: TPersistent); override;
    { Text and units together, e.g. "Pressure [hPa]". }
    function Caption: string;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Text: string read FText write SetText;
    { Also appended to the values of the value tip. }
    property Units: string read FUnits write SetUnits;
  end;

  TBGRAPlotAxisTitleClass = class of TBGRAPlotAxisTitle;

  { Placement and format of the ticks of an axis. }
  TBGRAPlotAxisTicks = class(TPersistent)
  private
    FCount: integer;
    FInterval: double;
    FIntegerOnly, FTimeLabels: boolean;
    FLabelFormat: string;
    FOnChange: TNotifyEvent;
    procedure SetCount(V: integer);
    procedure SetInterval(V: double);
    procedure SetIntegerOnly(V: boolean);
    procedure SetTimeLabels(V: boolean);
    procedure SetLabelFormat(const V: string);
    function LabelFormatStored: boolean;
    procedure Changed;
  public
    constructor Create;
    procedure Assign(Source: TPersistent); override;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    { Approximate number of intervals, 2..50. }
    property Count: integer read FCount write SetCount default 6;
    { Zero selects automatic nice ticks. A positive interval (linear axes)
      is the preferred step: zooming out doubles it, zooming in halves it
      while the labels stay short, then uses automatic 1-2-5 steps. On ln
      and dB scales it is in ln or dB units. }
    property Interval: double read FInterval write SetInterval;
    { Steps of at least 1, e.g. for indexes. }
    property IntegerOnly: boolean read FIntegerOnly write SetIntegerOnly default False;
    { FormatFloat format of the labels; very large or small values use the
      exponent notation. }
    property LabelFormat: string
      read FLabelFormat write SetLabelFormat stored LabelFormatStored;
    { Labels as minutes:seconds. }
    property TimeLabels: boolean read FTimeLabels write SetTimeLabels default False;
  end;

  TBGRAPlotAxis = class(TPersistent)
  private
    FConstraints: TBGRAPlotAxisConstraints;
    FTitle: TBGRAPlotAxisTitle;
    FTicks: TBGRAPlotAxisTicks;
    FVisible: boolean;
    FOnChange: TNotifyEvent;
    procedure SetVisible(V: boolean);
    procedure SetConstraints(V: TBGRAPlotAxisConstraints);
    procedure SetTicks(V: TBGRAPlotAxisTicks);
    procedure SubChanged(Sender: TObject);
    { 1-2-5 ticks of a linear range; UseInterval applies Ticks.Interval and
      Ticks.IntegerOnly. }
    function NiceTicks(AMin, AMax: double; UseInterval: boolean): TBGRAPlotTicks;
    { Round values spread evenly on the screen, for scales without a
      regular structure (reciprocal, custom). }
    function AdaptiveTicks(AMin, AMax: double;
      const Scale: TBGRAPlotScale): TBGRAPlotTicks;
  protected
    procedure Changed;
    { Class of Title, created by the constructor. }
    class function TitleClass: TBGRAPlotAxisTitleClass; virtual;
    procedure SetTitle(V: TBGRAPlotAxisTitle);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    { Tick positions, as data values. On ln and dB scales Ticks.Interval and
      Ticks.IntegerOnly are in ln or dB units. }
    function TickValues(AMin, AMax: double; const Scale: TBGRAPlotScale): TBGRAPlotTicks;
      overload;
    function TickValues(AMin, AMax: double): TBGRAPlotTicks; overload;
    function LabelText(Value: double): string; overload;
    { On ln and dB scales the label shows the value in ln or dB. }
    function LabelText(Value: double; const Scale: TBGRAPlotScale): string; overload;
    { Published by the plotter axes with their own class. }
    property Title: TBGRAPlotAxisTitle read FTitle write SetTitle;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Visible: boolean read FVisible write SetVisible default True;
    property Ticks: TBGRAPlotAxisTicks read FTicks write SetTicks;
    property Constraints: TBGRAPlotAxisConstraints
      read FConstraints write SetConstraints;
  end;

implementation

uses Math;

  { TBGRAPlotAxisConstraints }

procedure TBGRAPlotAxisConstraints.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

function TBGRAPlotAxisConstraints.GetLimit(Index: integer): double;
begin
  if Index = 0 then Result := FMin
  else
    Result := FMax;
end;

procedure TBGRAPlotAxisConstraints.SetLimit(Index: integer; V: double);
begin
  if not PlotFinite(V) then raise EBGRAPlotError.Create('Axis limit must be finite');
  if GetLimit(Index) = V then Exit;
  if Index = 0 then FMin := V
  else
    FMax := V;
  Changed;
end;

function TBGRAPlotAxisConstraints.GetUse(Index: integer): boolean;
begin
  if Index = 0 then Result := FUseMin
  else
    Result := FUseMax;
end;

procedure TBGRAPlotAxisConstraints.SetUse(Index: integer; V: boolean);
begin
  if GetUse(Index) = V then Exit;
  if Index = 0 then FUseMin := V
  else
    FUseMax := V;
  Changed;
end;

procedure TBGRAPlotAxisConstraints.Assign(Source: TPersistent);
var
  S: TBGRAPlotAxisConstraints;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotAxisConstraints then
  begin
    S := TBGRAPlotAxisConstraints(Source);
    FMin := S.FMin;
    FMax := S.FMax;
    FUseMin := S.FUseMin;
    FUseMax := S.FUseMax;
    Changed;
  end
  else
    inherited Assign(Source);
end;

procedure TBGRAPlotAxisConstraints.Apply(var AMin, AMax: double);
begin
  if FUseMin then AMin := FMin;
  if FUseMax then AMax := FMax;
end;

{ TBGRAPlotAxisTitle }

constructor TBGRAPlotAxisTitle.Create;
begin
  inherited Create;
end;

procedure TBGRAPlotAxisTitle.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotAxisTitle.SetText(const V: string);
begin
  if FText = V then Exit;
  FText := V;
  Changed;
end;

procedure TBGRAPlotAxisTitle.SetUnits(const V: string);
begin
  if FUnits = V then Exit;
  FUnits := V;
  Changed;
end;

procedure TBGRAPlotAxisTitle.Assign(Source: TPersistent);
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotAxisTitle then
  begin
    FText := TBGRAPlotAxisTitle(Source).FText;
    FUnits := TBGRAPlotAxisTitle(Source).FUnits;
    Changed;
  end
  else
    inherited Assign(Source);
end;

function TBGRAPlotAxisTitle.Caption: string;
begin
  Result := FText;
  if FUnits <> '' then
    if Result = '' then Result := FUnits
    else
      Result := Result + ' [' + FUnits + ']';
end;

{ TBGRAPlotAxisTicks }

const
  DefaultLabelFormat = '0.###';

constructor TBGRAPlotAxisTicks.Create;
begin
  inherited Create;
  FCount := 6;
  FLabelFormat := DefaultLabelFormat;
end;

procedure TBGRAPlotAxisTicks.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotAxisTicks.SetCount(V: integer);
begin
  V := EnsureRange(V, 2, 50);
  if FCount = V then Exit;
  FCount := V;
  Changed;
end;

procedure TBGRAPlotAxisTicks.SetInterval(V: double);
begin
  if not PlotFinite(V) or (V < 0) then
    raise EBGRAPlotError.Create('Tick interval must be finite and nonnegative');
  if FInterval = V then Exit;
  FInterval := V;
  Changed;
end;

procedure TBGRAPlotAxisTicks.SetIntegerOnly(V: boolean);
begin
  if FIntegerOnly = V then Exit;
  FIntegerOnly := V;
  Changed;
end;

procedure TBGRAPlotAxisTicks.SetTimeLabels(V: boolean);
begin
  if FTimeLabels = V then Exit;
  FTimeLabels := V;
  Changed;
end;

procedure TBGRAPlotAxisTicks.SetLabelFormat(const V: string);
begin
  if FLabelFormat = V then Exit;
  FLabelFormat := V;
  Changed;
end;

function TBGRAPlotAxisTicks.LabelFormatStored: boolean;
begin
  Result := FLabelFormat <> DefaultLabelFormat;
end;

procedure TBGRAPlotAxisTicks.Assign(Source: TPersistent);
var
  S: TBGRAPlotAxisTicks;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotAxisTicks then
  begin
    S := TBGRAPlotAxisTicks(Source);
    FCount := S.FCount;
    FInterval := S.FInterval;
    FIntegerOnly := S.FIntegerOnly;
    FTimeLabels := S.FTimeLabels;
    FLabelFormat := S.FLabelFormat;
    Changed;
  end
  else
    inherited Assign(Source);
end;

{ TBGRAPlotAxis }

constructor TBGRAPlotAxis.Create;
begin
  inherited Create;
  FConstraints := TBGRAPlotAxisConstraints.Create;
  FConstraints.OnChange := @SubChanged;
  FTitle := TitleClass.Create;
  FTitle.OnChange := @SubChanged;
  FTicks := TBGRAPlotAxisTicks.Create;
  FTicks.OnChange := @SubChanged;
  FVisible := True;
end;

destructor TBGRAPlotAxis.Destroy;
begin
  FTicks.Free;
  FTitle.Free;
  FConstraints.Free;
  inherited Destroy;
end;

class function TBGRAPlotAxis.TitleClass: TBGRAPlotAxisTitleClass;
begin
  Result := TBGRAPlotAxisTitle;
end;

procedure TBGRAPlotAxis.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotAxis.SubChanged(Sender: TObject);
begin
  Changed;
end;

procedure TBGRAPlotAxis.SetVisible(V: boolean);
begin
  if FVisible = V then Exit;
  FVisible := V;
  Changed;
end;

procedure TBGRAPlotAxis.SetConstraints(V: TBGRAPlotAxisConstraints);
begin
  FConstraints.Assign(V);
end;

procedure TBGRAPlotAxis.SetTicks(V: TBGRAPlotAxisTicks);
begin
  FTicks.Assign(V);
end;

procedure TBGRAPlotAxis.SetTitle(V: TBGRAPlotAxisTitle);
begin
  FTitle.Assign(V);
end;

procedure TBGRAPlotAxis.Assign(Source: TPersistent);
var
  S: TBGRAPlotAxis;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotAxis then
  begin
    S := TBGRAPlotAxis(Source);
    FVisible := S.FVisible;
    FTitle.OnChange := nil;
    FTicks.OnChange := nil;
    FConstraints.OnChange := nil;
    try
      FTitle.Assign(S.FTitle);
      FTicks.Assign(S.FTicks);
      FConstraints.Assign(S.FConstraints);
    finally
      FTitle.OnChange := @SubChanged;
      FTicks.OnChange := @SubChanged;
      FConstraints.OnChange := @SubChanged;
    end;
    Changed;
  end
  else
    inherited Assign(Source);
end;

{ At most one decimal digit, e.g. 3 or 1.5 but not 0.75. }
function IsNiceHalf(V: double): boolean;
begin
  Result := (V > 0) and SameValue(Frac(Abs(V) * 10), 0, 1e-9);
end;

{ Ticks of a logarithmic axis at the mantissas M of each decade, e.g.
  1, 2, 5, 10, 20, 50. }
function LogMantissaTicks(AMin, AMax: double; const M: array of integer): TBGRAPlotTicks;
var
  Decade, I, N: integer;
  V: double;
begin
  Result := nil;
  N := 0;
  for Decade := Floor(Log10(AMin)) to Floor(Log10(AMax)) do
    for I := 0 to High(M) do
    begin
      V := M[I] * Power(10, Decade);
      if (V < AMin * (1 - 1e-10)) or (V > AMax * (1 + 1e-10)) then Continue;
      SetLength(Result, N + 1);
      Result[N] := V;
      Inc(N);
    end;
end;

function TBGRAPlotAxis.TickValues(AMin, AMax: double): TBGRAPlotTicks;
begin
  Result := TickValues(AMin, AMax, psLinear);
end;

function TBGRAPlotAxis.TickValues(AMin, AMax: double;
  const Scale: TBGRAPlotScale): TBGRAPlotTicks;
var
  S: TBGRAPlotTicks;
  Step, First: double;
  I, N: integer;
begin
  Result := nil;
  if not (PlotFinite(AMin) and PlotFinite(AMax)) or (AMax <= AMin) then Exit;
  if not (Scale.Valid(AMin) and Scale.Valid(AMax)) then Exit;
  if Scale.IsLinear then Exit(NiceTicks(AMin, AMax, True));
  if Scale.LabelsInScaleSpace then
  begin
    { Regular steps in ln or dB, back to data values. }
    S := NiceTicks(Scale.Forward(AMin), Scale.Forward(AMax), True);
    SetLength(Result, Length(S));
    N := 0;
    for I := 0 to High(S) do
    try
      Result[N] := Scale.Inverse(S[I]);
      Inc(N);
    except
      on E: EBGRAPlotError do ;
    end;
    SetLength(Result, N);
    Exit;
  end;
  if Scale.Kind <> psLog10 then Exit(AdaptiveTicks(AMin, AMax, Scale));
  if Log10(AMax) - Log10(AMin) < 1 then Exit(NiceTicks(AMin, AMax, False));
  { Few decades: also 2 and 5 (or 3) of each decade, so that the grid has
    lines inside the range and not only at the powers of ten. }
  if Log10(AMax) - Log10(AMin) <= FTicks.Count then
  begin
    Result := LogMantissaTicks(AMin, AMax, [1, 2, 5]);
    if Length(Result) <= FTicks.Count + 1 then Exit;
    Result := LogMantissaTicks(AMin, AMax, [1, 3]);
    if Length(Result) <= FTicks.Count + 1 then Exit;
  end;
  Step := Max(1, Ceil((Log10(AMax) - Log10(AMin)) / FTicks.Count));
  First := Ceil(Log10(AMin) / Step) * Step;
  N := Max(0, Min(100, Floor((Log10(AMax) - First) / Step + 1e-8) + 1));
  SetLength(Result, N);
  for I := 0 to N - 1 do Result[I] := Power(10, First + I * Step);
end;

function TBGRAPlotAxis.AdaptiveTicks(AMin, AMax: double;
  const Scale: TBGRAPlotScale): TBGRAPlotTicks;
const
  Mantissas: array[0..2] of integer = (5, 2, 1);
var
  S0, S1, Gap, Step, V, SV, Local: double;
  Pos: array of double; // screen (scale space) positions of Result
  Decade, M, I, N: integer;
  J, J0, J1: int64;
  Spaced: boolean;
begin
  Result := nil;
  Pos := nil;
  S0 := Scale.Forward(AMin);
  S1 := Scale.Forward(AMax);
  { Minimum distance between ticks on the screen. }
  Gap := (S1 - S0) / (FTicks.Count + 1);
  N := 0;
  { Roundest values first (multiples of 1000, 500, 200, 100, 50...): each
    is kept if no chosen tick is closer than Gap on the screen, and if its
    step is not much finer than the data span of Gap around it (else 380
    would fill the space between 300 and 500). }
  Decade := Ceil(Log10(Max(Abs(AMin), Abs(AMax)))) + 1;
  repeat
    for M in Mantissas do
    begin
      Step := M * Power(10, Decade - 1);
      if (Abs(AMin / Step) > 9e15) or (Abs(AMax / Step) > 9e15) then Exit;
      J0 := Ceil64(AMin / Step - 1e-9);
      J1 := Floor64(AMax / Step + 1e-9);
      if J1 - J0 > 5000 then Exit; // finer steps cannot add readable ticks
      for J := J0 to J1 do
      begin
        V := J * Step;
        if not Scale.Valid(V) then Continue;
        try
          SV := Scale.Forward(V);
        except
          on E: EBGRAPlotError do Continue;
        end;
        Spaced := True;
        for I := 0 to N - 1 do
          if Abs(Pos[I] - SV) < Gap then
          begin
            Spaced := False;
            Break;
          end;
        if not Spaced then Continue;
        try
          Local := Scale.Inverse(Min(S1, SV + Gap / 2)) -
            Scale.Inverse(Max(S0, SV - Gap / 2));
        except
          on E: EBGRAPlotError do Continue;
        end;
        { The power of ten of V caps the requirement: 100 stays a good
          tick even where the scale is very compressed. }
        if V <> 0 then Local := Min(Local, 2 * Power(10, Floor(Log10(Abs(V)))));
        if Step < Local / 2 then Continue;
        { Insert in increasing order. }
        SetLength(Result, N + 1);
        SetLength(Pos, N + 1);
        I := N;
        while (I > 0) and (Pos[I - 1] > SV) do
        begin
          Result[I] := Result[I - 1];
          Pos[I] := Pos[I - 1];
          Dec(I);
        end;
        Result[I] := V;
        Pos[I] := SV;
        Inc(N);
      end;
    end;
    Dec(Decade);
  until Decade < -320;
end;

function TBGRAPlotAxis.NiceTicks(AMin, AMax: double;
  UseInterval: boolean): TBGRAPlotTicks;
var
  Raw, Base, Step, Fraction, First, V: double;
  I, N: integer;
begin
  Result := nil;
  if not (PlotFinite(AMin) and PlotFinite(AMax)) or (AMax <= AMin) then Exit;
  Raw := (AMax - AMin) / FTicks.Count;
  if (Raw <= 0) or not PlotFinite(Raw) then Exit;
  Base := Power(10, Floor(Log10(Raw)));
  Fraction := Raw / Base;
  if Fraction <= 1 then Step := Base
  else if Fraction <= 2 then Step := 2 * Base
  else if Fraction <= 5 then Step := 5 * Base
  else
    Step := 10 * Base;
  { Ticks.Interval is the preferred step. Zooming out doubles it; zooming in
    halves it while the half keeps at most one decimal digit (24, 12, 6, 3),
    then the automatic 1-2-5 step takes over, so labels stay readable. In
    both cases about Ticks.Count labels remain visible. }
  if UseInterval and (FTicks.Interval > 0) then
  begin
    V := FTicks.Interval;
    while (V / 2 >= Raw) and IsNiceHalf(V / 2) do V := V / 2;
    while V < Raw do V := V * 2;
    if V / 2 < Raw then Step := V; // else keep the automatic step
  end;
  { From 2^52 up every representable Double is already integral. }
  if UseInterval and FTicks.IntegerOnly and (Step < 4503599627370496.0) then
    Step := Max(1, Ceil64(Step));
  { Bound allocation and avoid integer overflow for tiny user intervals. }
  if not PlotFinite(AMin / Step) or not PlotFinite(AMax / Step) or
    (Abs(AMin / Step) > 9e15) or (Abs(AMax / Step) > 9e15) then Exit;
  First := Ceil64(AMin / Step - 1e-10) * Step;
  Raw := (AMax - First) / Step;
  if not PlotFinite(Raw) or (Raw > 999) then Exit;
  N := Min(1000, Max(0, Floor(Raw + 1e-8) + 1));
  SetLength(Result, N);
  for I := 0 to N - 1 do
  begin
    V := First + I * Step;
    if Abs(V) < Step * 1e-10 then V := 0;
    Result[I] := V;
  end;
end;

function TBGRAPlotAxis.LabelText(Value: double; const Scale: TBGRAPlotScale): string;
begin
  if Scale.LabelsInScaleSpace and Scale.Valid(Value) then
  begin
    Value := Scale.Forward(Value);
    { Ticks come back from data values: drop the rounding noise. }
    if Abs(Value) < 1e-9 then Value := 0;
  end;
  Result := LabelText(Value);
end;

function TBGRAPlotAxis.LabelText(Value: double): string;
var
  SignText: string;
  TotalSeconds: int64;
  Milliseconds: integer;
begin
  if FTicks.TimeLabels and (Abs(Value) < 1e15) then
  begin
    SignText := '';
    if Value < 0 then SignText := '-';
    TotalSeconds := Trunc(Abs(Value));
    Milliseconds := Round(Frac(Abs(Value)) * 1000);
    if Milliseconds = 1000 then
    begin
      Inc(TotalSeconds);
      Milliseconds := 0;
    end;
    Result := SignText + IntToStr(TotalSeconds div 60) + ':' +
      FormatFloat('00.###', TotalSeconds mod 60 + Milliseconds / 1000);
  end
  else if (Abs(Value) >= 1e7) or ((Value <> 0) and (Abs(Value) < 0.001)) then
    Result := FormatFloat('0.###E+00', Value)
  else
    Result := FormatFloat(FTicks.LabelFormat, Value);
end;

end.
