// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotColorMap;

{$mode objfpc}{$H+}

interface

uses Classes, BGRABitmapTypes, BGRAPlotTypes;

type
  TBGRAPlotPalette = (ppHeat, ppGray, ppBlueRed, ppCustom);

  TBGRAPlotColorMap = class(TPersistent)
  private
    FPalette: TBGRAPlotPalette;
    FNoData: TBGRAPixel;
    FColors: array[0..255] of TBGRAPixel;
    FOnChange: TNotifyEvent;
    procedure SetPalette(AValue: TBGRAPlotPalette);
    procedure SetNoData(AValue: TBGRAPixel);
    function GetNoDataARGB: longword;
    procedure SetNoDataARGB(AValue: longword);
    procedure ReadColors(Stream: TStream);
    procedure WriteColors(Stream: TStream);
    procedure Build(const Stops: array of TBGRAPixel);
  protected
    procedure DefineProperties(Filer: TFiler); override;
  public
    constructor Create;
    procedure Assign(Source: TPersistent); override;
    procedure SetColors(const Stops: array of TBGRAPixel);
    function Map(Value, RangeMin, RangeMax: double): TBGRAPixel;
    property NoDataColor: TBGRAPixel read FNoData write SetNoData;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Palette: TBGRAPlotPalette read FPalette write SetPalette default ppHeat;
    property NoDataARGB: longword read GetNoDataARGB write SetNoDataARGB default 0;
  end;

implementation

uses Math, BGRAGradientScanner;

constructor TBGRAPlotColorMap.Create;
begin
  inherited Create;
  FNoData := BGRAPixelTransparent;
  FPalette := ppCustom;
  SetPalette(ppHeat);
end;

procedure TBGRAPlotColorMap.Build(const Stops: array of TBGRAPixel);
var
  I: integer;
  Gradient: TBGRAMultiGradient;
begin
  if Length(Stops) < 2 then raise EBGRAPlotError.Create(
      'Palette needs at least two colors');
  Gradient := TBGRAMultiGradient.Create(Stops, False);
  try
    for I := 0 to 255 do
      FColors[I] := Gradient.GetColorAt(Round(I / 255 * 65536));
  finally
    Gradient.Free;
  end;
end;

procedure TBGRAPlotColorMap.SetPalette(AValue: TBGRAPlotPalette);
begin
  if AValue = FPalette then Exit;
  case AValue of
    ppHeat: Build([BGRA(12, 12, 35), BGRA(65, 30, 120), BGRA(195, 55, 70),
        BGRA(250, 155, 40), BGRA(255, 250, 200)]);
    ppGray: Build([BGRABlack, BGRAWhite]);
    ppBlueRed: Build([BGRA(25, 70, 180), BGRA(245, 245, 245), BGRA(180, 35, 40)]);
    ppCustom: ;
  end;
  FPalette := AValue;
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotColorMap.SetNoData(AValue: TBGRAPixel);
begin
  FNoData := AValue;
  if Assigned(FOnChange) then FOnChange(Self);
end;

function TBGRAPlotColorMap.GetNoDataARGB: longword;
begin
  Result := longword(FNoData.alpha) shl 24 or longword(FNoData.red) shl
    16 or longword(FNoData.green) shl 8 or FNoData.blue;
end;

procedure TBGRAPlotColorMap.SetNoDataARGB(AValue: longword);
begin
  SetNoData(BGRA((AValue shr 16) and 255, (AValue shr 8) and 255,
    AValue and 255, AValue shr 24));
end;

procedure TBGRAPlotColorMap.DefineProperties(Filer: TFiler);
begin
  inherited DefineProperties(Filer);
  Filer.DefineBinaryProperty('Colors', @ReadColors, @WriteColors, FPalette = ppCustom);
end;

procedure TBGRAPlotColorMap.WriteColors(Stream: TStream);
var
  I: integer;
  C: array[0..3] of byte;
begin
  for I := 0 to 255 do
  begin
    C[0] := FColors[I].red;
    C[1] := FColors[I].green;
    C[2] := FColors[I].blue;
    C[3] := FColors[I].alpha;
    Stream.WriteBuffer(C, SizeOf(C));
  end;
end;

procedure TBGRAPlotColorMap.ReadColors(Stream: TStream);
type
  TRGBA = array[0..3] of byte;
var
  I: integer;
  C: TRGBA;
begin
  C := Default(TRGBA);
  for I := 0 to 255 do
  begin
    Stream.ReadBuffer(C, SizeOf(C));
    FColors[I] := BGRA(C[0], C[1], C[2], C[3]);
  end;
  FPalette := ppCustom;
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotColorMap.SetColors(const Stops: array of TBGRAPixel);
begin
  Build(Stops);
  FPalette := ppCustom;
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotColorMap.Assign(Source: TPersistent);
var
  S: TBGRAPlotColorMap;
begin
  if Source is TBGRAPlotColorMap then
  begin
    S := TBGRAPlotColorMap(Source);
    FPalette := S.FPalette;
    FNoData := S.FNoData;
    FColors := S.FColors;
    if Assigned(FOnChange) then FOnChange(Self);
  end
  else
    inherited Assign(Source);
end;

function TBGRAPlotColorMap.Map(Value, RangeMin, RangeMax: double): TBGRAPixel;
var
  T: double;
begin
  if not (PlotFinite(RangeMin) and PlotFinite(RangeMax)) or (RangeMax <= RangeMin) then
    raise EBGRAPlotError.Create('Invalid color range');
  if not PlotFinite(Value) then Exit(FNoData);
  T := (Value - RangeMin) / (RangeMax - RangeMin);
  Result := FColors[Round(EnsureRange(T, 0, 1) * 255)];
end;

end.
