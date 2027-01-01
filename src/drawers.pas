{
  Description: Charts drawer routines.

  Copyright (C) 2025-2026 Melchiorre Caruso <melchiorrecaruso@gmail.com>

  This source is free software; you can redistribute it and/or modify it under
  the terms of the GNU General Public License as published by the Free
  Software Foundation; either version 3 of the License, or (at your option)
  any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY
  WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with
  this program. If not, see <https://www.gnu.org/licenses/>.
}

unit Drawers;

{$mode objfpc}
{$modeswitch nestedprocvars}

interface

uses
  BGRABitmap, BaseGraphics, BGRABitmapTypes, Classes, Common, FPImage, Graphics, AudioTrack, Spectrum, SysUtils, Types;

type
  TScreenDrawerMode  = (smDynamicRange, smWaveForm, smFreqSpectrum, smSpectrogram, smLoudness);
  TScreenDrawerModes = set of TScreenDrawerMode;
  TCustomDrawer = class;

  TScreenDrawer = class(TThread)
  private
    FModes: TScreenDrawerModes;
    FOnStart: TThreadMethod;
    FScreen: TBGRABitmap;
    FTrack: TTrack;
    FErrorMessage: string;
    FSuccessful: boolean;
  public
    constructor Create(ATrack: TTrack; AScreen: TBGRABitmap);
    destructor Destroy; override;
    procedure Execute; override;
    property Mode: TScreenDrawerModes read FModes write FModes;
    property OnStart: TThreadMethod read FOnStart write FOnStart;
    property Track: TTrack read FTrack;
    property ErrorMessage: string read FErrorMessage;
    property Successful: boolean read FSuccessful;
  end;

  TCustomDrawer = class(TThread)
  private
    FCompactDisplay: Boolean;
    FTrack: TTrack;
    FScreen: TBGRABitmap;
    function NewDefaultChart: TChart;
    procedure Draw; virtual; abstract;
  public
    constructor Create(ATrack: TTrack; AScreen: TBGRABitmap);
    destructor Destroy; override;
    procedure Execute; override;
    procedure RaiseIfFailed;
    property CompactDisplay: Boolean read FCompactDisplay write FCompactDisplay;
  end;

  TBlockDrawer = class(TCustomDrawer)
  private
    procedure Draw; override;
  end;

  TSpectrumDrawer = class(TCustomDrawer)
  private
    procedure Draw; override;
  end;

  TSpectrogramDrawer = class(TCustomDrawer)
  private
    procedure Draw; override;
  end;

  TWaveDrawer = class(TCustomDrawer)
  private
    procedure DrawCompact;
    procedure Draw; override;
  end;

  TLoudnessDrawer = class(TCustomDrawer)
  private
    procedure Draw; override;
  end;

const
  {$IFDEF LCLgtk}  {$DEFINE RGBAPIXEL} {$ENDIF}
  {$IFDEF LCLgtk2} {$DEFINE RGBAPIXEL} {$ENDIF}
  {$IFDEF LCLgtk3} {$UNDEF  RGBAPIXEL} {$ENDIF}
  {$IFDEF LCLQt}   {$UNDEF  RGBAPIXEL} {$ENDIF}
  {$IFDEF LCLQt5}  {$UNDEF  RGBAPIXEL} {$ENDIF}
  {$IFDEF LCLQt6}  {$UNDEF  RGBAPIXEL} {$ENDIF}

  {$IFDEF RGBAPIXEL}
  {** Channels if ordered RGBA ordered }
  clrBlack  : TBGRAPixel = (red: $00; green: $00; blue: $00; alpha: 255);
  clrBlue   : TBGRAPixel = (red: $20; green: $4A; blue: $87; alpha: 255);
  clrPurple : TBGRAPixel = (red: $75; green: $50; blue: $7B; alpha: 255);
  clrRed    : TBGRAPixel = (red: $EF; green: $29; blue: $29; alpha: 255);
  clrYellow : TBGRAPixel = (red: $FC; green: $E9; blue: $4F; alpha: 255);
  clrWhite  : TBGRAPixel = (red: $FF; green: $FF; blue: $FF; alpha: 255);
  clrGreen  : TBGRAPixel = (red: $8A; green: $E2; blue: $34; alpha: 255);
  clrSkyBlu : TBGRAPixel = (red: $72; green: $9F; blue: $CF; alpha: 255);
  {$ELSE}
  {** Channels if ordered BGRA ordered }
  clrBlack  : TBGRAPixel = (blue: $00; green: $00; red: $00; alpha: 255);
  clrBlue   : TBGRAPixel = (blue: $87; green: $4A; red: $20; alpha: 255);
  clrPurple : TBGRAPixel = (blue: $7B; green: $50; red: $75; alpha: 255);
  clrRed    : TBGRAPixel = (blue: $29; green: $29; red: $EF; alpha: 255);
  clrYellow : TBGRAPixel = (blue: $4F; green: $E9; red: $FC; alpha: 255);
  clrWhite  : TBGRAPixel = (blue: $FF; green: $FF; red: $FF; alpha: 255);
  clrGreen  : TBGRAPixel = (blue: $34; green: $E2; red: $8A; alpha: 255);
  clrSkyBlu : TBGRAPixel = (blue: $CF; green: $9F; red: $72; alpha: 255);
  {$ENDIF}

{ Cell of AMode in the dashboard grid. AGap is in device pixels: the caller
  converts it from its logical (DPI-independent) size. }
function DashboardChartBounds(AModes: TScreenDrawerModes;
  AWidth, AHeight: Integer; AMode: TScreenDrawerMode; AGap: Integer = 12): TRect;

var
  ScreenDrawer: TScreenDrawer = nil;


implementation

uses
  Math, UITheme, BGRAFreeType;

function GetColor(AFactor: double): TBGRAPixel;
const
  // Magma-inspired ramp from the supplied mockup, interpolated in RGB.
  // Named RGB components avoid assumptions about the widgetset's pixel order.
  BaseColors: array[0..6, 0..2] of Byte =
    ((0, 0, 4), (44, 17, 95), (114, 31, 129), (183, 55, 121),
     (241, 96, 93), (254, 175, 120), (252, 253, 191));
var
  Seg: Integer;
  Fraction: Double;
  C1, C2: Integer;
begin
  if AFactor < 0 then AFactor := 0;
  if AFactor > 1 then AFactor := 1;

  Seg := Floor(AFactor * High(BaseColors));
  if Seg > High(BaseColors) - 1 then Seg := High(BaseColors) - 1;

  Fraction := AFactor * High(BaseColors) - Seg;

  C1 := Seg;
  C2 := Seg + 1;
  Result.red := BaseColors[C1, 0] + Round((BaseColors[C2, 0] - BaseColors[C1, 0]) * Fraction);
  Result.green := BaseColors[C1, 1] + Round((BaseColors[C2, 1] - BaseColors[C1, 1]) * Fraction);
  Result.blue := BaseColors[C1, 2] + Round((BaseColors[C2, 2] - BaseColors[C1, 2]) * Fraction);
  Result.alpha := 255;
end;

// Visual interpolation only: the values and axis limits remain unmodified.
procedure PaintCurve(AChart: TChart; ACanvas: TBGRABitmap;
  const Values: TDoubleVector; XStart, XStep, Baseline: Double;
  AColor: TBGRAPixel; AFill: Boolean);
var
  Points, Area: ArrayOfTPointF;
  I: Integer;
  FillColor: TBGRAPixel;
begin
  if Length(Values) = 0 then Exit;
  SetLength(Points, Length(Values));
  for I := 0 to High(Values) do
    Points[I] := PointF(AChart.DataToCanvasX(XStart + I * XStep),
      AChart.DataToCanvasY(Values[I]));
  if AFill and (Length(Points) > 1) then
  begin
    SetLength(Area, Length(Points) + 2);
    Area[0] := PointF(Points[0].x, AChart.DataToCanvasY(Baseline));
    for I := 0 to High(Points) do Area[I + 1] := Points[I];
    Area[High(Area)] := PointF(Points[High(Points)].x, AChart.DataToCanvasY(Baseline));
    FillColor := AColor;
    FillColor.alpha := 30;
    ACanvas.DrawPolygonAntialias(Area, BGRA(0, 0, 0, 0), 0, FillColor);
  end;
  if Length(Points) = 1 then
    ACanvas.SetPixel(Round(Points[0].x), Round(Points[0].y), AColor)
  else
    ACanvas.DrawPolyLineAntialias(Points, AColor, 1.4, BGRA(0, 0, 0, 0));
end;

function NewDefaultChart: TChart;
begin
  result := TChart.Create;
  result.LegendEnabled := False;

  result.TitleFontHeight := 11;
  result.TitleAlignment := taLeftJustify;
  result.TitleFontStyle := [];
  result.XAxisFontHeight := 9;
  result.YAxisFontHeight := 9;
  result.XAxisFontStyle := [];
  result.YAxisFontStyle := [];

  result.XGridLineWidth := 0;
  result.YGridLineWidth := 0;
  result.XAxisLineWidth := 1;
  result.YAxisLineWidth := 1;

  result.Scale := 1.0;

  result.BackgroundColor := Theme.Surface;
  result.TitleFontColor  := Theme.TextPrimary;
  result.XAxisLabelColor := Theme.TextSecondary;
  result.YAxisLabelColor := Theme.TextSecondary;
  result.XAxisFontColor  := Theme.TextSecondary;
  result.YAxisFontColor  := Theme.TextSecondary;
  result.XAxisLineColor  := Theme.Border;
  result.YAxisLineColor  := Theme.Border;
  result.XGridLineColor := Theme.Border;
  result.YGridLineColor := Theme.Border;
  result.XGridLineWidth := 0.5;
  result.YGridLineWidth := 0.5;

  result.TextureHeight := 1;
  result.TextureWidth  := 1;
  result.TextureBackgroundColor := Theme.Surface;

  result.PenColor := Theme.Surface;

  result.XMinF  := 0;
  result.YMinF  := 0;
  result.XCount := 8;
  result.YCount := 5;

  result.YAxisLabelLength := result.GetXAxisLabelSize('Amplitude').Width;
end;

// Draw default chart

procedure DrawDefaultBlockChart(var ABitmap: TBGRABitmap);
var
  Points: array of TPointF = nil;
  Chart: TChart;
begin
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.Title      := 'Dynamic range';
  Chart.XAxisLabel := 'Block';
  Chart.XIntegerTicks := True;
  Chart.YAxisLabel := 'dBFS';

  // Same dBFS scale as TBlockDrawer for 16-bit audio: 0 dBFS at the top.
  Chart.YMinF   := -96;
  Chart.YMaxF   := 0;
  Chart.YCount  := 4;
  Chart.YDeltaF := 24;

  SetLength(Points, 2);
  Points[0].x := 0;
  Points[0].y := -96;
  Points[1].x := 30;
  Points[1].y := 0;
  Chart.AddPixel(Points[0].x, Points[0].y, Theme.Surface);
  Chart.AddPixel(Points[1].x, Points[1].y, Theme.Surface);

  // draw chart on screen
  Chart.Draw(ABitmap, ABitmap.Width, ABitmap.Height, True);
  finally
    Chart.Free;
  end;
end;

procedure DrawDefaultSpectrumChart(var ABitmap: TBGRABitmap);
var
  Points: array of TPointF = nil;
  Chart: TChart;
begin
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.Title      := 'Frequency spectrum';
  Chart.XAxisLabel := 'Hz';
  Chart.YAxisLabel := 'dBFS';

  // Same dBFS scale as TSpectrumDrawer for 16-bit audio: 0 dBFS at the top.
  Chart.YMinF   := -96;
  Chart.YMaxF   := 0;
  Chart.YCount  := 4;
  Chart.YDeltaF := 24;

  SetLength(Points, 2);
  Points[0].x := 0;
  Points[0].y := -96;
  Points[1].x := 44100 div 2;
  Points[1].y := 0;
  Chart.AddPixel(Points[0].x, Points[0].y, Theme.Surface);
  Chart.AddPixel(Points[1].x, Points[1].y, Theme.Surface);
  // draw Chart on screen
  Chart.Draw(ABitmap, ABitmap.Width, ABitmap.Height, True);
  finally
    Chart.Free;
  end;
end;

procedure DrawDefaultSpectrogramChart(var ABitmap: TBGRABitmap);
var
  Points: array of TPointF = nil;
  Chart: TChart;
begin
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.Title := 'Spectrogram';
  Chart.XAxisLabel := 's';
  Chart.YAxisLabel := 'Hz';

  SetLength(Points, 2);
  Points[0].x := 0;
  Points[0].y := 0;
  Points[1].x := 96;
  Points[1].y := 22050;
  Chart.AddPixel(Points[0].x, Points[0].y, Theme.Surface);
  Chart.AddPixel(Points[1].x, Points[1].y, Theme.Surface);
  // draw chart on screen
  Chart.Draw(ABitmap, ABitmap.Width, ABitmap.Height, True);
  finally
    Chart.Free;
  end;
end;

procedure DrawDefaultWaveChart(var ABitmap: TBGRABitmap);
var
  Points: array of TPointF = nil;
  Chart: TChart;
begin
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.LegendEnabled := True;
  Chart.Title := 'Waveform (Mono)';
  Chart.XAxisLabel := 's';
  Chart.YAxisLabel := '';

  Chart.YMaxF   := +1.0;
  Chart.YMinF   := -1.0;
  Chart.XMinF   := 0;
  Chart.XMaxF   := 100;
  Chart.YCount  := 4;
  Chart.YDeltaF := 0.5;

  SetLength(Points, 2);
  Points[0].x := 0;
  Points[0].y := -1;
  Points[1].x := 100;
  Points[1].y := 1;
  Chart.AddPixel(Points[0].x, Points[0].y, Theme.Surface);
  Chart.AddPixel(Points[1].x, Points[1].y, Theme.Surface);
  SetLength(Points, 0);
  // draw Chart on screen
  Chart.Draw(ABitmap, ABitmap.Width, ABitmap.Height, True);
  finally
    Chart.Free;
  end;
end;

procedure DrawDefaultLoudnessChart(var ABitmap: TBGRABitmap);
var
  Points: array of TPointF = nil;
  Chart: TChart;
begin
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.LegendEnabled := True;
  Chart.Title := 'Loudness';
  Chart.XAxisLabel := 's';
  Chart.YAxisLabel := 'LUFS';

  Chart.YMaxF   := 5;
  Chart.YMinF   := -70;
  Chart.XMinF   := 0;
  Chart.XMaxF   := 100;
  Chart.YCount  := 5;
  Chart.YDeltaF := 15;

  SetLength(Points, 2);
  Points[0].x := 0;
  Points[0].y := -70;
  Points[1].x := 100;
  Points[1].y := 5;
  Chart.AddPixel(Points[0].x, Points[0].y, Theme.Surface);
  Chart.AddPixel(Points[1].x, Points[1].y, Theme.Surface);
  SetLength(Points, 0);
  // draw Chart on screen
  Chart.Draw(ABitmap, ABitmap.Width, ABitmap.Height, True);
  finally
    Chart.Free;
  end;
end;

// Layout shared by the real renderers and geometry regression tests.
function DashboardChartBounds(AModes: TScreenDrawerModes;
  AWidth, AHeight: Integer; AMode: TScreenDrawerMode; AGap: Integer): TRect;
const
  Order: array[0..3] of TScreenDrawerMode =
    (smDynamicRange, smLoudness, smFreqSpectrum, smSpectrogram);
var
  Kind: TScreenDrawerMode;
  I, Count, Index, Gap, Top, Columns, Rows, CellWidth, CellHeight, WaveHeight: Integer;
begin
  Result := Rect(0, 0, 0, 0);
  if not (AMode in AModes) or (AWidth <= 0) or (AHeight <= 0) then Exit;
  Count := 0;
  for Kind := Low(TScreenDrawerMode) to High(TScreenDrawerMode) do
    if Kind in AModes then Inc(Count);
  if Count = 1 then Exit(Rect(0, 0, AWidth, AHeight));
  Gap := Max(0, Min(AGap, Min(AWidth div 10, AHeight div 10)));
  Top := 0;
  if smWaveForm in AModes then
  begin
    WaveHeight := AHeight * 38 div 100;
    if AMode = smWaveForm then Exit(Rect(0, 0, AWidth, WaveHeight));
    Top := WaveHeight + Gap;
    Dec(Count);
  end;
  Columns := Min(2, Count);
  Rows := (Count + Columns - 1) div Columns;
  CellWidth := (AWidth - (Columns - 1) * Gap) div Columns;
  CellHeight := (AHeight - Top - (Rows - 1) * Gap) div Rows;
  Index := 0;
  for I := Low(Order) to High(Order) do
  begin
    Kind := Order[I];
    if Kind in AModes then
    begin
      if Kind = AMode then
        Exit(Rect((Index mod Columns) * (CellWidth + Gap),
          Top + (Index div Columns) * (CellHeight + Gap),
          (Index mod Columns) * (CellWidth + Gap) + CellWidth,
          Top + (Index div Columns) * (CellHeight + Gap) + CellHeight));
      Inc(Index);
    end;
  end;
end;

// TScreenDrawer

constructor TScreenDrawer.Create(ATrack: TTrack; AScreen: TBGRABitmap);
begin
  FModes   := [smDynamicRange, smWaveForm, smFreqSpectrum, smSpectrogram];
  FOnStart := nil;
  FScreen  := AScreen;
  FTrack   := ATrack;

  FreeOnTerminate := True;
  inherited Create(True);
end;

destructor TScreenDrawer.Destroy;
begin
  inherited Destroy;
end;

procedure TScreenDrawer.Execute;
var
  Worker: TCustomDrawer;
  Bit: TBGRABitmap;
  Kind: TScreenDrawerMode;
  Area: TRect;
  X, Y, Radius: Integer;
begin
  Worker := nil;
  Bit := nil;
  FSuccessful := False;
  FErrorMessage := '';
  try
    try
      if Assigned(FOnStart) then Synchronize(FOnStart);
      FScreen.Fill(Theme.Background);
      for Kind := Low(TScreenDrawerMode) to High(TScreenDrawerMode) do
      begin
        if Terminated then Exit;
        Area := DashboardChartBounds(FModes, FScreen.Width, FScreen.Height, Kind);
        if (Area.Width <= 0) or (Area.Height <= 0) then Continue;
        Bit := TBGRABitmap.Create(Area.Width, Area.Height, Theme.Surface);
        if Assigned(FTrack) and (FTrack.ChannelCount > 0) then
        begin
          case Kind of
            smDynamicRange: Worker := TBlockDrawer.Create(FTrack, Bit);
            smLoudness: Worker := TLoudnessDrawer.Create(FTrack, Bit);
            smWaveForm: Worker := TWaveDrawer.Create(FTrack, Bit);
            smFreqSpectrum: Worker := TSpectrumDrawer.Create(FTrack, Bit);
            smSpectrogram: Worker := TSpectrogramDrawer.Create(FTrack, Bit);
          end;
          Worker.CompactDisplay := (Kind = smWaveForm) and (FModes <> [smWaveForm]);
          Worker.Start;
          Worker.WaitFor;
          Worker.RaiseIfFailed;
          FreeAndNil(Worker);
        end
        else
          case Kind of
            smDynamicRange: DrawDefaultBlockChart(Bit);
            smLoudness: DrawDefaultLoudnessChart(Bit);
            smWaveForm: DrawDefaultWaveChart(Bit);
            smFreqSpectrum: DrawDefaultSpectrumChart(Bit);
            smSpectrogram: DrawDefaultSpectrogramChart(Bit);
          end;
        // Round the card corners without resampling any chart coordinates.
        Radius := Min(7, Min(Bit.Width div 2, Bit.Height div 2));
        for Y := 0 to Radius - 1 do
          for X := 0 to Radius - 1 do
            if Sqr(X - Radius + 0.5) + Sqr(Y - Radius + 0.5) > Sqr(Radius) then
            begin
              Bit.SetPixel(X, Y, Theme.Background);
              Bit.SetPixel(Bit.Width - 1 - X, Y, Theme.Background);
              Bit.SetPixel(X, Bit.Height - 1 - Y, Theme.Background);
              Bit.SetPixel(Bit.Width - 1 - X, Bit.Height - 1 - Y, Theme.Background);
            end;
        FScreen.PutImage(Area.Left, Area.Top, Bit, dmSet);
        FreeAndNil(Bit);
      end;
      FSuccessful := True;
    except
      on E: Exception do FErrorMessage := Format('%s: %s', [E.ClassName, E.Message]);
    end;
  finally
    FreeAndNil(Worker);
    FreeAndNil(Bit);
  end;
end;

// TDrawer

constructor TCustomDrawer.Create(ATrack: TTrack; AScreen: TBGRABitmap);
begin
  FTrack  := ATrack;
  FScreen := AScreen;
  FreeOnTerminate := False;
  // TScreenDrawer explicitly starts each worker and then waits for it.  Keep
  // the worker suspended here so it is started exactly once.
  inherited Create(True);
end;

destructor TCustomDrawer.Destroy;
begin
  inherited Destroy;
end;

procedure TCustomDrawer.Execute;
begin
  if Assigned(FTrack) then Draw;
end;

procedure TCustomDrawer.RaiseIfFailed;
begin
  if not Assigned(FatalException) then Exit;
  if FatalException is Exception then
    raise Exception.CreateFmt('%s: %s',
      [FatalException.ClassName, Exception(FatalException).Message])
  else
    raise Exception.Create(FatalException.ClassName);
end;

function TCustomDrawer.NewDefaultChart: TChart;
begin
  Result := Drawers.NewDefaultChart;
end;

// TBlockDrawer

procedure TBlockDrawer.Draw;
var
  i, j: longint;
  Rms2, Peak: TDouble;
  RmsValues: TDoubleVector = nil;
  PeakValues: TDoubleVector = nil;
  Chart: TChart;
  MaxDB, MinDB: double;

  procedure PaintBars(AChart: TChart; ACanvas: TBGRABitmap);
  begin
    PaintCurve(AChart, ACanvas, RmsValues, 1, 1, MinDB, Theme.ChannelLeft, True);
    PaintCurve(AChart, ACanvas, PeakValues, 1, 1, MinDB, Theme.ChannelRight, False);
  end;

begin
  if (FTrack.ChannelCount = 0) then Exit;
  if (FTrack.SampleCount  = 0) then Exit;
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.Title      := 'Dynamic range';
  Chart.XAxisLabel := 'Block';
  Chart.XIntegerTicks := True;
  Chart.YAxisLabel := 'dBFS';

  MinDB := -6 * FTrack.BitsPerSample;
  MaxDB :=  0;

  Chart.YMinF   := MinDB;
  Chart.YMaxF   := MaxDB;
  Chart.YCount  := 4;
  Chart.YDeltaF := (6 * FTrack.BitsPerSample) div Chart.YCount;

  // loop through each block
  SetLength(RmsValues, FTrack.DRMeter.BlockCount);
  SetLength(PeakValues, FTrack.DRMeter.BlockCount);
  for i := 0 to FTrack.DRMeter.BlockCount -1 do
  begin
    Rms2 := 0;
    // calculate average rms across channels
    for j := 0 to FTrack.ChannelCount -1 do
    begin
      Rms2 := Rms2 + FTrack.DRMeter.Rms2(j, i);
    end;
    Rms2 := Rms2 / FTrack.ChannelCount;

    RmsValues[i] := Max(Decibel(Sqrt(Rms2)), MinDB);

    Peak := 0;
    // calculate average Peak across channels
    for j := 0 to FTrack.ChannelCount - 1 do
    begin
      Peak := Peak + FTrack.DRMeter.Peak(j, i);
    end;
    Peak := Peak / FTrack.ChannelCount;

    PeakValues[i] := Max(Decibel(Peak), MinDB);
  end;
  if Length(RmsValues) > 0 then
  begin
    // NewDefaultChart already fixes XMinF at zero. The original polygons
    // determined only the upper horizontal bound.
    Chart.XMaxF := Length(RmsValues) + 0.35;
    Chart.AddPixel(0, MinDB, Theme.Background);
  end;
  // draw Chart on screen, with the bars below the axes
  Chart.Draw(FScreen, FScreen.Width, FScreen.Height, True, @PaintBars);
  finally
    Chart.Free;
  end;
end;

// TSpectrumDrawer

procedure TSpectrumDrawer.Draw;
var
  Chart: TChart;
  i: longint;
  OutBins: longint;
  Amplitudes: TDoubleVector = nil;
  Peaks: TDoubleVector = nil;
  Amp, Peak, FreqIndex: TDouble;
  Factor: single;
  MaxDB, MinDB: TDouble;

  procedure PaintBars(AChart: TChart; ACanvas: TBGRABitmap);
  begin
    PaintCurve(AChart, ACanvas, Amplitudes, Factor, Factor, MinDB,
      Theme.ChannelLeft, True);
    PaintCurve(AChart, ACanvas, Peaks, Factor, Factor, MinDB,
      Theme.ChannelRight, False);
  end;

begin
  if (FTrack.ChannelCount = 0) then Exit;
  if (FTrack.Samplecount  = 0) then Exit;
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.Title      := 'Frequency spectrum';
  Chart.XAxisLabel := 'Hz';
  Chart.YAxisLabel := 'dBFS';

  MinDB := -6 * FTrack.BitsPerSample;
  MaxDB :=  0;

  Chart.YMinF   := MinDB;
  Chart.YMaxF   := MaxDB;
  Chart.YCount  := 4;
  Chart.YDeltaF := (6 * FTrack.BitsPerSample) div Chart.YCount;

  OutBins     := FTrack.Spectrums.OutBins;
  if OutBins > 1 then
    Factor := (0.5 * FTrack.Samplerate) / (OutBins - 1)
  else
    Factor := 1;

  SetLength(Amplitudes, Max(0, OutBins - 1));
  SetLength(Peaks, Max(0, OutBins - 1));
  for i := 1 to OutBins - 1 do
  begin
    Amp  := FTrack.Spectrums.SpectrumRms(i);
    Peak := FTrack.Spectrums.SpectrumPeak(i);

    Amplitudes[i - 1] := Max(Decibel(Amp), MinDB);
    Peaks[i - 1] := Max(Decibel(Peak), MinDB);
  end;
  if Length(Amplitudes) > 0 then
  begin
    // XMinF remains the zero fixed by NewDefaultChart, as in the polygon
    // implementation. Only the last bar supplied the automatic upper bound.
    FreqIndex := Length(Amplitudes) * Factor;
    Chart.XMaxF := FreqIndex + 0.25 * Factor;
    Chart.AddPixel(0, MinDB, Theme.Background);
  end;
  // draw chart on screen, with the bars below the axes
  Chart.Draw(FScreen, FScreen.Width, FScreen.Height, True, @PaintBars);
  finally
    Chart.Free;
  end;
end;

// TSpectrogramDrawer

procedure TSpectrogramDrawer.Draw;
var
  Chart: TChart;

  // Paints the spectrogram picture inside the drawing area, below the axes.
  procedure PaintImage(AChart: TChart; ACanvas: TBGRABitmap);
  var
    Row, Bin, Bin0, Bin1, Base: longint;
    X, Y, ch: longint;
    Amp: double;
    RowCount: longint;
    OutBins: LongInt;
    Row0: array of longint = nil;
    Row1: array of longint = nil;
    Bit: TBGRABitmap;
    MaxDB: TDouble;
    Area: TRect;
  begin
    Area := AChart.GetDrawingRect;
    if (Area.Width <= 0) or (Area.Height <= 0) or
       (AChart.XMaxF <= AChart.XMinF) or (AChart.YMaxF <= AChart.YMinF) then Exit;
    Bit := TBGRABitmap.create;
    try
    Bit.SetSize(
      Trunc(Area.Width * (FTrack.DurationSeconds / (AChart.XMaxF - AChart.XMinF))),
      Trunc(Area.Height * (FTrack.Samplerate * 0.5 / (AChart.YMaxF - AChart.YMinF))));

    RowCount := FTrack.Spectrums.RowCount;
    OutBins  := FTrack.Spectrums.OutBins;

    if (Bit.Width  > 2) and
       (Bit.Height > 2) and
       (RowCount   > 0) and
       (OutBins    > 0) then
    begin
      // Every pixel shows the maximum of the rows (time) and bins (frequency)
      // it covers, so nothing is skipped when the picture is smaller than the
      // data; when it is larger, neighbouring pixels share the same cell.
      SetLength(Row0, Bit.Width);
      SetLength(Row1, Bit.Width);
      for X := 0 to Bit.Width -1 do
      begin
        Row0[X] := int64(X) * RowCount div Bit.Width;
        Row1[X] := Max(Row0[X], int64(X + 1) * RowCount div Bit.Width - 1);
      end;

      MaxDB := Max(1, 6 * FTrack.BitsPerSample);
      // loop over output bitmap pixels, low frequencies at the bottom
      for Y := 0 to Bit.Height -1 do
      begin
        Bin0 := int64(Y) * OutBins div Bit.Height;
        Bin1 := Max(Bin0, int64(Y + 1) * OutBins div Bit.Height - 1);
        for X := 0 to Bit.Width -1 do
        begin
          Amp := 0;
          for ch := 0 to FTrack.ChannelCount -1 do
            for Row := Row0[X] to Row1[X] do
            begin
              Base := Row * OutBins;
              for Bin := Bin0 to Bin1 do
                Amp := Max(Amp, FTrack.Spectrums.Channels[ch, Base + Bin]);
            end;
          // map amplitude to color and set pixel
          Bit.SetPixel(X, Bit.Height - 1 - Y, GetColor((Decibel(Amp) + MaxDB) / MaxDB));
        end;
      end;
    end;
    ACanvas.PutImage(Area.Left, Area.Top + (Area.Height - Bit.Height), Bit, dmSet);
    finally
      Bit.Free;
    end;
  end;

begin
  if (FTrack.ChannelCount = 0) then Exit;
  if (FTrack.Samplecount  = 0) then Exit;
  // create and configure the chart
  Chart := NewDefaultChart;
  try
  Chart.Title := 'Spectrogram';
  Chart.XAxisLabel := 's';
  Chart.YAxisLabel := 'Hz';

  Chart.AddPixel(FTrack.DurationSeconds, FTrack.Samplerate * 0.5, Theme.Background);
  // draw chart on screen, with the spectrogram below the axes
  Chart.Draw(FScreen, FScreen.Width, FScreen.Height, True, @PaintImage);
  finally
    Chart.Free;
  end;
end;

// TWaveDrawer

procedure TWaveDrawer.DrawCompact;
var
  Chart: TChart;
  Channel, Y: Integer;
  Center: Double;
  Name: string;

  procedure PaintEnvelope(AChart: TChart; ACanvas: TBGRABitmap);
  var
    Ch, X, PX, Y0, Y1: Integer;
    Mid: Double;
    Pixel: TBGRAPixel;
    OldClip, Lane: TRect;
  begin
    OldClip := ACanvas.ClipRect;
    try
      for Ch := 0 to FTrack.ChannelCount - 1 do
      begin
        Mid := 2 * (FTrack.ChannelCount - Ch) - 1;
        Lane := OldClip;
        Lane.Top := Max(Lane.Top, Round(AChart.DataToCanvasY(Mid + 1)));
        Lane.Bottom := Min(Lane.Bottom, Round(AChart.DataToCanvasY(Mid - 1)));
        ACanvas.ClipRect := Lane;
        Y0 := Round(AChart.DataToCanvasY(Mid));
        ACanvas.DrawLineAntialias(Lane.Left, Y0, Lane.Right, Y0, Theme.Border, 0.6);
        if Odd(Ch) then Pixel := Theme.ChannelRight else Pixel := Theme.ChannelLeft;
        for X := 0 to FScreen.Width - 1 do
        begin
          PX := Round(AChart.DataToCanvasX(X / Max(1, FScreen.Width - 1) * FTrack.DurationSeconds));
          Y0 := Round(AChart.DataToCanvasY(Mid + FTrack.WaveformMin(Ch, X)));
          Y1 := Round(AChart.DataToCanvasY(Mid + FTrack.WaveformMax(Ch, X)));
          ACanvas.FillRect(PX, Min(Y0, Y1), PX + 1, Max(Y0, Y1) + 1, Pixel);
        end;
      end;
    finally
      ACanvas.ClipRect := OldClip;
    end;
  end;

begin
  if (FTrack.ChannelCount = 0) or (FTrack.SampleCount = 0) then Exit;
  FTrack.PrepareWaveformCache(FScreen.Width);
  Chart := NewDefaultChart;
  try
    Chart.Title := 'Waveform';
    Chart.YAxisLabel := '';
    Chart.XAxisTimeFormat := FTrack.DurationSeconds >= 1;
    if Chart.XAxisTimeFormat then Chart.XAxisLabel := ''
    else Chart.XAxisLabel := 's';
    Chart.XMinF := 0;
    Chart.XMaxF := Max(1.0, FTrack.DurationSeconds);
    Chart.YMinF := 0;
    Chart.YMaxF := 2 * FTrack.ChannelCount;
    Chart.XGridLineWidth := 0;
    Chart.YGridLineWidth := 0;
    Chart.XAxisLineWidth := 0;
    Chart.YAxisLineWidth := 0;
    Chart.YAxisFontColor := Theme.Surface;
    Chart.YAxisLabelLength := 16;
    Chart.AddPixel(0, 0, Theme.Surface);
    Chart.Draw(FScreen, FScreen.Width, FScreen.Height, True, @PaintEnvelope);
    if FileExists(DefaultFontFileName) then
      FScreen.FontRenderer := TBGRAFreeTypeFontRenderer.Create;
    FScreen.FontName := DefaultFontName;
    FScreen.FontHeight := 11;
    for Channel := 0 to FTrack.ChannelCount - 1 do
    begin
      Center := 2 * (FTrack.ChannelCount - Channel) - 1;
      Y := Round(Chart.DataToCanvasY(Center)) - 6;
      if FTrack.ChannelCount = 2 then
      begin
        if Channel = 0 then Name := 'L' else Name := 'R';
      end else Name := IntToStr(Channel + 1);
      FScreen.TextOut(10, Y, Name, Theme.TextSecondary);
    end;
  finally
    Chart.Free;
  end;
end;

procedure TWaveDrawer.Draw;
var
  ch, Channel: longint;
  WindowySize: longint;
  WindowxCount, WindowyCount: longint;
  Bit: array of TBGRABitmap = nil;
  Chart: TChart;
  OffSet: longint;
  ChannelColor: TBGRAPixel;

  // Draws the cached envelope of Channel below the axes.  The chart is used
  // only for axes and labels; no per-column chart items are allocated or
  // traversed by TChart.DrawItems.
  procedure PaintEnvelope(AChart: TChart; ACanvas: TBGRABitmap);
  var
    x: longint;
    zMax, zMin: double;
    DataX, PixelX, PixelYMin, PixelYMax: double;
  begin
    for x := 0 to WindowxCount - 1 do
    begin
      // Samples beyond full scale (float or lossy sources) fall outside the
      // plot area, where TChart.Draw cuts them.
      zMin := FTrack.WaveformMin(Channel, x);
      zMax := FTrack.WaveformMax(Channel, x);
      DataX := x / Max(1, WindowxCount - 1) * FTrack.DurationSeconds;

      PixelX := AChart.DataToCanvasX(DataX);
      PixelYMin := AChart.DataToCanvasY(zMin);
      PixelYMax := AChart.DataToCanvasY(zMax);

      // The envelope is one vertical segment per output column.  Integer,
      // pixel-aligned fills avoid the much more expensive antialias pipeline
      // without changing the effective one-pixel geometry.
      ACanvas.FillRect(
        Round(PixelX),
        Round(Min(PixelYMin, PixelYMax)),
        Round(PixelX) + 1,
        Round(Max(PixelYMin, PixelYMax)) + 1,
        ChannelColor);
    end;
  end;

begin
  if FCompactDisplay then
  begin
    DrawCompact;
    Exit;
  end;
  if (FTrack.ChannelCount = 0) then Exit;
  if (FTrack.Samplecount  = 0) then Exit;
  // create a bitmap for each audio channel
  SetLength(Bit, FTrack.ChannelCount);
  try
  for ch := Low(Bit) to High(Bit) do
    Bit[ch] := TBGRABitmap.create;

  WindowxCount := FScreen.Width;       // horizontal resolution (pixels)
  WindowyCount := FTrack.ChannelCount; // one row per channel
  FTrack.PrepareWaveformCache(WindowxCount);

  // loop through each channel
  for ch := Low(Bit) to High(Bit) do
  begin
    Chart := NewDefaultChart;
    try
    Chart.LegendEnabled := False;
    Chart.Title := Format('Waveform (%s)', [ChannelName(ch, FTrack.ChannelCount)]);
    Chart.XAxisTimeFormat := FTrack.DurationSeconds >= 1;
    if Chart.XAxisTimeFormat then Chart.XAxisLabel := ''
    else Chart.XAxisLabel := 's';
    Chart.YAxisLabel := '';
    if Odd(ch) then ChannelColor := Theme.ChannelRight
    else ChannelColor := Theme.ChannelLeft;

    Chart.YCount  := 4;
    Chart.YDeltaF := 0.5;

    Chart.PenWidth     := 1;
    Chart.PenColor     := ChannelColor;
    Chart.TextureColor := Theme.Background;

    // calculate vertical size per channel section
    WindowySize := FScreen.Height div WindowyCount;

    // prepare per-channel bitmap
    Bit[ch].SetSize(FScreen.width, WindowySize);
    // set visible bounds for Chart
    Chart.YMaxF := +1.0;
    Chart.YMinF := -1.0;
    Chart.XMinF := 0;
    Chart.XMaxF := Max(1.0, FTrack.DurationSeconds);
    // Keep CalculateDataArea active while the actual waveform is rendered
    // by PaintEnvelope.
    Chart.AddPixel(0, -1, Theme.Background);
    Chart.AddPixel(Max(1.0, FTrack.DurationSeconds), 1, Theme.Background);
    // draw Chart on bitmap, with the envelope below the axes
    Channel := ch;
    Chart.Draw(Bit[ch], Bit[ch].Width, Bit[ch].Height, True, @PaintEnvelope);
    finally
      Chart.Free;
    end;
  end;

  // composite each channel's bitmap into the final output
  OffSet := 0;
  for ch := Low(Bit) to High(Bit) do
  begin
    FScreen.PutImage(0, OffSet, Bit[ch], dmSet);
    Inc(OffSet, FScreen.Height div FTrack.ChannelCount);
  end;
  finally
    for ch := Low(Bit) to High(Bit) do Bit[ch].Free;
  end;
end;

// TLoudnessDrawer

procedure TLoudnessDrawer.Draw;
const
  MinLUFS = -70;
  MaxLUFS = 5;
var
  Chart: TChart;
  TickCount: longint;

  procedure AddCurve(AShortTerm: boolean; AColor: TBGRAPixel);
  var
    Points: ArrayOfTPointF;
    i, Used: longint;
    Level: double;

    procedure Flush;
    begin
      if Used > 0 then
      begin
        SetLength(Points, Used);
        if Used = 1 then Chart.AddPixel(Points[0].x, Points[0].y, AColor)
        else Chart.AddPolyline(Points, False, '');
        SetLength(Points, TickCount);
        Used := 0;
      end;
    end;

  begin
    Chart.PenColor := AColor;
    Chart.TextureColor := AColor;
    SetLength(Points, TickCount);
    Used := 0;
    // Meter entry zero ends at 100 ms. Include the last complete interval.
    for i := 1 to TickCount do
    begin
      if AShortTerm then Level := FTrack.Loudness.ShortTermLoudness(i * 100)
      else Level := FTrack.Loudness.MomentaryLoudness(i * 100);
      // Do not pass infinities to chart geometry, or connect across gaps.
      if IsNan(Level) or IsInfinite(Level) then Flush
      else
      begin
        Points[Used].x := i * 0.1;
        // Levels outside [MinLUFS, MaxLUFS] keep their true slope and are cut
        // at the plot border by TChart.Draw.
        Points[Used].y := Level;
        Inc(Used);
      end;
    end;
    Flush;
  end;

begin
  if (FTrack.ChannelCount = 0) or (FTrack.SampleCount = 0) or
     (FTrack.SampleRate = 0) then Exit;
  Chart := NewDefaultChart;
  try
    Chart.LegendEnabled := False;
    Chart.Title := 'Loudness';
    Chart.XAxisLabel := 's';
    Chart.YAxisLabel := 'LUFS';
    Chart.XMinF := 0;
    Chart.XMaxF := Max(1.0, FTrack.DurationSeconds);
    Chart.YMinF := MinLUFS;
    Chart.YMaxF := MaxLUFS;
    Chart.PenWidth := 1.5;
    // Keep valid bounds even for silence and tracks shorter than 100 ms.
    Chart.AddPixel(0, MinLUFS, Theme.Background);
    // Meter time arguments are signed millisecond counts. Clamp before
    // narrowing the sample-based calculation to LongInt.
    TickCount := Min(int64(FTrack.SampleCount) * 10 div FTrack.SampleRate,
      int64(High(longint) div 100));
    AddCurve(True, Theme.ChannelRight);
    AddCurve(False, Theme.ChannelLeft);
    Chart.Draw(FScreen, FScreen.Width, FScreen.Height);
  finally
    Chart.Free;
  end;
end;

end.

