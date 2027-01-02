{ Audio analysis snapshots and rendering for the design-time plotters.
  Distributed under the GNU General Public License, version 3 or later.
  See LICENSE for details. }
unit TrackPlots;

{$mode objfpc}{$H+}

interface

uses AudioTrack, Common, Drawers, BCPlotter, BCPlotCanvas,
  BCPlotTypes, BCPlotColorMap;

const
  { Outer margin of the plotters and radii, in pixels at 96 DPI. }
  PlotBorderSize = 4;
  PlotBorderRadius = 8;
  { Text size of titles, ticks and units, in points. }
  PlotFontSize = 8;

type
  { Independent snapshots: painting never reads a track being analyzed or freed. }
  TTrackPlots = class
  private
    FX, FWaveMin, FWaveMax: TDoubleMatrix;
    FBlockRms, FBlockPeak, FSpectrumRms, FSpectrumPeak: TDoubleVector;
    FMomentary, FShortTerm: TDoubleVector;
    FMatrix: array of single;
    FRows, FColumns, FChannels: Integer;
    FDuration, FNyquist, FFloor: Double;
    FColorMap: TBCPlotColorMap;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Load(Track: TTrack);
    procedure Configure(Plot: TBCPlotter; Mode: TScreenDrawerMode;
      AChannel: Integer = 0);
    procedure Draw(Canvas: TBCPlotCanvas; Mode: TScreenDrawerMode;
      AChannel: Integer = 0);
    property ChannelCount: Integer read FChannels;
  end;

implementation

uses Classes, Graphics, Math, BGRABitmapTypes, BCColors, BCPlotStyles, UITheme;

constructor TTrackPlots.Create;
begin
  inherited Create;
  FColorMap := TBCPlotColorMap.Create;
  FColorMap.SetColors([BGRA(0,0,4), BGRA(44,17,95), BGRA(114,31,129),
    BGRA(183,55,121), BGRA(241,96,93), BGRA(254,175,120), BGRA(252,253,191)]);
  Load(nil);
end;

destructor TTrackPlots.Destroy;
begin
  FColorMap.Free;
  inherited Destroy;
end;

procedure TTrackPlots.Load(Track: TTrack);
const WaveColumns = 2048;
var
  Ch, I, J, X, Y, Row, Bin, R0, R1, B0, B1, Count: Integer;
  Energy, Peak, Amp: Double;
begin
  FX := nil; FWaveMin := nil; FWaveMax := nil;
  FBlockRms := nil; FBlockPeak := nil;
  FSpectrumRms := nil; FSpectrumPeak := nil;
  FMomentary := nil; FShortTerm := nil; FMatrix := nil;
  FChannels := 0; FRows := 0; FColumns := 0;
  FDuration := 1; FNyquist := 22050; FFloor := -96;
  if (Track = nil) or (Track.ChannelCount = 0) or
     (Track.SampleCount = 0) or (Track.SampleRate = 0) then Exit;
  FDuration := Max(0.001, Track.DurationSeconds);
  FNyquist := Track.SampleRate * 0.5;
  FFloor := -Max(1, 6 * Track.BitsPerSample);
  FChannels := Track.ChannelCount;
  Track.PrepareWaveformCache(WaveColumns);
  SetLength(FX, FChannels, WaveColumns);
  SetLength(FWaveMin, FChannels, WaveColumns);
  SetLength(FWaveMax, FChannels, WaveColumns);
  for Ch := 0 to FChannels - 1 do
    for I := 0 to WaveColumns - 1 do
    begin
      FX[Ch][I] := I * FDuration / (WaveColumns - 1);
      FWaveMin[Ch][I] := Track.WaveformMin(Ch, I);
      FWaveMax[Ch][I] := Track.WaveformMax(Ch, I);
    end;
  Count := Track.DRMeter.BlockCount;
  SetLength(FBlockRms, Count); SetLength(FBlockPeak, Count);
  for I := 0 to Count - 1 do
  begin
    Energy := 0; Peak := 0;
    for Ch := 0 to FChannels - 1 do
    begin
      Energy := Energy + Track.DRMeter.Rms2(Ch, I);
      Peak := Peak + Track.DRMeter.Peak(Ch, I);
    end;
    FBlockRms[I] := Max(FFloor, Decibel(Sqrt(Energy / FChannels)));
    FBlockPeak[I] := Max(FFloor, Decibel(Peak / FChannels));
  end;
  Count := Track.Spectrums.OutBins;
  SetLength(FSpectrumRms, Count); SetLength(FSpectrumPeak, Count);
  for I := 0 to Count - 1 do
  begin
    FSpectrumRms[I] := Max(FFloor, Decibel(Track.Spectrums.SpectrumRms(I)));
    FSpectrumPeak[I] := Max(FFloor, Decibel(Track.Spectrums.SpectrumPeak(I)));
  end;
  Count := Min(Int64(Track.SampleCount) * 10 div Track.SampleRate, High(Integer) - 1) + 1;
  SetLength(FMomentary, Count); SetLength(FShortTerm, Count);
  for I := 0 to Count - 1 do
  begin
    FMomentary[I] := Track.Loudness.MomentaryLoudness(I * 100);
    FShortTerm[I] := Track.Loudness.ShortTermLoudness(I * 100);
  end;
  { Maximum pooling in time/frequency preserves narrow peaks. Cache bounded
    data once, not a bitmap containing axes, labels and all five charts. }
  FRows := Min(512, Track.Spectrums.OutBins);
  FColumns := Min(1024, Track.Spectrums.RowCount);
  SetLength(FMatrix, FRows * FColumns);
  for Y := 0 to FRows - 1 do
  begin
    B0 := Int64(Y) * Track.Spectrums.OutBins div FRows;
    B1 := Int64(Y + 1) * Track.Spectrums.OutBins div FRows - 1;
    for X := 0 to FColumns - 1 do
    begin
      R0 := Int64(X) * Track.Spectrums.RowCount div FColumns;
      R1 := Int64(X + 1) * Track.Spectrums.RowCount div FColumns - 1;
      Amp := 0;
      for Ch := 0 to FChannels - 1 do
        for Row := R0 to R1 do
        begin
          J := Row * Track.Spectrums.OutBins;
          for Bin := B0 to B1 do
            Amp := Max(Amp, Track.Spectrums.Channels[Ch, J + Bin]);
        end;
      FMatrix[Y * FColumns + X] := Max(FFloor, Decibel(Amp));
    end;
  end;
end;

procedure TTrackPlots.Configure(Plot: TBCPlotter; Mode: TScreenDrawerMode;
  AChannel: Integer);
var B: TBCPlotBounds;
begin
  Plot.BeginUpdate;
  try
    Plot.Color := Theme.Surface;
    Plot.PlotColor.Value := Theme.Surface;
    Plot.Border.Radius := PlotBorderRadius;
    { Compact frame: the plotter scales these 96-DPI sizes and the point-sized
      font with the screen DPI. }
    Plot.Border.Size := PlotBorderSize;
    Plot.Font.Size := PlotFontSize;
    Plot.PrimaryAxes.X.Title.Text := '';
    Plot.PrimaryAxes.X.Title.Orientation := pcoHorizontal;
    Plot.PrimaryAxes.X.Title.Alignment := taRightJustify;
    { Units on the tick label row: no row of their own below the axis. }
    Plot.PrimaryAxes.Y.Title.Text := '';
    Plot.PrimaryAxes.Y.Title.Orientation := pcoVertical;
    Plot.PrimaryAxes.Y.Title.Alignment := tlTop;
    Plot.Font.Color := Theme.TextSecondary;
    Plot.PrimaryAxes.X.Grid.Color.Value := Theme.Border;
    Plot.PrimaryAxes.Y.Grid.Color.Value := Theme.Border;
    Plot.Legend.Visible := False;
    case Mode of
      smWaveForm:
        begin
          B := PlotBounds(0, -1, FDuration, 1);
          Plot.Title.Text := 'Waveform (' + ChannelName(AChannel, Max(1, FChannels)) + ')';
          Plot.PrimaryAxes.X.Title.Units := 's';
          Plot.PrimaryAxes.Y.Title.Units := 'FS';
        end;
      smDynamicRange:
        begin
          B := PlotBounds(0, FFloor, Max(1, Length(FBlockRms)), 0);
          Plot.PrimaryAxes.X.Title.Units := 'block';
          Plot.PrimaryAxes.Y.Title.Units := 'dBFS';
        end;
      smFreqSpectrum:
        begin
          B := PlotBounds(0, FFloor, FNyquist, 0);
          Plot.PrimaryAxes.X.Title.Units := 'Hz';
          Plot.PrimaryAxes.Y.Title.Units := 'dBFS';
        end;
      smSpectrogram:
        begin
          B := PlotBounds(0, 0, FDuration, FNyquist);
          Plot.PrimaryAxes.X.Title.Units := 's';
          Plot.PrimaryAxes.Y.Title.Units := 'Hz';
        end;
      smLoudness:
        begin
          B := PlotBounds(0, -60, FDuration, 0);
          Plot.PrimaryAxes.X.Title.Units := 's';
          Plot.PrimaryAxes.Y.Title.Units := 'LUFS';
        end;
    end;
    Plot.Viewport.Bounds := B;
    Plot.SetHomeView;
    Plot.InvalidatePlot;
  finally
    Plot.EndUpdate;
  end;
end;

procedure TTrackPlots.Draw(Canvas: TBCPlotCanvas; Mode: TScreenDrawerMode;
  AChannel: Integer);
  procedure Curve(const Values: TDoubleVector; Step, Start: Double;
    Color: TBGRAPixel);
  var I: Integer; HasPoint: Boolean;
  begin
    Canvas.Pen.Color := Color;
    HasPoint := False;
    for I := 0 to High(Values) do
      if IsNan(Values[I]) or IsInfinite(Values[I]) then HasPoint := False
      else
      begin
        if HasPoint then Canvas.LineTo(Start + I * Step, Values[I])
        else Canvas.MoveTo(Start + I * Step, Values[I]);
        HasPoint := True;
      end;
  end;
begin
  if FChannels = 0 then Exit;
  Canvas.SaveState;
  try
    Canvas.Pen.Visible := True;
    Canvas.Pen.Width := Canvas.PixelScale;
    Canvas.Brush.Visible := True;
    case Mode of
      smWaveForm:
        if (AChannel >= 0) and (AChannel < FChannels) then
        begin
          if Odd(AChannel) then Canvas.Brush.Color := Theme.ChannelRight
          else Canvas.Brush.Color := Theme.ChannelLeft;
          Canvas.RangeBars(FX[AChannel], FWaveMin[AChannel], FWaveMax[AChannel], 0);
        end;
      smDynamicRange:
        begin
          Curve(FBlockRms, 1, 0.5, Theme.ChannelLeft);
          Curve(FBlockPeak, 1, 0.5, Theme.ChannelRight);
        end;
      smFreqSpectrum:
        begin
          Curve(FSpectrumRms, FNyquist / Max(1, Length(FSpectrumRms)-1), 0, Theme.ChannelLeft);
          Curve(FSpectrumPeak, FNyquist / Max(1, Length(FSpectrumPeak)-1), 0, Theme.ChannelRight);
        end;
      smLoudness:
        begin
          Curve(FMomentary, 0.1, 0, Theme.ChannelLeft);
          Curve(FShortTerm, 0.1, 0, Theme.ChannelRight);
        end;
      smSpectrogram:
        if (FRows > 0) and (FColumns > 0) then
          Canvas.DrawMatrix(FMatrix, FRows, FColumns, FColumns,
            PlotBounds(0, 0, FDuration, FNyquist), FColorMap, FFloor, 0, msMaximum);
    end;
  finally
    Canvas.RestoreState;
  end;
end;

end.
