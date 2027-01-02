program Test_application;
{$mode objfpc}{$H+}
// Creates the application's forms as audiometer.lpr does, shows them on the
// widgetset the program was built for, analyzes two synthetic WAVs through
// the main form's batch, resizes and closes the main form.
// Argument: results folder, where the WAVs are written.
uses
  CMem, {$ifdef unix}cthreads,{$endif}
  Interfaces, InterfaceBase, Forms, Controls, Classes, SysUtils, Math, IniFiles,
  Graphics, BGRABitmap, BCPlotter, BCPlotStyles, BCPlotTypes,
  Common, AudioTrack, Decoder, MainFrm, ReportFrm, TrackPlots, UITheme;

procedure Require(B: Boolean; const Msg: string);
begin
  if not B then raise Exception.Create(Msg);
end;

procedure Pump(AMilliseconds: QWord);
var
  Deadline: QWord;
begin
  Deadline := GetTickCount64 + AMilliseconds;
  while not Application.Terminated and (GetTickCount64 < Deadline) do
  begin
    Application.ProcessMessages;
    Sleep(10);
  end;
end;

// 5 s stereo 1 kHz sine, 48 kHz 16 bit, with the given peak. EBU Tech 3341
// cases 1 and 2: a -23 (-33) dBFS stereo sine measures -23 (-33) LUFS.
procedure WriteSine(const AFileName: string; APeakDB: double;
  APreview: Boolean = False; AChannels: Integer = 2);
const
  Rate = 48000;
  Count = 5 * Rate;
var
  F: TFileStream;
  Samples: array of SmallInt;
  i, Ch: longint;
  A, Time, Envelope: double;

  procedure Put32(V: longword); begin F.WriteBuffer(V, 4); end;
  procedure Put16(V: word); begin F.WriteBuffer(V, 2); end;

begin
  A := Power(10, APeakDB / 20) * 32767;
  SetLength(Samples, AChannels * Count);
  for i := 0 to Count - 1 do
  begin
    if APreview then
    begin
      // A clearly labelled synthetic UI fixture, not mock measurement values.
      Time := i / Rate;
      Envelope := 0.12 + 0.88 * Sqr(Sin(2 * Pi * 0.7 * Time));
      Samples[AChannels * i] := Round(A * Envelope * Sin(2 * Pi * (110 * Time + 180 * Time * Time)));
      Envelope := 0.12 + 0.7 * Sqr(Sin(2 * Pi * 0.9 * Time + 0.3));
      for Ch := 1 to AChannels - 1 do
        Samples[AChannels * i + Ch] := Round(A * Envelope *
          Sin(2 * Pi * (220 * Time + 90 * Time * Time)) / Ch);
    end else
    begin
      for Ch := 0 to AChannels - 1 do
        Samples[AChannels * i + Ch] := Round(A * Sin(2 * Pi * 1000 * i / Rate));
    end;
  end;
  F := TFileStream.Create(AFileName, fmCreate);
  try
    F.WriteBuffer('RIFF', 4); Put32(36 + 2 * AChannels * Count); F.WriteBuffer('WAVE', 4);
    F.WriteBuffer('fmt ', 4); Put32(16); Put16(1); Put16(AChannels);
    Put32(Rate); Put32(2 * AChannels * Rate); Put16(2 * AChannels); Put16(16);
    F.WriteBuffer('data', 4); Put32(2 * AChannels * Count);
    F.WriteBuffer(Samples[0], 2 * AChannels * Count);
  finally
    F.Free;
  end;
end;

// Opens AFiles in the form as the folder button does and waits for the
// analysis and for the charts of the shown track.
procedure Analyze(const AFiles: array of string; const AReportFile: string);
var
  Deadline: QWord;
begin
  AudioFrm.AnalyzeFiles(AFiles, AReportFile);
  Deadline := GetTickCount64 + 60000;
  repeat
    Pump(20);
    Require(GetTickCount64 < Deadline, 'analysis timed out');
  until not AudioFrm.WorkersActive;
  Require(AudioFrm.LastBatchError = '', 'batch error: ' + AudioFrm.LastBatchError);
end;

procedure CheckTrack(ATrack: TTrack; const AFileName: string; ALoudness: double);
begin
  Require(ATrack.Filename = AFileName, 'track order: ' + ATrack.Filename);
  Require((ATrack.SampleRate = 48000) and (ATrack.ChannelCount = 2), 'format');
  Require(Abs(ATrack.Loudness.IntegratedLoudness - ALoudness) <= 0.1,
    Format('%s: integrated loudness %.2f LUFS, expected %.1f',
      [ExtractFileName(AFileName), ATrack.Loudness.IntegratedLoudness, ALoudness]));
  Require(Abs(Decibel(ATrack.DRMeter.Peak) - ALoudness) <= 0.05,
    Format('%s: peak %.2f dBFS, expected %.1f',
      [ExtractFileName(AFileName), Decibel(ATrack.DRMeter.Peak), ALoudness]));
end;

procedure CheckNavigation;
var
  View, Count: Integer;
begin
  for View := 1 to 5 do
  begin
    case View of
      1: AudioFrm.WaveTab.Click;
      2: AudioFrm.RangeTab.Click;
      3: AudioFrm.LoudnessTab.Click;
      4: AudioFrm.SpectrumTab.Click;
      5: AudioFrm.SpectrogramTab.Click;
    end;
    Count := Ord(AudioFrm.WaveFormItem.Checked) +
      Ord(AudioFrm.DynamicRangeItem.Checked) + Ord(AudioFrm.LoudnessItem.Checked) +
      Ord(AudioFrm.FreqSpectrumItem.Checked) + Ord(AudioFrm.SpectrogramItem.Checked);
    Require(Count = 1, 'individual chart navigation selects one renderer');
    Pump(250);
    Require(AudioFrm.WavePlot.Visible = (View = 1), 'left wave plot visibility');
    Require(AudioFrm.WaveRightPlot.Visible = (View = 1), 'right wave plot visibility');
    Require(AudioFrm.RangePlot.Visible = (View = 2), 'range plot visibility');
    Require(AudioFrm.LoudnessPlot.Visible = (View = 3), 'loudness plot visibility');
    Require(AudioFrm.SpectrumPlot.Visible = (View = 4), 'spectrum plot visibility');
    Require(AudioFrm.SpectrogramPlot.Visible = (View = 5), 'spectrogram plot visibility');
  end;
  AudioFrm.AllTab.Click;
  Require(AudioFrm.WaveFormItem.Checked and AudioFrm.DynamicRangeItem.Checked and
    AudioFrm.LoudnessItem.Checked and AudioFrm.FreqSpectrumItem.Checked and
    AudioFrm.SpectrogramItem.Checked, 'All restores the five-chart dashboard');
end;

procedure CheckPlotStyle(Plot: TBCPlotter);
begin
  Require(Plot.Border.Radius = PlotBorderRadius, 'rounded plot corners: ' + Plot.Name);
  Require((Plot.PrimaryAxes.X.Title.Orientation = pcoHorizontal) and
    (Plot.PrimaryAxes.X.Title.Alignment = taRightJustify),
    'X units at bottom right: ' + Plot.Name);
  Require((Plot.PrimaryAxes.Y.Title.Orientation = pcoVertical) and
    (Plot.PrimaryAxes.Y.Title.Alignment = tlTop),
    'vertical Y units at top left: ' + Plot.Name);
  Require((Plot.PrimaryAxes.X.Title.Text = '') and
    (Plot.PrimaryAxes.Y.Title.Text = '') and
    (Plot.PrimaryAxes.X.Title.Units <> '') and
    (Plot.PrimaryAxes.Y.Title.Units <> ''), 'unit-only axis captions: ' + Plot.Name);
end;

procedure CheckWaveChannels(Expected: Integer);
var
  I, Count, PreviousBottom: Integer;
  Plot: TBCPlotter;
  Name: string;
  Image: TBGRABitmap;
begin
  AudioFrm.WaveTab.Click;
  Pump(500);
  Count := 0;
  for I := 0 to AudioFrm.WavePanel.ControlCount - 1 do
    if (AudioFrm.WavePanel.Controls[I] is TBCPlotter) and
      AudioFrm.WavePanel.Controls[I].Visible then Inc(Count);
  Require(Count = Expected, 'one visible waveform plotter per channel');
  PreviousBottom := 0;
  for I := 0 to Expected - 1 do
  begin
    case I of
      0: Name := 'WavePlot';
      1: Name := 'WaveRightPlot';
      else Name := 'WaveChannelPlot' + IntToStr(I + 1);
    end;
    Plot := TBCPlotter(AudioFrm.FindComponent(Name));
    Require(Assigned(Plot), 'channel plot exists: ' + Name);
    CheckPlotStyle(Plot);
    Require((Plot.Viewport.YMin = -1) and (Plot.Viewport.YMax = 1),
      'each channel has a normalized amplitude axis');
    if I > 0 then
      Require(Plot.Top - PreviousBottom = AudioFrm.DashboardGap,
        'DPI-scaled dashboard gap between channel plotters');
    PreviousBottom := Plot.Top + Plot.Height;
    Require(Pos(ChannelName(I, Expected), Plot.Title.Text) > 0, 'channel title');
    Image := Plot.RenderToBitmap(640, 200);
    try
      Image.SaveToFile(IncludeTrailingPathDelimiter(ParamStr(1)) +
        Format('wave-%d-channels-%d.png', [Expected, I + 1]));
    finally
      Image.Free;
    end;
  end;
  AudioFrm.AllTab.Click;
  Pump(250);
end;

procedure CheckPlotters;
var
  Plot: TBCPlotter;
  Plots: array[0..5] of TBCPlotter;
  I: Integer;
  XMax: Double;
  Image: TBGRABitmap;
begin
  Pump(500);
  Require(AudioFrm.FindComponent('VirtualScreen') = nil, 'no legacy virtual screen');
  Plots[0] := AudioFrm.WavePlot;
  Plots[1] := AudioFrm.RangePlot;
  Plots[2] := AudioFrm.LoudnessPlot;
  Plots[3] := AudioFrm.SpectrumPlot;
  Plots[4] := AudioFrm.SpectrogramPlot;
  Plots[5] := AudioFrm.WaveRightPlot;
  for I := 0 to High(Plots) do
  begin
    Plot := Plots[I];
    Require((Plot.Owner = AudioFrm) and
      ((Plot.Parent = AudioFrm.ScreenPanel) or (Plot.Parent = AudioFrm.WavePanel)),
      'plotter loaded from the form resource: ' + Plot.Name);
    Require(Assigned(Plot.OnDrawPlot), 'plot data event: ' + Plot.Name);
    CheckPlotStyle(Plot);
    Image := Plot.RenderToBitmap(640, 320);
    try
      Require((Image.Width = 640) and (Image.Height = 320), 'plot export dimensions');
      Require(Image.GetPixel(0, 0).alpha = 0, 'transparent rounded corner: ' + Plot.Name);
      Image.SaveToFile(IncludeTrailingPathDelimiter(ParamStr(1)) + Plot.Name + '.png');
    finally
      Image.Free;
    end;
    XMax := Plot.Viewport.XMax;
    // Zoom in: zooming out stops at the home view.
    Plot.ZoomAt(PlotPoint((Plot.Viewport.XMin + XMax) / 2,
      (Plot.Viewport.YMin + Plot.Viewport.YMax) / 2), 2);
    Require(Plot.Viewport.XMax <> XMax, 'native zoom: ' + Plot.Name);
    Plot.ResetView;
    Require(Abs(Plot.Viewport.XMax - XMax) < 1E-8, 'reset home: ' + Plot.Name);
  end;
end;

procedure CheckThemes;
var
  Kind: TThemeKind;
  ReportText, LoudnessText: string;
  Limit: QWord;
  Snapshot: TBitmap;
  Image: TBGRABitmap;
begin
  // Analysis completion precedes the idle timer that displays its result.
  ReportForm.Hide;
  AudioFrm.BringToFront;
  AudioFrm.AllTab.Click;
  Pump(500);
  while AudioFrm.WorkersActive do Pump(50);
  ReportText := ReportForm.Memo.Text;
  LoudnessText := AudioFrm.IntegratedLoudnessValue.Caption;
  Require(ParseTheme('unknown') = tkStudioDark, 'unknown theme uses default');
  for Kind := Low(TThemeKind) to High(TThemeKind) do
  begin
    Require(ParseTheme(ThemeIDs[Kind]) = Kind, 'stable theme ID');
    AudioFrm.Menu.Items[0].Items[Ord(Kind)].Click;
    // Switch through the actual UI while a chart redraw may be active.
    AudioFrm.SetBounds(AudioFrm.Left, AudioFrm.Top, 1100, 780);
    Limit := GetTickCount64 + 15000;
    repeat
      Pump(50);
      Require(GetTickCount64 < Limit, 'theme switch timed out');
    until (ThemeKind = Kind) and not AudioFrm.WorkersActive;
    Require(AudioFrm.Color = GetTheme(Kind).Background, 'main form palette');
    Require(ReportForm.Memo.Color = GetTheme(Kind).Surface, 'report palette');
    Require(ReportForm.Memo.Text = ReportText, 'theme preserves report text');
    Require(AudioFrm.IntegratedLoudnessValue.Caption = LoudnessText,
      'theme preserves measured values');
    Require(AudioFrm.Menu.Items[0].Items[Ord(Kind)].Checked, 'theme menu state');
    Require((AudioFrm.DRPanel.Width = AudioFrm.LUFSPanel.Width) and
      (AudioFrm.RangeCard.Width = AudioFrm.PLRCard.Width),
      'four KPI cards share the available width');
    Require(AudioFrm.DRPanel.Left < AudioFrm.LUFSPanel.Left, 'DR is the first KPI');
    Require(AudioFrm.OpenFileBtn.Left < AudioFrm.PlayBtn.Left, 'toolbar starts with file actions');
    Require(AudioFrm.TPMPanel.Top > AudioFrm.DRPanel.Top, 'channel table below KPIs');
    AudioFrm.Repaint;
    Pump(100);
    Snapshot := AudioFrm.GetFormImage;
    try
      Image := TBGRABitmap.Create(Snapshot);
      try
        Image.SaveToFile(IncludeTrailingPathDelimiter(ParamStr(1)) +
          'dashboard-' + ThemeIDs[Kind] + '.png');
      finally Image.Free; end;
    finally Snapshot.Free; end;
    ReportForm.Show;
    ReportForm.BringToFront;
    Pump(100);
    Snapshot := ReportForm.GetFormImage;
    try
      Image := TBGRABitmap.Create(Snapshot);
      try
        Image.SaveToFile(IncludeTrailingPathDelimiter(ParamStr(1)) +
          'report-' + ThemeIDs[Kind] + '.png');
      finally Image.Free; end;
    finally Snapshot.Free; end;
    ReportForm.Hide;
    AudioFrm.BringToFront;
  end;
end;

procedure RunTest;
var
  Deadline: QWord;
  Folder, Loud, Quiet, FFmpeg, FFprobe, Missing, ConfigName: string;
  Settings: TIniFile;
begin
  if ParamCount <> 1 then
  begin
    Writeln(StdErr, 'Usage: test_application results-folder');
    Halt(2);
  end;
  // Fail non-interactively before form creation can show a missing-tools dialog.
  Missing := LocateFFmpegTools(FFmpeg, FFprobe);
  if Missing <> '' then
  begin
    Writeln(StdErr, 'Missing required audio tools: ', Missing);
    Halt(1);
  end;
  Folder := IncludeTrailingPathDelimiter(ExpandFileName(ParamStr(1)));
  Loud := Folder + 'sine-23.wav';
  Quiet := Folder + 'sine-33.wav';
  WriteSine(Loud, -23);
  WriteSine(Quiet, -33);

  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Title := 'AudioMeter';
  Application.Initialize;
  // Never touch the user's settings, however the test is started.
  ConfigFolder := Folder;
  ConfigName := Common.GetAppConfigFile('config.ini');
  Settings := TIniFile.Create(ConfigName);
  try
    Settings.WriteString('AudioFrm', 'Theme', ThemeIDs[tkReferenceLight]);
  finally
    Settings.Free;
  end;
  Application.CreateForm(TAudioFrm, AudioFrm);
  Require(ThemeKind = tkReferenceLight, 'restores theme preference');
  Application.CreateForm(TReportForm, ReportForm);
  Require(Application.MainForm = AudioFrm, 'main form');

  AudioFrm.Show;
  ReportForm.Show;
  Pump(500);
  Require(AudioFrm.HandleAllocated and AudioFrm.Visible, 'main form shown');
  Require(ReportForm.HandleAllocated and ReportForm.Visible, 'report form shown');
  Require(AudioFrm.ClientWidth > 0, 'main form has a client area');

  // A two-track batch, then a single file replacing it.
  Analyze([Loud, Quiet], Folder + 'batch.md');
  Require(AudioFrm.Tracks.Count = 2, 'two tracks analyzed');
  CheckTrack(AudioFrm.Tracks[0], Loud, -23);
  CheckTrack(AudioFrm.Tracks[1], Quiet, -33);
  Require(Pos('sine-33.wav', ReportForm.Memo.Text) > 0, 'report lists the batch');
  Analyze([Quiet], ChangeFileExt(Quiet, '.md'));
  Require(AudioFrm.Tracks.Count = 1, 'the batch is replaced');
  CheckTrack(AudioFrm.Tracks[0], Quiet, -33);

  WriteSine(Folder + 'mono.wav', -12, True, 1);
  Analyze([Folder + 'mono.wav'], Folder + 'mono.md');
  CheckWaveChannels(1);
  WriteSine(Folder + 'surround.wav', -12, True, 6);
  Analyze([Folder + 'surround.wav'], Folder + 'surround.md');
  CheckWaveChannels(6);
  Analyze([Folder + 'mono.wav'], Folder + 'mono.md');
  CheckWaveChannels(1);
  Require(AudioFrm.FindComponent('WaveChannelPlot3') = nil, 'extra channel plotters released');

  WriteSine(Folder + 'synthetic-preview.wav', -1, True);
  Analyze([Folder + 'synthetic-preview.wav'], Folder + 'synthetic-preview.md');
  CheckWaveChannels(2);
  CheckNavigation;
  CheckPlotters;
  CheckThemes;

  // Resizing redraws the charts of the analyzed track.
  AudioFrm.SetBounds(AudioFrm.Left, AudioFrm.Top, 640, 480);
  Pump(300);
  AudioFrm.SetBounds(AudioFrm.Left, AudioFrm.Top, 1024, 700);
  Pump(300);
  ReportForm.Hide;
  Pump(100);

  // Closing the main form terminates the application.
  AudioFrm.Close;
  Deadline := GetTickCount64 + 5000;
  while not Application.Terminated do
  begin
    Application.ProcessMessages;
    Require(GetTickCount64 < Deadline, 'closing the main form terminates the application');
    Sleep(10);
  end;
  AudioFrm.Free;
  AudioFrm := nil;
  ReportForm.Free;
  ReportForm := nil;
  Settings := TIniFile.Create(ConfigName);
  try
    Require(Settings.ReadString('AudioFrm', 'Theme', '') =
      ThemeIDs[tkClassicAmber], 'theme selection saved on normal shutdown');
  finally
    Settings.Free;
  end;
  Writeln('Application forms shown, two WAVs analyzed, themes verified, resized and closed on ',
    WidgetSet.ClassName);
end;

begin
  // The LCL reports an unhandled exception in a modal dialog, which would block
  // an unattended run: print it and stop.
  Application.CaptureExceptions := False;
  try
    RunTest;
  except
    on E: Exception do
    begin
      Writeln(StdErr, 'FAIL: ', E.ClassName, ': ', E.Message);
      DumpExceptionBackTrace(StdErr);
      Flush(StdErr);
      Halt(1);
    end;
  end;
end.
