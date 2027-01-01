{
  Description: Main Form.

  Copyright (C) 2020-2026 Melchiorre Caruso <melchiorrecaruso@gmail.com>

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

unit MainFrm;

{$mode objfpc}{$H+}

interface

uses
  Classes, sysutils, uPlaySound, forms, controls, graphics, dialogs, Buttons,
  stdctrls, extctrls, comctrls, Menus, bufstream, AudioTrack, TrackAnalyzer, Decoder, bclistbox,
  BCFluentProgressRing, BGRAPlotter, BGRAPlotCanvas, TrackPlots,
  drawers, Common, LCLType, Interfaces, BaseGraphics, BaseFrm, UITheme,
  DashboardControls;

type
  { TAudioFrm }

  TAudioFrm = class(TBaseForm)
    AppearanceMenu: TMainMenu;
    AppearanceItem: TMenuItem;
    StudioDarkItem: TMenuItem;
    ReferenceLightItem: TMenuItem;
    ClassicAmberItem: TMenuItem;
    RangeCard: TPanel;
    PLRCard: TPanel;
    FormatLabel: TLabel;
    AnalysisStateLabel: TLabel;
    StatusLabel: TLabel;
    ElapsedLabel: TLabel;
    DRUnit: TLabel;
    IntegratedUnit: TLabel;
    RangeUnit: TLabel;
    PLRUnit: TLabel;
    ChannelHeader: TLabel;
    LeftChannelLabel: TLabel;
    RightChannelLabel: TLabel;
    MomentaryEmpty: TLabel;
    ShortTermEmpty: TLabel;
    TabsPanel: TPanel;
    AllTab: TSpeedButton;
    WavePanel: TPanel;
    WavePlot: TBGRAPlotter;
    WaveRightPlot: TBGRAPlotter;
    WaveTab: TSpeedButton;
    RangeTab: TSpeedButton;
    LoudnessTab: TSpeedButton;
    SpectrumTab: TSpeedButton;
    SpectrogramTab: TSpeedButton;
    DynamicRangeItem: TMenuItem;
    PlayTimer: TIdleTimer;
    LoudnessItem: TMenuItem;
    MenuItem1: TMenuItem;
    SeparatorItem: TMenuItem;
    ShowAlltem: TMenuItem;
    WaveFormItem: TMenuItem;
    FreqSpectrumItem: TMenuItem;
    SpectrogramItem: TMenuItem;
    Popup: TPopupMenu;
    ProgressPanel: TPanel;
    IntegratedLoudnessValue: TLabel;
    CRESTRightValue: TLabel;
    IntegratedLoudnessLabel: TLabel;
    PeakToLoudnessRatioLabel: TLabel;
    PeakToLoudnessRatioValue: TLabel;
    ProgressRing: TBCFluentProgressRing;
    RangeLoudnessLabel: TLabel;
    LUFSPanel: TPanel;
    MomentaryLoudnessLabel: TLabel;
    RangeLoudnessValue: TLabel;
    ScreenTimer: TIdleTimer;
    PlayBtn: TSpeedButton;
    OpenFileBtn: TSpeedButton;
    OpenFolderBtn: TSpeedButton;
    ReportBtn: TSpeedButton;
    StopBtn: TSpeedButton;
    ShortTermLoudnessValue: TLabel;
    RMSRightValue: TLabel;
    ShortTermLoudnessLabel: TLabel;
    TruePeakLabel: TLabel;
    PLLabel: TLabel;
    TPLLeftValue: TLabel;
    RMSLabel: TLabel;
    CRESTLabel: TLabel;
    RMSLeftValue: TLabel;
    CRESTLeftValue: TLabel;
    MomentaryLoudnessValue: TLabel;
    PLLeftValue: TLabel;
    TPLRightValue: TLabel;
    PLRightValue: TLabel;
    TPMPanel: TPanel;
    ScreenPanel: TPanel;
    PlaySound: TPlaySound;
    RangePlot: TBGRAPlotter;
    LoudnessPlot: TBGRAPlotter;
    SpectrumPlot: TBGRAPlotter;
    SpectrogramPlot: TBGRAPlotter;
    DRLabel: TLabel;
    DRValue: TLabel;
    DRPanel: TPanel;
    TrackFileName: TLabel;
    DirDialog: TSelectDirectoryDialog;
    FileDialog: TOpenDialog;

    procedure ThemeItemClick(Sender: TObject);
    procedure ViewTabClick(Sender: TObject);
    procedure FormCreate(sender: tobject);
    procedure FormCloseQuery(sender: tobject; var canclose: boolean);
    procedure FormResize(sender: tobject);
    procedure FormDestroy(sender: tobject);
    procedure MenuItem1Click(Sender: TObject);
    procedure MenuItemClick(Sender: TObject);
    // buttons
    procedure OpenFileBtnClick(sender: tobject);
    procedure OpenFolderBtnClick(sender: tobject);
    procedure PlayBtnClick(Sender: TObject);
    procedure PlayTimerStartTimer(Sender: TObject);
    procedure PlayTimerStopTimer(Sender: TObject);
    procedure PlayTimerTimer(Sender: TObject);
    procedure ReportBtnClick(Sender: TObject);
    procedure ScreenTimerTimer(Sender: TObject);
    procedure ShowAlltemClick(Sender: TObject);
    procedure StopBtnClick(Sender: TObject);
    procedure DrawPlot(Sender: TObject; ACanvas: TBGRAPlotCanvas);
    procedure PlotResize(Sender: TObject);
  private
    ThemeItems: array[TThemeKind] of TMenuItem;
    RequestedTheme: TThemeKind;
    MetricsReady: boolean;
    LayingOutMetrics: boolean;

    Buffer: TReadBufStream;
    Stream: TFileStream;
    PlotData: TTrackPlots;
    Plots: array[TScreenDrawerMode] of TBGRAPlotter;
    WavePlots: array of TBGRAPlotter;

    // A batch analyzes TrackList in order, one track at a time: non-WAV files
    // are first decoded to SessionTempFile by WaveDecoder, then AudioAnalyzer
    // reads TempFile. The batch is running while one of the two is assigned.
    TrackList: TTrackList;
    TrackFile: string;
    TrackIndex: longint;      // track being decoded or analyzed
    CompletedIndex: longint;  // last track analyzed successfully
    ShownIndex: longint;      // track shown by the labels and the charts
    BatchError: string;       // why the last batch stopped, '' if it ended
    TempFile: string;         // WAV read by the analyzer
    PlayFile: string;         // WAV of CompletedIndex, '' if not playable
    SessionTempFile: string;
    FFmpegExecutable: string;
    FFprobeExecutable: string;
    WaveDecoder: TWaveDecoder;
    // Cancelling: the workers are being stopped, their OnTerminate must not
    // continue the batch. Closing: the form is closing, nothing restarts.
    Cancelling: boolean;
    Closing: boolean;

    LastMode: TScreenDrawerModes;
    IsNeededUpdateScreens: boolean;

    PlayStart: QWord;
    FullTrackTitle: string;

    procedure LayoutPlots;
    procedure RefreshPlots;
    procedure InitializeThemeMenu;
    procedure RefreshTheme;
    procedure LayoutDashboard;
    procedure UpdateDashboardStatus;
    procedure UpdateViewTabs;
    procedure StopWorkers;
    procedure StopPlayback;
    procedure UpdateControls;

    procedure ClearTrackList;
    procedure StartBatch;
    procedure StartTrack;
    procedure StartAnalyzer(ATrack: TTrack);
    procedure FinishBatch(const AError: string);
    procedure ShowBatchError(Data: PtrInt);
    procedure AbortBatch(E: Exception);
    procedure ShowAbortedBatch(Data: PtrInt);

    procedure OnStartAnalyzer;
    procedure OnTickAnalyzer;
    procedure OnStopAnalyzer(Sender: TObject);
    procedure OnStopDecoder(Sender: TObject);
    procedure ClearData;
    procedure ShowTrackInfo(ATrack: TTrack);
    procedure UpdateTitle;
    procedure SetTrackTitle(const ATitle: string);
    procedure FitTrackTitle;

    procedure ClearTemporaryWave;
    procedure InitializeTemporaryWave;
    procedure LocateFFmpegTools;
    procedure ReadSetting; overload;
    procedure WriteSetting;  overload;
  public
    // Replaces the track list with AFiles and analyzes them in this order;
    // AReportFile is the default name offered when the report is saved.
    procedure AnalyzeFiles(const AFiles: array of string; const AReportFile: string);
    function BatchActive: boolean;
    function WorkersActive: boolean;
    // Layout lengths are expressed in typographic points (1/72 inch) and
    // converted to device pixels with the form's DPI.
    function Pt(APoints: Single): Integer;
    // Spacing between dashboard charts, in device pixels.
    function DashboardGap: Integer;
    property Tracks: TTrackList read TrackList;
    property LastBatchError: string read BatchError;
  end;

var
  AudioFrm: TAudioFrm;

implementation

{$R *.lfm}

uses
  Math, FileUtil, LazFileUtils, LazUTF8, BGRAPlotTypes, ReportFrm, TrackReport;

// Metrics

function TAudioFrm.Pt(APoints: Single): Integer;
var
  PPI: Integer;
begin
  PPI := PixelsPerInch;
  if PPI <= 0 then PPI := Screen.PixelsPerInch;
  if PPI <= 0 then PPI := 96;
  Result := Round(APoints * PPI / 72);
end;

function TAudioFrm.DashboardGap: Integer;
begin
  Result := Pt(4.5);
end;

// Workers

function TAudioFrm.BatchActive: boolean;
begin
  Result := Assigned(AudioAnalyzer) or Assigned(WaveDecoder);
end;

function TAudioFrm.WorkersActive: boolean;
begin
  Result := BatchActive;
end;

procedure TAudioFrm.StopWorkers;
begin
  Cancelling := True;
  try
    if Assigned(WaveDecoder) then WaveDecoder.Terminate;
    if Assigned(AudioAnalyzer) then AudioAnalyzer.Terminate;
    // OnTerminate is synchronized even when Terminate precedes Execute, and
    // it always clears the worker reference. Run these callbacks here before
    // releasing tracks or their streams.
    while WorkersActive do
      CheckSynchronize(10);
  finally
    Cancelling := False;
  end;
end;

procedure TAudioFrm.StopPlayback;
begin
  PlayTimer.Enabled := False;
  PlaySound.StopSound;
end;

procedure TAudioFrm.UpdateControls;
var
  Busy: boolean;
begin
  Busy := BatchActive or Closing;
  // Opening a file or a folder cancels the running batch.
  OpenFileBtn.Enabled := not Closing;
  OpenFolderBtn.Enabled := not Closing;
  ReportBtn.Enabled := not Busy and Assigned(ReportForm) and
    (ReportForm.Memo.Lines.Count > 0);
  PlayBtn.Enabled := not Busy and (PlayFile <> '') and
    (ShownIndex = CompletedIndex) and FileExistsUTF8(PlayFile);
  StopBtn.Enabled := PlayTimer.Enabled;
  UpdateDashboardStatus;
end;

{ TAudioFrm }

procedure TAudioFrm.FormCreate(Sender: TObject);
begin
  Caption := APPTITLE;
  DefaultFontName := 'DejaVu Sans';
  DefaultFontFileName := ExtractFilePath(ParamStr(0)) + 'fonts/DejaVuSans/DejaVuSans.ttf';
  DoDirSeparators(DefaultFontFileName);
  if not FileExists(DefaultFontFileName) then
    DefaultFontFileName := ExpandFileName(ExtractFilePath(ParamStr(0)) +
      '../fonts/DejaVuSans/DejaVuSans.ttf');
  InitializeChartFont;
  // ---
  PlotData := TTrackPlots.Create;
  SetLength(WavePlots, 2);
  WavePlots[0] := WavePlot;
  WavePlots[1] := WaveRightPlot;
  Plots[smWaveForm] := WavePlot;
  Plots[smDynamicRange] := RangePlot;
  Plots[smLoudness] := LoudnessPlot;
  Plots[smFreqSpectrum] := SpectrumPlot;
  Plots[smSpectrogram] := SpectrogramPlot;
  WavePlot.OnResize := @PlotResize;
  WaveRightPlot.OnResize := @PlotResize;
  RangePlot.OnResize := @PlotResize;
  LoudnessPlot.OnResize := @PlotResize;
  SpectrumPlot.OnResize := @PlotResize;
  SpectrogramPlot.OnResize := @PlotResize;
  IsNeededUpdateScreens := True;
  LastMode := [];
  // ---
  TrackList := TTrackList.Create;
  WaveDecoder := nil;
  Cancelling := False;
  Closing := False;
  InitializeTemporaryWave;
  ProgressRing.Value := 0;
  ProgressRing.Visible := True;
  // ---
  ReadSetting;
  RequestedTheme := ParseTheme(ReadSetting('Theme', 'studio-dark'));
  SelectTheme(RequestedTheme);
  InitializeThemeMenu;
  RefreshTheme;
  ClearTrackList;
  LocateFFmpegTools;
end;

procedure TAudioFrm.InitializeThemeMenu;
begin
  ThemeItems[tkStudioDark] := StudioDarkItem;
  ThemeItems[tkReferenceLight] := ReferenceLightItem;
  ThemeItems[tkClassicAmber] := ClassicAmberItem;
end;

procedure TAudioFrm.ThemeItemClick(Sender: TObject);
begin
  RequestedTheme := TThemeKind(TMenuItem(Sender).Tag);
  // Apply the palette on the next UI tick.
end;

procedure TAudioFrm.RefreshTheme;
var
  Kind: TThemeKind;
begin
  ApplyTheme(Self);
  TPMPanel.Color := Theme.Background;
  TabsPanel.Color := Theme.Background;
  ScreenPanel.Color := Theme.Background;
  WavePanel.Color := Theme.Background;
  LeftChannelLabel.Font.Color := Theme.TextPrimary;
  RightChannelLabel.Font.Color := Theme.TextPrimary;
  ProgressPanel.Color := Theme.Background;
  ProgressRing.Color := Theme.Background;
  ProgressRing.LineBkgColor := Theme.Border;
  ProgressRing.LineColor := Theme.Accent;
  for Kind := Low(TThemeKind) to High(TThemeKind) do
    ThemeItems[Kind].Checked := Kind = ThemeKind;
  if Assigned(ReportForm) then ReportForm.RefreshTheme;
  if (ShownIndex >= 0) and (ShownIndex < TrackList.Count) then
    ShowTrackInfo(TrackList[ShownIndex])
  else ShowTrackInfo(nil);
  if PlayTimer.Enabled then PlayTimerStartTimer(PlayTimer);
  UpdateViewTabs;
  UpdateDashboardStatus;
  RefreshPlots;
end;

procedure TAudioFrm.LayoutDashboard;
const
  { Logical metrics in points (1/72 inch): independent of the screen DPI. }
  MarginPt = 6;          // window edges
  GapPt = 4.5;           // between blocks and controls
  ButtonWidthPt = 64;
  RowPt = 20;            // toolbar buttons
  TitleRowPt = 16;       // track name and format
  CardPt = 46;           // KPI cards
  CardPadPt = 6;
  TableRowPt = 13;       // channel table header and rows
  TabPt = 18;
  StatusPt = 13;
  SmallFontPt = 8;
  TitleFontPt = 11;
  ValueFontPt = 21;
var
  Cards: array[0..3] of TPanel;
  Units, Titles, Values: array[0..3] of TLabel;
  Actions: array[0..4] of TSpeedButton;
  Tabs: array[0..5] of TSpeedButton;
  Headers, LeftValues, RightValues: array[0..6] of TLabel;
  I, Margin, Gap, CardWidth, Available, ColWidth, X, Y, Row, StatusTop: Integer;

  procedure Place(C: TControl; AX, AY, AW, AH: Integer);
  begin
    C.SetBounds(AX, AY, Max(1, AW), Max(1, AH));
  end;

begin
  if not MetricsReady or LayingOutMetrics then Exit;
  LayingOutMetrics := True;
  DisableAlign;
  try
    Margin := Pt(MarginPt);
    Gap := Pt(GapPt);
    Available := ClientWidth - 2 * Margin;
    Actions[0] := OpenFileBtn;
    Actions[1] := OpenFolderBtn;
    Actions[2] := PlayBtn;
    Actions[3] := StopBtn;
    Actions[4] := ReportBtn;
    { Toolbar }
    Y := Pt(4);
    Row := Pt(RowPt);
    for I := 0 to High(Actions) do
      Place(Actions[I], Margin + I * (Pt(ButtonWidthPt) + Gap), Y,
        Pt(ButtonWidthPt), Row);
    Place(AnalysisStateLabel, ClientWidth - Margin - Pt(165), Y, Pt(165), Row);
    Place(ProgressPanel, AnalysisStateLabel.Left - Pt(20), Y + (Row - Pt(14)) div 2,
      Pt(14), Pt(14));
    { Track name and format }
    Inc(Y, Row + Pt(2));
    TrackFileName.Font.Size := TitleFontPt;
    Place(TrackFileName, Margin, Y, Available div 2, Pt(TitleRowPt));
    Place(FormatLabel, ClientWidth div 2, Y, Available div 2, Pt(TitleRowPt));
    Inc(Y, Pt(TitleRowPt) + Pt(2));

    Cards[0] := DRPanel;
    Cards[1] := LUFSPanel;
    Cards[2] := RangeCard;
    Cards[3] := PLRCard;
    Units[0] := DRUnit;
    Units[1] := IntegratedUnit;
    Units[2] := RangeUnit;
    Units[3] := PLRUnit;
    Titles[0] := DRLabel;
    Titles[1] := IntegratedLoudnessLabel;
    Titles[2] := RangeLoudnessLabel;
    Titles[3] := PeakToLoudnessRatioLabel;
    Values[0] := DRValue;
    Values[1] := IntegratedLoudnessValue;
    Values[2] := RangeLoudnessValue;
    Values[3] := PeakToLoudnessRatioValue;
    CardWidth := (Available - 3 * Gap) div 4;
    for I := 0 to High(Cards) do
    begin
      Place(Cards[I], Margin + I * (CardWidth + Gap), Y, CardWidth, Pt(CardPt));
      Titles[I].Font.Size := SmallFontPt;
      Titles[I].SetBounds(Pt(CardPadPt), Pt(4), Titles[I].Width, Titles[I].Height);
      Values[I].Font.Size := ValueFontPt;
      Values[I].SetBounds(Pt(CardPadPt), Pt(14), Values[I].Width, Values[I].Height);
      Units[I].AutoSize := False;
      Units[I].Alignment := taRightJustify;
      Units[I].Layout := tlBottom;
      Place(Units[I], CardWidth - Pt(CardPadPt) - Pt(36),
        Pt(CardPt) - Pt(CardPadPt) - Pt(14), Pt(36), Pt(14));
    end;
    Inc(Y, Pt(CardPt) + Gap);
    { Channel table }
    Row := Pt(TableRowPt);
    Place(TPMPanel, Margin, Y, Available, 3 * Row + Pt(2));
    Headers[0] := ChannelHeader;
    Headers[1] := PLLabel;
    Headers[2] := TruePeakLabel;
    Headers[3] := RMSLabel;
    Headers[4] := CRESTLabel;
    Headers[5] := MomentaryLoudnessLabel;
    Headers[6] := ShortTermLoudnessLabel;
    LeftValues[0] := LeftChannelLabel;
    LeftValues[1] := PLLeftValue;
    LeftValues[2] := TPLLeftValue;
    LeftValues[3] := RMSLeftValue;
    LeftValues[4] := CRESTLeftValue;
    LeftValues[5] := MomentaryLoudnessValue;
    LeftValues[6] := ShortTermLoudnessValue;
    RightValues[0] := RightChannelLabel;
    RightValues[1] := PLRightValue;
    RightValues[2] := TPLRightValue;
    RightValues[3] := RMSRightValue;
    RightValues[4] := CRESTRightValue;
    RightValues[5] := MomentaryEmpty;
    RightValues[6] := ShortTermEmpty;
    ColWidth := Available div 7;
    for I := 0 to High(Headers) do
    begin
      Headers[I].AutoSize := False;
      Headers[I].Font.Size := SmallFontPt;
      Headers[I].Layout := tlCenter;
      LeftValues[I].AutoSize := False;
      LeftValues[I].Layout := tlCenter;
      RightValues[I].AutoSize := False;
      RightValues[I].Layout := tlCenter;
      X := I * ColWidth;
      Place(Headers[I], X, 0, ColWidth, Row);
      Place(LeftValues[I], X, Row + Pt(1), ColWidth, Row);
      Place(RightValues[I], X, 2 * Row + Pt(2), ColWidth, Row);
    end;
    Inc(Y, TPMPanel.Height + Gap);
    { View tabs }
    Place(TabsPanel, Margin, Y, Available, Pt(TabPt));
    Tabs[0] := AllTab;
    Tabs[1] := WaveTab;
    Tabs[2] := RangeTab;
    Tabs[3] := LoudnessTab;
    Tabs[4] := SpectrumTab;
    Tabs[5] := SpectrogramTab;
    for I := 0 to High(Tabs) do
      Place(Tabs[I], I * (Available div 6), 0,
        Available div 6 - Gap, Pt(TabPt));
    Inc(Y, Pt(TabPt) + Gap);
    { Charts fill the rest, above the status row. }
    StatusTop := ClientHeight - Pt(3) - Pt(StatusPt);
    StatusLabel.Layout := tlCenter;
    ElapsedLabel.Layout := tlCenter;
    Place(ScreenPanel, Margin, Y, Available, StatusTop - Pt(2) - Y);
    Place(StatusLabel, Margin, StatusTop, Available - Pt(160), Pt(StatusPt));
    Place(ElapsedLabel, ClientWidth - Margin - Pt(158), StatusTop, Pt(158), Pt(StatusPt));
    FitTrackTitle;
  finally
    EnableAlign;
    LayingOutMetrics := False;
  end;
end;

procedure TAudioFrm.ViewTabClick(Sender: TObject);
var
  View: Integer;
begin
  View := TSpeedButton(Sender).Tag;
  WaveFormItem.Checked := View in [0, 1];
  DynamicRangeItem.Checked := View in [0, 2];
  LoudnessItem.Checked := View in [0, 3];
  FreqSpectrumItem.Checked := View in [0, 4];
  SpectrogramItem.Checked := View in [0, 5];
  UpdateViewTabs;
end;

procedure TAudioFrm.UpdateViewTabs;
var
  Count: Integer;
begin
  Count := Ord(WaveFormItem.Checked) + Ord(DynamicRangeItem.Checked) +
    Ord(LoudnessItem.Checked) + Ord(FreqSpectrumItem.Checked) +
    Ord(SpectrogramItem.Checked);
  if Count <> 1 then AllTab.Down := True
  else if WaveFormItem.Checked then WaveTab.Down := True
  else if DynamicRangeItem.Checked then RangeTab.Down := True
  else if LoudnessItem.Checked then LoudnessTab.Down := True
  else if FreqSpectrumItem.Checked then SpectrumTab.Down := True
  else SpectrogramTab.Down := True;
end;

procedure TAudioFrm.UpdateDashboardStatus;
var
  Track: TTrack;
  PositionSeconds, Duration: Int64;

  function TimeText(Seconds: Int64): string;
  begin
    Result := Format('%.2d:%.2d', [Seconds div 60, Seconds mod 60]);
  end;

begin
  if not Assigned(StatusLabel) then Exit;
  ProgressPanel.Visible := BatchActive;
  AnalysisStateLabel.Font.Color := Theme.Accent;
  if BatchError <> '' then
  begin
    AnalysisStateLabel.Caption := 'Analysis stopped';
    AnalysisStateLabel.Font.Color := Theme.Danger;
    StatusLabel.Caption := 'Analysis stopped · ' + IntToStr(CompletedIndex + 1) + ' files analyzed';
  end
  else if BatchActive then
  begin
    AnalysisStateLabel.Caption := Format('Analyzing %d / %d · %d%%',
      [TrackIndex + 1, TrackList.Count, Round(ProgressRing.Value)]);
    StatusLabel.Caption := 'Analyzing audio…';
  end
  else if CompletedIndex >= 0 then
  begin
    AnalysisStateLabel.Caption := '● Analysis complete';
    if CompletedIndex = 0 then StatusLabel.Caption := 'Ready · 1 file analyzed'
    else StatusLabel.Caption := Format('Ready · %d files analyzed', [CompletedIndex + 1]);
  end
  else
  begin
    AnalysisStateLabel.Caption := 'Ready';
    StatusLabel.Caption := 'Ready · Open an audio file or folder';
  end;
  Track := nil;
  if Assigned(TrackList) and (ShownIndex >= 0) and (ShownIndex < TrackList.Count) then
    Track := TrackList[ShownIndex];
  Duration := 0;
  PositionSeconds := 0;
  if Assigned(Track) then
  begin
    FormatLabel.Caption := Format('PCM · %g kHz · %d bit · %s',
      [Track.SampleRate / 1000, Track.BitsPerSample,
       ChannelLayoutName(Track.ChannelCount, Track.ChannelMask)]);
    Duration := Trunc(Track.DurationSeconds);
    if PlayTimer.Enabled then
      PositionSeconds := Min(Duration, Int64((GetTickCount64 - PlayStart) div 1000));
    if Track.ChannelCount = 2 then
    begin
      LeftChannelLabel.Caption := 'L';
      RightChannelLabel.Caption := 'R';
    end else
    begin
      LeftChannelLabel.Caption := ChannelName(0, Track.ChannelCount);
      if Track.ChannelCount = 1 then RightChannelLabel.Caption := '—'
      else RightChannelLabel.Caption := ChannelName(1, Track.ChannelCount);
    end;
  end
  else FormatLabel.Caption := 'No audio file selected';
  ElapsedLabel.Caption := TimeText(PositionSeconds) + ' / ' + TimeText(Duration);
end;

procedure TAudioFrm.FormDestroy(Sender: TObject);
begin
  ScreenTimer.Enabled := False;
  Application.RemoveAsyncCalls(Self);
  StopPlayback;
  ClearTemporaryWave;
  FreeAndNil(PlotData);
  FreeAndNil(TrackList);
  WriteSetting;
end;

procedure TAudioFrm.FormCloseQuery(Sender: TObject; var CanClose: boolean);
begin
  Closing := True;
  ScreenTimer.Enabled := False;
  StopPlayback;
  StopWorkers;
  CanClose := True;
end;

procedure TAudioFrm.FormResize(Sender: TObject);
begin
  LayoutDashboard;
  LayoutPlots;
  FitTrackTitle;
end;

procedure TAudioFrm.ReadSetting;
begin
  DynamicRangeItem.Checked := ReadSetting(DynamicRangeItem.Name, True);
  FreqSpectrumItem.Checked := ReadSetting(FreqSpectrumItem.Name, True);
  LoudnessItem    .Checked := ReadSetting(LoudnessItem    .Name, True);
  SpectrogramItem .Checked := ReadSetting(SpectrogramItem .Name, True);
  WaveformItem    .Checked := ReadSetting(WaveformItem    .Name, True);
end;

procedure TAudioFrm.WriteSetting;
begin
  WriteSetting(DynamicRangeItem.Name, DynamicRangeItem.Checked);
  WriteSetting(FreqSpectrumItem.Name, FreqSpectrumItem.Checked);
  WriteSetting(LoudnessItem    .Name, LoudnessItem    .Checked);
  WriteSetting(SpectrogramItem .Name, SpectrogramItem .Checked);
  WriteSetting(WaveformItem    .Name, WaveformItem    .Checked);
  WriteSetting('Theme', ThemeIDs[RequestedTheme]);
end;

// Batch

procedure TAudioFrm.ClearTrackList;
begin
  StopWorkers;
  if Assigned(ReportForm) and Assigned(ReportForm.Memo) then
    ReportForm.Memo.Clear;
  TrackList.Clear;
  TrackIndex := -1;
  CompletedIndex := -1;
  ShownIndex := -1;
  BatchError := '';
  TempFile := '';
  PlayFile := '';
  ProgressRing.Value := 0;
  ShowTrackInfo(nil);
  // Blank the previous charts at once, the new ones follow the analysis.
  PlotData.Load(nil);
  RefreshPlots;
  IsNeededUpdateScreens := True;
  UpdateControls;
end;

procedure TAudioFrm.AnalyzeFiles(const AFiles: array of string; const AReportFile: string);
var
  FileName: string;
begin
  if Closing then Exit;
  StopPlayback;
  ClearTrackList;
  for FileName in AFiles do
    TrackList.Add(FileName);
  TrackFile := AReportFile;
  StartBatch;
end;

procedure TAudioFrm.StartBatch;
begin
  if TrackList.Count = 0 then
  begin
    FinishBatch('No supported audio files found.');
    Exit;
  end;
  BatchError := '';
  TrackIndex := 0;
  StartTrack;
end;

procedure TAudioFrm.StartTrack;
var
  Track: TTrack;
begin
  Track := TrackList[TrackIndex];
  ProgressRing.Value := 0;
  if SameText(ExtractFileExt(Track.Filename), '.wav') then
  begin
    TempFile := Track.Filename;
    StartAnalyzer(Track);
  end else
  begin
    // The decoder overwrites the session WAV: it no longer holds PlayFile.
    if PlayFile = SessionTempFile then PlayFile := '';
    TempFile := SessionTempFile;
    try
      WaveDecoder := TWaveDecoder.Create(FFmpegExecutable, FFprobeExecutable,
        Track.Filename, TempFile);
      WaveDecoder.OnTerminate := @OnStopDecoder;
      WaveDecoder.Start;
    except
      on E: Exception do
      begin
        FreeAndNil(WaveDecoder);
        FinishBatch(Format('Unable to start the decoder for "%s": %s',
          [Track.Filename, E.Message]));
      end;
    end;
  end;
  UpdateControls;
end;

procedure TAudioFrm.StartAnalyzer(ATrack: TTrack);
begin
  try
    Stream := TFileStream.Create(TempFile, fmOpenRead or fmShareDenyWrite);
    Buffer := TReadBufStream.Create(Stream);
    AudioAnalyzer := TTrackAnalyzer.Create(ATrack, Buffer, True);
    AudioAnalyzer.OnStart := @OnStartAnalyzer;
    AudioAnalyzer.OnTick  := @OnTickAnalyzer;
    AudioAnalyzer.OnTerminate := @OnStopAnalyzer;
    AudioAnalyzer.Start;
  except
    on E: Exception do
    begin
      FreeAndNil(AudioAnalyzer);
      FreeAndNil(Buffer);
      FreeAndNil(Stream);
      FinishBatch(Format('Unable to analyze "%s": %s', [ATrack.Filename, E.Message]));
    end;
  end;
end;

procedure TAudioFrm.FinishBatch(const AError: string);
begin
  TrackIndex := -1;
  BatchError := AError;
  ProgressRing.Value := 0;
  // The report lists the analyzed tracks only: no report without tracks.
  if Assigned(ReportForm) then
  begin
    ReportForm.Memo.Clear;
    if CompletedIndex >= 0 then
    begin
      WriteTrackReport(TrackList, ReportForm.Memo.Lines, CompletedIndex + 1);
      if AError <> '' then
        ReportForm.Memo.Lines.Add('Analysis stopped: ' + AError);
    end;
  end;
  UpdateTitle;
  UpdateControls;
  // Shown after the synchronized OnTerminate has returned to its thread.
  if AError <> '' then
    Application.QueueAsyncCall(@ShowBatchError, 0);
end;

procedure TAudioFrm.ShowBatchError(Data: PtrInt);
begin
  if (BatchError <> '') and not Closing then
    MessageDlg('AudioMeter', BatchError, mtError, [mbOk], '');
end;

// FPC runs OnTerminate outside the thread's exception handler: an exception
// leaving it would kill the process. Stop the batch with the bare minimum
// here and update the form later, outside the synchronized call.
procedure TAudioFrm.AbortBatch(E: Exception);
begin
  // Cancellation/close owns the reset; do not queue a stale UI update.
  if Cancelling or Closing then Exit;
  TrackIndex := -1;
  // This is the last-resort handler of a synchronized OnTerminate. Even
  // formatting the message or allocating the async call may fail (e.g. OOM).
  try
    BatchError := Format('%s: %s', [E.ClassName, E.Message]);
    Application.QueueAsyncCall(@ShowAbortedBatch, 0);
  except
    // Never propagate an exception back into the terminating worker.
  end;
end;

procedure TAudioFrm.ShowAbortedBatch(Data: PtrInt);
begin
  if Closing then Exit;
  ProgressRing.Value := 0;
  UpdateTitle;
  UpdateControls;
  ShowBatchError(Data);
end;

// Track analyzer events

procedure TAudioFrm.OnStartAnalyzer;
begin
  UpdateControls;
end;

procedure TAudioFrm.OnTickAnalyzer;
begin
  if Assigned(AudioAnalyzer) and not Cancelling then
    ProgressRing.Value := AudioAnalyzer.Percentage;
end;

procedure TAudioFrm.OnStopAnalyzer(Sender: TObject);
var
  Status: longint;
  ErrorText: string;
begin
  // Clear the reference even if reading results or releasing streams fails.
  AudioAnalyzer := nil;
  try
    try
      Status := TTrackAnalyzer(Sender).Status;
    finally
      try
        FreeAndNil(Buffer);
      finally
        FreeAndNil(Stream);
      end;
    end;
    if Cancelling then Exit;
    if Status <> 0 then
    begin
      case Status of
        -1: ErrorText := 'Invalid WAV format';
        -2: ErrorText := 'Empty audio file';
        -3: ErrorText := 'Audio file too short';
        else ErrorText := 'Audio analysis failed';
      end;
      FinishBatch(Format('%s: "%s"', [ErrorText, TrackList[TrackIndex].Filename]));
      Exit;
    end;

    CompletedIndex := TrackIndex;
    PlayFile := TempFile;
    Inc(TrackIndex);
    if TrackIndex < TrackList.Count then
      StartTrack
    else
      FinishBatch('');
  except
    on E: Exception do
      AbortBatch(E);
  end;
end;

// Wave decoder events

procedure TAudioFrm.OnStopDecoder(Sender: TObject);
var
  Successful: boolean;
  ErrorMessage, InputFile: string;
begin
  WaveDecoder := nil;
  try
    if Cancelling then Exit;
    Successful   := TWaveDecoder(Sender).Successful;
    ErrorMessage := TWaveDecoder(Sender).ErrorMessage;
    InputFile    := TWaveDecoder(Sender).InputFile;
    if Successful then
      StartAnalyzer(TrackList[TrackIndex])
    else
      FinishBatch(Format('Unable to decode "%s": %s', [InputFile, ErrorMessage]));
  except
    on E: Exception do
      AbortBatch(E);
  end;
end;

// Temporary wave

procedure TAudioFrm.ClearTemporaryWave;
begin
  if (SessionTempFile <> '') and FileExistsUTF8(SessionTempFile) then
    DeleteFileUTF8(SessionTempFile);
  TempFile := '';
  PlayFile := '';
end;

procedure TAudioFrm.InitializeTemporaryWave;
var
  SessionGuid: TGUID;
begin
  // An empty name makes the decoder refuse the conversion.
  SessionTempFile := '';
  if CreateGUID(SessionGuid) <> 0 then
  begin
    MessageDlg('AudioMeter',
      'Warning: unable to generate the temporary WAV name. Files that require conversion cannot be analyzed.',
      mtWarning, [mbOk], '');
    Exit;
  end;
  SessionTempFile := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    'audiometer_' + Copy(GUIDToString(SessionGuid), 2, 36) + '.wav';
end;

procedure TAudioFrm.LocateFFmpegTools;
var
  Missing: string;
begin
  Missing := Decoder.LocateFFmpegTools(FFmpegExecutable, FFprobeExecutable);
  if Missing <> '' then
  begin
    {$IFDEF MSWINDOWS}
    MessageDlg('AudioMeter', Format(
      'Warning: required audio tools not found next to the AudioMeter executable: %s.' + LineEnding +
      'Files that require conversion cannot be analyzed until the missing tools are installed.',
      [Missing]), mtWarning, [mbOk], '');
    {$ELSE}
    MessageDlg('AudioMeter', Format(
      'Warning: required audio tools not found in the system PATH: %s.' + LineEnding +
      'Files that require conversion cannot be analyzed until the missing tools are installed.',
      [Missing]), mtWarning, [mbOk], '');
    {$ENDIF}
  end;
end;

// Button Events

procedure TAudioFrm.OpenFileBtnClick(sender: tobject);
begin
  if Closing then Exit;
  FileDialog.Filter := OpenDialogFileFilter;
  if not FileDialog.Execute then Exit;

  if IsFileSupported(ExtractFileExt(FileDialog.FileName)) then
    AnalyzeFiles([FileDialog.FileName], ChangeFileExt(FileDialog.FileName, '.md'))
  else
  begin
    StopPlayback;
    ClearTrackList;
    FinishBatch(Format('Unsupported file format: "%s"', [FileDialog.FileName]));
  end;
end;

// Same order as TTrackList.Sort.
function CompareFileNames(AList: TStringList; AIndex1, AIndex2: longint): longint;
begin
  Result := AnsiCompareFileName(AList[AIndex1], AList[AIndex2]);
end;

procedure TAudioFrm.OpenFolderBtnClick(Sender: TObject);
var
  Err:   longint;
  Path:  string;
  SR:    TSearchRec;
  Files: TStringList;
begin
  if Closing then Exit;
  if not DirDialog.Execute then Exit;

  Path := IncludeTrailingPathDelimiter(DirDialog.FileName);
  Files := TStringList.Create;
  try
    Err := SysUtils.FindFirst(Path + '*', faAnyfile, SR);
    while Err = 0 do
    begin
      if (SR.Attr and faDirectory = 0) and IsFileSupported(ExtractFileExt(SR.Name)) then
        Files.Add(Path + SR.Name);
      Err := FindNext(SR);
    end;
    SysUtils.FindClose(SR);
    Files.CustomSort(@CompareFileNames);
    AnalyzeFiles(Files.ToStringArray, Path +
      ExtractFileName(ExcludeTrailingPathDelimiter(DirDialog.FileName)) + '.md');
  finally
    Files.Free;
  end;
end;

procedure TAudioFrm.ReportBtnClick(Sender: TObject);
begin
  if not ReportBtn.Enabled then Exit;
  ReportForm.SaveDialog.InitialDir := ExtractFileDir (TrackFile);
  ReportForm.SaveDialog.FileName   := ExtractFileName(TrackFile);
  ReportForm.ShowModal;
end;

procedure TAudioFrm.PlayBtnClick(Sender: TObject);
begin
  if not PlayBtn.Enabled then Exit;
  StopPlayback;
  PlaySound.PlayStyle := psAsync;
  PlaySound.SoundFile := PlayFile;
  try
    PlaySound.Execute;
  except
    on E: Exception do
    begin
      MessageDlg('AudioMeter', 'Unable to play the track: ' + E.Message,
        mtError, [mbOk], '');
      Exit;
    end;
  end;
  PlayStart := GetTickCount64;
  PlayTimer.Enabled := True;
end;

procedure TAudioFrm.PlayTimerStartTimer(Sender: TObject);
begin
  ShortTermLoudnessValue.Font.Color := Theme.ChannelRight;
  MomentaryLoudnessValue.Font.Color := Theme.ChannelLeft;
  UpdateControls;
end;

procedure TAudioFrm.PlayTimerStopTimer(Sender: TObject);
begin
  ShortTermLoudnessValue.Font.Color := Theme.TextSecondary;
  MomentaryLoudnessValue.Font.Color := Theme.TextSecondary;

  ShortTermLoudnessValue.Caption := '-';
  MomentaryLoudnessValue.Caption := '-';
  UpdateControls;
end;

procedure TAudioFrm.PlayTimerTimer(Sender: TObject);
var
  Track: TTrack;
  PlayTime: QWord;
begin
  if (ShownIndex < 0) or (ShownIndex >= TrackList.Count) then
  begin
    PlayTimer.Enabled := False;
    Exit;
  end;
  Track := TrackList[ShownIndex];
  PlayTime := GetTickCount64 - PlayStart;
  if (PlayTime > High(longint)) or (PlayTime >= Track.DurationSeconds * 1000) then
  begin
    PlayTimer.Enabled := False;
    Exit;
  end;
  ShortTermLoudnessValue.Caption := Format('%0.2f', [Track.Loudness.ShortTermLoudness(PlayTime)]);
  MomentaryLoudnessValue.Caption := Format('%0.2f', [Track.Loudness.MomentaryLoudness(PlayTime)]);
end;

procedure TAudioFrm.StopBtnClick(Sender: TObject);
begin
  StopPlayback;
end;

procedure TAudioFrm.MenuItemClick(Sender: TObject);
begin
  TMenuItem(Sender).Checked := not TMenuItem(Sender).Checked;
  UpdateViewTabs;
end;

procedure TAudioFrm.MenuItem1Click(Sender: TObject);
begin
  DynamicRangeItem.Checked := False;
  LoudnessItem    .Checked := False;
  WaveFormItem    .Checked := False;
  FreqSpectrumItem.Checked := False;
  SpectrogramItem .Checked := False;
  UpdateViewTabs;
end;

procedure TAudioFrm.ShowAlltemClick(Sender: TObject);
begin
  DynamicRangeItem.Checked := True;
  LoudnessItem    .Checked := True;
  WaveFormItem    .Checked := True;
  FreqSpectrumItem.Checked := True;
  SpectrogramItem .Checked := True;
  UpdateViewTabs;
end;

procedure TAudioFrm.LayoutPlots;
var
  Kind: TScreenDrawerMode;
  Bounds: TRect;
  I, Count, ChannelHeight, Gap: Integer;
begin
  if not Assigned(PlotData) then Exit;
  for Kind := Low(Kind) to High(Kind) do
    if (Kind <> smWaveForm) and Assigned(Plots[Kind]) then
    begin
      Plots[Kind].Visible := Kind in LastMode;
      if Plots[Kind].Visible then
      begin
        Bounds := DashboardChartBounds(LastMode, ScreenPanel.ClientWidth,
          ScreenPanel.ClientHeight, Kind, DashboardGap);
        Plots[Kind].SetBounds(Bounds.Left, Bounds.Top,
          Max(1, Bounds.Width), Max(1, Bounds.Height));
      end;
    end;
  Count := Max(1, PlotData.ChannelCount);
  Bounds := DashboardChartBounds(LastMode, ScreenPanel.ClientWidth,
    ScreenPanel.ClientHeight, smWaveForm, DashboardGap);
  WavePanel.Visible := smWaveForm in LastMode;
  WavePanel.SetBounds(Bounds.Left, Bounds.Top, Max(1, Bounds.Width), Max(1, Bounds.Height));
  Gap := DashboardGap;
  { Channel cards share the panel height (no scrolling), separated by Gap. }
  ChannelHeight := Max(1, (WavePanel.ClientHeight - (Count - 1) * Gap) div Count);
  for I := 0 to High(WavePlots) do
  begin
    WavePlots[I].Visible := (smWaveForm in LastMode) and (I < Count);
    if WavePlots[I].Visible then
      WavePlots[I].SetBounds(0, I * (ChannelHeight + Gap),
        Max(1, WavePanel.ClientWidth), ChannelHeight);
  end;
end;

{ Fewer ticks on small plots, so that their labels never overlap. }
procedure TAudioFrm.PlotResize(Sender: TObject);
var
  Plot: TBGRAPlotter;
  Area: TBGRAPlotPixelRect;
  TextHeight: Integer;
begin
  Plot := Sender as TBGRAPlotter;
  if (Plot.Width <= 1) or (Plot.Height <= 1) then Exit;
  Area := Plot.GetTransform.PixelRect;
  TextHeight := Pt(PlotFontSize * 1.25);
  Plot.PrimaryAxes.Y.Ticks.Count :=
    EnsureRange(Trunc((Area.Bottom - Area.Top) / (1.5 * TextHeight)), 2, 6);
  Plot.PrimaryAxes.X.Ticks.Count :=
    EnsureRange(Trunc((Area.Right - Area.Left) / (5 * TextHeight)), 2, 6);
end;

procedure TAudioFrm.RefreshPlots;
var
  Kind: TScreenDrawerMode;
  I, Count: Integer;
begin
  if not Assigned(PlotData) then Exit;
  { The stereo pair is streamed from the LFM and retains designer settings.
    Only additional multichannel plotters are created/freed at runtime. }
  Count := Max(2, PlotData.ChannelCount);
  for I := High(WavePlots) downto Count do WavePlots[I].Free;
  I := Length(WavePlots);
  SetLength(WavePlots, Count);
  while I < Count do
  begin
    WavePlots[I] := TBGRAPlotter.Create(Self);
    WavePlots[I].Name := 'WaveChannelPlot' + IntToStr(I + 1);
    WavePlots[I].Parent := WavePanel;
    WavePlots[I].PopupMenu := Popup;
    WavePlots[I].OnDrawPlot := @DrawPlot;
    WavePlots[I].OnResize := @PlotResize;
    Inc(I);
  end;
  for I := 0 to High(WavePlots) do
    PlotData.Configure(WavePlots[I], smWaveForm, I);
  for Kind := Low(Kind) to High(Kind) do
    if (Kind <> smWaveForm) and Assigned(Plots[Kind]) then
      PlotData.Configure(Plots[Kind], Kind);
  LayoutPlots;
end;

procedure TAudioFrm.ScreenTimerTimer(Sender: TObject);
var
  i: longint;
  Track: TTrack;
  Mode: TScreenDrawerModes;
begin
  if Closing then Exit;
  UpdateDashboardStatus;
  if not MetricsReady then
  begin
    // Do not resize autosized child panels while the widgetset realizes them.
    MetricsReady := True;
    LayoutDashboard;
  end;

  Mode := [];
  if DynamicRangeItem.Checked then Include(Mode, smDynamicRange);
  if LoudnessItem    .Checked then Include(Mode, smLoudness    );
  if WaveFormItem    .Checked then Include(Mode, smWaveForm    );
  if FreqSpectrumItem.Checked then Include(Mode, smFreqSpectrum);
  if SpectrogramItem .Checked then Include(Mode, smSpectrogram );
  if LastMode <> Mode then
  begin
    LastMode := Mode;
    LayoutPlots;
  end;
  if ShownIndex <> CompletedIndex then
    IsNeededUpdateScreens := True;

  if RequestedTheme <> ThemeKind then
  begin
    SelectTheme(RequestedTheme);
    RefreshTheme;
  end;

  if ShownIndex <> CompletedIndex then
  begin
    ShownIndex := CompletedIndex;
    // Only the shown track needs its samples for the charts.
    for i := ShownIndex - 1 downto 0 do
      TrackList[i].ClearChannels;
    ShowTrackInfo(TrackList[ShownIndex]);
    UpdateControls;
  end;

  if IsNeededUpdateScreens then
  begin
    IsNeededUpdateScreens := False;
    Track := nil;
    if (ShownIndex >= 0) and (ShownIndex < TrackList.Count) then
      Track := TrackList[ShownIndex];
    try
      PlotData.Load(Track);
      RefreshPlots;
      ScreenPanel.Hint := '';
      ScreenPanel.ShowHint := False;
    except
      on E: Exception do
      begin
        PlotData.Load(nil);
        RefreshPlots;
        ScreenPanel.Hint := 'Unable to render: ' + E.Message;
        ScreenPanel.ShowHint := True;
      end;
    end;
  end;
end;

procedure TAudioFrm.ClearData;
begin
  TruePeakLabel  .Font.Color := Theme.TextSecondary;
  TPLLeftValue   .Font.Color := Theme.TextSecondary;
  TPLRightValue  .Font.Color := Theme.TextSecondary;
  PLLeftValue    .Font.Color := Theme.TextSecondary;
  PLRightValue   .Font.Color := Theme.TextSecondary;

  RMSLeftValue   .Font.Color := Theme.TextSecondary;
  RMSRightValue  .Font.Color := Theme.TextSecondary;
  CRestLeftValue .Font.Color := Theme.TextSecondary;
  CRestRightValue.Font.Color := Theme.TextSecondary;

  MomentaryLoudnessValue  .Font.Color := Theme.TextSecondary;
  ShortTermLoudnessValue  .Font.Color := Theme.TextSecondary;
  IntegratedLoudnessValue .Font.Color := Theme.TextSecondary;
  RangeLoudnessValue      .Font.Color := Theme.TextSecondary;
  PeakToLoudnessRatioValue.Font.Color := Theme.TextSecondary;
  DRValue                 .Font.Color := Theme.TextSecondary;
  DRLabel                 .Font.Color := Theme.TextSecondary;

  TPLLeftValue   .Caption := '-';
  TPLRightValue  .Caption := '-';
  PLLeftValue    .Caption := '-';
  PLRightValue   .Caption := '-';

  RMSLeftValue   .Caption := '-';
  RMSRightValue  .Caption := '-';
  CRestLeftValue .Caption := '-';
  CRestRightValue.Caption := '-';

  MomentaryLoudnessValue  .Caption := '-';
  ShortTermLoudnessValue  .Caption := '-';
  IntegratedLoudnessValue .Caption := '-';
  RangeLoudnessValue      .Caption := '-';
  PeakToLoudnessRatioValue.Caption := '-';
  DRValue                 .Caption := '--';
end;

procedure TAudioFrm.ShowTrackInfo(ATrack: TTrack);
begin
  ClearData;
  UpdateTitle;
  if Assigned(ATrack) then
  begin
    TruePeakLabel.Font.Color := Theme.TextSecondary;
    if ATrack.ChannelCount > 0 then if ATrack.Loudness.TruePeak(0) <= 0.0 then TPLLeftValue.Font.Color := Theme.Success;
    if ATrack.ChannelCount > 0 then if ATrack.Loudness.TruePeak(0) > 0.0 then TPLLeftValue.Font.Color := Theme.Warning;
    if ATrack.ChannelCount > 0 then if ATrack.Loudness.TruePeak(0) > 0.5 then TPLLeftValue.Font.Color := Theme.Danger;

    if ATrack.ChannelCount > 1 then if ATrack.Loudness.TruePeak(1) <= 0.0 then TPLRightValue.Font.Color := Theme.Success;
    if ATrack.ChannelCount > 1 then if ATrack.Loudness.TruePeak(1) > 0.0 then TPLRightValue.Font.Color := Theme.Warning;
    if ATrack.ChannelCount > 1 then if ATrack.Loudness.TruePeak(1) > 0.5 then TPLRightValue.Font.Color := Theme.Danger;

    if ATrack.ChannelCount > 0 then PLleftvalue.Font.Color := Theme.TextPrimary;
    if ATrack.ChannelCount > 1 then PLRightvalue.Font.Color := Theme.TextPrimary;
    if ATrack.ChannelCount > 0 then Rmsleftvalue.Font.Color := Theme.TextPrimary;
    if ATrack.ChannelCount > 1 then RmsRightvalue.Font.Color := Theme.TextPrimary;
    if ATrack.ChannelCount > 0 then CRestleftvalue.Font.Color := Theme.TextPrimary;
    if ATrack.ChannelCount > 1 then CRestRightvalue.Font.Color := Theme.TextPrimary;

    if ATrack.ChannelCount > 0 then IntegratedLoudnessValue.Font.Color := Theme.TextPrimary;
    if ATrack.ChannelCount > 0 then RangeLoudnessValue.Font.Color := Theme.TextPrimary;
    if ATrack.ChannelCount > 0 then PeakToLoudnessRatioValue.Font.Color := Theme.TextPrimary;

    if ATrack.ChannelCount > 0 then plleftvalue .Caption := Format('%0.2f', [ATrack.Loudness.Peak(0)]);
    if ATrack.ChannelCount > 1 then plrightvalue.Caption := Format('%0.2f', [ATrack.Loudness.Peak(1)]);

    if ATrack.ChannelCount > 0 then TPLLeftValue   .Caption := Format('%0.2f', [ATrack.Loudness.TruePeak(0)]);
    if ATrack.ChannelCount > 1 then TPLRightValue  .Caption := Format('%0.2f', [ATrack.Loudness.TruePeak(1)]);
    if ATrack.ChannelCount > 0 then rmsleftvalue   .Caption := Format('%0.2f', [ATrack.Loudness.Rms(0)]);
    if ATrack.ChannelCount > 1 then rmsrightvalue  .Caption := Format('%0.2f', [ATrack.Loudness.Rms(1)]);
    if ATrack.ChannelCount > 0 then crestleftvalue .Caption := Format('%0.2f', [ATrack.Loudness.CrestFactor(0)]);
    if ATrack.ChannelCount > 1 then crestrightvalue.Caption := Format('%0.2f', [ATrack.Loudness.CrestFactor(1)]);

    if ATrack.ChannelCount > 0 then IntegratedLoudnessValue .Caption := Format('%0.1f', [ATrack.Loudness.IntegratedLoudness]);
    if ATrack.ChannelCount > 0 then RangeLoudnessValue      .Caption := Format('%0.1f', [ATrack.Loudness.LoudnessRange]);
    if ATrack.ChannelCount > 0 then PeakToLoudnessRatioValue.Caption := Format('%0.1f', [ATrack.Loudness.PeakToLoudnessRatio]);

    DRValue.Caption := '--';
    DRValue.Font.Color := Theme.TextPrimary;
    DRLabel.Font.Color := Theme.TextSecondary;
    if not IsInfinite(ATrack.DRMeter.DR) and not IsNan(ATrack.DRMeter.DR)
      and (ATrack.DRMeter.DR >= 0) then
    begin
      DRValue.Caption := Format('%2.0f', [ATrack.DRMeter.DR]);
      // Keep rating thresholds based on the displayed (rounded) DR value.
      if StrToIntDef(Trim(DRValue.Caption), 0) < 8 then
        DRValue.Font.Color := Theme.Danger
      else if StrToIntDef(Trim(DRValue.Caption), 0) < 11 then
        DRValue.Font.Color := Theme.Warning
      else
        DRValue.Font.Color := Theme.Accent;
    end;
  end;
end;

procedure TAudioFrm.UpdateTitle;
var
  Title: string;
  N: SizeInt;
begin
  if BatchError <> '' then
  begin
    // The title holds one line, the hint and the dialog the whole message.
    Title := BatchError;
    N := Pos(#10, Title);
    if N > 0 then Title := TrimRight(Copy(Title, 1, N - 1));
    TrackFileName.Font.Color := Theme.Danger;
    TrackFileName.Hint := BatchError;
  end else
  if (ShownIndex >= 0) and (ShownIndex < TrackList.Count) then
  begin
    Title := ExtractFileName(TrackList[ShownIndex].Filename);
    TrackFileName.Font.Color := Theme.TextPrimary;
    TrackFileName.Hint := TrackList[ShownIndex].Filename;
  end else
  begin
    Title := 'AudioMeter';
    TrackFileName.Font.Color := Theme.TextPrimary;
    TrackFileName.Hint := '';
  end;
  TrackFileName.ShowHint := TrackFileName.Hint <> '';
  SetTrackTitle(Title);
end;

procedure TAudioFrm.SetTrackTitle(const ATitle: string);
begin
  FullTrackTitle := ATitle;
  FitTrackTitle;
end;

procedure TAudioFrm.FitTrackTitle;
var
  DisplayTitle: string;
  N, Available: integer;
begin
  Available := Max(0, TrackFileName.Width);
  Canvas.Font.Assign(TrackFileName.Font);
  DisplayTitle := FullTrackTitle;
  N := UTF8Length(DisplayTitle);
  while (N > 0) and (Canvas.TextWidth(DisplayTitle) > Available) do
  begin
    Dec(N);
    DisplayTitle := UTF8Copy(FullTrackTitle, 1, N) + '...';
  end;
  if Canvas.TextWidth(DisplayTitle) > Available then DisplayTitle := '';
  TrackFileName.Caption := DisplayTitle;
end;

procedure TAudioFrm.DrawPlot(Sender: TObject; ACanvas: TBGRAPlotCanvas);
var
  Kind: TScreenDrawerMode;
  I: Integer;
begin
  if Closing or not Assigned(PlotData) then Exit;
  for I := 0 to High(WavePlots) do
    if Sender = WavePlots[I] then
    begin
      PlotData.Draw(ACanvas, smWaveForm, I);
      Exit;
    end;
  for Kind := Low(Kind) to High(Kind) do
    if (Kind <> smWaveForm) and (Sender = Plots[Kind]) then
    begin
      PlotData.Draw(ACanvas, Kind);
      Exit;
    end;
end;

end.
