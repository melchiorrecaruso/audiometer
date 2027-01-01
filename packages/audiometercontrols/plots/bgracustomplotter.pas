// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRACustomPlotter;

{$mode objfpc}{$H+}

interface

uses Classes, Graphics, Types, BGRABitmap, BGRABitmapTypes, BGRAPlotTypes,
  BGRAPlotCanvas, BGRACustomPlot, BGRAPlotAxis, BGRAPlotGrid, BGRAPlotShapes,
  BGRAPlotView, BCColors, BCTypes;

const
  { Default length of the tick marks, in pixels at 96 DPI. }
  DefaultTickLength = 4;

type
  { Axis caption: bottom-to-top or horizontal. }
  TBGRAPlotCaptionOrientation = (pcoVertical, pcoHorizontal);

  TBGRAPlotVisualAxisTitle = class(TBGRAPlotAxisTitle)
  private
    FOrientation: TBGRAPlotCaptionOrientation;
    procedure SetOrientation(V: TBGRAPlotCaptionOrientation);
  public
    procedure Assign(Source: TPersistent); override;
  published
    property Orientation: TBGRAPlotCaptionOrientation
      read FOrientation write SetOrientation default pcoVertical;
  end;

  TBGRAPlotXAxisTitle = class(TBGRAPlotVisualAxisTitle)
  private
    FAlignment: TAlignment;
    procedure SetAlignment(V: TAlignment);
  public
    constructor Create; override;
    procedure Assign(Source: TPersistent); override;
  published
    property Alignment: TAlignment read FAlignment write SetAlignment default taCenter;
    property Orientation default pcoHorizontal;
  end;

  TBGRAPlotYAxisTitle = class(TBGRAPlotVisualAxisTitle)
  private
    FAlignment: TTextLayout;
    procedure SetAlignment(V: TTextLayout);
  public
    constructor Create; override;
    procedure Assign(Source: TPersistent); override;
  published
    property Alignment: TTextLayout read FAlignment write SetAlignment default tlCenter;
  end;

  { Axis line and tick marks. Color with alpha; clDefault: the color of the
    axis font. Width and TickLength in pixels at 96 DPI; the drawn width is
    rounded to whole pixels, so that lines and corners stay sharp. }
  TBGRAPlotAxisLine = class(TPersistent)
  private
    FColor: TBCColor;
    FWidth, FTickLength: single;
    FStyle: TPenStyle;
    FOnChange: TNotifyEvent;
    procedure SetColor(V: TBCColor);
    procedure SetWidth(V: single);
    procedure SetTickLength(V: single);
    procedure SetStyle(V: TPenStyle);
    procedure Changed(Sender: TObject);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Color: TBCColor read FColor write SetColor;
    property Width: single read FWidth write SetWidth default 1;
    property Style: TPenStyle read FStyle write SetStyle default psSolid;
    { Length of all tick marks, including endpoint ticks, in pixels at
      96 DPI outside the plot area; 0: none. }
    property TickLength: single read FTickLength write SetTickLength default
      DefaultTickLength;
  end;

  { Axis of the plotter. Everything about one axis is here: visibility,
    scale and orientation (stored in the Viewport, which keeps the visible
    range), ticks, constraints, caption and grid visibility. Shared styling belongs to the axis pair. The visual
    extension lives in the LCL layer: BGRAPlotAxis stays graphics-free. }
  TBGRAPlotVisualAxis = class(TBGRAPlotAxis)
  private
    FView: TBGRAPlotView;
    FViewAxis: TBGRAPlotViewAxis;
    FGridVisible, FMinorGridVisible: boolean;
    function GetScale: TBGRAPlotScaleKind;
    procedure SetScale(V: TBGRAPlotScaleKind);
    function GetInverted: boolean;
    procedure SetInverted(V: boolean);
    procedure SetGridVisible(V: boolean);
    procedure SetMinorGridVisible(V: boolean);
  protected
    class function TitleClass: TBGRAPlotAxisTitleClass; override;
    function GetVisualTitle: TBGRAPlotVisualAxisTitle;
    procedure SetVisualTitle(V: TBGRAPlotVisualAxisTitle);
  public
    { AView stores Scale and Inverted for AViewAxis. }
    constructor Create(AView: TBGRAPlotView; AViewAxis: TBGRAPlotViewAxis); virtual;
    { Scale and Inverted are not copied: they belong to the Viewport. }
    procedure Assign(Source: TPersistent); override;
    property ViewAxis: TBGRAPlotViewAxis read FViewAxis;
    { Published with the class of each axis. }
    property Title: TBGRAPlotVisualAxisTitle read GetVisualTitle write SetVisualTitle;
  published
    { psCustom also needs Viewport.SetCustomScale (not streamed). All scales
      but psLinear need positive values. }
    property Scale: TBGRAPlotScaleKind read GetScale write SetScale default psLinear;
    { X grows from right to left, Y from top to bottom (e.g. depth). }
    property Inverted: boolean read GetInverted write SetInverted default False;
    { Vertical grid lines for X, horizontal for Y. }
    property GridVisible: boolean read FGridVisible write SetGridVisible default True;
    property MinorGridVisible: boolean read FMinorGridVisible
      write SetMinorGridVisible default False;
  end;

  { Bottom axis. Align the caption along its row. }
  TBGRAPlotXAxis = class(TBGRAPlotVisualAxis)
  private
    function GetXTitle: TBGRAPlotXAxisTitle;
    procedure SetXTitle(V: TBGRAPlotXAxisTitle);
  protected
    class function TitleClass: TBGRAPlotAxisTitleClass; override;
  published
    property Title: TBGRAPlotXAxisTitle read GetXTitle write SetXTitle;
  end;

  { Left axis. Align the caption along its column. }
  TBGRAPlotYAxis = class(TBGRAPlotVisualAxis)
  private
    function GetYTitle: TBGRAPlotYAxisTitle;
    procedure SetYTitle(V: TBGRAPlotYAxisTitle);
  protected
    class function TitleClass: TBGRAPlotAxisTitleClass; override;
  published
    property Title: TBGRAPlotYAxisTitle read GetYTitle write SetYTitle;
  end;

  { Secondary Y axis, on the right of the plot area; hidden by default, as
    its grid. Range: Viewport.Y2Min..Y2Max. }
  TBGRAPlotY2Axis = class(TBGRAPlotYAxis)
  public
    constructor Create(AView: TBGRAPlotView; AViewAxis: TBGRAPlotViewAxis); override;
  published
    property Visible default False;
    property GridVisible default False;
  end;

  { Secondary X axis, above the plot area; hidden by default, as its grid.
    Range: Viewport.X2Min..X2Max. }
  TBGRAPlotX2Axis = class(TBGRAPlotXAxis)
  public
    constructor Create(AView: TBGRAPlotView; AViewAxis: TBGRAPlotViewAxis); override;
  published
    property Visible default False;
    property GridVisible default False;
  end;

  { Title of the plot, in the top row: text, position and font. }
  TBGRAPlotTitle = class(TPersistent)
  private
    FText: string;
    FAlignment: TAlignment;
    FFontLink: TBGRAPlotFontLink;
    FOnChange: TNotifyEvent;
    procedure SetText(const V: string);
    procedure SetAlignment(V: TAlignment);
    function GetFont: TFont;
    procedure SetFont(V: TFont);
    function GetParentFont: boolean;
    procedure SetParentFont(V: boolean);
    function FontStored: boolean;
    procedure SubChanged(Sender: TObject);
    procedure Changed;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    property FontLink: TBGRAPlotFontLink read FFontLink;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Text: string read FText write SetText;
    { In the top row: at either control edge or centered on the plot area. }
    property Alignment: TAlignment read FAlignment write SetAlignment default taCenter;
    property Font: TFont read GetFont write SetFont stored FontStored;
    property ParentFont: boolean read GetParentFont write SetParentFont default True;
  end;

  { Legend: the shapes with a LegendText, in collection order, in a box
    inside the plot area. Colors with alpha; clDefault: background from the
    plot color, border from the font color. }
  TBGRAPlotLegend = class(TPersistent)
  private
    FVisible: boolean;
    FPosition: TBCAlignment;
    FFontLink: TBGRAPlotFontLink;
    FColors: array[0..1] of TBCColor; // background, border
    FOnChange: TNotifyEvent;
    procedure SetVisible(V: boolean);
    procedure SetPosition(V: TBCAlignment);
    function GetFont: TFont;
    procedure SetFont(V: TFont);
    function GetParentFont: boolean;
    procedure SetParentFont(V: boolean);
    function FontStored: boolean;
    function GetColor(Index: integer): TBCColor;
    procedure SetColor(Index: integer; V: TBCColor);
    procedure SubChanged(Sender: TObject);
    procedure Changed;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    property FontLink: TBGRAPlotFontLink read FFontLink;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Visible: boolean read FVisible write SetVisible default True;
    { Corner, side or center of the plot area. }
    property Position: TBCAlignment read FPosition write SetPosition default bcaRightTop;
    property Color: TBCColor index 0 read GetColor write SetColor;
    property BorderColor: TBCColor index 1 read GetColor write SetColor;
    property Font: TFont read GetFont write SetFont stored FontStored;
    property ParentFont: boolean read GetParentFont write SetParentFont default True;
  end;

  { Style owned once per X/Y pair. }
  TBGRAPlotAxesStyle = class(TPersistent)
  private
    FFontLink: TBGRAPlotFontLink;
    FLine: TBGRAPlotAxisLine;
    FGrid: TBGRAPlotGrid;
    FTitleColor: TBCColor;
    function GetFont: TFont;
    procedure SetFont(V: TFont);
    function GetParentFont: boolean;
    procedure SetParentFont(V: boolean);
    function FontStored: boolean;
    procedure SetLine(V: TBGRAPlotAxisLine);
    procedure SetGrid(V: TBGRAPlotGrid);
    procedure SetTitleColor(V: TBCColor);
  public
    constructor Create(AChanged: TNotifyEvent);
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
  published
    property Font: TFont read GetFont write SetFont stored FontStored;
    property ParentFont: boolean read GetParentFont write SetParentFont default True;
    property Line: TBGRAPlotAxisLine read FLine write SetLine;
    property Grid: TBGRAPlotGrid read FGrid write SetGrid;
    property TitleColor: TBCColor read FTitleColor write SetTitleColor;
  end;

  { One X/Y pair in the inspector. The plotter owns the axes. }
  generic TBGRAPlotAxisPair<TX: TBGRAPlotVisualAxis;
    TY: TBGRAPlotVisualAxis> = class(TBGRAPlotAxesStyle)
  private
    FX: TX;
    FY: TY;
    procedure SetX(V: TX);
    procedure SetY(V: TY);
  public
    constructor Create(AX: TX; AY: TY; AChanged: TNotifyEvent);
    procedure Assign(Source: TPersistent); override;
  published
    property X: TX read FX write SetX;
    property Y: TY read FY write SetY;
  end;

  TBGRAPlotPrimaryAxes = specialize TBGRAPlotAxisPair<TBGRAPlotXAxis, TBGRAPlotYAxis>;
  TBGRAPlotSecondaryAxes = specialize TBGRAPlotAxisPair<TBGRAPlotX2Axis, TBGRAPlotY2Axis>;

  TCustomBGRAPlotter = class(TCustomBGRAPlot)
  private
    FPrimaryAxes: TBGRAPlotPrimaryAxes;
    FSecondaryAxes: TBGRAPlotSecondaryAxes;
    FAxisX: TBGRAPlotXAxis;
    FAxisX2: TBGRAPlotX2Axis;
    FAxisY: TBGRAPlotYAxis;
    FAxisY2: TBGRAPlotY2Axis;
    FTitle: TBGRAPlotTitle;
    FLegend: TBGRAPlotLegend;
    FPlotColor: TBCColor;
    FPlotMargin: longint;
    FMeasure: TBGRABitmap;
    procedure SetPrimaryAxes(V: TBGRAPlotPrimaryAxes);
    procedure SetSecondaryAxes(V: TBGRAPlotSecondaryAxes);
    procedure SetPlotColor(V: TBCColor);
    procedure SetPlotMargin(M: longint);
    function AxisStyle(Axis: TBGRAPlotVisualAxis): TBGRAPlotAxesStyle;
    { Space perpendicular to the axis, including the caption margin. }
    function CaptionExtent(Axis: TBGRAPlotVisualAxis; AScale: double): integer;
    { Length of the tick marks of Axis in pixels. }
    function TickPixels(Axis: TBGRAPlotVisualAxis; AScale: double): integer;
    function LinePixels(Axis: TBGRAPlotVisualAxis; AScale: double): integer;
    { Height of the title row (0 when empty). }
    function TitleRowHeight(AScale: double): integer;
    function TitleClearsAxes(TextWidth, AWidth, BorderPx, PlotLeft, PlotRight: double): boolean;
    procedure SetTitle(V: TBGRAPlotTitle);
    procedure SetLegend(V: TBGRAPlotLegend);
  protected
    { Bitmap owns its font renderer. Override to select e.g. a bundled FreeType
      renderer consistently for both measurement and final text rendering. }
    procedure PrepareText(B: TBGRABitmap; AFont: TFont; AScale: double); virtual;
    function CalculatePlotRect(AWidth, AHeight: integer; AScale: double): TRect;
      override;
    procedure DrawBackground(ACanvas: TBGRAPlotCanvas); override;
    procedure DrawDecorations(B: TBGRABitmap); override;
    procedure DrawForeground(ACanvas: TBGRAPlotCanvas); override;
    procedure ConstrainNavigation(var XMin, YMin, XSpan, YSpan: double); override;
    { "Block: 15   dBFS: -21.3": axis titles, values with the axis format;
      the Y part uses the axis of the value. }
    function ValueText(const P: TBGRAPlotPoint; AXAxis: TBGRAPlotXAxisKind;
      AYAxis: TBGRAPlotYAxisKind): string; override;
    procedure FontChanged(Sender: TObject); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Shapes owns the returned items and streams them with the control.
      AYAxis, AXAxis: axes of the points. }
    function AddPolyline(const Points: array of TBGRAPlotPoint;
      AYAxis: TBGRAPlotYAxisKind = yaPrimary;
      AXAxis: TBGRAPlotXAxisKind = xaPrimary): TBGRAPlotShape;
    function AddPolygon(const Points: array of TBGRAPlotPoint;
      AYAxis: TBGRAPlotYAxisKind = yaPrimary;
      AXAxis: TBGRAPlotXAxisKind = xaPrimary): TBGRAPlotShape;
    { Nonfinite points break the trace. Single-point runs become point shapes.
      Returns the number of shapes added; style them through Shapes afterwards. }
    function AddPolylineGaps(const Points: array of TBGRAPlotPoint;
      AYAxis: TBGRAPlotYAxisKind = yaPrimary;
      AXAxis: TBGRAPlotXAxisKind = xaPrimary): integer;
    function AddLabel(X, Y: double; const AText: string; OffsetX: single = 0;
      OffsetY: single = 0; Alignment: TAlignment = taLeftJustify;
      Layout: TTextLayout = tlTop): TBGRAPlotShape;
    function AddDotLabel(X, Y: double; const AText: string;
      Radius: single = 5; OffsetX: single = 10; OffsetY: single = 0;
      Alignment: TAlignment = taLeftJustify;
      Layout: TTextLayout = tlCenter): TBGRAPlotShape;
    { Exact fit on the shapes, without margins: each axis on the shapes that
      use it. The enabled axis constraints replace the data
      bounds. Call SetHomeView to make it the home view. }
    procedure AutoScale;
  protected
    { See TCustomBGRAPlot: published by the descendants. }
    property PrimaryAxes: TBGRAPlotPrimaryAxes read FPrimaryAxes write SetPrimaryAxes;
    property SecondaryAxes: TBGRAPlotSecondaryAxes read FSecondaryAxes write SetSecondaryAxes;
    property Title: TBGRAPlotTitle read FTitle write SetTitle;
    property Legend: TBGRAPlotLegend read FLegend write SetLegend;
    { Plot area background with alpha; clDefault or alpha 0: not filled. }
    property PlotColor: TBCColor read FPlotColor write SetPlotColor;
    property PlotMargin: longint read FPlotMargin write SetPlotMargin default 2;
  end;


implementation

uses SysUtils, Math, BGRAPlotTransform;

function PlotHAlign(A: TBCAlignment): TAlignment;
begin
  case A of
    bcaLeftTop, bcaLeftCenter, bcaLeftBottom: Result := taLeftJustify;
    bcaRightTop, bcaRightCenter, bcaRightBottom: Result := taRightJustify;
  else
    Result := taCenter;
  end;
end;

function PlotVLayout(A: TBCAlignment): TTextLayout;
begin
  case A of
    bcaLeftTop, bcaCenterTop, bcaRightTop: Result := tlTop;
    bcaLeftBottom, bcaCenterBottom, bcaRightBottom: Result := tlBottom;
    else
      Result := tlCenter;
  end;
end;

{ Outer edges of the pixels of the plot area (pixel centers at integer
  coordinates): the outline along which the axis lines are drawn. }
procedure PlotAreaEdges(const R: TBGRAPlotPixelRect; out EL, ER, ET, EB: single);
var
  P: TRect;
begin
  P := PlotAreaPixels(R);
  EL := P.Left - 0.5;
  ER := P.Right - 0.5;
  ET := P.Top - 0.5;
  EB := P.Bottom - 0.5;
end;

{ Position of a line of width W at Pos, kept inside Lo..Hi (edges). }
function KeepInside(Pos, W, Lo, Hi: single): single;
begin
  Result := Max(Lo + W / 2, Min(Hi - W / 2, Pos));
end;

{ TBGRAPlotVisualAxisTitle }

procedure TBGRAPlotVisualAxisTitle.Assign(Source: TPersistent);
begin
  if Source is TBGRAPlotVisualAxisTitle then
    FOrientation := TBGRAPlotVisualAxisTitle(Source).Orientation;
  inherited Assign(Source);
end;

constructor TBGRAPlotXAxisTitle.Create;
begin
  inherited Create;
  Orientation := pcoHorizontal;
  FAlignment := taCenter;
end;

procedure TBGRAPlotXAxisTitle.Assign(Source: TPersistent);
begin
  if Source is TBGRAPlotXAxisTitle then
    FAlignment := TBGRAPlotXAxisTitle(Source).Alignment;
  inherited Assign(Source);
end;

procedure TBGRAPlotXAxisTitle.SetAlignment(V: TAlignment);
begin
  if FAlignment = V then Exit;
  FAlignment := V;
  Changed;
end;

constructor TBGRAPlotYAxisTitle.Create;
begin
  inherited Create;
  FAlignment := tlCenter;
end;

procedure TBGRAPlotYAxisTitle.Assign(Source: TPersistent);
begin
  if Source is TBGRAPlotYAxisTitle then
    FAlignment := TBGRAPlotYAxisTitle(Source).Alignment;
  inherited Assign(Source);
end;

procedure TBGRAPlotYAxisTitle.SetAlignment(V: TTextLayout);
begin
  if FAlignment = V then Exit;
  FAlignment := V;
  Changed;
end;

procedure TBGRAPlotVisualAxisTitle.SetOrientation(V: TBGRAPlotCaptionOrientation);
begin
  if FOrientation = V then Exit;
  FOrientation := V;
  Changed;
end;

{ TBGRAPlotAxisLine }

constructor TBGRAPlotAxisLine.Create;
begin
  inherited Create;
  FColor := TBCColor.Create(clDefault);
  FColor.OnChange := @Changed;
  FWidth := 1;
  FTickLength := DefaultTickLength;
  FStyle := psSolid;
end;

destructor TBGRAPlotAxisLine.Destroy;
begin
  FColor.Free;
  inherited Destroy;
end;

procedure TBGRAPlotAxisLine.Assign(Source: TPersistent);
var
  S: TBGRAPlotAxisLine;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotAxisLine then
  begin
    S := TBGRAPlotAxisLine(Source);
    FWidth := S.FWidth;
    FTickLength := S.FTickLength;
    FStyle := S.FStyle;
    FColor.OnChange := nil;
    FColor.Assign(S.FColor);
    FColor.OnChange := @Changed;
    Changed(Self);
  end
  else
    inherited Assign(Source);
end;

procedure TBGRAPlotAxisLine.Changed(Sender: TObject);
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotAxisLine.SetColor(V: TBCColor);
begin
  FColor.Assign(V);
end;

procedure TBGRAPlotAxisLine.SetWidth(V: single);
begin
  if not PlotFinite(V) or (V < 0) or (V > 10000) then
    raise EBGRAPlotError.Create('Invalid axis line width');
  if FWidth = V then Exit;
  FWidth := V;
  Changed(Self);
end;

procedure TBGRAPlotAxisLine.SetStyle(V: TPenStyle);
begin
  if FStyle = V then Exit;
  FStyle := V;
  Changed(Self);
end;

procedure TBGRAPlotAxisLine.SetTickLength(V: single);
begin
  if not PlotFinite(V) or (V < 0) or (V > 1000) then
    raise EBGRAPlotError.Create('Invalid tick length');
  if FTickLength = V then Exit;
  FTickLength := V;
  Changed(Self);
end;

{ TBGRAPlotVisualAxis }

constructor TBGRAPlotVisualAxis.Create(AView: TBGRAPlotView;
  AViewAxis: TBGRAPlotViewAxis);
begin
  inherited Create;
  FView := AView;
  FViewAxis := AViewAxis;
  FGridVisible := AViewAxis in [vaX, vaY];
end;

procedure TBGRAPlotVisualAxis.Assign(Source: TPersistent);
var
  S: TBGRAPlotVisualAxis;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotVisualAxis then
  begin
    S := TBGRAPlotVisualAxis(Source);
    FGridVisible := S.GridVisible;
    FMinorGridVisible := S.MinorGridVisible;
  end;
  inherited Assign(Source);
end;

class function TBGRAPlotVisualAxis.TitleClass: TBGRAPlotAxisTitleClass;
begin
  Result := TBGRAPlotVisualAxisTitle;
end;

function TBGRAPlotVisualAxis.GetVisualTitle: TBGRAPlotVisualAxisTitle;
begin
  Result := inherited Title as TBGRAPlotVisualAxisTitle;
end;

procedure TBGRAPlotVisualAxis.SetVisualTitle(V: TBGRAPlotVisualAxisTitle);
begin
  inherited Title := V;
end;

procedure TBGRAPlotVisualAxis.SetGridVisible(V: boolean);
begin
  if V = FGridVisible then Exit;
  FGridVisible := V;
  Changed;
end;

procedure TBGRAPlotVisualAxis.SetMinorGridVisible(V: boolean);
begin
  if V = FMinorGridVisible then Exit;
  FMinorGridVisible := V;
  Changed;
end;

function TBGRAPlotVisualAxis.GetScale: TBGRAPlotScaleKind;
begin
  Result := FView.ScaleKinds[FViewAxis];
end;

procedure TBGRAPlotVisualAxis.SetScale(V: TBGRAPlotScaleKind);
begin
  FView.ScaleKinds[FViewAxis] := V;
end;

function TBGRAPlotVisualAxis.GetInverted: boolean;
begin
  Result := FView.AxisInverted[FViewAxis];
end;

procedure TBGRAPlotVisualAxis.SetInverted(V: boolean);
begin
  FView.AxisInverted[FViewAxis] := V;
end;

constructor TBGRAPlotAxesStyle.Create(AChanged: TNotifyEvent);
begin
  inherited Create;
  FFontLink := TBGRAPlotFontLink.Create(AChanged);
  FLine := TBGRAPlotAxisLine.Create;
  FLine.OnChange := AChanged;
  FGrid := TBGRAPlotGrid.Create;
  FGrid.OnChange := AChanged;
  FTitleColor := TBCColor.Create(clDefault);
  FTitleColor.OnChange := AChanged;
end;

destructor TBGRAPlotAxesStyle.Destroy;
begin
  FTitleColor.Free;
  FGrid.Free;
  FLine.Free;
  FFontLink.Free;
  inherited Destroy;
end;

procedure TBGRAPlotAxesStyle.Assign(Source: TPersistent);
var
  S: TBGRAPlotAxesStyle;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotAxesStyle then
  begin
    S := TBGRAPlotAxesStyle(Source);
    FFontLink.Assign(S.FFontLink);
    Line := S.Line;
    Grid := S.Grid;
    TitleColor := S.TitleColor;
  end
  else
    inherited Assign(Source);
end;

procedure TBGRAPlotAxesStyle.SetTitleColor(V: TBCColor);
begin
  FTitleColor.Assign(V);
end;

function TBGRAPlotAxesStyle.GetFont: TFont;
begin
  Result := FFontLink.Font;
end;

procedure TBGRAPlotAxesStyle.SetFont(V: TFont);
begin
  FFontLink.SetFont(V);
end;

function TBGRAPlotAxesStyle.GetParentFont: boolean;
begin
  Result := FFontLink.ParentFont;
end;

procedure TBGRAPlotAxesStyle.SetParentFont(V: boolean);
begin
  FFontLink.ParentFont := V;
end;

function TBGRAPlotAxesStyle.FontStored: boolean;
begin
  Result := not FFontLink.ParentFont;
end;

procedure TBGRAPlotAxesStyle.SetLine(V: TBGRAPlotAxisLine);
begin
  FLine.Assign(V);
end;

procedure TBGRAPlotAxesStyle.SetGrid(V: TBGRAPlotGrid);
begin
  FGrid.Assign(V);
end;

{ Axis classes }

class function TBGRAPlotXAxis.TitleClass: TBGRAPlotAxisTitleClass;
begin
  Result := TBGRAPlotXAxisTitle;
end;

function TBGRAPlotXAxis.GetXTitle: TBGRAPlotXAxisTitle;
begin
  Result := GetVisualTitle as TBGRAPlotXAxisTitle;
end;

procedure TBGRAPlotXAxis.SetXTitle(V: TBGRAPlotXAxisTitle);
begin
  SetVisualTitle(V);
end;

class function TBGRAPlotYAxis.TitleClass: TBGRAPlotAxisTitleClass;
begin
  Result := TBGRAPlotYAxisTitle;
end;

function TBGRAPlotYAxis.GetYTitle: TBGRAPlotYAxisTitle;
begin
  Result := GetVisualTitle as TBGRAPlotYAxisTitle;
end;

procedure TBGRAPlotYAxis.SetYTitle(V: TBGRAPlotYAxisTitle);
begin
  SetVisualTitle(V);
end;

constructor TBGRAPlotY2Axis.Create(AView: TBGRAPlotView; AViewAxis: TBGRAPlotViewAxis);
begin
  inherited Create(AView, AViewAxis);
  Visible := False;
end;

constructor TBGRAPlotX2Axis.Create(AView: TBGRAPlotView; AViewAxis: TBGRAPlotViewAxis);
begin
  inherited Create(AView, AViewAxis);
  Visible := False;
end;

{ TBGRAPlotLegend }

constructor TBGRAPlotLegend.Create;
begin
  inherited Create;
  FVisible := True;
  FPosition := bcaRightTop;
  FFontLink := TBGRAPlotFontLink.Create(@SubChanged);
  FColors[0] := TBCColor.Create(clDefault, 230);
  FColors[1] := TBCColor.Create(clDefault, 90);
  FColors[0].OnChange := @SubChanged;
  FColors[1].OnChange := @SubChanged;
end;

destructor TBGRAPlotLegend.Destroy;
begin
  FColors[0].Free;
  FColors[1].Free;
  FFontLink.Free;
  inherited Destroy;
end;

procedure TBGRAPlotLegend.Assign(Source: TPersistent);
var
  S: TBGRAPlotLegend;
  I: integer;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotLegend then
  begin
    S := TBGRAPlotLegend(Source);
    FVisible := S.FVisible;
    FPosition := S.FPosition;
    FFontLink.OnChangeDisabled := True;
    try
      FFontLink.Assign(S.FFontLink);
    finally
      FFontLink.OnChangeDisabled := False;
    end;
    for I := 0 to High(FColors) do
    begin
      FColors[I].OnChange := nil;
      FColors[I].Assign(S.FColors[I]);
      FColors[I].OnChange := @SubChanged;
    end;
    Changed;
  end
  else
    inherited Assign(Source);
end;

procedure TBGRAPlotLegend.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotLegend.SubChanged(Sender: TObject);
begin
  Changed;
end;

procedure TBGRAPlotLegend.SetVisible(V: boolean);
begin
  if FVisible = V then Exit;
  FVisible := V;
  Changed;
end;

procedure TBGRAPlotLegend.SetPosition(V: TBCAlignment);
begin
  if FPosition = V then Exit;
  FPosition := V;
  Changed;
end;

function TBGRAPlotLegend.GetFont: TFont;
begin
  Result := FFontLink.Font;
end;

procedure TBGRAPlotLegend.SetFont(V: TFont);
begin
  FFontLink.SetFont(V);
end;

function TBGRAPlotLegend.GetParentFont: boolean;
begin
  Result := FFontLink.ParentFont;
end;

procedure TBGRAPlotLegend.SetParentFont(V: boolean);
begin
  FFontLink.ParentFont := V;
end;

function TBGRAPlotLegend.FontStored: boolean;
begin
  Result := not FFontLink.ParentFont;
end;

function TBGRAPlotLegend.GetColor(Index: integer): TBCColor;
begin
  Result := FColors[Index];
end;

procedure TBGRAPlotLegend.SetColor(Index: integer; V: TBCColor);
begin
  FColors[Index].Assign(V);
end;

{ TBGRAPlotTitle }

constructor TBGRAPlotTitle.Create;
begin
  inherited Create;
  FAlignment := taCenter;
  FFontLink := TBGRAPlotFontLink.Create(@SubChanged);
end;

destructor TBGRAPlotTitle.Destroy;
begin
  FFontLink.Free;
  inherited Destroy;
end;

procedure TBGRAPlotTitle.Assign(Source: TPersistent);
var
  S: TBGRAPlotTitle;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotTitle then
  begin
    S := TBGRAPlotTitle(Source);
    FText := S.FText;
    FAlignment := S.FAlignment;
    FFontLink.OnChangeDisabled := True;
    try
      FFontLink.Assign(S.FFontLink);
    finally
      FFontLink.OnChangeDisabled := False;
    end;
    Changed;
  end
  else
    inherited Assign(Source);
end;

procedure TBGRAPlotTitle.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotTitle.SubChanged(Sender: TObject);
begin
  Changed;
end;

procedure TBGRAPlotTitle.SetText(const V: string);
begin
  if FText = V then Exit;
  FText := V;
  Changed;
end;

procedure TBGRAPlotTitle.SetAlignment(V: TAlignment);
begin
  if FAlignment = V then Exit;
  FAlignment := V;
  Changed;
end;

function TBGRAPlotTitle.GetFont: TFont;
begin
  Result := FFontLink.Font;
end;

procedure TBGRAPlotTitle.SetFont(V: TFont);
begin
  FFontLink.SetFont(V);
end;

function TBGRAPlotTitle.GetParentFont: boolean;
begin
  Result := FFontLink.ParentFont;
end;

procedure TBGRAPlotTitle.SetParentFont(V: boolean);
begin
  FFontLink.ParentFont := V;
end;

function TBGRAPlotTitle.FontStored: boolean;
begin
  Result := not FFontLink.ParentFont;
end;

constructor TBGRAPlotAxisPair.Create(AX: TX; AY: TY; AChanged: TNotifyEvent);
begin
  inherited Create(AChanged);
  FX := AX;
  FY := AY;
end;

procedure TBGRAPlotAxisPair.SetX(V: TX);
begin
  FX.Assign(V);
end;

procedure TBGRAPlotAxisPair.SetY(V: TY);
begin
  FY.Assign(V);
end;

procedure TBGRAPlotAxisPair.Assign(Source: TPersistent);
var
  S: TBGRAPlotAxisPair;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotAxisPair then
  begin
    inherited Assign(Source);
    S := TBGRAPlotAxisPair(Source);
    X := S.X;
    Y := S.Y;
  end
  else
    inherited Assign(Source);
end;

function TCustomBGRAPlotter.AxisStyle(Axis: TBGRAPlotVisualAxis): TBGRAPlotAxesStyle;
begin
  if Axis.ViewAxis in [vaX, vaY] then Result := FPrimaryAxes
  else
    Result := FSecondaryAxes;
end;

procedure TCustomBGRAPlotter.SetPrimaryAxes(V: TBGRAPlotPrimaryAxes);
begin
  FPrimaryAxes.Assign(V);
end;

procedure TCustomBGRAPlotter.SetSecondaryAxes(V: TBGRAPlotSecondaryAxes);
begin
  FSecondaryAxes.Assign(V);
end;

constructor TCustomBGRAPlotter.Create(AOwner: TComponent);
var
  A: TBGRAPlotVisualAxis;
begin
  inherited Create(AOwner);
  FMeasure := TBGRABitmap.Create(1, 1);
  FTitle := TBGRAPlotTitle.Create;
  FTitle.OnChange := @PlotChanged;
  FLegend := TBGRAPlotLegend.Create;
  FLegend.OnChange := @PlotChanged;
  FPlotColor := TBCColor.Create(clDefault);
  FPlotColor.OnChange := @PlotChanged;
  FPlotMargin := 2;
  FAxisX := TBGRAPlotXAxis.Create(Viewport, vaX);
  FAxisY := TBGRAPlotYAxis.Create(Viewport, vaY);
  FAxisX2 := TBGRAPlotX2Axis.Create(Viewport, vaX2);
  FAxisY2 := TBGRAPlotY2Axis.Create(Viewport, vaY2);
  FPrimaryAxes := TBGRAPlotPrimaryAxes.Create(FAxisX, FAxisY, @PlotChanged);
  FSecondaryAxes := TBGRAPlotSecondaryAxes.Create(FAxisX2, FAxisY2, @PlotChanged);
  for A in [FAxisX, FAxisY, FAxisX2, FAxisY2] do
  begin
    A.OnChange := @PlotChanged;
  end;
  FTitle.FontLink.Source := Font;
  FLegend.FontLink.Source := Font;
  FPrimaryAxes.FFontLink.Source := Font;
  FSecondaryAxes.FFontLink.Source := Font;
end;

procedure TCustomBGRAPlotter.FontChanged(Sender: TObject);
begin
  { Parts with ParentFont follow the plot font. }
  if FSecondaryAxes <> nil then
  begin
    FTitle.FontLink.Sync;
    FLegend.FontLink.Sync;
    FPrimaryAxes.FFontLink.Sync;
    FSecondaryAxes.FFontLink.Sync;
  end;
  inherited FontChanged(Sender);
end;

destructor TCustomBGRAPlotter.Destroy;
begin
  FMeasure.Free;
  FPlotColor.Free;
  FTitle.Free;
  FLegend.Free;
  { nil is checked by FontChanged and CalculatePlotRect. }
  FreeAndNil(FSecondaryAxes);
  FPrimaryAxes.Free;
  FreeAndNil(FAxisX2);
  FreeAndNil(FAxisY2);
  FreeAndNil(FAxisY);
  FreeAndNil(FAxisX);
  inherited Destroy;
end;

function TCustomBGRAPlotter.AddPolyline(const Points: array of TBGRAPlotPoint;
  AYAxis: TBGRAPlotYAxisKind; AXAxis: TBGRAPlotXAxisKind): TBGRAPlotShape;
var
  P: TBGRAPlotPoint;
begin
  { Validate before mutating the collection. }
  for P in Points do if not PlotPointFinite(P) then
      raise EBGRAPlotError.Create('Polyline points must be finite');
  Shapes.BeginUpdate;
  try
    Result := Shapes.Add(shPolyline);
    Result.XAxis := AXAxis;
    Result.YAxis := AYAxis;
    Result.Stroke.Color.Assign(Font.Color);
    for P in Points do Result.AddPoint(P.X, P.Y);
  finally
    Shapes.EndUpdate;
  end;
end;

function TCustomBGRAPlotter.AddPolygon(const Points: array of TBGRAPlotPoint;
  AYAxis: TBGRAPlotYAxisKind; AXAxis: TBGRAPlotXAxisKind): TBGRAPlotShape;
begin
  Shapes.BeginUpdate;
  try
    Result := Shapes.AddPolygon(Points);
    Result.XAxis := AXAxis;
    Result.YAxis := AYAxis;
  finally
    Shapes.EndUpdate;
  end;
end;

function TCustomBGRAPlotter.AddPolylineGaps(const Points: array of TBGRAPlotPoint;
  AYAxis: TBGRAPlotYAxisKind; AXAxis: TBGRAPlotXAxisKind): integer;
var
  I, First, J: integer;
  S: TBGRAPlotShape;
begin
  Result := 0;
  First := 0;
  Shapes.BeginUpdate;
  try
    for I := 0 to Length(Points) do
    begin
      if I < Length(Points) then if PlotPointFinite(Points[I]) then Continue;
      if I > First then
      begin
        if I - First = 1 then S := Shapes.Add(shPoint)
        else
          S := Shapes.Add(shPolyline);
        S.XAxis := AXAxis;
        S.YAxis := AYAxis;
        S.Stroke.Color.Assign(Font.Color);
        for J := First to I - 1 do S.AddPoint(Points[J].X, Points[J].Y);
        Inc(Result);
      end;
      First := I + 1;
    end;
  finally
    Shapes.EndUpdate;
  end;
end;

function TCustomBGRAPlotter.AddLabel(X, Y: double; const AText: string;
  OffsetX, OffsetY: single; Alignment: TAlignment; Layout: TTextLayout): TBGRAPlotShape;
begin
  if not PlotPointFinite(PlotPoint(X, Y)) or not PlotFinite(OffsetX) or
    not PlotFinite(OffsetY) or (Abs(OffsetX) > 1000000) or (Abs(OffsetY) > 1000000) then
    raise EBGRAPlotError.Create('Invalid label position');
  Shapes.BeginUpdate;
  try
    Result := Shapes.AddText(X, Y, AText);
    Result.Stroke.Color.Assign(Font.Color);
    Result.TextStyle.OffsetX := OffsetX;
    Result.TextStyle.OffsetY := OffsetY;
    Result.TextStyle.Alignment := Alignment;
    Result.TextStyle.Layout := Layout;
    Result.IncludeInAutoScale := False;
  finally
    Shapes.EndUpdate;
  end;
end;

function TCustomBGRAPlotter.AddDotLabel(X, Y: double; const AText: string;
  Radius, OffsetX, OffsetY: single; Alignment: TAlignment;
  Layout: TTextLayout): TBGRAPlotShape;
var
  Dot: TBGRAPlotShape;
begin
  if not PlotFinite(Radius) or (Radius <= 0) or (Radius > 500000) then
    raise EBGRAPlotError.Create('Invalid dot radius');
  Shapes.BeginUpdate;
  try
    Result := AddLabel(X, Y, AText, OffsetX, OffsetY, Alignment, Layout);
    Dot := Shapes.Add(shPoint);
    Dot.AddPoint(X, Y);
    Dot.Marker.Size := 2 * Radius;
    Dot.Stroke.Color.Assign(Font.Color);
    Dot.Fill.Color.Assign(Font.Color);
    Dot.Fill.Visible := True;
    Dot.Layer := slForeground;
  finally
    Shapes.EndUpdate;
  end;
end;

procedure TCustomBGRAPlotter.SetPlotColor(V: TBCColor);
begin
  FPlotColor.Assign(V);
end;

procedure TCustomBGRAPlotter.SetPlotMargin(M: longint);
begin
  if (M < 0) or (M > 1000) then
    raise EBGRAPlotError.Create('Invalid plot margin');
  if FPlotMargin = M then Exit;
  FPlotMargin := M;
  InvalidatePlot;
end;

procedure TCustomBGRAPlotter.PrepareText(B: TBGRABitmap; AFont: TFont; AScale: double);
begin
  B.FontName := AFont.Name;
  if AFont.Size <> 0 then B.FontHeight :=
      Max(1, Round(Abs(AFont.Size) * 96 / 72 * AScale))
  else
    B.FontHeight := Max(1, Round(13 * AScale));
  B.FontStyle := AFont.Style;
end;

function TCustomBGRAPlotter.ValueText(const P: TBGRAPlotPoint;
  AXAxis: TBGRAPlotXAxisKind; AYAxis: TBGRAPlotYAxisKind): string;

  function Part(Axis: TBGRAPlotVisualAxis; V: double;
  const Scale: TBGRAPlotScale): string;
  begin
    Result := Axis.LabelText(V, Scale);
    if Axis.Title.Units <> '' then Result := Result + ' ' + Axis.Title.Units;
    if Axis.Title.Text <> '' then Result := Axis.Title.Text + ': ' + Result;
  end;

begin
  if AXAxis = xaSecondary then
    Result := Part(FAxisX2, P.X, Viewport.Scales[vaX2]) + '   '
  else
    Result := Part(FAxisX, P.X, Viewport.Scales[vaX]) + '   ';
  if AYAxis = yaSecondary then
    Result := Result + Part(FAxisY2, P.Y, Viewport.Scales[vaY2])
  else
    Result := Result + Part(FAxisY, P.Y, Viewport.Scales[vaY]);
end;

function TCustomBGRAPlotter.CaptionExtent(Axis: TBGRAPlotVisualAxis;
  AScale: double): integer;
begin
  Result := 0;
  if not Axis.Visible or (Axis.Title.Caption = '') then Exit;
  PrepareText(FMeasure, AxisStyle(Axis).Font, AScale);
  if (Axis.ViewAxis in [vaX, vaX2]) = (Axis.Title.Orientation = pcoVertical) then
    Result := FMeasure.TextSize(Axis.Title.Caption).cx
  else
    Result := FMeasure.TextSize('Mg').cy;
  Inc(Result, Round(PlotMargin * AScale));
end;

function TCustomBGRAPlotter.LinePixels(Axis: TBGRAPlotVisualAxis;
  AScale: double): integer;
var
  W: single;
begin
  W := AxisStyle(Axis).Line.Width;
  if W <= 0 then Result := 0
  else
    Result := Max(1, Round(W * AScale));
end;

function TCustomBGRAPlotter.TickPixels(Axis: TBGRAPlotVisualAxis;
  AScale: double): integer;
begin
  Result := Round(AxisStyle(Axis).Line.TickLength * AScale);
end;

procedure TCustomBGRAPlotter.AutoScale;

  procedure FitAxis(var Lo, Hi: double; C: TBGRAPlotAxisConstraints;
  const Scale: TBGRAPlotScale);
  var
    Anchor, Span: double;
  begin
    C.Apply(Lo, Hi);
    if not (Scale.Valid(Lo) and Scale.Valid(Hi)) then
      raise EBGRAPlotError.Create('Axis limits are outside the scale domain');
    if Lo < Hi then Exit;
    if C.UseMin and C.UseMax then
      raise EBGRAPlotError.Create('Axis minimum must be less than maximum');
    { Expand a degenerate range in scale space, keeping a fixed end exact. }
    if C.UseMax then Anchor := PlotScaleForward(Hi, Scale)
    else
      Anchor := PlotScaleForward(Lo, Scale);
    { A relative span keeps a reciprocal or custom scale in its domain. }
    if (Scale.Kind in [psReciprocal, psCustom]) and (Anchor <> 0) then
      Span := Abs(Anchor) * 0.1
    else
      Span := Max(1, Abs(Anchor) * 0.1);
    if C.UseMin then Hi := PlotScaleInverse(Anchor + Span, Scale)
    else if C.UseMax then Lo := PlotScaleInverse(Anchor - Span, Scale)
    else
    begin
      Lo := PlotScaleInverse(Anchor - Span / 2, Scale);
      Hi := PlotScaleInverse(Anchor + Span / 2, Scale);
    end;
  end;

const
  ViewAxes: array[TBGRAPlotViewAxis] of TBGRAPlotViewAxis = (vaX, vaY, vaX2, vaY2);
var
  P, S: TBGRAPlotBounds;
  Lo, Hi: array[TBGRAPlotViewAxis] of double;
  ELo, EHi: double;
  A: TBGRAPlotViewAxis;
  Scales: TBGRAPlotScales;
  C: array[TBGRAPlotViewAxis] of TBGRAPlotAxisConstraints;
begin
  P := Viewport.Bounds;
  S := Viewport.SecondaryBounds;
  Lo[vaX] := P.XMin;
  Hi[vaX] := P.XMax;
  Lo[vaY] := P.YMin;
  Hi[vaY] := P.YMax;
  Lo[vaX2] := S.XMin;
  Hi[vaX2] := S.XMax;
  Lo[vaY2] := S.YMin;
  Hi[vaY2] := S.YMax;
  C[vaX] := FAxisX.Constraints;
  C[vaY] := FAxisY.Constraints;
  C[vaX2] := FAxisX2.Constraints;
  C[vaY2] := FAxisY2.Constraints;
  for A in ViewAxes do Scales[A] := Viewport.Scales[A];
  for A in ViewAxes do
  begin
    { Each axis on the shapes that use it; without shapes it keeps its range. }
    if HasShapes and Shapes.Extent(A, Scales, ELo, EHi) then
    begin
      Lo[A] := ELo;
      Hi[A] := EHi;
    end;
    FitAxis(Lo[A], Hi[A], C[A], Scales[A]);
  end;
  Viewport.SetRanges(PlotBounds(Lo[vaX], Lo[vaY], Hi[vaX], Hi[vaY]),
    PlotBounds(Lo[vaX2], Lo[vaY2], Hi[vaX2], Hi[vaY2]));
end;

procedure TCustomBGRAPlotter.ConstrainNavigation(var XMin, YMin, XSpan, YSpan: double);
var
  Lo, Hi, Offset, Factor: double;
  UseLo, UseHi: boolean;

  procedure AddLo(V: double);
  begin
    if UseLo then Lo := Max(Lo, V)
    else
      Lo := V;
    UseLo := True;
  end;

  procedure AddHi(V: double);
  begin
    if UseHi then Hi := Min(Hi, V)
    else
      Hi := V;
    UseHi := True;
  end;

  { Adds the limits of C, mapped from the scale space of their axis to the
    navigated one: navigated = (axis - AOffset) / AFactor. }
  procedure Collect(C: TBGRAPlotAxisConstraints; const Scale: TBGRAPlotScale;
    AOffset, AFactor: double);
  var
    V: double;
  begin
    { A negative factor (one axis inverted) turns a minimum into a maximum. }
    if C.UseMin and Scale.Valid(C.Min) then
    begin
      V := (PlotScaleForward(C.Min, Scale) - AOffset) / AFactor;
      if AFactor > 0 then AddLo(V)
      else
        AddHi(V);
    end;
    if C.UseMax and Scale.Valid(C.Max) then
    begin
      V := (PlotScaleForward(C.Max, Scale) - AOffset) / AFactor;
      if AFactor > 0 then AddHi(V)
      else
        AddLo(V);
    end;
  end;

  procedure Limit(var Origin, Span: double);
  begin
    if UseLo and UseHi then
    begin
      if Hi <= Lo then Exit;
      Span := Min(Span, Hi - Lo);
      Origin := EnsureRange(Origin, Lo, Hi - Span);
    end
    else if UseLo then Origin := Max(Origin, Lo)
    else if UseHi then Origin := Min(Origin, Hi - Span);
  end;

begin
  inherited ConstrainNavigation(XMin, YMin, XSpan, YSpan);
  Lo := 0;
  Hi := 0;
  UseLo := False;
  UseHi := False;
  Collect(FAxisX.Constraints, Viewport.Scales[vaX], 0, 1);
  if FAxisX2.Constraints.UseMin or FAxisX2.Constraints.UseMax then
  begin
    SecondaryMap(vaX2, Offset, Factor);
    Collect(FAxisX2.Constraints, Viewport.Scales[vaX2], Offset, Factor);
  end;
  Limit(XMin, XSpan);
  UseLo := False;
  UseHi := False;
  Collect(FAxisY.Constraints, Viewport.Scales[vaY], 0, 1);
  { Y2 follows Y: its limits become limits of Y. }
  if FAxisY2.Constraints.UseMin or FAxisY2.Constraints.UseMax then
  begin
    SecondaryMap(vaY2, Offset, Factor);
    Collect(FAxisY2.Constraints, Viewport.Scales[vaY2], Offset, Factor);
  end;
  Limit(YMin, YSpan);
end;

procedure TCustomBGRAPlotter.SetLegend(V: TBGRAPlotLegend);
begin
  FLegend.Assign(V);
end;

procedure TCustomBGRAPlotter.DrawForeground(ACanvas: TBGRAPlotCanvas);
const
  LineKinds = [shLine, shPolyline, shInfiniteLine, shArc, shBezier, shDimension];
var
  Items: array of TBGRAPlotShape;
  S: TBGRAPlotShape;
  F: TFont;
  Sc, Sym, Row, Margin, W, H, X0, Y0, CY: single;
  R: TBGRAPlotPixelRect;
  TextColor, Bg, Fg: TBGRAPixel;
  I, N: integer;
begin
  inherited DrawForeground(ACanvas);
  if not FLegend.Visible or not HasShapes then Exit;
  Items := nil;
  for I := 0 to Shapes.Count - 1 do
    if Shapes[I].Visible and (Shapes[I].LegendText <> '') then
    begin
      SetLength(Items, Length(Items) + 1);
      Items[High(Items)] := Shapes[I];
    end;
  N := Length(Items);
  if N = 0 then Exit;
  ACanvas.SaveState;
  try
    ACanvas.Coordinates := pcPlotArea;
    R := ACanvas.Transform.PixelRect;
    Sc := RenderScale;
    F := FLegend.Font;
    ACanvas.Font.Name := F.Name;
    if F.Size <> 0 then ACanvas.Font.Height := Max(1, Round(Abs(F.Size) * 96 / 72 * Sc))
    else
      ACanvas.Font.Height := Max(1, Round(13 * Sc));
    ACanvas.Font.Style := F.Style;
    ACanvas.Font.Rotation := 0;
    ACanvas.Font.Alignment := taLeftJustify;
    ACanvas.Font.Layout := tlCenter;
    TextColor := ColorToBGRA(ColorToRGB(F.Color));
    ACanvas.Font.Color := TextColor;
    Sym := 24 * Sc;
    Margin := Round(PlotMargin * Sc);
    Row := ACanvas.TextExtent('Mg').cy;
    W := 0;
    for S in Items do W := Max(W, ACanvas.TextExtent(S.LegendText).cx);
    W := Margin + Sym + Margin + W + Margin;
    H := 2 * Margin + N * Row + (N - 1) * Margin;
    case PlotHAlign(FLegend.Position) of
      taLeftJustify: X0 := R.Left + Margin;
      taRightJustify: X0 := R.Right - Margin - W;
      else
        X0 := (R.Left + R.Right - W) / 2;
    end;
    case PlotVLayout(FLegend.Position) of
      tlTop: Y0 := R.Top + Margin;
      tlBottom: Y0 := R.Bottom - Margin - H;
      else
        Y0 := (R.Top + R.Bottom - H) / 2;
    end;
    { Box. }
    Bg := ColorToBGRA(ColorToRGB(Color));
    Fg := ColorToBGRA(ColorToRGB(F.Color));
    ACanvas.Pen.Style := psSolid;
    ACanvas.Pen.Width := Sc;
    ACanvas.Pen.Color := PlotResolveColor(FLegend.BorderColor, Fg);
    ACanvas.Pen.Visible := True;
    ACanvas.Brush.Visible := True;
    ACanvas.Brush.Style := bsSolid;
    ACanvas.Brush.Color := PlotResolveColor(FLegend.Color, Bg);
    ACanvas.PixelRectangle(RectF(X0, Y0, X0 + W, Y0 + H), 3 * Sc);
    for I := 0 to N - 1 do
    begin
      S := Items[I];
      CY := Y0 + Margin + I * (Row + Margin) + Row / 2;
      { Symbol in the style of the shape. }
      ACanvas.Pen.Color := S.Stroke.Color.ToBGRA;
      ACanvas.Pen.Width := Min(S.Stroke.Width * Sc, Row / 2);
      ACanvas.Pen.Style := S.Stroke.Style;
      ACanvas.Pen.Visible := ACanvas.Pen.Color.alpha > 0;
      ACanvas.Brush.Visible := S.Fill.Visible;
      ACanvas.Brush.Style := S.Fill.Style;
      ACanvas.Brush.Color := S.Fill.Color.ToBGRA;
      ACanvas.Brush.BackgroundColor := S.Fill.BackgroundColor.ToBGRA(clNone);
      ACanvas.Brush.PatternSize := S.Fill.PatternSize;
      ACanvas.Brush.PatternWidth := S.Fill.PatternWidth;
      ACanvas.Marker := S.Marker.Shape;
      ACanvas.MarkerSize := Min(S.Marker.Size * Sc, Row);
      if S.Kind = shPoint then
        ACanvas.PixelMarker(X0 + Margin + Sym / 2, CY)
      else if S.Kind in LineKinds then
      begin
        ACanvas.PixelLine(PointF(X0 + Margin, CY), PointF(X0 + Margin + Sym, CY));
        if S.Marker.OnVertices then ACanvas.PixelMarker(X0 + Margin + Sym / 2, CY);
      end
      else if S.Kind <> shText then
      begin
        if not S.Fill.Visible then ACanvas.Brush.Visible := False;
        ACanvas.PixelRectangle(RectF(X0 + Margin + 2 * Sc, CY - Row *
          0.35, X0 + Margin + Sym - 2 * Sc, CY + Row * 0.35));
        if S.Marker.OnVertices then ACanvas.PixelMarker(X0 + Margin + Sym / 2, CY);
      end;
      ACanvas.Brush.Visible := False;
      ACanvas.PixelText(X0 + Margin + Sym + Margin, CY, S.LegendText);
    end;
  finally
    ACanvas.RestoreState;
  end;
end;

procedure TCustomBGRAPlotter.SetTitle(V: TBGRAPlotTitle);
begin
  FTitle.Assign(V);
end;

function TCustomBGRAPlotter.TitleRowHeight(AScale: double): integer;
begin
  Result := 0;
  if FTitle.Text = '' then Exit;
  PrepareText(FMeasure, FTitle.Font, AScale);
  Result := FMeasure.TextSize(FTitle.Text).cy;
end;

function TCustomBGRAPlotter.TitleClearsAxes(TextWidth, AWidth, BorderPx,
  PlotLeft, PlotRight: double): boolean;
var
  X: double;
begin
  case FTitle.Alignment of
    taLeftJustify: X := BorderPx;
    taRightJustify: X := AWidth - BorderPx - TextWidth;
    else X := (PlotLeft + PlotRight - TextWidth) / 2;
  end;
  Result := not FAxisX2.Visible and
    (not FAxisY.Visible or (X >= PlotLeft)) and
    (not FAxisY2.Visible or (X + TextWidth <= PlotRight));
end;

function TCustomBGRAPlotter.CalculatePlotRect(AWidth, AHeight: integer;
  AScale: double): TRect;
var
  L, R, T, B, HX, Row, M, E, OY, X2Top: integer;
  YLabels, Y2Labels: integer;
  Bounds, Secondary: TBGRAPlotBounds;

{ Value of an X axis at the left or right end of the plot area. }
  function EndValue(AAxis: TBGRAPlotViewAxis; ARight: boolean): double;
  var
    Bd: TBGRAPlotBounds;
  begin
    if AAxis = vaX2 then Bd := Secondary
    else
      Bd := Bounds;
    if ARight <> (AAxis in Viewport.Inverted) then Result := Bd.XMax
    else
      Result := Bd.XMin;
  end;

  { Width of the tick marks and labels of a Y axis. }
  procedure MeasureY(Axis: TBGRAPlotVisualAxis; AMin, AMax: double;
  const Scale: TBGRAPlotScale; out Labels: integer);
  var
    Tick: double;
    H: integer;
  begin
    Labels := 0;
    if not Axis.Visible then Exit;
    PrepareText(FMeasure, AxisStyle(Axis).Font, AScale);
    H := FMeasure.TextSize('Mg').cy;
    { Tick labels overhang the plot area by half their height. }
    OY := Max(OY, H div 2);
    for Tick in Axis.TickValues(AMin, AMax, Scale) do
      Labels := Max(Labels, FMeasure.TextSize(Axis.LabelText(Tick, Scale)).cx);
    Inc(Labels, M + LinePixels(Axis, AScale) + TickPixels(Axis, AScale));
  end;

begin
  if (FAxisX = nil) or (FAxisY = nil) or (FAxisY2 = nil) or (FAxisX2 = nil) then
    Exit(inherited CalculatePlotRect(AWidth, AHeight, AScale));
  if not FAxisX.Visible and not FAxisY.Visible and not FAxisY2.Visible and
    not FAxisX2.Visible and (FTitle.Text = '') then
    Exit(inherited CalculatePlotRect(AWidth, AHeight, AScale));
  Bounds := Viewport.Bounds;
  Secondary := Viewport.SecondaryBounds;
  M := Round(PlotMargin * AScale);
  E := Round(Border.Size * AScale);
  OY := 0;
  MeasureY(FAxisY, Bounds.YMin, Bounds.YMax, Viewport.Scales[vaY], YLabels);
  MeasureY(FAxisY2, Viewport.Y2Min, Viewport.Y2Max, Viewport.Scales[vaY2],
    Y2Labels);
  L := E + YLabels + CaptionExtent(FAxisY, AScale);
  R := E + Y2Labels + CaptionExtent(FAxisY2, AScale);
  B := E + OY;
  if FAxisX.Visible then
  begin
    PrepareText(FMeasure, PrimaryAxes.Font, AScale);
    HX := FMeasure.TextSize('Mg').cy;
    { X tick labels overhang the plot area by half their width. }
    L := Max(L, FMeasure.TextSize(FAxisX.LabelText(EndValue(vaX, False),
      Viewport.Scales[vaX])).cx div 2 + E);
    R := Max(R, FMeasure.TextSize(FAxisX.LabelText(EndValue(vaX, True),
      Viewport.Scales[vaX])).cx div 2 + E);
    { Tick marks, tick labels, caption, outer margin. }
    B := LinePixels(FAxisX, AScale) + TickPixels(FAxisX, AScale) + M + HX;
    Inc(B, CaptionExtent(FAxisX, AScale));
    Inc(B, E);
  end;
  { X2 above the plot: tick marks, tick labels, caption row. }
  X2Top := 0;
  if FAxisX2.Visible then
  begin
    PrepareText(FMeasure, SecondaryAxes.Font, AScale);
    HX := FMeasure.TextSize('Mg').cy;
    L := Max(L, FMeasure.TextSize(FAxisX2.LabelText(EndValue(vaX2, False),
      Viewport.Scales[vaX2])).cx div 2 + E);
    R := Max(R, FMeasure.TextSize(FAxisX2.LabelText(EndValue(vaX2, True),
      Viewport.Scales[vaX2])).cx div 2 + E);
    X2Top := LinePixels(FAxisX2, AScale) + TickPixels(FAxisX2, AScale) + M + HX;
    Inc(X2Top, CaptionExtent(FAxisX2, AScale));
  end;
  T := Max(OY, X2Top);
  Row := TitleRowHeight(AScale);
  if Row > 0 then
  begin
    { Side labels can share the title row unless their columns overlap it. }
    if TitleClearsAxes(FMeasure.TextSize(FTitle.Text).cx, AWidth, E, L, AWidth - R) then
      T := Max(T, Row + M)
    else
      Inc(T, Row + M);
  end;
  Inc(T, E);
  if L + R >= AWidth then
  begin
    L := Min(L, AWidth div 2);
    R := Min(R, Max(0, AWidth - L - 1));
  end;
  if T + B >= AHeight then
  begin
    T := Min(T, AHeight div 2);
    B := Min(B, Max(0, AHeight - T - 1));
  end;
  Result := Rect(L, T, Max(L + 1, AWidth - R), Max(T + 1, AHeight - B));
end;

procedure TCustomBGRAPlotter.DrawBackground(ACanvas: TBGRAPlotCanvas);
var
  Bounds: TBGRAPlotBounds;
  Secondary: TBGRAPlotBounds;
  Ticks: array[TBGRAPlotViewAxis] of TBGRAPlotTicks;
  GridAxes: array[TBGRAPlotViewAxis] of TBGRAPlotVisualAxis;
  Lo, Hi: array[TBGRAPlotViewAxis] of double;
  A: TBGRAPlotViewAxis;
  Fill: TBGRAPixel;
  IsX: boolean;
  EL, ER, ET, EB: single;

  { Vertical line at X = V, or horizontal line at Y = V, on the axis
    selected in the canvas, across the plot area. A line on the outline of
    the area is not drawn when an axis line is there, else it is moved
    inside: never half clipped. }
  procedure GridLine(V: double);
  var
    P: TBGRAPlotPoint;
    W, C: single;
  begin
    W := ACanvas.Pen.Width;
    if IsX then
    begin
      P := ACanvas.Transform.WorldToScreen(PlotPoint(V, Bounds.YMin));
      if ((P.X < EL + 0.5) and FAxisY.Visible) or
        ((P.X > ER - 0.5) and FAxisY2.Visible) then Exit;
      C := KeepInside(P.X, W, EL, ER);
      ACanvas.PixelLine(PointF(C, ET), PointF(C, EB));
    end
    else
    begin
      P := ACanvas.Transform.WorldToScreen(PlotPoint(Bounds.XMin, V));
      if ((P.Y < ET + 0.5) and FAxisX2.Visible) or
        ((P.Y > EB - 0.5) and FAxisX.Visible) then Exit;
      C := KeepInside(P.Y, W, ET, EB);
      ACanvas.PixelLine(PointF(EL, C), PointF(ER, C));
    end;
  end;

  procedure SelectAxis(AAxis: TBGRAPlotViewAxis);
  begin
    IsX := AAxis in [vaX, vaX2];
    if AAxis = vaX2 then ACanvas.XAxis := xaSecondary
    else
      ACanvas.XAxis := xaPrimary;
    if AAxis = vaY2 then ACanvas.YAxis := yaSecondary
    else
      ACanvas.YAxis := yaPrimary;
  end;

  procedure MinorLines(AAxis: TBGRAPlotViewAxis);
  var
    Base, V, SA, SB, AMin, AMax: double;
    Decade, I, J: integer;
    Grid: TBGRAPlotGrid;
    Scale: TBGRAPlotScale;
    T: TBGRAPlotTicks;
  begin
    if not (GridAxes[AAxis].GridVisible and GridAxes[AAxis].MinorGridVisible) then Exit;
    Grid := AxisStyle(GridAxes[AAxis]).Grid;
    Scale := Viewport.Scales[AAxis];
    T := Ticks[AAxis];
    AMin := Lo[AAxis];
    AMax := Hi[AAxis];
    SelectAxis(AAxis);
    ACanvas.Pen.Color := Grid.MinorColor.ToBGRA;
    ACanvas.Pen.Width := RenderScale;
    ACanvas.Pen.Style := psSolid;
    if Scale.Kind = psLog10 then
    begin
      { 2..9 of each decade. }
      if Log10(AMax) - Log10(AMin) > 6 then Exit; // avoid an unreadable dense grid
      for Decade := Floor(Log10(AMin)) to Floor(Log10(AMax)) do
      begin
        Base := PlotPow10(Decade);
        if Base <= 0 then Continue;
        for J := 2 to 9 do if Base <= AMax / J then
          begin
            V := Base * J;
            if V >= AMin then GridLine(V);
          end;
      end;
    end
    else if Scale.LabelsInScaleSpace then
    begin
      { Five parts of each interval in ln or dB, also before the first and
        after the last tick. }
      if Length(T) < 2 then Exit;
      SA := Scale.Forward(T[0]);
      SB := Scale.Forward(T[1]);
      AMin := Scale.Forward(AMin);
      AMax := Scale.Forward(AMax);
      for I := -1 to High(T) do
      begin
        if I >= 0 then SA := Scale.Forward(T[I])
        else
          SA := Scale.Forward(T[0]) - (SB - SA);
        if I < High(T) then SB := Scale.Forward(T[I + 1])
        else
          SB := SA + (Scale.Forward(T[I]) - Scale.Forward(T[I - 1]));
        for J := 1 to 4 do
        begin
          V := SA + (SB - SA) * J / 5;
          if (V > AMin) and (V < AMax) then
          try
            GridLine(Scale.Inverse(V));
          except
            on E: EBGRAPlotError do ;
          end;
        end;
      end;
    end
    else
    begin
      { Five parts of each interval, also before the first and after the
        last tick, so that a deep zoom keeps the whole area ruled. }
      if Length(T) < 2 then Exit;
      for I := -1 to High(T) do
      begin
        if I < 0 then SA := T[0] - (T[1] - T[0])
        else
          SA := T[I];
        if I < High(T) then SB := T[I + 1]
        else
          SB := T[I] + (T[I] - T[I - 1]);
        for J := 1 to 4 do
        begin
          V := SA + (SB - SA) * J / 5;
          if (V > AMin) and (V < AMax) then GridLine(V);
        end;
      end;
    end;
  end;

  procedure MajorLines(AAxis: TBGRAPlotViewAxis);
  var
    Tick: double;
    Grid: TBGRAPlotGrid;
  begin
    if not GridAxes[AAxis].GridVisible then Exit;
    Grid := AxisStyle(GridAxes[AAxis]).Grid;
    SelectAxis(AAxis);
    ACanvas.Pen.Color := Grid.Color.ToBGRA;
    ACanvas.Pen.Width := Grid.Width * RenderScale;
    ACanvas.Pen.Style := Grid.Style;
    for Tick in Ticks[AAxis] do GridLine(Tick);
  end;

begin
  inherited DrawBackground(ACanvas);
  Bounds := Viewport.Bounds;
  PlotAreaEdges(ACanvas.Transform.PixelRect, EL, ER, ET, EB);
  Fill := FPlotColor.ToBGRA(clNone);
  if Fill.alpha > 0 then
  begin
    ACanvas.SaveState;
    try
      ACanvas.Pen.Visible := False;
      ACanvas.Brush.Visible := True;
      ACanvas.Brush.Color := Fill;
      ACanvas.Rectangle(Bounds.XMin, Bounds.YMin, Bounds.XMax, Bounds.YMax);
    finally
      ACanvas.RestoreState;
    end;
  end;
  GridAxes[vaX] := FAxisX;
  GridAxes[vaY] := FAxisY;
  GridAxes[vaX2] := FAxisX2;
  GridAxes[vaY2] := FAxisY2;
  Secondary := Viewport.SecondaryBounds;
  Lo[vaX] := Bounds.XMin;
  Hi[vaX] := Bounds.XMax;
  Lo[vaY] := Bounds.YMin;
  Hi[vaY] := Bounds.YMax;
  Lo[vaX2] := Secondary.XMin;
  Hi[vaX2] := Secondary.XMax;
  Lo[vaY2] := Secondary.YMin;
  Hi[vaY2] := Secondary.YMax;
  Ticks[vaX] := FAxisX.TickValues(Lo[vaX], Hi[vaX], Viewport.Scales[vaX]);
  Ticks[vaY] := FAxisY.TickValues(Lo[vaY], Hi[vaY], Viewport.Scales[vaY]);
  Ticks[vaX2] := FAxisX2.TickValues(Lo[vaX2], Hi[vaX2], Viewport.Scales[vaX2]);
  Ticks[vaY2] := FAxisY2.TickValues(Lo[vaY2], Hi[vaY2], Viewport.Scales[vaY2]);
  ACanvas.SaveState;
  try
    ACanvas.Pen.Width := RenderScale;
    ACanvas.Pen.Style := psSolid;
    { Minor lines of all axes first, so that major lines stay on top. }
    for A := Low(A) to High(A) do MinorLines(A);
    for A := Low(A) to High(A) do MajorLines(A);
  finally
    ACanvas.RestoreState;
  end;
end;

procedure TCustomBGRAPlotter.DrawDecorations(B: TBGRABitmap);
var
  Transforms: TBGRAPlotTransformSet;
  R: TBGRAPlotPixelRect;
  H, RowBottom, M, E, Tk: integer;
  C, LineC: TBGRAPixel;
  OldStyle: TPenStyle;
  OldCap: TPenEndCap;
  { Edges of the plot area raster (pixel centers at integer coordinates)
    and widths of the visible axis lines. }
  EL, ER, ET, EB, WX, WX2, WY, WY2: single;

  procedure PrepareAxis(Axis: TBGRAPlotVisualAxis);
  var
    Style: TBGRAPlotAxesStyle;
  begin
    Style := AxisStyle(Axis);
    PrepareText(B, Style.Font, RenderScale);
    C := ColorToBGRA(Style.Font.Color);
    LineC := PlotResolveColor(Style.Line.Color, C);
    B.PenStyle := Style.Line.Style;
    Tk := TickPixels(Axis, RenderScale);
    H := B.TextSize('Mg').cy;
  end;

  function AlignX(A: TAlignment): single;
  begin
    case A of
      taLeftJustify: Result := R.Left;
      taRightJustify: Result := R.Right;
      else
        Result := (R.Left + R.Right) / 2;
    end;
  end;

  { NearY is the edge of the caption row nearest the tick labels. }
  procedure DrawXCaption(Axis: TBGRAPlotXAxis; NearY: single);
  var
    S: string;
    X, Y: single;
  begin
    S := Axis.Title.Caption;
    if S = '' then Exit;
    X := AlignX(Axis.Title.Alignment);
    Y := NearY;
    if Axis.Title.Orientation = pcoHorizontal then
    begin
      if Axis = FAxisX2 then Y := Y - H;
      B.TextOut(X, Y, S, C, Axis.Title.Alignment);
    end
    else
    begin
      { At 90 degrees the glyphs extend right of X and upwards from Y. }
      case Axis.Title.Alignment of
        taCenter: X := X - H / 2;
        taRightJustify: X := X - H;
      end;
      if Axis = FAxisX then B.TextOutAngle(X, Y, 900, S, C, taRightJustify)
      else
        B.TextOutAngle(X, Y, 900, S, C, taLeftJustify);
    end;
  end;

  procedure DrawYCaption(Axis: TBGRAPlotYAxis);
  var
    S: string;
    X, Y: single;
  begin
    S := Axis.Title.Caption;
    if S = '' then Exit;
    if Axis.Title.Orientation = pcoHorizontal then
    begin
      case Axis.Title.Alignment of
        tlTop: Y := ET;
        tlBottom: Y := EB - H;
        else
          Y := (ET + EB - H) / 2;
      end;
      if Axis = FAxisY then B.TextOut(E, Y, S, C, taLeftJustify)
      else
        B.TextOut(B.Width - E, Y, S, C, taRightJustify);
    end
    else
    begin
      { Rotated text runs bottom to top; the glyphs extend H to the right of
        X. }
      if Axis = FAxisY then X := E
      else
        X := B.Width - E - H;
      case Axis.Title.Alignment of
        tlTop: B.TextOutAngle(X, ET, 900, S, C, taRightJustify);
        tlBottom: B.TextOutAngle(X, EB, 900, S, C, taLeftJustify);
        else
          B.TextOutAngle(X, (ET + EB) / 2, 900, S, C, taCenter);
      end;
    end;
  end;

  { Compare in screen space so this works with inverted axes and fractional
    plot bounds. Only endpoint ticks continue a visible perpendicular axis. }
  function TickCenter(Pos, Lo, Hi: double; EdgeLo, EdgeHi, WidthLo, WidthHi: single): single;
  const
    Eps = 1e-6; // pixels, for roundoff in tick generation and projection
  begin
    if (WidthLo > 0) and (Abs(Pos - Lo) <= Eps) then Result := EdgeLo - WidthLo / 2
    else if (WidthHi > 0) and (Abs(Pos - Hi) <= Eps) then Result := EdgeHi + WidthHi / 2
    else Result := Pos;
  end;

  { Direction points outwards: +1 at the bottom/right, -1 at the top/left,
    Edge is the inner edge of the axis line; Outer is where ticks start. }
  procedure DrawXAxis(Axis: TBGRAPlotXAxis; const T: TBGRAPlotTransform;
    Edge, W: single; Direction: integer);
  var
    Tick, X: double;
    TickX, Outer, Tip, LabelY: single;
  begin
    if not Axis.Visible then Exit;
    PrepareAxis(Axis);
    Outer := Edge + Direction * W;
    Tip := Outer + Direction * Tk;
    LabelY := Tip + Direction * M;
    if Direction < 0 then LabelY := LabelY - H;
    B.DrawLineAntialias(EL - WY, (Edge + Outer) / 2, ER + WY2,
      (Edge + Outer) / 2, LineC, W);
    for Tick in Axis.TickValues(T.WorldBounds.XMin, T.WorldBounds.XMax, T.ScaleX) do
    begin
      X := T.WorldToScreen(PlotPoint(Tick, T.WorldBounds.YMin)).X;
      if Tk > 0 then
      begin
        TickX := TickCenter(X, R.Left, R.Right, EL, ER, WY, WY2);
        B.DrawLineAntialias(TickX, Min(Outer, Tip), TickX, Max(Outer, Tip), LineC, W);
      end;
      B.TextOut(X, LabelY, Axis.LabelText(Tick, T.ScaleX), C, taCenter);
    end;
    C := PlotResolveColor(AxisStyle(Axis).TitleColor, C);
    DrawXCaption(Axis, Tip + Direction * (H + 2 * M));
  end;

  procedure DrawYAxis(Axis: TBGRAPlotYAxis; const T: TBGRAPlotTransform;
    Edge, W: single; Direction: integer);
  var
    Tick, Y: double;
    TickY, Outer, Tip: single;
    Alignment: TAlignment;
  begin
    if not Axis.Visible then Exit;
    PrepareAxis(Axis);
    Outer := Edge + Direction * W;
    Tip := Outer + Direction * Tk;
    if Direction < 0 then Alignment := taRightJustify
    else
      Alignment := taLeftJustify;
    B.DrawLineAntialias((Edge + Outer) / 2, ET, (Edge + Outer) / 2, EB, LineC, W);
    for Tick in Axis.TickValues(T.WorldBounds.YMin, T.WorldBounds.YMax, T.ScaleY) do
    begin
      Y := T.WorldToScreen(PlotPoint(T.WorldBounds.XMin, Tick)).Y;
      if Tk > 0 then
      begin
        TickY := TickCenter(Y, R.Top, R.Bottom, ET, EB, WX2, WX);
        B.DrawLineAntialias(Min(Outer, Tip), TickY, Max(Outer, Tip), TickY, LineC, W);
      end;
      B.TextOut(Tip + Direction * M, Y - H / 2, Axis.LabelText(Tick, T.ScaleY),
        C, Alignment);
    end;
    C := PlotResolveColor(AxisStyle(Axis).TitleColor, C);
    DrawYCaption(Axis);
  end;

begin
  inherited DrawDecorations(B);
  M := Round(PlotMargin * RenderScale);
  E := Round(Border.Size * RenderScale);
  Transforms := TransformsFor(B.Width, B.Height, RenderScale);
  R := Transforms[xaPrimary, yaPrimary].PixelRect;
  { The axis lines are the outline of the plot area: just outside its
    pixels, flat ends, the horizontal ones closing the corners. Ticks start
    at the outer side of their line. }
  PlotAreaEdges(R, EL, ER, ET, EB);
  WX := 0;
  WX2 := 0;
  WY := 0;
  WY2 := 0;
  { Whole pixels: crisp lines and corners at every scale. }
  if FAxisX.Visible then WX := LinePixels(FAxisX, RenderScale);
  if FAxisX2.Visible then WX2 := LinePixels(FAxisX2, RenderScale);
  if FAxisY.Visible then WY := LinePixels(FAxisY, RenderScale);
  if FAxisY2.Visible then WY2 := LinePixels(FAxisY2, RenderScale);
  OldStyle := B.PenStyle;
  OldCap := B.LineCap;
  B.LineCap := pecFlat;
  try
    DrawXAxis(FAxisX, Transforms[xaPrimary, yaPrimary], EB, WX, 1);
    DrawXAxis(FAxisX2, Transforms[xaSecondary, yaPrimary], ET, WX2, -1);
    DrawYAxis(FAxisY, Transforms[xaPrimary, yaPrimary], EL, WY, -1);
    DrawYAxis(FAxisY2, Transforms[xaPrimary, yaSecondary], ER, WY2, 1);
    if FTitle.Text <> '' then
    begin
      PrepareText(B, FTitle.Font, RenderScale);
      C := ColorToBGRA(FTitle.Font.Color);
      H := B.TextSize(FTitle.Text).cy;
      if TitleClearsAxes(B.TextSize(FTitle.Text).cx, B.Width, E, R.Left, R.Right) then
        RowBottom := Round(R.Top) - M
      else
        RowBottom := E + H;
      case FTitle.Alignment of
        taLeftJustify: B.TextOut(E, RowBottom - H, FTitle.Text, C, taLeftJustify);
        taRightJustify: B.TextOut(B.Width - E, RowBottom - H,
            FTitle.Text, C, taRightJustify);
        else
          B.TextOut((R.Left + R.Right) / 2, RowBottom - H, FTitle.Text, C, taCenter);
      end;
    end;
  finally
    B.PenStyle := OldStyle;
    B.LineCap := OldCap;
  end;
end;

end.
