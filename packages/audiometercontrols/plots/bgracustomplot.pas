// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRACustomPlot;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, Types, Controls, Graphics, LMessages, LCLType,
  BCBaseCtrls, BGRABitmap, BGRABitmapTypes, BGRAPlotTypes, BGRAPlotTransform,
  BGRAPlotView, BGRAPlotCanvas, BGRAPlotShapes, BCColors;

type
  { Font of a part of the plot with the LCL ParentFont behavior: while
    ParentFont is True the font is a copy of Source (the plot font);
    changing the font sets ParentFont to False. Owned by the part, which
    publishes Font (stored when not ParentFont) and ParentFont. }
  TBGRAPlotFontLink = class
  private
    FFont, FSource: TFont;
    FParentFont, FSyncing, FOnChangeDisabled: boolean;
    FOnChange: TNotifyEvent;
    procedure FontChanged(Sender: TObject);
    procedure SetParentFont(V: boolean);
    procedure SetSource(V: TFont);
  public
    constructor Create(AOnChange: TNotifyEvent);
    destructor Destroy; override;
    procedure Assign(ASource: TBGRAPlotFontLink);
    { Font assigned by the user: ParentFont becomes False. }
    procedure SetFont(V: TFont);
    { Copies Source while ParentFont is True. Called by the plot when its
      font changes. }
    procedure Sync;
    property Font: TFont read FFont;
    property ParentFont: boolean read FParentFont write SetParentFont;
    property Source: TFont read FSource write SetSource;
    { True while the owner copies several parts at once. }
    property OnChangeDisabled: boolean read FOnChangeDisabled write FOnChangeDisabled;
  end;

  { Ring drawn on the value shown on click. Sizes in pixels at 96 DPI;
    clDefault: border from the plot font color, fill from the plot color. }
  TBGRAPlotValueTipMarker = class(TPersistent)
  private
    FColors: array[0..1] of TBCColor; // fill, border
    FSizes: array[0..1] of single;    // diameter, border width
    FOnChange: TNotifyEvent;
    function GetColor(Index: integer): TBCColor;
    procedure SetColor(Index: integer; V: TBCColor);
    function GetSize(Index: integer): single;
    procedure SetSize(Index: integer; V: single);
    procedure SubChanged(Sender: TObject);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Color: TBCColor index 0 read GetColor write SetColor;
    property BorderColor: TBCColor index 1 read GetColor write SetColor;
    { Diameter; 0 hides the marker. }
    property Size: single index 0 read GetSize write SetSize default 8;
    property BorderWidth: single index 1 read GetSize write SetSize default 1.5;
  end;

  { Label of the value shown on click, with its Marker. Colors with alpha;
    clDefault: text and border follow the font color, the background the
    plot color (the alpha of clDefault is applied). Sizes in pixels at 96
    DPI. }
  TBGRAPlotValueTip = class(TPersistent)
  private
    FColors: array[0..2] of TBCColor; // background, border, text
    FSizes: array[0..3] of single;    // padding, radius, border width, offset
    FMarker: TBGRAPlotValueTipMarker;
    FFontLink: TBGRAPlotFontLink;
    FOnChange: TNotifyEvent;
    function GetColor(Index: integer): TBCColor;
    procedure SetColor(Index: integer; V: TBCColor);
    function GetSize(Index: integer): single;
    procedure SetSize(Index: integer; V: single);
    procedure SetMarker(V: TBGRAPlotValueTipMarker);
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
    property Color: TBCColor index 0 read GetColor write SetColor;
    property BorderColor: TBCColor index 1 read GetColor write SetColor;
    property TextColor: TBCColor index 2 read GetColor write SetColor;
    { Inner padding, corner radius, outline width, distance from the point. }
    property Padding: single index 0 read GetSize write SetSize default 4;
    property Radius: single index 1 read GetSize write SetSize default 3;
    property BorderWidth: single index 2 read GetSize write SetSize default 1;
    property Offset: single index 3 read GetSize write SetSize default 8;
    property Marker: TBGRAPlotValueTipMarker read FMarker write SetMarker;
    property Font: TFont read GetFont write SetFont stored FontStored;
    property ParentFont: boolean read GetParentFont write SetParentFont default True;
  end;

  TBGRAPlotDrawEvent = procedure(Sender: TObject; ACanvas: TBGRAPlotCanvas) of object;
  { E is valid only during the call. }
  TBGRAPlotRenderErrorEvent = procedure(Sender: TObject; E: Exception) of object;
  TBGRAPlotCursorEvent = procedure(Sender: TObject; const P: TBGRAPlotPoint) of object;
  TBGRAPlotMouseEvent = procedure(Sender: TObject; const P: TBGRAPlotPoint;
    Shift: TShiftState; InsidePlot: boolean) of object;
  TBGRAPlotDrag = (pdNone, pdPan, pdWindow);
  TBGRAPlotShapeClickEvent = procedure(Sender: TObject; AShape: TBGRAPlotShape;
    const AValue: TBGRAPlotPoint) of object;

  TCustomBGRAPlot = class;

  { Border group: outer margin and rounded corners (pixels at 96 DPI). }
  TBGRAPlotBorder = class(TPersistent)
  private
    FOwner: TCustomBGRAPlot;
    function GetSize: integer;
    procedure SetSize(V: integer);
    function GetRadius: single;
    procedure SetRadius(V: single);
  protected
    function GetOwner: TPersistent; override;
  public
    constructor Create(AOwner: TCustomBGRAPlot);
    procedure Assign(Source: TPersistent); override;
  published
    { From the control edges to texts and plot area. }
    property Size: integer read GetSize write SetSize default 10;
    { Rounded corners; 0: square. On screen the corners show the parent
      color, in exports they are transparent. }
    property Radius: single read GetRadius write SetRadius;
  end;

  { Interaction group: mouse navigation and feedback. }
  TBGRAPlotInteraction = class(TPersistent)
  private
    FOwner: TCustomBGRAPlot;
    function GetFlag(Index: integer): boolean;
    procedure SetFlag(Index: integer; V: boolean);
  protected
    function GetOwner: TPersistent; override;
  public
    constructor Create(AOwner: TCustomBGRAPlot);
    procedure Assign(Source: TPersistent); override;
  published
    { False: no mouse navigation at all. }
    property Enabled: boolean index 0 read GetFlag write SetFlag default True;
    property AllowZoom: boolean index 1 read GetFlag write SetFlag default True;
    property AllowPan: boolean index 2 read GetFlag write SetFlag default True;
    { Zoom and pan stay inside the home view. }
    property LimitToHome: boolean index 3 read GetFlag write SetFlag default True;
    property Crosshair: boolean index 4 read GetFlag write SetFlag default False;
    { A click (without dragging) on a selectable shape shows its value; a
      click on empty space hides it. }
    property ShowValueOnClick: boolean index 5 read GetFlag write SetFlag default True;
  end;

  TCustomBGRAPlot = class(TBGRACustomCtrl)
  private
    FView: TBGRAPlotView;
    FHome: TBGRAPlotView;
    FPlotCanvas: TBGRAPlotCanvas;
    FShapes: TBGRAPlotShapes;
    FCache, FFrame: TBGRABitmap;
    FDirty, FPending, FCrosshair, FInteractive, FHasCursor: boolean;
    { FCache holds a failed rendering: show FRenderError until InvalidatePlot. }
    FContentFailed: boolean;
    FRenderError: string;
    FOnRenderError: TBGRAPlotRenderErrorEvent;
    FDrag: TBGRAPlotDrag;
    { The capture was lost during FDrag or a click. Win32 reports it just before the
      MouseUp that ends the drag, so the drag ends at the next event: MouseUp
      completes it, any other mouse event cancels it. }
    FDragCaptureLost: boolean;
    FWindowEnd: TBGRAPlotPoint;
    FAllowZoom, FAllowPan, FLimitNavigationToHome: boolean;
    FUpdateCount: integer;
    FRenderScale, FCacheScale: double;
    FBorderRadius: single;
    FBorderSize: integer;
    FShowValueOnClick, FHasValue, FClickPending: boolean;
    FValuePoint: TBGRAPlotPoint;
    FValueXAxis: TBGRAPlotXAxisKind;
    FValueYAxis: TBGRAPlotYAxisKind;
    FClickStart: TPoint;
    FOnShapeClick: TBGRAPlotShapeClickEvent;
    FValueTip: TBGRAPlotValueTip;
    FBorder: TBGRAPlotBorder;
    FInteraction: TBGRAPlotInteraction;
    FCursorPoint, FPanStart: TBGRAPlotPoint;
    FPanBounds: TBGRAPlotBounds;
    FPanTransform: TBGRAPlotTransform;
    FOnDrawPlot, FOnDrawOverlay: TBGRAPlotDrawEvent;
    FOnViewportChanged: TNotifyEvent;
    FOnCursorMove: TBGRAPlotCursorEvent;
    FOnWorldMouseMove: TBGRAPlotMouseEvent;
    procedure CancelDrag;
    procedure UpdateWindowEnd(X, Y: integer);
    procedure SetAllowZoom(Value: boolean);
    function GetShapes: TBGRAPlotShapes;
    function StoreShapes: boolean;
    procedure SetShapes(Value: TBGRAPlotShapes);
    procedure SetAllowPan(Value: boolean);
    procedure SetBorderRadius(Value: single);
    procedure SetBorderSize(Value: integer);
    procedure SetShowValueOnClick(Value: boolean);
    procedure SetValueTip(V: TBGRAPlotValueTip);
    procedure SetBorder(V: TBGRAPlotBorder);
    procedure SetInteraction(V: TBGRAPlotInteraction);
    procedure ClickAt(X, Y: integer);
    procedure DrawValueTip(B: TBGRABitmap; const S: TPointF;
      const ARect: TBGRAPlotPixelRect; AScale: double);
    procedure SetLimitNavigationToHome(Value: boolean);
    function ScaledBounds(const Bounds: TBGRAPlotBounds): TBGRAPlotBounds;
    { Home bounds in scale space; False if they are not valid there. }
    function ScaledHome(out Bounds: TBGRAPlotBounds): boolean;
    procedure NavigateTo(XMin, YMin, XSpan, YSpan: double);
    procedure ViewChanged(Sender: TObject);
    procedure SetView(Value: TBGRAPlotView);
    procedure SetCrosshair(Value: boolean);
    procedure SetInteractive(Value: boolean);
    procedure SetDrawPlot(Value: TBGRAPlotDrawEvent);
    procedure SetDrawOverlay(Value: TBGRAPlotDrawEvent);
    procedure PrepareCanvas(B: TBGRABitmap; AScale: double);
    procedure AbortDraw;
    procedure RenderContent(B: TBGRABitmap; AScale: double);
    procedure RenderOverlay(B: TBGRABitmap; AScale: double);
    procedure RenderFrame(S: double);
    procedure ShowRenderError(S: double);
  protected
    procedure PlotChanged(Sender: TObject);
    procedure Paint; override;
    procedure Resize; override;
    procedure Loaded; override;
    procedure FontChanged(Sender: TObject); override;
    procedure CMColorChanged(var Message: TLMessage); message CM_COLORCHANGED;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: integer); override;
    procedure MouseLeave; override;
    procedure CaptureChanged; override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: integer;
      MousePos: TPoint): boolean; override;
    procedure DblClick; override;
    function FontPixelHeight(AScale: double): integer;
    function CalculatePlotRect(AWidth, AHeight: integer; AScale: double): TRect; virtual;
    { Limits of zoom and pan, in scale space (log10 for log axes): the
      plotter applies the axis constraints here. }
    procedure ConstrainNavigation(var XMin, YMin, XSpan, YSpan: double); virtual;
    procedure DrawBackground(ACanvas: TBGRAPlotCanvas); virtual;
    procedure DrawPlot(ACanvas: TBGRAPlotCanvas); virtual;
    procedure DrawOverlay(ACanvas: TBGRAPlotCanvas); virtual;
    procedure DrawDecorations(B: TBGRABitmap); virtual;
    { Point of AShape shown for a click at Pixel: the nearest vertex of
      polylines and polygons (the data), the projection on lines, rectangles,
      arcs, Bezier curves and dimensions, the anchor of points and texts. }
    function ShapeValueAt(AShape: TBGRAPlotShape; const T: TBGRAPlotTransform;
      const Pixel: TBGRAPlotPoint): TBGRAPlotPoint; virtual;
    { Transforms of the four axis pairs for a bitmap of the given size. }
    function TransformsFor(AWidth, AHeight: integer;
      AScale: double): TBGRAPlotTransformSet;
    { All coordinate systems (data, plot area, control) for a bitmap. }
    function FramesFor(AWidth, AHeight: integer; AScale: double): TBGRAPlotFrames;
    { Drawn over the foreground shapes, inside the canvas session: legend. }
    procedure DrawForeground(ACanvas: TBGRAPlotCanvas); virtual;
    { Text of the value tip; AXAxis and AYAxis are the axes of P. }
    function ValueText(const P: TBGRAPlotPoint; AXAxis: TBGRAPlotXAxisKind;
      AYAxis: TBGRAPlotYAxisKind): string; virtual;
    { A secondary axis (vaX2 or vaY2) in scale space (log10 for log axes) as
      a function of its primary one: X2 = Offset + Factor * X, keeping
      screen positions. Factor is negative when only one of the two axes is
      inverted. Mouse navigation keeps it. }
    procedure SecondaryMap(AAxis: TBGRAPlotViewAxis; out Offset, Factor: double);
    property RenderScale: double read FRenderScale;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure BeginUpdate;
    procedure EndUpdate;
    procedure InvalidatePlot;
    procedure InvalidateOverlay;
    procedure ZoomAt(const Anchor: TBGRAPlotPoint; Factor: double);
    procedure PanBy(DX, DY: double);
    procedure NavigateToBounds(const Bounds: TBGRAPlotBounds);
    procedure ResetView;
    procedure SetHomeView;
    procedure SetPlotCursor(const P: TBGRAPlotPoint; Notify: boolean = True);
    { Shows the value tip at P (world, on the given axes), or hides it. }
    procedure ShowValue(const P: TBGRAPlotPoint;
      AYAxis: TBGRAPlotYAxisKind = yaPrimary); overload;
    procedure ShowValue(const P: TBGRAPlotPoint; AXAxis: TBGRAPlotXAxisKind;
      AYAxis: TBGRAPlotYAxisKind); overload;
    procedure HideValue;
    property HasValue: boolean read FHasValue;
    property ValuePoint: TBGRAPlotPoint read FValuePoint;
    property ValueXAxis: TBGRAPlotXAxisKind read FValueXAxis;
    property ValueYAxis: TBGRAPlotYAxisKind read FValueYAxis;
    { World/screen conversion on the given axes (primary X by default). }
    function GetTransform(AYAxis: TBGRAPlotYAxisKind = yaPrimary): TBGRAPlotTransform;
      overload;
    function GetTransform(AXAxis: TBGRAPlotXAxisKind;
      AYAxis: TBGRAPlotYAxisKind): TBGRAPlotTransform; overload;
    function GetTransforms: TBGRAPlotTransformSet;
    function GetFrames: TBGRAPlotFrames;
    function RenderToBitmap(AWidth, AHeight: integer; ADPI: integer = 96): TBGRABitmap;
    procedure ExportPNG(const Filename: string; AWidth, AHeight: integer;
      ADPI: integer = 96);
    property PlotCanvas: TBGRAPlotCanvas read FPlotCanvas;
    property HasShapes: boolean read StoreShapes;
  published
    property Align;
    property Anchors;
    property BorderSpacing;
    property Constraints;
    property Cursor;
    property Hint;
    property ParentShowHint;
    property Color;
    property Font;
    property ParentColor;
    property ParentFont;
    property PopupMenu;
    property ShowHint;
    property Visible;
    property Enabled;
    property OnClick;
    property OnDblClick;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseWheel;
    property OnResize;
    property Border: TBGRAPlotBorder read FBorder write SetBorder;
    property Interaction: TBGRAPlotInteraction read FInteraction write SetInteraction;
    property Viewport: TBGRAPlotView read FView write SetView;
    property Shapes: TBGRAPlotShapes read GetShapes write SetShapes stored StoreShapes;
    property OnShapeClick: TBGRAPlotShapeClickEvent
      read FOnShapeClick write FOnShapeClick;
    property ValueTip: TBGRAPlotValueTip read FValueTip write SetValueTip;
    { OnDrawPlot and OnDrawOverlay run while painting: they must not call
      InvalidatePlot, which would repaint forever, and should not raise (see
      OnRenderError). }
    property OnDrawPlot: TBGRAPlotDrawEvent read FOnDrawPlot write SetDrawPlot;
    property OnDrawOverlay: TBGRAPlotDrawEvent read FOnDrawOverlay write SetDrawOverlay;
    { Painting failed: the control shows the error instead of the plot. Called
      once until the error changes or a paint succeeds. RenderToBitmap and
      ExportPNG raise instead. The handler also runs while painting: it must
      not raise nor call InvalidatePlot. }
    property OnRenderError: TBGRAPlotRenderErrorEvent
      read FOnRenderError write FOnRenderError;
    property OnViewportChanged: TNotifyEvent
      read FOnViewportChanged write FOnViewportChanged;
    property OnCursorMove: TBGRAPlotCursorEvent read FOnCursorMove write FOnCursorMove;
    property OnWorldMouseMove: TBGRAPlotMouseEvent
      read FOnWorldMouseMove write FOnWorldMouseMove;
  end;

{ AColor resolved to a pixel; clDefault becomes ADefault, keeping the alpha of both. }
function PlotResolveColor(AColor: TBCCustomColor; const ADefault: TBGRAPixel): TBGRAPixel;

implementation

{$R icons/bgraploticons.res}

uses Math, BGRAGraphics, BGRAPlotMath;

function PlotResolveColor(AColor: TBCCustomColor;
  const ADefault: TBGRAPixel): TBGRAPixel;
begin
  if AColor.Kind <> scDefault then Exit(AColor.ToBGRA);
  Result := ADefault;
  Result.alpha := (ADefault.alpha * AColor.Alpha + 127) div 255;
end;

{ TBGRAPlotBorder }

constructor TBGRAPlotBorder.Create(AOwner: TCustomBGRAPlot);
begin
  inherited Create;
  FOwner := AOwner;
end;

function TBGRAPlotBorder.GetOwner: TPersistent;
begin
  Result := FOwner;
end;

procedure TBGRAPlotBorder.Assign(Source: TPersistent);
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotBorder then
  begin
    Size := TBGRAPlotBorder(Source).Size;
    Radius := TBGRAPlotBorder(Source).Radius;
  end
  else
    inherited Assign(Source);
end;

function TBGRAPlotBorder.GetSize: integer;
begin
  Result := FOwner.FBorderSize;
end;

procedure TBGRAPlotBorder.SetSize(V: integer);
begin
  FOwner.SetBorderSize(V);
end;

function TBGRAPlotBorder.GetRadius: single;
begin
  Result := FOwner.FBorderRadius;
end;

procedure TBGRAPlotBorder.SetRadius(V: single);
begin
  FOwner.SetBorderRadius(V);
end;

{ TBGRAPlotInteraction }

constructor TBGRAPlotInteraction.Create(AOwner: TCustomBGRAPlot);
begin
  inherited Create;
  FOwner := AOwner;
end;

function TBGRAPlotInteraction.GetOwner: TPersistent;
begin
  Result := FOwner;
end;

procedure TBGRAPlotInteraction.Assign(Source: TPersistent);
var
  I: integer;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotInteraction then
    for I := 0 to 5 do SetFlag(I, TBGRAPlotInteraction(Source).GetFlag(I))
  else
    inherited Assign(Source);
end;

function TBGRAPlotInteraction.GetFlag(Index: integer): boolean;
begin
  case Index of
    0: Result := FOwner.FInteractive;
    1: Result := FOwner.FAllowZoom;
    2: Result := FOwner.FAllowPan;
    3: Result := FOwner.FLimitNavigationToHome;
    4: Result := FOwner.FCrosshair;
    else
      Result := FOwner.FShowValueOnClick;
  end;
end;

procedure TBGRAPlotInteraction.SetFlag(Index: integer; V: boolean);
begin
  case Index of
    0: FOwner.SetInteractive(V);
    1: FOwner.SetAllowZoom(V);
    2: FOwner.SetAllowPan(V);
    3: FOwner.SetLimitNavigationToHome(V);
    4: FOwner.SetCrosshair(V);
    else
      FOwner.SetShowValueOnClick(V);
  end;
end;

procedure CheckTipSize(V: single);
begin
  if not PlotFinite(V) or (V < 0) or (V > 10000) then
    raise EBGRAPlotError.Create('Invalid value tip size');
end;

{ TBGRAPlotFontLink }

constructor TBGRAPlotFontLink.Create(AOnChange: TNotifyEvent);
begin
  inherited Create;
  FOnChange := AOnChange;
  FParentFont := True;
  FFont := TFont.Create;
  FFont.OnChange := @FontChanged;
end;

destructor TBGRAPlotFontLink.Destroy;
begin
  FFont.Free;
  inherited Destroy;
end;

procedure TBGRAPlotFontLink.FontChanged(Sender: TObject);
begin
  if not FSyncing then FParentFont := False;
  if Assigned(FOnChange) and not FOnChangeDisabled then FOnChange(Self);
end;

procedure TBGRAPlotFontLink.Sync;
begin
  if not FParentFont or (FSource = nil) then Exit;
  FSyncing := True;
  try
    FFont.Assign(FSource);
  finally
    FSyncing := False;
  end;
end;

procedure TBGRAPlotFontLink.SetSource(V: TFont);
begin
  FSource := V;
  Sync;
end;

procedure TBGRAPlotFontLink.SetFont(V: TFont);
begin
  FFont.Assign(V);
end;

procedure TBGRAPlotFontLink.SetParentFont(V: boolean);
begin
  if FParentFont = V then Exit;
  FParentFont := V;
  Sync;
  if Assigned(FOnChange) and not FOnChangeDisabled then FOnChange(Self);
end;

procedure TBGRAPlotFontLink.Assign(ASource: TBGRAPlotFontLink);
begin
  FSyncing := True;
  try
    FFont.Assign(ASource.FFont);
  finally
    FSyncing := False;
  end;
  FParentFont := ASource.FParentFont;
  Sync;
end;

{ TBGRAPlotValueTipMarker }

const
  TipMarkerSizes: array[0..1] of single = (8, 1.5);
  TipSizes: array[0..3] of single = (4, 3, 1, 8);

constructor TBGRAPlotValueTipMarker.Create;
const
  Alphas: array[0..1] of byte = (255, 255);
var
  I: integer;
begin
  inherited Create;
  for I := 0 to High(FColors) do
  begin
    FColors[I] := TBCColor.Create(clDefault, Alphas[I]);
    FColors[I].OnChange := @SubChanged;
  end;
  FSizes := TipMarkerSizes;
end;

destructor TBGRAPlotValueTipMarker.Destroy;
var
  I: integer;
begin
  for I := 0 to High(FColors) do FColors[I].Free;
  inherited Destroy;
end;

procedure TBGRAPlotValueTipMarker.Assign(Source: TPersistent);
var
  S: TBGRAPlotValueTipMarker;
  I: integer;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotValueTipMarker then
  begin
    S := TBGRAPlotValueTipMarker(Source);
    for I := 0 to High(FColors) do
    begin
      FColors[I].OnChange := nil;
      FColors[I].Assign(S.FColors[I]);
      FColors[I].OnChange := @SubChanged;
    end;
    FSizes := S.FSizes;
    SubChanged(Self);
  end
  else
    inherited Assign(Source);
end;

procedure TBGRAPlotValueTipMarker.SubChanged(Sender: TObject);
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

function TBGRAPlotValueTipMarker.GetColor(Index: integer): TBCColor;
begin
  Result := FColors[Index];
end;

procedure TBGRAPlotValueTipMarker.SetColor(Index: integer; V: TBCColor);
begin
  FColors[Index].Assign(V);
end;

function TBGRAPlotValueTipMarker.GetSize(Index: integer): single;
begin
  Result := FSizes[Index];
end;

procedure TBGRAPlotValueTipMarker.SetSize(Index: integer; V: single);
begin
  CheckTipSize(V);
  if FSizes[Index] = V then Exit;
  FSizes[Index] := V;
  SubChanged(Self);
end;

{ TBGRAPlotValueTip }

constructor TBGRAPlotValueTip.Create;
const
  Alphas: array[0..2] of byte = (235, 120, 255);
var
  I: integer;
begin
  inherited Create;
  for I := 0 to High(FColors) do
  begin
    FColors[I] := TBCColor.Create(clDefault, Alphas[I]);
    FColors[I].OnChange := @SubChanged;
  end;
  FSizes := TipSizes;
  FMarker := TBGRAPlotValueTipMarker.Create;
  FMarker.OnChange := @SubChanged;
  FFontLink := TBGRAPlotFontLink.Create(@SubChanged);
end;

destructor TBGRAPlotValueTip.Destroy;
var
  I: integer;
begin
  for I := 0 to High(FColors) do FColors[I].Free;
  FMarker.Free;
  FFontLink.Free;
  inherited Destroy;
end;

procedure TBGRAPlotValueTip.Assign(Source: TPersistent);
var
  S: TBGRAPlotValueTip;
  I: integer;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotValueTip then
  begin
    S := TBGRAPlotValueTip(Source);
    for I := 0 to High(FColors) do
    begin
      FColors[I].OnChange := nil;
      FColors[I].Assign(S.FColors[I]);
      FColors[I].OnChange := @SubChanged;
    end;
    FSizes := S.FSizes;
    FMarker.OnChange := nil;
    FMarker.Assign(S.FMarker);
    FMarker.OnChange := @SubChanged;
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

procedure TBGRAPlotValueTip.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotValueTip.SubChanged(Sender: TObject);
begin
  Changed;
end;

function TBGRAPlotValueTip.GetColor(Index: integer): TBCColor;
begin
  Result := FColors[Index];
end;

procedure TBGRAPlotValueTip.SetColor(Index: integer; V: TBCColor);
begin
  FColors[Index].Assign(V);
end;

function TBGRAPlotValueTip.GetSize(Index: integer): single;
begin
  Result := FSizes[Index];
end;

procedure TBGRAPlotValueTip.SetSize(Index: integer; V: single);
begin
  CheckTipSize(V);
  if FSizes[Index] = V then Exit;
  FSizes[Index] := V;
  Changed;
end;

procedure TBGRAPlotValueTip.SetMarker(V: TBGRAPlotValueTipMarker);
begin
  FMarker.Assign(V);
end;

function TBGRAPlotValueTip.GetFont: TFont;
begin
  Result := FFontLink.Font;
end;

procedure TBGRAPlotValueTip.SetFont(V: TFont);
begin
  FFontLink.SetFont(V);
end;

function TBGRAPlotValueTip.GetParentFont: boolean;
begin
  Result := FFontLink.ParentFont;
end;

procedure TBGRAPlotValueTip.SetParentFont(V: boolean);
begin
  FFontLink.ParentFont := V;
end;

function TBGRAPlotValueTip.FontStored: boolean;
begin
  Result := not FFontLink.ParentFont;
end;

{ Closest point to P on the segment AB (screen coordinates). }
function ClosestOnSegment(const P, A, B: TBGRAPlotPoint): TBGRAPlotPoint;
var
  DX, DY, L2, T: double;
begin
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  L2 := DX * DX + DY * DY;
  if L2 <= 0 then Exit(A);
  T := EnsureRange(((P.X - A.X) * DX + (P.Y - A.Y) * DY) / L2, 0, 1);
  Result := PlotPoint(A.X + T * DX, A.Y + T * DY);
end;

constructor TCustomBGRAPlot.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FView := TBGRAPlotView.Create(Self);
  FView.OnChange := @ViewChanged;
  FHome := TBGRAPlotView.Create;
  FHome.Assign(FView);
  FPlotCanvas := TBGRAPlotCanvas.Create;
  FCache := TBGRABitmap.Create;
  FFrame := TBGRABitmap.Create;
  FDirty := True;
  FInteractive := True;
  FAllowZoom := True;
  FAllowPan := True;
  FLimitNavigationToHome := True;
  FBorderSize := 10;
  FShowValueOnClick := True;
  FBorder := TBGRAPlotBorder.Create(Self);
  FInteraction := TBGRAPlotInteraction.Create(Self);
  FValueTip := TBGRAPlotValueTip.Create;
  FValueTip.OnChange := @PlotChanged;
  FValueTip.FontLink.Source := Font;
  Color := clWhite;
  Width := 400;
  Height := 260;
  ControlStyle := ControlStyle + [csOpaque];
end;

destructor TCustomBGRAPlot.Destroy;
begin
  FreeAndNil(FShapes);
  FreeAndNil(FValueTip);
  FInteraction.Free;
  FBorder.Free;
  FPlotCanvas.Free;
  FFrame.Free;
  FCache.Free;
  FreeAndNil(FHome);
  FView.Free;
  inherited Destroy;
end;

function SameScaleSetup(A, B: TBGRAPlotView): boolean;
var
  Axis: TBGRAPlotViewAxis;
begin
  Result := A.Aspect = B.Aspect;
  for Axis := Low(Axis) to High(Axis) do
    Result := Result and (A.Scales[Axis] = B.Scales[Axis]);
end;

procedure TCustomBGRAPlot.ViewChanged(Sender: TObject);
begin
  InvalidatePlot;
  if csLoading in ComponentState then Exit;
  { A new scale kind, aspect or custom function makes the current view the
    home view: the old home may be outside the domain of the new scale.
    Zoom and pan change only the ranges and keep the home view. }
  if (FHome <> nil) and not SameScaleSetup(FView, FHome) then FHome.Assign(FView);
  if Assigned(FOnViewportChanged) then FOnViewportChanged(Self);
end;

procedure TCustomBGRAPlot.PlotChanged(Sender: TObject);
begin
  InvalidatePlot;
end;

function TCustomBGRAPlot.GetShapes: TBGRAPlotShapes;
begin
  if FShapes = nil then
  begin
    FShapes := TBGRAPlotShapes.Create(Self);
    FShapes.OnChange := @PlotChanged;
  end;
  Result := FShapes;
end;

function TCustomBGRAPlot.StoreShapes: boolean;
begin
  Result := (FShapes <> nil) and (FShapes.Count > 0);
end;

procedure TCustomBGRAPlot.SetShapes(Value: TBGRAPlotShapes);
begin
  if Value = nil then
  begin
    FreeAndNil(FShapes);
    InvalidatePlot;
  end
  else
    GetShapes.Assign(Value);
end;

procedure TCustomBGRAPlot.SetAllowPan(Value: boolean);
begin
  FAllowPan := Value;
  if not Value and (FDrag = pdPan) then CancelDrag;
end;

procedure TCustomBGRAPlot.SetBorderRadius(Value: single);
begin
  if not PlotFinite(Value) or (Value < 0) or (Value > 10000) then
    raise EBGRAPlotError.Create('Invalid border radius');
  if FBorderRadius = Value then Exit;
  FBorderRadius := Value;
  InvalidatePlot;
end;

procedure TCustomBGRAPlot.SetBorderSize(Value: integer);
begin
  if (Value < 0) or (Value > 10000) then
    raise EBGRAPlotError.Create('Invalid border size');
  if FBorderSize = Value then Exit;
  FBorderSize := Value;
  InvalidatePlot;
end;

procedure TCustomBGRAPlot.SetAllowZoom(Value: boolean);
begin
  FAllowZoom := Value;
  if not Value and (FDrag = pdWindow) then CancelDrag;
end;

procedure TCustomBGRAPlot.SetLimitNavigationToHome(Value: boolean);
var
  B: TBGRAPlotBounds;
begin
  if FLimitNavigationToHome = Value then Exit;
  FLimitNavigationToHome := Value;
  if Value and not (csLoading in ComponentState) then
  try
    B := ScaledBounds(FView.Bounds);
    NavigateTo(B.XMin, B.YMin, B.XMax - B.XMin, B.YMax - B.YMin);
  except
    FLimitNavigationToHome := False;
    raise;
  end;
end;

function TCustomBGRAPlot.ScaledBounds(const Bounds: TBGRAPlotBounds): TBGRAPlotBounds;
begin
  Result := PlotBounds(PlotScaleForward(Bounds.XMin, FView.Scales[vaX]),
    PlotScaleForward(Bounds.YMin, FView.Scales[vaY]),
    PlotScaleForward(Bounds.XMax, FView.Scales[vaX]),
    PlotScaleForward(Bounds.YMax, FView.Scales[vaY]));
end;

function TCustomBGRAPlot.ScaledHome(out Bounds: TBGRAPlotBounds): boolean;
begin
  try
    Bounds := ScaledBounds(FHome.Bounds);
  except
    on EBGRAPlotError do Exit(False);
    on EMathError do Exit(False);
  end;
  Result := PlotFinite(Bounds.XMin) and PlotFinite(Bounds.XMax) and
    PlotFinite(Bounds.YMin) and PlotFinite(Bounds.YMax) and
    (Bounds.XMax > Bounds.XMin) and (Bounds.YMax > Bounds.YMin);
end;

procedure TCustomBGRAPlot.SecondaryMap(AAxis: TBGRAPlotViewAxis;
  out Offset, Factor: double);
var
  Lo, Hi, Lo2, Hi2: double;
  P, S: TBGRAPlotScale;
  Primary: TBGRAPlotViewAxis;
begin
  if AAxis = vaX2 then
  begin
    Primary := vaX;
    P := FView.Scales[vaX];
    S := FView.Scales[vaX2];
    Lo := P.Forward(FView.XMin);
    Hi := P.Forward(FView.XMax);
    Lo2 := S.Forward(FView.X2Min);
    Hi2 := S.Forward(FView.X2Max);
  end
  else if AAxis = vaY2 then
  begin
    Primary := vaY;
    P := FView.Scales[vaY];
    S := FView.Scales[vaY2];
    Lo := P.Forward(FView.YMin);
    Hi := P.Forward(FView.YMax);
    Lo2 := S.Forward(FView.Y2Min);
    Hi2 := S.Forward(FView.Y2Max);
  end
  else
  begin
    Offset := 0;
    Factor := 1;
    Exit;
  end;
  Factor := (Hi2 - Lo2) / (Hi - Lo);
  if (AAxis in FView.Inverted) <> (Primary in FView.Inverted) then
  begin
    { The low end of one axis faces the high end of the other. }
    Factor := -Factor;
    Offset := Hi2 - Factor * Lo;
  end
  else
    Offset := Lo2 - Factor * Lo;
end;

procedure TCustomBGRAPlot.NavigateTo(XMin, YMin, XSpan, YSpan: double);
var
  Home, Secondary: TBGRAPlotBounds;
  OX, FX, OY, FY, A, B: double;

  procedure Constrain(var Origin, Span: double; Low, High: double);
  begin
    Span := Min(Span, High - Low);
    Origin := EnsureRange(Origin, Low, High - Span);
  end;

  { Doubles resolve about 16 digits: a narrower span would collapse the
    bounds (and leave no room for distinct ticks), so zoom stops there. }
  procedure KeepResolvable(var Origin, Span: double);
  var
    M: double;
  begin
    M := Max(Max(Abs(Origin), Abs(Origin + Span)) * 1e-10, 1e-290);
    if Span >= M then Exit;
    Origin := Origin + Span / 2 - M / 2;
    Span := M;
  end;

begin
  if not (PlotFinite(XMin) and PlotFinite(YMin) and PlotFinite(XSpan) and
    PlotFinite(YSpan)) or (XSpan <= 0) or (YSpan <= 0) then
    raise EBGRAPlotError.Create('Invalid navigation bounds');
  KeepResolvable(XMin, XSpan);
  KeepResolvable(YMin, YSpan);
  // A home not valid in the current scales does not limit navigation.
  if FLimitNavigationToHome and ScaledHome(Home) then
  begin
    Constrain(XMin, XSpan, Home.XMin, Home.XMax);
    Constrain(YMin, YSpan, Home.YMin, Home.YMax);
  end;
  ConstrainNavigation(XMin, YMin, XSpan, YSpan);
  // Clamp in scale space before inverse logs; preserve spans even for distant pans.
  // The secondary axes follow the primary ones with the same mapping.
  SecondaryMap(vaX2, OX, FX);
  SecondaryMap(vaY2, OY, FY);
  // With a negative factor the ends of a secondary axis swap.
  A := OX + FX * XMin;
  B := OX + FX * (XMin + XSpan);
  Secondary.XMin := PlotScaleInverse(Min(A, B), FView.Scales[vaX2]);
  Secondary.XMax := PlotScaleInverse(Max(A, B), FView.Scales[vaX2]);
  A := OY + FY * YMin;
  B := OY + FY * (YMin + YSpan);
  Secondary.YMin := PlotScaleInverse(Min(A, B), FView.Scales[vaY2]);
  Secondary.YMax := PlotScaleInverse(Max(A, B), FView.Scales[vaY2]);
  FView.SetRanges(PlotBounds(PlotScaleInverse(XMin, FView.Scales[vaX]),
    PlotScaleInverse(YMin, FView.Scales[vaY]), PlotScaleInverse(XMin +
    XSpan, FView.Scales[vaX]), PlotScaleInverse(YMin + YSpan, FView.Scales[vaY])),
    Secondary);
end;

procedure TCustomBGRAPlot.ConstrainNavigation(var XMin, YMin, XSpan, YSpan: double);
begin
end;

procedure TCustomBGRAPlot.SetView(Value: TBGRAPlotView);
begin
  FView.Assign(Value);
end;

procedure TCustomBGRAPlot.SetDrawPlot(Value: TBGRAPlotDrawEvent);
begin
  FOnDrawPlot := Value;
  InvalidatePlot;
end;

procedure TCustomBGRAPlot.SetDrawOverlay(Value: TBGRAPlotDrawEvent);
begin
  FOnDrawOverlay := Value;
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.SetInteractive(Value: boolean);
begin
  FInteractive := Value;
  if not Value then CancelDrag;
end;

procedure TCustomBGRAPlot.SetCrosshair(Value: boolean);
begin
  if FCrosshair = Value then Exit;
  FCrosshair := Value;
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.BeginUpdate;
begin
  Inc(FUpdateCount);
end;

procedure TCustomBGRAPlot.EndUpdate;
begin
  if FUpdateCount = 0 then raise EBGRAPlotError.Create('Unbalanced EndUpdate');
  Dec(FUpdateCount);
  if (FUpdateCount = 0) and FPending then
  begin
    FPending := False;
    Invalidate;
  end;
end;

procedure TCustomBGRAPlot.InvalidatePlot;
begin
  FDirty := True;
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.InvalidateOverlay;
begin
  if FUpdateCount > 0 then FPending := True
  else
    Invalidate;
end;

procedure TCustomBGRAPlot.Resize;
begin
  inherited Resize;
  InvalidatePlot;
end;

procedure TCustomBGRAPlot.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  if FValueTip <> nil then FValueTip.FontLink.Sync;
  InvalidatePlot;
end;

procedure TCustomBGRAPlot.CMColorChanged(var Message: TLMessage);
begin
  inherited;
  InvalidatePlot;
end;

procedure TCustomBGRAPlot.Loaded;
begin
  inherited Loaded;
  SetHomeView;
  InvalidatePlot;
end;

procedure TCustomBGRAPlot.SetHomeView;
begin
  // Capture the complete useful area after fitting, including the desired margin.
  FHome.Assign(FView);
end;

procedure TCustomBGRAPlot.ResetView;
begin
  FView.Assign(FHome);
end;

function TCustomBGRAPlot.FontPixelHeight(AScale: double): integer;
begin
  if Font.Size <> 0 then Result := Max(1, Round(Abs(Font.Size) * 96 / 72 * AScale))
  else
    Result := Max(1, Round(13 * AScale));
end;

function TCustomBGRAPlot.CalculatePlotRect(AWidth, AHeight: integer;
  AScale: double): TRect;
var
  E: integer;
begin
  { Without axes and title the plot area fills the control inside the
    outer margin. }
  E := Round(FBorderSize * AScale);
  Result := Rect(E, E, Max(E + 1, AWidth - E), Max(E + 1, AHeight - E));
end;

function TCustomBGRAPlot.TransformsFor(AWidth, AHeight: integer;
  AScale: double): TBGRAPlotTransformSet;
var
  T: TBGRAPlotTransform;
  B: TBGRAPlotBounds;
begin
  T := Default(TBGRAPlotTransform);
  T.Configure(FView.Bounds, CalculatePlotRect(AWidth, AHeight, AScale),
    FView.Aspect, FView.Scales[vaX], FView.Scales[vaY], vaX in FView.Inverted,
    vaY in FView.Inverted);
  B := FView.SecondaryBounds;
  Result[xaPrimary, yaPrimary] := T;
  Result[xaPrimary, yaSecondary] :=
    T.WithY(B.YMin, B.YMax, FView.Scales[vaY2], vaY2 in FView.Inverted);
  Result[xaSecondary, yaPrimary] :=
    T.WithX(B.XMin, B.XMax, FView.Scales[vaX2], vaX2 in FView.Inverted);
  Result[xaSecondary, yaSecondary] :=
    Result[xaSecondary, yaPrimary].WithY(B.YMin, B.YMax, FView.Scales[vaY2],
    vaY2 in FView.Inverted);
end;

function TCustomBGRAPlot.FramesFor(AWidth, AHeight: integer;
  AScale: double): TBGRAPlotFrames;
begin
  Result.Data := TransformsFor(AWidth, AHeight, AScale);
  Result.PlotArea := Result.Data[xaPrimary, yaPrimary].Fractions;
  Result.Control := Default(TBGRAPlotTransform);
  Result.Control.Configure(PlotBounds(0, 0, 1, 1), Rect(0, 0, AWidth, AHeight));
end;

function TCustomBGRAPlot.GetFrames: TBGRAPlotFrames;
begin
  Result := FramesFor(Max(1, ClientWidth), Max(1, ClientHeight),
    Font.PixelsPerInch / 96);
end;

procedure TCustomBGRAPlot.DrawForeground(ACanvas: TBGRAPlotCanvas);
begin
end;

function TCustomBGRAPlot.GetTransforms: TBGRAPlotTransformSet;
begin
  Result := TransformsFor(Max(1, ClientWidth), Max(1, ClientHeight),
    Font.PixelsPerInch / 96);
end;

function TCustomBGRAPlot.GetTransform(AXAxis: TBGRAPlotXAxisKind;
  AYAxis: TBGRAPlotYAxisKind): TBGRAPlotTransform;
begin
  Result := GetTransforms[AXAxis, AYAxis];
end;

function TCustomBGRAPlot.GetTransform(AYAxis: TBGRAPlotYAxisKind): TBGRAPlotTransform;
begin
  Result := GetTransform(xaPrimary, AYAxis);
end;

procedure TCustomBGRAPlot.PrepareCanvas(B: TBGRABitmap; AScale: double);
begin
  FPlotCanvas.PixelScale := AScale;
  FPlotCanvas.Pen.Color := ColorToBGRA(Font.Color);
  FPlotCanvas.Pen.Width := AScale;
  FPlotCanvas.Pen.Visible := True;
  FPlotCanvas.Pen.Style := BGRAGraphics.psSolid;
  FPlotCanvas.Pen.Cap := pecRound;
  FPlotCanvas.Pen.Join := pjsRound;
  FPlotCanvas.Brush.Visible := False;
  FPlotCanvas.Brush.Style := BGRAGraphics.bsSolid;
  FPlotCanvas.Brush.BackgroundColor := BGRAPixelTransparent;
  FPlotCanvas.Brush.PatternSize := 8;
  FPlotCanvas.Brush.PatternWidth := 1;
  FPlotCanvas.Brush.Color := BGRAPixelTransparent;
  FPlotCanvas.MarkerSize := 5 * AScale;
  FPlotCanvas.Marker := pmCircle;
  FPlotCanvas.Font.Name := Font.Name;
  FPlotCanvas.Font.Height := FontPixelHeight(AScale);
  FPlotCanvas.Font.Color := ColorToBGRA(Font.Color);
  FPlotCanvas.Font.Style := Font.Style;
  FPlotCanvas.Font.Rotation := 0;
  FPlotCanvas.Font.Alignment := taLeftJustify;
  FPlotCanvas.Font.Layout := BGRAGraphics.tlTop;
  FPlotCanvas.BeginDraw(B, FView.Bounds,
    CalculatePlotRect(B.Width, B.Height, AScale), FView.Aspect,
    FView.Scales[vaX], FView.Scales[vaY], vaX in FView.Inverted,
    vaY in FView.Inverted);
  try
    FPlotCanvas.SetSecondary(FView.SecondaryBounds, FView.Scales[vaX2],
      FView.Scales[vaY2], vaX2 in FView.Inverted, vaY2 in FView.Inverted);
  except
    FPlotCanvas.EndDraw;
    raise;
  end;
end;

{ Ends the canvas session after an exception. A SaveState left open by the
  failed drawing must not replace the original error. }
procedure TCustomBGRAPlot.AbortDraw;
begin
  try
    FPlotCanvas.EndDraw;
  except
    on EBGRAPlotError do ;
  end;
end;

procedure TCustomBGRAPlot.RenderContent(B: TBGRABitmap; AScale: double);
begin
  FRenderScale := AScale;
  if FBorderRadius > 0 then
  begin
    B.FillTransparent;
    B.FillRoundRectAntialias(-0.5, -0.5, B.Width - 0.5, B.Height - 0.5,
      FBorderRadius * AScale, FBorderRadius * AScale, ColorToBGRA(Color));
  end
  else
    B.Fill(ColorToBGRA(Color));
  PrepareCanvas(B, AScale);
  try
    DrawBackground(FPlotCanvas);
    DrawPlot(FPlotCanvas);
    if Assigned(FOnDrawPlot) then FOnDrawPlot(Self, FPlotCanvas);
    if FShapes <> nil then FShapes.DrawLayer(FPlotCanvas, AScale, slForeground);
    DrawForeground(FPlotCanvas);
  except
    AbortDraw;
    raise;
  end;
  FPlotCanvas.EndDraw;
  DrawDecorations(B);
end;

procedure TCustomBGRAPlot.RenderOverlay(B: TBGRABitmap; AScale: double);
var
  S: TPointF;
  R: TBGRAPlotPixelRect;
  T: TBGRAPlotTransform;
begin
  FRenderScale := AScale;
  PrepareCanvas(B, AScale);
  try
    DrawOverlay(FPlotCanvas);
    if Assigned(FOnDrawOverlay) then FOnDrawOverlay(Self, FPlotCanvas);
  except
    AbortDraw;
    raise;
  end;
  FPlotCanvas.EndDraw;
  if not FHasValue then Exit;
  T := TransformsFor(B.Width, B.Height, AScale)[FValueXAxis, FValueYAxis];
  if not T.ValidPoint(FValuePoint) then Exit;
  R := T.PixelRect;
  with T.WorldToScreen(FValuePoint) do S := PointF(X, Y);
  { Only while the point is inside the visible plot area. }
  if (S.X < R.Left - 0.5) or (S.X > R.Right + 0.5) or (S.Y < R.Top - 0.5) or
    (S.Y > R.Bottom + 0.5) then Exit;
  DrawValueTip(B, S, R, AScale);
end;

procedure TCustomBGRAPlot.DrawValueTip(B: TBGRABitmap; const S: TPointF;
  const ARect: TBGRAPlotPixelRect; AScale: double);
var
  Tip: TBGRAPlotValueTip;
  Txt: string;
  Fg, Bg: TBGRAPixel;
  Sz: TSize;
  Pad, Gap, Rad, X, Y, W, H, MR: single;
  F: TFont;
begin
  Tip := FValueTip;
  Txt := ValueText(FValuePoint, FValueXAxis, FValueYAxis);
  Fg := ColorToBGRA(ColorToRGB(Font.Color));
  Bg := ColorToBGRA(ColorToRGB(Color));
  { Marker: ring on the point. }
  MR := Tip.Marker.Size * AScale / 2;
  if MR > 0 then
    B.EllipseAntialias(S.X, S.Y, MR, MR, PlotResolveColor(Tip.Marker.BorderColor, Fg),
      Tip.Marker.BorderWidth * AScale, PlotResolveColor(Tip.Marker.Color, Bg));
  if Txt = '' then Exit;
  F := Tip.Font;
  B.FontName := F.Name;
  if F.Size <> 0 then B.FontHeight := Max(1, Round(Abs(F.Size) * 96 / 72 * AScale))
  else
    B.FontHeight := Max(1, Round(13 * AScale));
  B.FontStyle := F.Style;
  Sz := B.TextSize(Txt);
  Pad := Tip.Padding * AScale;
  Gap := Tip.Offset * AScale;
  Rad := Tip.Radius * AScale;
  W := Sz.cx + 2 * Pad;
  H := Sz.cy + 2 * Pad;
  { Above right of the point, flipped to stay inside the plot area. }
  X := S.X + Gap;
  if X + W > ARect.Right then X := S.X - Gap - W;
  X := Max(X, ARect.Left);
  Y := S.Y - Gap - H;
  if Y < ARect.Top then Y := S.Y + Gap;
  { The label follows its own font color. }
  Fg := ColorToBGRA(ColorToRGB(F.Color));
  B.FillRoundRectAntialias(X, Y, X + W, Y + H, Rad, Rad,
    PlotResolveColor(Tip.Color, Bg));
  if Tip.BorderWidth > 0 then
    B.RoundRectAntialias(X, Y, X + W, Y + H, Rad, Rad,
      PlotResolveColor(Tip.BorderColor, Fg), Tip.BorderWidth * AScale);
  B.TextOut(X + Pad, Y + Pad, Txt, PlotResolveColor(Tip.TextColor, Fg));
end;

function TCustomBGRAPlot.ValueText(const P: TBGRAPlotPoint;
  AXAxis: TBGRAPlotXAxisKind; AYAxis: TBGRAPlotYAxisKind): string;
begin
  Result := FormatFloat('0.###', P.X) + '; ' + FormatFloat('0.###', P.Y);
end;

function TCustomBGRAPlot.ShapeValueAt(AShape: TBGRAPlotShape;
  const T: TBGRAPlotTransform; const Pixel: TBGRAPlotPoint): TBGRAPlotPoint;
var
  V, E: TBGRAPlotPoints;
  Seg: TBGRAPlotSegment;
  Bd: TBGRAPlotBounds;
  I: integer;
  D, Best: double;
  C, Q: TBGRAPlotPoint;
begin
  V := AShape.Vertices.Points;
  Result := T.ScreenToWorld(Pixel);
  if Length(V) = 0 then Exit;
  case AShape.Kind of
    shPoint, shText: Result := V[0];
    shPolyline, shPolygon:
    begin
      { Nearest vertex: the data point, not an interpolation. }
      Best := Infinity;
      for I := 0 to High(V) do
        if T.ValidPoint(V[I]) then
        begin
          D := PlotDistance(T.WorldToScreen(V[I]), Pixel);
          if D < Best then
          begin
            Best := D;
            Result := V[I];
          end;
        end;
    end;
    shLine, shInfiniteLine, shRectangle, shArc, shBezier, shDimension:
    begin
      E := nil;
      if (AShape.Kind in [shLine, shDimension]) and (Length(V) >= 2) then
        E := [V[0], V[1]]
      else if AShape.Kind in [shArc, shBezier] then E := AShape.Path
      else if (AShape.Kind = shInfiniteLine) and (Length(V) >= 2) and
        PlotClipInfiniteLine(V[0], V[1], T.WorldBounds, Seg) then E := [Seg.A, Seg.B]
      else if (AShape.Kind = shRectangle) and AShape.Bounds(Bd) then
        E := [PlotPoint(Bd.XMin, Bd.YMin), PlotPoint(Bd.XMax, Bd.YMin),
          PlotPoint(Bd.XMax, Bd.YMax), PlotPoint(Bd.XMin, Bd.YMax),
          PlotPoint(Bd.XMin, Bd.YMin)];
      Best := Infinity;
      for I := 1 to High(E) do
        if T.ValidPoint(E[I - 1]) and T.ValidPoint(E[I]) then
        begin
          Q := ClosestOnSegment(Pixel, T.WorldToScreen(E[I - 1]),
            T.WorldToScreen(E[I]));
          D := PlotDistance(Q, Pixel);
          if D < Best then
          begin
            Best := D;
            C := Q;
          end;
        end;
      if Best < Infinity then Result := T.ScreenToWorld(C);
    end;
  end;
end;

procedure TCustomBGRAPlot.ShowValue(const P: TBGRAPlotPoint;
  AYAxis: TBGRAPlotYAxisKind);
begin
  ShowValue(P, xaPrimary, AYAxis);
end;

procedure TCustomBGRAPlot.ShowValue(const P: TBGRAPlotPoint;
  AXAxis: TBGRAPlotXAxisKind; AYAxis: TBGRAPlotYAxisKind);
begin
  if not PlotPointFinite(P) then Exit;
  FValuePoint := P;
  FValueXAxis := AXAxis;
  FValueYAxis := AYAxis;
  FHasValue := True;
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.HideValue;
begin
  if not FHasValue then Exit;
  FHasValue := False;
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.SetBorder(V: TBGRAPlotBorder);
begin
  FBorder.Assign(V);
end;

procedure TCustomBGRAPlot.SetInteraction(V: TBGRAPlotInteraction);
begin
  FInteraction.Assign(V);
end;

procedure TCustomBGRAPlot.SetValueTip(V: TBGRAPlotValueTip);
begin
  FValueTip.Assign(V);
end;

procedure TCustomBGRAPlot.SetShowValueOnClick(Value: boolean);
begin
  FShowValueOnClick := Value;
  if not Value then HideValue;
end;

procedure TCustomBGRAPlot.ClickAt(X, Y: integer);
var
  T: TBGRAPlotFrames;
  ST: TBGRAPlotTransform;
  Shape: TBGRAPlotShape;
  Pixel, P: TBGRAPlotPoint;
begin
  if FShapes = nil then Shape := nil
  else
  begin
    T := GetFrames;
    Pixel := PlotPoint(X, Y);
    Shape := FShapes.ShapeAtPixels(T, Pixel, 5 * Font.PixelsPerInch /
      96, Font.PixelsPerInch / 96);
  end;
  if Shape = nil then
  begin
    HideValue;
    Exit;
  end;
  case Shape.Coordinates of
    pcPlotArea: ST := T.PlotArea;
    pcControl: ST := T.Control;
    else
      ST := T.Data[Shape.XAxis, Shape.YAxis];
  end;
  P := ShapeValueAt(Shape, ST, Pixel);
  { Screen notes have no data value; OnShapeClick gets their fractions. }
  if Shape.Coordinates = pcData then
  begin
    if FShowValueOnClick then ShowValue(P, Shape.XAxis, Shape.YAxis);
  end
  else
    HideValue;
  if Assigned(FOnShapeClick) then FOnShapeClick(Self, Shape, P);
end;

procedure TCustomBGRAPlot.ShowRenderError(S: double);
var
  R: TRect;
begin
  FFrame.SetSize(ClientWidth, ClientHeight);
  FFrame.Fill(ColorToBGRA(ColorToRGB(Color)));
  FFrame.FontName := Font.Name;
  FFrame.FontHeight := Max(1, Round(13 * S));
  FFrame.FontStyle := [];
  R := Rect(0, 0, FFrame.Width, FFrame.Height);
  InflateRect(R, -Round(6 * S), -Round(6 * S));
  if (R.Right > R.Left) and (R.Bottom > R.Top) then
    FFrame.TextRect(R, FRenderError, taLeftJustify, BGRAGraphics.tlTop,
      ColorToBGRA(ColorToRGB(Font.Color)));
  FFrame.Draw(Canvas, 0, 0, True);
end;

procedure TCustomBGRAPlot.Paint;
var
  S: double;
  Msg: string;
  IsNew: boolean;
begin
  if (ClientWidth <= 0) or (ClientHeight <= 0) then Exit;
  S := Font.PixelsPerInch / 96;
  if S <> FCacheScale then
  begin
    FCacheScale := S;
    FDirty := True;
  end;
  if (FCache.Width <> ClientWidth) or (FCache.Height <> ClientHeight) then
  begin
    FCache.SetSize(ClientWidth, ClientHeight);
    FDirty := True;
  end;
  if FContentFailed and not FDirty then
  begin
    ShowRenderError(S);
    Exit;
  end;
  { An exception leaving Paint would come back at every repaint. }
  try
    RenderFrame(S);
    FRenderError := '';
  except
    on E: Exception do
    begin
      Msg := E.ClassName + ': ' + E.Message;
      IsNew := Msg <> FRenderError;
      FRenderError := Msg;
      ShowRenderError(S);
      if IsNew and Assigned(FOnRenderError) then FOnRenderError(Self, E);
    end;
  end;
end;

procedure TCustomBGRAPlot.RenderFrame(S: double);
begin
  if FDirty then
  begin
    FDirty := False;
    FContentFailed := True;
    RenderContent(FCache, S);
    FContentFailed := False;
  end;
  if FBorderRadius > 0 then
  begin
    { The control is opaque: the corners outside the radius show the parent. }
    FFrame.SetSize(FCache.Width, FCache.Height);
    if Parent <> nil then
      FFrame.Fill(ColorToBGRA(ColorToRGB(Parent.GetColorResolvingParent)))
    else
      FFrame.Fill(ColorToBGRA(ColorToRGB(clBtnFace)));
    FFrame.PutImage(0, 0, FCache, dmDrawWithTransparency);
  end
  else
    FFrame.Assign(FCache);
  RenderOverlay(FFrame, S);
  if (FDrag = pdWindow) and not FDragCaptureLost then
    FFrame.RectangleWithin(Min(FPanStart.X, FWindowEnd.X),
      Min(FPanStart.Y, FWindowEnd.Y),
      Max(FPanStart.X, FWindowEnd.X), Max(FPanStart.Y, FWindowEnd.Y),
      BGRA(40, 100, 200), 1, BGRA(40, 100, 200, 40));
  FFrame.Draw(Canvas, 0, 0, True);
end;

procedure TCustomBGRAPlot.DrawBackground(ACanvas: TBGRAPlotCanvas);
begin
end;

procedure TCustomBGRAPlot.DrawPlot(ACanvas: TBGRAPlotCanvas);
begin
  if FShapes <> nil then FShapes.DrawLayer(ACanvas, RenderScale, slBackground);
end;

procedure TCustomBGRAPlot.DrawDecorations(B: TBGRABitmap);
begin
end;

procedure TCustomBGRAPlot.DrawOverlay(ACanvas: TBGRAPlotCanvas);
var
  B: TBGRAPlotBounds;
begin
  if not (FCrosshair and FHasCursor) then Exit;
  B := FView.Bounds;
  ACanvas.Pen.Color := BGRA(90, 100, 110, 150);
  ACanvas.Line(FCursorPoint.X, B.YMin, FCursorPoint.X, B.YMax);
  ACanvas.Line(B.XMin, FCursorPoint.Y, B.XMax, FCursorPoint.Y);
end;

function TCustomBGRAPlot.RenderToBitmap(AWidth, AHeight: integer;
  ADPI: integer): TBGRABitmap;
var
  OldScale: double;
begin
  if (AWidth <= 0) or (AHeight <= 0) or (ADPI <= 0) then
    raise EBGRAPlotError.Create('Export dimensions and DPI must be positive');
  Result := TBGRABitmap.Create(AWidth, AHeight);
  OldScale := FRenderScale;
  try
    try
      RenderContent(Result, ADPI / 96);
      RenderOverlay(Result, ADPI / 96);
    except
      FreeAndNil(Result);
      raise;
    end;
  finally
    FRenderScale := OldScale;
  end;
end;

procedure TCustomBGRAPlot.ExportPNG(const Filename: string;
  AWidth, AHeight: integer; ADPI: integer);
var
  B: TBGRABitmap;
begin
  B := RenderToBitmap(AWidth, AHeight, ADPI);
  try
    B.SaveToFileUTF8(Filename, ifPng);
  finally
    B.Free;
  end;
end;

procedure TCustomBGRAPlot.ZoomAt(const Anchor: TBGRAPlotPoint; Factor: double);
var
  B, Home: TBGRAPlotBounds;
  AX, AY, DX, DY: double;
begin
  if not PlotFinite(Factor) or (Factor <= 0) or not PlotPointFinite(Anchor) then
    raise EBGRAPlotError.Create('Invalid zoom');
  B := ScaledBounds(FView.Bounds);
  AX := PlotScaleForward(Anchor.X, FView.Scales[vaX]);
  AY := PlotScaleForward(Anchor.Y, FView.Scales[vaY]);
  DX := B.XMax - B.XMin;
  DY := B.YMax - B.YMin;
  if FLimitNavigationToHome and ScaledHome(Home) then
  begin
    Factor := Max(Factor, Max(DX / (Home.XMax - Home.XMin), DY /
      (Home.YMax - Home.YMin)));
  end;
  NavigateTo(AX + (B.XMin - AX) / Factor, AY + (B.YMin - AY) / Factor,
    DX / Factor, DY / Factor);
end;

procedure TCustomBGRAPlot.PanBy(DX, DY: double);
var
  B: TBGRAPlotBounds;
begin
  if not PlotFinite(DX) or not PlotFinite(DY) then
    raise EBGRAPlotError.Create('Pan offsets must be finite');
  B := ScaledBounds(FView.Bounds);
  NavigateTo(B.XMin + DX, B.YMin + DY, B.XMax - B.XMin, B.YMax - B.YMin);
end;

procedure TCustomBGRAPlot.NavigateToBounds(const Bounds: TBGRAPlotBounds);
var
  B: TBGRAPlotBounds;
begin
  B := ScaledBounds(Bounds);
  NavigateTo(B.XMin, B.YMin, B.XMax - B.XMin, B.YMax - B.YMin);
end;

procedure TCustomBGRAPlot.SetPlotCursor(const P: TBGRAPlotPoint; Notify: boolean);
begin
  if not PlotPointFinite(P) then Exit;
  FCursorPoint := P;
  FHasCursor := True;
  InvalidateOverlay;
  if Notify and Assigned(FOnCursorMove) then FOnCursorMove(Self, P);
end;

procedure TCustomBGRAPlot.CancelDrag;
begin
  FClickPending := False;
  FDragCaptureLost := False;
  if FDrag = pdNone then Exit;
  FDrag := pdNone;
  // Not if another window has taken the capture: this would release it.
  if MouseCapture then MouseCapture := False;
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: integer);
var
  T: TBGRAPlotTransform;
begin
  inherited MouseDown(Button, Shift, X, Y);
  if FDragCaptureLost then CancelDrag;
  T := GetTransform;
  FClickPending := (Button = mbLeft) and not (ssShift in Shift) and
    (X >= T.PixelRect.Left) and (X < T.PixelRect.Right) and
    (Y >= T.PixelRect.Top) and (Y < T.PixelRect.Bottom);
  FClickStart := Point(X, Y);
  if FInteractive and (Button = mbLeft) and (X >= T.PixelRect.Left) and
    (X < T.PixelRect.Right) and (Y >= T.PixelRect.Top) and (Y < T.PixelRect.Bottom) then
  begin
    if ssShift in Shift then
    begin
      if not FAllowZoom then Exit;
      FDrag := pdWindow;
    end
    else
    begin
      if not FAllowPan then Exit;
      FDrag := pdPan;
    end;
    FPanStart := PlotPoint(X, Y);
    FWindowEnd := FPanStart;
    FPanBounds := FView.Bounds;
    FPanTransform := T;
    { After a capture loss the LCL still records this control as the capture
      owner and would ignore True: clear the record first. }
    if not MouseCapture then MouseCapture := False;
    MouseCapture := True;
  end;
end;

procedure TCustomBGRAPlot.MouseMove(Shift: TShiftState; X, Y: integer);
var
  T: TBGRAPlotTransform;
  P: TBGRAPlotPoint;
  B: TBGRAPlotBounds;
  R: TBGRAPlotPixelRect;
  DX, DY, SX, SY: double;
begin
  inherited MouseMove(Shift, X, Y);
  if FDragCaptureLost then CancelDrag;
  if (FDrag = pdWindow) and (ssLeft in Shift) then UpdateWindowEnd(X, Y);
  if (FDrag = pdPan) and (ssLeft in Shift) then
  begin
    R := FPanTransform.PixelRect;
    B := ScaledBounds(FPanBounds);
    DX := B.XMax - B.XMin;
    DY := B.YMax - B.YMin;
    { The content follows the mouse: on an inverted axis the values move
      the other way. }
    SX := (FPanStart.X - X) / (R.Right - R.Left) * DX;
    SY := (Y - FPanStart.Y) / (R.Bottom - R.Top) * DY;
    if vaX in FView.Inverted then SX := -SX;
    if vaY in FView.Inverted then SY := -SY;
    NavigateTo(B.XMin + SX, B.YMin + SY, DX, DY);
  end;
  T := GetTransform;
  try
    P := T.ScreenToWorld(PlotPoint(X, Y));
  except
    on E: EBGRAPlotError do
    begin
      FHasCursor := False;
      InvalidateOverlay;
      Exit;
    end;
  end;
  SetPlotCursor(P);
  if Assigned(FOnWorldMouseMove) then
    FOnWorldMouseMove(Self, P, Shift, (X >= T.PixelRect.Left) and
      (X < T.PixelRect.Right) and (Y >= T.PixelRect.Top) and (Y < T.PixelRect.Bottom));
end;

procedure TCustomBGRAPlot.UpdateWindowEnd(X, Y: integer);
var
  R: TBGRAPlotPixelRect;
begin
  R := FPanTransform.PixelRect;
  FWindowEnd := PlotPoint(EnsureRange(double(X), R.Left, R.Right),
    EnsureRange(double(Y), R.Top, R.Bottom));
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: integer);
var
  A, B: TBGRAPlotPoint;
begin
  { A click is a press and release without dragging. }
  if (Button = mbLeft) and FClickPending then
  begin
    FClickPending := False;
    CancelDrag; // before OnShapeClick, which can raise or show a dialog
    if (Abs(X - FClickStart.X) <= 3) and (Abs(Y - FClickStart.Y) <= 3) then
      ClickAt(FClickStart.X, FClickStart.Y);
  end;
  if (Button <> mbLeft) and FDragCaptureLost then CancelDrag;
  if Button = mbLeft then
  try
    if FDrag = pdWindow then
    begin
      UpdateWindowEnd(X, Y);
      if (Abs(FWindowEnd.X - FPanStart.X) >= 4) and
        (Abs(FWindowEnd.Y - FPanStart.Y) >= 4) then
      begin
        A := FPanTransform.ScreenToWorld(FPanStart);
        B := FPanTransform.ScreenToWorld(FWindowEnd);
        NavigateToBounds(PlotBounds(Min(A.X, B.X), Min(A.Y, B.Y),
          Max(A.X, B.X), Max(A.Y, B.Y)));
      end;
    end;
  finally
    CancelDrag;
  end;
  inherited MouseUp(Button, Shift, X, Y);
end;

procedure TCustomBGRAPlot.MouseLeave;
begin
  inherited MouseLeave;
  { Not sent between the release of the capture and the MouseUp that ends the
    drag, even outside the control: this is a genuine capture loss. }
  if FDragCaptureLost then CancelDrag;
  FHasCursor := False;
  InvalidateOverlay;
end;

procedure TCustomBGRAPlot.CaptureChanged;
begin
  inherited CaptureChanged;
  if not MouseCapture and ((FDrag <> pdNone) or FClickPending) then
  begin
    FDragCaptureLost := True;
    InvalidateOverlay;
  end;
end;

function TCustomBGRAPlot.DoMouseWheel(Shift: TShiftState; WheelDelta: integer;
  MousePos: TPoint): boolean;
var
  P: TPoint;
  T: TBGRAPlotTransform;
  Anchor, AfterZoom: TBGRAPlotPoint;
  I: integer;
begin
  Result := inherited DoMouseWheel(Shift, WheelDelta, MousePos);
  if FDragCaptureLost then CancelDrag;
  if Result or not FInteractive or not FAllowZoom or (FDrag <> pdNone) or
    (WheelDelta = 0) then Exit;
  P := MousePos;
  T := GetTransform;
  if (P.X < T.PixelRect.Left) or (P.X >= T.PixelRect.Right) or
    (P.Y < T.PixelRect.Top) or (P.Y >= T.PixelRect.Bottom) then Exit;
  Anchor := T.ScreenToWorld(PlotPoint(P.X, P.Y));
  BeginUpdate;
  try
    ZoomAt(Anchor, Power(1.2, EnsureRange(WheelDelta / 120, -10, 10)));
    // Tick labels can change the measured plot margins during zoom. Correct
    // their shift so the world anchor stays at the same client pixel.
    for I := 1 to 3 do
    begin
      T := GetTransform;
      AfterZoom := T.ScreenToWorld(PlotPoint(P.X, P.Y));
      PanBy(PlotScaleForward(Anchor.X, FView.Scales[vaX]) - PlotScaleForward(
        AfterZoom.X, FView.Scales[vaX]),
        PlotScaleForward(Anchor.Y, FView.Scales[vaY]) - PlotScaleForward(
        AfterZoom.Y, FView.Scales[vaY]));
    end;
  finally
    EndUpdate;
  end;
  Result := True;
end;

procedure TCustomBGRAPlot.DblClick;
begin
  if FInteractive then ResetView;
  inherited DblClick;
end;

end.
