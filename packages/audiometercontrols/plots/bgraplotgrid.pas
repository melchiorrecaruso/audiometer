// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotGrid;

{$mode objfpc}{$H+}

interface

uses Classes, BGRAGraphics, BCColors;

type
  { Major and minor grid line style shared by an X/Y axis pair. }
  TBGRAPlotGrid = class(TPersistent)
  private
    FColors: array[0..1] of TBCColor; // major, minor
    FWidth: single;
    FStyle: TPenStyle;
    FOnChange: TNotifyEvent;
    function GetColor(Index: integer): TBCColor;
    procedure SetColor(Index: integer; V: TBCColor);
    procedure ColorChanged(Sender: TObject);
    procedure Changed;
    procedure SetWidth(V: single);
    procedure SetStyle(V: TPenStyle);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    { Colors with alpha. }
    property Color: TBCColor index 0 read GetColor write SetColor;
    property MinorColor: TBCColor index 1 read GetColor write SetColor;
    { Width of the major lines, in pixels at 96 DPI; minor lines are 1 pixel. }
    property Width: single read FWidth write SetWidth default 1;
    property Style: TPenStyle read FStyle write SetStyle default psSolid;
  end;

implementation

uses BGRAPlotTypes;

constructor TBGRAPlotGrid.Create;
var
  I: integer;
begin
  inherited Create;
  FWidth := 1;
  FStyle := psSolid;
  FColors[0] := TBCColor.Create(TColor($00E0E0E0), 255);
  FColors[1] := TBCColor.Create(TColor($00F0F0F0), 255);
  for I := 0 to High(FColors) do FColors[I].OnChange := @ColorChanged;
end;

destructor TBGRAPlotGrid.Destroy;
var
  I: integer;
begin
  for I := 0 to High(FColors) do FColors[I].Free;
  inherited Destroy;
end;

procedure TBGRAPlotGrid.Changed;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

procedure TBGRAPlotGrid.ColorChanged(Sender: TObject);
begin
  Changed;
end;

procedure TBGRAPlotGrid.SetWidth(V: single);
begin
  if not PlotFinite(V) or (V < 0) or (V > 10000) then
    raise EBGRAPlotError.Create('Invalid grid line width');
  if FWidth = V then Exit;
  FWidth := V;
  Changed;
end;

procedure TBGRAPlotGrid.SetStyle(V: TPenStyle);
begin
  if FStyle = V then Exit;
  FStyle := V;
  Changed;
end;

function TBGRAPlotGrid.GetColor(Index: integer): TBCColor;
begin
  Result := FColors[Index];
end;

procedure TBGRAPlotGrid.SetColor(Index: integer; V: TBCColor);
begin
  FColors[Index].Assign(V);
end;

procedure TBGRAPlotGrid.Assign(Source: TPersistent);
var
  S: TBGRAPlotGrid;
  I: integer;
begin
  if Source = Self then Exit;
  if Source is TBGRAPlotGrid then
  begin
    S := TBGRAPlotGrid(Source);
    FWidth := S.FWidth;
    FStyle := S.FStyle;
    for I := 0 to High(FColors) do
    begin
      FColors[I].OnChange := nil;
      FColors[I].Assign(S.FColors[I]);
      FColors[I].OnChange := @ColorChanged;
    end;
    Changed;
  end
  else
    inherited Assign(Source);
end;

end.
