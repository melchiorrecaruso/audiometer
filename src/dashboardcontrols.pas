{
  Rounded LCL dashboard controls. No platform-specific window decorations.
  SPDX-License-Identifier: GPL-3.0-or-later
}
unit DashboardControls;

{$mode objfpc}{$H+}

interface

uses Classes, Controls, Graphics, ExtCtrls, Buttons;

type
  TDashboardCard = class(TPanel)
  protected
    procedure Paint; override;
  end;

  TDashboardButton = class(TSpeedButton)
  private
    FTabStyle: Boolean;
  protected
    procedure Paint; override;
  published
    property TabStyle: Boolean read FTabStyle write FTabStyle default False;
  end;

implementation

uses UITheme, BGRABitmap, BGRABitmapTypes;

{ Corner radius given in points (1/72 inch), in device pixels. }
function Radius(AControl: TControl; APoints: Single): Single;
var
  PPI: Integer;
begin
  PPI := AControl.Font.PixelsPerInch;
  if PPI <= 0 then PPI := 96;
  Result := APoints * PPI / 72;
end;

procedure TDashboardCard.Paint;
var
  B: TBGRABitmap;
  R: Single;
begin
  R := Radius(Self, 5);
  B := TBGRABitmap.Create(Width, Height, Theme.Background);
  try
    B.RoundRectAntialias(0, 0, Width, Height, R, R,
      Theme.Surface, 0, Theme.Surface);
    B.Draw(Canvas, 0, 0, True);
  finally
    B.Free;
  end;
end;

procedure TDashboardButton.Paint;
var
  B: TBGRABitmap;
  TextColor, FillColor, BorderColor: TColor;
  P, Background: TBGRAPixel;
begin
  FillColor := Theme.Surface;
  BorderColor := Theme.Border;
  TextColor := Theme.TextPrimary;
  if FTabStyle then
  begin
    FillColor := Theme.Background;
    BorderColor := Theme.Background;
    TextColor := Theme.TextSecondary;
    if Down then
    begin
      P := Theme.Accent;
      Background := Theme.Background;
      FillColor := RGBToColor((P.red + 4 * Background.red) div 5,
        (P.green + 4 * Background.green) div 5,
        (P.blue + 4 * Background.blue) div 5);
      BorderColor := FillColor;
      TextColor := Theme.Accent;
    end;
  end;
  if not Enabled then TextColor := Theme.TextSecondary;
  B := TBGRABitmap.Create(Width, Height, Theme.Background);
  try
    B.RoundRectAntialias(0.5, 0.5, Width - 0.5, Height - 0.5,
      Radius(Self, 4), Radius(Self, 4), BorderColor, 1, FillColor);
    B.Draw(Canvas, 0, 0, True);
  finally
    B.Free;
  end;
  Canvas.Brush.Style := bsClear;
  Canvas.Font.Assign(Font);
  Canvas.Font.Color := TextColor;
  Canvas.TextOut((Width - Canvas.TextWidth(Caption)) div 2,
    (Height - Canvas.TextHeight(Caption)) div 2, Caption);
end;

initialization
  RegisterClass(TDashboardCard);
  RegisterClass(TDashboardButton);
end.
