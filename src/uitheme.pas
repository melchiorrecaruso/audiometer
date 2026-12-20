{
  Shared AudioMeter UI palettes.
  SPDX-License-Identifier: GPL-3.0-or-later
}
unit UITheme;

{$mode objfpc}{$H+}

interface

uses
  Classes, Graphics, Controls, Forms, StdCtrls, ExtCtrls, Buttons;

type
  TThemeKind = (tkStudioDark, tkReferenceLight, tkClassicAmber);
  TAudioTheme = record
    Background, Surface, Border, TextPrimary, TextSecondary: TColor;
    Accent, ChannelLeft, ChannelRight, Success, Warning, Danger: TColor;
  end;

const
  ThemeNames: array[TThemeKind] of string =
    ('Studio Dark', 'Reference Light', 'Classic Amber');
  ThemeIDs: array[TThemeKind] of string =
    ('studio-dark', 'reference-light', 'classic-amber');

var
  Theme: TAudioTheme;
  ThemeKind: TThemeKind = tkStudioDark;

function GetTheme(AKind: TThemeKind): TAudioTheme;
function ParseTheme(const AValue: string): TThemeKind;
procedure SelectTheme(AKind: TThemeKind);
procedure ApplyTheme(AControl: TWinControl);

implementation

function GetTheme(AKind: TThemeKind): TAudioTheme;
begin
  Result := Default(TAudioTheme);
  case AKind of
    tkStudioDark:
      begin
        Result.Background := RGBToColor(16, 20, 27);
        Result.Surface := RGBToColor(26, 34, 46);
        Result.Border := RGBToColor(48, 60, 75);
        Result.TextPrimary := RGBToColor(230, 237, 245);
        Result.TextSecondary := RGBToColor(145, 161, 181);
        Result.ChannelLeft := RGBToColor(67, 217, 188);
        Result.ChannelRight := RGBToColor(102, 155, 250);
      end;
    tkReferenceLight:
      begin
        Result.Background := RGBToColor(237, 240, 244);
        Result.Surface := clWhite;
        Result.Border := RGBToColor(220, 227, 235);
        Result.TextPrimary := RGBToColor(24, 38, 56);
        Result.TextSecondary := RGBToColor(100, 116, 139);
        Result.ChannelLeft := RGBToColor(8, 127, 140);
        Result.ChannelRight := RGBToColor(67, 92, 199);
      end;
    tkClassicAmber:
      begin
        Result.Background := RGBToColor(23, 23, 21);
        Result.Surface := RGBToColor(34, 34, 30);
        Result.Border := RGBToColor(58, 57, 49);
        Result.TextPrimary := RGBToColor(243, 232, 205);
        Result.TextSecondary := RGBToColor(170, 163, 142);
        Result.ChannelLeft := RGBToColor(239, 188, 89);
        Result.ChannelRight := RGBToColor(141, 183, 161);
      end;
  end;
  Result.Accent := Result.ChannelLeft;
  if AKind = tkReferenceLight then
  begin
    Result.Success := RGBToColor(21, 112, 62);
    Result.Warning := RGBToColor(155, 91, 0);
    Result.Danger := RGBToColor(190, 35, 48);
  end else
  begin
    Result.Success := RGBToColor(107, 214, 148);
    Result.Warning := RGBToColor(239, 188, 89);
    Result.Danger := RGBToColor(255, 112, 124);
  end;
end;

function ParseTheme(const AValue: string): TThemeKind;
var
  Kind: TThemeKind;
begin
  for Kind := Low(TThemeKind) to High(TThemeKind) do
    if AValue = ThemeIDs[Kind] then Exit(Kind);
  Result := tkStudioDark;
end;

procedure SelectTheme(AKind: TThemeKind);
begin
  // Call on the UI thread, only while chart workers are idle.
  ThemeKind := AKind;
  Theme := GetTheme(AKind);
end;

procedure ApplyTheme(AControl: TWinControl);
var
  I: Integer;
  C: TControl;
begin
  if AControl is TCustomForm then
  begin
    TCustomForm(AControl).Color := Theme.Background;
    TCustomForm(AControl).Font.Color := Theme.TextPrimary;
  end;
  if AControl is TPanel then
  begin
    TPanel(AControl).ParentBackground := False;
    TPanel(AControl).Color := Theme.Surface;
    TPanel(AControl).Font.Color := Theme.TextPrimary;
  end;
  if AControl is TMemo then
  begin
    TMemo(AControl).Color := Theme.Surface;
    TMemo(AControl).Font.Color := Theme.TextPrimary;
  end;
  if AControl is TStaticText then
  begin
    TStaticText(AControl).Color := Theme.Surface;
    TStaticText(AControl).Font.Color := Theme.TextPrimary;
  end;
  for I := 0 to AControl.ControlCount - 1 do
  begin
    C := AControl.Controls[I];
    if C is TLabel then
    begin
      TLabel(C).Transparent := True;
      TLabel(C).Font.Color := Theme.TextSecondary;
    end;
    if C is TShape then
    begin
      TShape(C).Brush.Color := Theme.Border;
      TShape(C).Pen.Color := Theme.Border;
    end;
    if C is TSpeedButton then
      TSpeedButton(C).Font.Color := Theme.TextPrimary;
    if C is TWinControl then ApplyTheme(TWinControl(C));
  end;
end;

initialization
  SelectTheme(tkStudioDark);
end.
