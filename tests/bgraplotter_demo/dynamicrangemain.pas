// SPDX-License-Identifier: LGPL-3.0-linking-exception
{
  Replica del diagramma "Dynamic range" di AudioMeter (TBlockDrawer)
  realizzata con TBGRAPlotter, usando dati sintetici.

  Tutto l'aspetto (colori, titolo, assi, bordo, valore al clic, vincoli,
  stile delle curve) è nel file dynamicrangemain.lfm e si modifica con
  l'Object Inspector. Il codice aggiunge solo i dati.

  Plot.Shapes, definite nel .lfm senza vertici:
    0 - area RMS (riempita, non selezionabile)
    1 - linea RMS
    2 - linea Peak

  Riferimento: audiometer/src/drawers.pas, TBlockDrawer.Draw.
}
unit DynamicRangeMain;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Forms, Controls, Graphics, BGRAPlotter;

type

  { TDynamicRangeForm }

  TDynamicRangeForm = class(TForm)
    Plot: TBGRAPlotter;
    procedure FormCreate(Sender: TObject);
    procedure PlotClick(Sender: TObject);
  private
    procedure LoadData;
  end;

var
  DynamicRangeForm: TDynamicRangeForm;

implementation

{$R *.lfm}

const
  BlockCount    = 60;   // ~3 minuti di traccia (blocchi da 3 s)

  ShapeRmsArea = 0;
  ShapeRmsLine = 1;
  ShapePeakLine = 2;

{ Dati sintetici: livelli RMS e Peak (dBFS) per blocco, con intro, strofe,
  ritornelli, pausa e fade out. }
procedure MakeSyntheticData(out ARms, APeak: array of double; AMinDB: double);
var
  I: integer;
  Level, Crest: double;
begin
  RandSeed := 1234;
  for I := 0 to High(ARms) do
  begin
    case I of
      0..4:   Level := -34 + I * 3;      // intro
      5..14:  Level := -18;              // strofa
      15..22: Level := -11;              // ritornello
      23..32: Level := -17;              // strofa
      33..40: Level := -10;              // ritornello
      41..45: Level := -28;              // pausa
      46..54: Level := -9;               // ritornello finale
    else
      Level := -9 - (I - 54) * 9;        // fade out
    end;
    Crest := 9 + Random * 4;             // distanza peak/RMS
    ARms[I]  := Max(Level + (Random - 0.5) * 2, AMinDB);
    APeak[I] := Max(Min(ARms[I] + Crest, -0.1), AMinDB);
  end;
end;

procedure TDynamicRangeForm.FormCreate(Sender: TObject);
begin
  LoadData;
end;

procedure TDynamicRangeForm.PlotClick(Sender: TObject);
begin

end;

procedure TDynamicRangeForm.LoadData;
var
  Rms, Peak: array[0..BlockCount - 1] of double;
  MinDB: double;
  I: integer;
begin
  // Fondo scala dai vincoli dell'asse Y impostati nell'Object Inspector
  // (-96 dBFS = 16 bit, 6 dB per bit come TBlockDrawer).
  MinDB := Plot.PrimaryAxes.Y.Constraints.Min;
  MakeSyntheticData(Rms, Peak, MinDB);

  Plot.BeginUpdate;
  try
    for I := ShapeRmsArea to ShapePeakLine do
      Plot.Shapes[I].Vertices.Clear;
    // I blocchi partono da 1. L'area RMS è chiusa sul fondo scala.
    Plot.Shapes[ShapeRmsArea].AddPoint(1, MinDB);
    for I := 0 to BlockCount - 1 do
    begin
      Plot.Shapes[ShapeRmsArea].AddPoint(I + 1, Rms[I]);
      Plot.Shapes[ShapeRmsLine].AddPoint(I + 1, Rms[I]);
      Plot.Shapes[ShapePeakLine].AddPoint(I + 1, Peak[I]);
    end;
    Plot.Shapes[ShapeRmsArea].AddPoint(BlockCount, MinDB);

    // Vista home = fit esatto sui dati, con i vincoli degli assi.
    Plot.AutoScale;
    Plot.SetHomeView;
  finally
    Plot.EndUpdate;
  end;
end;

end.
