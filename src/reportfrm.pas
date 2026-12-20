{
  Description: Report Form.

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

unit ReportFrm;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Buttons, StdCtrls,
  ExtCtrls, BaseFrm, DashboardControls;

type

  { TReportForm }

  TReportForm = class(TBaseForm)
    BtnPanel: TPanel;
    ReportTitle: TLabel;
    Memo: TMemo;
    SaveDialog: TSaveDialog;
    SaveBtn: TSpeedButton;
    procedure FormCreate(Sender: TObject);
    procedure SaveBtnClick(Sender: TObject);
  protected
    procedure DoShow; override;
  public
    procedure RefreshTheme;
  end;

var
  ReportForm: TReportForm;

implementation

{$R *.lfm}

uses
  Common, UITheme;

{ TReportForm }

procedure TReportForm.FormCreate(Sender: TObject);
begin
  {$ifdef UNIX}
  Memo.Font.Name := 'Liberation Mono';
  {$endif}
  {$ifdef WINDOWS}
  Memo.Font.Name := 'Courier New';
  {$endif}
  RefreshTheme;
end;

procedure TReportForm.RefreshTheme;
begin
  ApplyTheme(Self);
  BtnPanel.Color := Theme.Background;
  ReportTitle.Font.Color := Theme.Accent;
end;

procedure TReportForm.DoShow;
begin
  RefreshTheme;
  inherited DoShow;
end;

procedure TReportForm.SaveBtnClick(Sender: TObject);
begin
  if SaveDialog.Execute then
  begin
    Memo.Lines.SaveToFile(SaveDialog.FileName);
  end;
end;

end.

