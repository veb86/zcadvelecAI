program selection;

{$mode objfpc}{$H+}
{$codepage utf8}

uses cthreads, Interfaces, SysUtils, uzedrawingsimple,
  uzcdrawings, uzccommandsmanager, uzccommandsimpl,
  uzccommandsabstract, uzvpdfexport_test, uzeenttext, uzestylestexts,
  uzefont, uzefontmanager, uzeffttf, uzvpdfexport_common, uzvpdfexport_text;

var
  Drawing: TSimpleDrawing;
  Command: PCommandFastObjectPlugin;
  Context: TZCADCommandContext;
  Texts: array[0..2] of PGDBObjText;
  Styles: array[0..2] of GDBTextStyle;
  Items: TPDFLabels;
  I: Integer;
  Skipped, Missing: Boolean;

procedure Report(const Message: string);
begin
  WriteLn(Message);
  if Pos('absent.ttf', Message) > 0 then Missing := True;
  if Pos('SHX', Message) > 0 then Skipped := True;
end;

begin
  Drawing.Init(nil);
  try
    if Length(SelectedLabels(Drawing.SelObjArray, @Report)) <> 0 then Halt(1);
    for I := 0 to 2 do begin
      Styles[I].Init('Style' + IntToStr(I));
      if I < 2 then begin
        Styles[I].FontFile := ParamStr(I + 1);
        Styles[I].pfont := FontManager.addFonfByFile(Styles[I].FontFile);
      end else
        Styles[I].FontFile := 'simplex.shx';
      Texts[I] := AllocAndInitText(nil);
      Texts[I]^.TXTStyle := @Styles[I];
      Texts[I]^.Content := 'Надпись Ёё Йй № ' + IntToStr(I);
      Texts[I]^.TextProp.Size := 5;
      Texts[I]^.Local.P_insert.y := 20 - 12 * I;
      Texts[I]^.CalcObjMatrix;
      Drawing.SelObjArray.AddObject(Texts[I]);
    end;
    Items := SelectedLabels(Drawing.SelObjArray, @Report);
    if (Length(Items) <> 2) or not Skipped then Halt(2);
    if (Items[0].Y <> 20) or (Items[1].Y <> 8) then Halt(3);
    Drawings.CurrentDWG := @Drawing;
    Context := Default(TZCADCommandContext);
    Command := PCommandFastObjectPlugin(CommandManager.FindCommand('PDFTESTTTF'));
    if Command = nil then Halt(4);
    for I := 1 to 2 do
      if Command^.onCommandStart(Context, ParamStr(3)) <> cmd_ok then Halt(5);
    // Загрузка отсутствующего шрифта могла оставить в стиле базовый TTF.
    Styles[2].FontFile := 'absent.ttf';
    pbasefont := Styles[0].pfont;
    Styles[2].pfont := pbasefont;
    if (Length(SelectedLabels(Drawing.SelObjArray, @Report)) <> 2) or not Missing then Halt(6);
    pbasefont := nil;
    Drawings.CurrentDWG := nil;
  finally
    Drawing.Done;
    for I := 0 to 2 do begin
      if Texts[I] <> nil then Dispose(Texts[I], Done);
      Styles[I].Done;
    end;
  end;
end.
