unit uzvpdfexport_test;

{$mode objfpc}{$H+}

interface

implementation

uses SysUtils, uzcdrawings, uzccommandsmanager, uzccommandsabstract, uzccommandsimpl,
  uzclog, uzvpdfexport_common, uzvpdfexport_text, uzvpdfexport_backend;

procedure LogPDF(const Message: string);
begin
  ProgramLog.LogOutFormatStr('PDFTESTTTF: %s', [Message], LM_Info);
end;

function PDFTestTTF(const Context: TZCADCommandContext;
  Operands: TCommandOperands): TCommandResult;
var
  Path: string;
  Items: TPDFLabels;
begin
  Result := cmd_error;
  try
    Path := AnsiDequotedStr(Trim(Operands), '"');
    if Path = '' then
      Path := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'PDFTESTTTF.pdf';
    Path := ExpandFileName(Path);
    LogPDF('Файл: ' + Path);
    Items := SelectedLabels(drawings.GetCurrentDWG^.SelObjArray, @LogPDF);
    if Length(Items) = 0 then begin
      LogPDF('В выделении нет подходящих надписей TTF (0)');
      Exit;
    end;
    SaveLabels(Items, Path, @LogPDF);
    LogPDF(Format('Сохранено надписей: %d, файл: %s', [Length(Items), Path]));
    Result := cmd_ok;
  except
    on E: Exception do
      LogPDF('Ошибка: ' + E.Message);
  end;
end;

initialization
  CreateZCADCommand(@PDFTestTTF, 'PDFTESTTTF', CADWG, 0);
end.
