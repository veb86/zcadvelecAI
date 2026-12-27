{
*****************************************************************************
*                                                                           *
*  This file is part of the ZCAD                                            *
*                                                                           *
*  See the file COPYING.txt, included in this distribution,                 *
*  for details about the copyright.                                         *
*                                                                           *
*  This program is distributed in the hope that it will be useful,          *
*  but WITHOUT ANY WARRANTY; without even the implied warranty of           *
*  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.                     *
*                                                                           *
*****************************************************************************
}
{
@author(Andrey Zubarev <zamtmn@yandex.ru>) 
}
{$MODE OBJFPC}{$H+}
unit uzcCommand_Print;
{$INCLUDE zengineconfig.inc}

interface

uses
  uzgldrawercanvas,uzgldrawergdi,uzgldrawergeneral2d,
  uzcoimultiobjects,uzepalette,
  uzeentpoint,uzeentityfactory,
  uzedrawingsimple,uzcsysvars,uzcstrconsts,
  PrintersDlgs,Printers,Graphics,uzeentdevice,
  LazUTF8,Clipbrd,LCLType,Classes,uzeenttext,
  uzccommandsabstract,uzbstrproc,
  uzccommandsmanager,
  uzccommandsimpl,
  uzcdrawings,
  uzeutils,uzcutils,
  SysUtils,
  uzsbVarmanDef,
  uzglviewareadata,
  uzcinterface,
  uzegeometry,
  uzegeometrytypes,uzeentity,uzeentcircle,uzeentline,uzeentmtext,
  uzeentblockinsert,uzeentpolyline,
  Math,
  uzeentlwpolyline,UBaseTypeDescriptor,uzeblockdef,Varman,URecordDescriptor,
  uzsbTypeDescriptors,uzelongprocesssupport,uzcLog,uzeiopalette,uzerasterizer,
  uzcfPrintPreview;

type
  Print_com=object(CommandRTEdObject)
    VS:integer;
    PDFSelected:Boolean;
    PDFWidth,PDFHeight:Integer;
    p1,p2:TzePoint3d;
    procedure ReportDevice;
    procedure OutputPDF(const Path:string);
    procedure OutputPrinter;
    procedure PageSize(out W,H:Integer; out UnitsPerMM:Double);
    procedure CommandContinue(const Context:TZCADCommandContext);virtual;
    procedure CommandStart(const Context:TZCADCommandContext;Operands:TCommandOperands);
      virtual;
    procedure ShowMenu;virtual;
    procedure Print(pdata:PtrInt);
    procedure Preview(pdata:PtrInt);
    procedure OnShowPreview(Sender:TObject);
    procedure SetWindow(pdata:PtrInt);
    procedure SelectPrinter(pdata:PtrInt);
    procedure SelectPaper(pdata:PtrInt);
  end;

var
  PrintParam:TRasterizeParams;
  PSD:TPrinterSetupDialog;
  PAGED:TPageSetupDialog;
  Print:Print_com;

implementation

uses Dialogs, uzvpdfexport_drawer;

const
  PDFDevice = 'ZCAD PDF';

// Показываем активное устройство в истории команды, включая режим без принтера ОС.
procedure Print_com.ReportDevice;
var
  Description:string;
begin
  if PDFSelected then
    Description:=Format('%s (%d x %d mm)',[PDFDevice,PDFWidth,PDFHeight])
  else
    Description:=Format('Printer "%s", paper "%s"(%dx%d)',
      [Printer.PrinterName,Printer.PaperSize.PaperName,Printer.PageWidth,Printer.PageHeight]);
  zcUI.TextMessage(Description,TMWOHistoryOut);
end;

// Размер области и разрешение нужны и для вывода, и для просмотра.
procedure Print_com.PageSize(out W,H:Integer; out UnitsPerMM:Double);
begin
  if PDFSelected then begin
    W:=PDFWidth*PDFUnitsPerMM;
    H:=PDFHeight*PDFUnitsPerMM;
    UnitsPerMM:=PDFUnitsPerMM;
  end else begin
    W:=Printer.PageWidth;
    H:=Printer.PageHeight;
    UnitsPerMM:=Printer.XDPI/25.4;
  end;
end;

procedure Print_com.CommandContinue(const Context:TZCADCommandContext);
var
  v1,v2:vardesk;
  tp1,tp2:TzePoint3d;
begin
  if (commandmanager.GetValueHeap-vs)=2 then begin
    v2:=commandmanager.PopValue;
    v1:=commandmanager.PopValue;
    vs:=commandmanager.GetValueHeap;
    tp1:=PzePoint3d(v1.Data.Addr.Instance)^;
    tp2:=PzePoint3d(v2.Data.Addr.Instance)^;

    p1.x:=min(tp1.x,tp2.x);
    p1.y:=min(tp1.y,tp2.y);
    p1.z:=min(tp1.z,tp2.z);

    p2.x:=max(tp1.x,tp2.x);
    p2.y:=max(tp1.y,tp2.y);
    p2.z:=max(tp1.z,tp2.z);
  end;

end;

procedure Print_com.CommandStart(const Context:TZCADCommandContext;
  Operands:TCommandOperands);
begin
  if (Printer=nil) or (Printer.Printers.Count=0) then
    PDFSelected:=True;
  self.savemousemode:=drawings.GetCurrentDWG^.wa.param.md.mode;
  begin
    ShowMenu;
    commandmanager.DMShow;
    vs:=commandmanager.GetValueHeap;
    inherited CommandStart(context,'');
  end;
  ReportDevice;
end;

procedure Print_com.ShowMenu;
begin
  commandmanager.DMAddMethod('Printer setup..','Printer setup..',@SelectPrinter);
  commandmanager.DMAddMethod('Page setup..','Page setup..',@SelectPaper);
  commandmanager.DMAddMethod('Set window','Set window',@SetWindow);
  commandmanager.DMAddMethod('Print','Print',@Print);
  commandmanager.DMAddMethod('Preview','Preview',@Preview);
  commandmanager.DMShow;
end;

procedure Print_com.SelectPrinter(pdata:PtrInt);
var
  Devices:TStringList;
  Index,Previous:Integer;
begin
  zcUI.Do_BeforeShowModal(nil);
  Devices:=TStringList.Create;
  try
    // Список ОС остаётся неизменным, индексы системных устройств совпадают.
    if Printer<>nil then Devices.Assign(Printer.Printers);
    Devices.Add(PDFDevice);
    Index:=InputCombo('Printer setup','Printer',Devices);
    if Index<0 then Exit;
    if Index=Devices.Count-1 then
      PDFSelected:=True
    else begin
      Previous:=Printer.PrinterIndex;
      Printer.PrinterIndex:=Index;
      if PSD.Execute then
        PDFSelected:=False
      else
        Printer.PrinterIndex:=Previous;
    end;
  finally
    Devices.Free;
    zcUI.Do_AfterShowModal(nil);
  end;
  ReportDevice;
end;

procedure Print_com.SetWindow(pdata:PtrInt);
begin
  commandmanager.executecommandsilent('GetRect',drawings.GetCurrentDWG,
    drawings.GetCurrentOGLWParam);
end;

procedure Print_com.SelectPaper(pdata:PtrInt);
const
  ShortSide:array[0..4] of Integer=(210,297,420,594,841);
  LongSide:array[0..4] of Integer=(297,420,594,841,1189);
var
  Paper,Orientation:Integer;
begin
  zcUI.Do_BeforeShowModal(nil);
  try
    if not PDFSelected then begin
      if Paged.Execute then ReportDevice;
      Exit;
    end;
    Paper:=InputCombo(PDFDevice,'Paper size',['A4','A3','A2','A1','A0']);
    if Paper<0 then Exit;
    Orientation:=InputCombo(PDFDevice,'Orientation',['Portrait','Landscape']);
    if Orientation<0 then Exit;
    if Orientation=0 then begin
      PDFWidth:=ShortSide[Paper];
      PDFHeight:=LongSide[Paper];
    end else begin
      PDFWidth:=LongSide[Paper];
      PDFHeight:=ShortSide[Paper];
    end;
    ReportDevice;
  finally
    zcUI.Do_AfterShowModal(nil);
  end;
end;

// Единственный проход по чертежу выполняет штатный rasterize.
procedure Print_com.OutputPDF(const Path:string);
var
  Drawer:TPDFDrawer;
  W,H:Integer;
  UnitsPerMM:Double;
begin
  PageSize(W,H,UnitsPerMM);
  Drawer:=TPDFDrawer.Create(PDFWidth,PDFHeight);
  try
    rasterize(drawings.GetCurrentDWG,W,H,p1,p2,PrintParam,nil,Drawer,UnitsPerMM);
    Drawer.Save(Path);
  finally
    Drawer.Free;
  end;
end;

procedure Print_com.OutputPrinter;
var
  Drawer:TZGLCanvasDrawer;
  W,H:Integer;
  UnitsPerMM:Double;
begin
  Printer.Title:='zcadprint';
  try
    Printer.BeginDoc;
    PageSize(W,H,UnitsPerMM);
    Drawer:=TZGLCanvasDrawer.Create;
    try
      rasterize(drawings.GetCurrentDWG,W,H,p1,p2,PrintParam,Printer.Canvas,Drawer,UnitsPerMM);
    finally
      Drawer.Free;
    end;
    Printer.EndDoc;
  except
    if Printer.Printing then Printer.Abort;
    raise;
  end;
end;

// Запрашиваем путь до начала отрисовки, чтобы отмена не меняла файл.
function ChoosePDFPath:string;
var
  Dialog:TSaveDialog;
begin
  Result:='';
  Dialog:=TSaveDialog.Create(nil);
  zcUI.Do_BeforeShowModal(nil);
  try
    Dialog.Title:=PDFDevice;
    Dialog.DefaultExt:='pdf';
    Dialog.Filter:='PDF (*.pdf)|*.pdf';
    Dialog.Options:=Dialog.Options+[ofOverwritePrompt,ofPathMustExist];
    if Dialog.Execute then Result:=Dialog.FileName;
  finally
    Dialog.Free;
    zcUI.Do_AfterShowModal(nil);
  end;
end;

procedure Print_com.Print(pdata:PtrInt);
var
  Path:string;
begin
  try
    ReportDevice;
    if PDFSelected then begin
      Path:=ChoosePDFPath;
      if Path='' then Exit;
      OutputPDF(Path);
    end else
      OutputPrinter;
  except
    on E:Exception do zcUI.TextMessage(E.Message,TMWOShowError);
  end;
  zcRedrawCurrentDrawing;
end;

procedure Print_com.OnShowPreview(Sender:TObject);
var
  cdwg:PTSimpleDrawing;
  PrinterDrawer:TZGLGeneral2DDrawer;
  pw,ph,cw,ch:integer;
  xk,yk,UnitsPerMM:double;
begin
  cdwg:=drawings.GetCurrentDWG;
  cw:=PreviewForm.ClientWidth;
  ch:=PreviewForm.ClientHeight;

  PageSize(pw,ph,UnitsPerMM);
  xk:=pw/cw;
  yk:=ph/ch;

  if xk<yk then begin
    PreviewForm.Image1.Height:=PreviewForm.ClientHeight;
    PreviewForm.Image1.Width:=trunc(PreviewForm.ClientWidth*xk/yk);
  end else begin
    PreviewForm.Image1.Height:=trunc(PreviewForm.ClientHeight*yk/xk);
    PreviewForm.Image1.Width:=PreviewForm.ClientWidth;
  end;

  PreviewForm.Image1.Canvas.Brush.Color:=clWhite;
  PreviewForm.Image1.Canvas.FillRect(PreviewForm.Image1.ClientRect);
  PrinterDrawer:=TZGLCanvasDrawer.Create;
  try
    rasterize(cdwg,PreviewForm.Image1.ClientWidth,PreviewForm.Image1.ClientHeight,
      p1,p2,PrintParam,PreviewForm.Image1.Canvas,PrinterDrawer,
      UnitsPerMM*PreviewForm.Image1.ClientWidth/pw);
  finally
    PrinterDrawer.Free;
  end;
end;

procedure Print_com.Preview(pdata:PtrInt);
begin
  ReportDevice;
  FreeAndNil(PreviewForm);
  PreviewForm:=TPreviewForm.Create(nil);
  PreviewForm.OnShow:=@OnShowPreview;
  PreviewForm.Show;
end;

initialization
  programlog.LogOutFormatStr(clUInit,[{$INCLUDE %FILE%}],LM_Info,UnitsInitializeLMId);
  if SysUnit<>nil then begin
    SysUnit^.RegisterType(TypeInfo(PTRasterizeParams));
    SysUnit^.SetTypeDesk(TypeInfo(TRasterizeParams),
      ['FitToPage','Center','Scale','Palette']);
  end;

  Print.init('Print',CADWG,0);
  Print.PDFWidth:=210;
  Print.PDFHeight:=297;
  PrintParam.Scale:=1;
  PrintParam.FitToPage:=True;
  PrintParam.Palette:=PC_Monochrome;
  Print.SetCommandParam(@PrintParam,'PTRasterizeParams');

  PSD:=TPrinterSetupDialog.Create(nil);
  PAGED:=TPageSetupDialog.Create(nil);

finalization
  ProgramLog.LogOutFormatStr(clUFin,[{$INCLUDE %FILE%}],LM_Info,UnitsFinalizeLMId);
  FreeAndNil(PreviewForm);
  FreeAndNil(psd);
  FreeAndNil(paged);
end.
