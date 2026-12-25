unit mainGUI;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FileUtil, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, ComCtrls, TAGraph, TASeries, TATransformations, TATools,
  SerialThread, commands, LMessages, LCLIntf, Spin, Menus, EpikTimer, types;

type
  { TForm1 }

  TForm1 = class(TForm)
    ADCchannelsList: TCheckGroup;
    ADCScalerSelector: TComboBox;
    ADCResolutionSelector: TComboBox;
    BaudEdit: TEdit;
    CancelBtn: TButton;
    Chart1: TChart;
    ChartToolset1: TChartToolset;
    ChartToolset1DataPointCrosshairTool1: TDataPointCrosshairTool;
    ChartToolset1PanDragTool1: TPanDragTool;
    ChartToolset1ZoomDragTool1: TZoomDragTool;
    connectButton: TButton;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    LabelX: TLabel;
    LabelXlbl: TLabel;
    LabelY: TLabel;
    LabelYlbl: TLabel;
    MainMenu1: TMainMenu;
    DataMenuItem: TMenuItem;
    SaveAsMenuItem: TMenuItem;
    Separator1: TMenuItem;
    MenuItemFiltering: TMenuItem;
    FilterMenu3PointBox: TMenuItem;
    FilterMenu3PointTriangle: TMenuItem;
    FilterMenu5PointTriangle: TMenuItem;
    FilterMenuNone: TMenuItem;
    Panel1: TPanel;
    ReferenceVoltageSelector: TComboBox;
    RunningCheck: TCheckBox;
    SaveDialog1: TSaveDialog;
    SerialComboBox: TComboBox;
    SingleShotCheck: TCheckBox;
    StatusBar1: TStatusBar;
    TriggerLevelEdit: TSpinEdit;
    TriggerOptionsRadioBox: TRadioGroup;
    procedure ADCchannelsListClick(Sender: TObject);
    procedure ADCchannelsListItemClick(Sender: TObject; Index: integer);
    procedure ADCResolutionSelectorChange(Sender: TObject);
    procedure CancelBtnClick(Sender: TObject);
    procedure ChartToolset1DataPointCrosshairTool1AfterKeyUp(ATool: TChartTool;
      APoint: TPoint);
    procedure ChartToolset1DataPointCrosshairTool1AfterMouseMove(
      ATool: TChartTool; APoint: TPoint);
    procedure ChartToolset1DataPointCrosshairTool1Draw(
      ASender: TDataPointCrosshairTool);
    procedure connectButtonClick(Sender: TObject);
    procedure SaveAsMenuItemClick(Sender: TObject);
    procedure SerialComboBoxDropDown(Sender: TObject);
    procedure SingleShotCheckChange(Sender: TObject);
    procedure RunningCheckChange(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormShow(Sender: TObject);
    procedure FrameWidthSelectorClick(Sender: TObject);
    procedure ReferenceVoltageSelectorChange(Sender: TObject);
    procedure TriggerOptionsRadioBoxClick(Sender: TObject);
  private
    SerialThread: TSerialInterface;
    running: boolean;
    TimeFrame: double;
    buf: array of byte;
    data: array of TDoubleDynArray;
    AskForNewData: boolean;
    PreviousFrameTime: TimerData;
    epTimer: TEpikTimer;
    numPortsSelected: integer;
    connected: boolean;

    procedure Processdata;
    procedure Status(const s: string; stopRun: boolean);
    procedure DataWaiting(var Message: TLMessage); message WM_DataWaiting;
    procedure CheckSelectedADCchannels;
    function CloseSerialThread: boolean;
    procedure doConnected;
    procedure doDisconnected;
    // Returns true on success
    function waitForCmdReply: boolean;
    procedure updateTriggerLimits;

    function Filter3PointBox(var d: TDoubleDynArray): TDoubleDynArray;
    function Filter3PointTriangle(var d: TDoubleDynArray): TDoubleDynArray;
    function Filter5PointTriangle(var d: TDoubleDynArray): TDoubleDynArray;
  public
    { public declarations }
  end; 

var
  Form1: TForm1;
  numsamples: integer = 0;
  bufsize: integer;
  singleShot: boolean = false;

implementation

{$R *.lfm}

{ TForm1 }

uses
  TACustomSeries, TAChartUtils, serialobject;

const
  LineColors: array[0..7] of TColor =
    (clLime, clBlue, clRed, clPurple, clYellow, clMaroon, clWhite, clAqua);

procedure TForm1.RunningCheckChange(Sender: TObject);
begin
  if RunningCheck.Checked then
  begin
    AskForNewData := true;
    SerialThread.SetCommand(cmdSendData);  // Get thread processing

    if TriggerOptionsRadioBox.ItemIndex > 0 then
      CancelBtn.Enabled := true;

    epTimer.Clear(PreviousFrameTime);
    epTimer.Start(PreviousFrameTime);
  end
  else
  begin
    AskForNewData := false;
    CancelBtn.Enabled := false;
  end;
end;

procedure TForm1.ADCchannelsListItemClick(Sender: TObject; Index: integer);
begin
  CheckSelectedADCchannels;
end;

procedure TForm1.ADCResolutionSelectorChange(Sender: TObject);
var
  s: string;
begin
  s := ADCResolutionSelector.Items[ADCResolutionSelector.ItemIndex];
  if s = '8 bit' then
    SerialThread.SetCommand(cmdSet8bit)
  else if s = '10 bit' then
    SerialThread.SetCommand(cmdSet10bit);

  updateTriggerLimits;
  TriggerOptionsRadioBoxClick(nil);
end;

procedure TForm1.CancelBtnClick(Sender: TObject);
begin
  SerialThread.CancelTrigger;
  CancelBtn.Enabled := false;
end;

procedure TForm1.ChartToolset1DataPointCrosshairTool1AfterKeyUp(
  ATool: TChartTool; APoint: TPoint);
begin
  TAChartUtils.Unused(ATool, APoint);
  ChartToolset1DataPointCrosshairTool1.Hide;
end;

procedure TForm1.ChartToolset1DataPointCrosshairTool1AfterMouseMove(
  ATool: TChartTool; APoint: TPoint);
begin
  TAChartUtils.Unused(ATool, APoint);
  Chart1.SetFocus;
end;

procedure TForm1.ChartToolset1DataPointCrosshairTool1Draw(
  ASender: TDataPointCrosshairTool);
const
  R = 20;
var
  p: TPoint;
begin
  p := Chart1.GraphToImage(ASender.Position);

  Chart1.Drawer.Ellipse(p.X - R, p.Y - R, p.X + R, p.Y + R);
  LabelX.Caption := FloatToStrF(ASender.Position.X, ffFixed, 4, 3);
  LabelY.Caption := IntToStr(round(ASender.Position.y));
end;

procedure TForm1.connectButtonClick(Sender: TObject);
var
  cmd: byte;
  baud, i: integer;
  OK: boolean;
begin
  if not connected then
  begin
    baud := StrToInt(BaudEdit.Text);
    if (SerialComboBox.Text <> '') and (baud > 0) then
    begin
      if not assigned(SerialThread) then
      begin
        SerialThread := TSerialInterface.Create(SerialComboBox.Text, baud);

        AskForNewData := false;
        SerialThread.OnErrorNotify := @self.Status;
      end;

      // Check if device responds correctly to echo
      SerialThread.SetCommand(cmdEcho);
      OK := waitForCmdReply and (SerialThread.SerialReturnValue = cmdEcho);

      if OK then
      begin
        // Configure default prescaler setting
        ADCScalerSelector.ItemIndex := 3;
        cmd := cmdSetADCDiv2 + ADCScalerSelector.ItemIndex;
        SerialThread.SetCommand(cmd);

        // Select Vcc as default ADC reference voltage
        ReferenceVoltageSelector.ItemIndex := 0;
        cmd := cmdSetADCVoltage_VCC;
        SerialThread.SetCommand(cmd);

        // Set trigger off
        TriggerOptionsRadioBox.ItemIndex := 0;
        cmd := cmdTriggerOff;
        SerialThread.SetCommand(cmd);

        // Check if controller supports 2.56V internal reference
        SerialThread.SetCommand(cmdGetADCVoltage_2_56);
        OK := waitForCmdReply;
        if OK and (SerialThread.SerialReturnValue = cmdHasADCVoltage_2_56) then
        begin
          if ReferenceVoltageSelector.Items.Count < 4 then
            ReferenceVoltageSelector.Items.Add('2.56V');
        end
        else
        begin
          if ReferenceVoltageSelector.Items.Count > 3 then
          begin
            i := ReferenceVoltageSelector.ItemIndex;
            ReferenceVoltageSelector.Items.Delete(ReferenceVoltageSelector.Items.Count-1);
            // Preserve previous item, unless it was the last item just deleted
            if i < ReferenceVoltageSelector.Items.Count then
              ReferenceVoltageSelector.ItemIndex := i
            else
              ReferenceVoltageSelector.ItemIndex := 0;
          end;
        end;
      end;

      // Get size of data buffer
      if OK then
      begin
        SerialThread.SetCommand(cmdGetBufferSize);
        OK := waitForCmdReply and (SerialThread.SerialReturnValue > 0);
        if OK then
        begin
          bufsize := SerialThread.SerialReturnValue;
          SetLength(buf, bufsize);
        end;
      end;

      // Configure ADC channels
      if OK then
      begin
        SerialThread.SetCommand(cmdListADCchannels);
        OK := waitForCmdReply and (SerialThread.SerialReturnValue > 0);
        if OK then
        begin
          ADCchannelsList.Items.Clear;
          cmd := SerialThread.SerialReturnValue;
          for i := 0 to 7 do
          begin
            if (cmd and (1 shl i)) > 0 then
              ADCchannelsList.Items.Add(IntToStr(i));
          end;

          // Sync ADC prescaler with controller
          ADCchannelsList.Checked[0] := true;
          CheckSelectedADCchannels;
        end;
      end;

      // Configure supported data resolutions
      if OK then
      begin
        SerialThread.SetCommand(cmdListResolutions);
        OK := waitForCmdReply and ((SerialThread.SerialReturnValue and 3) > 0);
        if OK then
        begin
          ADCResolutionSelector.Items.Clear;
          i := SerialThread.SerialReturnValue;
          if (i and 1) = 1 then
            ADCResolutionSelector.Items.Add('8 bit');
          if (i and 2) = 2 then
            ADCResolutionSelector.Items.Add('10 bit');

          // Default to 8 bit resolution
          ADCResolutionSelector.ItemIndex := 0;
          SerialThread.SetCommand(cmdSet8bit);

          // Reset trigger value
          TriggerLevelEdit.Value := 128;

          doConnected;
          connected := true;
        end;
      end
      else
      begin
        CloseSerialThread;
        doDisconnected;
        Status('Error connecting to '+SerialComboBox.Text, true);
        connected := false;
      end;
    end;
  end
  else  // connected, so disconnect now
  begin
    CloseSerialThread;
    doDisconnected;
    connected := false;
  end;
end;

procedure TForm1.SaveAsMenuItemClick(Sender: TObject);
var
  i, j: integer;
  SL: TStringList;
  s: string;
begin
  if Chart1.SeriesCount = 0 then
    Exit;

  if SaveDialog1.Execute then
  begin
    if FileExists(SaveDialog1.FileName) and
      (MessageDlg('File '+SaveDialog1.FileName+' exists, overwrite?',
         mtConfirmation, [mbOK, mbCancel], 0) <> mrOK) then
      Exit;
  end
  else
    Exit;

  SL := TStringList.Create;
  try
    SL.Capacity := TLineSeries(Chart1.Series[i]).Count + 1;
    for i := 0 to Chart1.SeriesCount-1 do
    begin
      s := 'time,'+TLineSeries(Chart1.Series[i]).Title;
      if i = 0 then
      begin
        SL.Add(s);
        if TLineSeries(Chart1.Series[i]).Count > 0 then
          for j := 0 to TLineSeries(Chart1.Series[i]).Count-1 do
          begin
            s := Format('%g,%g', [TLineSeries(Chart1.Series[i]).XValue[j],
                                  TLineSeries(Chart1.Series[i]).YValue[j]]);
            SL.Add(s);
          end;
      end
      else
      begin
        s := SL[0] + ','+s;
        SL[0] := s;
        if TLineSeries(Chart1.Series[i]).Count > 0 then
          for j := 0 to TLineSeries(Chart1.Series[i]).Count-1 do
          begin
            s := SL[j+1] + Format(',%g,%g', [TLineSeries(Chart1.Series[i]).XValue[j],
                                            TLineSeries(Chart1.Series[i]).YValue[j]]);
            SL[j+1] := s;
          end;
      end
    end;
    SL.SaveToFile(SaveDialog1.FileName);
  finally
    SL.Free;
  end;
end;

procedure TForm1.SerialComboBoxDropDown(Sender: TObject);
begin
  SerialComboBox.Items.CommaText := GetSerialPortNames;
end;

procedure TForm1.SingleShotCheckChange(Sender: TObject);
begin
  singleShot := SingleShotCheck.Checked;
end;

procedure TForm1.ADCchannelsListClick(Sender: TObject);
begin
  CheckSelectedADCchannels;
end;

procedure TForm1.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  if not CloseSerialThread then
  begin
    Status('Could not close serial thread, calling Halt', false);
    Application.ProcessMessages;
    Sleep(1500);
    Halt(255);
  end;
end;

procedure TForm1.FormShow(Sender: TObject);
begin
  epTimer := TEpikTimer.Create(self);
  if epTimer.HWCapabilityDataAvailable then
    epTimer.TimebaseSource:= HardwareTimebase;

  Chart1.Extent.YMin := 0;
  Chart1.Extent.YMax := 512;
  Chart1.Extent.UseYMin := true;
  Chart1.Extent.UseYMax := true;
  Chart1.Extent.XMin := 0;
  Chart1.Extent.XMax := TimeFrame;
  Chart1.Extent.UseXMin := true;
  Chart1.Extent.UseXMax := true;
  Chart1.BottomAxis.Title.Caption := 'Time - ms';
  Chart1.BottomAxis.Title.Visible := true;
end;

procedure TForm1.FrameWidthSelectorClick(Sender: TObject);
var
  cmd: byte;
begin
  cmd := cmdSetADCDiv2 + ADCScalerSelector.ItemIndex;
  SerialThread.SetCommand(cmd);
end;

procedure TForm1.ReferenceVoltageSelectorChange(Sender: TObject);
var
  cmd: byte;
begin
  cmd := cmdSetADCVoltage_VCC + byte(ReferenceVoltageSelector.ItemIndex);
  SerialThread.SetCommand(cmd);

  updateTriggerLimits;
  TriggerOptionsRadioBoxClick(nil);
end;

procedure TForm1.TriggerOptionsRadioBoxClick(Sender: TObject);
var
  val: byte;
  rawVal: integer;
  s: string;
begin
  rawVal := TriggerLevelEdit.Value;
  s := ADCResolutionSelector.Text;
  // Scale trigger value from mV to ADC counts
  if ReferenceVoltageSelector.ItemIndex = 1 then
  begin
    if s = '8 bit' then
      rawVal := round(rawVal / 1100 * 255)
    else
      rawVal := round(rawVal / 1100 * 1023);
  end
  else if ReferenceVoltageSelector.ItemIndex = 3 then
  begin
    if s = '8 bit' then
      rawVal := round(rawVal / 2560 * 255)
    else
      rawVal := round(rawVal / 2560 * 1023);
  end;

  val := rawVal shr 2;

  case TriggerOptionsRadioBox.ItemIndex of
  1: begin
       SerialThread.SetCommand(cmdTriggerRising);
       SerialThread.SetCommand(val);
     end;
  2: begin
       SerialThread.SetCommand(cmdTriggerFalling);
       SerialThread.SetCommand(val);
     end;
  else
    SerialThread.SetCommand(cmdTriggerOff);
  end;
end;

procedure TForm1.Processdata;
var
  i, j, k, yscale: integer;
  checksum, l, h, d: byte;
  t: dword;
  delta, x: double;
  Vref, currentChannelCount: integer;
  tenBitData, triggered: boolean;
  newLineSeries: TLineSeries;
begin
  // Data settings byte
  case (buf[0] and $03) of
    1: Vref := 1100;
    2: Vref := 2560;
  otherwise
    Vref := 0;  // Vcc or Aref
  end;
  triggered := (buf[0] and triggerMask) <> 0;
  tenBitData := (buf[0] and tenBitFlagMask) <> 0;

  // Channels
  d := buf[1];

  currentChannelCount := PopCnt(d);
  if currentChannelCount > Chart1.SeriesCount then
    while currentChannelCount > Chart1.SeriesCount do
    begin
      newLineSeries := TLineSeries.Create(self);
      Chart1.AddSeries(newLineSeries);
    end
  else if currentChannelCount < Chart1.SeriesCount then
    while currentChannelCount < Chart1.SeriesCount do
      Chart1.DeleteSeries(Chart1.Series[Chart1.SeriesCount-1]);

  j := 0;
  for i := 0 to 7 do
  begin
    if ((d shr i) and 1) <> 0 then
    begin
      TLineSeries(Chart1.Series[j]).Title := 'A' + IntToStr(i);
      TLineSeries(Chart1.Series[j]).SeriesColor := LineColors[j];
      inc(j);
    end;
  end;

  // Subtract sizeof information
  numsamples := bufsize - 7;

  if tenBitData then
  begin
    // Adjust for 10 bit packing
    numsamples := (numsamples div 3) * 2 + ((numsamples mod 3) shr 1);
    yscale := 1023;
  end
  else
  begin
    yscale := 255;
  end;

  if Vref = 0 then
  begin
    Chart1.LeftAxis.Title.Caption := 'ADC counts';
    Chart1.Extent.YMax := yscale + 1;
  end
  else
  begin
    Chart1.LeftAxis.Title.Caption := 'mV';
    Chart1.Extent.YMax := Vref;
  end;

  SetLength(data, currentChannelCount);
  if triggered and (currentChannelCount > 1) then
  begin
    // First 2 samples goes to first channel
    k := (numsamples-1) div currentChannelCount;
    j := (numsamples-1) mod currentChannelCount;
  end
  else
  begin
    k := numsamples div currentChannelCount;
    j := numsamples mod currentChannelCount;
  end;

  for i := 0 to currentChannelCount-1 do
  begin
    if triggered and (currentChannelCount > 1) then
    begin
      if i = 0 then
        SetLength(data[i], k+2)
      else
        if i <= j then
          SetLength(data[i], k+1)
        else
          SetLength(data[i], k);
    end
    else
      if (i+1) <= j then
        SetLength(data[i], k+1)
      else
        SetLength(data[i], k);
  end;

  k := 0;
  for i := 0 to numsamples-1 do
  begin
    if tenBitData then
    begin
      j := 3*(i shr 1) + (i mod 2) + dataOffset;

      h := buf[j];
      l := buf[j+1];
      if (i mod 2) = 0 then  // left adjusted
        t := h shl 2 + l shr 6
      else  // right adjusted
      begin
        t := (h and %00000011);
        t := t shl 8;
        t := t + l;
      end;
    end
    else
      t := buf[i + dataOffset];

    if i = 0 then
      data[0][0] := t
    else if not triggered then
      data[k][i div currentChannelCount] := t
    else
    begin
      if k = 0 then
        data[0][(i-1) div currentChannelCount + 1] := t
      else
        data[k][(i-1) div currentChannelCount] := t
    end;

    // Waiting for trigger condition gives two data points for the first channel
    // So add the first two data points to the first series
    if (i > 0) or not triggered or (currentChannelCount = 1) then
      inc(k);

    if k = currentChannelCount then
      k := 0;
  end;

  if not FilterMenuNone.Checked then
  begin
    if FilterMenu3PointBox.Checked then
      for i := 0 to length(data)-1 do
        data[i] := Filter3PointBox(data[i])
    else if FilterMenu3PointTriangle.Checked then
      for i := 0 to length(data)-1 do
        data[i] := Filter3PointTriangle(data[i])
    else if FilterMenu5PointTriangle.Checked then
      for i := 0 to length(data)-1 do
        data[i] := Filter5PointTriangle(data[i]);
  end;

  // Time frame in microseconds
  j := bufsize - 5;
  t := PDWord(@buf[j])^;
  t := LEtoN(t);

  TimeFrame := t / 1000;  // convert to milliseconds
  StatusBar1.Panels[1].Text := FloatToStrF(TimeFrame, ffFixed, 3, 2);

  // Set Extent to some sensible rounded value
  if TimeFrame < 10 then
    Chart1.Extent.XMax := round((TimeFrame*10) + 0.5) / 10
  else
    Chart1.Extent.XMax := round(TimeFrame + 0.5);

  if currentChannelCount = 0 then exit;

  for j := 0 to currentChannelCount-1 do
  begin
    TLineSeries(Chart1.Series[j]).Clear;
    TLineSeries(Chart1.Series[j]).BeginUpdate;
  end;

  delta := TimeFrame / (numsamples-1);
  j := 0;
  for j := 0 to currentChannelCount-1 do
  begin
    for i := 0 to length(data[j])-1 do
    begin
      x := delta*(currentChannelCount*i + j);
      if Vref = 0 then
        TLineSeries(Chart1.Series[j]).AddXY(x, data[j, i])
      else
        TLineSeries(Chart1.Series[j]).AddXY(x, data[j, i]*Vref/yscale);
    end;
  end;

  for j := 0 to currentChannelCount-1 do
    TLineSeries(Chart1.Series[j]).EndUpdate;

  // Calculate checksum:
  checksum := 0;
  for i := 0 to high(buf) do
    checksum := checksum XOR buf[i];

  if checksum = 0 then
    Status('OK', false)
  else
  begin
    // Do not stop, could be a temporary problem
    Status('Checksum failed', false);
    Application.ProcessMessages;
    Sleep(100);
  end;
end;

procedure TForm1.Status(const s: string; stopRun: boolean);
begin
  StatusBar1.Panels[6].Text := s;

  // An error (e.g. time-out) interrupted data flow
  if stopRun then
  begin
    RunningCheck.Checked := false;
    AskForNewData := false;
  end;
end;

procedure TForm1.DataWaiting(var Message: TLMessage);
var
  localtimedata: TimerData;
begin
  // Check for race condition if serial thread is terminated while main thread is pulling data
  if Assigned(SerialThread) and AskForNewData then
    SerialThread.PullData(buf)
  else
    exit;

  if AskForNewData and not singleShot then
  begin
    SerialThread.SetCommand(cmdSendData);
    CancelBtn.Enabled := TriggerOptionsRadioBox.ItemIndex > 0;
  end
  else
    RunningCheck.Checked := false;

  epTimer.Stop(PreviousFrameTime);
  StatusBar1.Panels[3].Text := FloatToStrF(epTimer.Elapsed(PreviousFrameTime)*1000, ffGeneral, 4, 3);
  epTimer.Clear(PreviousFrameTime);
  epTimer.Start(PreviousFrameTime);

  epTimer.Clear(localtimedata);
  epTimer.Start(localtimedata);
  Processdata;
  epTimer.Stop(localtimedata);
  StatusBar1.Panels[5].Text := FloatToStrF(epTimer.Elapsed(localtimedata)*1000, ffGeneral, 4, 3);
end;

procedure TForm1.CheckSelectedADCchannels;
var
  i, offset: integer;
  PortsSelected: byte;
  newLineSeries: TLineSeries;
  sl: TStringList;
begin
  PortsSelected := 0;
  numPortsSelected := 0;
  sl := TStringList.Create;

  offset := StrToInt(ADCchannelsList.Items[0]);
  for i := 0 to ADCchannelsList.Items.Count-1 do
    if ADCchannelsList.Checked[i] then
    begin
      PortsSelected := PortsSelected + (1 shl (i+offset));
      inc(numPortsSelected);
      sl.Add(copy(ADCchannelsList.Items[i], 1, 2));
    end;

  // Same number of series & ports
  if numPortsSelected > Chart1.SeriesCount then
    while numPortsSelected > Chart1.SeriesCount do
    begin
      newLineSeries := TLineSeries.Create(self);
      Chart1.AddSeries(newLineSeries);
    end
  else if numPortsSelected < Chart1.SeriesCount then
    while numPortsSelected < Chart1.SeriesCount do
      Chart1.DeleteSeries(Chart1.Series[Chart1.SeriesCount-1]);

  // Copy titles of series from saved list
  for i := 0 to sl.Count-1 do
  begin
    TLineSeries(Chart1.Series[i]).Title := sl[i];
    TLineSeries(Chart1.Series[i]).SeriesColor := LineColors[i];
  end;

  sl.free;

  SerialThread.SetCommand(cmdSetActiveADCchannels);
  SerialThread.SetCommand(PortsSelected);
end;

function TForm1.CloseSerialThread: boolean;
var
  timeout: integer;
begin
  AskForNewData := false;
  running := false;
  if Assigned(SerialThread) then
  begin
    SerialThread.WakeUpAndTerminate;
    timeout := 10;
    while not SerialThread.Done and (timeout > 0) do
    begin
      Application.ProcessMessages;
      Sleep(100);
      dec(timeout);
    end;
    Result := SerialThread.Done;
    FreeAndNil(SerialThread);
  end
  else
    Result := true;
end;

procedure TForm1.doConnected;
begin
  RunningCheck.Enabled := true;
  RunningCheck.Checked := false;
  AskForNewData := false;
  SingleShotCheck.Enabled := true;
  ADCScalerSelector.Enabled := true;
  ADCchannelsList.Enabled := true;
  ADCResolutionSelector.Enabled := true;
  ReferenceVoltageSelector.Enabled := true;
  TriggerOptionsRadioBox.Enabled := true;
  TriggerLevelEdit.Enabled := true;
  SerialComboBox.Enabled := false;
  BaudEdit.Enabled := false;
  connectButton.Caption := 'Disconnect';
  Status('Connected to '+SerialComboBox.Text, false);
end;

procedure TForm1.doDisconnected;
begin
  RunningCheck.Enabled := false;
  SingleShotCheck.Enabled := false;
  ADCScalerSelector.Enabled := false;
  ADCchannelsList.Enabled := false;
  ADCResolutionSelector.Enabled := false;
  ReferenceVoltageSelector.Enabled := false;
  TriggerOptionsRadioBox.Enabled := false;
  TriggerLevelEdit.Enabled := false;
  SerialComboBox.Enabled := true;
  BaudEdit.Enabled := true;
  connectButton.Caption := 'Connect';
  Status('Disconnected', true);
end;

// This function is only useful when waiting for command replies
// Commands that only write settings return 0
function TForm1.waitForCmdReply: boolean;
var
  i: integer;
begin
  i := 0;
  repeat
    Sleep(10);
    Application.ProcessMessages;
    inc(i);
  until (SerialThread.SerialReturnValue > 0) or (i > 100);
  Result := i < 100;
end;

procedure TForm1.updateTriggerLimits;
var
  s: string;
  oldVal, oldMax: integer;
begin
  oldVal := TriggerLevelEdit.Value;
  oldMax := TriggerLevelEdit.MaxValue;
  // If reference is in mV, trigger max should also be in mV
  if ReferenceVoltageSelector.ItemIndex in [1, 3] then
  begin
    if ReferenceVoltageSelector.ItemIndex = 1 then
    begin
      TriggerLevelEdit.MaxValue := 1020; // mV
      TriggerLevelEdit.Increment := 4;
    end
    else
    begin
      TriggerLevelEdit.MaxValue := 2550; // mV
      TriggerLevelEdit.Increment := 10;
    end;
  end
  else
  begin
    s := ADCResolutionSelector.Items[ADCResolutionSelector.ItemIndex];
    if s = '8 bit' then
    begin
      TriggerLevelEdit.MaxValue := 252; // ADC counts
      TriggerLevelEdit.Increment := 4;
    end
    else if s = '10 bit' then
    begin
      TriggerLevelEdit.MaxValue := 1020; // ADC counts
      TriggerLevelEdit.Increment := 4;
    end;
  end;

  // Update trigger value to maintain approximately the same ratio of the scale
  // if the scale changed
  if oldMax <> TriggerLevelEdit.MaxValue then
    TriggerLevelEdit.Value := round(oldVal/oldMax * TriggerLevelEdit.MaxValue);
end;

function TForm1.Filter3PointBox(var d: TDoubleDynArray): TDoubleDynArray;
var
  i, len: integer;
begin
  len := length(d);
  if len < 3 then
  begin
    Result := d;
    Exit;
  end;

  SetLength(Result, len);
  // Use edge clamping
  Result[0] := (2*d[0] + d[1]) / 3;
  for i := 1 to len-2 do
    Result[i] := (d[i-1] + d[i] + d[i+1]) / 3;
  Result[len-1] := (2*d[len-1] + d[len-2]) / 3;
end;

function TForm1.Filter3PointTriangle(var d: TDoubleDynArray): TDoubleDynArray;
var
  i, len: integer;
begin
  len := length(d);
  if len < 3 then
  begin
    Result := d;
    Exit;
  end;

  SetLength(Result, len);
  // Use edge clamping
  Result[0] := (3*d[0] + d[1]) / 4;
  for i := 1 to len-2 do
    Result[i] := (d[i-1] + 2*d[i] + d[i+1]) / 4;
  Result[len-1] := (3*d[len-1] + d[len-2]) / 4;
end;

function TForm1.Filter5PointTriangle(var d: TDoubleDynArray): TDoubleDynArray;
var
  i, len: integer;
begin
  len := length(d);
  if len < 5 then
  begin
    Result := d;
    Exit;
  end;

  SetLength(Result, len);
  // Use edge clamping
  Result[0] := (6*d[0] + 2*d[1] + d[2]) / 9;
  Result[1] := (3*d[0] + 3*d[1] + 2*d[2] + d[3]) / 9;
  for i := 2 to len-3 do
    Result[i] := (d[i-2] + 2*d[i-1] + 3*d[i] + 2*d[i+1] + d[i+2]) / 9;
  Result[len-2] := (d[len-4] + 2*d[len-3] + 3*d[len-2] + 3*d[len-1]) / 9;
  Result[len-1] := (d[len-3] + 2*d[len-2] + 6*d[len-1]) / 9;
end;

end.
