unit MainForm;
{**
 *  This file is part of the "Mini Library"
 *
 * @license   modifiedLGPL (modified of http://www.gnu.org/licenses/lgpl.html)
 *            See the file COPYING.MLGPL, included in this distribution,
 * @author    Zaher Dirkey <zaher, zaherdirkey>
 *}
interface

uses
  Windows, Messages, SysUtils, StrUtils, Classes, Graphics, Controls, Forms, Dialogs, ShellAPI,
  mnOpenSSLUtils, mnOpenSSL, mnLogs,
  mnModules, mnStreamUtils, mnUtils, mnWebElements, mnACME,
  Registry, IniFiles, StdCtrls, ExtCtrls, mnConnections, mnSockets, mnServers, mnWebModules,
  HomeModules;

type
  TMain = class(TForm)
    Memo: TMemo;
    StartBtn: TButton;
    HomePathEdit: TEdit;
    Label1: TLabel;
    StopBtn: TButton;
    Label2: TLabel;
    PortEdit: TEdit;
    StayOnTopChk: TCheckBox;
    Panel3: TPanel;
    LastIDLabel: TLabel;
    Label4: TLabel;
    Label3: TLabel;
    MaxOfThreadsLabel: TLabel;
    NumberOfThreads: TLabel;
    NumberOfThreadsLbl: TLabel;
    UseSSLChk: TCheckBox;
    Button2: TButton;
    DocAliasEdit: TEdit;
    Label5: TLabel;
    KeepAliveChk: TCheckBox;
    CompressChk: TCheckBox;
    AutoRunChk: TCheckBox;
    OpenBtn: TButton;
    Button4: TButton;
    HomeAliasEdit: TEdit;
    Label6: TLabel;
    BindEdit: TEdit;
    Label7: TLabel;
    AutoOpenChk: TCheckBox;
    Button1: TButton;
    ChallengeSSLChk: TCheckBox;
    StagingChk: TCheckBox;
    procedure StartBtnClick(Sender: TObject);
    procedure StopBtnClick(Sender: TObject);
    procedure StayOnTopChkClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure OpenBtnClick(Sender: TObject);
    procedure Button4Click(Sender: TObject);
    procedure Button2Click(Sender: TObject);
    procedure Button1Click(Sender: TObject);
  private
    FMax:Integer;
    AcmeEmail: string;
    AcmeDomain: string;
    CertPassword: string;
    CertFile: string;
    PrivateKeyFile: string;
    HttpServer: TmodWebServer;
    WebServers: TWebServers;
    ChallengeServer: TmodWebServer;
    procedure OpenURL;
    procedure UpdateStatus;
    procedure HttpServerBeforeOpen(Sender: TObject);
    procedure HttpServerAfterOpen(Sender: TObject);
    procedure HttpServerAfterClose(Sender: TObject);
    procedure HttpServerChanged(Listener: TmnListener);
    procedure Cert2;
    procedure TestImage;
    procedure Start;
    procedure Stop;
    procedure ServerLog(const S: String);
  public
  end;

var
  Main: TMain;

implementation

{$R *.DFM}

procedure TMain.ServerLog(const S: String);
begin
  Memo.Lines.Add(S);
end;

procedure TMain.Start;
begin
  ChallengeServer.Enabled := UseSSLChk.Checked and StagingChk.Checked;

  if WebServers.Start then
  begin
    if UseSSLChk.Checked then
      ServerLog('use https://localhost:' + PortEdit.Text + '/doc/')
    else
      ServerLog('use http://localhost:' + PortEdit.Text + '/doc/');
  end;
end;

procedure TMain.StartBtnClick(Sender: TObject);
begin
  Start;
end;

procedure TMain.Stop;
begin
  WebServers.Stop;
  StartBtn.Enabled:= true;
  MaxOfThreadsLabel.Caption := '0';
  LastIDLabel.Caption := '0';
end;

procedure TMain.StopBtnClick(Sender: TObject);
begin
  Stop;
end;

procedure TMain.UpdateStatus;
begin
  NumberOfThreads.Caption := IntToStr(HttpServer.Listener.Count);
  LastIDLabel.Caption := IntToStr(HttpServer.Listener.LastID);
end;

procedure TMain.HttpServerBeforeOpen(Sender: TObject);
var
  aPublicPath: string;
  aDocModule: TmodWebModule;
  aHomeModule: THomeModule;
begin
  aPublicPath := HomePathEdit.Text;
  if (LeftStr(aPublicPath, 2)='.\') or (LeftStr(aPublicPath, 2)='./') then
    aPublicPath := ExtractFilePath(Application.ExeName) + Copy(aPublicPath, 3, MaxInt);

  ChallengeServer.Bind:= BindEdit.Text;

  HttpServer.Bind := BindEdit.Text;
  HttpServer.Port := PortEdit.Text;
  HttpServer.IsSecure := UseSSLChk.Checked;
  if HttpServer.IsSecure then
  begin
//    HttpServer.CertificateFile := 'HttpServer.crt';
//    HttpServer.PrivateKeyFile := 'HttpServer.private.key';
    HttpServer.IsSecure := True;
    HttpServer.CertificateFile := CertFile;
    HttpServer.CertPassword := CertPassword;
    HttpServer.PrivateKeyFile := PrivateKeyFile;
  end;

  aDocModule := HttpServer.Module<TmodWebFileModule>;

  if aDocModule <> nil then
  begin
    with aDocModule as TmodWebFileModule do
      ServeFiles := ServeFiles + [serveIndex];
    aDocModule.PublicPath := aPublicPath;
    aDocModule.AliasName := DocAliasEdit.Text;
    (aDocModule as TmodWebFileModule).ServeFiles:= [serveEnabled, serveIndex, serveDefault, serveSmart];

    if KeepAliveChk.Checked then
      aDocModule.UseKeepAlive := ovYes
    else
      aDocModule.UseKeepAlive := ovNo;

    if CompressChk.Checked then
      aDocModule.UseCompressing := ovUndefined
    else
      aDocModule.UseCompressing := ovNo;

    HttpServer.SetFallbackRedirect('/'+aDocModule.AliasName+'/');
    //HttpServer.SetNotfound;
  end;

  aHomeModule := HttpServer.Module<THomeModule>;
  if aHomeModule <> nil then
  begin
    aHomeModule.AliasName := HomeAliasEdit.Text;
    aHomeModule.Web.AppPath := ExtractFilePath(Application.ExeName);


//    aHomeModule.Domain := 'localhost';
//    aHomeModule.Port := HttpServer.Port;
//    aHomeModule.AssetsURL := '/' + aHomeModule.AliasName + '/assets/';

    aHomeModule.PublicPath := IncludePathDelimiter(aPublicPath);
    aHomeModule.PrivatePath := aHomeModule.Web.AppPath;
    aHomeModule.Web.CompactMode := False;

    ForceDirectories(aHomeModule.PrivatePath + 'cache');
    ForceDirectories(aHomeModule.PrivatePath + 'temp');

    if KeepAliveChk.Checked then
      aHomeModule.UseKeepAlive := ovYes
    else
      aHomeModule.UseKeepAlive := ovNo;

    if CompressChk.Checked then
      aHomeModule.UseCompressing := ovUndefined
    else
      aHomeModule.UseCompressing := ovNo;
  end;
end;

function FindCmdLineValue(Switch: string; var Value: string; const Chars: TSysCharSet = ['/', '-']; Seprator: Char = ' '; IgnoreCase: Boolean = true): Boolean;
var
  I: Integer;
  S: string;
begin
  Switch := Switch + Seprator;
  for I := 1 to ParamCount do
  begin
    S := ParamStr(I);
    if (Chars = []) or CharInSet(S[1], Chars) then
      if IgnoreCase then
      begin
        if (AnsiCompareText(Copy(S, 2, Length(Switch)), Switch) = 0) then
        begin
          Result := True;
          Value := Copy(S, Length(Switch) + 2, Maxint);
          Exit;
        end;
      end
      else
      begin
        if (AnsiCompareStr(Copy(S, 2, Length(Switch)), Switch) = 0) then
        begin
          Result := True;
          Value := Copy(S, Length(Switch) + 2, Maxint);
          Exit;
        end;
      end;
  end;
  Result := False;
end;


procedure TMain.Cert2;
var
  s: TsslConfig;
  aCer, aCsr, aPubKey, aPrvKey: string;
begin
  s := TsslConfig.Create;
  try
    s.WriteInteger('req', 'default_bits', 2048);
    s.WriteInteger('req', 'Serial', 0);
    s.WriteInteger('req', 'Days', 300);
    s.WriteString('req', 'emailAddress', 'anasbash@hotmail.com');
    s.WriteString('req', 'distinguished_name', 'dn');
    s.WriteString('req', 'req_extensions', 'req_ext');

    s.WriteString('dn', 'C', 'SA');
    s.WriteString('dn', 'OU', 'Riyad Branch');
    s.WriteString('dn', 'O', 'Contoso');
    s.WriteString('dn', 'CN', 'EA123456789');

    s.WriteString('req_ext', 'basicConstraints', 'critical,CA:TRUE');
    s.WriteString('req_ext', 'keyUsage', 'critical,cRLSign,digitalSignature,keyCertSign');

    s.WriteString('alt_names', 'serial', '123456');
    s.WriteString('alt_names', 'ID', '310122393500003');
    s.WriteString('alt_names', 'code', '9950');
    s.WriteString('alt_names', 'address', 'MyAddress');
    s.WriteString('alt_names', 'category', 'Industry');

    MakeCertificate(ExtractFilePath(Application.ExeName)+ 'HttpServer.crt', ExtractFilePath(Application.ExeName)+ 'HttpServer.private.key', 'minilib', 'parmaja', 'SY', '', 2048, 0, 100);

    //MakeCertificate('HttpServer', s);
    {if SelfSignedCert(s) then
    begin
      aPubKey := s.ReadString('Result', 'PubKey', '');
      aPrvKey := s.ReadString('Result', 'PrvKey', '');
      aCer := s.ReadString('Result', 'Cer', '');
      aCsr := s.ReadString('Result', 'Csr', '');
    end;}
  finally
    s.Free;
  end;
end;

procedure TMain.TestImage;
//var
//  HttpClient: TmnHttpClient;
//  MemoryStream: TMemoryStream;
begin
(*  //LogEdit.Lines.Add('Getting from URL ' + HostEdit.Text);
  MemoryStream := TMemoryStream.Create;
  HttpClient := TmnHttpClient.Create;
  try
    HttpClient.UseCompressing := True;
    //HttpClient.UserAgent := 'blalbla';
    //HttpClient.Compressing := True;
    HttpClient.GetMemoryStream('http://127.0.0.1:81/html/laz-logo.png', MemoryStream);
    //LoadFromStream(HttpClient.Response.ContentType, MemoryStream);
    MemoryStream.SaveToFile(ExtractFilePath(Application.ExeName) + 'test.png');
  finally
    HttpClient.Free;
    MemoryStream.Free;
  end;
  //LogEdit.Lines.Add('Finished');
  *)
end;

procedure TMain.Button1Click(Sender: TObject);
begin
  //Renew certificate from https://letsencrypt.org/ (ACME v2, http-01 challenge)
  //Challenge server must be started to serve .well-known/acme-challenge
  //Check "Staging" to test against https://acme-staging-v02.api.letsencrypt.org
  //without hitting the production rate limits
  Log.WriteLn('Renew Domain: ' + AcmeDomain);
  Log.WriteLn('Renew Email: ' + AcmeEmail);
  RenewCertificate(
    AcmeDomain,
    AcmeEmail,
    CertFile,
    PrivateKeyFile,
    ExtractFilePath(ParamStr(0)) + 'acme\.well-known\',  StagingChk.Checked, ServerLog);
end;

procedure TMain.Button2Click(Sender: TObject);
begin
  if UseSSLChk.Checked then
    ShellExecute(Handle, 'Open', PWideChar('https://localhost:'+PortEdit.Text+'/home/'), nil, nil, 0)
  else
    ShellExecute(Handle, 'Open', PWideChar('http://localhost:'+PortEdit.Text+'/home/'), nil, nil, 0);
end;

procedure TMain.Button4Click(Sender: TObject);
begin
  SelfSignedCert(ExtractFilePath(Application.ExeName)+ 'HttpServer.crt', ExtractFilePath(Application.ExeName)+ 'HttpServer.private.key', 'Creative Solutions', 'Creative Solutions', 'SY', '', 2048, 0, 1);
end;

procedure TMain.FormCreate(Sender: TObject);
var
  aIni: TIniFile;
  function GetOption(AName, ADefault:string): string; overload;
  var
    s:string;
  begin
    s := '';
    if FindCmdLineValue(AName, s) then
      Result :=AnsiDequotedStr(s, '"')
    else
      Result := aIni.ReadString('options', AName, ADefault);
  end;

  function GetOption(AName: string; ADefault: Boolean): Boolean; overload;
  begin
    Result := aIni.ReadBool('options', AName, ADefault);
  end;

  function GetValue(ASection, AName: string; ADefault: string = ''): string; overload;
  begin
    Result := aIni.ReadString(ASection, AName, ADefault);
  end;

  function GetSwitch(AName, ADefault: string): string;//if found in cmd mean it is true
  var
    s:string;
  begin
    s := '';
    if FindCmdLineValue(AName, s) then
      Result := 'True'
    else
      Result := aIni.ReadString('options',AName, ADefault);
  end;

var
  aBounds: TRect;
begin
  Memo.Font.Name := 'Consolas';
  Memo.Font.Size := 10;
  WebServers := TWebServers.Create;
  InstallEventLog(ServerLog);

  ChallengeServer := TmodWebServer.Create;
  ChallengeServer.AddChallengeAcme(ExtractFilePath(ParamStr(0)) + 'acme\.well-known\');
  ChallengeServer.AddRedirectHttps;
  ChallengeServer.OnLog := ServerLog;
  WebServers.AddServer('ChallengeServer', ChallengeServer);

  HttpServer := TmodWebServer.Create;
  HttpServer.OnBeforeOpen := HttpServerBeforeOpen;
  HttpServer.OnAfterOpen := HttpServerAfterOpen;
  HttpServer.OnAfterClose := HttpServerAfterClose;
  HttpServer.OnChanged :=  HttpServerChanged;
  HttpServer.OnLog := ServerLog;
  WebServers.AddServer('HttpServer', HttpServer);

  HttpServer.Add(TmodWebFileModule, 'doc', 'doc');
  THomeModule.Create(HttpServer, 'home', 'home');
  HttpServer.SetNotfound;

  aIni := TIniFile.Create(ExtractFilePath(Application.ExeName) + 'config.ini');
  try
    HomePathEdit.Text := GetOption('homepath', '.\html');
    DocAliasEdit.Text := GetOption('doc.alias', 'doc');
    HomeAliasEdit.Text := GetOption('home.alias', 'home');
    BindEdit.Text := GetOption('bind', '0.0.0.0');
    PortEdit.Text := GetOption('port', '81');
    UseSSLChk.Checked := GetOption('ssl', false);
    KeepAliveChk.Checked := GetOption('keep_alive', false);
    CompressChk.Checked := GetOption('compress', false);

    ChallengeSSLChk.Checked := GetOption('challenge', False);
    StagingChk.Checked := GetOption('staging', False);

    AcmeEmail := GetValue('acme' , 'Email');
    AcmeDomain := GetValue('acme' , 'Domain');

    CertPassword := GetValue('cert' , 'cert_password');
    CertFile := CorrectPath(ExpandToPath(GetValue('cert' ,'certificate', './certificate.pem'), ExtractFilePath(Application.ExeName)));
    PrivateKeyFile := CorrectPath(ExpandToPath(GetValue('cert' ,'privatekey', './privatekey.pem'), ExtractFilePath(Application.ExeName)));

    aBounds.Left := aIni.ReadInteger('window', 'left', Left);
    aBounds.Top := aIni.ReadInteger('window', 'top', Top);
    aBounds.Width := aIni.ReadInteger('window', 'width', Width);
    aBounds.Height := aIni.ReadInteger('window', 'height', Height);
    BoundsRect := aBounds;
    StayOnTopChk.Checked := aIni.ReadBool('window', 'ontop', StayOnTopChk.Checked);
    AutoRunChk.Checked := aIni.ReadBool('window', 'autorun', AutoRunChk.Checked);
    AutoOpenChk.Checked := aIni.ReadBool('window', 'autoopen', AutoOpenChk.Checked);
  finally
    aIni.Free;
  end;
  if AutoRunChk.Checked then
     Start;
end;

procedure TMain.FormDestroy(Sender: TObject);
var
  aIni: TIniFile;
begin
  aIni := TIniFile.Create(ExtractFilePath(Application.ExeName) + 'config.ini');
  try
    aIni.WriteInteger('window', 'top', Top);
    aIni.WriteInteger('window', 'left', Left);
    aIni.WriteInteger('window', 'width', Width);
    aIni.WriteInteger('window', 'Height', Height);
    aIni.WriteBool('window', 'ontop', StayOnTopChk.Checked);
    aIni.WriteBool('window', 'autorun', AutoRunChk.Checked);
    aIni.WriteBool('window', 'autoopen', AutoOpenChk.Checked);

    aIni.WriteString('options', 'homepath', HomePathEdit.Text);
    aIni.WriteString('options', 'doc.alias', DocAliasEdit.Text);
    aIni.WriteString('options', 'home.alias', HomeAliasEdit.Text);
    aIni.WriteString('options', 'bind', BindEdit.Text);
    aIni.WriteString('options', 'port', PortEdit.Text);
    aIni.WriteBool('options', 'ssl', UseSSLChk.Checked);
    aIni.WriteBool('options', 'keep_alive', KeepAliveChk.Checked);
    aIni.WriteBool('options', 'compress', CompressChk.Checked);
    aIni.WriteBool('options', 'challenge', ChallengeSSLChk.Checked);
    aIni.WriteBool('options', 'staging', StagingChk.Checked);
  finally
    aIni.Free;
  end;
  FreeAndNil(HttpServer);
end;

procedure TMain.StayOnTopChkClick(Sender: TObject);
begin
  if StayOnTopChk.Checked then
    SetWindowPos(Handle, HWND_TOPMOST, 0, 0, 0, 0, SWP_NOMOVE or
      SWP_NOSIZE or SWP_NOACTIVATE)
  else
    SetWindowPos(Handle, HWND_NOTOPMOST, 0, 0, 0, 0, SWP_NOMOVE or
      SWP_NOSIZE or SWP_NOACTIVATE);
end;

procedure TMain.HttpServerAfterClose(Sender: TObject);
begin
  StartBtn.Enabled := True;
  StopBtn.Enabled := False;
end;

procedure TMain.HttpServerAfterOpen(Sender: TObject);
begin
  StartBtn.Enabled := False;
  StopBtn.Enabled := True;
  if AutoOpenChk.Checked then
    OpenURL;
end;

procedure TMain.HttpServerChanged(Listener: TmnListener);
begin
  if FMax < Listener.Count then
    FMax := Listener.Count;
  MaxOfThreadsLabel.Caption:=IntToStr(FMax);
  UpdateStatus;
end;

procedure TMain.OpenBtnClick(Sender: TObject);
begin
  OpenURL;
end;

procedure TMain.OpenURL;
begin
  if UseSSLChk.Checked then
    ShellExecute(Handle, 'Open', PWideChar('https://localhost:'+PortEdit.Text+'/'+DocAliasEdit.Text), nil, nil, 0)
  else
    ShellExecute(Handle, 'Open', PWideChar('http://localhost:'+PortEdit.Text+'/'+DocAliasEdit.Text), nil, nil, 0);
end;

end.

