unit mnWebModules;
{**
 *  This file is part of the "Mini Library"
 *
 * @license   modifiedLGPL (modified of http://www.gnu.org/licenses/lgpl.html)
 *            See the file COPYING.MLGPL, included in this distribution,
 * @author    Zaher Dirkey <zaher, zaherdirkey>
 * @author    Belal Hamed <belal, belalhamed@gmail.com>
 *}

{$M+}
{$H+}
{$IFDEF FPC}
{$MODE delphi}
{$WARN 5024 off : Parameter "$1" not used}
{$ENDIF}

{
            Userinfo       Host      Port                       URI (always started / )
            ┌──┴───┐ ┌──────┴────────┌┴┐┌────────────────────────┴───────────────────────────────┐
GET https://john.doe@www.example.com:123/username/forum/questions/?tag=networking&order=newest#top
    |                └──────┬──────┘    └───────────────┬────────┘└───────────┬─────────────┘ └┬─┘
    |                     Domain                      Path                  Query           Fragment
    |                                   └───┬───┘└──┬──┘└──┬─────┘          └─┬─┘
    |                                   Namespace Alias CurrentPath         Params
    └────────────────────────┬──────────┘         Module 
                           HomeURL
}

{**
-------------------
GET http://localhost/index.html HTTP/1.1
Host: localhost
Connection: Close

Post Body
-------------------

-------------------
method URI[path?params] http_version
headers[0]->Host: localhost
headers[1]->Connection: Close
headers[2]
-------------------

Notes:

  Last module without AliasName is the fallback module

*}

{**
  Ref: https://www.ntu.edu.sg/home/ehchua/programming/webprogramming/HTTP_Basics.html
*}
interface

uses
  SysUtils, Classes, syncobjs, StrUtils,
  DateUtils, mnLogs, mnBase64, mnDON, mnJSON,
  mnUtils, mnSockets, mnServers, mnStreams, mnStreamUtils,
  mnFields, mnParams, mnClasses, mnMultipartData, mnOpenSSL,
  mnModules;

type

  TmodWebModule = class;

  //ACME (Let's Encrypt) log event
  TacmeLog = procedure(const S: string) of object;

  TSendFileDisposition = (sdDefault, sdInline, sdAttachment);
  TmodServeFiles = set of (
    serveEnabled,
//    serveUnauthorized, //* if file not exist not to render the schema
    serveIndex,
    serveIndexRoot, //if it root serve index too not schema TODO
    serveSmart, //
    serveDefault
//    serveRender
  );

  TModuleOption = (
    moduleInternal,
    moduleSubModule
  );

  TModuleOptions = set of TModuleOption;

  TmodWebFileModule = class;

  { TwebFileCommand }

  TmodWebServer = class;

  { TmodWebModule }

  TmodWebModule = class abstract(TmodModule)
  private
    FOrigins: TStrings;
    FPublicPath: string;
    FPrivatePath: string;
    FLanguageSection: string;
    FOptions: TModuleOptions;

    procedure SetPublicPath(AValue: string);
    procedure SetOrigins(AValue: TStrings);
    procedure SetPrivatePath(const Value: string);

  protected
    procedure Created; override;
    procedure Started; override;
    procedure Init; override;

    procedure Log(S: string); override;
    procedure InternalError(ARequest: TmodRequest; var Handled: Boolean); override;
  public
    destructor Destroy; override;
  public
    //protocol://domain:port/namespace/alias/currentpath
    //--------HOST URL------/namespace/alias/currentpath
    //----------HOME URL--------------/currentpath
    Domain: string; //localhost
    Namespace: string; //Used it only to create default page, good for open webbrowser

    function GetDefaultURL: string; virtual;

    property Origins: TStrings read FOrigins write SetOrigins;

    //Public Directory
    property PublicPath: string read FPublicPath write SetPublicPath;
    //Private Directory
    property PrivatePath: string read FPrivatePath write SetPrivatePath;

    //If you want have different language section, default is empty
    property LanguageSection: string read FLanguageSection write FLanguageSection;
    property Options: TModuleOptions read FOptions write FOptions;
  end;
  { TmodWebFileModule }

  TmodWebFileModule = class(TmodWebModule)
  private
    FServeFiles: TmodServeFiles;
  protected
    FDefaultDocuments: TStringList;
    procedure SetDefaultDocuments(AValue: TStringList);
    procedure Init; override;
    procedure Created; override;
    procedure Started; override;
  public
    destructor Destroy; override;
    property DefaultDocuments: TStringList read FDefaultDocuments write SetDefaultDocuments;
    property ServeFiles: TmodServeFiles read FServeFiles write FServeFiles;
  end;

  TwebFileCommand = class(TwebCommand)
  private
    function GetModule: TmodWebFileModule;
  protected
    procedure Prepare(var Result: TmodRespondResult); override;
    procedure RespondResult(var Result: TmodRespondResult); override;
    procedure Created; override;
  public
    destructor Destroy; override;
    property Module: TmodWebFileModule read GetModule;
  end;

  TmodNotFoundModule = class(TmodWebModule)
  protected
    procedure Init; override;
  public
  end;

  { TmodRedirectModule }

  TmodRedirectModule = class(TmodWebModule)
  protected
    procedure Init; override;
    procedure DoMatch(ARequest: TmodRequest; var vMatch: Boolean); override;
  public
    OnlyRoot: Boolean;
    RedirectTo: string;
  end;

  { TmodForwardHttpsModule }

  TmodForwardHttpsModule = class(TmodWebModule)
  protected
    procedure Init; override;
  public
  end;

  { TmodWebModules }

  TmodWebModules = class(TmodModules)
  protected
    function CreateRequest(AStream: TmnBufferStream): TmodRequest; override;
  public
    procedure ParseHead(ARequest: TmodRequest; const RequestLine: string); override;
  end;

  { TmodWebServer }

  TmodWebServer = class(TmodModuleServer)
  private
    function GetModules: TmodWebModules;
  protected
    function CreateModules: TmodModules; override;
  public
    constructor Create; overload; override;
    constructor Create(APort: string); reintroduce; overload;
    procedure AddChallengeAcme(const AHomeDir: string);
    procedure AddFileModule(const Alias: string; const AHomeDir: string);
    procedure AddRedirectHttps;
    procedure SetFallbackRedirect(ToLocation: string);
    procedure SetRootRedirect(ToLocation: string);
    procedure SetNotfound;
    //Request/renew a certificate from Let's Encrypt (ACME v2) using HTTP-01 challenge
    //AChallengeDir must be served by AddChallengeAcme, pass its acme-challenge dir
    property Modules: TmodWebModules read GetModules;
  end;

  TmodWebServerClass = class of TmodWebServer;

  //*****************************************

  {$ifndef FPC}
  TmodWebEventProc = reference to procedure(vRequest: TmodRequest; vResponse: TwebResponse; var vResult: TmodRespondResult);

  TmodWebEventModule = class(TmodWebModule)
  protected
    FProc: TmodWebEventProc; //need discuss
    procedure Init; override;
  end;

  TmodWebEventServer = class(TmodWebServer)
  public
    constructor Create(const vPort: string; vProc: TmodWebEventProc); reintroduce;
  end;

  {**
    Files Commands
  *}

  { TmodHttpEventCommand }

  TmodHttpEventCommand = class(TwebFileCommand)
  public
    procedure RespondResult(var Result: TmodRespondResult); override;
  end;
  {$endif}

  { TmodHttpGetPostCommand }

  TwebGetPostCommand = class(TwebFileCommand)
  public
    procedure RespondResult(var Result: TmodRespondResult); override;
  end;

  //Handle cors :)

  TwebOptionCommand = class(TwebGetPostCommand)
  public
    procedure RespondResult(var Result: TmodRespondResult); override;
  end;

  { TwebPutCommand }

  TwebPutCommand = class(TwebFileCommand)
  protected
  public
    procedure RespondResult(var Result: TmodRespondResult); override;
  end;

  { TmodRedirectCommand }

  TmodRedirectCommand = class(TwebCommand)
  protected
  public
    procedure RespondResult(var Result: TmodRespondResult); override;
  end;

  Tmod404Command = class(TwebCommand)
  protected
  public
    procedure RespondResult(var Result: TmodRespondResult); override;
  end;

  { TmodForwardHttpsCommand }

  TmodForwardHttpsCommand = class(TwebCommand)
  protected
  public
    procedure RespondResult(var Result: TmodRespondResult); override;
  end;

  { TmodServerInfoCommand }

  TmodServerInfoCommand = class(TwebFileCommand)
  protected
    procedure RespondResult(var Result: TmodRespondResult); override;
  public
  end;

  { TmodDirCommand }

  TmodDirCommand = class(TwebFileCommand)
  protected
    procedure RespondResult(var Result: TmodRespondResult); override;
  public
  end;

  { TmodDeleteFileCommand }

  TmodDeleteFileCommand = class(TwebFileCommand)
  protected
    procedure RespondResult(var Result: TmodRespondResult); override;
  public
  end;

  { TWebServerItem }

  TWebServerItem = class(TmnNamedObject)
  private
    FOwnIt: Boolean;
    FServer: TmodWebServer;
    function GetStarted: Boolean;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Disconnect;
    procedure Start;
    procedure Stop;

    property Server: TmodWebServer read FServer;
    property Started: Boolean read GetStarted;
  end;

  TWebServersOption = (wsoOwnIt, wsoDefault);
  TWebServersOptions = set of TWebServersOption;

  { TWebServers }

  TWebServers = class(TmnNamedObjectList<TWebServerItem>)
  private
    FDefault: TmodWebServer;
    FStarted: Boolean;
    function GetItem(index: NativeInt): TmodWebServer;
    function GetDefault: TmodWebServer;
  protected
  public
    function AddServer(AName: string; AServer: TmodWebServer; Options: TWebServersOptions = [wsoOwnIt]): Integer;
    procedure Disconnect;
    function Start: Boolean;
    procedure Wait;
    function Stop: Boolean;
    function CountConnections: Integer;
    function Server<T: class>: T;
    property Started: Boolean read FStarted;
    property Default: TmodWebServer read GetDefault;
    property Item[index: NativeInt]: TmodWebServer read GetItem; default;
  end;

function WebFindDocument(const HomeDir, Path: string; out Document:string; Smart: Boolean = False): Boolean;
function WebExpandFile(HomeDir, Path: string; out Document: string; Smart: Boolean = False): Boolean;
function WebExpandToRoot(FileName: string; Root: string): string;
function FindDefaultDocument(Root: string; DefaultDocuments: TStringList): string;
procedure WebServeDir(Title, Path: string; Response: TwebResponse; Request: TmodRequest);
procedure WebServeFile(Response: TwebResponse; Request: TmodRequest; DefaultDocuments: TStringList; Options: TmodServeFiles);

procedure RenewCertificate(
            const ADomain, AEmail: string;
            const ACertificateFile, APrivateKeyFile: string;
            const AChallengeDir: string;
            Staging: Boolean; ALog: TacmeLog = nil
          );

//Returns the expiry date stored in the .expiry sidecar file (falls back to
//parsing the PEM).  Returns 0 when the certificate file does not exist.
function GetCertExpiryDate(const ACertificateFile: string): TDateTime;

//Returns how many whole days remain before the certificate expires (UTC now).
//Negative = already expired.  Returns MaxInt when the expiry cannot be read.
function GetCertDaysLeft(const ACertificateFile: string): Integer;

function IsJWT(const S: string): Boolean;
function JWTEncode(const Payload: UTF8String; const Secret: UTF8String): string;
function JWTPayload(const Token: string; const Secret: string): TDON_Object;

function WebServers: TWebServers;

implementation

uses
  mnMIME, mnACME;

var
  FWebServers: TWebServers = nil;
 
function WebServers: TWebServers;
begin
  if FWebServers = nil then
    FWebServers := TWebServers.Create;
  Result := FWebServers;
end;

function IsJWT(const S: string): Boolean;
begin
  Result := (Length(S) > 0) and (S.CountChar('.') = 2);
end;

function JWTEncode(const Payload: UTF8String; const Secret: UTF8String): string;
var
  HeaderB64, PayloadB64: UTF8String;
  Signature: UTF8String;
begin
  HeaderB64 := Base64Encode('{"alg":"HS256","typ":"JWT"}');
  PayloadB64 := Base64Encode(Payload);
  Signature := HmacSHA256Base64(Secret, HeaderB64 + '.' + PayloadB64);
  Result := HeaderB64 + '.' + PayloadB64 + '.' + Signature;
end;

function JWTPayload(const Token: string; const Secret: string): TDON_Object;
var
  Parts: TArray<string>;
  HeaderB64, PayloadB64, SigB64: string;
  Payload: UTF8String;
  ExpectedSig: UTF8String;
begin
  Result := nil;
  Parts := Token.Split(['.']);
  if Length(Parts) <> 3 then
    Exit;

  HeaderB64 := Parts[0];
  PayloadB64 := Parts[1];
  SigB64 := Parts[2];

  ExpectedSig := HmacSHA256Base64(Secret, HeaderB64 + '.' + PayloadB64);

  if ExpectedSig <> SigB64 then
    Exit;

  Payload := Base64Decode(PayloadB64);
  if Payload = '' then
    Exit;

  try
    JsonParseString(Result, Payload, [jsoSafe]);
  except
    Result := nil;
  end;
end;

function WebFindDocument(const HomeDir, Path: string; out Document:string; Smart: Boolean = False): Boolean;
var
  aTruncPath: string;
begin
  Document := HomeDir;
  // path = '' or '/' or './' or '../'
  if not ((Path = '') or StartsDelimiter(Path) or StartsStr('./', Path) or StartsStr('../', Path)) then //* some file or Dir names starts with . like '.well-known/acme-challenge/'
    Document := IncludePathDelimiter(Document);
  Document := ExpandFile(Document + Path);

  Result := FileExists(Document) or DirectoryExists(Document);
  if Smart and not Result and (Path <> '') then
  begin
    aTruncPath := TruncPath(Path, -1);
    if aTruncPath='' then
    begin
      Document := IncludePathDelimiter(HomeDir);
      Result := DirectoryExists(Document);
    end
    else
      Result := WebFindDocument(HomeDir, aTruncPath, Document, Smart);
  end;
end;

function WebExpandFile(HomeDir, Path: string; out Document: string; Smart: Boolean): Boolean;
begin
  HomeDir := ExcludePathDelimiter(ExpandFile(CorrectPath(HomeDir)));
  Result := WebFindDocument(HomeDir, CorrectPath(Path), Document, Smart);
end;

function WebExpandToRoot(FileName: string; Root: string): string;
begin
  if (FileName <> '') then
  begin
    if StartsStr('../', FileName) or StartsStr('..\', FileName) then
      Result := ExpandFileName(IncludePathDelimiter(Root) + FileName)
    else if StartsStr('./', FileName) or StartsStr('.\', FileName) then
      Result := IncludePathDelimiter(Root) + Copy(FileName, 3, MaxInt)
    else if StartsDelimiter(FileName) then
      Result := IncludePathDelimiter(Root) + Copy(FileName, 2, MaxInt)
    else
      Result := IncludePathDelimiter(Root) + FileName;
  end
  else
    Result := '';
end;

function FindDefaultDocument(Root: string; DefaultDocuments: TStringList): string;
var
  i: Integer;
  aFile: string;
begin
  if DefaultDocuments = nil then
    exit(Root);
  //TODO baaad you need to lock before access
  Root := IncludePathDelimiter(Root);
  for i := 0 to DefaultDocuments.Count - 1 do
  begin
    aFile := Root + DefaultDocuments[i];
    if FileExists(aFile) then
    begin
      Result := aFile;
      Exit;
    end;
  end;

  if DefaultDocuments.Count <> 0 then
    Result := Root + DefaultDocuments[0]
  else
    Result := Root;
end;

{ TmodWebModule }

procedure TmodWebModule.SetPrivatePath(const Value: string);
begin
  FPrivatePath := Value;
end;

procedure TmodWebModule.SetPublicPath(AValue: string);
begin
  if FPublicPath = AValue then
	  exit;
  FPublicPath := AValue;
end;

procedure TmodWebModule.SetOrigins(AValue: TStrings);
begin
  if FOrigins=AValue then Exit;
  FOrigins.Assign(AValue);
end;

procedure TmodWebModule.Created;
begin
  inherited;
  UseKeepAlive := ovUndefined;
  UseCompressing := ovNo;
  UseWebSocket := True;
  FOrigins := TStringList.Create;
end;

procedure TmodWebModule.Started;
begin
  if FPrivatePath = '' then
    FPrivatePath := GetCurrentDir;
  if FPublicPath = '' then
    FPublicPath := ExtractFilePath(ParamStr(0));
  inherited;
end;

procedure TmodWebModule.Init;
begin
  inherited;
  Protocols := [sHTTPProtocol_100, sHTTPProtocol_101];
end;

function TmodWebModule.GetDefaultURL: string;
begin   
  if Domain <> '' then
    Result := Domain
  else
    Result := 'localhost';
    
  if Server.IsSecure then
  begin
    Result := 'https://' + Result;
    if Server.UsedPort <> '443' then
      Result := Result + ':' + Server.UsedPort;    
  end
  else
  begin
    Result := 'http://' + Result;
    if Server.Port <> '80' then
      Result := Result + ':' + Server.UsedPort;    
  end;    
  Result := Result + Domain + AddStartURL(Namespace) + AddStartURL(AliasName);
end;

procedure TmodWebModule.InternalError(ARequest: TmodRequest; var Handled: Boolean);
begin
  inherited;
  ARequest.Stream.WriteUTF8Line(sHTTPProtocol_101 + ' 500 Internal Server Error');
  ARequest.Stream.WriteUTF8Line('');
  Handled := True;
end;

destructor TmodWebModule.Destroy;
begin
  FreeAndNil(FOrigins);
  inherited;
end;

procedure TmodWebModule.Log(S: string);
begin
  inherited;
  Server.Log(S);
end;

{ TmodWebFileModule }

procedure TmodWebFileModule.SetDefaultDocuments(AValue: TStringList);
begin
  FDefaultDocuments.Assign(AValue);
end;

procedure TmodWebFileModule.Init;
begin
  inherited;
  RegisterCommand('GET', TwebGetPostCommand, True);
  RegisterCommand('POST', TwebGetPostCommand);
  RegisterCommand('OPTIONS', TwebOptionCommand);
  RegisterCommand('INFO', TmodServerInfoCommand);
end;

procedure TmodWebFileModule.Created;
begin
  inherited;
  FDefaultDocuments := TStringList.Create;
  FDefaultDocuments.Add('index.html');
  FDefaultDocuments.Add('index.htm');
  FDefaultDocuments.Add('default.html');
  FDefaultDocuments.Add('default.htm');
  ServeFiles:= [serveEnabled, serveIndex, serveDefault, serveSmart];
end;

procedure TmodWebFileModule.Started;
begin
  inherited;
  if PublicPath = '' then
    raise Exception.Create('Home path not set!');
end;

destructor TmodWebFileModule.Destroy;
begin
  FreeAndNil(FDefaultDocuments);
  inherited;
end;

{ TmodForwardHttpsModule }

procedure TmodForwardHttpsModule.Init;
begin
  inherited;
  RegisterCommand('', TmodForwardHttpsCommand, True);
end;

{ TwebFileCommand }

function TwebFileCommand.GetModule: TmodWebFileModule;
begin
  Result := (inherited Module) as TmodWebFileModule;
end;

procedure TwebFileCommand.RespondResult(var Result: TmodRespondResult);
begin
  inherited;
end;

procedure TwebFileCommand.Prepare(var Result: TmodRespondResult);
begin
  inherited;
  Response.PublicPath := Module.PublicPath;
end;

procedure TwebFileCommand.Created;
begin
  inherited Created;
end;

{ TwebGetPostCommand }

{function CompressSize(vData: PByte; vLen: Integer): TFileSize;
var
  p: Pointer;
  aLen: Integer;
begin
  if vLen<>0 then
  begin
    ZCompress(Pointer(vData), vLen, p, aLen);
    Result := aLen;
    FreeMem(p);
  end
  else
    Result := 0;
end;}

procedure WebServeDir(Title, Path: string; Response: TwebResponse; Request: TmodRequest);
var
  Files: TStringList;
  procedure AddLink(s: string; IsDir: Boolean);
  begin
    Response.Stream.WriteUTF8Line('<li>');
    if IsDir then    
      Response.Stream.WriteUTF8Line('<a href="' + s + '/">' + s + '</a>')
    else
      Response.Stream.WriteUTF8Line('<a href="' + s + '">' + s + '</a>');
    Response.Stream.WriteUTF8Line('<br/>');
    Response.Stream.WriteUTF8Line('</li>');
  end;
var
  s: string;
begin
  Response.ContentType := DocumentToContentType('html');
  Files := TStringList.Create;
  try
    Response.Stream.WriteUTF8Line('<!DOCTYPE html>');
    Response.Stream.WriteUTF8Line('<html>');
    Response.Stream.WriteUTF8Line('<head>');
    Response.Stream.WriteUTF8Line('<title> Index of ' + Title + '</title>');
    Response.Stream.WriteUTF8Line('<link rel="icon" href="data:," />'); //disable call favicon.ico
    Response.Stream.WriteUTF8Line('<meta charset="UTF-8" />');

    Response.Stream.WriteUTF8Line('<style> body { font-family: monospace; } </style>');
    Response.Stream.WriteUTF8Line('</head>');
    Response.Stream.WriteUTF8Line('<body>');
    EnumFiles(Files, Path, '*.*', [efDirectory]);
    Response.Stream.WriteUTF8Line('<h3>Index of ' + Title + '</h3>');
    Response.Stream.WriteUTF8Line('<h4>Dirs</h4>');
    Response.Stream.WriteUTF8Line('<ul>');

    AddLink('..', True);

    for s in Files do
    begin
      if not StartsText('.', s) then
        AddLink(s, True);
    end;
    Response.Stream.WriteUTF8Line('</ul>');
    Response.Stream.WriteUTF8Line('<h4>Files</h4>');
    Files.Clear;
    EnumFiles(Files, Path, '*.*', [efFile]);
    Response.Stream.WriteUTF8Line('<ul>');
    for s in Files do
    begin
      if not StartsText('.', s) then
        AddLink(s, False);
    end;
    Response.Stream.WriteUTF8Line('</ul>');
    Response.Stream.WriteUTF8Line('</body>');
    Response.Stream.WriteUTF8Line('</html>');
  finally
    Files.Free;
  end;
end;

procedure WebServeFile(Response: TwebResponse; Request: TmodRequest; DefaultDocuments: TStringList; Options: TmodServeFiles);
var
  aDocument, aRequestDocument, aFile, aHomeDir: string;

  {function FindDocument(Path: string; Smart: Boolean = False): Boolean;
  begin
    if Path = '' then
      exit(False);

    aPath := Path;
    // path = '' or '/' or './' or '../'
    if not ((aPath = '') or StartsDelimiter(aPath) or StartsStr('./', aPath) or StartsStr('../', aPath)) then //* some file or Dir names starts with . like '.well-known/acme-challenge/'
      aDocument := IncludePathDelimiter(aHomeDir);
    aDocument := ExpandFile(aDocument + aPath);

    Result := FileExists(aDocument) or DirectoryExists(aDocument);
    if Smart and not Result then
      Result := FindDocument(TruncPath(Path, -1), Smart);
  end;}
begin

(*

  '/web'               path = ''
  '/web/'              path = '/'
  '/web/dashbord'     path = '/dashbord' is dir
  '/web/dashbord/'    path = '/dashbord' is dir
  '/web/dashbord/index' path = '/dashbord/index' is not dir
  '/web/dashbord/index.html' file

*)

//-BUG: http://localhost:8080/doc/laz-logo.png/

  aHomeDir := ExpandFile(CorrectPath(ExcludePathDelimiter(Response.PublicPath)));

  WebExpandFile(aHomeDir, Request.CurrentPath, aRequestDocument, False);

  if not WebExpandFile(aHomeDir, Request.CurrentPath, aDocument, serveSmart in Options) then
    Response.Answer := hrUnauthorized
  else if ((Request.CurrentPath = '') and not FileExists(aDocument)) or (not EndsDelimiter(aRequestDocument) and DirectoryExists(aRequestDocument)) then
  //                                                                  http://127.0.0.1:81/web  to   http://127.0.0.1:81/web/
  begin
    //http://127.0.0.1:81
    //http://127.0.0.1:81/
    //http://127.0.0.1:81/index.html
    //http://127.0.0.1:81/test/web

    //https://developer.mozilla.org/en-US/docs/Web/HTTP/Redirections
    //Request.Address := IncludeURLDelimiter(Request.Address);
    //Response.SendHead(sHTTPProtocol1 + ' 301 Moved Permanently');
    Response.Answer := hrRedirect;
    //Response.SendHead(sHTTPProtocol1 + ' 307 Temporary Redirect');
    Response.Redirect := IncludeURLDelimiter(Request.Path);
    Response.SendHeader;
  end
  else
  begin
    if (serveDefault in Options) and EndsDelimiter(aDocument) {and DirectoryExists(aDocument)} then
    begin
      aFile := FindDefaultDocument(aDocument, DefaultDocuments);
      if FileExists(aFile) then
        aDocument := aFile;
    end;

    if (serveIndex in Options) and EndsDelimiter(aDocument) then
    begin
      Response.Answer := hrOK;
      Response.ContentType := 'text/html';
      WebServeDir(Request.Path, aDocument, Response, Request)
    end
    else
    begin
      if StartsText('.', ExtractFileName(aDocument)) then //no files starts with dots, TODO no Dirs in path
        Response.Answer := hrForbidden
      else if FileExists(aDocument) then
        Response.SendFile(aDocument)
      else
        Response.Answer := hrNotFound;
    end;
  end;
end;

procedure TwebGetPostCommand.RespondResult(var Result: TmodRespondResult);
begin
  WebServeFile(Response, Request, Module.DefaultDocuments, Module.ServeFiles);
  inherited;
end;

{ TmodServerInfoCommand }

procedure TmodServerInfoCommand.RespondResult(var Result: TmodRespondResult);
begin
  inherited;
  Response.Answer := hrOK;
  Response.SendHeader;
  //Response.Stream.WriteLine('Server is running on port: ' + Module.Server.UsedPort);
  Response.Stream.WriteLine(Utf8String('the server is: "' + ParamStr(0) + '"'));
end;

{ TwebPutCommand }

procedure TwebPutCommand.RespondResult(var Result: TmodRespondResult);
var
  aFile: TFileStream;
  aFileName: string;
begin
  inherited;
  aFileName := Request.Params.Values['FileName'];
  aFileName := ExtractFileName(aFileName);
  if aFileName = '' then
  begin
    Response.Answer := hrForbidden;
    exit;
  end;
  aFile := TFileStream.Create(IncludeTrailingPathDelimiter(Response.PublicPath) + aFileName, fmCreate);
  try
    Response.Stream.ReadStream(aFile, Request.ContentLength);
  finally
    aFile.Free;
  end;
end;

{ TmodRedirectCommand }

procedure TmodRedirectCommand.RespondResult(var Result: TmodRespondResult);
begin
  inherited;
  if (Request.Path = '') or (Request.Path = '/') then
    Response.RespondRedirectTo((Module as TmodRedirectModule).RedirectTo)
  else
    Response.RespondNotFound;
end;

{ TmodForwardHttpsCommand }

procedure TmodForwardHttpsCommand.RespondResult(var Result: TmodRespondResult);
var
  aHost: string;
begin
  inherited;
  aHost := Response.Request.Host;
  if (Module.Server.UsedPort <> '') and (Module.Server.Port <> '443') then
    aHost := aHost + ':' + Module.Server.UsedPort;
  Response.RespondRedirectTo('https://' + aHost + Response.Request.URI);
end;

{ TmodDirCommand }

procedure TmodDirCommand.RespondResult(var Result: TmodRespondResult);
var
  i: Integer;
  aStrings: TStringList;
  //aPath: string;
  aFilter: string;
begin
  inherited;
  Response.Stream.WriteCommand('OK');
  aFilter := Request.Params.Values['Filter'];
  //aPath := IncludeTrailingPathDelimiter(Root);
  if aFilter = '' then
    aFilter := '*.*';
  aStrings := TStringList.Create;
  try
    //EnumFileList(aPath + aFilter, aStrings);
    for i := 0 to aStrings.Count - 1 do
    begin
      Response.Stream.WriteLine(IntToStr(i) + ': ' + aStrings[i]);
    end;
  finally
    aStrings.Free;
  end;
end;

{ TmodDeleteFileCommand }

procedure TmodDeleteFileCommand.RespondResult(var Result: TmodRespondResult);
var
  aFileName: string;
  aSafeName: string;
begin
  inherited;
  aFileName := Request.CurrentPath;
  aSafeName := ExtractFileName(aFileName);
  if (aSafeName = '') or (aSafeName <> aFileName) then
  begin
    Response.Answer := hrForbidden;
    exit;
  end;
  aFileName := IncludeTrailingPathDelimiter(Response.PublicPath) + aSafeName;
  if FileExists(aFileName) then
    DeleteFile(aFileName);
  Response.Stream.WriteCommand('OK');
end;

{ TWebServerItem }

function TWebServerItem.GetStarted: Boolean;
begin
  Result := (Server <> nil) and (Server.Started);
end;

constructor TWebServerItem.Create;
begin
  inherited;
end;

destructor TWebServerItem.Destroy;
begin
  if FOwnIt then
    FreeAndNil(FServer);
  inherited;
end;

procedure TWebServerItem.Disconnect;
begin
  if Server <> nil then
    Server.Disconnect;
end;

procedure TWebServerItem.Start;
begin
  if Server <> nil then
  begin
    Server.Start;
  end;
end;

procedure TWebServerItem.Stop;
begin
  if Server <> nil then
  begin
    Server.Stop;
  end;
end;

{ TWebServers }

function TWebServers.AddServer(AName: string; AServer: TmodWebServer; Options: TWebServersOptions): Integer;
var
  item: TWebServerItem;
begin
  item := TWebServerItem.Create;
  item.Name := AName;
  item.FServer := AServer;
  item.FServer.Name := AName;
  item.FOwnIt := wsoOwnIt in Options;
  Result := Add(item);
  if wsoDefault in Options then
    FDefault := AServer;
end;

function TWebServers.CountConnections: Integer;
var
  item : TWebServerItem;
begin
  Result := 0;
  for item in Self do
    if (item.Server <> nil) and item.Server.Started then
      Result := Result + item.Server.Count;
end;

procedure TWebServers.Disconnect;
var
  item: TWebServerItem;
begin
  for item in Self do
  begin
    if (item.Server <> nil) and item.Server.Started then
      item.Disconnect;
  end;
end;

function TWebServers.GetDefault: TmodWebServer;
begin
  if FDefault <> nil then
    Result := FDefault
  else
    Result := First.Server;
end;

function TWebServers.GetItem(index: NativeInt): TmodWebServer;
begin
  Result := (inherited Items[index]).Server;
end;

function TWebServers.Server<T>: T;
var
  i: Integer;
begin
  for I := 0 to Count-1 do
    if Items[i].Server is T then
      Exit(Items[i].Server as T);

  Result := nil;
end;

function TWebServers.Start: Boolean;
var
  item: TWebServerItem;
  ItemsStarted: Integer;
begin
  ItemsStarted := 0;
  for item in Self do
  begin
    if (item.Server <> nil) and item.Server.Enabled and not item.Server.Started then
    begin
      item.Start;
      Inc(ItemsStarted);
    end;
  end;
  if ItemsStarted > 0 then
    FStarted := True;
  Result := ItemsStarted > 0;
end;

function TWebServers.Stop: Boolean;
var
  item: TWebServerItem;
  ItemsStopped: Integer;
begin
  ItemsStopped := 0;
  for item in Self do
  begin
    if (item.Server <> nil) and item.Server.Started then
    begin
      item.Stop;
      Inc(ItemsStopped);
    end;
  end;
  FStarted := False;
  Result := ItemsStopped > 0;
end;

procedure TWebServers.Wait;
var
  item: TWebServerItem;
begin
  for item in Self do
  begin
    if (item.Server <> nil) and item.Server.Enabled then
      item.Server.Wait;
  end;
end;

{ TwebFileCommand }

destructor TwebFileCommand.Destroy;
begin
  inherited;
end;

{ TmodRedirectModule }

procedure TmodRedirectModule.Init;
begin
  inherited;
  RegisterCommand('', TmodRedirectCommand, True);
end;

constructor TmodWebServer.Create(APort: string);
begin
  Create;
  if APort <> '' then
    Port := APort;
end;

{ TmodAcmeChallengeServer }

function TmodWebServer.CreateModules: TmodModules;
begin
  Result := TmodWebModules.Create(Self);
end;

function TmodWebServer.GetModules: TmodWebModules;
begin
  Result := inherited Modules as TmodWebModules;
end;

constructor TmodWebServer.Create;
begin
  inherited;
  Port := '80';
end;

const
  sAcmeNameDir = 'well-known';

procedure TmodWebServer.AddChallengeAcme(const AHomeDir: string);
begin
  if (Modules.Find(sAcmeNameDir) = nil) and (AHomeDir<>'') then
  begin
    //* http://localhost/.well-known/acme-challenge/index.html
    with TmodWebFileModule.Create(Self, sAcmeNameDir, '.' + sAcmeNameDir) do
    begin
      Level := -1;
      PublicPath := AHomeDir;
    end;
    //* use certbot Dir to "Application.Location + 'acme'" because certbot will create Dir .well-known
  end;
end;

const
  sForwardHttps = 'ForwardHttps';

procedure TmodWebServer.AddFileModule(const Alias: string; const AHomeDir: string);
begin
  if Modules.Find(Alias) = nil then
  begin
    with TmodWebFileModule.Create(Self, Alias, Alias) do
    begin
      Level := -1;
      PublicPath := AHomeDir;
    end;
  end;
end;

procedure TmodWebServer.AddRedirectHttps;
begin
  if Modules.Find(sForwardHttps) = nil then
  begin
    with TmodForwardHttpsModule.Create(Self, sForwardHttps) do
    begin
        //Level := 0;
    end;
  end;
end;

procedure TmodWebServer.SetFallbackRedirect(ToLocation: string);
var
  aModule: TmodRedirectModule;
begin
  aModule := Modules.Find<TmodRedirectModule>;
  if aModule = nil then
  begin
    aModule := TmodRedirectModule.Create(Self, 'redirect');
    aModule.RedirectTo := ToLocation;
  end;
end;

procedure TmodWebServer.SetNotfound;
var
  aModule: TmodNotFoundModule;
begin
  aModule := Modules.Find<TmodNotFoundModule>;
  if aModule = nil then
    TmodNotFoundModule.Create(Self, 'notfound');
end;

procedure TmodWebServer.SetRootRedirect(ToLocation: string);
var
  aModule: TmodRedirectModule;
begin
  aModule := Modules.Find<TmodRedirectModule>;
  if aModule = nil then
  begin
    aModule := TmodRedirectModule.Create(Self, 'redirect');
    aModule.Level := -1;
    aModule.OnlyRoot := True;
    aModule.RedirectTo := ToLocation;
  end;
end;

procedure RenewCertificate(
            const ADomain, AEmail: string;
            const ACertificateFile, APrivateKeyFile: string;
            const AChallengeDir: string;
            Staging: Boolean; ALog: TacmeLog = nil
          );
var
  aAccountKeyFile, aAccountKidFile, aAccountSuffix, aDirectoryURL: string;
begin
  if (ADomain = '') or (AEmail = '') then
    raise Exception.Create('Domain and EMail must be defined');
  //Staging and production have separate accounts (kid), so keep separate key/kid files
  if Staging then
  begin
    aDirectoryURL := cLetsEncryptStaging;
    aAccountSuffix := '-staging'
  end
  else
  begin
    aDirectoryURL := cLetsEncryptProduction;
    aAccountSuffix := '';
  end;
  //Account key and kid are stored next to the certificate
  aAccountKeyFile := IncludePathDelimiter(ExtractFilePath(ACertificateFile)) + 'acme-account' + aAccountSuffix + '.key';
  aAccountKidFile := IncludePathDelimiter(ExtractFilePath(ACertificateFile)) + 'acme-account' + aAccountSuffix + '.kid';
  AcmeRenewCertificate(ADomain, AEmail, ACertificateFile, APrivateKeyFile, aAccountKeyFile, aAccountKidFile, AChallengeDir, ALog, aDirectoryURL);
end;

function GetCertExpiryDate(const ACertificateFile: string): TDateTime;
begin
  Result := CertExpiryDateFromFile(ACertificateFile);
end;

function GetCertDaysLeft(const ACertificateFile: string): Integer;
begin
  Result := CertDaysLeft(ACertificateFile);
end;

{ TmodCustomWebModules }

procedure TmodWebModules.ParseHead(ARequest: TmodRequest; const RequestLine: string);
begin
  inherited;
  //ARequest.ParsePath(ARequest.URI); duplicate in parse head :)
  ARequest.Command := ARequest.Method; //Default command name of not provided by child class
end;

{$ifndef FPC}

{ TmodHttpEventCommand }

procedure TmodHttpEventCommand.RespondResult(var Result: TmodRespondResult);
begin
  inherited;
  TmodWebEventModule(Module).FProc(Request, Response, Result);
end;

{ TmodWebEventServer }

constructor TmodWebEventServer.Create(const vPort: string; vProc: TmodWebEventProc);
var
  aModule: TmodWebEventModule;
begin
  inherited Create;

  aModule := TmodWebEventModule.Create(Self, 'web', 'doc');
  aModule.FProc := vProc;

  Port := vPort;
end;

{ TmodWebEventModule }

procedure TmodWebEventModule.Init;
begin
  // inherited;
  RegisterCommand('Event', TmodHttpEventCommand, true);
end;
{$endif FPC}

{ TwebOptionCommand }

procedure TwebOptionCommand.RespondResult(var Result: TmodRespondResult);
begin
  inherited;

  Response.Answer := hrOK;
  Response.PutHeader('server', sMiniLibServer);
  Response.PutHeader('Allow', 'GET, POST, PUT, DELETE, PATCH, HEAD, OPTIONS');
//  PutHeader('Access-Control-Allow-Headers', 'Origin, Accept, Accept-  Version, Content-Length, Content-MD5, Content-Type, Date, X-Api-Version, X-Response-Time, X-PINGOTHER, X-CSRF-Token,Authorization');
//  PutHeader('Access-Control-Allow-Methods', 'GET, POST, PUT, DELETE, PATCH, OPTIONS');
  Response.PutHeader('Access-Control-Allow-Method', 'GET, POST, PUT, DELETE, PATCH, HEAD, OPTIONS');
  Response.PutHeader('Access-Control-Allow-Headers', 'Location, Content-Type, Authorization, Accept, Origin, X-PINGOTHER');
  if (Module.Origins.Count = 0) then
  begin
    if Response.Request.Host <> ''  then    
      Response.PutHeader('Access-Control-Allow-Origin', Response.Request.Host)
    else
      Response.PutHeader('Access-Control-Allow-Origin', '*');
  end
  else if Module.Origins.IndexOf(Response.Request.Header['Origin']) >= 0 then
    Response.PutHeader('Access-Control-Allow-Origin', Response.Request.Header['Origin'])
  else
    Response.PutHeader('Access-Control-Allow-Origin', Module.Origins.CommaText);
end;

function TmodWebModules.CreateRequest(AStream: TmnBufferStream): TmodRequest;
begin
  Result := TwebRequest.Create(nil, Astream);
end;

{ Tmod404Command }

procedure Tmod404Command.RespondResult(var Result: TmodRespondResult);
begin
  Response.Answer := hrNotFound;
  Response.ContentType := 'text/plain';
  Response.SendUTF8String('404 Not Found');
end;

{ TmodNotFoundModule }

procedure TmodNotFoundModule.Init;
begin
  inherited;
  RegisterCommand('', Tmod404Command, True);
end;

procedure TmodRedirectModule.DoMatch(ARequest: TmodRequest; var vMatch: Boolean);
begin
  if OnlyRoot and ((ARequest.Path = '') or (ARequest.Path = '/')) then
    vMatch := True
  else
    inherited;
end;

initialization
finalization
  FreeAndNil(FWebServers);
end.
