unit mnModules;
{$IFDEF FPC}
{$mode delphi}
{$modeswitch prefixedattributes}
{$modeswitch arrayoperators}
{$modeswitch arraytodynarray}
{$modeswitch functionreferences}{$modeswitch anonymousfunctions}
{$ENDIF}
{$H+}{$M+}
{**
 *  This file is part of the "Mini Library"
 *
 * @license   modifiedLGPL (modified of http://www.gnu.org/licenses/lgpl.html)
 *            See the file COPYING.MLGPL, included in this distribution,
 * @author    Zaher Dirkey <zaher, zaherdirkey>
 * @author    Belal Hamed <belal, belalhamed@gmail.com>
 *
 *  https://www.w3.org/Protocols/rfc2616/rfc2616-sec5.html
 *
 *
}

{  HEAD:
              userinfo       host      port
              ┌──┴───┐ ┌──────┴──────┐ ┌┴┐
  GET https://john.doe@www.example.com:123/forum/questions/?tag=networking&order=newest#top HTTP/1.1
  └┬┘ └────┬─┘└───────────┬──────────────┘└───────┬───────┘ └───────────┬─────────────┘└┬─┘ └───┬──┘
  method Scheme          Authority               Path                 Query        Fragment   Protocol
  └┬┘                                                       └───────────┬─────────────┘  
  Command                                                      Arguments/Params

  https://en.wikipedia.org/wiki/Uniform_Resource_Identifier

  REST tools
    https://resttesttest.com
    https://httpbin.org
    http://dummy.restapiexample.com/

  echo
    ws://ws.vi-server.org/mirror
}

interface

uses
  SysUtils, Classes, StrUtils, Types, DateUtils, {$ifdef FPC}ZStream,{$else}ZLib,{$endif}
  Generics.Defaults, mnStreamUtils, SyncObjs, Math,
  mnClasses, mnStreams, mnFields, mnParams, mnMIME, mnTypes, mnDON,
  {$ifdef FPC}
  sha1, base64,
  {$else}
  NetEncoding, Hash,
  {$endif}
  mnSockets, mnConnections, mnServers;

const
  cDefaultKeepAliveTimeOut = 50000; //TODO move module

type
  EmodModuleException = class(Exception);

  TmodModuleConnection = class;
  TmodModuleConnectionClass = class of TmodModuleConnection;

  TwebCommand = class;

  TmodModule = class;

  TmodHeaderState = (
    resHeaderSending,
    resHeadSent, //respond line, first line before header
    resHeaderSent,
    //resLatch, //raise exception when writing to stream , i don't like it!
    //resBodySent,
    //resSuccess,
    //resKeepAlive,
    resHeadReceived,
    resHeaderReceived,
    resEnd
    );

  TmodHeaderStates = set of TmodHeaderState;

  TmodAnswer = (
    hrNone,
    hrOK,
    hrNoContent,
    hrUnauthorized, //401
    hrForbidden, //403
    hrError, //500 Internal Error
    hrRedirect, //302
    hrNotModified,
    hrMovedTemporarily, //307
    hrPermanentRedirect, //308
    hrMovedPermanently, //301
    hrNotFound,
    hrSwitchingProtocols,
    hrServiceUnavailable,
    hrCustom
  );

  TmodAnswerHelper = record helper for TmodAnswer
    function ToString: string; //HTTP
    procedure FromNumber(Number: Integer); //HTTP
  end;

  TmodHeader = class(TmnHeader)
  private
    FStates: TmodHeaderStates;
  public
    function Domain: string;
    function Origin: string;
    function Host: string;
    property States: TmodHeaderStates read FStates;
    procedure Clear; override;
  end;

  TmodCommunicate = class;

  { TmodCommunicateStreamControl }

  TmodCommunicateStreamControl =  class(TmnStreamControl)
  private
    FCommunicate: TmodCommunicate;
  public
    procedure Writing(Count: Longint); override;
    procedure Reading(Count: Longint); override;
    property Communicate: TmodCommunicate read FCommunicate;
  end;

  { TmnwCookie }
  TmnwCookieOption =
  (
    Secured, //HTTPS only
    Stricted, //Stricted
    //None or Lax depends on Secured
    HostOnly,
    HttpOnly //JS script in client cant see it
  );

  TmnwCookieOptions = set of TmnwCookieOption;

  TmnwCookie = class(TmnNameValueObject)
  private
    FDomain: string;
    FPath: string;
    FAge: Integer;
    FOptions: TmnwCookieOptions;
    
    FDeleting: Boolean;
    FChanged: Boolean;
    procedure SetAge(const AValue: Integer);
    procedure SetDomain(const AValue: string);
    procedure SetPath(const AValue: string);
    procedure SetOptions(const Value: TmnwCookieOptions);
  protected
    procedure SetValue(const AValue: string); override;
    procedure Created; override;
  public
    function GetText: string;
    function GenerateValue: string;
    procedure Delete;
    procedure SetChanged;
    procedure ResetChanged;
    property Path: string read FPath write SetPath;
    property Domain: string read FDomain write SetDomain;
    property Age: Integer read FAge write SetAge;
    property Options: TmnwCookieOptions read FOptions write SetOptions;
    property Changed: Boolean read FChanged;
  end;

  { TmnwCookies }

  TmnwCookies = class(TmnNameValueObjectList<TmnwCookie>)
  public
    procedure SetRequestText(S: string);
    function GetRequestText: string;
    function SetCookie(const Domain, Path: string; const Name: string; const Value: string; Options: TmnwCookieOptions = []; Age: Integer = 31536000 {a year}): TmnwCookie;
  end;

  TmnCustomCommand = class;

  TmodCommunicate = class abstract(TmnObject)
  private
    FHead: string;
    FHeader: TmodHeader;
    FKeepAlive: Boolean;
    FCookies: TmnwCookies;
    FWritingStarted: Boolean;
    FContentLength: Int64;
    FParent: TmnCustomCommand;
    FStreamControl: TmodCommunicateStreamControl;

    FStamp: string;
    //function GetLatch: Boolean;
    //procedure SetLatch(const AValue: Boolean);
  protected
    procedure SetHead(const Value: string); virtual;
    procedure DoWriting(vCount: Longint);
    procedure DoReading(vCount: Longint);

    procedure SendHead;
    procedure ReceiveHead;

    procedure DoPrepareHeader; virtual;
    procedure DoSendHeader; virtual;
    procedure DoSetCookies; virtual;
    procedure DoHeaderSent; virtual;

    procedure InitProtocol; virtual;
    procedure DoHeaderReceived; virtual;
    function GetStream: TmnBufferStream; virtual; abstract;
  public
    constructor Create(ACommand: TmnCustomCommand);
    destructor Destroy; override;
    procedure SetTrigger(TriggerHeader: Boolean); virtual;
    property Stream: TmnBufferStream read GetStream;
    property Header: TmodHeader read FHeader;
    property Cookies: TmnwCookies read FCookies;
    function SetCookie(const vName, Value: string): TmnwCookie; overload;
    function GetCookie(const vNameSpace, vName: string): string;

    procedure Reset;
    //* WithHead: Is Head is already recieved elsewhere
    procedure ReceiveHeader(WithHead: Boolean = False); virtual;
    procedure SendHeader(WithHead: Boolean = True); virtual;

    procedure  Clear; virtual;

    function IsHeaderSent: Boolean;

    //Add new header, can dublicate
    procedure AddHeader(const AName: string; AValue: TDateTime); overload;
    procedure AddHeader(const AName, AValue: String); overload; virtual;
    procedure AddHeader(const AName: string; Values: TStringDynArray); overload;
    //Update header by name but adding new value to old value
    procedure PutHeader(AName, AValue: String);

    property Head: string read FHead write SetHead;
    property Parent: TmnCustomCommand read FParent;
    property ContentLength: Int64 read FContentLength write FContentLength;
    property KeepAlive: Boolean read FKeepAlive write FKeepAlive;
    //property Latch: Boolean read GetLatch write SetLatch;
    //need disccuss
    property Stamp: string read FStamp write FStamp;
  end;

  TmodRequestInfo = record
    Raw: String; //Full of first line of header

    //from raw :) raw = Method + URI + Protocol
    Method: string;
    Protocol: string;

    URI: string;
    //from URI :) URI = Path + Query
    Path: string;
    Query: string;

    Command: String;
    Client: String;
    IsSecure: Boolean;
  end;

  TmnRoute = class(TStringList)
  private
    FIsRooted: Boolean;
    function GetRoute(vIndex: Integer): string;
  public
//    Index: Integer; TODO
    //is started with / when parsed
    function ToPath: string;
    property IsRooted: Boolean read FIsRooted;
    property Route[vIndex: Integer]: string read GetRoute; default;    
  end;

  TmodOptionValue = (ovUndefined, ovNo, ovYes);

  //  class operator = (const Source: Boolean): TmodOptionValue;

  { TmodOptionValueHelper }

  TmodOptionValueHelper = record helper for TmodOptionValue
  private
    function GetAsBoolean: Boolean;
    procedure SetAsBoolean(const Value: Boolean);
    function GetAsString: String;
  public
    {class operator Explicit(const Source: Boolean): TmodOptionValue;
    class operator Implicit(Source : Boolean) : TmodOptionValue;
    class operator Implicit(Source : TmodOptionValue): Boolean;}
    property AsBoolean: Boolean read GetAsBoolean write SetAsBoolean;
    property AsString: string read GetAsString;
  end;

  { TmodRequest }

  TmodCommunicateUsing = record
    KeepAliveTimeOut: Integer;
    KeepAlive: TmodOptionValue;
    AcceptCompressing: TmodOptionValue; //asking server to send compressing
    Compressing: TmodOptionValue; //our data will sent compressed
    WebSocket: Boolean;
  end;

  TStreamMode = set of (
    smRequestCompress,
    smAllowCompress
  );

  TStreamModeHelper = record helper for TStreamMode
    function RequestCompress: Boolean;
    function AllowCompress: Boolean;
  end;

  TRequestType = (
	  rtNormal,
		rtWebSocket,
		rtFormData,
    rtJSONData
	);

  TmodRequest = class(TmodCommunicate)
  private
    FParams: TmnFields;
    FRequestType: TRequestType;
    FProtcolClass: TmnProtcolStreamProxyClass;
    FProtcolProxy: TmnProtcolStreamProxy;
    FChunkedProxy: TmnChunkStreamProxy;
    FStream: TmnBufferStream;
    FMode: TStreamMode;
    FNameSpace: string;
    FRoute: TmnRoute;
    FCharset: string;
    FContentType: string;
    
    FCurrentPath: String;
    FBasePath: String;
    procedure SetChunkedProxy(const Value: TmnChunkStreamProxy);
    procedure SetProtcolClass(const Value: TmnProtcolStreamProxyClass);
    function GetConnected: Boolean;
    function GetParam(Index: string): TmnField;
  protected
    Info: TmodRequestInfo;
    procedure Created; override;
    procedure DoHeaderReceived; override;
    procedure InitProtocol; override;

    function GetStream: TmnBufferStream; override;
    procedure InitProxies(vChunked: Boolean);
    procedure ResetProxies; virtual;
  public
    Use: TmodCommunicateUsing;
    constructor Create(ACommand: TmnCustomCommand; AStream: TmnBufferStream); //need trigger event
    procedure SetStream(AStream: TmnBufferStream; TriggerHeader: Boolean); //for http client
    destructor Destroy; override;
    procedure  Clear; override;

    function ReadString(out s: string): Boolean; overload;
    function ReadString(out s: string; Count: Integer): Boolean; overload;
    function ReadLine(out s: string): Boolean;

    property Raw: String read Info.Raw;

    //from raw
    property Method: string read Info.Method;
    property URI: string read Info.URI;
    property Protocol: string read Info.Protocol;
    //From URI :) URI = Path + Query
    property Path: string read Info.Path;
    property Query: string read Info.Query;

    //for module
    property Command: String read Info.Command write Info.Command;
    property Client: String read Info.Client write Info.Client;
    property IsSecure: Boolean read Info.IsSecure write Info.IsSecure;

    //Current Path is changable while passing it to modules or submodules/schemas/elements
    property CurrentPath: String read FCurrentPath;
    property BasePath: String read FBasePath;
    property Route: TmnRoute read FRoute write FRoute;

    property NameSpace: string read FNameSpace write FNameSpace;
    
    property Params: TmnFields read FParams; 
    property Param[Index: string]: TmnField read GetParam; default; 

    function CollectURI: string;
    //Delete Route[0] and CurrentPath
    // /p1/p2/   --> /p2/
    function PopSubPath(const CheckValue: string = ''): string;
    //
    property ChunkedProxy: TmnChunkStreamProxy read FChunkedProxy write SetChunkedProxy;

    //Compress on the fly, now we use deflate
    property Mode: TStreamMode read FMode;// write FMode;

    property RequestType: TRequestType read FRequestType write FRequestType;
    //WebSocket
    property ProtcolClass: TmnProtcolStreamProxyClass read FProtcolClass write SetProtcolClass;
    property ProtcolProxy: TmnProtcolStreamProxy read FProtcolProxy write FProtcolProxy;

    property Connected: Boolean read GetConnected;
  public
    property ContentType: string read FContentType;
    property Charset: string read FCharset;
  end;

  TmodFileDisposition = (
    fdResend, //Force send it even match stamp
    fdAttachment,
    fdInline //Over Attachment
  );
  TmodFileDispositions = set of TmodFileDisposition;

  TmodSendOption = (
    sndoAlreadyCompressed
  );

  TmodSendOptions = set of TmodSendOption;

  { TmodResponse }

  TmodResponse = class(TmodCommunicate)
  private
    FAnswer: TmodAnswer;
    FContentType: String;
    FDispositionFile: string;
    FCharset: string;
  protected
    FRequest: TmodRequest;
    procedure SetAnswer(const Value: TmodAnswer); virtual;
    procedure SetHead(const Value: string); override;
    function GetStream: TmnBufferStream; override;
    procedure InitProtocol; override;
  public
    constructor Create(ARequest: TmodRequest); virtual; //need trigger event
    function WriteString(const s: string): Boolean;
    function WriteLine(const s: string): Boolean;

    function SendUTF8String(const s: UTF8String): Boolean; overload;
    function SendString(const s: string): Boolean; overload;
    function SendStream(s: TStream; AAlias: string; ASize: Int64; AFileDate: TDateTime; FileDispositions: TmodFileDispositions = []): Boolean; overload;
    function SendStream(s: TStream; AAlias: string; ASize: Int64; AFileDate: TDateTime; FileDispositions: TmodFileDispositions; const AContentType: string): Boolean; overload;
    function SendStream(s: TStream; ASize: Int64; AOptions: TmodSendOptions = []): Boolean; overload;
    function SendStream(s: ImnStreamPersist; Count: Int64; AOptions: TmodSendOptions = []): Boolean; overload;

    function SendResource(const ResName: string; Alias: string): Boolean; overload;
    function SendFile(const AFileName: string; Alias: string = ''; FileDispositions: TmodFileDispositions = []): Boolean; overload;
    function SendFile(const AFileName: string; Alias: string; FileDispositions: TmodFileDispositions; const AContentType: string): Boolean; overload;

    function ReceiveStream(s: TStream): Int64; overload;
    function ReceiveStream(s: ImnStreamPersist; Count: Int64): Int64; overload;

    property Request: TmodRequest read FRequest;
    property ContentType: string read FContentType write FContentType;
    property Charset: string read FCharset write FCharset;
    property DispositionFile: string read FDispositionFile write FDispositionFile;
    property Answer: TmodAnswer read FAnswer write SetAnswer;
  end;

  TmodeResult = (
    mrSuccess,
    mrError,
    mrStayConnected //keep the stream connection alive, not the command
  );

  TmodeResults = set of TmodeResult;

  TmodRespondResult = record
    Status: TmodeResults;
    Timout: Integer;
  end;

  {
    Params: (info like remoteip)
    InHeader:
    OutHeader:

    Result: Success or error and message of error
  }

  { TmnCustomCommand }

  TmnCustomCommand = class(TmnNamedObject)
  private
    FRaiseExceptions: Boolean;
  protected
    FResponse: TmodResponse; //need discuss like http client
    FRequest: TmodRequest;

    procedure DoPrepareHeader(Sender: TmodCommunicate); virtual;
    procedure DoSendHeader(Sender: TmodCommunicate); virtual;
    procedure DoHeaderSent(Sender: TmodCommunicate); virtual;

    function CreateRequest(AStream: TmnConnectionStream): TmodRequest; virtual;
    function CreateResponse: TmodResponse; virtual;
    procedure Created; override;
    function SkipHeader: Boolean; virtual;
  public
    constructor Create;
    destructor Destroy; override;

    //Prepare called after created in lucking mode
    property RaiseExceptions: Boolean read FRaiseExceptions write FRaiseExceptions default False;
    property Request: TmodRequest read FRequest;
    property Response: TmodResponse read FResponse;
  end;

  TmnCustomCommandClass = class of TmnCustomCommand;

  TmnCustomServerCommand = class(TmnCustomCommand)
  public
    constructor Create(ARequest: TmodRequest);
  end;

  TmnCustomClientCommand = class(TmnCustomCommand)
  //move create request here
  public
    constructor Create;
  end;

  // Web

  TwebRequest = class(TmodRequest)
  private
    FAccept: String;
    FHost: string;
    FOrigin: string;
    FUserAgent: UTF8String;
    FDomain: string;
    FPort: string;
  protected
    procedure DoPrepareHeader; override; //Called by Client
    procedure DoSendHeader; override;
    procedure DoHeaderSent; override;

    procedure DoHeaderReceived; override; //Called by Server
    procedure Created; override;
  public
    property Host: string read FHost write FHost;
    property Origin: string read FOrigin write FOrigin;
    property Accept: String read FAccept write FAccept;
    property UserAgent: UTF8String read FUserAgent write FUserAgent;
    property Domain: string read FDomain;
    property Port: string read FPort;
  end;

  { TwebResponse }

  TwebResponse = class(TmodResponse)
  private
    FRedirect: string;
    FPublicPath: string;
    FIsResponded: Boolean; //Document root Dir
    //FCompressed: Boolean;
    function GetRequest: TwebRequest;
    procedure SetIsResponded(const Value: Boolean);
  protected
    procedure DoPrepareHeader; override; //Called by Server
    procedure DoSendHeader; override;
    procedure DoHeaderSent; override;
    procedure DoHeaderReceived; override; //Called by Client
  public

    function StatusCode: Integer;
    function StatusResult: string;
    function StatusVersion: string;

    //Document root Dir
    property PublicPath: string read FPublicPath write FPublicPath;

    property Request: TwebRequest read GetRequest;
    property Redirect: string read FRedirect write FRedirect; //Relocation it to another url
  public
    procedure Responded; overload; virtual; 
    procedure Respond(AAnswer: TmodAnswer); overload; 
    procedure Respond(AAnswer: TmodAnswer; AContentType: string); overload; 
    procedure RespondText(S: string; AAnswer: TmodAnswer = hrOK);    
    procedure RespondHTML(S: string);    
    procedure RespondJSON(S: string; AAnswer: TmodAnswer = hrOK); overload;
    procedure RespondJSON(JSONObject: TDON_Object; AAnswer: TmodAnswer = hrOK); overload;
    procedure RespondJSON(ResultType, State, Message: string; AAnswer: TmodAnswer = hrOK); overload;
    procedure RespondJSON(ResultType, State, Message: string; Redirect: string;AAnswer: TmodAnswer = hrOK); overload;
    
    procedure RespondCSV(S: string; AAnswer: TmodAnswer = hrOK);
    procedure RespondNoContent;
    procedure RespondNotFound;
    procedure RespondForbidden;
    procedure RespondUnauthorized;
    procedure RespondRedirectTo(NewURL: string; WithQuery: Boolean = False);
    procedure RespondRedirectBack(FallbackURL: string; WithQuery: Boolean = False);
    property IsResponded: Boolean read FIsResponded write SetIsResponded;
  end;

  { TwebCommand }

  TwebCommand = class(TmnCustomServerCommand)
  private
    FModule: TmodModule;
    function GetActive: Boolean;
    function GetResponse: TwebResponse;
  protected

    function CreateRequest(AStream: TmnConnectionStream): TmodRequest; override;
    function CreateResponse: TmodResponse; override;

    procedure DoPrepareHeader(Sender: TmodCommunicate); override;

    procedure Prepare(var Result: TmodRespondResult); virtual;
    procedure RespondResult(var Result: TmodRespondResult); virtual;
    function Execute: TmodRespondResult;
    procedure Unprepare(var Result: TmodRespondResult); virtual;
    procedure SetModule(const Value: TmodModule); virtual;
    procedure Log(S: String); virtual;
    procedure Created; override;
  public
    constructor Create(AModule: TmodModule; ARequest: TmodRequest); virtual;
    //GetCommandName: make name for command when register it, useful when log the name of it
    property Module: TmodModule read FModule write SetModule;
    property Active: Boolean read GetActive;
    //Lock the server listener when execute the command
    property Response: TwebResponse read GetResponse;
  end;

  //*

  TwebCommandClass = class of TwebCommand;

  TmodCommandClassItem = class(TmnNamedObject)
  private
    FCommandClass: TwebCommandClass;
  public
    property CommandClass: TwebCommandClass read FCommandClass;
  end;

  { TmodCommandClasses }

  TmodCommandClasses = class(TmnNamedObjectList<TmodCommandClassItem>)
  private
  public
    function Add(const Name: String; CommandClass: TwebCommandClass): Integer;
  end;

  {
    Module will do simple protocol before execute command
    Module have protocol name must match when parse request, before selecting
  }

  TmodModules = class;
  TmodModuleServer = class;
  
  { TmodModule }

  TmodModule = class(TmnNamedObject)
  private
    FAliasName: String;
    FCommands: TmodCommandClasses;
    FLevel: Integer;
    FServer: TmodModuleServer;
    FProtocols: TArray<String>;
    FUse: TmodCommunicateUsing;
    FEnabled: Boolean;
    FIsDefault: Boolean;
    procedure SetAliasName(AValue: String);
    procedure SetProtocols(AValue: TArray<String>);
    procedure SetEnabled(const Value: Boolean);
  protected
    FFallbackCommand: TwebCommandClass;
    //Name here will corrected with registered item name for example Get -> GET
    function GetActive: Boolean; virtual;
    function GetCommandClass(var CommandName: String): TwebCommandClass; virtual;
    procedure Created; override;
    procedure InitItems; virtual; deprecated 'use Init'; //TODO rename it to Init
    procedure Init; virtual; //TODO rename it to Init
    procedure DoMatch(ARequest: TmodRequest; var vMatch: Boolean); virtual;
    procedure DoMatched(ARequest: TmodRequest); virtual;

    function Match(ARequest: TmodRequest): Boolean; 
    procedure Matched(ARequest: TmodRequest);
    function CreateCommand(CommandName: String; ARequest: TmodRequest): TwebCommand; overload;

    function RequestCommand(ARequest: TmodRequest): TwebCommand; virtual;
    procedure Log(S: String); virtual;
    procedure Start; virtual;
    procedure Started; virtual;
    procedure Stop; virtual;
    procedure Reload; virtual;
    procedure Prepare; virtual;
    procedure Idle; virtual;

    //* Run in Connection Thread
    procedure InternalError(ARequest: TmodRequest; var Handled: Boolean); virtual;
    //* Run in Connection Thread
    function InternalExecute(ARequest: TmodRequest): TmodRespondResult; virtual;
    procedure DoReceiveHeader(ARequest: TmodRequest); virtual;
    function SkipHeader: Boolean; virtual;

  public
    //Default fallback module should have no alias name
    //Protocols all should lowercase
    constructor Create(AServer: TmodModuleServer; const AName: string; const AAliasName: String = ''); overload; virtual;
    destructor Destroy; override;

    function RegisterCommand(vName: String; CommandClass: TwebCommandClass; AFallback: Boolean = False): Integer; overload;

    //* Run in Connection Thread
    function Execute(ARequest: TmodRequest): TmodRespondResult; virtual;

    property Commands: TmodCommandClasses read FCommands;
    property Enabled: Boolean read FEnabled write SetEnabled;
    property Active: Boolean read GetActive;
    //* use lower case in Protocols
    property Protocols: TArray<String> read FProtocols write SetProtocols;
    property AliasName: String read FAliasName write SetAliasName;
    //All modules before used sorted by Level
    property Level: Integer read FLevel write FLevel;

    property Use: TmodCommunicateUsing read FUse write FUse;

    property KeepAliveTimeOut: Integer read FUse.KeepAliveTimeOut write FUse.KeepAliveTimeOut;
    property UseKeepAlive: TmodOptionValue read FUse.KeepAlive write FUse.KeepAlive default ovUndefined;
    property UseCompressing: TmodOptionValue read FUse.Compressing write FUse.Compressing;
    property UseWebSocket: Boolean read FUse.WebSocket write FUse.WebSocket;

    property Server: TmodModuleServer read FServer;
    property IsDefault: Boolean read FIsDefault write FIsDefault;
  public
    class procedure RegisterConsoleCommands(ACommands:TConsoleCommands); virtual;
  end;

  TmodModuleClass = class of TmodModule;

  { TmodModules }

  TmodModules = class(TmnNamedObjectList<TmodModule>)
  private
    FActive: Boolean;
    FDefault: TmodModule;
    FInit: Boolean;
    FServer: TmodModuleServer;
  protected
    function CreateRequest(Astream: TmnBufferStream): TmodRequest; virtual;
    function GetActive: Boolean; virtual;
    procedure Created; override;
    procedure Start; //When server start, init values here
    procedure Started; //after all modules started
    procedure Stop;
    procedure Prepare; //Init called from the first connection
    procedure Idle;
    function Compare(Left: TmodModule; Right: TmodModule): Integer; override;
    procedure Added(Item: TmodModule); override;
  public
    constructor Create(AServer: TmodModuleServer);
    procedure ParseHead(ARequest: TmodRequest; const AHead: String); virtual;
    function Match(ARequest: TmodRequest): TmodModule; virtual;

    function Find<T: Class>: T; overload;
    function Find<T: Class>(const AName: string): T; overload;
    function Find(const AName: string): TmodModule; overload;
    function Find(const ModuleClass: TmodModuleClass): TmodModule; overload;
    function FindDefault<T: Class>: T; overload;
    property Default: TmodModule read FDefault write FDefault;

    function Add(const Name, AliasName: String; AModule: TmodModule): Integer; overload;

    property Active: Boolean read GetActive;

    property Server: TmodModuleServer read FServer;
  end;

  //--- Server ---

  { TmodModuleConnection }

  TmodModuleConnection = class(TmnServerConnection)
  private
  protected
    function ModuleServer: TmodModuleServer;
    procedure HandleException(E: Exception); override;
    procedure Process; override;
    procedure Prepare; override;
  public
    destructor Destroy; override;
  published
  end;

  { TmodModuleListener }

  TmodModuleListener = class(TmnListener)
  private
    function GetServer: TmodModuleServer;
  protected
    function DoCreateConnection(vStream: TmnConnectionStream): TmnConnection; override;
    procedure DoCreateStream(var Result: TmnConnectionStream; vSocket: TmnCustomSocket); override;
    property Server: TmodModuleServer read GetServer;
  public
  end;

  { TmodModuleServer }

  TmodModuleServer = class(TmnEventServer)
  private
    FEndOfLine: String;
    FDefaultProtocol: String;
    FEnabled: Boolean;
    FModules: TmodModules;
    procedure SetEndOfLine(AValue: String);
    procedure SetEnabled(AValue: Boolean);
  protected
    procedure StreamCreated(AStream: TmnBufferStream); virtual;
    function DoCreateListener: TmnListener; override;
    procedure DoBeforeOpen; override;
    procedure DoAfterClose; override;
    procedure DoStart; override;
    procedure DoStop; override;
    procedure DoIdle; override;
    function CreateModules: TmodModules; virtual;
    procedure Created; override;
  public
    constructor Create; override;
    destructor Destroy; override;
    property Modules: TmodModules read FModules;
    function Module<T: class>: T;
    function Find(const ModuleClass: TmodModuleClass): TmodModule; overload;
    function Add(ModuleClass: TmodModuleClass; const AName: string; const AAliasName: String = ''): TmodModule; overload;
    property Enabled: Boolean read FEnabled write SetEnabled;
    property EndOfLine: String read FEndOfLine write SetEndOfLine; //TODO move to module
    property DefaultProtocol: String read FDefaultProtocol write FDefaultProtocol;
  end;

  TmodModuleServerClass = class of TmodModuleServer;

{ Pool }

  TmnPool = class;
  TmnPoolObject = class;
  TPoolObjectClass = class of TmnPoolObject;

  TmnPoolObject = class(TmnObject)
  private
    FPool: TmnPool;
    FSkip: Boolean;
    FName: string;
  protected
    FTerminated: Boolean;
    procedure DoPrepare; virtual; //execute in main thread
    procedure DoProcess; virtual; //execute in poolServices thread
    procedure DoUnprepare; virtual; //execute in poolServices thread

  public
    constructor Create(APool: TmnPool; const vName: string); overload;
    destructor Destroy; override;

    procedure Execute;
    procedure Terminate; virtual;
    procedure AfterConstruction; override;
    property Terminated: Boolean read FTerminated;

    property Name: string read FName;
  end;

  TPoolList = class(TmnObjectList<TmnPoolObject>)
  end;

  TmnPoolThread = class(TThread)
  protected
    FPool: TmnPool;
    procedure Execute; override;
    procedure TerminatedSet; override;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TmnPool = class(TObject)
  private
    FCurrent: TmnPoolObject;

    FLock: TMREWSync;
    FEvent: TEvent;
    FWaitEvent: TEvent;

    FPoolList: TPoolList;
    FTaskList: TPoolList;
    FStarted: Boolean;
    FTerminated: Boolean;
  protected
    procedure Start;
    procedure Add(vPoolObject: TmnPoolObject);
    procedure Execute; virtual; //run it from the thread
  public
    constructor Create;
    destructor Destroy; override;
    property PoolList: TPoolList read FPoolList;
    property Lock: TMREWSync read FLock;
    function IsExists(vClass: TPoolObjectClass; const vName: string): Boolean;
    procedure SkipClass(vClass: TPoolObjectClass);
    procedure TerminateSet; virtual;
    property Terminated: Boolean read FTerminated;
  end;

  TmnRegisteredModule = class(TmnNamedObject)
  public
    Alias: string;
    ServerClass: TmodModuleServerClass;
    ModuleClass: TmodModuleClass;
    IsDefault: Boolean;
  end;

  TmnRegisteredModules = class(TmnObjectList<TmnRegisteredModule>)
  public
    procedure RegisterModule(const AName, AAlias: string; ServerClass: TmodModuleServerClass; ModuleClass: TmodModuleClass; AsDefault: Boolean = False); overload;
    procedure RegisterModule(const AName, AAlias: string; ModuleClass: TmodModuleClass; AsDefault: Boolean = False); overload;
    procedure CreateModules(AServer: TmodModuleServer);
  end;

function RegisteredModules: TmnRegisteredModules;

function URIDecode(const S: UTF8String): utf8string;
function ParseHttpHead(const Raw: String; out Method, Params, Protocol: string): Boolean; overload;
function ParseHttpHead(const Raw: String; out Method, Params: string): Boolean; overload;
//HTTP/1.1 200 OK
function ParseAnswerHead(const Raw: String; out Number: Integer; out Protocol, Msg: string): Boolean; overload;
function ParseAnswerHead(const Raw: String; out Answer: TmodAnswer; Msg: string): Boolean; overload;
function ParseURI(const URI: String; out Path, Params: string): Boolean;
procedure ParseQuery(const Query: String; mnParams: TmnFields);
procedure ParseParamsEx(const Params: String; mnParams: TmnParams);

//function ParsePath(const Request: string; out URIPath: string; out URIQuery: string): Boolean; overload;
//function ParsePath(const Request: string; out URIPath: string; out URIParams: string; URIQuery: TmnParams): Boolean; overload;
//procedure ParsePath(const aRequest: string; out Name: string; out URIPath: string; out URIParams: string; URIQuery: TmnParams);
function FormatHTTPDate(vDate: TDateTime): string;
function ExtractDomain(const URI: string): string;

function GetSubPath(const Path: string): string;
function DeleteSubPath(const SubKey, Path: string): string;
function StartsSubPath(const SubKey, Path: string): Boolean;

function ComposeHttpURL(IsSecure: Boolean; const DomainName: string; const Port: string = ''; const Path: string = ''): string; overload;
function ComposeHttpURL(const Protocol, DomainName: string; const Port: string = ''; const Path: string = ''): string; overload;

function HashWebSocketKey(const key: string): string;

const
  sHTTPProtocol_100 = 'HTTP/1.0'; //* Capital letter
  sHTTPProtocol_101 = 'HTTP/1.1'; //* Capital letter
  sUserAgent = 'miniWebModule/1.1';
  sMiniLibServer = 'minilib.server/v1';

var
  ClientCacheMode:Boolean = False; //Move it to Module

function OptionValue(Value: TmodOptionValue): Boolean; overload; inline;
function OptionValue(Value: Boolean): TmodOptionValue; overload; inline;

implementation

uses
  mnUtils, mnLogs;

function OptionValue(Value: TmodOptionValue): Boolean;
begin
  Result := Value = ovYes;
end;

function OptionValue(Value: Boolean): TmodOptionValue; overload;
begin
  if Value then
    Result := ovYes
  else
    Result := ovNo;
end;

var
  FRegisteredModules: TmnRegisteredModules;

function RegisteredModules: TmnRegisteredModules;
begin
  if not Assigned(FRegisteredModules) then
    FRegisteredModules := TmnRegisteredModules.Create;
  Result := FRegisteredModules;
end;

function ComposeHttpURL(IsSecure: Boolean; const DomainName: string; const Port: string = ''; const Path: string = ''): string; overload;
begin
  if IsSecure then
    Result := ComposeHttpURL('https', DomainName, Port, Path)
  else
    Result := ComposeHttpURL('http', DomainName, Port, Path);
end;

function ComposeHttpURL(const Protocol, DomainName: string; const Port: string = ''; const Path: string = ''): string; overload;
begin
  Result := Protocol + '://' + DomainName;

  if (Port<>'') and (((Protocol='https') and (Port<>'443')) or ((Protocol='http') and (Port<>'80'))) then
    Result := Result + ':' + Port;

  if Path <> '' then
    Result := Result + '/' + Path;
end;

//Writen by GLM 5.2
// Helper to manually parse hex characters (avoids string allocations and StrToIntDef)
function HexCharToByte(C: Byte): Integer; inline;
begin
  case C of
    Ord('0')..Ord('9'): Result := C - Ord('0');
    Ord('A')..Ord('F'): Result := C - Ord('A') + 10;
    Ord('a')..Ord('f'): Result := C - Ord('a') + 10;
  else
    Result := -1; // Invalid hex character
  end;
end;

function URIDecode(const S: UTF8String): UTF8String;
var
  i, Len, ByteIdx, V1, V2: Integer;
  C: Byte;
  P: PByte;
begin
  Len := Length(S);
  SetLength(Result, Len); // Pre-allocate max possible length
  if Len = 0 then Exit;

  // Use a PByte pointer to write directly to memory, bypassing all string manager overhead
  P := PByte(Result);
  ByteIdx := 0;
  i := 1;

  while i <= Len do
  begin
    C := Ord(S[i]);
    
    if C = Ord('+') then
    begin
      P[ByteIdx] := Ord(' ');
      Inc(ByteIdx);
      Inc(i);
    end
    else if C = Ord('%') then
    begin
      // Ensure we don't read past the end of the string
      if i + 2 <= Len then
      begin
        V1 := HexCharToByte(Ord(S[i + 1]));
        V2 := HexCharToByte(Ord(S[i + 2]));
        
        // If both are valid hex digits, decode the byte
        if (V1 >= 0) and (V2 >= 0) then
        begin
          P[ByteIdx] := (V1 shl 4) or V2;
          Inc(ByteIdx);
          Inc(i, 3);
        end
        else
        begin
          // Malformed hex (e.g., '%GG'), keep '%' as is
          P[ByteIdx] := C;
          Inc(ByteIdx);
          Inc(i);
        end;
      end
      else
      begin
        // Malformed encoding (e.g., '%' at the end), keep '%' as is
        P[ByteIdx] := C;
        Inc(ByteIdx);
        Inc(i);
      end;
    end
    else
    begin
      P[ByteIdx] := C;
      Inc(ByteIdx);
      Inc(i);
    end;
  end;

  // Trim the result to the actual decoded length
  SetLength(Result, ByteIdx);
end;

{
function URIDecode(const S: UTF8String): utf8string;
var
  c: AnsiChar;
  D: Ansistring;
  i: Integer;
  R: RawByteString;
begin
  Result := '';
  i := Low(S);
  R := '';
  while i <= High(S) do
  begin
    C := S[i];
    if C = '+' then
    begin
      R := R + ' ';
    end
    else
    if C = '%' then
    begin
      D := copy(S, i + 1, 2);
      R := R + WideChar(StrToIntDef('$'+D, 0));
      inc(i, 2);
    end
    else
      R := R + c;
    Inc(i);
  end;
  //SetCodePage(R, CP_UTF8, False);
  Result := R;
end;
}
function ParseHttpHead(const Raw: String; out Method, Params, Protocol: string): Boolean;
var
  aRequests: TStringList;
begin
  aRequests := TStringList.Create;
  try
    StrToStrings(Raw, aRequests, [' '], []);
    if aRequests.Count > 0 then
      Method := aRequests[0];
    if aRequests.Count > 1 then
      Params := URIDecode(aRequests[1]);
    if aRequests.Count > 2 then
      Protocol := aRequests[2];
  finally
    FreeAndNil(aRequests);
  end;
  Result := True;
end;

function ParseHttpHead(const Raw: String; out Method, Params: string): Boolean; overload;
var
  Protocol: string;
begin
  Result := ParseHttpHead(Raw, Method, Params, Protocol);
end;

function ParseAnswerHead(const Raw: String; out Number: Integer; out Protocol, Msg: string): Boolean;
var
  Index, NextIndex, Count: Integer;
  s: string;
begin
  StrScanTo(Raw, 1, Protocol, Index, NextIndex, Count, [' '], [], ['''', '"']);
  StrScanTo(Raw, NextIndex, s, Index, NextIndex, Count, [' '], [], ['''', '"']);
  Number := StrToIntDef(S, 0);
  Msg := Copy(Raw, NextIndex, MaxInt);
  Result := True;
end;

function ParseAnswerHead(const Raw: String; out Answer: TmodAnswer; Msg: string): Boolean; overload;
var
  Number: Integer;
  Protocol: string;
begin
  Result := ParseAnswerHead(Raw, Number, Protocol, Msg);
  Answer.FromNumber(Number);
end;

function ParseURI(const URI: String; out Path, Params: string): Boolean;
var
  J: Integer;
begin
  J := Pos('?', URI);
  if J > 0 then
  begin
    Path := Copy(URI, 1, J - 1);
    Params := Copy(URI, J + 1, Length(URI));
  end
  else
  begin
    Path := URI;
    Params := '';
  end;
  Result := True;
end;

procedure ParseParamsEx(const Params: String; mnParams: TmnParams);
begin
  StrToStringsCallback(Params, mnParams, @FieldsCallBack, ['/'], [' ']);
end;

procedure ParseQuery(const Query: String; mnParams: TmnFields);
begin
  StrToStringsCallback(Query, mnParams, @FieldsCallBack, ['&'], [' ']);
end;

(*function ParsePath(const Request: string; out URIPath: string; out URIQuery: string): Boolean;
var
  I, J: Integer;
begin
  {if Request <> '' then
    if Request[1] = URLPathDelim then //Not sure
      Delete(Request, 1, 1);}

  I := 1;
  while (I <= Length(Request)) and (Request[I] = ' ') do
    Inc(I);
  J := I;
  while (I <= Length(Request)) and (Request[I] <> ' ') do
    Inc(I);

  URIPath := Copy(Request, J, I - J);

  if URIPath <> '' then
    if URIPath[1] = URLDelimiter then //Not sure
      Delete(URIPath, 1, 1);

  Result := URIPath <> '';

  { Find parameters }
  {belal taskeej getting params in case of params has space}
  J := Pos('?', URIPath);
  if J > 0 then
  begin
    URIQuery := Copy(Request, J + 1, Length(Request));
    URIPath := Copy(URIPath, 1, J - 1);
  end
  else
  begin
    URIQuery := '';
  end;
end;*)

{function ParsePath(const Request: string; out URIPath: string; out URIParams: string; URIQuery: TmnParams): Boolean;
begin
  Result := ParsePath(Request, URIPath, URIParams);
  if Result then
    if URIQuery <> nil then
      //ParseParams(aParams, False);
      StrToStringsCallback(URIParams, URIQuery, @FieldsCallBack, ['&'], [' ']);
end;}

{procedure ParsePath(const aRequest: string; out Name: string; out URIPath: string; out URIParams: string; URIQuery: TmnParams);
begin
  ParseAddress(aRequest, URIPath, URIParams, URIQuery);
  Name := SubStr(URIPath, URLDelimiter, 0);
  URIPath := Copy(URIPath, Length(Name) + 1, MaxInt);
end;}

function FormatHTTPDate(vDate: TDateTime): string;
begin
  Result := DateTimeToRFC2822(vDate);
end;

function ExtractDomain(const URI: string): string;
var
  aStart, aCount, p: Integer;
begin
  if URI<>'' then
  begin
    aStart := 1;
    //TODO use pose for ://
    if StartsText('http://', URI) then
      Inc(aStart, 7);
    if StartsText('https://', URI) then
      Inc(aStart, 8);

    aCount := Length(URI) - aStart + 1;

    p := Pos(':', URI, aStart); //check for port
    if (p<>0) then aCount := p - aStart;

    p := Pos('/', URI, aStart);
    if (p<>0) and ((p - aStart)<aCount) then aCount := p - aStart;


    if aCount>0 then
    begin
      Exit(Copy(URI, aStart, aCount));
    end;
  end;

  Result := '';
end;

function GetSubPath(const Path: string): string;
begin
  if StartsText(URLDelimiter, Path) then
    Result := SubStr(Path, URLDelimiter, 1)
  else
    Result := SubStr(Path, URLDelimiter, 0)
end;


function DeleteSubPath(const SubKey, Path: string): string;
begin
  if StartsText(URLDelimiter, Path) then
  begin
    if Copy(Path, 2, Length(SubKey)) <> SubKey then
      raise Exception.Create('Can not DeleteSubPath subkey is not match ' + SubKey);    
    Result := Copy(Path, Length(URLDelimiter) + Length(SubKey) + 1, MaxInt)
  end
  else
  begin
    if Copy(Path, 1, Length(SubKey)) <> SubKey then
      raise Exception.Create('Can not DeleteSubPath subkey is not match ' + SubKey);    
    Result := Copy(Path, Length(SubKey) + 1, MaxInt);
  end;
end;

function StartsSubPath(const SubKey, Path: string): Boolean;
begin
  if StartsText(URLDelimiter, Path) then
    Result := StartsStr(Path, URLDelimiter + SubKey)
  else
    Result := StartsStr(Path, SubKey);
end;

{ TmodResponse }

procedure TmodCommunicate.AddHeader(const AName: string; Values: TStringDynArray);
var
  s, t: string;
begin
  t := '';
  for s in Values do
  begin
    if t<>'' then
      t := t + ', ';
    t := t + s;
  end;

  AddHeader(AName, t);
end;

{ TmodResponse }

constructor TmodResponse.Create(ARequest: TmodRequest);
begin
  inherited Create(ARequest.Parent);
  FRequest := ARequest;
  FCharset := 'utf-8';
end;

procedure TmodResponse.InitProtocol;
begin
  inherited;
end;

function TmodResponse.ReceiveStream(s: ImnStreamPersist; Count: Int64): Int64;
var
  aDecompress: Boolean;
  mStream: TMemoryStream;
//  zStream: {$ifdef FPC}TGZipDecompressionStream;{$else}TDecompressionStream{$endif}
begin
  aDecompress := (Request.Use.AcceptCompressing in [ovYes, ovUndefined]) and (Header.Field['Content-Encoding'].Have('gzip', [',']));
  if aDecompress then
  begin
    mStream := TMemoryStream.Create;//duplicate memory avoid this :(
    try
      Result := gzipDecompressStream(Stream, mStream, Count);
      s.LoadFromStream(mStream, Result);
    finally
      mStream.Free;
    end;
  end
  else
  begin
    s.LoadFromStream(Stream, Count);
    Result := Count;
  end;
end;

function TmodResponse.ReceiveStream(s: TStream): Int64;
var
  aDecompress: Boolean;
  m: TMemoryStream;
begin
  if (ContentLength > 0) then //Response.KeepAlive because we cant use compressed with keeplive or contentlength >0
  begin
    aDecompress := (Request.Use.AcceptCompressing in [ovYes, ovUndefined]) and (Header.Field['Content-Encoding'].Have('gzip', [',']));
    if aDecompress then
      Result := gzipDecompressStream(Stream, s, ContentLength)
    else
      Result := Stream.ReadStream(s, ContentLength);
  end
  else
  begin
    aDecompress := (Request.Use.AcceptCompressing in [ovYes, ovUndefined]) and (Header.Field['Content-Encoding'].Have('gzip', [',']));
    if aDecompress then
    begin
      m := TMemoryStream.Create;
      try
        Stream.ReadStream(m, -1); //read complete stream
        m.Position := 0;
        Result := gzipDecompressStream(m, s, m.Size);
      finally
        m.Free;
      end;
    end
    else
      Result := Stream.ReadStream(s, -1); //read complete stream
  end;
end;

function TmodResponse.SendStream(s: TStream; ASize: Int64; AOptions: TmodSendOptions): Boolean;
var
  aCompress: Boolean;
  mStream: TMemoryStream;
  zStream: {$ifdef FPC}TGZipCompressionStream{$else}TZCompressionStream{$endif};
  Buffer: PByte;
  BytesRead: Int64;
  TotalRead: Int64;
  const
    BufferSize = 65536; // 64KB buffer

  procedure _SendHeader(ACount: Int64; ACompress: Boolean);
  begin
    if not (resHeaderSent in Header.States) then
    begin
      ContentLength := ACount;
      if ACompress then
        PutHeader('Content-Encoding', 'gzip');
      SendHeader;
    end;
  end;

begin
  if ASize = 0 then
  begin
    _SendHeader(0, False);
    Result := True;
    Exit;
  end;

  aCompress := Request.Mode.AllowCompress and not (sndoAlreadyCompressed in AOptions);

  if aCompress then
  begin
    mStream := TMemoryStream.Create;
    try
      zStream := {$ifdef FPC}TGZipCompressionStream.Create(clDefault, mStream){$else}TZCompressionStream.Create(mStream, zcDefault, GzipBits[True]){$endif};
      try
        // Copy from source stream to compression stream in chunks
        GetMem(Buffer, BufferSize);
        try
          TotalRead := 0;
          while TotalRead < ASize do
          begin
            BytesRead := s.Read(Buffer^, Min(BufferSize, ASize - TotalRead));
            if BytesRead = 0 then Break;
            zStream.Write(Buffer^, BytesRead);
            Inc(TotalRead, BytesRead);
          end;
        finally
          FreeMem(Buffer);
        end;
      finally
        zStream.Free;
      end;

      _SendHeader(mStream.Size, True);
      Result := Stream.Write(mStream.Memory^, mStream.Size) = mStream.Size;
    finally
      mStream.Free;
    end;
  end
  else
  begin
    _SendHeader(ASize, False);
    // Copy from s to Self.Stream using buffer
    GetMem(Buffer, BufferSize);
    try
      TotalRead := 0;
      Result := True;
      while TotalRead < ASize do
      begin
        BytesRead := s.Read(Buffer^, Min(BufferSize, ASize - TotalRead));
        if BytesRead = 0 then
        begin
          Result := False;
          Break;
        end;
        if Stream.Write(Buffer^, BytesRead) <> BytesRead then
        begin
          Result := False;
          Break;
        end;
        Inc(TotalRead, BytesRead);
      end;
    finally
      FreeMem(Buffer);
    end;
  end;
end;

function TmodResponse.SendStream(s: ImnStreamPersist; Count: Int64; AOptions: TmodSendOptions): Boolean;
var
  aCompress: Boolean;

  procedure _SendHeader(ACount: Int64; ACompress: Boolean);
  begin
    if not (resHeaderSent in Header.States) then
    begin
      ContentLength := ACount;
      if ACompress then
        PutHeader('Content-Encoding', 'gzip');
      SendHeader;
    end;
  end;

var
  mStream: TMemoryStream;
  zStream: {$ifdef FPC}TGZipCompressionStream{$else}TZCompressionStream{$endif};
begin
  if Count = 0 then
  begin
    _SendHeader(0, False);
    Result := True;
  end
  else
  begin
    aCompress := Request.Mode.AllowCompress and not (sndoAlreadyCompressed in AOptions);

    if aCompress then
    begin
      mStream := TMemoryStream.Create;
      try
        zStream := {$ifdef FPC}TGZipCompressionStream.Create(clDefault, mStream);{$else}TZCompressionStream.Create(mStream, zcDefault, GzipBits[True]);{$endif}
        try
          s.SaveToStream(zStream, Count);
        finally
          zStream.Free;
        end;

        _SendHeader(mStream.Size, True);

        Result := Stream.Write(mStream.Memory^, mStream.Size) = mStream.Size;
      finally
        mStream.Free;
      end;
    end
    else
    begin
      _SendHeader(Count, False);
      s.SaveToStream(Self.Stream, Count);
      Result := True;
    end;
  end;
end;

function DoubleToHex(const Value: Double): string; overload;
begin
  Result := DataToHex(PByte(@Value), SizeOf(Value));
end;

function GetFileStamp(Size: Int64; aFileDate: TDateTime): string; overload;
begin
  Result := DoubleToHex(Double(aFileDate));
  if Size <> 0 then
    Result := Result + '-' + Size.ToString;
end;

function GetFileStamp(FileName: string): string; overload;
var
  Info: TFileInfo;
begin
  Info := GetFileInfo(FileName);
  Result := GetFileStamp(Info.Size, Info.TimeStamp);
end;

function TmodResponse.SendFile(const AFileName: string; Alias: string; FileDispositions: TmodFileDispositions): Boolean;
var
  aStream: TStream;
  Info: TFileInfo;
begin
  if not GetFileInfo(AFileName, Info) then
  begin
    Answer := hrNotFound;
    exit(False);
  end;

  if Alias = '' then
    Alias := ExtractFileName(AFileName);

  Answer := hrOK;

  Stamp := GetFileStamp(Info.Size, Info.TimeStamp); //Yes it is repeated in SendStream but we will pass fdResend

  if not DeveloperMode and not (fdResend in FileDispositions) and (Request.Stamp = Stamp) then
  begin
    Answer := hrNotModified;
    exit(False);
  end;

  aStream := TFileStream.Create(AFileName, fmShareDenyNone or fmOpenRead);
  try
    Result := SendStream(aStream, Alias, Info.Size, Info.TimeStamp, FileDispositions + [fdResend]);
  finally
    aStream.Free;
  end;
end;

function TmodResponse.SendFile(const AFileName: string; Alias: string; FileDispositions: TmodFileDispositions; const AContentType: string): Boolean;
var
  aStream: TStream;
  Info: TFileInfo;
begin
  if not GetFileInfo(AFileName, Info) then
  begin
    Answer := hrNotFound;
    exit(False);
  end;

  if Alias = '' then
    Alias := ExtractFileName(AFileName);

  Answer := hrOK;

  Stamp := GetFileStamp(Info.Size, Info.TimeStamp); //Yes it is repeated in SendStream but we will pass fdResend

  if not DeveloperMode and not (fdResend in FileDispositions) and (Request.Stamp = Stamp) then
  begin
    Answer := hrNotModified;
    exit(False);
  end;

  aStream := TFileStream.Create(AFileName, fmShareDenyNone or fmOpenRead);
  try
    Result := SendStream(aStream, Alias, Info.Size, Info.TimeStamp, FileDispositions + [fdResend], AContentType);
  finally
    aStream.Free;
  end;
end;

function TmodResponse.SendResource(const ResName: string; Alias: string): Boolean;
var
  aStream: TResourceStream;
begin
  if Alias = '' then
    Alias := ResName;
    
  aStream := TResourceStream.Create(hInstance, ChangeFileExt(ResName, ''), {$ifdef FPC}'RT_RCDATA'{$else}RT_RCDATA{$endif}); //* remove extension
  try
    Result := SendStream(aStream, Alias, aStream.Size, InstanceDate);
  finally
    aStream.Free;
  end;
end;

function TmodResponse.SendUTF8String(const s: UTF8String): Boolean;
var
  aStream: TmnPointerStream;
begin
  aStream := TmnPointerStream.Create(PByte(s), Length(s));
  try
    Result := SendStream(aStream, Length(s));
  finally
    aStream.Free;
  end;
end;

function TmodResponse.SendString(const s: string): Boolean;
var
  t: UTF8String;
begin
  t := UTF8Encode(s);
  Result := SendUTF8String(t);
end;

function TmodResponse.SendStream(s: TStream; AAlias: string; ASize: Int64; AFileDate: TDateTime; FileDispositions: TmodFileDispositions): Boolean;
begin
  Result := SendStream(s, AAlias, ASize, AFileDate, FileDispositions, '');
end;

function TmodResponse.SendStream(s: TStream; AAlias: string; ASize: Int64; AFileDate: TDateTime; FileDispositions: TmodFileDispositions; const AContentType: string): Boolean;
var
  aMIMEItem: TmnMIMEItem;
  aDisposition: string;
  SendOptions: TmodSendOptions;
begin
  Stamp := GetFileStamp(ASize, AFileDate);

  //* Only a dated resource (a real file, or an image with a load date) can be
  //* validated by ETag: the stamp of an undated stream is the same for every
  //* undated stream, so two different images would confirm each other with a
  //* 304 and the body would never be sent.
  if (AFileDate > 0) and not DeveloperMode and not (fdResend in FileDispositions) and (Request.Stamp = Stamp) then
  begin
    Answer := hrNotModified;
    exit(False);
  end;

  SendOptions := [];

  if AFileDate > 0 then
    Header['Last-Modified']  := FormatHTTPDate(AFileDate);

  if fdInline in FileDispositions then
    aDisposition := 'inline'
  else if fdAttachment in FileDispositions then
    aDisposition := 'attachment'
  else
    aDisposition := '';


  if AContentType <> '' then
    aMIMEItem := ContentTypeToMIME(AContentType)
  else
    aMIMEItem := nil;

  if aMIMEItem = nil then
    aMIMEItem := DocumentToMIME(AAlias);

  if aMIMEItem <> nil then
    ContentType := aMIMEItem.ContentType;

  if (aMIMEItem <> nil) and (Binary in aMIMEItem.Features) then
  begin
    if aDisposition = '' then
      aDisposition := 'attachment';
  end;

  if (aMIMEItem <> nil) and (Compressed in aMIMEItem.Features) then
    SendOptions := SendOptions + [sndoAlreadyCompressed];

  if aDisposition <> '' then
  begin
    if AAlias <> '' then
      aDisposition := ConcatString(aDisposition, '; ', 'filename="' + AAlias + '"');
    Header['Content-Disposition'] := aDisposition;
  end;

  //86400 = 24*60*60 = 1 day
  if ClientCacheMode then
    Header['Cache-Control'] := 'public, max-age=3600, must-revalidate'
  else
    Header['Cache-Control'] := 'public, no-cache'; //This will cache but send request with If-None-Match

  if ASize > 0 then
    Result := SendStream(s, ASize, SendOptions)
  else
    Result := False;
end;

function TmodResponse.GetStream: TmnBufferStream;
begin
  Result := FRequest.Stream;
end;

function TmodResponse.WriteLine(const s: string): Boolean;
begin
  Result := Stream.WriteUTF8Line(S) > 0;
end;

function TmodResponse.WriteString(const s: string): Boolean;
begin
  Result := Stream.WriteUTF8String(UTF8Encode(S)) > 0;
end;

{ TmodRequest }

function TmodRequest.CollectURI: string;
begin
  Result := URLDelimiter + Path;
  if Query<>'' then
    Result := Result+'?'+Query
end;

constructor TmodRequest.Create(ACommand: TmnCustomCommand; AStream: TmnBufferStream);
begin
  inherited Create(ACommand);
  FStream := AStream;
  Use.KeepAlive   := ovUndefined;
  Use.Compressing := ovUndefined;
  Use.WebSocket   := False;
end;

procedure TmodRequest.Created;
begin
  inherited;
  FRoute := TmnRoute.Create;
  FRoute.Delimiter := URLDelimiter;
  FParams := TmnFields.Create;
end;

function TmodRequest.PopSubPath(const CheckValue: string): string;
begin

  if (CheckValue = '') and (Route.Count=0)  then
    Exit('');

  if Route.Count=0 then
    raise Exception.Create('Route Count=0');

  Result := Route[0];

  if (CheckValue <> '') and not SameText(Result, CheckValue) then
    raise Exception.Create('PopSubPath dosn''t match value');

  Route.Delete(0);
  Route.FIsRooted := False;
  FCurrentPath := DeleteSubPath(Result, FCurrentPath);
  //the path stays unrooted (the router splits it by the delimiter), an url like
  //`/notes/` leaves only the delimiter behind, it is the empty path
  if IsURLDelimiter(FCurrentPath) then
    FCurrentPath := ''
  else
    FCurrentPath := RemoveStartURL(FCurrentPath);
  FBasePath := AddEndURL(FBasePath) + AddEndURL(Result);
end;

destructor TmodRequest.Destroy;
begin
  FreeAndNil(FRoute);
  FreeAndNil(FParams);
  inherited Destroy;
end;

function TmodRequest.ReadLine(out s: string): Boolean;
begin
  Result := Stream.ReadUTF8Line(s);
end;

function TmodRequest.ReadString(out s: string): Boolean;
begin
  Result := Stream.ReadUTF8String(s, ContentLength);
end;

function TmodRequest.ReadString(out s: string; Count: Integer): Boolean;
begin
  Result := Stream.ReadUTF8String(s, TFileSize(Count));
end;

procedure TmodRequest.ResetProxies;
begin
  if ChunkedProxy <> nil then
    ChunkedProxy.Disable;
  if ProtcolProxy <> nil then
    ProtcolProxy.Disable;
end;

procedure TmodRequest.SetChunkedProxy(const Value: TmnChunkStreamProxy);
begin
  if (Value <> nil) and (FChunkedProxy <> nil) then
    raise EmodModuleException.Create('Chunked class is already set!');
  FChunkedProxy := Value;
end;

procedure TmodRequest.SetProtcolClass(const Value: TmnProtcolStreamProxyClass);
begin
  FProtcolClass := Value;
end;

procedure TmodRequest.SetStream(AStream: TmnBufferStream; TriggerHeader: Boolean);
begin
  FStream := AStream;
  SetTrigger(TriggerHeader);
end;

procedure TmodRequest.Clear;
begin
  Initialize(Info);
end;

procedure TmodRequest.DoHeaderReceived;
begin
end;

procedure TmodRequest.InitProtocol;
begin
  ResetProxies;
  inherited;
end;

function TmodRequest.GetConnected: Boolean;
begin
  Result := (Stream <> nil) and Stream.Connected;
end;

function TmodRequest.GetParam(Index: string): TmnField;
begin
  Result := Params.Field[Index];
end;

function TmodRequest.GetStream: TmnBufferStream;
begin
  Result := FStream;
end;

procedure TmodRequest.InitProxies(vChunked: Boolean);
begin
  if vChunked then
  begin
    if ChunkedProxy <> nil then
      ChunkedProxy.Enable
    else
    begin
      ChunkedProxy := TmnChunkStreamProxy.Create;
      Stream.AddProxy(ChunkedProxy);
    end;
  end
  else
    ChunkedProxy.Disable;
end;

{ TmodModuleListener }


procedure TmodModuleServer.Created;
begin
  inherited;
  FModules := CreateModules;
  FEndOfLine := sWinEndOfLine; //for http protocol
end;

function TmodModuleServer.Add(ModuleClass: TmodModuleClass; const AName, AAliasName: String): TmodModule;
begin
  Result := ModuleClass.Create(Self, AName, AAliasName);
end;

constructor TmodModuleServer.Create;
begin
  inherited;
  FEnabled := True;
end;

function TmodModuleServer.CreateModules: TmodModules;
begin
  Result := TmodModules.Create(Self);
end;

destructor TmodModuleServer.Destroy;
begin
  FreeAndNil(FModules);
  inherited;
end;

destructor TmodModuleConnection.Destroy;
begin
  inherited;
end;

procedure TmodModuleServer.SetEndOfLine(AValue: String);
begin
  if FEndOfLine = AValue then
    Exit;
{  if Active then
    raise EmodModuleException.Create('You can''t change EOL while server is active');}
  FEndOfLine := AValue;
end;

{ TmodModuleConnection }

function TmodModuleConnection.ModuleServer: TmodModuleServer;
begin
  Result :=  (Listener.Server as TmodModuleServer);
end;

procedure TmodModuleConnection.HandleException(E: Exception);
begin
  inherited;
  Log.WriteLn(lglError, E.Message);
end;

procedure TmodModuleConnection.Prepare;
begin
  inherited;
  (Listener.Server as TmodModuleServer).Modules.Prepare;
end;

//Main
procedure TmodModuleConnection.Process;
var
  aHead: String;
  aRequest: TmodRequest;
  aModule: TmodModule;
  Result: TmodRespondResult;
begin
  inherited;
  //need support peek :( for check request
  //Stream.Peek(BB, 1)
  //Result := IsSecure or (BB[1]<>#$16);
  //EXIT

  Stream.ReadUTF8Line(aHead);
  aHead := TrimRight(aHead); //* TODO do we need UTF8ToString?
  if Connected and (aHead <> '') then //aRequestLine empty when timeout but not disconnected
  begin
    aRequest := ModuleServer.Modules.CreateRequest(Stream);
    try
      ModuleServer.Modules.ParseHead(aRequest, aHead);
      aModule := ModuleServer.Modules.Match(aRequest);

      aRequest.Client := RemoteIP;
      aRequest.IsSecure := IsSecure;
      if (aModule = nil) then
      begin
        Stream.Disconnect; //if failed, or no fallback module
        Log.WriteLn(lglWarning, 'Disconnected no module found: ' + aRequest.Info.URI);
      end
      else
      begin
        Result.Status := [];
        Result.Timout := 0;
        try
          Result := aModule.Execute(aRequest);
        finally
          if Stream.Connected then
          begin
            if (mrStayConnected in Result.Status) then
			      //if (mrStayConnected in Result.Status) and not (cloTransmission in Stream.State) then
            begin
              Stream.ReadTimeout := Result.Timout;
              //Stream.Close([cloWrite]); need flush ???
            end
            else
              Stream.Disconnect;
          end;
        end;
      end;
    finally
      FreeAndNil(aRequest); //if create command then aRequest change to nil
    end;
  end;
end;

procedure TmodModuleServer.SetEnabled(AValue: Boolean);
begin
  if FEnabled = AValue then
    Exit;
  FEnabled := AValue;
end;

function TmodModuleServer.DoCreateListener: TmnListener;
begin
  Result := TmodModuleListener.Create;
end;

procedure TmodModuleServer.DoIdle;
begin
  inherited;
  if Modules <> nil then //not stoped
  begin
    Modules.Idle;
  end;
end;

procedure TmodModuleServer.DoStart;
begin
  inherited;
  Modules.Start;
  Modules.Started;
end;

procedure TmodModuleServer.DoStop;
begin
  if Modules <> nil then
    Modules.Stop;
  inherited;
end;

function TmodModuleServer.Find(const ModuleClass: TmodModuleClass): TmodModule;
begin
  Result := Modules.Find(ModuleClass);
end;

function TmodModuleServer.Module<T>: T;
var
  i: Integer;
begin
  if Modules <> nil then
    for I := 0 to Modules.Count-1 do
      if Modules[i] is T then
        Exit(Modules[i] as T);

  Result := nil;
end;

procedure TmodModuleServer.StreamCreated(AStream: TmnBufferStream);
begin
  AStream.EndOfLine := EndOfLine;
  //AStream.EOFOnError := Modules.EOFOnError;
end;

procedure TmodModuleServer.DoBeforeOpen;
begin
  inherited;
  RegisteredModules.CreateModules(Self);
end;

procedure TmodModuleServer.DoAfterClose;
begin
  inherited;
end;

{ TmnCustomCommandListener }

function TmodModuleListener.DoCreateConnection(vStream: TmnConnectionStream): TmnConnection;
begin
  Result := TmodModuleConnection.Create(Self, vStream);
end;

procedure TmodModuleListener.DoCreateStream(var Result: TmnConnectionStream; vSocket: TmnCustomSocket);
begin
  inherited;
  Result.ReadTimeout := -1;
  Server.StreamCreated(Result);
end;

function TmodModuleListener.GetServer: TmodModuleServer;
begin
  Result := inherited Server as TmodModuleServer;
end;

{ TmnCustomCommand }

procedure TmnCustomCommand.DoSendHeader(Sender: TmodCommunicate);
begin
end;


function TmnCustomCommand.SkipHeader: Boolean;
begin
  Result := False;
end;

destructor TmnCustomCommand.Destroy;
begin
  FreeAndNil(FResponse);
  //FreeAndNil(FRequest); in server command free request is outside but http client command free it
  inherited;
end;

constructor TmnCustomCommand.Create;
begin
  inherited Create;

  {FRequest := ARequest; //do not free
  if FRequest <> nil then //like webserver
  begin
    FRequest.FParent := Self;
    //FRequest.DoHeaderReceived;
    //DoHeaderReceived(ARequest);
  end
  else //like httpclient
  begin
    FRequest := CreateRequest(AStream);
  end;}

end;

procedure TmnCustomCommand.Created;
begin
  inherited;
end;

function TmnCustomCommand.CreateRequest(AStream: TmnConnectionStream): TmodRequest;
begin
  Result := TmodRequest.Create(Self, AStream);
end;

function TmnCustomCommand.CreateResponse: TmodResponse;
begin
  Result := TmodResponse.Create(Request);
end;

procedure TmnCustomCommand.DoHeaderSent(Sender: TmodCommunicate);
begin
end;

procedure TmnCustomCommand.DoPrepareHeader(Sender: TmodCommunicate);
begin
end;

function TmodCommandClasses.Add(const Name: String; CommandClass: TwebCommandClass): Integer;
var
  aItem: TmodCommandClassItem;
begin
  aItem := TmodCommandClassItem.Create;
  aItem.Name := UpperCase(Name);
  aItem.FCommandClass := CommandClass;
  Result := inherited Add(aItem);
end;

{ TwebCommand }

procedure TwebCommand.Created;
begin
  inherited;
end;

function TwebCommand.CreateResponse: TmodResponse;
begin
  Result := TwebResponse.Create(Request);
end;

procedure TwebCommand.DoPrepareHeader(Sender: TmodCommunicate);
begin
  inherited;
end;

function TwebCommand.Execute: TmodRespondResult;
begin
  Result.Status := []; //default to be not keep alive, not sure, TODO
  Result.Timout := Request.Use.KeepAliveTimeOut; //not sure, TODO

  Prepare(Result);
  try
    RespondResult(Result);

    if not Response.IsHeaderSent and (Response.Answer <> hrNone) then
      Response.SendHeader;
  finally
    Unprepare(Result);
  end;
end;

//TODO slow function needs to improvements
//https://stackoverflow.com/questions/1549213/whats-the-correct-encoding-of-http-get-request-strings

{$ifdef FPC}
function EncodeBase64(const Buffer; Count: Integer): Utf8String;
var
  Outstream : TStringStream;
  Encoder   : TBase64EncodingStream;
begin
  if Count=0 then
    Exit('');
  Outstream:=TStringStream.Create('');
  try
    Encoder:=TBase64EncodingStream.create(outstream);
    try
      Encoder.Write(Buffer, Count);
    finally
      Encoder.Free;
      end;
    Result:=Outstream.DataString;
  finally
    Outstream.free;
    end;
end;
{$endif}

function HashWebSocketKey(const key: string): string;
var
{$ifdef FPC}
  b: TSHA1Digest;
{$else}
  b: TBytes;
{$endif}
begin
{$ifdef FPC}
  b := SHA1String(Key + '258EAFA5-E914-47DA-95CA-C5AB0DC85B11');
  Result := EncodeBase64(b, SizeOf(b));
{$else}
  b := THashSHA1.GetHashBytes(Utf8String(Key + '258EAFA5-E914-47DA-95CA-C5AB0DC85B11'));
  Result := TNetEncoding.Base64String.EncodeBytesToString(b);
{$endif}
end;

procedure TwebCommand.Prepare(var Result: TmodRespondResult);
var
  //aKeepAlive: Boolean;
  WSHash, WSKey: string;
  //SendHostHeader: Boolean;
begin
  if Request.Header.Field['Connection'].Have('Upgrade', [',']) then
  begin
    if Request.Use.WebSocket and Request.Header.Field['Upgrade'].Have('WebSocket', [',']) then
    begin
      if Request.Header['Sec-WebSocket-Version'].ToInteger = 13 then
      begin
        WSHash := Request.Header['Sec-WebSocket-Key'];
        //SendHostHeader := Request.Header.ReadBool('X-Send-Server-Hostname', True);

        WSKey := HashWebSocketKey(WSHash);
        Response.Answer := hrSwitchingProtocols;
        //Response.AddHeader('Cache-Control', 'no-store, no-cache, must-revalidate, private');
        Response.AddHeader('Connection', 'Upgrade');
        Response.AddHeader('upgrade', 'websocket');
        Response.AddHeader('date', FormatHTTPDate(Now));
        Response.AddHeader('Sec-Websocket-Accept', WSKey);
        if Request.Header['Sec-WebSocket-Protocol'] = 'plain' then
          Response.AddHeader('Sec-WebSocket-Protocol', 'plain');
        Response.SendHeader;

        Response.KeepAlive := True;
        Request.ProtcolClass := TmnWebSocket13StreamProxy;
        Request.ProtcolProxy := Request.ProtcolClass.Create;
        Request.RequestType := rtWebSocket;
        Result.Status := Result.Status + [mrStayConnected];
        Request.Stream.AddProxy(Request.ProtcolProxy);

{        if SendHostHeader then
          Response.Stream.WriteUTF8String('Request served by miniWebModule');        }
        //* --Do not write raw data after the handshake; the stream is now framed by WebSocket protocol.-- NOPE
        //* https://developer.mozilla.org/en-US/docs/Web/API/WebSockets_API/Writing_WebSocket_servers
      end;
    end;
  end;

  if not Response.IsHeaderSent and Request.KeepAlive then //not WebSocket
    //* Do not promise keep-alive here: the body is written after this point, so the
    //* length is still unknown. TwebResponse.DoPrepareHeader emits Connection/Keep-Alive
    //* when the header is actually written, and only when the length is known; otherwise
    //* it sends Connection: close. Promising keep-alive and then closing the socket is
    //* what makes the client fail with "connection was reset" on its next request.
    Response.KeepAlive := True;

  if Request.RequestType = rtWebSocket then
  begin
  end
  else
  begin
    if Request.Header.Field['Content-type'].Have('multipart/form-data', [';']) then
      Request.RequestType := rtFormData
    else if Request.Header.Field['Content-type'].Have('application/json', [';']) then
//      if SameText(Request.Header['X-Form-Submit'], 'json') then
        Request.RequestType := rtJSONData;
      
    {if not Response.KeepAlive and (Request.Use.Compressing in [ovUndefined, ovYes]) then
    begin
      if Request.CompressProxy <> nil then
        Response.AddHeader('Content-Encoding', Request.CompressProxy.GetCompressName);
    end;}

    //Compressing
    {if not Response.KeepAlive and (UseCompressing in [ovUndefined, ovYes]) then
    begin
      if Request.Header.Field['Accept-Encoding'].Have('gzip', [',']) then
        CompressClass := TmnGzipStreamProxy
      else if Request.Header.Field['Accept-Encoding'].Have('deflate', [',']) then
        CompressClass := TmnDeflateStreamProxy
      else
        CompressClass := nil;
      if CompressClass <> nil then
        Response.AddHeader('Content-Encoding', CompressClass.GetCompressName);
    end;}
  end;
end;

procedure TwebCommand.RespondResult(var Result: TmodRespondResult);
begin
end;

procedure TwebCommand.Unprepare(var Result: TmodRespondResult);
var
  aParams: TmnParams;
begin
  inherited;
  if Request.RequestType <> rtWebSocket then
  begin
    // If no content length that mean we cant continue as keep alive, content length is recomended to keep the stream
    if not Response.Header.Exists['Content-Length'] then //TODO see it Zaher,Belal
      Response.KeepAlive := False;

    if Response.KeepAlive then
    begin
      if Request.Header.IsExists('Keep-Alive') then //idk if really sent from client
      begin
        aParams := TmnParams.Create;
        try
          //Keep-Alive: timeout=5, max=1000
          aParams.Separator := '=';
          aParams.Delimiter := ',';
          aParams.AsString := Request.Header['Keep-Alive'];
          Result.Timout := aParams['timeout'].AsInteger;
        finally
          aParams.Free;
        end;
      end
      else
        Result.Timout := Request.Use.KeepAliveTimeOut;

      Result.Status := Result.Status + [mrStayConnected];
    end;

  end;
end;

{ TwebCommand }

procedure TwebCommand.Log(S: String);
begin
  Module.Log(S);
end;

function TwebCommand.CreateRequest(AStream: TmnConnectionStream): TmodRequest;
begin
  Result := TwebRequest.Create(Self, AStream);
end;

function TwebCommand.GetActive: Boolean;
begin
  Result := (Module <> nil) and (Module.Active);
end;

function TwebCommand.GetResponse: TwebResponse;
begin
  Result := inherited Response as TwebResponse;
end;

procedure TwebCommand.SetModule(const Value: TmodModule);
begin
  FModule := Value;
end;

constructor TwebCommand.Create(AModule: TmodModule; ARequest: TmodRequest);
begin
  inherited Create(ARequest);
  FModule := AModule;
end;

{ TmodModule }

function TmodModule.CreateCommand(CommandName: String; ARequest: TmodRequest): TwebCommand;
var
  //  aName: string;
  aClass: TwebCommandClass;
begin
  //aName := GetCommandName(ARequest, ARequestStream);

  aClass := GetCommandClass(CommandName);
  if aClass <> nil then
  begin
    Result := aClass.Create(Self, ARequest);
    Result.Name := CommandName;
  end
  else
    Result := nil;
end;

function TmodModule.GetCommandClass(var CommandName: String): TwebCommandClass;
var
  aItem: TmodCommandClassItem;
begin
  aItem := Commands.Find(CommandName);
  if aItem <> nil then
  begin
    CommandName := aItem.Name;
    Result := aItem.CommandClass;
  end
  else
    Result := FFallbackCommand;
end;

procedure TmodModule.Idle;
begin

end;

procedure TmodModule.Prepare;
begin

end;

procedure TmodModule.InternalError(ARequest: TmodRequest; var Handled: Boolean);
begin
end;

function TmodModule.InternalExecute(ARequest: TmodRequest): TmodRespondResult;
begin
  Result.Status := [mrError];
end;

procedure TmodModule.Created;
begin
  inherited;
end;

procedure TmodModule.Init;
begin

end;

procedure TmodModule.InitItems;
begin
end;

procedure TmodModule.Start;
begin

end;

procedure TmodModule.Started;
begin
end;

procedure TmodModule.Stop;
begin
end;

function TmodModule.RequestCommand(ARequest: TmodRequest): TwebCommand;
begin
  Result := CreateCommand(ARequest.Command, ARequest);
end;

constructor TmodModule.Create(AServer: TmodModuleServer; const AName: string; const AAliasName: String);
begin
  inherited Create;
  Name := AName;
  FEnabled := True;
  FAliasName := AAliasName;
  FCommands := TmodCommandClasses.Create(True);
  FUse.KeepAliveTimeOut := cDefaultKeepAliveTimeOut; //TODO move module
  if AServer <> nil then
  begin
    FServer := AServer;//* nope, Add will assign it
    FServer.Modules.Add(Self);
    if FServer.Modules.Default = nil then
      FServer.Modules.Default := Self;
  end;
  Init;
  InitItems; //TODO remove it later
end;

destructor TmodModule.Destroy;
begin
  FreeAndNil(FCommands);
  inherited;
end;

procedure TmodModule.DoReceiveHeader(ARequest: TmodRequest);
begin

end;

procedure TmodModule.DoMatch(ARequest: TmodRequest; var vMatch: Boolean);
begin
  vMatch := (AliasName <> '') and (ARequest.Route[0] = AliasName);
end;

procedure TmodModule.DoMatched(ARequest: TmodRequest);
begin
  ARequest.Command := ARequest.Method; //TODO move to Matched
  if (AliasName <> '') then
  begin
//    ARequest.CurrentPath := DeleteSubPath(ARequest.Route[0], ARequest.CurrentPath);
    ARequest.PopSubPath(AliasName);
    //TODO delete route[0]  or use PopSubPath
  end;    
end;

function TmodModule.Match(ARequest: TmodRequest): Boolean;
begin
  //Result := SameText(AliasName, ARequest.Module) and ((Protocols = nil) or StrInArray(ARequest.Protocol, Protocols));
  Result := False;
  if ((Protocols = nil) or IsStrInArray(ARequest.Protocol, Protocols, False)) then
  begin
    DoMatch(ARequest, Result);
  end;
end;

procedure TmodModule.Matched(ARequest: TmodRequest);
begin
  ARequest.Params.Clear;
  ParseQuery(ARequest.Query, ARequest.Params);

  ARequest.Params['Module'] := AliasName;
  ARequest.Params['ModuleName'] := Name;
  DoMatched(ARequest);
end;

procedure TmodModule.Log(S: String);
begin
end;

function TmodModule.Execute(ARequest: TmodRequest): TmodRespondResult;

  procedure _ReceiveHeader;
  begin
    if not (resHeaderReceived in ARequest.Header.States) then
    begin
      ARequest.ReceiveHeader;
      DoReceiveHeader(ARequest);
    end;
  end;

var
  aCommand: TwebCommand;
  aHandled: Boolean;
begin
  //Result.Status := [mrSuccess];

  ARequest.Use.KeepAliveTimeOut := KeepAliveTimeOut;
  ARequest.Use.KeepAlive        := UseKeepAlive;
  ARequest.Use.Compressing      := UseCompressing;
  ARequest.Use.WebSocket        := UseWebSocket;

  if not SkipHeader then
    _ReceiveHeader;

  aCommand := RequestCommand(ARequest);

  if aCommand <> nil then
  begin
    Result.Status := [];
    try
      if not aCommand.SkipHeader then
        _ReceiveHeader;

      Result := aCommand.Execute;
      Result.Status := Result.Status + [mrSuccess];
    finally
      FreeAndNil(aCommand);
    end;
  end
  else
  begin
    Result := InternalExecute(ARequest);
    if mrError in Result.Status then
    begin
      aHandled := False;
      InternalError(ARequest, aHandled);

      if not aHandled then
        raise EmodModuleException.Create('Can not find command or fallback command: ' + ARequest.Command);
    end;
  end;
end;

procedure TmodModule.SetAliasName(AValue: String);
begin
  if FAliasName = AValue then
    Exit;
  FAliasName := AValue;
end;

procedure TmodModule.SetEnabled(const Value: Boolean);
begin
  FEnabled := Value;
end;

procedure TmodModule.SetProtocols(AValue: TArray<String>);
begin
  if Active then
    raise EmodModuleException.Create('You can''t change protocol while module is active');
  FProtocols := AValue;
end;

function TmodModule.SkipHeader: Boolean;
begin
  Result := False;
end;

function TmodModule.GetActive: Boolean;
begin
  Result := (Server <> nil) and Server.Modules.Active; //todo
end;

function TmodModule.RegisterCommand(vName: String; CommandClass: TwebCommandClass; AFallback: Boolean): Integer;
begin
{  if Active then
    raise EmodModuleException.Create('Server is Active');}
  if FCommands.Find(vName) <> nil then
    raise EmodModuleException.Create('Command already exists: ' + vName);
  Result := FCommands.Add(vName, CommandClass);
  if AFallback then
    FFallbackCommand := CommandClass;
end;

class procedure TmodModule.RegisterConsoleCommands(ACommands: TConsoleCommands);
begin
end;

procedure TmodModule.Reload;
begin

end;

{ TmodModules }

function TmodModules.Add(const Name, AliasName: String; AModule: TmodModule): Integer;
begin
  if Find(Name) <> nil then
    raise exception.Create('Module ' + Name + ' is already exists');
  AModule.Name := Name;
  AModule.AliasName := AliasName;
  Result := inherited Add(AModule);
end;

function TmodModules.Find(const AName: string): TmodModule;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to Count - 1 do
  begin
    if SameText(Items[i].Name, AName) then
    begin
      Result := Items[i];
      break;
    end;
  end;
end;

function TmodModules.Compare(Left: TmodModule; Right: TmodModule): Integer;
begin
  Result := Left.Level - Right.Level;
end;

procedure TmodModules.Start;
var
  aModule: TmodModule;
begin
  QuickSort;
  for aModule in Self do
    aModule.Start;
  FActive := True;
end;

procedure TmodModules.Started;
var
  aModule: TmodModule;
begin
  for aModule in Self do
    aModule.Started;
end;

procedure TmodModules.Stop;
var
  aModule: TmodModule;
begin
  FActive := False;
  for aModule in Self do
    aModule.Stop;
end;

function TmodModules.GetActive: Boolean;
begin
  Result := FActive;
end;

procedure TmodModules.Idle;
var
  aModule: TmodModule;
begin
  for aModule in Self do
    aModule.Idle;
end;

procedure TmodModules.Added(Item: TmodModule);
begin
  inherited Added(Item);
  Item.FServer := Server;
end;

procedure TmodModules.Prepare;
var
  aModule: TmodModule;
begin
  if not FInit then
  begin
    FInit := True;
    for aModule in Self do
      aModule.Prepare;
  end;
end;

constructor TmodModules.Create(AServer: TmodModuleServer);
begin
  inherited Create;
  FServer := AServer;
end;

procedure TmodModules.Created;
begin
  inherited;
end;

function TmodModules.CreateRequest(Astream: TmnBufferStream): TmodRequest;
begin
  Result := TmodRequest.Create(nil, Astream);
end;

procedure TmodModules.ParseHead(ARequest: TmodRequest; const AHead: String);
begin
  ARequest.Clear;
  ARequest.Info.Raw := AHead;
  ParseHttpHead(AHead, ARequest.Info.Method, ARequest.Info.URI, ARequest.Info.Protocol);
  ParseURI(ARequest.URI, ARequest.Info.Path, ARequest.Info.Query);

  ARequest.Route.FIsRooted := StartsDelimiter(ARequest.Path);
  ARequest.FCurrentPath := RemoveStartURL(ARequest.Path);
  StrToStrings(RemoveEndURL(ARequest.CurrentPath), ARequest.Route, ['/']);
end;

function TmodModules.Match(ARequest: TmodRequest): TmodModule;
var
  item, aModule, aFallback: TmodModule;
begin
  Result := nil;
  aModule := nil;
  aFallback := nil;
  for item in Self do
  begin
    if item.Enabled then
    begin
      //if (item.AliasName <> '') and item.Match(ARequest) then
      if item.Match(ARequest) then //item.AliasName <> '' must be in Match
      begin
        aModule := item;
        break;
      end
      else if (item.AliasName = '') and (aFallback = nil) then //* find fallback module without aliasname
        aFallback := item;
    end;
  end;

{ NO fallback should aliasname is ''
  if aModule = nil then
    aModule := Default;
}

  if aModule = nil then
    aModule := aFallback;

  if aModule <> nil then
  begin
    //item.Matched(ARequest); //always have params
    aModule.Matched(ARequest);
    Result := aModule;
  end;
end;

function TmodModules.Find<T>: T;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to Count - 1 do
  begin
    if Items[i] is T then
    begin
      Result := Items[i] as T;
      break;
    end;
  end;
end;

function TmodModules.Find<T>(const AName: string): T;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to Count - 1 do
  begin
    if (Items[i] is T) and SameText(AName, Items[i].Name) then
    begin
      Result := Items[i] as T;
      break;
    end;
  end;
end;


function TmodModules.FindDefault<T>: T;
var
  itm: TmodModule;
begin
  for itm in Self do
  begin
    if itm is T then
      if itm.IsDefault then
        exit(itm as T);
  end;
  Result := nil;
end;

function TmodModules.Find(const ModuleClass: TmodModuleClass): TmodModule;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to Count - 1 do
  begin
    if Items[i] is ModuleClass then
    begin
      Result := Items[i];
      break;
    end;
  end;
end;

{ TmnwCookie }

procedure TmnwCookie.SetChanged;
begin
  FChanged := True;
end;

procedure TmnwCookie.Created;
begin
  inherited;
  FAge := -1; //Forever
  FOptions := []; //over HTTP and HTTPS
end;

procedure TmnwCookie.Delete;
begin
  FDeleting := True;
  SetChanged;
end;

function TmnwCookie.GenerateValue: string;
begin
  //aDate := IncSecond(Now, Age);
  Result := Value;
  if FDeleting or (Result = '') then //Delete it
  begin
    Result := Result + '; max-age=0';
  end
  else
  begin
    if Age >= 0 then
      Result := Result + '; max-age=' + Age.ToString;
  end;

  if (Domain <> '') and not SameText(Domain, 'localhost') then
    Result := Result + '; Domain=' + Domain.ToLower;
{
  Strict  ──►  Lax  ──►  None
  (most restrictive)     (least restrictive, but needs Secure)
}
  //Examples will effect
  // Changing Language
  // Storing Session
  if Stricted in Options then
    Result := Result + '; SameSite=Strict'
  else if Secured in Options  then
    Result := Result + '; SameSite=None' //NONE needs https
  else
    Result := Result + '; SameSite=Lax';

  if Secured in Options then  //HTTPS only
    Result := Result + '; Secure';
  if HttpOnly in Options then
    Result := Result + '; HttpOnly';
  if HostOnly in Options then
    Result := Result + '; HostOnly';

  if Path <> '' then
    Result := Result + '; Path=' + Path
  else
    Result := Result + '; Path=/';

end;

procedure TmnwCookie.ResetChanged;
begin
  FChanged := False;
end;

function TmnwCookie.GetText: string;
begin
  Result := Name + '=' + GenerateValue;
end;

procedure TmnwCookie.SetAge(const AValue: Integer);
begin
  if FAge <> AValue then
  begin
    FAge := AValue;
    SetChanged;
  end;
end;

procedure TmnwCookie.SetDomain(const AValue: string);
begin
  if not SameText(FDomain, AValue) then
  begin
    FDomain := AValue;
    SetChanged;
  end;
end;

procedure TmnwCookie.SetOptions(const Value: TmnwCookieOptions);
begin
  if Value = FOptions then  
    exit;
  FOptions := Value;
  FChanged := True;
end;

procedure TmnwCookie.SetPath(const AValue: string);
begin
  if not SameText(FPath, AValue) then
  begin
    FPath := AValue;
    SetChanged;
  end;
end;

procedure TmnwCookie.SetValue(const AValue: string);
begin
  if not SameText(Value, AValue) then
  begin
    inherited SetValue(AValue);
    SetChanged;
  end;
end;

{ TmnwCookies }

procedure CookiesStrToStringsDeqouteCallbackProc(Sender: Pointer; Index, CharIndex, NextIndex: Integer; S: string; var Resume: Boolean);
var
  Name, Value: string;
  p: Integer;
begin
  if s <> '' then
  begin
    s := Trim(s);
    if s <> '' then
    begin
      p := pos('=', s);
      if p > 0 then
      begin
        Name := Copy(s, 1, p - 1);
        Value := DequoteStr(Copy(s, p + 1, MaxInt));
      end
      else
      begin
        Name := S;
        Value := '';
      end;
      (TObject(Sender) as TmnwCookies).Add(Name, Value);
    end;
  end;
end;

function TmnwCookies.SetCookie(const Domain, Path: string; const Name: string; const Value: string; Options: TmnwCookieOptions; Age: Integer): TmnwCookie;
var
  index: Integer;
begin
  //We dont auto delete of value = '' to set session to delete it in browser
  index := IndexOfName(Name);
  if index >= 0 then
  begin
    Result := Items[index];
    Result.Value := Value;
  end
  else
    Result := Add(Name, Value);
  Result.FDomain := Domain; //Yes F for not trigger changed
  Result.FPath := Path;
  Result.FAge := Age;
  Result.FOptions := Options;
  if not Result.Changed then    
    Result.SetChanged;
end;

procedure TmnwCookies.SetRequestText(S: string);
var
  MatchCount: Integer;
begin
  Clear;
  StrToStringsExCallback(S, 0, Self, [';'], MatchCount, CookiesStrToStringsDeqouteCallbackProc, [' ', #0, #13, #10]);
end;

function TmnwCookies.GetRequestText: string;
var
  Cookie: TmnwCookie;
begin
  Result := '';
  for Cookie in Self do
  begin
    if Result <> '' then
      Result := Result + '; ';
    Result := cookie.Name + '=' + Cookie.Value;
  end;
end;

{ TmodCommunicate }

procedure TmodCommunicate.Clear;
begin
  FHeader.Clear;
end;

function TmodCommunicate.IsHeaderSent: Boolean;
begin
  Result := (resHeaderSent in Header.States);
end;

constructor TmodCommunicate.Create(ACommand: TmnCustomCommand);
begin
  inherited Create;
  FParent := ACommand;
  FCookies := TmnwCookies.Create(0);//Do not use dictionary because is miss order of cookies :(
  FHeader := TmodHeader.Create; 
  //FCookies.Delimiter := ';';
  FStreamControl := TmodCommunicateStreamControl.Create;
  FStreamControl.FCommunicate := Self;
end;

destructor TmodCommunicate.Destroy;
begin
  SetTrigger(False);
  FreeAndNil(FHeader);
  FreeAndNil(FCookies);
  FreeAndNil(FStreamControl);
  inherited;
end;

function TmodCommunicate.GetCookie(const vNameSpace, vName: string): string;
begin
  if vNameSpace <> '' then
    Result := Cookies.Values[vNameSpace+'.'+vName]
  else
    Result := Cookies.Values[vName];
end;

procedure TmodCommunicate.ReceiveHead;
begin
  Stream.ReadUTF8Line(FHead);
  Header.FStates := Header.FStates + [resHeadReceived];
end;

procedure TmodCommunicate.ReceiveHeader(WithHead: Boolean);
begin
  Reset;
  InitProtocol;
  if WithHead then
	  ReceiveHead;
  Header.Clear;
  Header.ReadHeader(Stream);
  Header.FStates := Header.FStates + [resHeaderReceived];
  DoHeaderReceived;
end;

procedure TmodCommunicate.SendHead;
begin
  InitProtocol;

  if resHeadSent in Header.States then
    raise EmodModuleException.Create('Head is sent');

  if Head = '' then
    raise EmodModuleException.Create('Head is not set');

  Stream.WriteUTF8Line(Head);
  Header.FStates := Header.FStates + [resHeadSent];
end;

procedure TmodCommunicate.DoHeaderReceived;
begin

end;

procedure TmodCommunicate.DoHeaderSent;
begin
end;

procedure TmodCommunicate.DoPrepareHeader;
begin
end;

procedure TmodCommunicate.InitProtocol;
begin

end;

procedure TmodCommunicate.DoSendHeader;
begin
end;

procedure TmodCommunicate.DoSetCookies;
begin
end;

function TmodCommunicate.SetCookie(const vName, Value: string): TmnwCookie;
begin
  Result := Cookies.SetCookie('', '', vName, Value);
end;

procedure TmodCommunicate.SetHead(const Value: string);
begin
  FHead := Value;
end;

{function TmodCommunicate.GetLatch: Boolean;
begin
  Result := resLatch in Header.FStates;
end;

procedure TmodCommunicate.SetLatch(const AValue: Boolean);
begin
  if AValue then
    Header.FStates := Header.FStates + [resLatch]
  else
    Header.FStates := Header.FStates - [resLatch];
end;}

procedure TmodCommunicate.Reset;
begin
  FWritingStarted := False;
  //FHeader.Clear;
  FHeader.FStates := [];
end;

procedure TmodCommunicate.SendHeader(WithHead: Boolean);
var
  item: TmnField;
  s: String;
begin
  if resHeaderSent in Header.States then
    raise EmodModuleException.Create('Header is sent');

  Header.FStates := Header.FStates + [resHeaderSending];

  DoPrepareHeader;
  if Parent<> nil then
    Parent.DoPrepareHeader(Self);

  DoSetCookies;

  SendHead;

  for item in Header do
  begin
    s := item.GetNameValue(': ');
    Stream.WriteUTF8Line(s);
  end;

  {s := '';
  for item in Header do
  begin
    if s<>'' then s := s + Stream.EndOfLine;
    s := s + item.GetNameValue(': ');
  end;
  Stream.WriteUTF8Line(s);}

  DoSendHeader; //enter after

  if Parent<> nil then
    Parent.DoSendHeader(Self);

  Stream.WriteUTF8Line(Utf8string(''));
  Header.FStates := Header.FStates + [resHeaderSent] - [resHeaderSending];

  DoHeaderSent;
  if Parent<> nil then
    Parent.DoHeaderSent(Self);
end;

procedure TmodCommunicate.AddHeader(const AName: string; AValue: TDateTime);
begin
  AddHeader(AName, FormatHTTPDate(AValue));
end;

procedure TmodCommunicate.AddHeader(const AName, AValue: String);
begin
  if resHeaderSent in Header.States then
    raise EmodModuleException.Create('Header is already sent: '+ Head);

  Header.Add(AName, AValue);
end;

procedure TmodCommunicate.PutHeader(AName, AValue: String);
begin
  if resHeaderSent in Header.States then
    raise EmodModuleException.Create('Header is sent');

  Header.Put(AName, AValue);
end;

procedure TmodCommunicate.DoWriting(vCount: Longint);
begin
  if not FWritingStarted then
  begin
    FWritingStarted := True;
    try
      {if resLatch in Header.States then
        raise EmodModuleException.Create('You can''t send data at this phase'); //maybe before sending header}
      if not (resHeaderSending in Header.States) and not (resHeaderSent in Header.States) then
        SendHeader(True);
    finally
      FWritingStarted := False;
    end;
  end;
end;

procedure TmodCommunicate.DoReading(vCount: Longint);
begin
end;

procedure TmodCommunicate.SetTrigger(TriggerHeader: Boolean);
begin
  if (Stream <> nil) then
  begin
    if TriggerHeader then
      Stream.Control := FStreamControl
    else
      Stream.Control := nil;
  end;
end;

{ TmnRoute }

function TmnRoute.GetRoute(vIndex: Integer): string;
begin
  if vIndex < Count then
    Result := Strings[vIndex]
  else
    Result := '';
end;

{ THttpResultHelper }

procedure TmodAnswerHelper.FromNumber(Number: Integer);
begin
  case Number of
    0: Self := hrNone;
    101: Self := hrSwitchingProtocols;
    200: Self := hrOK;
    204: Self := hrNoContent;
    301: Self := hrMovedPermanently;
    302: Self := hrRedirect;
    304: Self := hrNotModified;
    307: Self := hrMovedTemporarily;
    308: Self := hrPermanentRedirect;
    401: Self := hrUnauthorized;
    403: Self := hrForbidden;
    404: Self := hrNotFound;
    500: Self := hrError;
    503: Self := hrServiceUnavailable;
    else
      Self := hrCustom;
  end;
end;

function TmodAnswerHelper.ToString: string;
begin
  Result := sHTTPProtocol_101 + ' ';
  case Self of
    hrNone: Result := '';
    hrOK: Result := Result + '200 OK';
    hrSwitchingProtocols: Result := Result + '101 Switching Protocols';
    hrNoContent: Result := Result + '204 No Content';
    hrMovedPermanently: Result := Result + '301 Moved Permanently';
    hrRedirect: Result := Result + '302 Found Redirect';
    hrNotModified: Result := Result + '304 Not Modified';
    hrMovedTemporarily: Result := Result + '307 Temporary Redirect';
    hrPermanentRedirect: Result := Result + '308 Permanent Redirect';
    hrUnauthorized: Result := Result + '401 Unauthorized';
    hrForbidden : Result := Result + '403 Forbidden';
    hrNotFound: Result := Result + '404 Not Found';
    hrError: Result := Result + '500 Internal Server Error';
    hrServiceUnavailable: Result := Result + '503 Service Unavailable';
    hrCustom: Result := '';
  end;
end;

function TmnRoute.ToPath: string;
begin
  if IsRooted then  
    Result := AddStartURL(DelimitedText)
  else
    Result := DelimitedText
end;

{ TmodHeader }

procedure TmodHeader.Clear;
begin
  inherited;
  FStates := [];
end;

function TmodHeader.Domain: string;
begin
  Result := Origin;
  if Result <> '*' then
    Result := ExtractDomain(Result)
  else
    Result := '';
end;

function TmodHeader.Host: string;
begin
  Result := Self['Host'];
  if Result = '' then
    Result := 'localhost';
end;

function TmodHeader.Origin: string;
begin
  Result := Self['Origin'];
  if Result = '' then
    Result := '*';
end;

{ TmodCommunicateStreamControl }

procedure TmodCommunicateStreamControl.Writing(Count: Longint);
begin
  inherited;
  if FCommunicate <> nil then
    FCommunicate.DoWriting(Count);
end;

procedure TmodCommunicateStreamControl.Reading(Count: Longint);
begin
  inherited;
  if FCommunicate <> nil then
    FCommunicate.DoReading(Count);
end;

{ TwebRequest }

procedure TwebRequest.Created;
begin
  inherited;
  //Accept := '*/*'; should be empty
  Accept := '';
  UserAgent := sUserAgent;
end;

procedure TwebRequest.DoHeaderReceived;
var
  aChunked: Boolean;
  //aCompressClass: TmnCompressStreamProxyClass;
begin
  inherited;

  FHost  := Header.Field['Host'].AsString;
  SplitStr(FHost, ':', FDomain, FPort);
  FOrigin  := DequoteStr(Header.Field['Origin'].AsString);
  Stamp  := DequoteStr(Header.Field['If-None-Match'].AsString);

  if (Header.Field['Content-Length'].IsExists) then
    ContentLength := Header.Field['Content-Length'].AsInt64
  else
    ContentLength := 0;

  if (Header.Field['Content-Type'].IsExists) then
  begin
    FContentType  := Header.Field['Content-Type'].SubValue('');
    FCharset := Header.Field['Content-Type'].SubValue('Charset');
  end;
    
  Cookies.SetRequestText(Header['Cookie']);

  FAccept := Header.ReadString('Accept'); //TODO zaher check it
  KeepAlive := (Use.KeepAlive = ovUndefined) and SameText(Header.ReadString('Connection'), 'Keep-Alive');
  KeepAlive := KeepAlive or ((Use.KeepAlive = ovYes) and not SameText(Header.ReadString('Connection'), 'close'));

  aChunked := Header.Field['Transfer-Encoding'].Have('chunked', [',']);

  {aCompressClass := nil;
  if (Header.Field['Content-Encoding'].IsExists) then
  begin
    if Header.Field['Content-Encoding'].Have('gzip', [',']) then
      aCompressClass := TmnGzipStreamProxy
    else if Header.Field['Content-Encoding'].Have('deflate', [',']) then
      aCompressClass := TmnDeflateStreamProxy;
  end;
  InitProxies(aChunked, aCompressClass);}

  FMode := [];

  if Header.Field['Content-Encoding'].Have('gzip', [',']) then
    FMode := FMode + [smRequestCompress];

  if (Header.Field['Accept-Encoding'].Have('gzip', [','])) then
  begin
    case Use.Compressing of
      ovUndefined:
        FMode := FMode + [smAllowCompress];
      ovYes:
        FMode := FMode + [smAllowCompress];
      else
      begin
        //nothing
      end;
    end;
  end;

  InitProxies(aChunked);
end;

procedure TwebRequest.DoHeaderSent;
begin
  inherited;
  //We are here the client
end;

procedure TwebRequest.DoPrepareHeader;
begin
  inherited;
  PutHeader('Host', Host);
  if (ContentLength > 0) then
    PutHeader('Content-Length', IntToStr(ContentLength));
  if Accept <> '' then
    PutHeader('Accept', Accept);

  case Use.KeepAlive of
    ovUndefined: ; //TODO
    ovYes:
    begin
      PutHeader('Connection', 'Keep-Alive');
      //Keep-Alive: timeout=1200
    end;
    ovNo:
      PutHeader('Connection', 'close');
  end;

  if Use.AcceptCompressing in [ovUndefined, ovYes] then
    PutHeader('Accept-Encoding', 'gzip, deflate');

//  if (Use.Compressing = ovYes) then //to send data by request (post)
//    PutHeader('Content-Encoding', 'gzip'); //TODO nope

  PutHeader('User-Agent', UserAgent);
end;

procedure TwebRequest.DoSendHeader;
var
  s: UTF8String;
begin
  inherited;
  s := UTF8Encode(Cookies.GetRequestText);
  if s <> '' then
    Stream.WriteUTF8Line('Cookie: ' + s);
end;

{ TwebResponse }

procedure TwebResponse.DoHeaderSent;
begin
  inherited;
end;

procedure TwebResponse.DoHeaderReceived;
var
  aChunked: Boolean;
begin
  inherited;
  if (Header.Field['Content-Length'].IsExists) then
    ContentLength := Header.Field['Content-Length'].AsInt64;

  if (Header.Field['Content-Type'].IsExists) then
  begin
    Charset := Header.Field['Content-Type'].SubValue('Charset');
    ContentType  := Header.Field['Content-Type'].SubValue('');
  end;

  if (Header.Field['Content-Disposition'].IsExists) then
  begin
    DispositionFile  := Header.Field['Content-Disposition'].SubValue('filename');
  end;

  if (Header.Field['ETag'].IsExists) then
    Stamp  := DequoteStr(Header.Field['ETag'].AsString); //* or maybe 'If-None-Match'

  if (Header.Field['Connection'].IsExists) then
    KeepAlive := SameText(Header['Connection'], 'Keep-Alive');

  aChunked := Header.Field['Transfer-Encoding'].Have('chunked', [',']);

  Request.InitProxies(aChunked);
end;

procedure TwebResponse.DoPrepareHeader;
var
  aKeepAlive: Boolean;
begin
  inherited;
  PutHeader('server', sMiniLibServer);

  PutHeader('Date', FormatHTTPDate(Now));

  if (ContentLength > 0) {and (smRespondCompressing in Mode)} then //if we use proxies we cant send content length
    PutHeader('Content-Length', IntToStr(ContentLength));

  //* Keep-alive is only legal when the client can tell where the body ends, so it
  //* needs a Content-Length. Pages are written straight to the stream and have no
  //* length, so promise keep-alive only when the length was actually sent, and
  //* otherwise tell the client to close. TwebCommand.Unprepare drops keep-alive for
  //* the same reason; if the header says Keep-Alive and the socket is closed anyway
  //* the client reuses a dead connection and reports "connection was reset".
  //* Skip when a Connection header is already set (WebSocket sends Upgrade).
  if not Header.Exists['Connection'] then
  begin
    aKeepAlive := KeepAlive and (ContentLength > 0);
    if aKeepAlive then
    begin
      PutHeader('Connection', 'Keep-Alive');
      PutHeader('Keep-Alive', 'timeout=' + IntToStr(Request.Use.KeepAliveTimeOut div 1000) + ', max=100');
    end
    else
    begin
      KeepAlive := False; //Unprepare uses this to decide mrStayConnected
      PutHeader('Connection', 'close');
    end;
  end;

  if (ContentType <> '') then
  begin
    if Charset <> '' then
      PutHeader('Content-Type', ContentType + '; Charset=' + Charset)
    else
      PutHeader('Content-Type', ContentType);
  end;

  if (Stamp <> '') then
    PutHeader('ETag', QuoteStr(Stamp));

   
//    if Compressed then
//      PutHeader('Content-Encoding', Request.CompressProxy.GetCompressName);

  if Redirect <> '' then
    PutHeader('Location', Redirect)
end;

procedure TwebResponse.DoSendHeader;
var
  Cookie: TmnwCookie;
begin
  inherited;
  if Cookies.Count > 0 then
  begin
    for Cookie in Cookies do
      Stream.WriteUTF8Line('Set-Cookie: ' + Cookie.GetText);
  end;
end;

procedure TmodResponse.SetAnswer(const Value: TmodAnswer);
begin
  if resHeaderSent in Header.States then
    raise EmodModuleException.Create('Header is already sent');
  FAnswer := Value;
  FHead := Answer.ToString;
end;

procedure TmodResponse.SetHead(const Value: string);
begin
  inherited;
  FAnswer := hrCustom;
end;

procedure TwebResponse.SetIsResponded(const Value: Boolean);
begin
  if Value and not IsResponded then
    Responded
  else if not Value then
    FIsResponded := False;
end;

function TwebResponse.StatusCode: Integer;
var
  s: string;
begin
  s := SubStr(Head, ' ', 1);
  Result := StrToIntDef(s, 0);
end;

function TwebResponse.StatusResult: string;
begin
  Result := SubStr(Head, ' ', 2); { TODO : to correct use remain text :) }
end;

function TwebResponse.StatusVersion: string;
begin
  Result := SubStr(Head, ' ', 0);
end;

procedure TwebResponse.RespondRedirectBack(FallbackURL: string; WithQuery: Boolean);
var
  aReferer: string;
begin
  aReferer := Request.Header['Referer'];
  RespondRedirectTo(aReferer);
end;

procedure TwebResponse.RespondRedirectTo(NewURL: string; WithQuery: Boolean);
begin
  Answer := hrRedirect;
  if WithQuery and (Request.Query <> '') then  
    Redirect := NewURL + '?' + Request.Query
  else
    Redirect := NewURL;
  SendHeader;
  Responded;
end;

procedure TwebResponse.RespondText(S: string; AAnswer: TmodAnswer);
begin
  Answer := AAnswer;
  ContentType := 'text/plain';
  SendUTF8String(S);
  Responded;
end;

procedure TwebResponse.RespondUnauthorized;
begin
  Answer := hrUnauthorized;
  ContentType := 'text/plain';
  SendUTF8String('401 Unauthorized');
  Responded;
end;

procedure TwebResponse.Respond(AAnswer: TmodAnswer; AContentType: string);
begin
  ContentType := AContentType;
  Respond(AAnswer);  
end;

procedure TwebResponse.RespondCSV(S: string; AAnswer: TmodAnswer);
begin
  Answer := AAnswer;
  ContentType := DocumentToContentType('.csv');
  SendUTF8String(S);
  Responded;
end;

procedure TwebResponse.Responded;
begin
  FIsResponded := True;
end;

procedure TwebResponse.Respond(AAnswer: TmodAnswer);
begin
  Answer := AAnswer;
  Responded;
end;

procedure TwebResponse.RespondForbidden;
begin
  Answer := hrForbidden;
  ContentType := 'text/plain';
  SendUTF8String('403 Forbidden');  
  Responded;
end;

procedure TwebResponse.RespondHTML(S: string);
begin
  Answer := hrOK;
  ContentType := DocumentToContentType('.html');
  SendUTF8String(S);
  Responded;
end;

procedure TwebResponse.RespondJSON(JSONObject: TDON_Object; AAnswer: TmodAnswer);
begin
  RespondJSON(JSONObject.AsString, AAnswer);
end;

procedure TwebResponse.RespondJSON(ResultType, State, Message, Redirect: string; AAnswer: TmodAnswer);
begin
  RespondJSON('{"type": "' + ResultType + '", "state": "' + State + '", "message": "' + Message + '", "redirect":"' + EscapeJSONString(Redirect) + '"}', AAnswer);
end;

procedure TwebResponse.RespondJSON(S: string; AAnswer: TmodAnswer);
begin
  Answer := AAnswer;
  ContentType := DocumentToContentType('.json');
  SendUTF8String(S);
  Responded;
end;

procedure TwebResponse.RespondJSON(ResultType, State, Message: string; AAnswer: TmodAnswer);
begin
  RespondJSON('{"type": "' + ResultType + '", "state": "' + State + '", "message": "' + Message + '"}', AAnswer);
end;

procedure TwebResponse.RespondNoContent;
begin
  Answer := hrNoContent;
  ContentLength := 0;
  //ContentType := 'text/plain';  
  Responded;
end;

procedure TwebResponse.RespondNotFound;
begin
  Answer := hrNotFound;
  ContentType := 'text/plain';
  SendUTF8String('404 Not Found');
  Responded;
end;

function TwebResponse.GetRequest: TwebRequest;
begin
  Result := inherited Request as TwebRequest;
end;

{ TmodOptionValueHelper }

function TmodOptionValueHelper.GetAsBoolean: Boolean;
begin
  Result := Self <> ovNo;
end;

function TmodOptionValueHelper.GetAsString: String;
begin
  case Self of
    ovYes: Result := 'Yes';
    ovNo: Result := 'No';
    ovUndefined: Result := 'Undefined';
  end;
end;

{class operator TmodOptionValueHelper.Explicit(const Source: Boolean): TmodOptionValue;
begin
  Result.AsBoolean := Source;
end;

class operator TmodOptionValueHelper.Implicit(Source: Boolean): TmodOptionValue;
begin
  Result.AsBoolean := Source;
end;

class operator TmodOptionValueHelper.Implicit(Source: TmodOptionValue): Boolean;
begin
  Result := Source.AsBoolean;
end;}

procedure TmodOptionValueHelper.SetAsBoolean(const Value: Boolean);
begin
  if Value then
    Self := ovYes
  else
    Self := ovNo;
end;

{ TmnCustomServerCommand }

constructor TmnCustomServerCommand.Create(ARequest: TmodRequest);
begin
  inherited Create;
  FRequest := ARequest; //do not free
  FRequest.FParent := Self;

  FResponse := CreateResponse;
  FResponse.SetTrigger(True);
end;

{ TmnCustomClientCommand }

constructor TmnCustomClientCommand.Create;
begin
  inherited Create;
end;

{ TStreamModeHelper }

function TStreamModeHelper.AllowCompress: Boolean;
begin
  Result := smAllowCompress in Self;
end;

function TStreamModeHelper.RequestCompress: Boolean;
begin
  Result := smRequestCompress in Self;
end;

{ Pool }

{ TmnPoolObject }

constructor TmnPoolObject.Create(APool: TmnPool; const vName: string);
begin
  inherited Create;
  FPool := APool;
  FName := vName;
  FSkip := False;
  FTerminated := False;
//  FPool.Add(Self);
  DoPrepare;
end;

procedure TmnPoolObject.AfterConstruction;
begin
  inherited;
  FPool.Add(Self);
end;

destructor TmnPoolObject.Destroy;
begin
  DoUnprepare;
  inherited;
end;

procedure TmnPoolObject.DoPrepare;
begin
end;

procedure TmnPoolObject.DoProcess;
begin
end;

procedure TmnPoolObject.DoUnprepare;
begin
end;

procedure TmnPoolObject.Execute;
begin
  DoProcess;
  FPool.Lock.BeginWrite;
  try
    FPool.FTaskList.Extract(Self);
  finally
    FPool.Lock.EndWrite;
  end;
end;

procedure TmnPoolObject.Terminate;
begin
  FTerminated := True;
end;

{ TmnPoolThread }

constructor TmnPoolThread.Create;
begin
  inherited Create(True);

end;

destructor TmnPoolThread.Destroy;
begin

  inherited;
end;

procedure TmnPoolThread.Execute;
begin
  FPool.TerminateSet;
end;

procedure TmnPool.Execute;
var
  aCurrent: TmnPoolObject;
begin
  while not FTerminated do
  begin
    Lock.BeginWrite;
    try
      if PoolList.Count <> 0 then
        FCurrent := PoolList.Extract(PoolList.First) { TODO : try use PoolList as queue }
      else
        FCurrent := nil;
    finally
      Lock.EndWrite;
    end;

    if FCurrent <> nil then
    begin
      FWaitEvent.ResetEvent;
      try
        if not FCurrent.FSkip then
        begin
          FCurrent.DoProcess;
        end;
      finally
        aCurrent := FCurrent;
        Lock.BeginWrite;
        try
          FCurrent := nil;
        finally
          Lock.EndWrite;
        end;
        FreeAndNil(aCurrent);
        FWaitEvent.SetEvent;
      end;
    end
    else
    begin
      FEvent.WaitFor;
    end;
  end;
end;

procedure TmnPoolThread.TerminatedSet;
begin
  inherited;
  FPool.TerminateSet;
end;

{ TmnPool }

procedure TmnPool.Add(vPoolObject: TmnPoolObject);
begin
  Start;
  Lock.BeginWrite;
  try
    PoolList.Add(vPoolObject);
    if PoolList.Count=1 then
      FEvent.SetEvent;
  finally
    Lock.EndWrite;
  end;
end;

constructor TmnPool.Create;
begin
  inherited Create;
  FStarted := False;
  FPoolList := TPoolList.Create;
  FTaskList := TPoolList.Create;
  FLock := TMREWSync.Create;
  FEvent := TEvent.Create(nil, False, False, '');
  FWaitEvent := TEvent.Create(nil, True, True, '');
end;

destructor TmnPool.Destroy;
begin
  FreeAndNil(FWaitEvent);

  FreeAndNil(FLock);
  FreeAndNil(FEvent);
  FreeAndNil(FTaskList);
  FreeAndNil(FPoolList);

  inherited;
end;

function TmnPool.IsExists(vClass: TPoolObjectClass; const vName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  Lock.BeginRead;
  try
    for I := 0 to PoolList.Count-1 do
    begin
      if (PoolList[i].ClassType = vClass) and (PoolList[i].Name = vName) then
      begin
        Result := True;
        Break;
      end;
    end;
  finally
    Lock.EndRead;
  end;
end;

procedure TmnPool.Start;
begin
  if not FStarted then
  begin
    FStarted := True;
  end;
end;

procedure TmnPool.TerminateSet;
begin
  FEvent.SetEvent;
  //FTickEvent.SetEvent;
  //if FCurrent <> nil then FCurrent.FTerminated := True;
end;

procedure TmnPool.SkipClass(vClass: TPoolObjectClass);
var
  PoolObject: TmnPoolObject;
begin
  Lock.BeginRead;
  try
    for PoolObject in PoolList do
    begin
      if (PoolObject.ClassType = vClass) then
        PoolObject.FSkip := True;
    end;

		//waitforcurrent;

    if (FCurrent <> nil) and (FCurrent.ClassType = vClass) then
    begin
      FCurrent.Terminate;
    end;
  finally
    Lock.EndRead;
  end;

  FWaitEvent.WaitFor;
end;

{ TmnRegisteredModules }

procedure TmnRegisteredModules.RegisterModule(const AName, AAlias: string; ServerClass: TmodModuleServerClass; ModuleClass: TmodModuleClass; AsDefault: Boolean);
var
  item: TmnRegisteredModule;
begin
  item := TmnRegisteredModule.Create;
  item.Name := AName;
  item.Alias := AAlias;
  item.ServerClass := ServerClass;
  item.ModuleClass := ModuleClass;
  item.IsDefault := AsDefault;
  Add(Item);
end;

procedure TmnRegisteredModules.CreateModules(AServer: TmodModuleServer);
var
  item: TmnRegisteredModule;
  aModule: TmodModule;
begin
  for item in Self do
  begin
    if (item.ServerClass = nil) or (AServer is item.ServerClass) then
    begin
      aModule := item.ModuleClass.Create(AServer, item.Name, item.Alias);
      if item.IsDefault then
      begin
        aModule.IsDefault := True;
        AServer.Modules.FDefault := aModule;
      end;
    end;
  end;
end;

procedure TmnRegisteredModules.RegisterModule(const AName, AAlias: string; ModuleClass: TmodModuleClass; AsDefault: Boolean);
begin
  RegisterModule(AName, AAlias, nil, ModuleClass, AsDefault);
end;

initialization
finalization
  FreeAndNil(FRegisteredModules);
end.
