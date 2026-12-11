program dbgpserver_demo;

{$mode objfpc}{$H+}

{**
 * dbgpserver_demo - a minimal, headless DBGp listener for the minilib socket stack.
 *
 * @license   modifiedLGPL (modified of http://www.gnu.org/licenses/lgpl.html)
 *            See the file COPYING.MLGPL, included in this distribution.
 * @author    Zaher Dirkey <zaher at parmaja dot com>
 * @ref       http://xdebug.org/docs-dbgp.php
 *
 * Purpose
 * -------
 * Verify that a DBGp *debuggee* (Tyro's embedded Lua, via miniLua/LuaDebugger.pas)
 * can connect to a minilib TmnListener, exchange the DBGp init handshake and be
 * driven with a command - using the very same mnServers/mnConnections/mnStreams
 * stack that miniEdit's real DBGp listener (miniEdit source/lib/dbgpServers.pas)
 * runs on. The class layout below mirrors that listener's
 * DoCreateListener / DoCreateConnection pattern, reduced to a console program.
 *
 * What it does with one connection
 * --------------------------------
 *   1. reads the debuggee's init packet - two NULL-terminated chunks, the XML
 *      declaration and the <init .../> element - and logs its fileuri/idekey;
 *   2. sends a "step_over" command (a single NULL-terminated chunk) and reads the
 *      debuggee's two-chunk <response .../>, proving the round trip;
 *   3. sends "detach" so the debuggee shuts down cleanly.
 *
 * Wire encoding
 * -------------
 * In objfpc mode `string` is AnsiString, so TStreamHelper.WriteString emits
 * one byte per character - the raw ANSI/UTF-8 bytes a DBGp debuggee expects.
 *
 * Build (from this directory)
 * ---------------------------
 *   build.bat
 * or, by hand (adjust the unit paths to your minilib checkout):
 *   fpc -MobjFPC dbgpserver_demo.lpr -FE. -FUunits\x86_64-win64 ^
 *       -FU..\..\..\lib\units\x86_64-win64
 *
 * Usage
 * -----
 *   dbgpserver_demo [port] [address]
 *     port     TCP port to listen on (default 9000, the DBGp standard port)
 *     address  bind address         (default 127.0.0.1)
 *
 * The listener keeps accepting connections after each session; Ctrl+C stops it.
 *}

uses
  SysUtils, Classes, mnSockets, mnStreams, mnConnections, mnServers;

{ Log to stdout, flushed so output survives a kill of the process. }
procedure Log(const S: string);
begin
  WriteLn(FormatDateTime('hh:nn:ss', Now) + '  ' + S);
  Flush(Output);
end;

{ Pull a single attribute value out of an XML element (no parser needed here). }
function GetAttr(const S, Attr: string): string;
var
  P, Q: Integer;
begin
  Result := '';
  P := Pos(Attr + '="', S);
  if P > 0 then
  begin
    P := P + Length(Attr) + 2;
    Q := Pos('"', Copy(S, P, MaxInt));
    if Q > 0 then
      Result := Copy(S, P, Q - 1);
  end;
end;

type
  { One debuggee connection: performs the DBGp handshake and a short session. }
  TDbgpDemoConnection = class(TmnServerConnection)
  private
    FTxn: Integer;
    function ReadChunk(out S: string): Boolean;
    function ReadResponse(out Root: string): Boolean;
    procedure SendChunk(const S: string);
    function SendAndRead(const Cmd: string; out Root: string): Boolean;
  protected
    procedure Prepare; override;
    procedure Process; override;
    procedure Unprepare; override;
  end;

  { Creates TDbgpDemoConnection instances. }
  TDbgpDemoListener = class(TmnListener)
  protected
    function DoCreateConnection(vStream: TmnConnectionStream): TmnConnection; override;
  end;

  { Routes minilib's internal logging to stdout and creates the listener. }
  TDbgpDemoServer = class(TmnServer)
  protected
    procedure DoLog(const S: string); override;
    function DoCreateListener: TmnListener; override;
  end;

{ TDbgpDemoConnection }

function TDbgpDemoConnection.ReadChunk(out S: string): Boolean;
var
  Matched: Boolean;
begin
  { Read one NULL-terminated chunk; ExcludeMatch keeps the #0 out of S. }
  Result := Stream.ReadUntil(#0, True, S, Matched);
  if not Result then
    S := '';
end;

function TDbgpDemoConnection.ReadResponse(out Root: string): Boolean;
var
  Decl: string;
begin
  { A response is two NULL-terminated chunks: the XML declaration, then the
    root element - exactly what miniEdit's TdbgpAction.ReadRespond expects. }
  Result := ReadChunk(Decl);
  if Result then
    Result := ReadChunk(Root);
  if not Result then
    Root := '';
end;

procedure TDbgpDemoConnection.SendChunk(const S: string);
begin
  { A command is a single NULL-terminated chunk; WriteString emits ANSI bytes. }
  Stream.WriteString(S + #0);
end;

function TDbgpDemoConnection.SendAndRead(const Cmd: string; out Root: string): Boolean;
begin
  Inc(FTxn);
  Log('-> ' + Cmd + ' -i ' + IntToStr(FTxn));
  SendChunk(Cmd + ' -i ' + IntToStr(FTxn));
  Result := ReadResponse(Root);
  if not Result then
    Log('   <= (no response / disconnected)');
end;

procedure TDbgpDemoConnection.Prepare;
var
  Decl, Init, Resp: string;
begin
  inherited;
  FTxn := 0;
  Stream.ReadTimeout := 10000;

  { --- the debuggee's init packet: XML declaration + <init .../> --- }
  if not ReadChunk(Decl) then
    Exit;
  if not ReadChunk(Init) then
    Exit;
  Log('init: ' + Init);
  Log('  fileuri: ' + GetAttr(Init, 'fileuri'));
  Log('  idekey:  ' + GetAttr(Init, 'idekey'));

  { Give the debuggee a moment to enter its initial pause and start reading. }
  Sleep(300);

  { --- a short session: one step, then detach so the debuggee exits cleanly --- }
  if SendAndRead('step_over', Resp) then
    Log('   <= ' + Resp);
  if SendAndRead('detach', Resp) then
    Log('   <= ' + Resp);
  Log('session complete');
end;

procedure TDbgpDemoConnection.Process;
var
  Resp: string;
begin
  inherited;
  { The session exchange already ran in Prepare; just block on reads so the
    Process loop does not spin. When the debuggee detaches and closes, the
    stream ends, ReadChunk returns false and Connected goes false, ending the
    connection loop. }
  ReadChunk(Resp);
end;

procedure TDbgpDemoConnection.Unprepare;
begin
  Log('connection closed');
  inherited;
end;

{ TDbgpDemoListener }

function TDbgpDemoListener.DoCreateConnection(vStream: TmnConnectionStream): TmnConnection;
begin
  Result := TDbgpDemoConnection.Create(Self, vStream);
end;

{ TDbgpDemoServer }

procedure TDbgpDemoServer.DoLog(const S: string);
begin
  Log(S);
end;

function TDbgpDemoServer.DoCreateListener: TmnListener;
begin
  Result := TDbgpDemoListener.Create;
end;

{--------------------------- program main ---------------------------}
var
  Server: TDbgpDemoServer;
  Port, Addr: string;
begin
  Port := '9000';
  Addr := '127.0.0.1';
  if ParamCount >= 1 then
    Port := ParamStr(1);
  if ParamCount >= 2 then
    Addr := ParamStr(2);

  Server := TDbgpDemoServer.Create;
  try
    Server.Name := 'dbgp-demo';
    Server.Bind := Addr;
    Server.Port := Port;
    Server.ReuseAddress := True;
    Log('dbgp demo listener starting on ' + Addr + ':' + Port);
    Server.Start(True);
    Log('listening - waiting for a DBGp debuggee to connect (Ctrl+C to stop)');
    { Keep the process alive; the listener thread serves connections on its own. }
    while True do
      Sleep(1000);
  finally
    Server.Free;
  end;
end.
