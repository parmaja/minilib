unit mnMIME;
{$M+}{$H+}
{$ifdef FPC}{$mode delphi}{$endif}
{**
 *  This file is part of the "Mini Library"
 *
 * @license   modifiedLGPL (modified of http://www.gnu.org/licenses/lgpl.html)
 *            See the file COPYING.MLGPL, included in this distribution,
 * @author    Zaher Dirkey <zaher, zaherdirkey>
 * @author    Belal Hamed <belal, belalhamed@gmail.com>
 *
}
interface

uses
  Classes, SysUtils,
  SyncObjs, mnUtils, mnClasses;

type
  TMIMEFeatures = set of
  (
    Text,
    Binary,
    Document,
    Embed,
    Hidden,
//    Cache, //Cache it, no hits server
//    Immutable, //Cache it forever
    Compressed, //already compressed
    Image,
    Rendered,
    Executable
  );

  TmnMIMEItem = Class(TmnNamedObject)
  public
    Features: TMIMEFeatures;
    ContentType: string;
    Description: string
  end;

  { TmnMIME }

  TmnMIME = class(TmnNamedObjectList<TmnMIMEItem>)
  private
    procedure Register;
  public
    function Add(const Extension, ContentType: string; const Description: string = ''; AFeatures: TMIMEFeatures = []): TmnMIMEItem;
    function FindType(const ContentType: string): TmnMIMEItem;
  end;

//* You can call txt or .txt filename.txt or c:\temp\filename.txt
function DocumentToContentType(const FileOrExtension: string): string; inline;
function ContentTypeOf(const FileOrExtension: string): string;
//* Always return MIME , default is first one
function DocumentToMIME(const FileOrExtension: string): TmnMIMEItem;
function ContentTypeToMIME(const ContentType: string): TmnMIMEItem;

function MIME: TmnMIME; 

implementation

var
  FMIME: TmnMIME = nil;

function MIME: TmnMIME;
begin  
  if FMIME = nil then
  begin
    FMIME := TmnMIME.Create;
    FMIME.Register;
  end;
  Result := FMIME;
end;

function DocumentToMIME(const FileOrExtension: string): TmnMIMEItem;
var
  Ext: string;
begin
  Ext := ExtractFileExt(FileOrExtension);
  if Ext = '' then
    Ext := FileOrExtension
  else if Length(Ext) > 1 then
    Delete(Ext, 1, 1);
  Result := MIME.Find(LowerCase(Ext));
  if Result = nil then
    Result := MIME[0];
end;

function ContentTypeToMIME(const ContentType: string): TmnMIMEItem;
begin
  Result := MIME.FindType(LowerCase(ContentType));
end;

function ContentTypeOf(const FileOrExtension: string): string;
var
  Item: TmnMIMEItem;
begin
  Item := DocumentToMIME(FileOrExtension);
  if Item = nil then
    Result := ''
  else
    Result := Item.ContentType;
end;

function DocumentToContentType(const FileOrExtension: string): string;
begin
  Result := ContentTypeOf(FileOrExtension);
end;

{ TmnMIME }

function TmnMIME.Add(const Extension, ContentType: string; const Description: string; AFeatures: TMIMEFeatures): TmnMIMEItem;
begin
  Result := TmnMIMEItem.Create;
  Result.Name := Extension;
  Result.ContentType := ContentType;
  Result.Description := Description;
  Result.Features := AFeatures;
  inherited Add(Result);
end;

function TmnMIME.FindType(const ContentType: string): TmnMIMEItem;
var
  aItem: TmnMIMEItem;
begin
  for aItem in Self do
  begin
    if aItem.ContentType = ContentType then
      exit(aItem);
  end;
  Result := nil;
end;

procedure TmnMIME.Register;
begin
  Add('', 'application/octet-stream', '', [Binary]);
  Add('aac', 'audio/aac', 'AAC audio file');
  Add('apng', 'image/apng', 'Animated Portable Network Graphics (APNG) image', [Image]);
  Add('arc', 'application/octet-stream', 'Archive document (multiple files embedded)');
  Add('avi', 'video/x-msvideo', 'AVI: Audio Video Interleave');
  Add('azw', 'application/vnd.amazon.ebook', 'Amazon Kindle eBook format');
  Add('bin', 'application/octet-stream', 'Any kind of binary data');
  Add('bmp', 'image/bmp', 'Windows OS/2 Bitmap Graphics', [Image]);
  Add('bz', 'application/x-bzip', 'BZip archive', [Compressed]);
  Add('bz2', 'application/x-bzip2', 'BZip2 archive', [Compressed]);
  Add('css', 'Text/css', 'Cascading Style Sheets (CSS)', [Text]);
  Add('csv', 'Text/csv', 'Comma-separated values (CSV)', [Text]);
  Add('doc', 'application/msword', 'Microsoft Word');
  Add('docx', 'application/vnd.openxmlformats-officedocument.wordprocessingml.document', 'Microsoft Word (OpenXML)', [Compressed]);
  Add('epub', 'application/epub+zip', 'Electronic publication (EPUB)');
  Add('eot', 'application/vnd.ms-fontobject', 'MS Embedded OpenType fonts');
  Add('gif', 'image/gif', 'Graphics Interchange Format (GIF)', [Image]);
  Add('gz', 'application/gzip', 'GZip Compressed Archive', [Compressed]);
  Add('htm',  'Text/html', 'HyperText Markup Language (HTML)', [Text]);
  Add('html', 'Text/html', 'HyperText Markup Language (HTML)', [Text]);
  Add('ico', 'image/x-icon', 'Icon format', [Image]);
  Add('ics', 'Text/calendar', 'iCalendar format');
  Add('jar', 'application/java-archive', 'Java Archive (JAR)', [Compressed]);
  Add('jpeg', 'image/jpeg', 'JPEG images', [Compressed, Image]);
  Add('jpg', 'image/jpeg', 'JPEG images', [Compressed, Image]);
  Add('js', 'Text/javascript', 'JavaScript (ECMAScript)', [Executable, Text]);
  Add('json', 'application/json', 'JSON format', [Text]);
  Add('jsonc', 'application/json', 'JSON format', [Text]);
  Add('json5', 'application/json', 'JSON format', [Text]);
  Add('jsonld', 'application/ld+json', 'JSON-LD format');
  Add('lua', 'application/x-httpd-lua', 'LUA Script file', [Executable]);
  Add('py', 'application/x-httpd-python', 'Python file', [Executable]);
  Add('markdown', 'Text/markdown', 'Markdown document', [Text, Rendered]);
  Add('md', 'Text/markdown', 'Markdown document', [Text, Rendered]);
  Add('mid', 'audio/midi', 'Musical Instrument Digital Interface (MIDI)');
  Add('midi', 'audio/midi', 'Musical Instrument Digital Interface (MIDI)');
  Add('mp3', 'audio/mpeg', 'MP3 audio', [Compressed]);
  Add('mp4', 'video/mp4', 'MP4 video', [Compressed]);
  Add('mpeg', 'video/mpeg', 'MPEG Video', [Compressed]);
  Add('mpkg', 'application/vnd.apple.installer+xml', 'Apple Installer Package', [Compressed]);
  Add('odp', 'application/vnd.oasis.opendocument.presentation', 'OpenDocuemnt presentation document');
  Add('ods', 'application/vnd.oasis.opendocument.spreadsheet', 'OpenDocuemnt spreadsheet document');
  Add('odt', 'application/vnd.oasis.opendocument.Text', 'OpenDocument Text document');
  Add('oga', 'audio/ogg', 'OGG audio');
  Add('ogv', 'video/ogg', 'OGG video');
  Add('ogx', 'application/ogg', 'OGG');
  Add('otf', 'font/otf','OpenType font');
  Add('png', 'image/png', 'Portable Network Graphics', [Compressed, Image]);
  Add('pdf', 'application/pdf', 'Adobe Portable Document Format (PDF)', [Document, Embed]);
  Add('ppt', 'application/vnd.ms-powerpoint', 'Microsoft PowerPoint');
  Add('rar', 'application/x-rar-compressed', 'RAR archive', [Binary, Compressed]);
  Add('rtf', 'application/rtf', 'Rich Text Format (RTF)');
  Add('sh', 'application/x-sh', 'Bourne shell script', [Executable]);
  Add('svg', 'image/svg+xml', 'Scalable Vector Graphics (SVG)', [Image]);
  Add('svgz', 'image/svg+xml', 'Compressed Scalable Vector Graphics (SVGZ)', [Image, Compressed]);
  Add('swf', 'application/x-shockwave-flash', 'Small web format (SWF) or Adobe Flash document');
  Add('tar', 'application/x-tar', 'Tape Archive (TAR)', [Compressed]);
  Add('tif', 'image/tiff', 'Tagged Image File Format (TIFF)', [Image]);
  Add('tiff', 'image/tiff', 'Tagged Image File Format (TIFF)', [Image]);
  Add('ttf', 'font/ttf', 'TrueType Font');
  Add('txt', 'text/plain', 'Text', [Text]);
  Add('vsd', 'application/vnd.visio', 'Microsft Visio');
  Add('wav', 'audio/x-wav', 'Waveform Audio Format');
  Add('weba', 'audio/webm', 'WEBM audio', [Compressed]);
  Add('webm', 'video/webm', 'WEBM video', [Compressed]);
  Add('webp', 'image/webp', 'WEBP image', [Compressed]);
  Add('woff', 'font/woff', 'Web Open Font Format (WOFF)', [Compressed]);
  Add('woff2', 'font/woff2', 'Web Open Font Format (WOFF)', [Compressed]);
  Add('xhtml', 'application/xhtml+xml', 'XHTML');
  Add('xls', 'application/vnd.ms-excel', 'Microsoft Excel');
  Add('xlsx', 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet', 'Microsoft Excel (OpenXML)', [Compressed]);
  Add('xml', 'application/xml', 'XML', [Text]);
  Add('xul', 'application/vnd.mozilla.xul+xml', 'XUL');
  Add('zip', 'application/zip', 'ZIP archive', [Binary, Compressed]);
  Add('3gp', 'video/3gpp', '3GPP audio/video container');
  Add('3g2', 'video/3gpp2', '3GPP2 audio/video container');
  Add('7z', 'application/x-7z-compressed', '7-zip archive', [Binary, Compressed]);
  Add('php', 'application/x-httpd-php', 'PHP Script file', [Executable]);
end;

initialization
  MIME; //Init it
finalization
  FreeAndNil(FMIME);
end.
