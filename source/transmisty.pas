unit transmisty;

{  Copyright (C) 2017-2025 David Bannon

    License:
    This code is licensed under MIT License, see the file License.txt
    or https://spdx.org/licenses/MIT.html  SPDX short identifier: MIT

  ------------------

  A unit that does the file transfer side of Sync operation to the Misty Web Service
  HISTORY
  2025-06-23  First working version.
  2025-05-28  Added code to get mDNS as, apparently, FPC resolver does not do so.


      ========= Process (eg one locally edited note to upload) ===========

    0. Proposed - asks server to lock this IP
    1. -ng makes contact with server and offers credentials, getsback same page you
       see if connecting with a browser.
       SetTransport speaks to server (with credentials). If successful, it speaks
       again, with /LOCKSESSION. If it is successful (ie gets 200 back) all good.
       If it gets 503 Service Unavailable back, SetTransport will return SyncNotJustNow
       indicating retry in a few seconds. (SyncGUI can handle this, not auto yet.)

    2. -ng asks for a copy of the manifest. Server sends it back.
       ReadRemoteManifest() downoads remote manifest
       Its called by TestTransport

    3. -ng decides what needs to be done using Tomboy sync rules.
    4. -ng sends the server a new copy of manifest.
    5. -ng sends updated note, server increments revision number and saves note.
    6. Proposed - asks server to release lock.
    if there are no changed notes at either end, only steps 1,2 and 3 happen.
}

{$mode objfpc}{$H+}
{$WARN 5024 off : Parameter "$1" not used}
interface

uses
    Classes, SysUtils, trans, SyncUtils, tb_utils, process,
    ResourceStr    // we share resources with GithubSync
    {$ifdef LINUX}, cnetdb{$endif};
type

  { TMistySync }

  TMistySync = Class(TTomboyTrans)
    private
        DownloaderResponseCode : integer;          // set after every call to Downloader()
                    // This is the downloader, pass a URL such as -
                    // For a note download, http://localhost:8080/DOWNLOAD/26D6EDFD-B518-472A-985B-AEF0B266D00F.note
                    // For the manifest, http://localhost:8080/DOWNLOAD/MANIFEST
                    // Ret false if something went wrong, sets ErrorString
        function Downloader(URL: string; out SomeString: String;
            const ConType: TContentType; const Header: string = ''): boolean;

                    // A version of DownLoader that retries
        function DownloaderSafe(URL: string; out SomeString: String; const ConType: TContentType;
                                const Header: string = ''): boolean;
                    // Pre resolve the URL, better to fail, if we must, earlier on. Returns
                    // a URL containing IP address rather than hostname. Handles mDNS by calling
                    // AskGetEnt(). Sets ErrorString if it cannot resolve.
        function PreResolve(URL: string): string;
                    // Used only if DNS cannot help, seems reliable with mDNS, IPv4 only.
                    // Ents are slow to move but very knowledgeable.
        {$ifdef LINUX}
        function AskGetEnt(HostName: string; out IPAdd: string): boolean;
        {$endif}
                    // Private - Downloads the remote server Manifest for synced note details. It gets ID, RevNo
                    // and the LastChangeDate. Returns False if error OR manifest does not exist (ie new repo)
        function ReadRemoteManifest: boolean;
        procedure SaveString(InString, OutFilePath: string);
                    // Will be used to upload a note or a manifest file to the server, in both cases, XML
                    // eg UpLoader(RemoteAddress, NotesDir + 'B4E48D4F-061D-420E-AC5C-6C81B1812094.note')
                    // Returns False and ErrorString wil be set if something goes wrong
        function Uploader(const URL, FFName: string): boolean;

    public

        HeaderOut : string;     // A very ugly way to get header back from Downloader, do better !
        //RemoteDir : string; // where the remote filesync repo lives.

        RMetaData : TNoteInfoList;   // only present in TransMisty, need to allow TestTransport to call ReadRemoteManifest()

        procedure ReleaseLock();

        // ------ I n h e r i t e d   M e t h o d s  ------

                    // Misty, public inherited. Establish we can talk to Server unathenticated, start by testing
                    // that we can resolve the hostname in the URL. If good put the IP it to URL. Then check
                    // we can dowload server's default page, no interest in content, just result code.
                    // Might return one of SyncReady, SyncOpenSSLError, SyncNetworkError, SyncDNSError. SyncDNSError.
                    // Working server will return a human readable error page and code 200 if no command given. }
        function SetTransport(): TSyncAvailable; override;
                    // Misty, public inherited.
        function TestTransport(const WriteNewServerID : boolean = False) : TSyncAvailable; override;
                    // Just a stub, we get this data in TestTransport()
        function GetRemoteNotes(const NoteMeta : TNoteInfoList; const GetLCD : boolean) : boolean; override;
                    // Misty, public inherited.  For each note, create backup and then
                    // download frm server, put into note directory.
        function DownloadNotes(const DownLoads : TNoteInfoList) : boolean; override;
                    // Misty, public inherited.
        function DeleteNote(const ID : string; const ExistRev : integer) : boolean; override;
                    // Misty, public inherited.
        function UploadNotes(const Uploads : TStringList) : boolean; override;
                    // Misty, public inherited.
        function DoRemoteManifest(const RemoteManifest : string; MetaData : TNoteInfoList = nil) : boolean; override;
                    // Misty, public inherited.
        function DownLoadNote(const ID : string; const RevNo : Integer) : string; Override;
        // function SetRemoteRepo(ManFile : string = '') : boolean; override;
                    // Misty, public inherited.
        constructor Create(PP : TProgressProcedure = nil);
  end;


implementation

uses laz2_DOM, laz2_XMLRead, LazFileUtils, FileUtil, LazLogger, fphttpclient,
    ssockets, sockets, fpopenssl, resolve ;

{ TMistySync }


// ===================== P r i v a t e    M e t h o d s ========================

const MaxNetTries = 3;
      TempDir='Temp/';  // usually off NotesDir, a dir to save temp downloaded files to.


// ToDo : some of following have much in common with githubsync, merge ?

function TMistySync.DownloaderSafe(URL : string; out SomeString : String; const ConType : TContentType; const Header : string = '') : boolean;
var Cnt : integer = 0;
begin
    // DownloaderSafe();
    repeat
        Result := Downloader(URL, SomeString, ConType, Header);
        if Result then break;

        sleep(100*Cnt*Cnt*Cnt);        // 0, 100, 800, 2700, 6400
        if ProgressProcedure <> nil then
            ProgressProcedure('Download problem retrying ' + inttostr(cnt));
        inc(Cnt);
        DebugLn(#10'TMistySync.DownloaderSafe - NOTICE retry no.' + Cnt.tostring + ' download failed ' + URL);
    until cnt = MaxNetTries;
    if not result then
        DebugLn('TMistySync.DownloaderSafe - ERROR - download failed ! ' + ErrorString);
        // ToDo : This should raise an exception.
end;

{$ifdef LINUX}    // ToDo : this should be removed. PreResolve() does not use it anymore because gethostname() resolves .local
function TMistySync.AskGetEnt(HostName : string; out IPAdd : string) : boolean;
var
    AProcess: TProcess;
    AList : Tstringlist = nil;
begin
    result := false;
    AProcess := TProcess.Create(nil);          // Ents are slow but very knowledgable, powerful when provoked.
    AProcess.Executable:= 'getent';            // getent does a better job of resolving mDNS or .local addresses.
    AProcess.Parameters.Add('hosts');
    AProcess.Parameters.Add(HostName);
    AProcess.Options := AProcess.Options + [poWaitOnExit, poUsePipes];
    try
        AProcess.Execute;
        if AProcess.ExitStatus = 0 then begin
            AList := TStringList.Create;
            AList.LoadFromStream(AProcess.Output);
            if AList.Count > 0 then begin
                IPAdd  := AList[0].Substring(0, pos(' ', AList[0]) -1 );
                Result := True;
            end;
        end;
    finally
        if AList <> nil then AList.Free;
        AProcess.Free;
    end;
end;
{$endif}

function TMistySync.PreResolve(URL : string) : string;         // ToDo : untested on Windows and Mac
var
      i, j : integer;
      h_addr: in_addr;
      S : string;
      {$ifdef LINUX}
      host : PHostEnt;
      {$else}           // ie Windows
      Resolv: THostResolver;
      {$endif}
      function LooksLikeIP(IP : string) : boolean;       // if true, user has supplied a numeric IPv4 address
      var
            i : integer;
            dCount : integer = 0;
      begin
           for i := 1 to length(IP) do begin
               if not (IP[i] in ['0'..'9', '.']) then exit(false);
               if IP[i] = '.' then inc(dCount);
               if DebugMode then DebugLn('PreResolve.LooksLikeIP char #' + IP[i] + ' looks OK')
           end;
           if DebugMode then DebugLn('PreResolve.LooksLikeIP URL has ' + inttostr(dCount) + ' dots');
           result := (dCount = 3);
      end;

begin
      // here we assume that the host name starts after :// and finishes just before the first ':' or '/'
      i := URL.IndexOf('://', 0);
      if i = -1 then begin
          i := 0;
          Result := '';
      end else begin
          inc(i, 3);
          Result := URL.Substring(0, i);      // ie http://  and i points to start of name
      end;
      j := URL.IndexOf(':', i);
      if j = -1 then
        j := URL.IndexOf('/', i);
      if j = -1 then j := length(URL);        // J marks end of name
      S := URL.Substring(i, j-i);
      {$ifdef LINUX}
      host := gethostbyname(pansichar(s));
      if not assigned(host) then begin
          Result := URL;            // for reporting, we assume cannot continue
          ErrorString := 'Failed to resolve Sync Server Address ' + URL;
      end else begin
          h_addr.s_addr:= pcardinal(host^.h_addr_list[0])^;
          Result := Result + NetAddrToStr(h_addr) + URL.Substring(j, 999);
      end;
      {$else !Linux}     // ie windows, macOS
      Resolv := ThostResolver.Create(nil);
      if Resolv.NameLookup(S) then                                              // good for windows in DNS and mDNS, only DNS on MacOS
            Result := Result + Resolv.AddressAsString + URL.Substring(j, 999)
      else begin
          // MacOS cannot resolve .local addresses, neither does Linux, but fixed above
          // Above takes about 5 second (on a fail on my Linux box)
          Result := URL;            // for reporting, we assume cannot continue
          ErrorString := 'Failed to resolve Sync Server Address ' + URL;
          // REALLY Ugly workaround until I fnd out how to resolve mDNS on macOS, will accept IPv4 numbers
          if LooksLikeIP(Resolv.AddressAsString) then                           // leave it alone, maybe do this further up ?
                ErrorString := '';                                              // cancel the error
      end;
      Resolv.free;
      if DebugMode then DebugLn('PreResolve is returning ErrorString=[' + ErrorString + ']');
      {$endif UNIX}
end;

(*
function TMistySync.PreResolve(URL : string) : string;     // ToDo : remove this.
var
      i, j, k : integer;
      Resolv: THostResolver;
      IsAdd : boolean = false;
begin

      // here we assume that the host name starts after :// and finishes just before the first ':' or '/'
      i := URL.IndexOf('://', 0);
      if i = -1 then begin
          i := 0;
          Result := '';
      end else begin
          inc(i, 3);
          Result := URL.Substring(0, i);
      end;
      j := URL.IndexOf(':', i);
      if j = -1 then
        j := URL.IndexOf('/', i);
      if j = -1 then j := length(URL);
      for k := i to j-1 do
            if not (URL[k+1] in ['.', '0'..'9']) then
              IsAdd := True;
      if not IsAdd then exit(URL);      // already resolved IP
      writeln('Resolve Start  ', DateTimeToStr(now()));
      Resolv := ThostResolver.Create(nil);
      if Resolv.NameLookup(URL.Substring(i, j-i)) then
            Result := Result + Resolv.AddressAsString + URL.Substring(j, 999)
      else begin
          // Above takes about 5 second (on a fail ?)
          writeln('Resolve Done  ', DateTimeToStr(now()));
          {$ifdef LINUX}
          if AskGetEnt(URL.Substring(i, j-i), Result) then                      // try to resolve mDNS too
              Result := URL.Substring(0, i) + Result + URL.Substring(j, 999)
          else begin  {$endif}
              Result := URL;            // for reporting, we assume cannot continue
              ErrorString := 'Failed to resolve Sync Server Address ' + URL;
          {$ifdef Linux}end; {$endif}
      end;
       writeln('PreResolve Done  ', DateTimeToStr(now()));
      Resolv.free;
end;    *)

function TMistySync.Downloader(    URL : string; out SomeString : String; const ConType : TContentType; const Header : string = '') : boolean;
var
    Client: TFPHTTPClient;
begin
    // Note that here, Misty, we check resolve, replace hostname with IP before we get here, see SetTransport
    if DebugMode then debugln('TMistySync.Downloader URL is ' + URL);
    //InitSSLInterface;
    // curl -i -u $GH_USER https://api.github.com/repos/davidbannon/libappindicator3/contents/README.note
    Client := TFPHttpClient.Create(nil);
    Client.UserName := UserName;                    // if given a username and password, generates a Authentication header
 //   Client.UserName := 'tomboy-ng';
 //   client.Password := 'SomePassword';
    Client.Password := Password;                    //  UserName and Passwrd are inheriated from Trans. Filled in by Sync
    Client.AddHeader('User-Agent','Mozilla/5.0 (compatible; fpweb)');
    case ConType of
        ctXML :  Client.AddHeader('Content-Type','application/xml; charset=UTF-8');
        ctText : Client.AddHeader('Content-Type','application/text; charset=UTF-8');
        ctJSON : Client.AddHeader('Content-Type','application/json; charset=UTF-8');
        ctHTML : Client.AddHeader('Content-Type','application/HTML; charset=UTF-8');
    end;
    Client.AllowRedirect := true;
    Client.ConnectTimeout := 8000;      // mS ?  was 3000, I find initial response from github very slow ....
    Client.IOTimeout := 4000;           // mS ? was 0
    SomeString := '';
    try
        try                                  // it appears that this fails if resolution depends on mDNS, ie *.local ??
            SomeString := Client.Get(URL);
            DownloaderResponseCode := Client.ResponseStatusCode;
            // SayDebugSafe('TMistySync.Downloader Code:' + inttostr(Client.ResponseStatusCode) + ' - ' + SomeString);
        except
            on E: EHTTPClient do begin                                          // eg, File Not Found, we have asked for an unavailable file
                DownloaderResponseCode := Client.ResponseStatusCode;
                if Client.ResponseStatusCode = 201 then                         // 201 = lock created, good answer.
                    exit(True);
                ErrorString := 'TMistySync.Downloader - EHTTPClient Error ' + E.Message
                    + ' ResultCode ' + inttostr(Client.ResponseStatusCode);
                exit(SayDebugSafe(ErrorString));
            end;
            on E: ESocketError do begin
                ErrorString := 'TMistySync.Downloader - SocketError ' + E.Message     // eg failed dns, timeout etc
                    + ' ResultCode ' + inttostr(Client.ResponseStatusCode);
                SomeString := 'Fatal, is server available ?';
                DownloaderResponseCode := Client.ResponseStatusCode;
                exit(SayDebugSafe(ErrorString));
                end;
            on E: EInOutError do begin
                ErrorString := 'TMistySync Downloader - InOutError ' + E.Message;
                // might generate "TGithubSync Downloader - InOutError Could not initialize OpenSSL library"
                SomeString := 'Failed to initialise OpenSSL';           // is error message translated ?
                DownloaderResponseCode := Client.ResponseStatusCode;
                exit(SayDebugSafe(ErrorString));
                end;
            on E: ESSL do begin
                ErrorString := 'TMistySync.Downloader - SSLError ' + E.Message;         // eg openssl problem, maybe FPC cannot work with libopenssl
                SomeString := 'Failed to work with OpenSSL';
                DownloaderResponseCode := Client.ResponseStatusCode;
                exit(SayDebugSafe(ErrorString));
                end;
            on E: Exception do begin
                DownloaderResponseCode := Client.ResponseStatusCode;

                ErrorString := 'TMistySync.Downloader Unexpected Exception ' + E.Message + ' downloading ' + URL;
                ErrorString := ErrorString + ' HTTPS error no ' + inttostr(Client.ResponseStatusCode);
                exit(SayDebugSafe(ErrorString));
                end;
        end;
        DownloaderResponseCode := Client.ResponseStatusCode;
        Result := Client.ResponseStatusCode in [200,201];           // eg 201 if we have a LOCKSESSION, 503 if not, normal 200
        // My version of this in GitHubSync then did some processing of Client.ResponseHeaders, apparently not necessary here.
    finally
        Client.Free;
    end;
end;


function TMistySync.Uploader(const URL, FFName: string): boolean;
var
    Client: TFPHttpClient;
    Response : TStringStream;
begin
    Result := false;
    if DebugMode then debugln('TMistySync.UpLoader - Posting ', FFName, ' to ' + URL);
    Client := TFPHttpClient.Create(nil);
    Client.UserName := UserName;                    // if given a username and password, generates a Authentication header
    Client.Password := Password;                    // UserName and Password are inheriated from Trans. Filled in by Sync
    try
        try
            Client.AddHeader('User-Agent','Mozilla/5.0 (compatible; fpweb)');
            Response := TStringStream.Create(nil);
            Client.FileFormPost(URL, 'myfield', FFName, Response);      // ToDo : use field name for extra check ?
            case Client.ResponseStatusCode of
                200 : result := true;
                422 : ErrorString := 'TMistySync.Uploader - failed to save note on server';
                else ErrorString := 'TMistySync.Uploader - unknown error uploading note, ' + inttostr(Client.ResponseStatusCode);
            end;
            if (Client.ResponseStatusCode <> 200) and (Client.ResponseStatusCode <> 422) then
                debugln(ErrorString);

        except on E:Exception do begin                    // I have no idea what might happen here ?
                ErrorString := 'TMistySync.Uploader - unexpected Exception : ' + E.Message;
                debugln(ErrorString);
                exit(SayDebugSafe(ErrorString));
            end;
        end;
    finally
        Response.Free;
        Client.Free;
    end;
end;

procedure TMistySync.ReleaseLock();
var SomeString : string;
begin
    // Call downloader with /RELEASELOCK hoping for a 200 result. Anything else is
    // perhaps, an unmanagable error.  Must come from same IP as lock call did.
    if not Downloader(RemoteAddress + 'RELEASELOCK', SomeString, ctXML) then begin
        ErrorString := 'ERROR, failed to release Sync Server Lock';
        debugln(ErrorString);
    end;
end;

// =================== I n h e r i t e d   M e t h o d s  ======================
// -----------------------------------------------------------------------------

function AppendSlash(const URL : string) : string;
begin
    if URL.endswith('/') then
         Result := URL
    else Result := URL + '/';
end;

function TMistySync.SetTransport(): TSyncAvailable;
var SomeString : string;
begin
   if DebugMode then DebugLn('TMistySync.SetTransport RemoteAddress = ' + RemoteAddress + ' hello mum');
   RemoteAddress := PreResolve(AppendSlash(RemoteAddress));  // occsionally, initial failure mDNS
   if DebugMode then DebugLn('TMistySync.SetTransport Resolved RemoteAddress = ' + RemoteAddress);
   if ErrorString <> '' then begin
        sleep(200);                                                             // give it 200mS
        DebugLn('TMistySync.SetTransport temp failure to resolve '
                + AppendSlash(RemoteAddress) + ' - ' + ErrorString);
        ErrorString := '';
        RemoteAddress := PreResolve(AppendSlash(RemoteAddress));                // try again, might work second time
   end;
   if ErrorString <> '' then begin
        DebugLn('SetTransport 2nd try FAILED to resolve address ', RemoteAddress);
        Debugln('SetTransport ErrorString=[' + ErrorString + ']');
        exit(SyncDNSError);                                                     // we failed to resolve the hostname
   end;
   if Downloader(RemoteAddress,  SomeString, ctHTML) then    // all we care about is the 200 status Downloader found
        Result := SyncReady
   else Result := SyncNetworkError;

   if Result = SyncNetworkError then exit;

   if not (Downloader(RemoteAddress + 'LOCKSESSION', SomeString, ctXML)  and (DownloaderResponseCode = 201)) then
        Result := SyncNotJustNow;

   // debugln('TMistySync.SetTransport DownloaderResponseCode is ' + inttostr(DownloaderResponseCode));


// following are some tests used during development, clean it out !

(* if Downloader('http://localhost:8080/DOWNLOAD/26D6EDFD-B518-472A-985B-AEF0B266D00F.note',  SomeString, ctXML) then
        writeln('TMistySync.SetTransport() A Note [' + SomeString + ']');   *)

(*    if not Uploader(RemoteAddress, NotesDir + 'B4E48D4F-061D-420E-AC5C-6C81B1812094.note')
    then begin
         writeln('TMistySync.SetTransport() client ERROR testing UpLoader - ' + ErrorString);
         exit(SyncNetworkError);
     end else writeln('TMistySync.SetTransport() Seemed to work - ' + ErrorString);  *)

(*      writeln('TMistySync.SetTransport() now going to do download');
    if Downloader('http://localhost:8080/DOWNLOAD/B4E48D4F-061D-420E-AC5C-6C81B1812094.note',  SomeString, ctXML) then
        writeln('TMistySync.SetTransport() A Note [' + SomeString + ']') else
     writeln('TMistySync.SetTransport() failed to download note - ' + ErrorString);    *)
end;


function TMistySync.TestTransport(const WriteNewServerID : boolean = False): TSyncAvailable;
var
    GUID : TGUID;
    ManExists : boolean; // for readability of code only
begin
    // TestTransport();
    if ANewRepo then begin
        CreateGUID(GUID);
        ServerID := copy(GUIDToString(GUID), 2, 36);      // it arrives here wrapped in {}
        RemoteServerRev := -1;
        if DebugMode then writeln('TMistySync.TestTransport - intending to make new repo');
        exit(SyncReady);
    end;
    ManExists :=  ReadRemoteManifest();
    if (pos('404', ErrorString) > 0) then
        ErrorString := 'Remote dir does not contain a manifest ' + RemoteAddress;  // not always an error !

    if (pos('401', ErrorString) > 0) then begin
        ErrorString := 'Invalid Password : ' + ErrorString;
        exit(SyncCredentialError);
    end;
    if not ManExists then exit(SyncNoRemoteRepo);
    if 36 <> length(ServerID) then begin
        ErrorString := 'Invalid ServerID';
        exit(SyncXMLError);
    end;
    Result := SyncReady;
    if DebugMode then begin
        debugln('TMistySync.TestTransport ServerID  ', ServerID);
        debugln('TMistySync.TestTransport Revision  ', inttostr(RMetaData.LastRev));
        debugln('TMistySync.TestTransport RMetaData ', inttostr(RMetaData.Count));
    end;
end;

function TMistySync.GetRemoteNotes(const NoteMeta : TNoteInfoList; const GetLCD : boolean) : boolean;
begin
    result := True;           // Just a stub, we get this data in TestTransport()
end;

function TMistySync.ReadRemoteManifest(): boolean;
var
    ManifestSt : string;
    Doc : TXMLDocument;
    NodeList : TDOMNodeList;
    Node : TDOMNode;
    NoteInfo : PNoteInfo;
    j : integer;
    ManifestStream : TStringStream;
begin
    if DebugMode then debugln('TMistySync.ReadRemoteManifest RMetaData c=' + RMetaData.Count.ToString);
    RMetaData.Clear;
 //   if RMetaData <> Nil then FreeAndNil(RMetaData);         // RMetaData is a copy, placed here during initialisation, of Sync's ReoteMetaData
 //   RMetaData := TNoteInfoList.Create;
    Result := true;
    if not Downloader(RemoteAddress + 'MANIFEST', ManifestSt, ctXML) then exit(False);       // Manifest not there, probably new repo ?
    try
    	try
    		ManifestStream := TStringStream.create(ManifestSt);
            ReadXMLFile(Doc, ManifestStream);
            // 2nd line of server looks like this <sync revision="498" server-id="C20866A3-9D6D-415C-964A-2485E031D1A4">
            ServerID := Doc.DocumentElement.GetAttribute('server-id');
            RemoteServerRev := strtoint(Doc.DocumentElement.GetAttribute('revision'));
            RMetaData.ServerID := ServerID;
            RMetaData.LastRev := RemoteServerRev;
    		NodeList := Doc.DocumentElement.ChildNodes;
    		if assigned(NodeList) then begin
        		for j := 0 to NodeList.Count-1 do begin
                    new(NoteInfo);
                    NoteInfo^.ForceUpload := false;
                    NoteInfo^.Action:=SyUnset;
                    Node := NodeList.Item[j].Attributes.GetNamedItem('id');
                    NoteInfo^.ID := Node.NodeValue;									// ID does not contain '.note';
					Node := NodeList.Item[j].Attributes.GetNamedItem('rev');
                    NoteInfo^.Rev := strtoint(Node.NodeValue);                      // what happens if its empty ?
                    Node := NodeList.Item[j].Attributes.GetNamedItem('last-change-date');
                    // if assigned(node) then                                   // We can assume all manifest entries do have a LCD here.
                    NoteInfo^.LastChange:=Node.NodeValue;
                    //if NoteInfo^.LastChange <> '' then
                    //    NoteInfo^.LastChangeGMT := TB_GetGMTFromStr(NoteInfo^.LastChange);
                    RMetaData.Add(NoteInfo);
                end;
		    end;
        except
            on E: EAccessViolation do begin
                Result := false;	// probably means we did not find an expected attribute
                ErrorString := 'Remote Manifest Error ' + E.Message;
            end;
            on E: EConvertError do begin
                ErrorString := 'Remote Manifest Error ' + E.Message;
                Result := false;	// probably means we did not find an expected attribute
            end;
	    end;
	finally
        Doc.Free;
        ManifestStream.Free;
	end;
    if Result = True then begin
    	if debugmode then Debugln('TMistySync.ReadRemoteManifest - read OK');
    end else begin
        DebugLn('TMistySync.ReadRemoteManifest - We failed to read the remote manifest file ', RemoteAddress + 'manifest.xml');
        debugln(ErrorString);
    end;
end;

procedure TMistySync.SaveString(InString, OutFilePath: string);
var
    F: TextFile;
begin
    AssignFile(F, OutFilePath);           // ToDo : some error checking please.
    try
        ReWrite(F);
        Write(F, InString);
    finally
      CloseFile(F);
    end;
end;

function TMistySync.DownloadNotes(const DownLoads: TNoteInfoList): boolean;
var
    I : integer;
    DLCount : integer = 0;
    NoteString : string;
    DownCount : integer = 0;
begin
    if ProgressProcedure <> nil then progressProcedure(rsDownloadNotes);
    if not DirectoryExists(NotesDir + 'Backup') then
        if not ForceDirectory(NotesDir + 'Backup') then begin
            ErrorString := 'Failed to create Backup directory.';
            exit(False);
        end;
    ErrorString := '';
    for I := 0 to DownLoads.Count-1 do begin
        if DownLoads.Items[I]^.Action = SyDownLoad then begin
            inc(DLCount);
            if (DLCount mod 5 = 0) and (ProgressProcedure <> nil) then
                ProgressProcedure(rsDownLoaded + ' ' + inttostr(DLCount) + ' notes');
            if FileExists(NotesDir + Downloads.Items[I]^.ID + '.note') then
                // First make a Backup copy
                if not CopyFile(NotesDir + Downloads.Items[I]^.ID + '.note',
                        NotesDir + 'Backup' + PathDelim + Downloads.Items[I]^.ID + '.note') then begin
                    ErrorString := 'Failed to copy file to Backup ' + NotesDir + Downloads.Items[I]^.ID + '.note';
                    exit(False);
                end;
            // OK, now download the file.
            if DebugMode then DebugLn('DownloadNotes() - downloading ' + Downloads.Items[I]^.ID + '.note');
            if DownloaderSafe(RemoteAddress+'/DOWNLOAD/' + Downloads.Items[I]^.ID + '.note', NoteString, ctXML) then begin
                if pos('<note version=', NoteString) > 0 then
                    SaveString(NoteString, NotesDir + Downloads.Items[I]^.ID + '.note')
                else  debugln('TMistySync.DownloadNotes - Error detected in note, NOT Synced ' + NotesDir + Downloads.Items[I]^.ID + '.note');
            end else debugln('TMistySync.DownloadNotes - Failed to download a note, NOT Synced ' + NotesDir + Downloads.Items[I]^.ID + '.note');
            // In both cases above, the sync will (attempt to) proceed, hoping its an error with that note.
            // ToDo : I really should log this, perhaps set an Error in Downloads or a list the SyncGui gets to see. Probaby never happen but ....
            inc(DownCount);
            if (DownCount mod 10 = 0) then
                if ProgressProcedure <> nil then ProgressProcedure(rsDownLoaded + ' ' + inttostr(DownCount) + ' notes');
        end;
    end;
    result := True;
end;

function TMistySync.DeleteNote(const ID: string; const ExistRev : integer ): boolean;
begin
    // I think all that happens is deleted note is not listed in remote manifest
    // and that is done. But other thansport modes might need to do something here
    if DebugMode then DebugLn('TMistySync.DeleteNote() - nothing to do here');
  result := True;
end;

function TMistySync.UploadNotes(const Uploads: TStringList): boolean;
var
    Index : integer;
    UpCount : integer = 0;
begin
    if ProgressProcedure <> nil then progressProcedure('Uploading ' + inttostr(UpLoads.Count) + ' notes');
    for Index := 0 to Uploads.Count -1 do begin
        if DebugMode then debugln(rsUpLoading + ' ' + Uploads.Strings[Index] + '.note');
        if not UpLoader(RemoteAddress, NotesDir + Uploads.Strings[Index] + '.note') then
            exit(False);           // ErrorString will have been set, terminate sync (ie, dont upload new manifest)
        inc(UpCount);
        if (UpCount mod 5 = 0) and (ProgressProcedure <> nil) then
            progressProcedure(rsUpLoaded + ' ' + inttostr(UpCount) + ' notes');
    end;
    result := True;
end;

function TMistySync.DoRemoteManifest(const RemoteManifest: string; MetaData : TNoteInfoList = nil): boolean;
begin
    if DebugMode then DebugLn('TMistySync.DoRemoteManifest uploading Remote Manifest');
    result := Uploader(RemoteAddress, RemoteManifest);
end;

function TMistySync.DownLoadNote(const ID: string; const RevNo: Integer): string;
var NoteString : string;
begin
    // we don't need no stinking RevNo
    // The server will sort that out, just ask for the $ID.note
    Result := '';
    if DownloaderSafe(RemoteAddress + 'DOWNLOAD/' + ID + '.note', NoteString, ctXML) then begin
        if pos('<note version=', NoteString) < 1 then begin
            debugln('TMistySync.DownloadNote - Error detected in note, NOT Synced ' + NotesDir + ID + '.note for clash processing');
            exit('');
        end;
        if not DirectoryExists(NotesDir + TempDir) then
            ForceDirectoriesUTF8(NotesDir + TempDir);      // We already know we can write in NotesDir
        Result := NotesDir + TempDir + ID + '.note';
        SaveString(NoteString, Result);
        if FileExists(Result) then exit
        else Result := '';
    end;
    if Result  = '' then
        debugln('MistySync.DownLoadNote failed to get ' + ID + ' for clash processing');
end;

constructor TMistySync.Create(PP : TProgressProcedure = nil);
begin
    ProgressProcedure := PP;
end;

end.

