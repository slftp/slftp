unit irc;

interface

uses
  Classes, SyncObjs, Contnrs, SysUtils, tasksunit, sltcp, Generics.Collections, slcriticalsection2;

type
  { @abstract(IRC message which still need to be send to an IRC network-channel) }
  TIrcEchoItem = class
  private
    FChannel: String; //< IRC channelname
    FMessage: String; //< message to output
  public
    { Creates a new TIrcEchoItem object
      @param(aChannel Channelname)
      @param(aMessage message text) }
    constructor Create(const aChannel, aMessage: String);

    property Channel: String read FChannel;
    property Message: String read FMessage;
  end;

  { @abstract(Callback type for hooking into IRC message output) }
  TIrcLogHook = procedure(const Netname, Channel, Msg: String);

var
  { @abstract(Optional hook called for every IRC output message; used by API speed test monitoring) }
  GlIrcLogHook: TIrcLogHook = nil;

type
  TIRCChannroles = record
    Name: String;
    Description: String;
  end;

  TMyIrcThread = class(TslTCPThread)
  private
    FSocketWriteLock: TSlCriticalSection2;
    FPendingMessagesQueue: TThreadList<TIrcEchoItem>;

    irc_last_read: TDateTime; //< time when the last line has been received from the server, see @code(irc_timeout); writes don't update it
    registered: Boolean;
    FWaitingForZncUpstream: Boolean; //< @true if ZNC told us it has no connection to the IRC server yet
    irc_last_written: tdatetime; //< time when @link(IrcSendPrivMessage) sent the last message, only used to pace the echo messages; unlike @link(FLastWriteTime), other writes don't update it
    FLastWriteTime: TDateTime; //< time when the last line has been sent to the server, see @link(SendKeepAlivePing)
    FLastPingTime: TDateTime; //< time when @link(SendKeepAlivePing) sent the last PING
    lastservername: String;
    FCurrentIrcNick: String;
    flood: integer;
    FConsecutiveFailures: Integer;
    fWatchdog: TObject;

    function GetIrcSSL: Boolean;

    function GetIrcNick: String;
    procedure SetIrcNick(value: String);
    function GetIrcANick: String;
    procedure SetIrcANick(value: String);
    function GetIrcUsername: String;
    procedure SetIrcUsername(value: String);
    function GetIrcIdent: String;
    procedure SetIrcIdent(value: String);
    function GetIrcPassword: String;
    procedure SetIrcPassword(value: String);

    procedure Setmanglehost(value: boolean);
    function Getmanglehost: boolean;

    procedure Setinvisible(value: boolean);
    function Getinvisible: boolean;

    function IrcRegister: Boolean;
    function IrcProcessLine(s: String): Boolean;
    function IrcProcess: Boolean;
    function IrcPing(cumo: String): Boolean;
    { Sends a PING to the server if @link(isKeepAlivePingDue). Bouncers like ZNC drop a client they haven't
      received anything from for a while, even if the client is still busy reading a backlog, and the answer
      of a quiet server keeps a healthy connection from running into @code(irc_timeout).
      The PING carries the token of the last server PING, or a fixed token if none has been processed yet. }
    procedure SendKeepAlivePing;
    procedure IrcPrivMsg(const s: String);
    function ShouldJoinGame: Boolean;
    procedure ClearSiteInvited;
    function ChannelsList: String;

    procedure chanjoin(chan, nick: String);
    procedure BncCsere;

    function RCBool(name: String; def: Boolean): Boolean;
    function RCString(name, def: String): String;
    function RCInt(name: String; def: integer): integer;

    //procedure WCInt(name: String; val: integer);
    procedure WCString(name: String; val: String);
    procedure WCBool(name: String; val: boolean);

    //BotNick Stuff
    function SetIRCNickOnNet(const aNickname: String): Boolean;
    //Proxy Stuff
    function GetProxyName: String;
    procedure SetProxyName(value: String);
    //NickServ Stuff
    //    function GetNickServNick:string;
    //    procedure SetNickServNick(value:string);
    //    function GetNickServPassw:string;
    //    procedure SetNickServPassw(value:string);
    //    function GetNSCommandLine:string;
    //    function IdentifyNickname:boolean;

  public
    shouldrestart: Boolean;
    shouldjoin: Boolean;
    netname: String;
    status: String;
    channels: TStringList;

    procedure IrcSendPrivMessage(const channel, plainmsgformat: String; const args: array of const); overload;
    procedure IrcSendPrivMessage(const channel, plainmsg: String); overload;
    procedure IrcSetupSocket;
    procedure chanpart(const chan: String); overload;
    procedure chanpart(const chan, nick: String); overload;
    function IrcConnect: Boolean;
    procedure IrcQuit;
    function ChanNicks(const chan: String): String;
    constructor Create(const aNetname: String);
    procedure Execute; override;
    destructor Destroy; override;

    function IrcWrite(const s: String): Boolean;

    property ssl: Boolean read GetIrcSSL;

    property irc_nick: String read GetIrcNick write SetIrcNick; //< your nickname on this network
    property irc_anick: String read GetIrcANick write SetIrcANick;
    property irc_username: String read GetIrcUsername write SetIrcUsername;
    property irc_ident: String read GetIrcIdent write SetIrcIdent;
    property ircpassword: String read GetIrcPassword write SetIrcPassword;
    property ProxyName: String read GetProxyName write SetProxyName;

    property MangleHost: boolean read Getmanglehost write Setmanglehost;
    property Invisible: boolean read Getinvisible write Setinvisible;

    property PendingMessagesQueue: TThreadList<TIrcEchoItem> read FPendingMessagesQueue write FPendingMessagesQueue;

    //    property NickServNick:string read GetNickServNick write SetNickServNick;
    //    property NickServPassword:string read GetNickServPassw write SetNickServpassw;
  end;

procedure irc_Addtext_b(const netname, channel, msg: String); overload;
procedure irc_Addtext(const netname, channel, msg: String); overload;
procedure irc_Addtext(const netname, channel, msgFormat: String; Args: array of const); overload;
procedure irc_Addtext(task: TTask; const msg: String); overload;
procedure irc_Addtext(task: TTask; const msgFormat: String; Args: array of const); overload;
function irc_Addtext_by_key(const key, msg: String): Integer;
procedure IrcProcessCommand(const netname, channel, msg: String);

procedure irc_Addadmin(const msg: String); overload;
procedure irc_AddAdmin(const msgFormat: String; Args: array of const); overload;

procedure irc_AddConsole(const msg: String); overload;

procedure irc_Addstats(const msgirc: String); overload;
procedure irc_AddstatsB(const msgirc: String); overload;

procedure irc_Adderror(task: TTask; const msg: String); overload;
procedure irc_Adderror(const msgirc: String); overload;
procedure irc_Adderror(task: TTask; const msgFormat: String; Args: array of const); overload;

procedure irc_AddINFO(const msgirc: String); overload;
procedure irc_AddINFO(const msgFormat: String; Args: array of const); overload;

function CommandAuthorized(const netname, channel, cmd: String): Boolean;

procedure irc_SendAddPre(const msgirc: String);
procedure irc_SendSPEEDSTATS(const msgirc: String);
procedure irc_SendINDEXER(const msgirc: String);
procedure irc_SendRANKSTATS(const msgirc: String);
procedure irc_SendROUTEINFOS(const msgirc: String);
procedure irc_SendRACESTATS(const msgirc: String);
procedure irc_SendIRCEvent(const msgirc: String);

procedure irc_SendUPDATE(const msgirc: String);

function FindIrcnetwork(const netname: String): TMyIrcThread;

procedure IrcInit;
procedure IrcStart;
procedure IrcUninit;
procedure ircStop;

function IrcRestart: boolean;

{ Appends per irc network thread state lines for the watchdog report. }
procedure WatchdogIrcInfo(const aOutput: TStrings);

var
  myIrcThreads: TObjectList = nil;
  mynickname, myanickname, irccmdprefix: String;

const
  irc_chanroleindex = 25;

  irc_chanroles: array[0..irc_chanroleindex] of String = (
    'ADMIN', 'STATS', 'ERROR', 'INFO', 'INDEXER', 'GROUP', 'NUKE', 'IRCEVENT', 'KB',
    'UPDATE', 'SPEEDSTATS', 'RACESTATS', 'RANKSTATS', 'PRECATCHSTATS', 'SKIPLOG',
    'ROUTEINFOS', 'ADDPRE','ADDTVMAZE', 'ADDURL', 'ADDIMDB', 'ADDPREECHO', 'ADDGN',
    'ADDTVMAZEECHO', 'ADDURLECHO', 'ADDIMDBECHO', 'ADDGNECHO');

implementation

uses
  StrUtils, {$IFDEF MSWINDOWS}Windows,{$ENDIF} debugunit, configunit, ircchansettings, irccolorunit, precatcher, console,
  socks5, versioninfo, mystrings, DateUtils, irccommandsunit, sitesunit, taskraw, queueunit, mainthread, dbaddpre,
  dbtvinfo, dbaddurl, dbaddimdb, dbaddgenre, news, irc.parse, watchdog;

const
  section = 'irc';

var
  direct_echo, admin_forward_msgs, echo_kick_events, echo_join_part_events, echo_topic_change_events, echo_nick_change_events: boolean;
  echo_timestamp_ms: boolean;
  irc_timeout, register_timeout, sleep_on_error: Integer;

function FindIrcnetwork(const netname: String): TMyIrcThread;
var
  i: Integer;
begin
  Result := nil;
  try
    for i := myIrcThreads.Count - 1 downto 0 do
      if AnsiSameText((myIrcThreads[i] as TMyIrcThread).netname, netname) then
      begin
        Result := myIrcThreads[i] as TMyIrcThread;
        exit;
      end;
  except
    on e: exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] FindIrcnetwork: %s', [e.Message]));
      Result := nil;
    end;
  end;
end;

procedure irc_Addtext_b(const netname, channel, msg: String); overload;
var
  fIrcNetThread: TMyIrcThread;
  fStrArr: TArray<String>;
  fStr: String;

  procedure _WriteToIRC(const aChannel, aMessage: String);
  begin
    fIrcNetThread.IrcSendPrivMessage(aChannel, aMessage);
  end;

  procedure _AppendToQueue(const aChannel, aMessage: String);
  begin
    fIrcNetThread.PendingMessagesQueue.Add(TIrcEchoItem.Create(aChannel, aMessage));
  end;

begin
  if Assigned(GlIrcLogHook) then
    GlIrcLogHook(netname, channel, msg);

  if slshutdown then
    exit;

  // actually we want to send this msg to the console
  if ((netname = 'CONSOLE') or (netname = '')) then
  begin
    try
      console_addline(channel, msg);
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] irc_Addtext_b CONSOLE: %s', [e.Message]));
      end;
    end;
    exit;
  end;

  // okay it's not for the console
  try
    fIrcNetThread := FindIrcnetwork(netname);
    if  not assigned(fIrcNetThread) then
     begin
       exit;
     end;
    if msg.Length < 250 then
    begin
      if (direct_echo) then
      begin
        _WriteToIRC(channel, msg);
      end
      else
      begin
        _AppendToQueue(channel, msg);
      end;
    end
    else
    begin
      // message needs to be splitted due to encryption and a given max length per messages (~280 chars)
      fStrArr := WrapText(msg, 250).Split([sLineBreak]);

      if (direct_echo) then
      begin
        for fStr in fStrArr do
          _WriteToIRC(channel, fStr);
      end
      else
      begin
        for fStr in fStrArr do
          _AppendToQueue(channel, fStr);
      end;
    end;
  except
    on e: Exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] irc_Addtext_b: %s', [e.Message]));
    end;
  end;
end;

procedure irc_Addtext(const netname, channel, msg: String); overload;
begin
  try
    irc_addtext_b(netname, channel, ReplaceThemeMSG(msg));
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_Addtext.irc_addtext_b: %s', [e.Message]);
    end;
  end;
end;

procedure irc_Addtext(const netname, channel, msgFormat: String; Args: array of const); overload;
begin
  try
    irc_Addtext(netname, channel, Format(msgFormat, Args));
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_Addtext.netname_channel: %s', [e.Message]);
    end;
  end;
end;

procedure irc_Addtext(task: TTask; const msg: String); overload;
begin
  if ((task <> nil) and (task.netname <> '') and (task.channel <> '')) then
    irc_Addtext(task.netname, task.channel, msg)
  else
    irc_Addadmin(msg);
end;

procedure irc_Addtext(task: TTask; const msgFormat: String; Args: array of const); overload;
var
  s: String;
begin
  try
    s := Format(msgFormat, Args);
    irc_addtext(task, s);
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_Addtext.Task: %s', [e.Message]);
    end;
  end;
end;

procedure irc_AddstatsB(const msgirc: String); overload;
var
  fChanSettingsObj: TIrcChannelSettings;
begin
  try
    for fChanSettingsObj in IrcChanSettingsList.Values do
    begin
      if fChanSettingsObj.HasThisChanRole('STATS') then
        IrcLineBreak(fChanSettingsObj.Netname, fChanSettingsObj.Channel, msgirc);
    end;
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_AddstatsB: %s', [e.Message]);
    end;
  end;
end;

function irc_Addtext_by_key(const key, msg: String): Integer;
var
  fChanSettingsObj: TIrcChannelSettings;
  i: Integer;
  s, ss: String;
begin
  Result := 0;
  try
    for fChanSettingsObj in IrcChanSettingsList.Values do
    begin
      if fChanSettingsObj.HasThisChanRole(key) then
      begin
        inc(Result);
        s := msg;
        for i := 1 to 1000 do
        begin
          ss := SubString(s, #13#10, i);
          if ss = '' then
            break;
          irc_addtext(fChanSettingsObj.Netname, fChanSettingsObj.Channel, '%s', [ss]);
        end;
      end;
    end;
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_Addtext_by_key: %s', [e.Message]);
    end;
  end;
end;

procedure irc_AddAdmin(const msgFormat: String; Args: array of const); overload;
begin
  try
    irc_AddAdmin(Format(msgFormat, args));
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_AddAdmin: %s', [e.Message]);
    end;
  end;
end;

procedure irc_Addadmin(const msg: String); overload;
begin
  irc_addtext('CONSOLE', 'Admin', msg);
  irc_Addtext_by_key('ADMIN', msg);
end;

procedure irc_AddConsole(const msg: String); overload;
begin
  irc_addtext('CONSOLE', 'Admin', msg);
end;

procedure irc_Addstats(const msgirc: String); overload;
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('STATS', msgirc)
end;

procedure irc_Adderror(task: TTask; const msgFormat: String; Args: array of const); overload;
begin
  try
    irc_Adderror(task, Format(msgFormat, Args));
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_Adderror: %s', [e.Message]);
    end;
  end;
end;

procedure irc_Adderror(task: TTask; const msg: String); overload;
begin
  irc_Addtext_by_key('ERROR', msg);
end;

procedure irc_Adderror(const msgirc: String); overload;
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('ERROR', msgirc);
end;

procedure irc_AddINFO(const msgirc: String); overload;
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('INFO', msgirc);
end;

procedure irc_AddINFO(const msgFormat: String; Args: array of const); overload;
begin
  try
    irc_AddINFO(Format(msgformat, args));
  except
    on E: Exception do
    begin
      Debug(dpError, section, '[EXCEPTION] irc_AddINFO: %s', [e.Message]);
    end;
  end;
end;

procedure irc_SendIRCEvent(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('IRCEVENT', msgirc);
end;

procedure irc_SendAddPre(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('ADDPREECHO', msgirc);
end;

procedure irc_SendSPEEDSTATS(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('SPEEDSTATS', msgirc);
end;

procedure irc_SendINDEXER(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('INDEXER', msgirc);
end;

procedure irc_SendRANKSTATS(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('RANKSTATS', msgirc)
end;

procedure irc_SendROUTEINFOS(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('ROUTEINFOS', msgirc)
end;

procedure irc_SendRACESTATS(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('RACESTATS', msgirc)
end;

procedure irc_SendUPDATE(const msgirc: String);
begin
  if (msgirc = '') then
    exit;
  irc_Addtext_by_key('UPDATE', msgirc)
end;

procedure IrcStart;
var
  x: TStringList;
  i: Integer;
  fNetname, fChannel, fChanroles, fBlowkey, fChankey: String;
  fInviteonly, fCbc: boolean;
begin

  // register other sitechan keys
  x := TStringList.Create;
  try
    sitesdat.ReadSections(x);
    for i := 0 to x.Count - 1 do
    begin
      if (1 = Pos('channel-', x[i])) then
      begin
        fNetname := SubString(x[i], '-', 2);
        fChannel := Copy(x[i], Length('channel-') + Length(fNetname) + 2, 1000);
        fChanroles := sitesdat.ReadString(x[i], 'names', '');
        fBlowkey := sitesdat.ReadString(x[i], 'blowkey', '');
        fChankey := sitesdat.ReadString(x[i], 'chankey', '');
        fInviteonly := sitesdat.ReadBool(x[i], 'inviteonly', False);
        fCbc := sitesdat.ReadBool(x[i], 'cbc', False);

        RegisterChannelSettings(fNetname, fChannel, fChanroles, fBlowkey, fChankey, fInviteonly, fCbc);
      end;
    end;

    // create other network threads
    sitesdat.ReadSections(x);
    if (config.ReadBool(section, 'enabled', True)) then
    begin
      for i := 0 to x.Count - 1 do
        if (1 = Pos('ircnet-', x[i])) then
        begin
          myIrcThreads.Add(TMyIrcThread.Create(Copy(x[i], 8, 1000)));
          sleep(500);
        end;
    end;
  finally
    x.Free;
  end;
end;

{ TIrcEchoItem }

constructor TIrcEchoItem.Create(const aChannel, aMessage: String);
begin
  inherited Create;

  FChannel := aChannel;
  FMessage := aMessage;
end;

{ TMyIrcThread }

constructor TMyIrcThread.Create(const aNetname: String);
begin
  inherited Create(aNetname, False);
  Debug(dpMessage, section, 'IRC thread for %s started', [aNetname]);

  self.netname := aNetname;
  fWatchdog := WatchdogNewParticipant('irc/' + aNetname, 600);
  status := 'creating...';

  FSocketWriteLock := TSlCriticalSection2.Create('IRC_' + aNetname);
  channels := TStringList.Create;

  FPendingMessagesQueue := TThreadList<TIrcEchoItem>.Create;
  // a message might be repeated several times so accept dupes to always write everything
  FPendingMessagesQueue.Duplicates := dupAccept;

  irc_last_written := Now;
  shouldquit := False;
  shouldrestart := False;
  FConsecutiveFailures := 0;
  flood := RCInt('flood', 333);
  console_add_ircwindow(aNetname);

  // TODO: remove this as its not needed anymore
  if sitesdat.ReadString('ircnet-' + aNetname, 'host', '') <> '' then
  begin
    // converting old entries to new
    sitesdat.WriteString('ircnet-' + aNetname, 'bnc_host-0', sitesdat.ReadString('ircnet-' + aNetname, 'host', ''));
    sitesdat.WriteInteger('ircnet-' + aNetname, 'bnc_port-0', sitesdat.ReadInteger('ircnet-' + aNetname, 'port', 0));
    sitesdat.DeleteKey('ircnet-' + aNetname, 'host');
    sitesdat.DeleteKey('ircnet-' + aNetname, 'port');
  end;
end;

destructor TMyIrcThread.Destroy;
begin
  WatchdogReleaseParticipant(fWatchdog);

  FSocketWriteLock.Free;

  FPendingMessagesQueue.Free;

  status := 'destroying...';
  console_delwindow(netname);
  channels.Free;
  inherited;
end;

procedure TMyIrcThread.SetProxyName(value: String);
begin
  sitesdat.WriteString('ircnet-' + netname, 'proxyname', Value);
end;

function TMyIrcThread.GetProxyName: String;
begin
  result := sitesdat.ReadString('ircnet-' + netname, 'proxyname', '!!NOIN!!');
end;

procedure TMyIrcThread.IrcSetupSocket;
begin
  irc_last_read := Now();
  registered := False;
  Disconnect;

  Host := RawByteString(sitesdat.ReadString('ircnet-' + netname, 'bnc_host-0', ''));
  Port := sitesdat.ReadInteger('ircnet-' + netname, 'bnc_port-0', 0);
  //    ssl:= sitesdat.ReadBool('ircnet-'+netname, 'ssl', False);

  if ((ProxyName = '!!NOIN!!') or (ProxyName = '0') or (ProxyName = '')) then
    SetupSocks5(self, config.ReadBool(section, 'socks5', False))
  else
    mSLSetupSocks5(proxyname, self, True);

end;

function TMyIrcThread.IrcWrite(const s: String): Boolean;
begin
  Result := False;
  FSocketWriteLock.Enter('IrcWrite');
  try
    FLastWriteTime := Now();
    try
      Result := WriteLn(Copy(s, 1, MaxInt));
    except on E: Exception do
        Debug(dpError, section, '[EXCEPTION] TMyIrcThread.IrcWrite : %s', [e.Message]);
    end;
  finally
    FSocketWriteLock.Leave;
  end;

  try
    console_addline(netname, s);
  except on E: Exception do
      Debug(dpError, section, '[EXCEPTION] TMyIrcThread.IrcWrite(console_addline) : %s', [e.Message]);
  end;

end;

function TMyIrcThread.SetIRCNickOnNet(const aNickname: String): Boolean;
var
  LOurAddr: String;
begin
  Result := False;

  if (Length(slSocket.localip) > 0) then
    LOurAddr := slSocket.localip
  else
    LOurAddr := sltcp_localaddresses[0];

  if not IrcWrite('NICK ' + aNickname) then
    exit;
  if not IrcWrite(Format('USER %s %s %s :%s', [irc_username, LOurAddr, Host, irc_ident])) then
    exit;

  FCurrentIrcNick := aNickname;
  Result := True;
end;

function TMyIrcThread.IrcConnect: Boolean;
begin
  Result := False;
  status := 'connecting...';

  if not Connect(config_connect_timeout * 1000) then
    exit;

  if ssl then
  begin
    status := 'ssl handshake...';
    if not TurnToSSL(config_io_timeout * 1000) then
      exit;
  end;

  status := 'connected...';

  (*
  NICK rsc
  USER rsc 127.0.0.1 irc.link-net.hu :Realname
  *)

  if ircpassword <> '' then
    if not IrcWrite('PASS ' + ircpassword) then
      exit;

  if not SetIRCNickOnNet(irc_nick) then
    exit;

  Result := True;
end;

procedure TMyIrcThread.IrcQuit;
begin
  IrcWrite('QUIT :I live in a dark world, where no light shines through');
  //  Sleep(100);
  //  myIrcClient.Disconnect; // majd a free ugyis rendbetesz
end;

function TMyIrcThread.IrcPing(cumo: String): Boolean;
begin
  Result := IrcWrite('PONG ' + cumo);
  lastservername := cumo;
end;

procedure TMyIrcThread.SendKeepAlivePing;
begin
  if not isKeepAlivePingDue(Now, FLastWriteTime, irc_last_read, FLastPingTime) then
    exit;
  FLastPingTime := Now;

  // don't wait for the first server PING: a thread that is behind right after connecting might not reach it in time
  if lastservername <> '' then
    IrcWrite('PING ' + lastservername)
  else
    IrcWrite('PING :slftp');
end;

function CommandAuthorized(const netname, channel, cmd: String): Boolean;
var
  fChanSettings: TIrcChannelSettings;
begin
  Result := False;

  // console is always authorized
  if (netname = 'CONSOLE') then
  begin
    Result := True;
    exit;
  end;

  fChanSettings := FindIrcChannelSettings(netname, channel);
  // admin chan is always authorized
  if fChanSettings.HasThisChanRole('ADMIN') then
  begin
    Result := True;
    exit;
  end;

  // privat gesture with no key. here only transfer / stop / uptime is allowed
  if (channel[1] <> '#') then
  begin
    if ((cmd = 'transfer') or (cmd = 'stop') or (cmd = 'uptime')) then
    begin
      Result := True;
      exit;
    end;
  end
  else
  begin
    // any channel, here we only accept the special channel
    if (fChanSettings.HasThisChanRole('GROUP') and ((cmd = 'sites') or (cmd = 'bnc') or (cmd = 'news') or (cmd = 'spread') or (cmd = 'check') or (cmd = 'batch') or (cmd = 'stop') or (cmd = 'pre') or (cmd = 'prelist') or (cmd = 'help'))) then
    begin
      Result := True;
      exit;
    end
    else if (fChanSettings.HasThisChanRole('NUKE') and ((cmd = 'nuke') or (cmd = 'unnuke') or (cmd = 'nukedir') or (cmd = 'autonuke'))) then
    begin
      Result := True;
      exit;
    end
    else if (fChanSettings.HasThisChanRole('STATS') and (1 = Pos('stat', cmd))) then
    begin
      Result := True;
      exit;
    end
    else if (fChanSettings.HasThisChanRole('KB') and ((cmd = 'kbadd') or (cmd = 'kbshow') or (cmd = 'kblist') or (cmd = 'kbextra'))) then
    begin
      Result := True;
      exit;
    end;
  end;
end;

procedure IrcProcessCommand(const netname, channel, msg: String);
var
  cmd: String;
  i, c: integer;
  params: String;
begin
  cmd := SubString(msg, ' ', 1);

  // ACL.
  if not CommandAuthorized(netname, channel, cmd) then
    exit;

  i := FindIrcCommand(cmd);
  if i = 0 then
  begin
    irc_Addtext(netname, channel, Format('"<b>%s</b>" is unknown! try %shelp', [cmd, irccmdprefix]));
    exit;
  end;

  if netname = 'CONSOLE' then
    irc_addtext('CONSOLE', 'Admin', irccmdprefix + msg);

  params := Trim(mystrings.RightStr(msg, length(cmd) + 1));
  c := Count(' ', params);
  if params <> '' then
    inc(c);

  if ((ircCommandsArray[i].minparams <> -1) and (ircCommandsArray[i].minparams > c)) then
  begin
    irc_Addtext(netname, channel, 'Not enough parameters specified. Try !help %s', [cmd]);
    exit;
  end;
  if ((ircCommandsArray[i].maxparams <> -1) and (ircCommandsArray[i].maxparams < c)) then
  begin
    irc_Addtext(netname, channel, 'Too many parameters specified. Try !help %s', [cmd]);
    exit;
  end;

  TIRCCommandThread.Create(ircCommandsArray[i].hnd, netname, channel, params, ircCommandsArray[i].cmd);
end;

procedure TMyIrcThread.IrcPrivMsg(const s: String);
var
  channel, msg, nick, ctcp_event: String;
  is_crypted_msg: Boolean;
  i, FishModeArrayIndex, l: Integer;
  b: TIrcChannelSettings;
  {$I common.inc}
begin
  FishModeArrayIndex := -1;
  {
  * full input string 's' looks like:
  :***!znc@znc.in PRIVMSG #channel :Buffer Playback... <-- znc
  :Benti!~IDENT@91.x.x.256 PRIVMSG #sl-test :+OK OKm.j0tnE8Y0hLJOr.r90Sk.q829n/YneL6/IwZZI/.QW05.CrF9M.2L9Uw.mO3pZ1aJDry1TwKts.YDZKL01q1aH.BVbQe/9X/0/1JLntf/1Q5f90d8dea/ <-- a message on any chan
  :SL!SiLLY-BiTCH@C40QJ4.2M2M2F.B26D6C.C1GAA5 PRIVMSG #adminchan :+OK 26S0X1DFeaf0W7PLv0RpNcU/0YfTK.v1HXb/zA9IQ0KA/OR/ <-- slftp bot
  :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG #adminchan :+OK 2DshD/5hHM1/ <-- command in admin chan
  :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG #adminchan :omg this shit!! <-- unencrypted msg
  :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG SL :stupid idiot <-- private message to slftp bot [query] (unencrypted)
  :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG SL :VERSION <- CTCP 'version'
  :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG SL :PING 1503674480 <- CTCP 'ping'
  }

  // find channel name or username from your query partner (private message)
  channel := SubString(s, ' ', 3);
  if channel = '' then
  begin
    exit;
  end;

  // find username who wrote the message
  nick := Copy(s, 2, Pos('!', s) - 2);
  if nick = FCurrentIrcNick then
  begin
    exit;
  end;


  // get the part of 's' starting with PRIVMSG
  {
    e.g.: PRIVMSG #adminchan :+OK 2DshD/5hHM1/
    e.g.: PRIVMSG SL :stupid idiot
  }
  msg := mystrings.RightStr(s, Pos(' ', s));

  // get the msg text which was sent
  {
    e.g.: +OK 2DshD/5hHM1/
    e.g.: stupid idiot
  }
  msg := mystrings.RightStr(msg, Pos(':', msg));

  l := Length(msg);
  if l = 0 then
    exit;

  // check if PRIVMSG #CHANNEL argument is my irc nick
  if channel = FCurrentIrcNick then
  begin
    {
    :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG SL :stupid idiot
    :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG SL :VERSION
    :eN!TESTBOX@97X0H6.6H99FD.5C4LD7.2G2AXF PRIVMSG SL :PING 1503674480
    }

    if ((msg[1] = #1) and (msg[l] = #1)) then
    begin
      // CTCP (Client-To-Client-Protocol) which is a special type of communication between IRC Clients
      msg := Trim(msg);
      ctcp_event := Substring(msg, ' ', 1);

      // somehow it starts spamming with no end -- good idea to implement ddos
      if ( (Length(ctcp_event) <> Length(msg)) and (ctcp_event <> 'PING') ) then
        exit;

      if ctcp_event = 'CLIENTINFO' then
      begin
        IrcWrite(Format('PRIVMSG %s :%sCLIENTINFO PING VERSION TIME FINGER%s', [nick, #1, #1]));
      end
      else if ctcp_event = 'PING' then
      begin
        // PING requires a NOTICE and reply needs to contain exactly the same parameters as the original query
        IrcWrite(Format('NOTICE %s :%s%s%s', [nick, #1, msg, #1]));
      end
      else if ctcp_event = 'VERSION' then
      begin
        IrcWrite(Format('PRIVMSG %s :%sVERSION IRC v%s%s', [nick, #1, GetVersionOnlyString, #1]));
      end
      else if ctcp_event = 'TIME' then
      begin
        IrcWrite(Format('PRIVMSG %s :%sTIME: %s %s%s', [nick, #1, DateToStr(date), TimeToStr(Time), #1]));
      end
      else if ctcp_event = 'FINGER' then
      begin
        IrcWrite(Format('PRIVMSG %s :%sFINGER :%s (anonymous@ftp.net) Idle %d seconds%s', [nick, #1, FCurrentIrcNick, DateTimeToUnix(now), #1]));
      end;

      exit;
    end;

    // we received a private message
    if (admin_forward_msgs) then
    begin
      irc_Addadmin(Format('[PRIVMSG] <b>%s</b>@%s : %s', [nick, netname, msg]));
      if ((nick <> FCurrentIrcNick)) then
      begin
        // seems not to work...
        if AnsiMatchText(msg, NewsSystemSpamMessages) then
          news.SlftpNewsAdd('IRC', Format('[PRIVMSG] <b>%s</b>@%s : %s', [nick, netname, msg, True]))
        else
          news.SlftpNewsAdd('IRC', Format('[PRIVMSG] <b>%s</b>@%s : %s', [nick, netname, msg]));
      end;
    end;

    exit;
  end;

  b := FindIrcChannelSettings(netname, channel);
  if (b = nil) then
  begin
    exit;
  end;

  is_crypted_msg := False;

  for i := Low(BlowfishIdentificationWords) to High(BlowfishIdentificationWords) do
  begin
    if {$IFDEF UNICODE}StartsText{$ELSE}AnsiStartsText{$ENDIF}(BlowfishIdentificationWords[i], msg) then
    begin
      FishModeArrayIndex := i;
      break;
    end;
  end;

  // handle decryption based on blowfish identification word
  case FishModeArrayIndex of
    0: // CBC '+OK *'
    begin
      if (l > 6) then
      begin
        is_crypted_msg := True;
        try
          msg := TrimRight(b.DecryptMessage(Copy(msg, 6, 1000)));
        except
          on e: Exception do
          begin
            Debug(dpError, section, Format('[EXCEPTION] CBC mode for b.DecryptMessage: %s', [e.Message]));
            exit;
          end;
        end;
      end;
    end;
    1: // ECB '+OK '
    begin
      if (l > 5) then
      begin
        is_crypted_msg := True;
        try
          msg := TrimRight(b.DecryptMessage(Copy(msg, 5, 1000)));
        except
          on e: Exception do
          begin
            Debug(dpError, section, Format('[EXCEPTION] ECB mode for b.DecryptMessage: %s', [e.Message]));
            exit;
          end;
        end;
      end;
    end;
    2: // ECB alternative start-word 'mcps ' (Mircryption)
    begin
      if (l > 6) then
      begin
        is_crypted_msg := True;
        try
          msg := TrimRight(b.DecryptMessage(Copy(msg, 6, 1000)));
        except
          on e: Exception do
          begin
            Debug(dpError, section, Format('[EXCEPTION] MCPS mode in b.DecryptMessage: %s', [e.Message]));
            exit;
          end;
        end;
      end;
    end;
  end;

  // decrypting wasn't successful or failed somehow
  if (is_crypted_msg) and ({$IFDEF UNICODE}StartsText{$ELSE}AnsiStartsText{$ENDIF}(BlowfishIdentificationWords[FishModeArrayIndex], msg)) then
  begin
    Debug(dpMessage, section, Format('[FiSH] Decryption failed for %s: %s', [channel, msg]));
    exit;
  end;

  console_addline(netname + ' ' + channel, Format('[%s] <%s> %s', [FormatDateTime('hh:nn:ss', Now), nick, msg]));

  if (b.HasThisChanRole('ADDPRE')) then
  begin
    try
      if dbaddpre_Process(netname, channel, nick, msg) then
      begin
        Debug(dpSpam, section, '<-- ' + channel + ' ' + nick + ' ' + msg);
        Exit;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] in dbaddpre_Process: : %s', [e.Message]));
        exit;
      end;
    end;
  end;
  (*
    if (b.HasThisChanRole('ADDNFO')) then
    begin
      try
        if dbaddnfo_Process(netname, channel, nick, msg) then
        begin
          Debug(dpSpam, section, '<-- '+channel+' '+nick+' '+msg);
          Exit;
        end;
      except
        on e: Exception do
        begin
          Debug(dpError, section, Format('[EXCEPTION] in dbaddnfo_Process: : %s', [e.Message]));
          exit;
        end;
      end;
    end;
  *)

  if (b.HasThisChanRole('ADDTVMAZE')) then
  begin
    try
      if dbTVInfo_Process(netname, channel, nick, msg) then
      begin
        Debug(dpSpam, section, '<-- ' + channel + ' ' + nick + ' ' + msg);
        Exit;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] in dbTVInfo_Process: : %s', [e.Message]));
        exit;
      end;
    end;
  end;

  if (b.HasThisChanRole('ADDURL')) then
  begin
    try
      if dbaddurl_Process(netname, channel, nick, msg) then
      begin
        Debug(dpSpam, section, '<-- ' + channel + ' ' + nick + ' ' + msg);
        Exit;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] in dbaddurl_Process: : %s', [e.Message]));
        exit;
      end;
    end;
  end;

  if (b.HasThisChanRole('ADDIMDB')) then
  begin
    try
      if dbaddimdb_Process(netname, channel, nick, msg) then
      begin
        Debug(dpSpam, section, '<-- ' + channel + ' ' + nick + ' ' + msg);
        Exit;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] in dbaddimdb_Process: : %s', [e.Message]));
        exit;
      end;
    end;
  end;

  if (b.HasThisChanRole('ADDGN')) then
  begin
    try
      if dbaddgenre_Process(netname, channel, nick, msg) then
      begin
        Debug(dpSpam, section, '<-- ' + channel + ' ' + nick + ' ' + msg);
        Exit;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] in dbaddgenre_Process: : %s', [e.Message]));
        exit;
      end;
    end;
  end;

  if (is_crypted_msg) then
  begin
    // commandhandler for slftp commands
    if (1 = Pos(irccmdprefix, msg)) then
    begin
      try
        msg := Copy(msg, length(irccmdprefix) + 1, 1000);
        IrcProcessCommand(netname, channel, msg);
      except
        on e: Exception do
        begin
          Debug(dpError, section, Format('[EXCEPTION] in IrcProcessCommand: : %s', [e.Message]));
        end;
      end;
      Debug(dpSpam, section, '<-- ' + channel + ' ' + nick + ' ' + msg);
      exit;
    end;
  end;

  // no case from above matched, let's check if we have a catchadd for it
  Debug(dpSpam, section, '--> ' + channel + ' ' + nick + ' ' + msg);
  try
    PrecatcherProcess(netname, channel, nick, msg);
  except
    on e: Exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] in precatcher: : %s', [e.Message]));
    end;
  end;
  Debug(dpSpam, section, '<-- ' + channel + ' ' + nick + ' ' + msg);
end;

function TMyIrcThread.ChannelsList: String;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to channels.Count - 1 do
  begin
    if i <> 0 then
      Result := Result + ', ';
    Result := Result + channels.Names[i];
  end;
end;

procedure TMyIrcThread.chanpart(const chan: String);
begin
  chanpart(chan, FCurrentIrcNick);
end;

procedure TMyIrcThread.chanpart(const chan, nick: String);
var
  x: TStringList;
  i: Integer;
begin
  if nick = FCurrentIrcNick then
  begin
    i := channels.IndexOfName(chan);
    if i = -1 then
    begin
      Exit;
    end;

    irc_Addadmin('Try to part ' + channels.Names[i]);

    channels.BeginUpdate;
    try
      channels.Delete(i);
    finally
      channels.EndUpdate;
    end;
    console_delwindow(netname + ' ' + chan);
    WriteLn('PART ' + chan);
    status := 'online (' + channelsList + ')';
    exit;
  end;

  x := TStringList.Create;
  try
    x.DelimitedText := channels.Values[chan];
    i := x.IndexOf(nick);
    if i <> -1 then
      x.Delete(i);
    channels.Values[chan] := x.DelimitedText;

    status := 'online (' + channelsList + ')';
  finally
    x.Free;
  end;
end;

procedure TMyIrcThread.chanjoin(chan, nick: String);
var
  x: TStringList;
  i: Integer;
begin
  x := TStringList.Create;
  try
    x.DelimitedText := channels.Values[chan];
    i := x.IndexOf(nick);
    if i = -1 then
      x.Add(nick);
    channels.Values[chan] := x.DelimitedText;

    status := 'online (' + channelsList + ')';
  finally
    x.Free;
  end;
end;

function TMyIrcThread.IrcProcessLine(s: String): Boolean;
var
  msg, nick, snick, s1, s2, chan: String;
  fChanSettings: TIrcChannelSettings;
  i, FishModeArrayIndex: Integer;
  crypted: boolean;
  {$I common.inc}
begin
  FishModeArrayIndex := -1;
  crypted := false;
  console_addline(netname, s);
  if s = '' then
  begin
    Result := True;
    exit;
  end;

  irc_last_read := Now();

  // if we didn't try the alternative nick name yet, try it with the alternative nick name
  if not registered and s.Contains('Nickname is already in use.') then
  begin
    if FCurrentIrcNick <> irc_anick then
    begin
      Result := SetIRCNickOnNet(irc_anick);
    end
    else
    begin
      Debug(dpError, section, Format('Unable to connect to IRC because both nickname and alternative nickname are in use: %s - %s', [irc_nick, irc_anick]));
    end;
    exit;
  end;

  if not registered and isZncWelcomeWithoutUpstream(s) then
  begin
    // ZNC forwards the server's welcome and MOTD once it reaches the server, so keep the connection
    FWaitingForZncUpstream := True;
    status := 'waiting for ZNC to reach the IRC server...';
    Debug(dpMessage, section, '%s: ZNC has no connection to the IRC server, waiting for it', [netname]);
  end;

  if 1 = Pos('PING ', s) then
    IrcPing(Copy(s, 6, 1000))
  else {// MODES=} if ((registered = False) and ((0 <> Pos(' 266 ', s)) or (0 <> Pos(' 376 ', s)) or (0 <> Pos(' 422 ', s)))) then
    registered := True
  else
  begin
    s1 := SubString(s, ' ', 1);

    if (s1 = 'ERROR') then
    begin
      //  02-20 20:28:16.887 (12C8) [irc         ] << ERROR :Closing Link: 213.186.38.105 (*** Banned )
      irc_addadmin(Format('<%s> %s', [netname, mystrings.RightStr(s, 7)]));
    end;

    s2 := SubString(s, ' ', 2);

    // TODO: Add a case for requesting fishkey - if we want to support this!

    if (0 = Pos(':' + FCurrentIrcNick + '!', s)) then
    begin
      if (s2 = 'PRIVMSG') then
      begin
        try
          IrcPrivMsg(s);
        except
          on e: Exception do
          begin
            Debug(dpError, section, Format('[EXCEPTION] IrcPrivMsg: %s', [e.Message]));
            Result := True;
            exit;
          end;
        end;
      end
      else if (s2 = 'INVITE') then
      begin
        parseIrcINVITE(s, chan, nick);
        irc_Addadmin(Format('INVITE on %s to %s by %s', [netname, chan, nick]));
        fChanSettings := FindIrcChannelSettings(netname, chan);
        // sitebot could invite you to a chan you don't want to join
        if (fChanSettings <> nil) then
        begin
          // okay, if you call me, let's get in there
          if not WriteLn(Trim('JOIN ' + fChanSettings.Channel + ' ' + fChanSettings.ChanKey)) then
          begin
            Result := True;
            exit;
          end;
        end;
      end;
    end;

    snick := Copy(s, 2, Pos('!', s) - 2);
    if (s2 = 'KICK') then
    begin
      parseIrcKICK(s, chan, nick);
      if (nick <> FCurrentIrcNick) then
      begin
        if echo_kick_events then
        begin
          irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>KICK</b> %s/%s %s by %s', [netname, chan, nick, snick]));
          console_addline(netname + ' ' + chan, Format('--> KICK %s by %s <--', [nick, snick]));
        end;
      end;
      chanpart(chan, nick);
    end
    else if (s2 = 'JOIN') then
    begin
      parseIrcJOIN(s, chan, snick);
      console_add_ircwindow(netname + ' ' + chan);
      if (snick <> FCurrentIrcNick) then
      begin
        if echo_join_part_events then
        begin
          irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>JOIN</b> %s/%s %s', [netname, chan, snick]));
          console_addline(netname + ' ' + chan, Format('--> JOIN %s <--', [snick]));
        end;
      end;
      chanjoin(chan, snick);
    end
    else if (s2 = 'PART') then
    begin
      parseIrcPART(s, chan, snick);
      if (snick <> FCurrentIrcNick) then
      begin
        console_addline(netname + ' ' + chan, Format('--> PART %s <--', [snick]));
        if echo_join_part_events then
          irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>PART</b> %s/%s %s', [netname, chan, snick]));
      end;
      chanpart(chan, snick);
    end
    else if (s2 = 'TOPIC') then
    begin
      parseIrcTOPIC(s, chan, msg);

      for i := Low(BlowfishIdentificationWords) to High(BlowfishIdentificationWords) do
      begin
        if {$IFDEF UNICODE}StartsText{$ELSE}AnsiStartsText{$ENDIF}(BlowfishIdentificationWords[i], msg) then
        begin
          FishModeArrayIndex := i;
          break;
        end;
      end;

      fChanSettings := FindIrcChannelSettings(netname, chan);
      if not Assigned(fChanSettings) then
      begin
        exit;
      end;

      // handle decryption of IRC Topics if encrypted
      case FishModeArrayIndex of
        0: // CBC '+OK *'
        begin
          crypted := True;
          try
            if echo_topic_change_events then
              irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>TOPIC</b> %s/%s %s', [netname, chan, fChanSettings.DecryptMessage(Copy(msg, 6, MaxInt))]));
          except
            on e: Exception do
            begin
              Debug(dpError, section, Format('[EXCEPTION] CBC decrypt for Topic: %s', [e.Message]));
            end;
          end;
        end;
        1: // ECB '+OK '
        begin
          crypted := True;
          try
            if echo_topic_change_events then
              irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>TOPIC</b> %s/%s %s', [netname, chan, fChanSettings.DecryptMessage(Copy(msg, 5, MaxInt))]));
          except
            on e: Exception do
            begin
              Debug(dpError, section, Format('[EXCEPTION] ECB decrypt for Topic: %s', [e.Message]));
            end;
          end;
        end;
        2: // ECB alternative start-word 'mcps ' (Mircryption)
        begin
          crypted := True;
          try
            if echo_topic_change_events then
              irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>TOPIC</b> %s/%s %s', [netname, chan, fChanSettings.DecryptMessage(Copy(msg, 6, MaxInt))]));
          except
            on e: Exception do
            begin
              Debug(dpError, section, Format('[EXCEPTION] ECB (mcps) decrypt for Topic: %s', [e.Message]));
            end;
          end;
        end;
      end;

      if not crypted then
      begin
        if echo_topic_change_events then
          irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>TOPIC</b> %s/%s %s', [netname, chan, msg]));
      end;
    end
    else if (s2 = 'NICK') then
    begin
      parseIrcNICK(s, snick);
      if (snick <> FCurrentIrcNick) then
      begin
        if echo_nick_change_events then
          irc_SendIRCEvent(Format('<c5>[IRC]</c> <b>NICK</b> %s %s -> %s', [netname, snick, Copy(s, RPos(':', s) + 1, MaxInt)]));
      end;
    end
    else if ((s2 = 'QUIT') and (snick <> FCurrentIrcNick)) then
    begin
      parseIrcQUIT(s, s1);
      for i := 0 to channels.Count - 1 do
      begin
        chan := channels.Names[i];
        console_addline(netname + ' ' + chan, Format('--> QUIT %s (%s) <--', [snick, s1]));
        chanpart(chan, snick);
      end;
    end;
  end;

  Result := True;
end;

procedure TMyIrcThread.IrcSendPrivMessage(const channel, plainmsgformat: String; const args: array of const);
begin
  IrcSendPrivMessage(channel, Format(plainmsgformat, args));
end;

procedure TMyIrcThread.IrcSendPrivMessage(const channel, plainmsg: String);
var
  fChanSettingsObj: TIrcChannelSettings;
  fMsg: String;
begin
  if echo_timestamp_ms then
    fMsg := Format('[%s] %s', [FormatDateTime('hh:nn:ss.zzz', Now), plainmsg])
  else
    fMsg := plainmsg;

  if channel <> '' then
  begin
    fChanSettingsObj := FindIrcChannelSettings(netname, channel);
    IrcWrite('PRIVMSG ' + channel + ' :' + fChanSettingsObj.EncryptMessage(fMsg));
    console_addline(netname + ' ' + channel, Format('[%s] <%s> %s', [FormatDateTime('hh:nn:ss', Now), FCurrentIrcNick, fMsg]));
  end
  else
  begin
    // Allow sending raw commands from sl console to the IRC server like MODE #chan +o mynick
    IrcWrite(plainmsg);
  end;

  irc_last_written := Now;
end;

function TMyIrcThread.ShouldJoinGame: Boolean;
var
  i: Integer;
  fChanSettingsObj: TIrcChannelSettings;
  s: TSite;
  r: TRawTask;
begin
  debug(dpSpam, section, netname + ': ShouldJoinGame');
  Result := False;
  shouldjoin := False;

  // now I enter everywhere and add the invite task
  for fChanSettingsObj in IrcChanSettingsList.Values do
  begin
    if ((fChanSettingsObj.Netname = netname) and (channels.IndexOf(fChanSettingsObj.Channel) = -1) and (fChanSettingsObj.Channel[1] = '#')) then
    begin
      // you don't need to invite me in this channel
      if (not fChanSettingsObj.InviteOnly) then
      begin
        if fChanSettingsObj.ChanKey <> '' then
        begin
          debug(dpSpam, section, '%s: Trying to join %s with key %s', [netname, fChanSettingsObj.Channel, fChanSettingsObj.ChanKey]);
          if not WriteLn(Trim('JOIN ' + fChanSettingsObj.Channel + ' ' + fChanSettingsObj.ChanKey)) then
          begin
            exit;
          end;
        end
        else
        begin
          debug(dpSpam, section, '%s: Trying to join %s without key', [netname, fChanSettingsObj.Channel]);
          if not WriteLn(Trim('JOIN ' + fChanSettingsObj.Channel)) then
          begin
            exit;
          end;
        end;
      end;
    end;
  end;

  for i := 0 to sites.Count - 1 do
  begin
    s := sites[i] as TSite;
    if ((s.RCString('ircnet', '') = netname) and (not s.siteinvited) and (not s.PermDown) and (s.UseAutoInvite)) then
    begin
      debug(dpSpam, section, '%s: Trying to issue SITE INVITE to join chans as %s', [netname, FCurrentIrcNick]);
      s.siteinvited := True;
      r := TRawTask.Create('', '', s.name, '', 'SITE INVITE ' + FCurrentIrcNick);
      AddTask(r, true);
    end;
  end;

  Result := True;
end;

function TMyIrcThread.IrcProcess: Boolean;
var
  s, osszes: String;
  fEchoQueueList: TList<TIrcEchoItem>;
  fEchoItem: TIrcEchoItem;
  fReadStart: TDateTime;
begin
  Result := False;
  while ((not shouldrestart) and (not shouldquit)) do
  begin
    if fWatchdog <> nil then
    begin
      TWatchdogParticipant(fWatchdog).Beat;
      TWatchdogParticipant(fWatchdog).SetInfo(status);
    end;

    if shouldjoin then
      ShouldJoinGame();

    try
      fReadStart := Now;
      while ReadLn(s, osszes, 100) do
      begin
        if (s = '') then
          Break;
        if not IrcProcessLine(s) then
          break;
        // while lines arrive faster than they are processed, ReadLn never runs out of data: leave the loop
        // regularly so that the checks below still run, at least as often as an echo message may be sent
        if MilliSecondsBetween(Now, fReadStart) > flood then
          Break;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] TMyIrcThread.ReadLn: %s', [e.Message]));
        Exit;
      end;
    end;

    if ((error <> '') and (error <> 'timeout')) then
      exit;

    if ((not direct_echo) and (MilliSecondsBetween(Now, irc_last_written) > flood)) then
    begin
      fEchoItem := nil;
      fEchoQueueList := PendingMessagesQueue.LockList;
      try
        if fEchoQueueList.Count > 0 then
          fEchoItem := fEchoQueueList.Extract(fEchoQueueList.First);
      finally
        PendingMessagesQueue.UnlockList;
      end;

      // encrypt and send without holding the lock: every thread that adds a message waits for it
      if fEchoItem <> nil then
      begin
        try
          IrcSendPrivMessage(fEchoItem.Channel, fEchoItem.Message);
        finally
          fEchoItem.Free;
        end;
      end;
    end;

    SendKeepAlivePing;

    if SecondsBetween(Now, irc_last_read) > irc_timeout then
    begin
      error := 'IRC Server didnt PING, it might be down';
      exit;
    end;
  end;

  Result := True;
end;

function TMyIrcThread.IrcRegister: Boolean;
var
  s, osszes: String;
  elotte: TDateTime;
  userid, pass: String;
  i: Integer;
  perform: String;
  fPingSent: Boolean; //< @true if we sent ZNC a PING and haven't received a line since
begin
  Result := False;
  registered := False;
  FWaitingForZncUpstream := False;
  fPingSent := False;
  status := 'registering...';

  // Wait until the IRC server ends the registration (266/376/422, see IrcProcessLine), at most register_timeout
  // seconds from elotte.
  //
  // Waiting for ZNC: if ZNC has no connection to the IRC server, it only sends its own 001 and the registration
  // ends when ZNC reaches the server, which can take hours. Reconnecting doesn't help, so we keep the
  // connection as long as ZNC still answers: every line from ZNC moves elotte to now and so restarts the
  // timeout. ZNC sends a line on its own only about every 30 s, which can be longer than register_timeout, so
  // after half of register_timeout without a line we send a PING. ZNC answers it itself, also without a
  // connection to the IRC server, and the answer restarts the timeout again.
  //
  // If the connection broke without being closed (network outage, hung ZNC), the PING gets no answer and the
  // timeout ends the wait, so that we reconnect. Writing the PING usually still succeeds in that case (the
  // data only goes into the send buffer of the OS), which is why we wait for the answer instead of checking
  // whether the write failed.
  elotte := Now();
  while (SecondsBetween(Now, elotte) < register_timeout) do
  begin
    // checked here as well, because waiting for ZNC can take much longer than register_timeout
    if (shouldquit or shouldrestart) then
    begin
      error := netname + ': IRC registration aborted';
      exit;
    end;

    // waiting for ZNC can also take longer than the watchdog timeout
    if fWatchdog <> nil then
    begin
      TWatchdogParticipant(fWatchdog).Beat;
      TWatchdogParticipant(fWatchdog).SetInfo(status);
    end;

    while (ReadLn(s, osszes, 1000)) do
    begin
      if not IrcProcessLine(s) then
        exit;

      // ZNC is still there (this can be the answer to our PING, a PING from ZNC or a status message):
      // restart the timeout, and allow a new PING once ZNC is quiet again
      if FWaitingForZncUpstream then
      begin
        elotte := Now();
        fPingSent := False;
      end;
    end;

    if ((error <> '') and (error <> 'timeout')) then
      exit;

    if registered then
      Break;

    // ZNC was quiet for half of register_timeout: ask it for an answer. Only one PING per quiet period; the
    // other half of register_timeout is the time ZNC has to answer before the loop ends.
    if (FWaitingForZncUpstream and (not fPingSent) and (SecondsBetween(Now, elotte) > register_timeout div 2)) then
    begin
      if not IrcWrite('PING :' + netname) then
        exit;
      fPingSent := True;
    end;
  end;

  // also reached if ZNC didn't answer our PING in time
  if not registered then
  begin
    error := netname + ': IRC Not registered within io timeout';
    exit;
  end;

  status := 'online...';

  if (config.ReadBool(section, 'manglehost', True) and (MangleHost)) then
  begin
    if not IrcWrite('MODE ' + FCurrentIrcNick + ' +h') then
    begin
      MangleHost := False;
      exit;
    end;
  end;

  if (Invisible) then
  begin
    if not IrcWrite('MODE ' + FCurrentIrcNick + ' +i') then
    begin
      Invisible := False;
      exit;
    end;
  end;

  userid := sitesdat.ReadString('ircnet-' + netname, 'oper_userid', '');
  pass := sitesdat.ReadString('ircnet-' + netname, 'oper_password', '');
  if ((userid <> '') and (pass <> '')) then
    if not IrcWrite('OPER ' + userid + ' ' + pass) then
      exit;

  i := 0;
  while (true) do
  begin
    perform := sitesdat.ReadString('ircnet-' + netname, 'perform-' + IntToStr(i), '');
    if (perform = '') then
      break;
    if not IrcWrite(perform) then
    begin
      continue;
    end;
    inc(i);
  end;

  Result := True;
end;

procedure TMyIrcThread.ClearSiteInvited;
var
  s: TSite;
  i: Integer;
begin
  for i := 0 to sites.Count - 1 do
  begin
    s := TSite(sites[i]);
    if s.RCString('ircnet', '') = netname then
      s.siteinvited := False;
  end;
end;

procedure TMyIrcThread.BncCsere;
var
  i: Integer;
  elsobncport, aktbncport: Integer;
  elsobnchost, aktbnchost: String;
begin
  i := 0;
  elsobncport := 0;
  elsobnchost := '';

  while (true) do
  begin
    aktbnchost := sitesdat.ReadString('ircnet-' + netname, 'bnc_host-' + IntToStr(i), '');
    aktbncport := sitesdat.ReadInteger('ircnet-' + netname, 'bnc_port-' + IntToStr(i), 0);
    if (aktbnchost = '') then
      break;

    if (i = 0) then
    begin
      elsobnchost := aktbnchost;
      elsobncport := aktbncport;
    end
    else
    begin
      sitesdat.WriteString('ircnet-' + netname, 'bnc_host-' + IntToStr(i - 1), aktbnchost);
      sitesdat.WriteInteger('ircnet-' + netname, 'bnc_port-' + IntToStr(i - 1), aktbncport);
    end;

    sitesdat.DeleteKey('ircnet-' + netname, 'bnc_host-' + IntToStr(i));
    sitesdat.DeleteKey('ircnet-' + netname, 'bnc_port-' + IntToStr(i));

    inc(i);
  end;

  if ((i <> 0) and (elsobnchost <> '') and (elsobncport <> 0)) then
  begin
    sitesdat.WriteString('ircnet-' + netname, 'bnc_host-' + IntToStr(i - 1), elsobnchost);
    sitesdat.WriteInteger('ircnet-' + netname, 'bnc_port-' + IntToStr(i - 1), elsobncport);
  end;

end;

procedure TMyIrcThread.Execute;
label
  hiba;
var
  i, m: Integer;
begin

  while (not shouldquit) do
  begin
    try
      if fWatchdog <> nil then
      begin
        TWatchdogParticipant(fWatchdog).Beat;
        TWatchdogParticipant(fWatchdog).SetInfo(status);
      end;

      shouldrestart := False;
      shouldjoin := True;
      error := '';
      if Assigned(channels) then
        channels.Clear;

      ClearSiteInvited;

      IrcSetupSocket;

      if not IrcConnect then
        goto hiba;

      if not IrcRegister then
        goto hiba;

      if not IrcProcess then
        goto hiba;

      IrcQuit;

      if shouldrestart then
        BncCsere;

      status := 'offline';
      FConsecutiveFailures := 0;
      Continue;

      hiba:
      if (not shouldquit) then
      begin
        Debug(dpError, section, netname + ': ' + error + ' Restarting ...');
      end;
      status := 'offline';

      inc(FConsecutiveFailures);
      m := sleep_on_error;
      if FConsecutiveFailures > 1 then
      begin
        if FConsecutiveFailures - 1 > 5 then
          m := m * (1 shl 5)
        else
          m := m * (1 shl (FConsecutiveFailures - 1));
        if m > 600 then
          m := 600;
      end;
      for i := 1 to m do
      begin
        if (not shouldquit) then
        begin
          if (FConsecutiveFailures < 10) or ((m - i) mod 60 = 0) then
            status := 'sleeping additional ' + IntToStr(m - i) + ' seconds before retrying (' + IntToStr(FConsecutiveFailures) + ' consecutive failures)'
          else
            status := 'sleeping additional ' + IntToStr(m - i) + ' seconds before retrying';
          if fWatchdog <> nil then
          begin
            TWatchdogParticipant(fWatchdog).Beat;
            TWatchdogParticipant(fWatchdog).SetInfo(status);
          end;
          Sleep(1000);
        end;
      end;

      if not shouldquit then
      begin
        Debug(dpError, section, netname + ': ' + status + 'time elapsed... now Reconnecting');
        BncCsere;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] TMyIrcThread.Execute: %s', [e.Message]));
        Continue;
      end;
    end;
  end;

  try
    CleanupConsoleThreadVars;
  except
    on e: Exception do
    begin
      try
        Debug(dpError, section, Format('[EXCEPTION] TMyIrcThread.ClearnupThreadVars : %s', [e.Message]));
      except
        // ignore this in case the debug unit has already been uninitialized at shutdown or something like that
      end;
    end;
  end;
end;

function IrcRestart: boolean;
begin
  try
    ircStop;
    IrcStart;
    result := True;
  except
    result := False;
  end;
end;

procedure IrcInit;
begin
  direct_echo := config.ReadBool(section, 'direct_echo', False);
  mynickname := config.ReadString(section, 'nickname', 'sl');
  myanickname := config.ReadString(section, 'anickname', 'sl_');
  irccmdprefix := config.ReadString(section, 'cmdprefix', '!');
  admin_forward_msgs := config.ReadBool(section, 'admin_forward_msgs', True);
  echo_kick_events := config.ReadBool(section, 'echo_kick_events', False);
  echo_kick_events := config.ReadBool(section, 'echo_kick_events', False);
  echo_join_part_events := config.ReadBool(section, 'echo_join_part_events', False);
  echo_topic_change_events := config.ReadBool(section, 'echo_topic_change_events', False);
  echo_nick_change_events := config.ReadBool(section, 'echo_nick_change_events', False);
  echo_timestamp_ms := config.ReadBool(section, 'echo_timestamp_ms', False);
  irc_timeout := config.ReadInteger(section, 'timeout', 120);
  register_timeout := config.ReadInteger(section, 'register_timeout', 10);
  sleep_on_error := config.ReadInteger(section, 'sleep_on_error', 60);

  myIrcThreads := TObjectList.Create(True);
end;

procedure IrcUnInit;
begin
  Debug(dpSpam, section, 'Uninit1');
  if myircThreads <> nil then
  begin
    myIrcThreads.Free;
    myIrcThreads := nil;
  end;
  Debug(dpSpam, section, 'Uninit2');
end;

procedure ircStop;
begin
  if myIrcThreads <> nil then
    myIrcThreads.Clear;
end;

function TMyIrcThread.GetIrcNick: String;
begin
  result := RCString('nick', mynickname);
end;

function TMyIrcThread.GetIrcANick: String;
begin
  result := RCString('anick', myanickname);
end;

function TMyIrcThread.GetIrcUsername: String;
begin
  result := RCString('username', mynickname);
end;

function TMyIrcThread.GetIrcIdent: String;
begin
  result := RCString('ident', mynickname);
end;

function TMyIrcThread.GetIrcPassword: String;
begin
  result := RCString('password', '');
end;

procedure TMyIrcThread.SetIrcNick(value: String);
begin
  WCString('nick', value);
end;

procedure TMyIrcThread.SetIrcANick(value: String);
begin
  WCString('anick', value);
end;

procedure TMyIrcThread.SetIrcUsername(value: String);
begin
  WCString('username', value);
end;

procedure TMyIrcThread.SetIrcIdent(value: String);
begin
  WCString('ident', value);
end;

procedure TMyIrcThread.SetIrcPassword(value: String);
begin
  WCString('password', value);
end;

function TMyIrcThread.GetIrcSSL: boolean;
begin
  result := RCBool('ssl', false);
end;

function TMyIrcThread.ChanNicks(const chan: String): String;
begin
  Result := channels.Values[chan];
end;

procedure TMyIrcThread.Setmanglehost(value: boolean);
begin
  WCBool('manglehost', value);
end;

function TMyIrcThread.Getmanglehost: boolean;
begin
  result := RCBool('manglehost', False); //sitesdat.ReadBool('ircnet-' + netname, 'manglehost', True);
end;

procedure TMyIrcThread.Setinvisible(value: boolean);
begin
  WCBool('invisible', value);
end;

function TMyIrcThread.Getinvisible: boolean;
begin
  result := RCBool('invisible', False); //sitesdat.ReadBool('ircnet-' + netname, 'invisible', True);
end;

(*
function TMyIrcThread.GetNickServNick:string;
begin
result:=RCString('NS_Nick','NickServ');
end;
procedure TMyIrcThread.SetNickServNick(value: string);
begin
WCString('NS_Nick',value);
end;

function TMyIrcThread.GetNickServPassw:string;
begin
result:=RCString('NS_Passw','');
end;
procedure TMyIrcThread.SetNickServPassw(value: string);
begin
WCString('NS_Passw',value);
end;

function TMyIrcThread.GetNSCommandLine:string;
begin
result:=format('%s identify %s',[GetNickServNick,GetNickServPassw]);
end;

function TMyIrcThread.IdentifyNickname:boolean;
begin
//
end;
*)

//function TMyIrcThread
//procedure TMyIrcThread

//WCString('',value);

function TMyIrcThread.RCString(name: String; def: String): String;
begin
  Result := sitesdat.ReadString('ircnet-' + netname, name, def);
end;

function TMyIrcThread.RCBool(name: String; def: Boolean): Boolean;
begin
  Result := sitesdat.ReadBool('ircnet-' + netname, name, def);
end;

function TMyIrcThread.RCInt(name: String; def: Integer): integer;
begin
  Result := sitesdat.ReadInteger('ircnet-' + netname, name, def);
end;

procedure TMyIrcThread.WCString(name: String; val: String);
begin
  sitesdat.WriteString('ircnet-' + netname, name, val);
end;

procedure TMyIrcThread.WCBool(name: String; val: boolean);
begin
  sitesdat.WriteBool('ircnet-' + netname, name, val);
end;

(*
procedure TMyIrcThread.WCInt(name: String; val: integer);
begin
  sitesdat.WriteInteger('ircnet-' + netname, name, val);
end;
*)

procedure WatchdogIrcInfo(const aOutput: TStrings);
var
  i: integer;
  fIrcThread: TMyIrcThread;
begin
  if myIrcThreads = nil then
    exit;

  for i := 0 to myIrcThreads.Count - 1 do
  begin
    fIrcThread := TMyIrcThread(myIrcThreads[i]);
    if fIrcThread = nil then
      Continue;

    try
      aOutput.Add(Format('  irc %-16s status=%-14s lastread=%ds ago',
        [fIrcThread.netname, fIrcThread.status, SecondsBetween(Now, fIrcThread.irc_last_read)]));
    except
      on e: Exception do
        aOutput.Add('  irc <error reading state: ' + e.Message + '>');
    end;
  end;
end;

initialization
  WatchdogRegisterInventory('irc', @WatchdogIrcInfo);

end.
