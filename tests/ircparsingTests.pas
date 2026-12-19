unit ircparsingTests;

interface

uses
  {$IFDEF FPC}
    fpcunit, testregistry;
  {$ELSE}
    DUnitX.TestFramework, DUnitX.DUnitCompatibility;
  {$ENDIF}

type
  TTestIrcParsingUnit = class(TTestCase)
  published
    // INVITE
    procedure TestParsingInvite1;
    // JOIN
    procedure TestParsingJoin1;
    procedure TestParsingJoin2;
    procedure TestParsingJoin3;
    procedure TestParsingJoin4;
    // KICK
    procedure TestParsingKick1;
    // NICK
    procedure TestParsingNick1;
    // PART
    procedure TestParsingPart1;
    // QUIT
    procedure TestParsingQuit1;
    // TOPIC
    procedure TestParsingTopic1;
    procedure TestParsingTopic2;
    // ZNC
    procedure TestZncWelcomeWithoutUpstream;
    procedure TestServerWelcomeIsNoZncWelcome;
    procedure TestZncOtherNumericIsNoZncWelcome;
    // keepalive PING
    procedure TestNoPingWhileReadingAndWriting;
    procedure TestPingWhenNothingWritten;
    procedure TestPingWhenNothingReadWhileWriting;
    procedure TestOnlyOnePingPerQuietPeriod;
  end;

implementation

uses
  SysUtils, DateUtils, irc.parse;

{ TTestIrcParsingUnit }

// INVITE
procedure TTestIrcParsingUnit.TestParsingInvite1;
var
  fInput, fExpectChan, fExpectNick, fChan, fNick: String;
begin
  fInput := ':invitee!ident@ircserver.local INVITE slnick :#test1';
  fExpectChan := '#test1';
  fExpectNick := 'invitee';
  parseIrcINVITE(fInput, fChan, fNick);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectNick, fNick);
end;


// JOIN
procedure TTestIrcParsingUnit.TestParsingJoin1;
var
  fInput, fExpectChan, fExpectNick, fChan, fNick: String;
begin
  fInput := ':sltest!ident@ircserver.local JOIN :#test1';
  fExpectChan := '#test1';
  fExpectNick := 'sltest';
  parseIrcJOIN(fInput, fChan, fNick);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectNick, fNick);
end;

procedure TTestIrcParsingUnit.TestParsingJoin2;
var
  fInput, fExpectChan, fExpectNick, fChan, fNick: String;
begin
  fInput := ':sltest!ident@ircserver.local JOIN #test1';
  fExpectChan := '#test1';
  fExpectNick := 'sltest';
  parseIrcJOIN(fInput, fChan, fNick);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectNick, fNick);
end;

procedure TTestIrcParsingUnit.TestParsingJoin3;
var
  fInput, fExpectChan, fExpectNick, fChan, fNick: String;
begin
  fInput := ':sltest!ident@ircserver.local JOIN #test1 :Real name';
  fExpectChan := '#test1';
  fExpectNick := 'sltest';
  parseIrcJOIN(fInput, fChan, fNick);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectNick, fNick);
end;

procedure TTestIrcParsingUnit.TestParsingJoin4;
var
  fInput, fExpectChan, fExpectNick, fChan, fNick: String;
begin
  fInput := ':sltest!ident@ircserver.local JOIN #test1 :Real name';
  fExpectChan := '#test1';
  fExpectNick := 'sltest';
  parseIrcJOIN(fInput, fChan, fNick);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectNick, fNick);
end;


// KICK
procedure TTestIrcParsingUnit.TestParsingKick1;
var
  fInput, fExpectChan, fExpectNick, fChan, fNick: String;
begin
  fInput := ':nick!ident@ircserver.local KICK #test1 sltest :sltest';
  fExpectChan := '#test1';
  fExpectNick := 'sltest';
  parseIrcKICK(fInput, fChan, fNick);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectNick, fNick);
end;

// NICK
procedure TTestIrcParsingUnit.TestParsingNick1;
var
  fInput, fExpectNick, fNick: String;
begin
  fInput := ':oldnick!ident@ircserver.local NICK :newnick';
  fExpectNick := 'oldnick';
  parseIrcNICK(fInput, fNick);

  CheckEquals(fExpectNick, fNick);
end;

// PART
procedure TTestIrcParsingUnit.TestParsingPart1;
var
  fInput, fExpectChan, fExpectNick, fChan, fNick: String;
begin
  fInput := ':sltest!ident@ircserver.local PART #test1';
  fExpectChan := '#test1';
  fExpectNick := 'sltest';
  parseIrcPART(fInput, fChan, fNick);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectNick, fNick);
end;

// QUIT
procedure TTestIrcParsingUnit.TestParsingQuit1;
var
  fInput, fExpectQuit, aQuit: String;
begin
  fInput := ':user!ident@ircserver.local QUIT :Quit: Reason';
  fExpectQuit := 'Reason';
  parseIrcQUIT(fInput, aQuit);

  CheckEquals(fExpectQuit, aQuit);
end;

// TOPIC
procedure TTestIrcParsingUnit.TestParsingTopic1;
var
  fInput, fExpectChan, fExpectTopic, fChan, fTopic: String;
begin
  fInput := ':user!ident@ircserver.local TOPIC #test1 :newtopic test';
  fExpectChan := '#test1';
  fExpectTopic := 'newtopic test';
  parseIrcTOPIC(fInput, fChan, fTopic);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectTopic, fTopic);
end;

procedure TTestIrcParsingUnit.TestParsingTopic2;
var
  fInput, fExpectChan, fExpectTopic, fChan, fTopic: String;
begin
  fInput := ':user!ident@ircserver.local TOPIC #test1 :newtopic containing : colon';
  fExpectChan := '#test1';
  fExpectTopic := 'newtopic containing : colon';
  parseIrcTOPIC(fInput, fChan, fTopic);

  CheckEquals(fExpectChan, fChan);
  CheckEquals(fExpectTopic, fTopic);
end;


// ZNC
procedure TTestIrcParsingUnit.TestZncWelcomeWithoutUpstream;
begin
  CheckTrue(isZncWelcomeWithoutUpstream(':irc.znc.in 001 slnick :Welcome to ZNC'));
end;

procedure TTestIrcParsingUnit.TestServerWelcomeIsNoZncWelcome;
begin
  CheckFalse(isZncWelcomeWithoutUpstream(':irc.example.net 001 slnick :Welcome to the Example IRC Network'));
end;

procedure TTestIrcParsingUnit.TestZncOtherNumericIsNoZncWelcome;
begin
  CheckFalse(isZncWelcomeWithoutUpstream(':irc.znc.in 464 slnick :Password required'));
  CheckFalse(isZncWelcomeWithoutUpstream(':someone!ident@host PRIVMSG slnick ::irc.znc.in 001 x'));
end;

procedure TTestIrcParsingUnit.TestNoPingWhileReadingAndWriting;
var
  fNow: TDateTime;
begin
  fNow := Now;
  CheckFalse(isKeepAlivePingDue(fNow, IncSecond(fNow, -60), IncSecond(fNow, -60), 0));
end;

procedure TTestIrcParsingUnit.TestPingWhenNothingWritten;
var
  fNow: TDateTime;
begin
  fNow := Now;
  CheckTrue(isKeepAlivePingDue(fNow, IncSecond(fNow, -61), IncSecond(fNow, -1), IncSecond(fNow, -61)));
end;

procedure TTestIrcParsingUnit.TestPingWhenNothingReadWhileWriting;
var
  fNow: TDateTime;
begin
  fNow := Now;
  CheckTrue(isKeepAlivePingDue(fNow, IncSecond(fNow, -1), IncSecond(fNow, -61), IncSecond(fNow, -100)));
end;

procedure TTestIrcParsingUnit.TestOnlyOnePingPerQuietPeriod;
var
  fNow: TDateTime;
begin
  fNow := Now;
  CheckFalse(isKeepAlivePingDue(fNow, IncSecond(fNow, -1), IncSecond(fNow, -90), IncSecond(fNow, -20)));
end;


initialization
  {$IFDEF FPC}
    RegisterTest('IRC Parsing test', TTestIrcParsingUnit.Suite);
  {$ELSE}
    TDUnitX.RegisterTestFixture(TTestIrcParsingUnit);
  {$ENDIF}

end.