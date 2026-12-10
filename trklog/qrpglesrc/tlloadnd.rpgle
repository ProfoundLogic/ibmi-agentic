**free
//==============================================================
// TLLOADND - Load Builder, Node.js edition: launcher
//
// cfdemo menu option 14.  Shows one EJS Rich Display screen that
// embeds the Node.js edition of TLLOADR (nodeapps/trklog) in an
// iframe and waits.  The screen JavaScript sends action EXIT when
// the Node.js program ends (F3) or the user leaves; F3/F12 on the
// keyboard are caught through the INFDS AID byte as well.
//
// The Node.js program works on the library this launcher runs
// from (program status data structure), the library that holds
// TLLOADR and the TL* files, and runs as the signed-on user
// profile (PSDS position 254), which it records on a confirmed
// trip like the RPG does.
//
// When the Node.js program ends with an error (for example an
// RNX inquiry answered C), the screen JavaScript sends the error
// text in ERRMSG with EXIT.  The launcher then ends with that
// text as an escape message to its caller, so the menu shows it
// on its message line as it would for the RPG program.  F3 and
// a normal end leave ERRMSG blank and return quietly.
//==============================================================
ctl-opt dftactgrp(*no) actgrp(*new);

dcl-f tlloadndd workstn handler('PROFOUNDUI(HANDLER)') infds(dspInfo);

dcl-ds dspInfo;
  aidByte char(1) pos(369);
end-ds;

dcl-ds pgmStatus psds;
  pgmLibrary char(10) pos(81);
  userProfile char(10) pos(254);
end-ds;

dcl-pr sendProgramMessage extpgm('QMHSNDPM');
  msgId char(7) const;
  msgFile char(20) const;
  msgData char(256) const options(*varsize);
  msgDataLen int(10) const;
  msgType char(10) const;
  callStackEntry char(10) const;
  callStackCounter int(10) const;
  msgKey char(4);
  errorCode char(8);
end-pr;

dcl-c AID_F3 x'33';
dcl-c AID_F12 x'3C';

dcl-s errorText varchar(256);
dcl-s msgKey char(4);
dcl-s apiError char(8) inz(*allx'00');

datalib = pgmLibrary;
usrprf = userProfile;

dow '1';
  action = *blanks;
  errmsg = *blanks;
  exfmt launch;
  if action = 'EXIT' or aidByte = AID_F3 or aidByte = AID_F12;
    leave;
  endif;
enddo;

*inlr = *on;

// an error that ended the Node.js program goes back to the menu
errorText = %trim(errmsg);
if action = 'EXIT' and errorText <> '';
  // CPF9898 adds the final period itself
  if %subst(errorText : %len(errorText) : 1) = '.';
    errorText = %subst(errorText : 1 : %len(errorText) - 1);
  endif;
  sendProgramMessage('CPF9898' : 'QCPFMSG   *LIBL' : errorText :
                     %len(errorText) : '*ESCAPE' : '*PGMBDY' : 1 :
                     msgKey : apiError);
endif;

return;
