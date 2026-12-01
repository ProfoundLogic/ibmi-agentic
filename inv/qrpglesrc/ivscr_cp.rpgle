**free

//////////////////////////////////////////////////////////////////////////
// Screen helpers shared by the inventory maintenance programs.
//
// /COPY this member after the subroutines of a program whose display file
// has the standard MSGSFL/MSGCTL message subfile records (SMSGKEY =
// SFLMSGKEY, SPGMQ = SFLPGMQ).  The program must declare:
//   msgrrn      int(10)       message subfile relative record number
//   pendingMsgs varchar(132) dim(20)  messages waiting for the next screen
//   msgCount    int(10)       number of entries in pendingMsgs
//   msgMark     int(10)       entries queued before the current action
//   errFound    ind           a field failed validation
// and must set SPGMQ to its own program name.
//
// sendMsg must be called from the main procedure (main-line code or a
// subroutine): QMHSNDPM sends to the caller of sendMsg, which is then the
// program message queue the message subfile reads.
//////////////////////////////////////////////////////////////////////////

//------------------------------------------------------------------------
// Send TEXT to the program message queue and add it to the message
// subfile.
//------------------------------------------------------------------------
dcl-proc sendMsg;
  dcl-pi *n;
    text varchar(132) const;
  end-pi;

  dcl-pr QMHSNDPM extpgm('QMHSNDPM');
    msgId char(7) const;
    msgFile char(20) const;
    msgData char(132) const;
    msgDataLen int(10) const;
    msgType char(10) const;
    stackEntry char(10) const;
    stackCounter int(10) const;
    msgKey char(4);
    errorCode char(8) const;
  end-pr;

  // The key must be returned into the SFLMSGKEY field itself.
  QMHSNDPM('CPF9897' : 'QCPFMSG   QSYS' : text : %len(text) :
           '*INFO' : '*' : 1 : smsgkey : x'0000000000000000');
  msgrrn += 1;
  write msgsfl;

end-proc;

//------------------------------------------------------------------------
// Queue a message for the next screen.  Within one action the first
// message wins (so a validation pass reports its first error); each action
// started with newMsgGroup keeps its own message, so processing several
// list options reports every one of them.
//------------------------------------------------------------------------
dcl-proc setMsg;
  dcl-pi *n;
    text varchar(132) const;
  end-pi;

  if msgCount <= msgMark and msgCount < %elem(pendingMsgs);
    msgCount += 1;
    pendingMsgs(msgCount) = text;
  endif;

end-proc;

//------------------------------------------------------------------------
// Replace the current action's message (or queue it if there is none).
//------------------------------------------------------------------------
dcl-proc replaceMsg;
  dcl-pi *n;
    text varchar(132) const;
  end-pi;

  if msgCount > msgMark;
    pendingMsgs(msgCount) = text;
  else;
    setMsg(text);
  endif;

end-proc;

//------------------------------------------------------------------------
// Start a new action: its first message is queued after the earlier ones.
//------------------------------------------------------------------------
dcl-proc newMsgGroup;

  msgMark = msgCount;

end-proc;

//------------------------------------------------------------------------
// Flag a field in error: turn on its error indicator (DSPATR(RI PC)) and
// queue its message.
//------------------------------------------------------------------------
dcl-proc setErr;
  dcl-pi *n;
    ind int(10) const;
    text varchar(132) const;
  end-pi;

  *in(ind) = *on;
  errFound = *on;
  setMsg(text);

end-proc;

//------------------------------------------------------------------------
// "1 binding", "12 bindings".
//------------------------------------------------------------------------
dcl-proc countText;
  dcl-pi *n varchar(60);
    n int(10) const;
    noun varchar(50) const;
  end-pi;

  if n = 1;
    return '1 ' + noun;
  endif;
  return %char(n) + ' ' + noun + 's';

end-proc;

//------------------------------------------------------------------------
// TEXT centred in a field WIDTH characters wide.
//------------------------------------------------------------------------
dcl-proc center;
  dcl-pi *n varchar(80);
    text varchar(80) const;
    width int(10) const;
  end-pi;

  dcl-s pad int(10);
  dcl-s blanks char(80) inz(*blanks);

  pad = %div(width - %len(text) : 2);
  if pad <= 0;
    return text;
  endif;
  return %subst(blanks : 1 : pad) + text;

end-proc;
