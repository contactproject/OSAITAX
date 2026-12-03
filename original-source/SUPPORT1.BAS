DECLARE SUB langswitchscreen ()
DECLARE SUB blank ()
DECLARE SUB alarm ()
DECLARE SUB YNInkey (radi!)
DECLARE SUB Titlescreen (Prpt$)
DECLARE SUB OsaitaxIni (First!, Second!, pathquery!())
DECLARE SUB ArrangeDict (ntarget$())
DECLARE SUB PositionView ()
DECLARE SUB SortWords ()
DECLARE SUB SplitScreen ()
DECLARE SUB InputLine (Get$, csr!)
DECLARE SUB trapenable ()
DECLARE SUB trapdisable ()
DECLARE SUB asciibox (ax$)
DECLARE SUB New (pep!)
DECLARE SUB ChangeDriveTwo ()
DECLARE SUB WhatSort ()
DECLARE SUB InitTrb ()
DECLARE SUB Switch ()
DECLARE SUB MakeNewDir ()
DECLARE SUB Printo (I$)
DECLARE SUB RestoreLine (fout$(), osign$, past!)
DECLARE SUB FinalScreen ()
DECLARE SUB EndScreen (allwords!, alltime!, acs!)
DECLARE SUB OutScreen ()
DECLARE SUB PauseQuit (text!, path$, file$, strt!)
DECLARE SUB LineUpdate (text!, strt!, res$, bookmark!, csr!)
DECLARE SUB Toci (ger$, tax$, reccur!, bad!, active!, rep!, rejct!, st!, ync!, mupf$, fout$(), osign$)
DECLARE SUB UpStart (nowrite!, per!())
DECLARE SUB SortIt (OldRecord!, Reduct!, uu$, vv$, Xx$, oldtwo$, OldWord$, uu!, newt$, NoAutomatic!, CHK$, old$, u$, v$, x$)
DECLARE SUB keys ()
DECLARE SUB ComNotFound ()
DECLARE SUB SetDirectory ()
DECLARE SUB Lula (Lulu!, ab$, posi(), csr!, wordi!, Skip(), place!)
DECLARE SUB SwapWhere ()
DECLARE SUB InputPrompt ()
DECLARE SUB checkcommandline (a$)
DECLARE SUB CHangeDRiVE ()
DECLARE SUB vocablearn ()
DECLARE SUB DiphtAdjust (IgnoreTax)
DECLARE SUB updateInfobar (totrej, totlast)
DECLARE SUB ColorSwitch (currrow, currcol)
DECLARE SUB GatherRubbish ()
DECLARE SUB ParseAsciiFile ()
DECLARE SUB ParseInput ()
DECLARE SUB ShowResult ()
DECLARE SUB InputInI (PathSpec$, FileSpec$(), PathAlt$)
DECLARE SUB ScanDir (Result$, PathSpec$, Level, FileSpec$(), Row)
DECLARE SUB bell ()
DECLARE SUB asciibox (ax$)
DECLARE SUB Lula (Lulu!, ab$, posi!(), csr!, wordi!, Skip!(), place!)
DECLARE SUB trapenable ()
DECLARE SUB trapdisable ()
DECLARE SUB ScanDir (Result$, PathSpec$, Level!, FileSpec$(), Row!)
DECLARE FUNCTION MakeFileName$ (NUM!)
DECLARE FUNCTION GetEntry$ (FileNum!, EntryType!)
DECLARE SUB screensave ()
DECLARE SUB screenload ()
DECLARE SUB DiphtAdjust (IgnoreTax)
DECLARE SUB helpscreen ()
COMMON SHARED OK, rc$, msg$(), checking$, reading$, readlen, converted$
COMMON SHARED tax$, x$, m, a$, prebreak, ReadActive, oversize, text
COMMON SHARED HalfBr(), Semi(), DoublePoint(), Comma(), HalfB(), WordProc
COMMON SHARED beginning, mode, gada, fore, back, loggi, newloggi, learning
COMMON SHARED shutdown, L, p, k, b$, CoCheck, Sign$, z, y, response$, esc, gof
COMMON SHARED creturn, outstr$, Yes, no, perco, last, perc, rej, osrc$, coswi
COMMON SHARED shelly, omss$, omsg$, ottr$, ex$, added, factor, vidsplit
COMMON SHARED turbofix, emit, record, alltime, allwords, time, ranta
COMMON SHARED Directory$, Suchweg$(), trans, newbook, makebook, optimax
COMMON SHARED Target$(), dat$(), Source$(), fi, nunder, NUM, at$, glang$, uu
COMMON SHARED wx, px, k$, weed, dipht, rubb, alpha$, ChDrv$, numbers
COMMON SHARED origin$(), ToFind$(), loops, Level, arrowpos, downlimit
COMMON SHARED Pull, Connections, where, where(), posi(), Skip(), per(), ger$
COMMON SHARED memoris$(), me, update, pathquery(), pep, ax$
DIM SHARED boxone%(6), boxtwo%(6), boxthree%(6), boxfour%(6), boxfive%(6)
CONST EOFTYPE = 0, FILETYPE = 1, DIRTYPE = 2, ROOT = "TWH"

SUB alarm

     FOR SOND = 1 TO 3
     SOUND 200, 1: SOUND 700, 2: SOUND 300, 1
     SOUND 650, 2: SOUND 400, 1: SOUND 600, 2
     NEXT SOND

END SUB

SUB ArrangeDict (ntarget$())
      Target$(trans) = ntarget$(NUM): REDIM Suchweg$(2)
      IF trans = 1 THEN Target$(2) = Source$(1): Source$(2) = Target$(1)
      IF trans = 2 THEN Target$(1) = Source$(2): Source$(1) = Target$(2)
      dat$(1) = LEFT$(Source$(1), 3) + "-" + LEFT$(Target$(1), 3)
      dat$(2) = LEFT$(Source$(2), 3) + "-" + LEFT$(Target$(2), 3)

END SUB

SUB asciibox (ax$)
trapdisable
screensave


COLOR fore, back
 Row1 = 9: Col1 = 25: row2 = Row1 + 8

'  Draw a box on the screen between the given coordinates.

LOCATE Row1, Col1 - 1: PRINT "⁄ƒƒƒ¬ƒƒƒ¬ƒƒƒ¬ƒƒƒ¬ƒƒƒ¬ƒƒƒ¬ƒƒƒ¬ƒƒƒø"
    LOCATE , Col1 - 1: PRINT "≥ Ä ≥ Å ≥ Ç ≥ É ≥ Ñ ≥ Ö ≥ Ü ≥ á ≥"
    LOCATE , Col1 - 1: PRINT "≥ à ≥ â ≥ ä ≥ ã ≥ å ≥ ç ≥ é ≥ è ≥"
    LOCATE , Col1 - 1: PRINT "≥ ê ≥ ë ≥ í ≥ ì ≥ î ≥ ï ≥ ñ ≥ ó ≥"
    LOCATE , Col1 - 1: PRINT "≥ ò ≥ ô ≥ ö ≥ õ ≥ ú ≥ ù ≥ û ≥ ü ≥"
    LOCATE , Col1 - 1: PRINT "≥ † ≥ ° ≥ ¢ ≥ £ ≥ § ≥ • ≥ ¶ ≥ ß ≥"
    LOCATE , Col1 - 1: PRINT "≥ ‡ ≥ · ≥ ‚ ≥ „ ≥ ‰ ≥ Â ≥ Ê ≥ Á ≥"
    LOCATE , Col1 - 1: PRINT "≥ Ë ≥ È ≥ Í ≥ Î ≥ Ï ≥ Ì ≥ Ó ≥ Ô ≥"
    LOCATE , Col1 - 1: PRINT "¿ƒƒƒ¡ƒƒƒ¡ƒƒƒ¡ƒƒƒ¡ƒƒƒ¡ƒƒƒ¡ƒƒƒ¡ƒƒƒŸ";


LOCATE 1, 1: PRINT SPACE$(80);
LOCATE 1, 2: PRINT " ASCII - Codes                   * Osaitax *";
LOCATE 25, 1: PRINT SPACE$(80);
LOCATE 25, 2: PRINT msg$(131);
'################## CHARACTER-ARRAY #######################################
pi = 1
REDIM ascii$(7, 8)
FOR ascii = 128 TO 167
pu = pu + 1: ascii$(pi, pu) = CHR$(ascii)
IF pu = 8 THEN pu = 0: pi = pi + 1
NEXT ascii

FOR ascii = 224 TO 239
pu = pu + 1: ascii$(pi, pu) = CHR$(ascii)
IF pu = 8 THEN pu = 0: pi = pi + 1
NEXT ascii

   
keybd:
currrow = 1: currcol = 1
 DO
        DO                                      'Wait for key
            kbd$ = INKEY$

clock$ = TIME$
COLOR fore, back
LOCATE 25, 67: PRINT CHR$(179) + "  " + clock$;

COLOR back, fore
LOCATE currrow + Row1, (Col1 - 12) + (currcol * 4) + 8
PRINT " "; ascii$(currrow, currcol); " ";


LOOP UNTIL kbd$ <> ""
           
        SELECT CASE kbd$
           
            CASE CHR$(0) + "H"                              'Up Arrow
COLOR fore, back
     LOCATE currrow + Row1, (Col1 - 12) + (currcol * 4) + 8
PRINT " "; ascii$(currrow, currcol); " ";
currrow = (currrow + 5) MOD 7 + 1
           
            CASE CHR$(0) + "P"                              'Down Arrow
 COLOR fore, back
     LOCATE currrow + Row1, (Col1 - 12) + (currcol * 4) + 8
PRINT " "; ascii$(currrow, currcol); " ";
currrow = (currrow) MOD 7 + 1
           
            CASE CHR$(0) + "K", CHR$(0) + CHR$(15)          'Left or Shift+Tab
 COLOR fore, back
     LOCATE currrow + Row1, (Col1 - 12) + (currcol * 4) + 8
PRINT " "; ascii$(currrow, currcol); " ";
currcol = (currcol + 6) MOD 8 + 1

            CASE CHR$(0) + "M", CHR$(9)                     'Right or Tab
 COLOR fore, back
     LOCATE currrow + Row1, (Col1 - 12) + (currcol * 4) + 8
PRINT " "; ascii$(currrow, currcol); " ";
currcol = (currcol) MOD 8 + 1
           
              CASE CHR$(27)                                   'Esc
                finished = 1
               
            CASE CHR$(13)                                    ' Enter
              ax$ = ascii$(currrow, currcol)
              finished = 1
             
           CASE ELSE
            bell
        END SELECT

    LOOP UNTIL finished = 1

screenload

END SUB

SUB bell
SOUND 900, .5: SOUND 300, .5
END SUB

SUB CHangeDRiVE
ChDrv$ = UCASE$(LEFT$(Suchweg$(trans), 2))
IF ChDrv$ <> "" THEN SHELL ChDrv$

END SUB

SUB ChangeDriveTwo
ChDrv$ = UCASE$(LEFT$(Directory$, 2))
IF ChDrv$ <> "" THEN SHELL ChDrv$

END SUB

SUB checkcommandline (a$)
  
    tellme$ = LTRIM$(UCASE$(COMMAND$))
    tellme$ = RIGHT$(tellme$, 3)
    IF tellme$ = "" THEN GOTO fini

188 IF tellme$ = "GER" OR tellme$ = "DEU" THEN a$ = "1": GOTO fini
    IF tellme$ = "ENG" THEN a$ = "2": GOTO fini
    x = INSTR(tellme$, "?")
    IF x = 0 THEN GOTO fini
    SCREEN 0, 7, 0

helpscreen
   
    SYSTEM

fini:
END SUB

SUB ComNotFound

SCREEN 0, 7, 0: CLS
    PRINT "Command.com not found, please 'SET COMSPEC=' (DOS path) and retry..."
    PRINT
    bell
    SYSTEM

END SUB

SUB DiphtAdjust (IgnoreTax)
     SHARED k$, dipht, weed, a$
    
    
     IF k$ >= "A" AND k$ <= "Z" THEN 5350
     IF k$ >= "a" AND k$ <= "z" THEN 5350

     IF k$ = CHR$(225) THEN a$ = "ss": GOTO 5360
     IF k$ = CHR$(132) THEN a$ = "ae": GOTO 5360
     IF k$ = CHR$(142) THEN a$ = "Ae": GOTO 5360
     IF k$ = CHR$(148) THEN a$ = "oe": GOTO 5360
     IF k$ = CHR$(153) THEN a$ = "Oe": GOTO 5360
     IF k$ = CHR$(129) THEN a$ = "ue": GOTO 5360
     IF k$ = CHR$(154) THEN a$ = "Ue": GOTO 5360
   
     
     IF k$ > CHR$(127) AND k$ < CHR$(168) THEN 5350
     IF k$ > CHR$(223) AND k$ < CHR$(249) THEN 5350
     IF k$ > CHR$(47) AND k$ < CHR$(58) THEN dipth = 9: k$ = ""
     GOTO 5370
     'IF k$ = CHR$(128) OR k$ = CHR$(135) OR k$ = CHR$(155) THEN PreAlpha$ = "C": GOTO 5350
     'IF k$ = CHR$(130) OR k$ = CHR$(144) OR k$ = CHR$(137) OR k$ = CHR$(136) OR k$ = CHR$(138) THEN PreAlpha$ = "E": GOTO 5350
     'IF k$ = CHR$(131) OR k$ = CHR$(133) OR k$ = CHR$(143) OR k$ = CHR$(134) OR k$ = CHR$(160) OR k$ = CHR$(166) THEN PreAlpha$ = "A": GOTO 5350
     'IF k$ = CHR$(139) OR k$ = CHR$(140) OR k$ = CHR$(141) OR k$ = CHR$(161) THEN PreAlpha$ = "I": GOTO 5350
     'IF k$ = CHR$(150) OR k$ = CHR$(151) OR k$ = CHR$(163) THEN PreAlpha$ = "U": GOTO 5350
     'IF k$ = CHR$(147) OR k$ = CHR$(149) OR k$ = CHR$(162) OR k$ = CHR$(167) THEN PreAlpha$ = "O": GOTO 5350
     'IF k$ = CHR$(145) OR k$ = CHR$(146) THEN PreAlpha$ = "A": GOTO 5350
     'IF k$ = CHR$(164) OR k$ = CHR$(165) THEN PreAlpha$ = "N": GOTO 5350
     'IF k$ = CHR$(152) THEN PreAlpha$ = "Y": GOTO 5350
     dipht = 9: k$ = ""
   
5350 a$ = k$

5360 IF weed = 1 THEN weed = 0:
     IF dipht <> 9 THEN dipht = 1

5370 :
END SUB

SUB FinalScreen
     VIEW PRINT: CLS 0: SCREEN 0: WIDTH 80: COLOR 7, 0, 0: CLS
    
END SUB

SUB GatherRubbish
543 gather$ = INKEY$
    IF gather$ <> "" THEN 543
    
    END SUB

'defint A-Z
FUNCTION GetEntry$ (FileNum, EntryType) STATIC
  
   DO UNTIL EOF(FileNum)
      LINE INPUT #FileNum, entryline$
      
      IF entryline$ <> "" THEN

         TestCh$ = LEFT$(entryline$, 1)
         IF TestCh$ <> " " AND TestCh$ <> "." THEN EXIT DO
      END IF
   LOOP

   IF EOF(FileNum) THEN
      EntryType = EOFTYPE
      GetEntry$ = ""

   ELSE
      EntryName$ = RTRIM$(LEFT$(entryline$, 8))
      
      EntryExt$ = RTRIM$(MID$(entryline$, 10, 3))
      IF EntryExt$ <> "" THEN
         GetEntry$ = EntryName$ + "." + EntryExt$
      ELSE
         GetEntry$ = EntryName$
      
      END IF

      IF MID$(entryline$, 15, 3) = "DIR" THEN
         EntryType = DIRTYPE
     
      ELSE
         EntryType = FILETYPE
      END IF

   END IF

END FUNCTION

SUB helpscreen
   
    PRINT " OSAITAX v2.a, (C) 1992 Erich Habich"
    PRINT " -----------------------------------"
    PRINT " How to select a dictionary from the command line:"
    PRINT "         type "; : COLOR 15, 0: PRINT "OSAITAX GER"; : COLOR 7, 0: PRINT " to select German-English"
    PRINT "         type "; : COLOR 15, 0: PRINT "OSAITAX ENG"; : COLOR 7, 0: PRINT " to select English-German"
    PRINT
    PRINT "         Default:  OSAITAX ENG (just type OSAITAX)"
    PRINT
    PRINT " More selections with key "; : COLOR 15, 0: PRINT "F2(b)"; : COLOR 7, 0: PRINT ", depending on options installed..."
    PRINT
  

END SUB

SUB InitTrb
 IF Suchweg$(1) = "" AND Suchweg$(2) = "" THEN GOTO endo

CLOSE #1
IF Suchweg$(1) <> "" THEN OPEN "O", #1, Suchweg$(1) + "\" + dat$(1) + ".TRB": CLOSE #1
IF Suchweg$(2) <> "" THEN OPEN "O", #1, Suchweg$(2) + "\" + dat$(2) + ".TRB": CLOSE #1

endo:
END SUB

SUB InputInI (PathSpec$, FileSpec$(), PathAlt$)

PathSpec$ = UCASE$(LEFT$(Directory$, 3))

FOR Pull = 1 TO Connections
FileSpec$(Pull) = UCASE$(dat$(Pull)) + ".TRB"
NEXT Pull

IF Suchweg$(trans) = "" AND PathAlt$ <> "" THEN PathSpec$ = PathAlt$

ScanDir Result$, PathSpec$, Level, FileSpec$(), Row
KILL ROOT + ".*"

IF Suchweg$(1) <> "" THEN pathquery(1) = Yes ELSE pathquery(1) = 0
IF Suchweg$(2) <> "" THEN pathquery(2) = Yes ELSE pathquery(2) = 0

PathAlt$ = ""

END SUB

SUB InputLine (Get$, csr)

    PRINT ": ";
csr = CSRLIN: posi(csr) = POS(c)
710 ax$ = ""
715  '
    

    IF ax$ <> "" THEN 730
721  ax$ = INKEY$
 
COLOR back + 16, fore
    PRINT CHR$(95);
    LOCATE csr, posi(csr), 0: COLOR back, fore:
   GOTO 730

730  IF ax$ = "" THEN 715
    IF ax$ > CHR$(13) THEN 770
    IF ax$ = CHR$(13) AND wordi > 0 THEN PRINT " "; : GOTO 800
    IF ax$ = CHR$(13) AND wordi < 1 THEN 740 ELSE 745
740 bell
    GOTO 710
   
745 IF ax$ = CHR$(8) AND wordi > 0 THEN 750
    bell
    GOTO 710
750 CALL Lula(Lulu, ab$, posi(), csr, wordi, Skip(), place)
    GOTO 721

770 IF ax$ > CHR$(30) THEN 781
    IF ax$ = CHR$(27) THEN qw = CSRLIN: wq = POS(c): CALL asciibox(ax$): SplitScreen: LOCATE qw, wq
 IF ax$ = CHR$(27) THEN ax$ = "" ELSE 781
    
    GOTO 710
781 ax = LEN(ax$): IF ax > 1 THEN 721
    IF ger$ = "" AND wordi > 22 THEN bell: GOTO 721
    IF ger$ <> "" AND wordi > 19 THEN bell: GOTO 721
    
    PRINT ax$;
    csr = CSRLIN: posi(csr) = POS(c)
    ab$ = ab$ + ax$: wordi = wordi + 1
    
    IF ax$ = CHR$(13) THEN PRINT " "; : Lulu = LEN(ab$): ab$ = LEFT$(ab$, Lulu - 1): ab$ = ab$ + CHR$(32): GOTO 710
    
    GOTO 710
    

    
800 Get$ = RTRIM$(ab$)
    
END SUB

SUB InputPrompt
FOR x = 1 TO 135: LINE INPUT #1, msg$(x): NEXT x
      CLOSE #1

END SUB

SUB keys
    Source$(1) = "German": Target$(1) = "English"
    dat$(1) = "Ger-Eng": dat$(2) = "Eng-Ger"
  
    KEY OFF

END SUB

SUB langswitchscreen
CLS
VIEW PRINT
COLOR fore, back
LOCATE 1, 1: PRINT SPACE$(80);
LOCATE 1, 1: PRINT msg$(62)
LOCATE 25, 1: PRINT SPACE$(80);
LOCATE 25, 1
PRINT msg$(109);
COLOR back, fore
VIEW PRINT 2 TO 24
LOCATE 3
csr = 3
END SUB

SUB LineUpdate (text, strt, res$, bookmark, csr)
      VIEW PRINT: COLOR fore, back
      IF text = 0 THEN LOCATE 13
      IF text = 1 THEN LOCATE 9
      csr = CSRLIN
      IF strt = 0 AND res$ <> "Q" THEN PRINT SPACE$(80); : LOCATE csr - 1:
      PRINT msg$(27); : PRINT bookmark + 1;

END SUB

SUB Lula (Lulu, ab$, posi(), csr, wordi, Skip(), place)
    Lulu = LEN(ab$): ab$ = LEFT$(ab$, Lulu - 1): posi(csr) = posi(csr) - 1
    wordi = wordi - 1: PRINT " ";
    IF posi(csr) = 1 THEN csr = csr - 1: posi(csr) = Skip(place): place = place - 1: LOCATE csr, posi(csr)
    PRINT " "; : LOCATE csr, posi(csr)

END SUB

'DEFINT A-Z
FUNCTION MakeFileName$ (NUM) STATIC

   MakeFileName$ = ROOT + "." + LTRIM$(STR$(NUM))
   
END FUNCTION

SUB MakeNewDir
    
     PRINT : PRINT : PRINT msg$(122)
     PRINT " "; UCASE$(Directory$) + "\" + UCASE$(dat$(1))
     PRINT " "; UCASE$(Directory$) + "\" + UCASE$(dat$(2))

AtKey:
     at$ = UCASE$(INKEY$): IF at$ = "" THEN GOTO AtKey
     IF at$ = "Y" OR at$ = "J" OR at$ = "N" OR at$ = CHR$(32) THEN
     SOUND 2000, 1: GOTO AtOut
                     END IF
     bell
     GOTO AtKey
AtOut: IF at$ = "N" THEN GOTO fint

     Suchweg$(1) = UCASE$(Directory$) + "\" + UCASE$(dat$(1))
     Suchweg$(2) = UCASE$(Directory$) + "\" + UCASE$(dat$(2))
    
     MKDIR UCASE$(Directory$) + "\" + UCASE$(dat$(1))
     MKDIR UCASE$(Directory$) + "\" + UCASE$(dat$(2))
     
fint:

END SUB

SUB New (pep)
op = 0
IF pep = 1 THEN GOTO quot


 WHILE NOT EOF(2)
 LINE INPUT #2, reading$

IF op = 0 THEN OPEN "A", #1, Suchweg$(trans) + "\" + dat$(trans) + ".$$$": op = 1

 PRINT #1, reading$
 WEND


CLOSE #1: CLOSE #2
KILL Suchweg$(trans) + "\" + dat$(trans) + ".NEW"
NAME Suchweg$(trans) + "\" + dat$(trans) + ".$$$" AS Suchweg$(trans) + "\" + dat$(trans) + ".NEW"

quot:
END SUB

SUB OsaitaxIni (First, Second, pathquery())
First = 0: Second = 7
Source$(2) = Target$(1)
Target$(2) = Source$(1)

OPEN "I", #1, "OSAITAX.INI"

Retry:
IF EOF(1) THEN GOTO TheEnd
LINE INPUT #1, ini$
IF LEFT$(ini$, 1) = "'" OR LEFT$(ini$, 1) = " " OR LEFT$(ini$, 1) = "" THEN GOTO Retry
Jmp = Jmp + 1
IF Jmp = 1 THEN Source$(1) = ini$
IF Jmp = 2 THEN Target$(1) = ini$
IF Jmp = 3 THEN Suchweg$(1) = ini$
IF Jmp = 4 THEN Suchweg$(2) = ini$
IF Jmp = 5 THEN First = VAL(ini$)
IF Jmp = 6 THEN Second = VAL(ini$): GOTO TheEnd
GOTO Retry

TheEnd:
      Target$(2) = Source$(1): Source$(2) = Target$(1)
      dat$(1) = LEFT$(Source$(1), 3) + "-" + LEFT$(Target$(1), 3)
      dat$(2) = LEFT$(Source$(2), 3) + "-" + LEFT$(Target$(2), 3)

    Source$(2) = Target$(1)
    Target$(2) = Source$(1)

pathquery(1) = 1
pathquery(2) = 1

END SUB

SUB OutScreen
PRINT : PRINT msg$(36): PRINT : SLEEP 1: here = CSRLIN: LOCATE here: SYSTEM
END SUB

SUB ParseAsciiFile
     
      SHARED rc$, converted$, checking$, oversize, prebreak, ReadActive
      rc$ = MID$(reading$, OK, 1)
      IF MID$(reading$, OK, 2) = "  " THEN 50410
      IF rc$ = "," THEN 50370
      IF readlen > 255 THEN ReadActive = 0: oversize = Yes: GOTO 50410
     
      IF rc$ >= "A" AND rc$ <= "Z" THEN 50400
      IF rc$ >= "a" AND rc$ <= "z" THEN 50400
      IF rc$ >= "0" AND rc$ <= "9" THEN 50400
     
      IF OK = 1 THEN 50190
      IF rc$ = "." AND MID$(reading$, OK - 1, 1) = " " THEN 50410
      IF rc$ = "." THEN 50180 ELSE 50190
50180 IF MID$(reading$, OK - 1, 1) = " " THEN 50410 ELSE 50380
50190 IF rc$ = " " THEN 50370
      IF rc$ = "." AND MID$(reading$, OK + 1, 1) = "." THEN 50410
      IF rc$ = " " AND MID$(reading$, OK, 2) = "  " THEN 50410
      IF rc$ = " " AND MID$(reading$, OK + 1, 1) = " " THEN 50410
      IF rc$ = "-" AND checking$ = "-" THEN 50410
      IF rc$ = "'" AND checking$ = " " THEN 50410
      IF rc$ = "\" THEN rc$ = " ": GOTO 50370
      IF rc$ = "-" THEN 50216 ELSE 50229

50216 Sie = 0
     
      FOR sieve = readlen TO 1 STEP -1
      sieve$ = MID$(reading$, sieve, 1)
      IF sieve$ = " " THEN Sie = Sie + 1
      IF sieve$ = "-" THEN EXIT FOR
      NEXT sieve
      IF sieve$ = "-" AND readlen = OK + (Sie) THEN checking$ = " ": prebreak = Yes: GOTO 50410
      rc$ = " ": GOTO 50370
50229 IF rc$ = ";" THEN 50370
      IF rc$ = "'" AND checking$ = " " THEN 50410
      IF rc$ = "'" AND MID$(reading$, OK + 1, 1) = " " THEN 50410
      IF rc$ = "'" THEN 50370
      IF rc$ = "/" THEN rc$ = " ": GOTO 50370
      IF rc$ = CHR$(34) THEN rc$ = "": GOTO 50370
      IF rc$ = "(" THEN rc$ = " (": GOTO 50400
      IF rc$ = ")" THEN rc$ = ")": GOTO 50400
      IF rc$ = "." OR rc$ = "?" OR rc$ = ":" OR rc$ = "!" THEN 50370
      IF rc$ < CHR$(128) THEN 50410
50370 IF rc$ = " " AND checking$ = " " THEN 50410
50380 IF rc$ = "." AND checking$ = "." THEN 50410
      IF rc$ = "." AND checking$ = " " THEN 50410
50400 converted$ = converted$ + rc$: checking$ = rc$
50410 END SUB

     SUB ParseInput
     SHARED b$, L, p, k, SpaceCheck, Sign$, CoCheck, Comma(), HalfB(), HalfBr()
     SHARED Semi(), DoublePoint(), z, failparse
1111 L = LEN(a$): p = p + 1
     b$ = MID$(a$, p, 1)
 
     IF b$ < CHR$(128) THEN 1120
     IF b$ = "ö" THEN b$ = "Ue": GOTO 1120
     IF b$ = "é" THEN b$ = "Ae": GOTO 1120
     IF b$ = "ô" THEN b$ = "Oe": GOTO 1120
     IF b$ = "Å" THEN b$ = "ue": GOTO 1120
     IF b$ = "Ñ" THEN b$ = "ae": GOTO 1120
     IF b$ = "î" THEN b$ = "oe": GOTO 1120
     IF b$ = CHR$(225) THEN b$ = "ss": GOTO 1120
    
     IF SpaceCheck = 0 AND p > 1 THEN 1120
     'IF b$ = CHR$(128) OR b$ = CHR$(135) OR b$ = CHR$(155) THEN PreAlpha$ = "C": GOTO 1120
     'IF b$ = CHR$(130) OR b$ = CHR$(144) OR b$ = CHR$(137) OR b$ = CHR$(136) OR b$ = CHR$(138) THEN PreAlpha$ = "E": GOTO 1120
     'IF b$ = CHR$(131) OR b$ = CHR$(133) OR b$ = CHR$(143) OR b$ = CHR$(134) OR b$ = CHR$(160) OR b$ = CHR$(166) THEN PreAlpha$ = "A": GOTO 1120
     'IF b$ = CHR$(139) OR b$ = CHR$(140) OR b$ = CHR$(141) OR b$ = CHR$(161) THEN PreAlpha$ = "I": GOTO 1120
     'IF b$ = CHR$(150) OR b$ = CHR$(151) OR b$ = CHR$(163) THEN PreAlpha$ = "U": GOTO 1120
     'IF b$ = CHR$(147) OR b$ = CHR$(149) OR b$ = CHR$(162) OR b$ = CHR$(167) THEN PreAlpha$ = "O": GOTO 1120
     'IF b$ = CHR$(145) OR b$ = CHR$(146) THEN PreAlpha$ = "A": GOTO 1120
     'IF b$ = CHR$(164) OR b$ = CHR$(165) THEN PreAlpha$ = "N": GOTO 1120
     'IF b$ = CHR$(152) THEN PreAlpha$ = "Y": GOTO 1120


1120 IF b$ = "-" THEN b$ = " "
     IF b$ = CHR$(34) THEN b$ = ""

     IF b$ = " " AND SpaceCheck = 1 THEN k = 0: b$ = "": GOTO 1111
     IF b$ = " " THEN SpaceCheck = 1: k = 1: GOTO 1340
     IF b$ <> " " THEN SpaceCheck = 0
     IF b$ >= "a" AND b$ <= "z" THEN 1340
     IF b$ >= "A" AND b$ <= "Z" THEN 1340
     IF b$ >= "0" AND b$ <= "9" THEN 1340
     IF b$ = CHR$(168) OR b$ = CHR$(173) THEN b$ = "": GOTO 1340
     IF b$ >= CHR$(128) AND b$ <= CHR$(255) THEN 1340
     
     IF b$ = "?" THEN Sign$ = b$: GOTO 1340
     IF b$ = "'" AND p = 1 THEN b$ = "": GOTO 1330
     IF b$ = "'" THEN 1340
     IF b$ = "." THEN Sign$ = b$: GOTO 1340
     IF b$ = "!" THEN Sign$ = b$: GOTO 1340
     IF b$ = "," THEN 1290 ELSE 1300
1290 Comma(z + 1) = z + 1: CoCheck = 1: b$ = "": GOTO 1340
1300 IF b$ = ";" THEN Semi(z + 1) = z + 1: b$ = "": GOTO 1340
       IF b$ = "(" THEN
        HalfB(z) = z: b$ = "": GOTO 1340
       END IF
     IF b$ = ")" THEN HalfBr(z + 1) = z + 1: b$ = "": GOTO 1340
     IF b$ = ":" THEN DoublePoint(z + 1) = z + 1: b$ = "": GOTO 1340
     
1330 failparse = Yes
     b$ = ""
1340 END SUB

SUB PauseQuit (text, path$, file$, strt)
      IF text = 0 THEN LOCATE 13, 15
      IF text = 1 THEN LOCATE 9, 15
      PRINT msg$(25); ": ";
     
      IF LEN(path$ + file$) > 54 THEN
      PRINT file$;
     
      ELSE
     
      PRINT path$; file$;
      END IF
    
     COLOR back, fore: strt = 1

END SUB

SUB PositionView
      FOR QQ = 1 TO 24: PRINT : NEXT QQ
      LOCATE 4, 15: PRINT msg$(57): LOCATE 5, 15: PRINT msg$(58)
      IF text = 0 THEN VIEW PRINT: LOCATE 13
      IF text = 1 THEN VIEW PRINT: LOCATE 9
      COLOR fore, back: PRINT SPACE$(80);
      IF text = 0 THEN LOCATE 12
      IF text = 1 THEN LOCATE 8
      PRINT msg$(55);
      IF text = 1 THEN LOCATE 16: PRINT SPACE$(80);

END SUB

SUB Printo (I$)
     
     I$ = " " + I$: makefit = LEN(I$): uno = 1
     FOR make = 1 TO makefit
     OK$ = MID$(I$, make, 1)
   
     IF uno = 1 AND OK$ = " " AND make > 62 THEN PRINT #3, "": uno = 2
     IF uno = 2 AND OK$ = " " AND make > 124 THEN PRINT #3, "": uno = 3
     IF uno = 3 AND OK$ = " " AND make > 186 THEN PRINT #3, "": uno = 4
     IF uno = 4 AND OK$ = " " AND make > 248 THEN PRINT #3, "": uno = 5
     PRINT #3, OK$;
     NEXT make
     PRINT #3, ""
     PRINT #3, ""
     CLOSE #3

END SUB

SUB RestoreLine (fout$(), osign$, past)
'chr$(13) or (10)
     FOR pushout = 1 TO past
     ft$ = fout$(pushout)
     catch = INSTR(ft$, CHR$(13))
     lng = LEN(ft$)
     IF catch <> 0 THEN ft$ = RIGHT$(ft$, lng - 2): PRINT : PRINT " ";
    
     PRINT ft$;
     
     NEXT pushout
   
     PRINT osign$;

END SUB

SUB ScanDir (Result$, PathSpec$, Level, FileSpec$(), Row)
   
   TempSpec$ = MakeFileName$(Level)
Length = LEN(PathSpec$)
   IF Length > 3 THEN ScanSpec$ = LEFT$(PathSpec$, Length - 1) ELSE ScanSpec$ = PathSpec$
   LOCATE , , 0
   SHELL "DIR " + ScanSpec$ + ">" + TempSpec$
'   PRINT ScanSpec$
   FileNum = FREEFILE
   OPEN TempSpec$ FOR INPUT AS #FileNum
   DO
      DirEntry$ = GetEntry$(FileNum, EntryType)
      IF EntryType = FILETYPE THEN

         IF DirEntry$ = FileSpec$(1) THEN
          leng = LEN(PathSpec$)
          Suchweg$(1) = LEFT$(PathSpec$, leng - 1)
          
            EXIT DO
          END IF
         
        IF DirEntry$ = FileSpec$(2) THEN
          leng = LEN(PathSpec$)
          Suchweg$(2) = LEFT$(PathSpec$, leng - 1)
          
            EXIT DO
          END IF
     '
      ELSEIF EntryType = DIRTYPE THEN
         NewPath$ = PathSpec$ + DirEntry$ + "\"
               
         ScanDir Result$, NewPath$, Level + 1, FileSpec$(), Row
   END IF
   IF Result$ <> "" THEN GOTO finish
   LOOP UNTIL EntryType = EOFTYPE

finish:
   CLOSE #FileNum
END SUB

SUB screenload
VIEW PRINT
LOCATE 1, 1
CALL popimage(0, 80, 25)
VIEW PRINT 2 TO 24
END SUB

SUB screensave
VIEW PRINT
LOCATE 1, 1


CALL pushimage(0, 80, 25)

END SUB

SUB SetDirectory
    SHELL "cd >\path.tmp"
    OPEN "I", #1, "\path.tmp"
    INPUT #1, Directory$
    CLOSE #1: KILL "\path.tmp"

END SUB

  SUB ShowResult
  SHARED y, response$, esc, gof, creturn
  outstr$ = RTRIM$(tax$)
  esc = 0
  gof = 0
  IF HalfBr(m) = m THEN outstr$ = outstr$ + " )": gof = 1
  IF Semi(m) = m THEN outstr$ = outstr$ + ";": gof = 1
  IF DoublePoint(m) = m THEN outstr$ = outstr$ + ":": gof = 1
  IF Comma(m) = m THEN outstr$ = outstr$ + ",": gof = 1
  IF HalfB(m) = m THEN outstr$ = outstr$ + " (": gof = 1
  lenny = LEN(outstr$)
  IF y + (lenny + gof) > 69 THEN PRINT : PRINT " "; : creturn = Yes

    IF x$ = "" THEN outstr$ = UCASE$(outstr$): GOTO DisplayText
    IF m = 1 THEN outstr$ = UCASE$((LEFT$(outstr$, 1))) + RIGHT$(outstr$, lenny - 1)
   
DisplayText:
    PRINT outstr$ + " "; : y = POS(c)
    response$ = INKEY$

END SUB

SUB SortIt (OldRecord, Reduct, uu$, vv$, Xx$, oldtwo$, OldWord$, uu, newt$, NoAutomatic, CHK$, old$, u$, v$, x$)
    
     alpha$ = UCASE$(alpha$)  ': Ver$ = Alpha$
     IF update = 1 THEN memoris$(me) = ""
     FOR give = 1 TO OldRecord
     Reduct = Reduct + 1
     IF EOF(2) = -1 THEN 3001
     INPUT #2, uu$, vv$, Xx$
     IF OldWord$ = UCASE$(uu$) AND oldtwo$ = vv$ THEN 2990
     IF UCASE$(uu$) = OldWord$ THEN 2950
     IF vv$ = "" OR LEFT$(UCASE$(uu$), 1) <> alpha$ THEN GOSUB 11000: GOTO 2990
     ger$ = uu$: tax$ = vv$: newt$ = Xx$
     IF uu = 24 THEN COLOR back, fore: PRINT : uu = uu - 1: COLOR fore, back
     LOCATE uu, 33: COLOR fore, back: PRINT "1:                                            "; : LOCATE uu, 35: PRINT ger$; " - "; tax$; " "; : LOCATE uu, 79: PRINT newt$;

2890 LSET u$ = ger$
     LSET v$ = tax$
     LSET x$ = newt$
    
     PUT #1, Reduct
   
     OldWord$ = UCASE$(uu$): oldtwo$ = vv$
     GOTO 3000

2950 IF NoAutomatic = 0 THEN 2990
     COLOR back, fore: PRINT : PRINT msg$(83);
     LOCATE uu + 1, 33: COLOR fore, back
     PRINT "2:                                            "; : LOCATE uu + 1, 35
     PRINT uu$; " - "; vv$; : LOCATE uu + 1, 79: PRINT Xx$; : COLOR back, fore
     GOSUB 4860: IF at$ = "2" THEN 2990
     IF at$ = "A" THEN GOTO adder
     ger$ = uu$: tax$ = vv$: newt$ = Xx$
     bell

adder: Reduct = Reduct - 1
     doublei = doublei + 1
     GOTO 2890

2990 Reduct = Reduct - 1 ': OldRecord = OldRecord - 1
bell
     doublei = doublei + 1: COLOR fore, back
    
3000 uu$ = "": vv$ = "": Xx$ = "": NEXT give
3001     COLOR back, fore: PRINT : LOCATE , 2
     PRINT doublei; : PRINT msg$(13)

3030  CLOSE : KILL "sorted":
     GOTO SortEnd


11000 '######################### FILE CORRUPT ALERT!!! #####################
      LOCATE uu, 33: COLOR fore, back: PRINT "                                               "; : LOCATE uu, 34: PRINT msg$(72);
    
     FOR SOND = 1 TO 3
     SOUND 200, 1: SOUND 700, 2: SOUND 300, 1
     SOUND 650, 2: SOUND 400, 1: SOUND 600, 2
     NEXT SOND
     
      LOCATE uu, 33: COLOR fore, back: PRINT "1:                                  "; : LOCATE uu, 35: PRINT u$; : PRINT " - "; : PRINT v$;
      FOR QTW = 1 TO 1500: NEXT QTW
      RETURN

4860 at$ = UCASE$(INKEY$): IF at$ = "" THEN 4860
     IF at$ = "1" THEN RETURN
     IF at$ = "2" THEN RETURN
    
     IF at$ = "A" THEN
     test$ = vv$ + "/" + oldtwo$
    
     IF LEN(test$) > 20 THEN
     LOCATE uu, 33: COLOR fore, back
     PRINT "-------------------overflow--------------------";
     alarm
     SLEEP 2
     LOCATE uu, 33: COLOR fore, back
     PRINT "1:                                            ";
    LOCATE uu, 35: PRINT ger$; " - "; tax$; " "; : LOCATE uu, 79: PRINT newt$;
     GOTO 4860
     END IF

     ger$ = uu$: newt$ = "A": tax$ = test$
     LOCATE uu, 33: COLOR fore, back
     PRINT "1:                                            ";
    LOCATE uu, 35: PRINT ger$; " - "; tax$; " "; : LOCATE uu, 79: PRINT newt$;
     SLEEP 3
     RETURN
     END IF

     bell
     GOTO 4860

SortEnd: doublei = 0
END SUB

SUB SortWords
     NAME dat$(trans) + ".NEW" AS "NEWWORDS"
     SHELL "DICTSORT <NEWWORDS >SRTWORDS"
     NAME "SRTWORDS" AS dat$(trans) + ".NEW": KILL "NEWWORDS"

END SUB

SUB SplitScreen

VIEW PRINT 2 TO 24
IF vidsplit = 1 AND text = 0 THEN VIEW PRINT 14 TO 24
IF vidsplit = 1 AND text = 1 THEN VIEW PRINT 10 TO 16
IF WordProc = 1 AND ReadActive = 1 THEN VIEW PRINT 18 TO 24

END SUB

SUB SwapWhere
      IF where(3) < where(2) THEN SWAP where(3), where(2)
      IF where(2) < where(1) THEN SWAP where(2), where(1)
      IF where(2) > where(3) THEN SWAP where(2), where(3)
      IF where(1) > where(2) THEN SWAP where(1), where(2)
      where = where(1)
      IF where = 0 THEN where = where(2)
      IF where = 0 THEN where = where(3)

END SUB

SUB Switch
     IF trans = 1 THEN Swtch = 2
     IF trans = 2 THEN Swtch = 1
     trans = Swtch

END SUB

SUB TextEditWindow
 VIEW PRINT
 COLOR fore, back
 LOCATE 25, 1
 PRINT SPACE$(80);
 LOCATE 25, 1
 PRINT msg$(124);
 COLOR back, fore
 VIEW PRINT 18 TO 24
END SUB

SUB Titlescreen (Prpt$)
  
189 COLOR 0, 7, 0: CLS
    PRINT
    PRINT "            Osaitax v2.0 Language Programming, (C) 1992 Erich Habich         "
    PRINT "     This version: May 1992. Dual Language Version - Zweisprachige Ausgabe"

PRINT STRING$(80, 205)
  
    LOCATE 12
    PRINT "                       Press [1] for the english version,"
    PRINT
    PRINT "                    drÅcken Sie [2] fÅr die deutsche Fassung."

ReTitle:
190 a$ = INKEY$
    IF a$ = "" THEN 190
    trans = 1
191 IF a$ = "1" THEN Prpt$ = "prompt.eng": GOTO Bye
    IF a$ = "2" THEN Prpt$ = "prompt.ger": GOTO Bye
    bell
    GOTO ReTitle

Bye:
END SUB

SUB Toci (ger$, tax$, reccur, bad, active, rep, rejct, st, ync, mupf$, fout$(), osign$)

     ger$ = "": tax$ = "": reccur = 0
     bad = 0: active = 0: rep = no: rejct = 0
     IF st = 0 THEN 4384
     PRINT : PRINT : PRINT " ";
     FOR toc = 1 TO last
     
     ync = POS(c): IF ync = 1 THEN PRINT " ";
     mupf$ = fout$(toc)
     IF LEFT$(mupf$, 2) = CHR$(13) + CHR$(10) THEN mupf = LEN(mupf$): mupf$ = RIGHT$(mupf$, mupf - 2): pfmuc = 1
     IF ync > 70 THEN PRINT : PRINT " ";
     PRINT mupf$;
4381 NEXT toc: PRINT osign$
4384 '
END SUB

SUB trapdisable
   KEY(17) OFF
     KEY(18) OFF
    KEY(19) OFF
   KEY(20) OFF

END SUB

SUB trapenable
    
     KEY(17) ON
     KEY(18) ON
     KEY(19) ON
     KEY(20) ON

END SUB

SUB updatebar

VIEW PRINT
COLOR fore, back
LOCATE 25, 1
PRINT SPACE$(80);
LOCATE 25, 1
PRINT msg$(134);
COLOR back, fore


END SUB

SUB updateInfobar (totrej, totlast)
     SHARED alltime, allwords, perco, emit, time, beginning, wx, px
     
     COLOR fore, back: wx = CSRLIN: px = POS(c): VIEW PRINT
     LOCATE 1: PRINT SPACE$(80);
     IF perco = 0 THEN 2180
     IF last = 0 THEN 2180
    totrej = totrej + rej: totlast = totlast + last
     perc = 0: OU = INT((totrej / totlast) * 100): perc = 100 - OU: perco = 0

2180 'IF Source$(trans) = osrc$ AND coswi = 0 AND shelly = 0 AND Target$(trans) = ottr$ AND msg$(14) = omss$ AND msg$(mode) = omsg$ THEN 2190

     LOCATE 1, 1: PRINT SPACE$(80);
     LOCATE 1, 3: PRINT Source$(trans) + "-" + Target$(trans);
     LOCATE 1, 29: PRINT msg$(14); " ";
     IF mode <> 8 THEN PRINT msg$(mode);  ELSE PRINT "Update"
     'osrc$ = Source$(trans): ottr$ = Target$(trans): omss$ = msg$(14)
     'omsg$ = msg$(mode)

2190 IF optimax = 1 AND ex$ = "" AND mode <> 7 THEN LOCATE 1, 26: PRINT msg$(15); factor / turbofix; ": "; msg$(mode);
    
     IF ex$ = "ADD" OR mode = 7 THEN
     LOCATE 1, 63: PRINT "                "; : LOCATE 1, 53
     PRINT msg$(30); : LOCATE 1, 57: PRINT added;
     LOCATE 1, 64: PRINT alpha$; : LOCATE 1, 65: PRINT msg$(101);
     LOCATE 1, 72: PRINT record; : GOTO 2220
     END IF
    
     IF ex$ = "TRAIN" THEN LOCATE 1, 26: PRINT "                                                     "; : GOTO 2220
    
     IF ex$ = "" THEN
     LOCATE 1, 58: PRINT perc; "%";
     LOCATE 1, 67: PRINT CHR$(237) + ":";
     LOCATE 1, 69: PRINT " 0.000 ";
     IF alltime <> 0 AND allwords <> 0 THEN
     LOCATE 1, 69
     PRINT USING "##.### "; alltime / allwords
     END IF
    
     LOCATE 1, 76: PRINT msg$(110);
     GOTO 2220
     END IF

     LOCATE 1, 63: PRINT msg$(96); : COLOR fore + 16, back: PRINT "..."; : COLOR fore, back

2220 IF mode = 7 OR mode = 6 THEN 2230
     alltime = alltime + emit
'     langtime = langtime + emit
     IF last = 0 THEN 2225
     allwords = allwords + (last - rej)
2225 emit = 0: time = 0

2230 LOCATE 25, 1: PRINT SPACE$(80);
     LOCATE 25, 1
IF mode = 1 THEN PRINT msg$(99); : GOTO rout
IF mode = 9 THEN PRINT msg$(134); : GOTO rout

PRINT msg$(109);


rout:     COLOR back, fore
     beginning = 0
     VIEW PRINT 2 TO 24: LOCATE wx, px
END SUB

SUB UpStart (nowrite, per())
VIEW PRINT: CLS : PALETTE
    SCREEN 0, 0, 0
    Connections = 2: nowrite = 1
    turbofix = 3: Yes = 1: no = 0
  
    DIM per(9)
    per(1) = 33.33: per(2) = 16.66: per(3) = 11.11: per(4) = 8.33:
    per(5) = 6.66: per(6) = 5.55: per(7) = 4.76: per(8) = 4.16: per(9) = 3.7
  

END SUB

SUB vocablearn
SHARED alpha$, k$, a$, rubb, dipht, numbers
SHARED origin$(), ToFind$(), loops, Level, arrowpos, downlimit

'CLS


PRINT
PRINT "                   "; msg$(130)

PRINT STRING$(80, 196);

dif = 3: Level = dif * 5
downlimit = Level + 5
REDIM origin$(Level), ToFind$(Level)
RANDOMIZE TIMER
PRINT
CLOSE
PRINT
LOCATE 25, 1: COLOR fore, back: PRINT SPACE$(80); : COLOR back, fore
begin = 1
GOTO interlude
begin = 0

start:
VIEW PRINT 6 TO 24
'CLS 2

FOR loops = 1 TO Level
moreStart:
'###### RANDOM GENERATOR BLOCK ######
k$ = UCASE$(INKEY$): IF k$ = CHR$(27) THEN GOTO fin
 x = INT((387) * RND(1)) + 1

IF x < 31 THEN alpha$ = "a"            '########### RANDOM WEIGHTING #######
IF x > 30 AND x < 40 THEN alpha$ = "b"
IF x > 39 AND x < 44 THEN alpha$ = "c"
IF x > 43 AND x < 59 THEN alpha$ = "d"
IF x > 58 AND x < 97 THEN alpha$ = "e"
IF x > 96 AND x < 100 THEN alpha$ = "f"
IF x > 99 AND x < 111 THEN alpha$ = "g"
IF x > 110 AND x < 132 THEN alpha$ = "h"
IF x > 131 AND x < 164 THEN alpha$ = "i"
IF x > 163 AND x < 166 THEN alpha$ = "j"
IF x > 165 AND x < 167 THEN alpha$ = "k"
IF x > 166 AND x < 186 THEN alpha$ = "l"
IF x > 185 AND x < 195 THEN alpha$ = "m"
IF x > 194 AND x < 219 THEN alpha$ = "n"
IF x > 218 AND x < 248 THEN alpha$ = "o"
IF x > 247 AND x < 250 THEN alpha$ = "p"
IF x > 249 AND x < 251 THEN alpha$ = "q"
IF x > 250 AND x < 275 THEN alpha$ = "r"
IF x > 274 AND x < 307 THEN alpha$ = "s"
IF x > 306 AND x < 342 THEN alpha$ = "t"
IF x > 341 AND x < 356 THEN alpha$ = "u"
IF x > 355 AND x < 361 THEN alpha$ = "v"
IF x > 360 AND x < 373 THEN alpha$ = "w"
IF x > 372 AND x < 374 THEN alpha$ = "x"
IF x > 373 AND x < 387 THEN alpha$ = "y"
IF x > 386 THEN alpha$ = "z"


bb$ = LTRIM$(STR$(ASC(UCASE$(alpha$)))): IF LEN(bb$) = 2 THEN bb$ = "0" + bb$
OPEN "r", #1, Suchweg$(trans) + "\" + dat$(trans) + "." + bb$, 41
     FIELD #1, 20 AS u$, 20 AS v$, 1 AS x$
     GET #1, LOF(1)
     record = LOF(1) / 41
     
x = INT((record) * RND(1)) + 1
    
GET #1, x
origin$(loops) = u$: ToFind$(loops) = RTRIM$(v$)
lo = LEN(ToFind$(loops))
 IF lo < 2 THEN CLOSE : GOTO moreStart
CLOSE
NEXT loops
CLS 2
x = INT((Level) * RND(1)) + 1

tries = tries + 1
origin$(x) = RTRIM$(origin$(x))
choporigin = LEN(origin$(x))
fillin = 20 - choporigin

PRINT "                 ";
COLOR fore, back
PRINT origin$(x);
COLOR back, fore
PRINT STRING$(fillin, 196);

FOR loops = 1 TO Level
IF loops > 1 THEN PRINT SPC(40);  ELSE LOCATE , 41

PRINT ToFind$(loops)

NEXT loops
arrowpos = 6
oldpos = 6

HaveDone = 1

77 k$ = UCASE$(INKEY$)
      
clock$ = TIME$
COLOR fore, back
LOCATE 25, 67: PRINT CHR$(179) + "  " + clock$; : COLOR back, fore

        SELECT CASE k$
            CASE CHR$(0) + "H"                              'Up Arrow
                IF arrowpos > 6 THEN arrowpos = arrowpos - 1
            CASE CHR$(0) + "P"                              'Down Arrow
                IF arrowpos < downlimit THEN arrowpos = arrowpos + 1
        END SELECT
    
    nowpos = arrowpos

updater:
  IF nowpos < 7 THEN LOCATE nowpos, 38: PRINT CHR$(196); CHR$(196);
  IF nowpos > 6 THEN LOCATE 6, 38: PRINT CHR$(196); CHR$(191); : LOCATE nowpos, 39: PRINT CHR$(192);
  IF nowpos > 7 THEN LOCATE nowpos - 1, 39: PRINT CHR$(179);
  IF oldpos <> nowpos THEN LOCATE oldpos, 38: PRINT "   "; : COLOR back, fore: PRINT ToFind$(oldpos - 5): COLOR fore, back
 
  LOCATE nowpos, 40: PRINT CHR$(196); : COLOR fore, back: PRINT ToFind$(nowpos - 5): COLOR back, fore
  oldpos = nowpos
 
  IF rerun = 1 THEN rerun = 0: GOTO updater
  IF updateactive = 1 THEN GOTO endaf
 
  IF k$ = "" THEN 77
  IF k$ = CHR$(27) THEN GOTO fin
   IF k$ = CHR$(13) THEN GOTO endaf
   
GOTO 77


endaf:

trx = 1
IF updateactive = 1 AND nowpos - 5 = x THEN updateactive = 0: trx = 0: GOTO wum
IF nowpos - 5 = x THEN good = good + 1: updateactive = 0: GOTO wum

IF HaveDone = 1 THEN nogood = nogood + 1: bell: trx = 0: HaveDone = 0

IF nowpos - 5 > x THEN nowpos = nowpos - 1: updateactive = 1
IF nowpos - 5 < x THEN nowpos = nowpos + 1: updateactive = 1
rerun = 1
GOTO updater

wum:
wum = nogood + good
pers = good / wum * 100
updateactive = 0


interlude:
currentlinepos = CSRLIN
VIEW PRINT
COLOR fore, back
LOCATE 1, 1: PRINT SPACE$(65);
IF begin = 1 THEN begin = 0: GOTO dod
IF trx = 1 THEN txr = 0 ELSE txr = 1

dod:
LOCATE 1, 1: PRINT msg$(127);
LOCATE 1, 35
IF trx = 1 THEN PRINT " *** Ok! ***";
IF txr = 1 THEN PRINT msg$(128);
IF trx = 0 AND txr = 0 THEN PRINT "Osaitax v2.0";

LOCATE 1, 54: PRINT msg$(106);
LOCATE 1, 63
PRINT USING "###.## "; pers; : PRINT CHR$(37); " "; msg$(129); tries;

IF trx = 1 THEN SLEEP 1: trx = 0: GOTO dod
IF txr = 1 THEN txr = 0: SLEEP 5: GOTO dod
LOCATE 25, 1: PRINT " "; msg$(131);
COLOR back, fore
VIEW PRINT 2 TO 24
LOCATE currentlinepos
GOTO start

fin:

KEY(11) OFF
KEY(14) OFF
KEY(15) OFF
KEY(16) OFF

currentlinepos = CSRLIN

VIEW PRINT
CLS


COLOR fore, back: LOCATE 25, 1, 0
PRINT SPACE$(80); : COLOR back, fore
VIEW PRINT 2 TO 24

'LOCATE 1



LOCATE 2


'PRINT
END SUB

SUB WhatSort
     PRINT msg$(98); " ";
2615 alpha$ = UCASE$(INKEY$): IF alpha$ = "" THEN 2615
     IF alpha$ > "Z" OR alpha$ < "A" THEN 2635
     PRINT alpha$
     GOTO enda:

2635 bell
     GOTO 2615
enda:
END SUB

SUB YNInkey (radi)
    
     SSS = CSRLIN: IF radi = 1 THEN LOCATE SSS - 1
   
4780 at$ = UCASE$(INKEY$)
     IF at$ = "J" OR at$ = "Y" THEN 4850
     IF at$ = CHR$(13) THEN 4850
     IF at$ = "N" THEN LOCATE , 73: PRINT msg$(29); : GOTO 4855
     IF at$ <> "" THEN bell
     GOTO 4780

4850 LOCATE , 73: PRINT msg$(28);
    
     at$ = "I"

4855 LOCATE SSS

END SUB

