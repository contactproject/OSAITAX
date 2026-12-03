DECLARE SUB ChangeLanguageScreen ()
DECLARE SUB WriteScreen ()
DECLARE SUB ShowFiles (ath$)
DECLARE SUB TranslateSetUp ()
DECLARE SUB filemenu (path$)
DECLARE SUB GetTurbo ()
DECLARE SUB index (csa!, letters!, data$())
DECLARE SUB whatletters (gotletter$(), letters, data$())
DECLARE SUB updatebar ()
DECLARE SUB TextEditWindow ()
DECLARE SUB langswitchscreen ()
DECLARE SUB screensave ()
DECLARE SUB screenload ()
DECLARE SUB bell ()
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
DECLARE SUB OutScreen ()
DECLARE SUB PauseQuit (text!, path$, file$, strt!)
DECLARE SUB LineUpdate (text!, strt!, res$, bookmark!, csr!)
DECLARE SUB Toci (ger$, Tax$, reccur!, bad!, active!, rep!, rejct!, st!, ync!, mupf$, fout$(), osign$)
DECLARE SUB UpStart (nowrite!, per!())
DECLARE SUB SortIt (OldRecord!, Reduct!, uu$, Vv$, Xx$, OldTwo$, OldWord$, uu!, newt$, NoAutomatic!, CHK$, old$, u$, v$, x$)
DECLARE SUB keys ()
DECLARE SUB ComNotFound ()
DECLARE SUB SetDirectory ()
DECLARE SUB Lula (Lulu!, ab$, posi!(), csr!, wordi!, Skip!(), place!)
DECLARE SUB SwapWhere ()
DECLARE SUB InputPrompt ()
DECLARE SUB CHangeDRiVE ()
DECLARE SUB vocablearn ()
DECLARE SUB DiphtAdjust (IgnoreTax!)
DECLARE SUB updateInfobar (totrej!, totlast!)
DECLARE SUB GatherRubbish ()
DECLARE SUB ParseAsciiFile ()
DECLARE SUB ParseInput ()
DECLARE SUB ShowResult ()
DECLARE SUB InputInI (PathSpec$, FileSpec$(), PathAlt$)
DECLARE SUB blank ()
DECLARE SUB ColorSwitch (currrow!, currcol!)
DECLARE FUNCTION MakeFileName$ (NUM)
DECLARE FUNCTION GetEntry$ (FileNum, EntryType)
DECLARE FUNCTION closebox% ()
DECLARE FUNCTION openbox% (boxdetails%(), style$, shadowflag%, modeflag%)
COMMON SHARED OK, rc$, msg$(), checking$, reading$, readlen, converted$
COMMON SHARED Tax$, x$, m, a$, prebreak, ReadActive, oversize, text
COMMON SHARED HalfBr(), Semi(), DoublePoint(), Comma(), HalfB(), wordproc
COMMON SHARED beginning, mode, gada, fore, back, loggi, newloggi, learning
COMMON SHARED shutdown, l, p, K, B$, CoCheck, Sign$, z, y, response$, esc, gof
COMMON SHARED creturn, outstr$, yes, no, perco, last, perc, rej, osrc$, coswi
COMMON SHARED shelly, omss$, omsg$, ottr$, ex$, added, factor, vidsplit
COMMON SHARED turbofix, emit, record, alltime, allwords, time, ranta
COMMON SHARED Directory$, suchweg$(), trans, newbook, makebook, optimax
COMMON SHARED target$(), dat$(), source$(), fi, nunder, NUM, at$, glang$, uu
COMMON SHARED wx, px, K$, weed, Dipht, rubb, alpha$, CHDRV$, numbers
COMMON SHARED Origin$(), ToFind$(), loops, Level, arrowpos, downlimit
COMMON SHARED pull, Connections, where, where(), posi(), Skip(), per(), ger$
COMMON SHARED memoris$(), me, Update, pathquery(), pep, ax$
REM $DYNAMIC

ON ERROR GOTO enoughmemory
OPTION BASE 0
DIM SHARED boxone%(6), boxtwo%(6), boxthree%(6), boxfour%(6), boxfive%(6)
CONST false = 0, true = NOT false

CONST EOFTYPE = 0, FILETYPE = 1, DIRTYPE = 2, ROOT = "TWH"
    PLAY "MB"
    StartInit = 1: Level = 1: Row = 3: beg = 1

CALL UpStart(nowrite, per())
REDIM opti$(1, 1), opti(1, 1), fout$(1), msg$(135), source$(2), dat$(2)
REDIM w$(50), FIND(26), Comma(50), HalfB(50), HalfBr(50), Semi(50)
REDIM teach$(50), DoublePoint(50), posi(24), Skip(24), target$(2), data$(1)
REDIM suchweg$(2), dat$(2), pathquery(2), FileSpec$(2)

keys

KEY 17, CHR$(0) + CHR$(56)
ON KEY(17) GOSUB AltKey

KEY 18, CHR$(32) + CHR$(56)
ON KEY(18) GOSUB AltKey

KEY 19, CHR$(64) + CHR$(56)
ON KEY(19) GOSUB AltKey

KEY 20, CHR$(96) + CHR$(56)
ON KEY(20) GOSUB AltKey

LOCATE , , 0

    beginning = 1
   COLORCHOICE = 1

' CALL checkcommandline(a$)

CALL Titlescreen(Prpt$)

ON ERROR GOTO 260: tim = TIMER: time = 0
    
    
     SCREEN 2: DEF SEG = &HB800
     BLOAD "osaitax.cga", 0
     GOTO 255

251 ComNotFound


255 ON ERROR GOTO 251         'set directory
    SetDirectory
    GOSUB 60000: GOTO 270

260 KEYP = 1: PRINT : PRINT " loading..."
    RESUME 255

265 IF ERR = 53 OR ERR = 76 THEN pathquery(trans) = 0
    RESUME NEXT

270 ON ERROR GOTO 265
   
CALL OsaitaxIni(First, Second, pathquery())

    GOSUB ChkThere: Switch: GOSUB ChkThere: Switch
   
    CLOSE

    WHILE time < 5
    ZE = TIMER: time = (ZE - tim)
    WEND
   
    GOTO 410

290  '##################### OPEN INPUT SRT FILES ##############################
    REDIM memoris$(255), LEARN$(255), gotletter$(255)
    CLOSE #3: OPEN "I", #3, suchweg$(trans) + "\" + dat$(trans) + ".SRT"
    FOR me = 1 TO 255
    INPUT #3, memoris$(me), LEARN$(me), gotletter$(me)
    NEXT me
    CLOSE #3: IF loggi = 1 THEN GOSUB 6100
    RETURN
     
360 '####################### WAIT FOR KEYPRESS ELSE AFTER 30 SEC. GO ######
'    GOSUB 2340
'370 a$ = UCASE$(INKEY$)
'    IF a$ = "" THEN 390 ELSE 410
'390 GOSUB 2350: IF time > 30 THEN 410
'   GOTO 370
    SLEEP 30
410 time = 0
    
    IF beginning = 1 THEN CLS : GOSUB 570
    IF beginning = 0 THEN RETURN
    '
   
    '#################### COLOR SWITCH SUBROUTINE ############################
420 'CALL ColorSwitch

    IF vidsplit = 1 AND text = 0 THEN VIEW PRINT 14 TO 24: IF beginning = 0 THEN RETURN
    IF vidsplit = 1 AND text = 1 THEN VIEW PRINT 10 TO 16: IF beginning = 0 THEN RETURN
    VIEW PRINT 2 TO 24: IF beginning = 0 THEN RETURN
    GOTO 550
   

    '################ STRING-FORMATTING  OF OUTSTRING FOR DISPLAY #############
   
440 GOSUB 2350
    CALL ShowResult
    
    IF m <= 1 THEN creturn = 0
    IF creturn = yes THEN outstr$ = CHR$(13) + CHR$(10) + outstr$: creturn = 0
    IF gof = 0 THEN fout$(m) = outstr$: IF m = last THEN 531 ELSE fout$(m) = fout$(m) + " "
    IF gof = 1 THEN fout$(m) = outstr$ + " ": gof = 0

531 IF newloggi = no THEN 540
    GOSUB 532: GOTO 540
   
532 IF learning = 1 OR teach$(m) = "" OR teach$(m) < "A" THEN RETURN 540
    IF newi = 0 THEN REDIM newi$(50)
    newi = newi + 1
    fi = fi + 1: filnew = filnew + 1
    newi$(newi) = teach$(m)
    IF newi = 50 THEN 533
    IF m <> last THEN RETURN 540
   
533 CLOSE #3
    OPEN "A", #3, suchweg$(trans) + "\" + dat$(trans) + ".NEW"
    FOR newwordout = 1 TO newi
    PRINT #3, newi$(newwordout)
    NEXT newwordout
    CLOSE #3: newi = 0: ERASE newi$
    IF res$ = CHR$(27) THEN RETURN
    RETURN 540

540 m = m + 1: csr = CSRLIN: oldi = csr: POSIT = 0: res$ = ""
    IF response$ <> "" THEN GOSUB 541
    RETURN
   
541 res$ = UCASE$(response$)
    IF gada <> 5 THEN RETURN
    IF res$ = CHR$(32) THEN GOSUB 2350: mite = mite + time: SLEEP: gather$ = INKEY$: GOSUB 2340: RETURN
    IF res$ = CHR$(27) THEN esc = csr: GOSUB 533: GOSUB 2350: emit = time + mite: mite = 0: RETURN 53000

542 CALL GatherRubbish
    RETURN
    '
    '
    ' ################### INITIAL SCREEN SETUP ################################
550 mode = 1: SCREEN 0, 0, 0: WIDTH 80: CLS : GOSUB 2160: GOSUB 2340: GOSUB 570: LOCATE 2, , 0
    GOSUB 7000: IF optimax = no THEN pt = 1: PRINT : GOTO 10000
    PRINT : GOTO 640
    '
    '
    '
564 ' ########################### COLOR SWITCHING MAIN ROUTINE ################
570 IF COLORCHOICE = 0 THEN fore = First: back = Second
    IF COLORCHOICE = 1 THEN fore = Second: back = First
    
IF beginning = 1 THEN SCREEN 0, 0, 0

620 COLOR back, fore, 8: FOR QQ = 1 TO 24: PRINT SPACE$(80); : NEXT QQ: LOCATE 2: PRINT
    
RETURN
    '
    '
    '
    '####################### INPUT ROUTINE MAIN PROGRAM #######################
640 GatherRubbish: dummy = FRE("")
    a = 0: E = 0: F = 0: G = 0: H = 0: I = 0: J = 0: l = 0
    O = 0: p = 0: Q = 0: R = 0: S = 0: T = 0: u = 0: v = 0
    w = 0: x = 0: Sign$ = "": currrow = 0: currcol = 0
    m = 1: place = 0: pt = 0
    I$ = ""
    K$ = "": sort$ = ""
    a$ = "": ab$ = "": time = 0: last = 0: Accept = no: StartInit = 0
    csr = CSRLIN
    IF vidsplit = 0 THEN IF csr > 22 THEN PRINT : LOCATE 23
    ger$ = "": old$ = "": Tax$ = "": wordi = 0
    IF text = 0 THEN 700
   
    'hook for wordprocessing
    IF text = 1 AND ReadActive = 1 THEN wordproc = 1 ELSE wordproc = 0: wrp = 0: prw = 0

    IF wordproc = 1 THEN
    trapdisable
    
    wrp = CSRLIN: TextEditWindow
    IF prw <> 0 THEN LOCATE prw
    GOSUB 705: PRINT : PRINT
    prw = CSRLIN: updatebar: wordproc = 0: csr = wrp
    END IF

700 IF ReadActive = 1 THEN RETURN

705 PRINT ">";

710 ax$ = ""
715 csr = CSRLIN: posi(csr) = POS(c)
    IF posi(csr) = 1 THEN PRINT " "; : place = place + 1: Skip(place) = 80: GOTO 715


720 IF ReadActive = 1 AND wordproc = 0 THEN 725
    IF wordproc = 0 THEN trapenable
'IF ax$ <> "" THEN 730
    
721 ax$ = INKEY$
 
COLOR back + 16, fore
    PRINT CHR$(95);
    LOCATE csr, posi(csr), 0: COLOR back, fore:
    GOTO 730

725 IF THATS > 0 THEN 726 ELSE THATS = LEN(BA$)
726 enter = enter + 1: ax$ = MID$(BA$, enter, 1): IF enter > 256 THEN RETURN
730 IF currrow > 0 THEN 772
    IF ax$ = "" THEN 715
    IF ax$ > CHR$(19) THEN 770
    IF ax$ = CHR$(13) AND wordi > 0 THEN ax$ = ".": GOTO 770
    IF ax$ = CHR$(13) AND wordi < 1 THEN 740 ELSE 745
740 IF wordproc = 0 THEN bell: GOTO 710
    IF wordproc = 1 THEN Accept = yes: csr = CSRLIN: CALL RestoreLine(fout$(), osign$, past): GOTO 871
745 IF ax$ = CHR$(8) AND wordi > 0 THEN 750
    bell
    GOTO 710
750 CALL Lula(Lulu, ab$, posi(), csr, wordi, Skip(), place)
    GOTO 721

770 IF ax$ > CHR$(30) OR ax$ = CHR$(27) THEN 781
    IF wordproc = 1 THEN bell: ax$ = "": GOTO 720

772 IF currrow > 0 THEN
     trapdisable
      IF currcol = 1 THEN
      
       IF currrow = 1 THEN
       TranslateSetUp
       allwords = 0: alltime = 0: totrej = 0: totlast = 0
       'GOSUB 2160:
       GOTO 50000
       END IF
      
       IF currrow = 2 THEN
       WriteScreen
       GOTO 6000
       END IF

       IF currrow = 3 THEN blank: LOCATE csr - 1: gada = 0: loggi = 0: text = 0: CLOSE #3: GOTO 1490
       IF currrow = 4 THEN gada = 4: GOSUB 10010: PRINT msg$(113): COLOR back, fore: newloggi = yes: GOSUB changeall: learning = 0: GOTO 1490
       IF currrow = 5 THEN blank: LOCATE csr - 1: newloggi = no: GOTO 1490
      
       IF currrow = 6 THEN
     learning = 1: REDIM nada$(100): newloggi = no: loggi = 0
     path$ = suchweg$(trans) + "\": file$ = dat$(trans) + ".NEW":
     ReadActive = 1: mode = 9: prep = 1: text = 0: mush = 1
     GOSUB 2160: ON ERROR GOTO 5040: GOTO 50040
     END IF
       
        IF currrow = 7 THEN
          screensave
     VIEW PRINT: COLOR 7, 0: CLS : CLOSE #3
     ON ERROR GOTO 5020: GOSUB 2102: PRINT msg$(21); : SHELL: CLS
     screenload
     LOCATE csr, posi(csr)
     currrow = 0: currcol = 0
     GOSUB 6100
     IF errormes <> 0 THEN LOCATE errormes: errormes = 0: GOTO 1490
     GOTO 720
        END IF
      IF currrow = 8 THEN ex$ = "shut": CLOSE #1: GOTO 2100
     END IF
       
        IF currcol = 2 THEN
                IF currrow = 1 THEN
                alltime = 0: allwords = 0: totrej = 0: totlast = 0
                ChangeLanguageScreen
                GOTO 1090
                END IF
        IF currrow = 3 THEN 3080
        IF currrow = 4 THEN 1060
        IF currrow = 5 THEN 2520
        IF currrow = 6 THEN currcol = 0: currrow = 0: GOTO 2550
        IF currrow = 7 THEN GOTO nolearn
        END IF

      IF currcol = 3 THEN
        IF currrow = 1 THEN blank: shutdown = 1: GOSUB 4400: GOTO 1490
        IF currrow = 2 THEN GOTO globalsend
        IF currrow = 3 THEN 4530
        IF currrow = 4 THEN 3150
        IF currrow = 5 THEN GOTO singlesort
         END IF
     
         IF currcol = 4 THEN
         IF currrow = 1 THEN 1010
         IF currrow = 2 THEN pt = 0: GOTO 10000
         IF currrow = 3 THEN blank: GOTO noturbo
         END IF
      currcol = 0: currrow = 0: GOTO 720
        END IF
    

781 IF ax$ = CHR$(27) THEN qw = CSRLIN: wq = POS(c): CALL asciibox(ax$): SplitScreen: LOCATE qw, wq
 IF ax$ = CHR$(27) THEN ax$ = "": GOTO 720
  
   ax = LEN(ax$): IF ax > 1 THEN 720
    IF wordi > 256 THEN bell: GOTO 720
    
    PRINT ax$;
    csr = CSRLIN: posi(csr) = POS(c)
    ab$ = ab$ + ax$: wordi = wordi + 1
    IF ax$ = CHR$(32) AND posi(csr) > 62 THEN place = place + 1: Skip(place) = POS(c) - 1: PRINT : PRINT " "; : GOTO 710
    IF ax$ = CHR$(13) THEN PRINT " "; : Lulu = LEN(ab$): ab$ = LEFT$(ab$, Lulu - 1): ab$ = ab$ + CHR$(32): GOTO 710
    IF ax$ = CHR$(46) THEN 870
    IF ax$ = CHR$(33) THEN 870
    IF ax$ = CHR$(63) THEN 870
    GOTO 710

870 I$ = ab$
871 IF wordproc = 1 THEN GOSUB 2471: Accept = 0: RETURN

875 a$ = I$
    perco = 1
    GOTO 1105
   
    '####################### RESPOND FUNCTION KEYS ##########################
970 GOSUB 2550: GOTO 1490

1010 IF COLORCHOICE = 1 THEN Swtch = 0
     IF COLORCHOICE = 0 THEN Swtch = 1
     COLORCHOICE = Swtch
     GOSUB 570: coswi = 1: GOSUB 2160: coswi = 0: GOTO 640

1060 record = 0

    GOSUB 1780
     ex$ = "": mode = 1: GOSUB 2160: GOTO 1490

1090 GOSUB 3079
     GOSUB 7000
       IF totaword > 699 AND optimax = no THEN pt = 1: PRINT : GOTO 10000
     GOTO 1490

1100 GOSUB 3140: GOTO 1490

1105 '########### DISASSEMBLY OF INPUT IN INTEGERS AND REJECT INVALIDS ######
  IF LEFT$(a$, 1) = "(" THEN a$ = " (" + a$

1110 CALL ParseInput
     IF Failparse = yes THEN Failparse = no: GOTO 1640
     IF OldCoCheck = 1 AND K = 0 THEN
     K = 1: p = p - 1
      END IF
     OldCoCheck = 0
  ' ##### DIS- AND REASSEMBLE STRING / SEPARATION OF STRING INTO WORDS #####
     vor$ = vor$ + B$
     LA = LEN(vor$): ABZUG = LA - 1: IF II = 1 THEN 1640
     IF LA = 0 THEN 1110
     sort$ = LEFT$(vor$, ABZUG)
     IF CoCheck = 1 THEN OldCoCheck = 1
     CoCheck = 0
     IF p = l THEN 1410
     IF K = 1 THEN 1410
     GOTO 1110
1410 z = z + 1
     v = v + 1
     IF v = 51 GOTO 1630
     K = 0
     IF csr = 0 THEN csr = CSRLIN
     IF vidsplit = 1 THEN LOCATE vididown ELSE LOCATE csr
     IF z = 51 THEN z = 1
     d = d + 1
     xlen = LEN(sort$): IF xlen < 2 THEN 1480
     IF MID$(sort$, xlen, 1) = "'" THEN sort$ = LEFT$(sort$, xlen - 1)
 
1480 IF sort$ <> "" THEN w$(z) = sort$: last = d
     vor$ = "": sort$ = "": IF p = l THEN PRINT : GOTO 2270
     GOTO 1110
1490 '###################### SETUP FOR RE-ENTRY ############################
     
1500  LW$ = "": CO = 0: alpha$ = "": vor$ = "": uu = 0: d = 0: a = 0
     REDIM w$(50), Semi(50), HalfB(50), HalfBr(50), DoublePoint(50), Comma(50)
     record = 0: newrecord = 0: radi = 0: x$ = ""
     IF shutdown = 1 THEN RETURN
     IF learning = 1 THEN GOSUB 4300
     IF loggi = 1 AND text = 0 AND learning = 1 THEN GOSUB 2471
     IF ReadActive = 1 THEN mode = 9: GOTO 1530
     mode = 1:
     gada = 0
1530 weed = 0: ex$ = ""
    GOSUB 2160
    REDIM teach$(50)
    
     m = 0: PRINT
     z = 0: K = 0: rej = 0: REDIM posi(80), Skip(4)
     GOTO 640
     
     '############# REJECT MESSAGES ############################

1630 PRINT : PRINT msg$(54): GOSUB 1650: GOTO 1490
1640 PRINT : PRINT msg$(100): GOSUB 1650: GOTO 1490
1650 bell
     Sign = 0: z = 0: K = 0: PRINT : RETURN
     
1680 '###################### OPEN RANDOM ACCESS FILE ###########################
     alpha$ = UCASE$(LEFT$(w$(m), 1))
     CALL index(csa, letters, data$())
     IF csa = 0 THEN RETURN
     IF prep = 1 THEN RETURN

1703 IF old$ = alpha$ THEN RETURN
     'IF m > last THEN RETURN
1720 '
1730 CLOSE #1: ON ERROR GOTO 5025
1745 bb$ = LTRIM$(STR$(ASC(alpha$)))
     IF LEN(bb$) = 2 THEN bb$ = "0" + bb$
     OPEN "r", #1, suchweg$(trans) + "\" + dat$(trans) + "." + bb$, 41
     FIELD #1, 20 AS u$, 20 AS v$, 1 AS x$
     ON ERROR GOTO 5040
     record = CINT(LOF(1) / 41)
     old$ = alpha$: RETURN
     
     '#################### INPUT VOCABULARY FOR APPEND AS #1 #################
1780 GOSUB 2510
     mode = 2: ex$ = "ADD": PRINT : PRINT msg$(53): PRINT : old$ = "@@@@"
     GOSUB 290

1790 GOSUB 2160
     LOCATE , 2
     PRINT source$(trans);
     IgnoreTax = 0: ger$ = ""
     CALL InputLine(Get$, csr)                                    'LINE INPUT ; ": ", ger$:
     ger$ = Get$
     GOSUB 3820

1800 LOCATE , 35
     PRINT target$(trans);
     IgnoreTax = 1
     CALL InputLine(Get$, csr)                                    'LINE INPUT ; ": ", tax$
     Tax$ = Get$
     GOSUB 3960
     radi = 1: LOCATE , 65: PRINT msg$(102): li = CSRLIN
     GOSUB 4770: IF at$ = "I" THEN 1910
     GOTO 1790

1840 IF record = 0 THEN record = 1
     LSET u$ = ger$: ger$ = ""
     LSET v$ = Tax$
     LSET x$ = CHR$(caseselected)
     PUT #1, record
     added = added + 1
    
     IF learning = 1 AND mode <> 2 THEN
     GOSUB 3060: SendDic = yes: radi = 0
    
     RETURN
     END IF

     LOCATE , 66: li = CSRLIN: PRINT msg$(103): IF li > 23 THEN li = li - 1
     GOSUB 4770
     IF at$ = "I" THEN 1900
     GOSUB 3060: SendDic = yes: GOSUB 2050
     GOSUB 290
     CALL whatletters(gotletter$(), letters, data$())
     CLOSE #1: RETURN
1900 SendDic = yes: LOCATE li: GOTO 1790

1910 alpha$ = UCASE$(LEFT$(ger$, 1))
     GOSUB 3060: SendDic = yes: IF old$ = alpha$ THEN 1960
     GOSUB 1720
1960 record = record + 1: GOTO 1840
     LOCATE , 49: PRINT msg$(99): bell: GOTO 1790
     

2050 CLOSE #3: OPEN "O", #3, suchweg$(trans) + "\" + dat$(trans) + ".SRT"
     FOR me = 1 TO 255
     WRITE #3, memoris$(me), LEARN$(me), gotletter$(me)
     NEXT me
     OUTCH = 0: CLOSE #3
     IF loggi = 1 THEN GOSUB 6100
     RETURN

2100 CALL FinalScreen
    
2101 GOSUB 3093
     IF filnew > 0 THEN PRINT filnew; msg$(38)
     ON ERROR GOTO 5040: GOSUB 2102: GOTO 2103
    

2102 CALL ChangeDriveTwo
     CHDIR Directory$: RETURN
    
2103 CALL OutScreen
     
     
    
     ' ################ UPDATE OF INFOBAR AT BOTTOM #####################
2160 CALL updateInfobar(totrej, totlast)
    
     GOSUB 420
     IF ranta = 1 THEN RETURN
     IF wx = 1 THEN wx = 2
     LOCATE wx, px: RETURN
    
     '################### SETUP FOR PARSE AND DISPLAY OF OUTSTRING #########
2270 m = 1: CONTROL = 0: ON ERROR GOTO 5040
     CLOSE #1: IF vidsplit = 0 THEN PRINT
     acc$ = "": fur = 0
     PRINT " ";
     REDIM teach$(50), fout$(last)
     GOSUB 2340
     GOSUB 1680: GOTO 2370

2340 tim = TIMER: RETURN
2350 ZE = TIMER: time = (ZE - tim)
     RETURN

     '################################ BEGIN PARSING #########################
2370 SKIPPY = 0: optima = 0: IF prep = 1 THEN Tax$ = w$(m): GOTO 2420
     IF optimax = 1 THEN 2373 ELSE 2374
2373 GOSUB 10200

2374 longi = LEN(w$(m)): Tax$ = w$(m): IF optima = 0 THEN optima = 1
     IF longi > 20 THEN longi = 20: w$(m) = LEFT$(w$(m), 20)
     IF csa = 0 THEN 2420
     
2380 eh$ = UCASE$(w$(m))
     FOR FIND = optima TO record
     GET #1, FIND
     wp$ = LEFT$(UCASE$(u$), longi)

2390 IF eh$ = wp$ THEN 2440
     IF SKIPPY = 1 OR optimax = 0 THEN 2400
     IF eh$ < wp$ THEN optima = opti(csa, factor - 1): SKIPPY = 1: GOTO 2380
2400 NEXT FIND

2420 rej = rej + 1: old$ = "": x$ = "": teach$(m) = Tax$: GOSUB 440
     IF m > last THEN 2470
     GOSUB 1680
     GOTO 2370

2440 Tax$ = v$: GOSUB 440
     IF m > last THEN 2470
     GOSUB 1680
     GOTO 2370

2470 MATT = POS(c) - 1: LOCATE csr, MATT
     emit = time + mite: mite = 0: past = last: PRINT Sign$;
     osign$ = Sign$

     IF loggi = 0 THEN 2475
     IF text = 0 AND learning = 0 THEN GOSUB 2471: GOTO 2475
     IF text = 1 AND ReadActive = 0 THEN GOSUB 2471
     IF text = 1 THEN 2475
     GOTO 2475

2471 GOSUB 6100
     IF Accept = no AND wordproc = yes THEN 2472
     IF past = 0 THEN CLOSE #3: RETURN
     FOR pushout = 1 TO past
     PRINT #3, fout$(pushout);
     NEXT pushout
   
     PRINT #3, osign$ + CHR$(13) + CHR$(10)
     'ERASE fout$
     past = 0
     CLOSE #3: RETURN

2472 CALL Printo(I$)
     RETURN

2475 IF vidsplit = no THEN PRINT
     creturn = no
     GOTO 1490
     
' ---------------------- RESPOND MESSAGES OF FUNCTION-KEYS -----------------
2510  gada = 3: GOSUB 10010: PRINT msg$(93); : COLOR back, fore
     RETURN

2520 gada = 3
     ex$ = "TRAIN": coswi = 1:  CLS : GOSUB 2160: vocablearn
     GOTO 1490
     

2550 gada = 4
     learning = yes: newloggi = no
     IF learning = 1 THEN REDIM nada$(100): GOTO 720
    
nolearn:     learning = no
     ERASE nada$: nunder = 0: currrow = 0: currcol = 0
     GOTO 720

2585 gada = 6: GOSUB 10010: PRINT msg$(34); : GOSUB 10011
     RETURN
    
     '######################## SORT ROUTINE ###################################
2600 OPEN suchweg$(trans) + "\" + dat$(trans) + ".TRB" FOR OUTPUT AS #3
     CLOSE #3

     GOSUB changeall: GOTO 2609

ChkThere:
  chkex = 1
fref = FREEFILE
OPEN "I", fref, suchweg$(trans) + "\" + dat$(trans) + ".trb"
CHDIR suchweg$(trans)
CLOSE fref
   chkex = 0
   RETURN

2609 optimax = 0: CLOSE #1: PRINT : give = 0: ex$ = "SORT"
     mode = 3: learning = 0: nunder = 0: GOSUB 5200: GOSUB 2160
     IF nada$(1) > "" THEN ERASE nada$
     IF NANG = 1 THEN ERASE opti$, opti: NANG = 0
     

2610 CALL WhatSort

2640 memoris = ASC(UCASE$(alpha$))
     memoris$(memoris) = ""
     PRINT msg$(64); : PRINT alpha$; : LOCATE , 65: PRINT msg$(102);
     GOSUB 4770: PRINT
     IF at$ <> "I" THEN 2610
     NoAutomatic = 0: PRINT msg$(84); : LOCATE , 65: PRINT msg$(102);
     GOSUB 4770: PRINT : IF at$ <> "I" THEN NoAutomatic = 1
     PRINT : PRINT msg$(10); : uu = CSRLIN: Vv = POS(x)

2700 GOSUB 1730
     CLOSE #2
     OPEN "o", #2, "TEMPFILE"
     FOR give = 1 TO record
     GET #1, give
     IF UCASE$(LEFT$(u$, 1)) <> UCASE$(LEFT$(alpha$, 1)) THEN GOTO 2701
     PRINT #2, u$; ","; v$; ","; x$
2701 LOCATE uu, Vv: PRINT give; : PRINT "-"; : PRINT record;
     NEXT give
     PRINT : PRINT : PRINT msg$(11); : uu = CSRLIN
     CLOSE #2
     ON ERROR GOTO 5050
     SHELL "DICTSORT <tempfile >SORTED": KILL "tempfile": GOSUB 2160
     ON ERROR GOTO 5020
     PRINT msg$(12): uu = CSRLIN: Vv = POS(c): OldRecord = record
     OPEN "i", #2, "SORTED": CLOSE #1
     bb$ = LTRIM$(STR$(ASC(alpha$))): IF LEN(bb$) = 2 THEN bb$ = "0" + bb$
     KILL suchweg$(trans) + "\" + dat$(trans) + "." + bb$
     GOSUB 1730
    
CALL SortIt(OldRecord, Reduct, uu$, Vv$, Xx$, OldTwo$, OldWord$, uu, newt$, NoAutomatic, CHK$, old$, u$, v$, x$)

3030 ger$ = "": Tax$ = "": CHK$ = "": OldRecord = 0: alpha$ = "": OldTwo$ = ""
     OldWord$ = "": DOUBLEI = 0: Reduct = 0: old$ = ""
    
     IF Update = 1 THEN COLOR back, fore: RETURN
     NoAutomatic = 0: GOTO 1490
    
     ' ###################### ARRAY SUBROUTINE FOR .SRT FILES ################
3060 memoris = ASC(UCASE$(alpha$)): memoris$(memoris) = alpha$
     gotletter$(memoris) = alpha$
     IF SendDic = no THEN RETURN ELSE LEARN$(memoris) = alpha$: RETURN
3070 memoris = ASC(UCASE$(alpha$)): memoris$(memoris) = alpha$
     gotletter$(memoris) = alpha$
     RETURN
    
'------------- RESPOND MESSAGE AND EXECUTION OF LANGUAGE-SWITCH -------------
3079 gada = 2
     optimax = 0: GOTO 3090
    
3080 langswitchscreen
     ': GOSUB 10010: PRINT msg$(62); : COLOR back, fore:
     GOSUB 9000
     GOTO 1490

3090 IF NANG = 1 THEN ERASE opti$, opti
     IF newloggi = 1 THEN GOSUB 3093
     GOTO 3100

3093 IF fi = 0 THEN RETURN
     'PRINT : PRINT msg$(96): uu = CSRLIN - 1
     GOSUB changeall
     CLOSE #3: OPEN "a", #3, dat$(trans) + ".NEW"
     PRINT #3, "ZZout!": CLOSE
     GOSUB 5200: newloggi = 0: fi = 0
    
     SortWords
     IF ex$ = "shut" THEN RETURN
     GOSUB 2160: RETURN

3100 GOSUB 55000: Switch
     perc = 0: totrej = 0: totlast = 0
     IF learning = 1 THEN ERASE nada$
     nunder = 0: REDIM nada$(100): text = 0
     gada = 0: loggi = 0: GOSUB 2160: RETURN


3140 '------------------- SEND ROUTINE COMPLIMENTING DICTIONARY -----------
3150 gada = 7: GOSUB 10010
     IF shutdown = 1 THEN PRINT msg$(79);  ELSE PRINT msg$(80);
     GOSUB 55000
     COLOR back, fore
     IF shutdown = 1 THEN RETURN
     GOTO 3310
     
globalsend:
     GOSUB 10010: PRINT msg$(79); : COLOR back, fore
     
    
     ex$ = "TRANSTOT": mode = 5: GOSUB 2160
  
3210 GOSUB 290
     FOR GOGO = 1 TO 255
     BETWEEN$ = LEARN$(GOGO)
     IF BETWEEN$ = "" THEN 3260
     PRINT : alpha$ = BETWEEN$: PRINT msg$(92); : PRINT alpha$;
     uu = CSRLIN: Vv = POS(c): TRANSFORM = 1: LEARN$(GOGO) = ""
     GOSUB 2050: GOTO 3380
3260 NEXT GOGO

     IF TRANSFORM = 0 THEN PRINT msg$(91): GOTO 3810
     IF TRANSFORM = 1 THEN PRINT : PRINT msg$(69); : PRINT totLERN; : PRINT ".": GOSUB 2050
     GOTO 3800
     
     '################ SELECTED SEND ########################################
3310 ex$ = "TRANSTOT": mode = 6: GOSUB 2160
     PRINT msg$(81); " ";
3325 alpha$ = UCASE$(INKEY$): IF alpha$ = "" THEN 3325
     IF alpha$ > "Z" OR alpha$ < "A" THEN 3327 ELSE 3328
3327 bell: GOTO 3325
3328 PRINT alpha$
     PRINT msg$(66); : PRINT alpha$; : LOCATE , 65: PRINT msg$(102);
     GOSUB 4770
     PRINT : IF at$ <> "I" THEN 3310
     GOSUB 290: LEARN$(ASC(alpha$)) = "": GOSUB 2050
3380 PRINT : PRINT msg$(10); : uu = CSRLIN: Vv = POS(x)
     GOSUB 1720
     CLOSE #2
     OPEN "o", #2, "\TEMPFILE"
     FOR give = 1 TO record
     GET #1, give: Nword = ASC(x$)
     IF Nword < 101 THEN Nword = Nword + 100: PRINT #2, v$; ","; u$; ","; CHR$(Nword): newrecord = newrecord + 1: LSET x$ = CHR$(Nword): PUT #1, give
     LOCATE uu, Vv: PRINT give; : PRINT "-"; : PRINT record;
     LOCATE , 43: PRINT msg$(60); : PRINT newrecord;
     NEXT give
     IF newrecord = 0 THEN PRINT : PRINT msg$(91)
     IF newrecord = 0 THEN CLOSE #2: old$ = "": KILL "\TEMPFILE": GOG = ASC(alpha$)
     IF TRANSFORM = 1 AND newrecord = 0 THEN 3260
     IF newrecord = 0 THEN 3810
     totLERN = totLERN + newrecord
     
     PRINT : uu = CSRLIN: Vv = POS(c)
     CLOSE #2
     CLOSE #3
     ON ERROR GOTO 5070
     OPEN "R", #3, "\TEMPFILE", 41
     FIELD #3, 20 AS DUMMY1$, 20 AS DUMMY2$, 1 AS DUMMY3$
     GET #3, LOF(3): filecheck = LOF(3) / 41: CLOSE #3
    
     OPEN "i", #2, "\TEMPFILE": CLOSE #1
     OldRecord = record: ON ERROR GOTO 5020
     
     Switch
     GOSUB 290
     LOCATE uu: PRINT : PRINT " ";
     PRINT source$(trans) + "-" + target$(trans);
     PRINT msg$(67); : uu = CSRLIN: Vv = POS(c)
     FOR give = 1 TO newrecord
     INPUT #2, uu$, Vv$, Xx$
     LOCATE uu, Vv + 3: COLOR fore, back
     alpha$ = UCASE$(LEFT$(uu$, 1))
     
     PRINT UCASE$(alpha$);
     PRINT ":                                            "; : LOCATE uu, Vv + 6: PRINT uu$; : PRINT " - "; : PRINT Vv$;
    
     GOSUB 3070

     IF give = newrecord THEN 3660
     IF alpha$ = OLDALPHA$ THEN 3670
3660 CLOSE #1
     ON ERROR GOTO 3665
3661 CHDIR suchweg$(trans): GOTO 3666

3666 GOSUB 1730
3670 record = record + 1
     LSET u$ = uu$
     LSET v$ = Vv$
     LSET x$ = Xx$
     PUT #1, record
     OLDALPHA$ = alpha$: NEXT give
     COLOR back, fore: PRINT
     GOSUB 2050
     Switch
     newrecord = 0: CLOSE : KILL "\TEMPFILE": old$ = ""
     
     IF TRANSFORM = 1 THEN GOSUB 290: GOTO 3260
3800 GOSUB 5090
     IF ex <> 0 THEN LOCATE ex: ex = 0
     PRINT msg$(68)
3810 CLOSE : totLERN = 0: TRANSFORM = 0: IF shutdown = 1 THEN RETURN
     GOTO 1490

3665 IF ERR <> 76 THEN RESUME NEXT
     COLOR back, fore: PRINT : PRINT
     PRINT msg$(125); " "; source$(trans); " - "; target$(trans);
     INPUT ; ""; suchweg$(trans): PRINT
     ex = CSRLIN
     COLOR fore, back: RESUME 3661
    

     '################# WEEDING INVALID CHARACTERS FOR APPEND AS #1 ########
3820 IF ger$ = "" THEN 3950
     rub = LEN(ger$)
     FOR rubb = 1 TO rub: GAG$ = MID$(ger$, rubb, 1)
     weed = 1
     IF rub > 20 THEN SendDic = no ELSE SendDic = yes
     IF rub > 23 THEN PRINT " "; : PRINT msg$(104): bell: bad = 1: GOTO 3951
     rubbl = ASC(GAG$)
     K$ = GAG$: CALL DiphtAdjust(IgnoreTax)
     IF Dipht = 9 THEN Dipht = 0: GOTO 3950
     IF Dipht = 1 THEN xgag$ = xgag$ + a$: Dipht = 0: a$ = "": GOTO 3940
     IF rubbl = 39 AND rubb = 1 THEN 3950
     IF rubbl = 39 THEN 3935
     IF rubbl = 45 THEN 3950
     IF rubbl = 47 THEN 3950
     IF rubbl = 32 THEN 3950
     IF rubbl < 65 THEN 3950
     IF rubbl > 122 THEN 3950
3935 xgag$ = xgag$ + CHR$(rubbl)
3940 NEXT rubb
     test = LEN(xgag$): IF test > 23 THEN PRINT msg$(104): bell: bad = 1: GOTO 3951
     ger$ = xgag$: xgag$ = ""
     RETURN

3950 bell
     PRINT msg$(105): bad = 1
3951 weed = 0: xgag$ = "": IF active = 1 THEN RETURN ELSE RETURN 1790
     
3960 IF Tax$ = "" THEN 4090
     rub = LEN(Tax$)
     FOR rubb = 1 TO rub
     GAG$ = MID$(Tax$, rubb, 1)
     weed = 1
     IF rub > 20 THEN PRINT " "; : PRINT msg$(99): bell: bad = 1: GOTO 4091
     rubbl = ASC(GAG$)
     K$ = GAG$: CALL DiphtAdjust(IgnoreTax)
     IF Dipht = 9 THEN Dipht = 0: GOTO 4090
     IF Dipht = 1 THEN xgag$ = xgag$ + a$: Dipht = 0: a$ = "": GOTO 4080
     IF rubbl = 39 AND rubb = 1 THEN 4090
     IF rubbl = 39 THEN 4075
     IF rubbl = 32 OR rubbl = 47 OR rubbl = 45 THEN SendDic = no: GOTO 4075
     'IF rubbl < 65 THEN 4090
     'IF rubbl > 122 THEN 4090
     GOTO 4090
4075 xgag$ = xgag$ + CHR$(rubbl)
4080 NEXT rubb
    
     IF SendDic = no THEN caseselected = 101 ELSE caseselected = 1
    
     IF mode <> 7 THEN 4082
     linefeed = no
     IF LEFT$(fout$(lolo), 2) = CHR$(13) + CHR$(10) THEN linefeed = yes
     IF linefeed = yes THEN fout$(lolo) = CHR$(13) + CHR$(10) + Tax$ + " ": GOTO 4082
     fout$(lolo) = Tax$ + " "
    
4082 Tax$ = xgag$: xgag$ = "": RETURN

4090 bell
     PRINT msg$(59)
4091 weed = 0: xgag$ = "": RETURN 1790
     
     ' ############## AUTO-LERN ROUTINE ##################################
4300 IF rej <= 0 THEN RETURN
     a$ = "": SendDic = yes
     mode = 7: GOSUB 2160: GOSUB 290

     FOR lolo = 1 TO last
     IF UCASE$(teach$(lolo)) = UCASE$(OLDTEA$) THEN rejct = rejct + 1: GOTO 4370
     QYQ = LEN(teach$(lolo)): IF QYQ = 0 THEN rejct = rejct + 1: GOTO 4370
    
     FOR WUNDER = 1 TO nunder
     IF teach$(lolo) = "" OR LEFT$(teach$(lolo), 1) = " " THEN 4370
     IF UCASE$(teach$(lolo)) = UCASE$(nada$(WUNDER)) THEN teach$(lolo) = "": rejct = rejct + 1: reccur = reccur + 1
     NEXT WUNDER
     IF teach$(lolo) = "" THEN 4370
     numbers$ = LEFT$(teach$(lolo), 1)
     IF numbers$ >= "0" AND numbers$ <= "9" THEN rej = rej - 1: GOTO 4370

     IF rep = yes THEN 4310
     IF vidsplit = 1 THEN PRINT
     PRINT : PRINT " "; msg$(16); rej - reccur; : rep = yes
     IF rej - reccur = 1 THEN PRINT msg$(17);  ELSE PRINT msg$(18);
    
4310 IF UCASE$(teach$(lolo)) = "ZZOUT" THEN active = 0: PRINT : old$ = "###": learning = 0: GOTO 50647

     PRINT : PRINT msg$(19); : PRINT target$(trans); : PRINT ": ";
     PRINT teach$(lolo); : LOCATE , 73: PRINT msg$(65); : st = st + 1
     GOSUB 4770: IF nunder > 99 THEN nunder = 0: REDIM nada$(100)
     IF at$ <> "I" THEN nunder = nunder + 1: nada$(nunder) = teach$(lolo): GOTO 4370
     ger$ = teach$(lolo): punk = 1: active = 1: GOSUB 3820
     IF bad = 1 THEN 4370
     PRINT : LOCATE , 2: PRINT source$(trans); 'prealpha#######
     PRINT ": "; : PRINT ger$; : old$ = "@@@@": active = 0: GOSUB 1800
4370 bad = 0: OLDTEA$ = teach$(lolo)
     NEXT lolo
    
     IF st = 0 THEN 4380
     PRINT msg$(20);
    
     IF punk = 1 THEN
     punk = 0: GOSUB 2050
     GOSUB 290
     CALL whatletters(gotletter$(), letters, data$())
     END IF

4380 CALL Toci(ger$, Tax$, reccur, bad, active, rep, rejct, st, ync, mupf$, fout$(), osign$)

4385 st = 0
     IF ReadActive = 0 THEN PRINT
     IF prep = 1 THEN esc = CSRLIN

     RETURN
     '
     '
     '
4400 ' ########################### SHUT DOWN ROUTINE ######################
     learning = 0: ERASE teach$: ERASE nada$: ex$ = "shut": mode = 8
     GOSUB 2160
    
4430 optimax = 0
     ERASE opti$: ERASE opti:
     GOSUB 5200: PRINT
     uu = CSRLIN: pt = 1: GOSUB 3150: GOSUB 3210: PRINT
     uu = CSRLIN: CLOSE #1: Switch: GOSUB 3150: GOSUB 3210: PRINT
     uu = CSRLIN: GOSUB 4540: GOSUB 290: GOSUB 4610: Switch
     GOSUB 2160: CLOSE #1: PRINT
     uu = CSRLIN: GOSUB 4540: GOSUB 290: GOSUB 4610: PRINT
     shutdown = 0: ex$ = "": pt = 0: GOTO 1490

4530 ' ######################### GLOBAL SORT ROUTINE ##########################
4540 gada = 8: GOSUB 10010: PRINT msg$(94);
     COLOR back, fore
     IF shutdown = 1 THEN RETURN
     GOSUB 5200: GOSUB 2160: GOSUB changeall: GOTO 4590
singlesort: GOSUB 10010: PRINT msg$(97); : COLOR back, fore: GOTO 2600
     
    
changeall:
 ON ERROR GOTO 5020
     CALL CHangeDRiVE

GOSUB ChkThere: ON ERROR GOTO 5040: RETURN
  
4590  CLOSE #1: learning = 0: nunder = 0: ERASE nada$: ERASE teach$
     optimax = 0: ex$ = "GLOBAL": mode = 4: GOSUB 2160: GOSUB 290
     IF NANG = 1 THEN ERASE opti$, opti: NANG = 0

4610 FOR me = 1 TO 255
     BETWEEN$ = memoris$(me)
     IF BETWEEN$ = "" THEN 4670
     IF DEED = 1 THEN 4660
     DEED = 1: NoAutomatic = 0: PRINT msg$(84); : LOCATE , 65
     PRINT msg$(102); : GOSUB 4770: IF at$ <> "I" THEN NoAutomatic = 1
     PRINT : PRINT

4660 LERN = LERN + 1: alpha$ = BETWEEN$: Update = 1: PRINT msg$(92);
     PRINT alpha$; : uu = CSRLIN: Vv = POS(c): memoris$(me) = ""
     GOSUB 2700: PRINT

4670 NEXT me
     GOSUB 2050
     IF Update = 1 THEN 4690 ELSE 4710

4690 REDIM memoris$(255): PRINT : PRINT msg$(95); : PRINT LERN; : PRINT "."
     GOSUB 5090: OPEN suchweg$(trans) + "\" + dat$(trans) + ".TRB" FOR OUTPUT AS #3
     CLOSE #3

4710 IF Update = 0 THEN PRINT msg$(91)
     DEED = 0: LERN = 0: memoris = 0: Update = 0: GOTO 1490
     
     ' #################### Y/N PROMPT INKEY ROUTINE (TIMER DEPENDEND) ########
4770 CALL YNInkey(radi)
     RETURN
        
     ' ################### QUERY LANGUAGE FOR PROMPT-STRINGS ###############
4860 at$ = INKEY$: IF at$ = "" THEN 4860
     IF at$ = "1" THEN RETURN
     IF at$ = "2" THEN RETURN
     bell
     GOTO 4860

5020 IF ERR = 71 THEN PRINT : PRINT msg$(74): PRINT : alarm: GOSUB 360
     IF ERR = 70 THEN PRINT : PRINT msg$(56): PRINT : alarm

     IF ERR = 76 AND chkex = 1 THEN
        CLOSE #3: csr = CSRLIN
        PRINT : PRINT msg$(73): errormes = CSRLIN: alarm: GOSUB 360
         IF a$ = "Q" OR a$ = CHR$(27) THEN RESUME NEXT ELSE
         RESUME ChkThere
          END IF
     RESUME NEXT
    
     '######################### RECOVERY OF RANDOM ACCS FILE ################
5025 IF ERR = 71 THEN PRINT : PRINT msg$(74): alarm ELSE 5029
     GOSUB 360
     vo = CSRLIN: RESUME 1745

5029 IF ERR = 72 THEN PRINT msg$(75): alarm: FOR te = 1 TO 1500: NEXT te: RESUME NEXT ELSE RESUME NEXT
5030 ' ###################### ERROR HANDLING ###############################

5040 RESUME NEXT

5045 YP = YP + 1: CLOSE #1
     IF YP = 5 THEN SCREEN 0, 7, 0: CLS : LOCATE 13, 26: PRINT "Missing or bad PROMPT files": PRINT : SOUND 100, 13: SYSTEM
     RESUME 60000

5050 CLOSE #3:
     ON ERROR GOTO 5040
     KILL "SORTED": PRINT
     PRINT msg$(82): alarm
     PRINT : ON ERROR GOTO 5020: Update = 0: RESUME 3030

5070 CLOSE #3: PRINT : PRINT msg$(82): alarm: RESUME 3810

5090 RETURN
5095 RETURN
     
     '############### COMMAND.COM CHECK AND SHELL #############################
5200 ON ERROR GOTO 5250: EERR = ERDEV
     SHELL "ECHO COM-CHECK, (Co) ERICH HABICH 1991 >\TESTING"
     SHELL "DICTSORT <\TESTING >\TESTED"
     KILL "\TESTING"
     KILL "\TESTED"
     GOTO 5260
5250 PRINT : PRINT msg$(56): alarm: shutdown = 0: shelly = no
     IF beginning = 1 THEN RESUME NEXT ELSE RESUME 1490
5260 ON ERROR GOTO 5040: RETURN
    
6000 ' ################### LOGGING OF TRANSLATION IN ASCII #################
     IF loggi = 1 THEN PRINT msg$(135): GOTO 1490
     loggi = 1: GOSUB 55500
     CLOSE #3: PRINT msg$(39);
     IF ath$ <> "" THEN PRINT : PRINT msg$(40); : PRINT "["; ath$; ile$;
     PRINT ""; : csr = CSRLIN: posi = POS(c)
     PRINT "]?  ";
6059 INPUT ; "", QERY$
     IF QERY$ <> "" THEN ath$ = QERY$: ile$ = "": GOTO 6060
     IF QERY$ = "" AND ath$ <> "" THEN 6080 ELSE bell: GOTO 6059
6060 CALL ShowFiles(ath$)
6072 PRINT msg$(35); : INPUT ile$
     IF ile$ = "" THEN ile$ = "TEMPFILE.ASC"
     IF ile$ <> "" THEN DETER = INSTR(ile$, "."): IF DETER > 9 OR LEN(ile$) > 12 THEN PRINT msg$(41): PRINT : GOTO 6072
     
6080 OPEN "A", #3, ath$ + ile$: GOSUB 56500: PRINT : PRINT
     prep = 0: COLOR fore, back: fr = CSRLIN: PRINT SPACE$(80); : LOCATE fr, 1
     PRINT " "; msg$(114); : LOCATE , 65: PRINT msg$(102);
     GOSUB 4770: COLOR back, fore
     IF at$ = "I" THEN text = 1 ELSE text = 0
     CLS 2
     GOTO 1490

6100 IF loggi = 1 THEN CLOSE #3: OPEN "A", #3, ath$ + ile$
     GOSUB changeall
     RETURN
    
7000 '################### COLLECT WORD TOTAL ###############################
     uu = CSRLIN: IF uu < 2 THEN uu = 2
     LOCATE uu: PRINT " " + msg$(96); ": ";
     vo = CSRLIN: mash = POS(c)
     GOSUB 11500
     IF suchweg$(trans) <> "" THEN
       ON ERROR GOTO 5020
        GOSUB ChkThere
      END IF
     
     GOSUB 290: letters = 0
     CALL whatletters(gotletter$(), letters, data$())
     totaword = 0: IF optimax = 0 THEN GOTO DoIt

TryResume:
     ON ERROR GOTO memerr
     totaword = 0: LOCATE , mash
     REDIM opti$(letters, factor - 1), opti(letters, factor - 1)


DoIt:     FOR tota = 1 TO letters
     IF newbook = 1 THEN newbook = 0: ON ERROR GOTO 5020
     alpha$ = data$(tota): GOSUB 1720: totaword = totaword + record
     PRINT alpha$;
     IF optimax = 0 THEN 7025
    
 ON ERROR GOTO memerr
    inbet = INT(record / factor)
     FOR OP = 1 TO factor - 1: opti(tota, OP) = inbet * OP
     IF opti(tota, OP) = 0 THEN opti(tota, OP) = 1
     GET #1, opti(tota, OP): opti$(tota, OP) = RTRIM$(u$)
     NEXT OP
    
7025 IF makebook = 1 THEN getout = 1
     record = 0: alpha$ = ""
     NEXT tota
    
     alpha$ = "": old$ = "@@@": record = 0: ON ERROR GOTO 5040
     IF makebook <> 0 THEN makebook = makebook - 1
     IF totaword <> 0 OR getout <> 0 OR suchweg$(trans) <> "" THEN 7050
     LOCATE vo, 1
    
     IF dodo = 1 THEN
       ms = INSTR(msg$(73), ".")
       PRINT LEFT$(msg$(73), ms)
         END IF

    IF dodo = 1 OR NewDict = 1 THEN 7050 ELSE GOSUB 11510
     dodo = 1: GOTO 7000

7050 getout = 0: NewDict = 0
     IF optimax = 0 THEN 7060
     ON ERROR GOTO 5020
     CLOSE #2
     OPEN suchweg$(trans) + "\" + dat$(trans) + ".TRB" FOR OUTPUT AS #2
     WRITE #2, factor
     FOR tota = 1 TO letters
     FOR OP = 1 TO factor - 1
     WRITE #2, opti(tota, OP), opti$(tota, OP)
     NEXT OP
     NEXT tota
     WRITE #2, totaword
     CLOSE #2: GOTO 7070

7060 OPEN suchweg$(trans) + "\" + dat$(trans) + ".TRB" FOR INPUT AS #2
     IF LOF(2) = 0 THEN CLOSE #2: GOTO 7070
     INPUT #2, factor
     REDIM opti(letters, factor - 1), opti$(letters, factor - 1)
     FOR tota = 1 TO letters
     FOR OP = 1 TO factor - 1
     INPUT #2, opti(tota, OP), opti$(tota, OP)
     NEXT OP
     NEXT tota
     INPUT #2, OLDTOTA
     CLOSE #2
     optimax = yes: DNA = yes

     'CALCULATE UPDATE
     CENT = factor / turbofix
     DIFF = totaword - OLDTOTA
     TOLERANCE = ((OLDTOTA / 100) * per(CENT))
     IF DIFF > TOLERANCE THEN toleranceno = yes

7070 dodo = 0: LOCATE vo, 1: PRINT SPACE$(80);
     LOCATE vo, 1
     IF errormes <> 0 THEN LOCATE errormes, 1: errormes = 0
     PRINT letters; msg$(107); totaword; msg$(23);
     IF optimax = yes THEN NANG = yes
     ON ERROR GOTO 5030
     IF optimax = no OR DNA = yes THEN PRINT msg$(24): GOSUB 2160: DNA = no: GOTO 7071
     IF optimax = yes THEN PRINT msg$(70)
     
7071 IF beg = 1 THEN beg = 0
     IF toleranceno = no OR optimax = 0 THEN 7999
     toleranceno = no: alarm: PRINT msg$(111)
   
7999 IF currcol = 2 AND currrow = 3 THEN GOTO 1490
     RETURN
     STOP
     '################## SPLIT SCREEN ROUTINE ##############################
8000 res$ = UCASE$(INKEY$)
     IF res$ = CHR$(32) THEN SLEEP: gather$ = INKEY$
     IF text = 0 THEN 8001
     IF text = 1 THEN 8002

8001 IF res$ = CHR$(27) THEN VIEW PRINT: LOCATE 14: GOTO 50648
     'IF UCASE$(res$) = "W" THEN STOP
     IF goback = 1 THEN VIEW PRINT: LOCATE 13, 1: COLOR fore, back: PRINT msg$(27); newmark + 1; : COLOR back, fore: GOTO 8005
     IF slomo = 1 THEN VIEW PRINT: LOCATE 13, 1: COLOR fore, back: PRINT msg$(27); bookmark; : COLOR back, fore
     GOTO 8005

8002 IF res$ = CHR$(27) THEN VIEW PRINT: LOCATE 14: GOTO 50648
     IF goback = 1 THEN VIEW PRINT: LOCATE 9, 1: COLOR fore, back: PRINT msg$(27); newmark + 1; : COLOR back, fore: GOTO 8006
     IF slomo = 1 THEN VIEW PRINT: LOCATE 9, 1: COLOR fore, back: PRINT msg$(27); bookmark; : COLOR back, fore

8005 IF text = 1 THEN 8006
     VIEW PRINT 2 TO 12
     IF vidiup = 0 THEN vidiup = 7
     LOCATE vidiup
     IF INSTR(reading$, CHR$(12)) THEN 8040
     PRINT reading$
     GOTO 8040

8006 VIEW PRINT 2 TO 8
     IF vidiup = 0 THEN vidiup = 7
     LOCATE vidiup
     IF INSTR(reading$, CHR$(12)) THEN 8040
     PRINT reading$

8040 vidiup = CSRLIN
     vidsplit = 1
     IF ranta = 1 THEN GOSUB 2160: ranta = 0
     RETURN

8500 I$ = BA$
     IF text = 0 THEN VIEW PRINT 14 TO 24
     IF text = 1 THEN VIEW PRINT 10 TO 16
     IF text = 0 AND vididown = 0 THEN vididown = 14
     IF text = 1 AND vididown = 0 THEN vididown = 10
     LOCATE vididown
     RETURN
    

9000 '################### EXTENDED LANGUAGE CHOICE ##########################
     have = 0
     ON ERROR GOTO 9001: CLOSE #1
     OPEN "I", #1, Directory$ + "\dict.cfg": GOTO 9002
9001 IF ERR = 76 THEN PRINT msg$(115); Directory$; msg$(116): PRINT : SLEEP: gather$ = INKEY$
     IF ERR = 76 THEN RESUME 9000 ELSE RESUME NEXT

9002 PRINT msg$(117); source$(trans); ".";
     PRINT msg$(118): PRINT
     INPUT #1, alternatives: IF alternatives < 1 THEN alternatives = 0
   REDIM ntarget$(alternatives + 1)
    
     FOR goodies = 1 TO alternatives
     INPUT #1, ntarget$(goodies)
     PRINT goodies; : ps = POS(c): LOCATE , ps - 1: PRINT ") "; ntarget$(goodies),
     NEXT goodies: CLOSE #1

9003 PRINT : PRINT msg$(119);
     YN = POS(c)
9004 getnum$ = INKEY$: IF getnum$ = "" THEN 9004
     IF getnum$ = CHR$(8) THEN gnum$ = "": have = 0: LOCATE , YN: PRINT "      "; : LOCATE , YN: GOTO 9004
     IF getnum$ = CHR$(13) AND have > 0 THEN 9005
     IF getnum$ > "9" OR getnum$ < "0" THEN bell: GOTO 9004
     glang$ = ""
     gnum$ = gnum$ + getnum$: have = have + 1
     IF INT(VAL(gnum$)) > alternatives THEN bell: gnum$ = "": have = 0: GOTO 9004
     PRINT getnum$;
     IF have = 4 THEN 9005 ELSE 9004
9005 NUM = INT(VAL(gnum$)): have = 0: gnum$ = ""
     IF NUM = 0 THEN 9006 ELSE 9010

9006 PRINT : PRINT msg$(120);
     newbook = 1
     NewDict = 1
    
     YN = POS(c)
9007 getlang$ = UCASE$(INKEY$): IF getlang$ = "" THEN 9007
     IF getlang$ = CHR$(8) THEN glang$ = "": have = 0: LOCATE , YN: PRINT "        "; : LOCATE , YN: GOTO 9007
     IF getlang$ = CHR$(13) AND have > 0 THEN 9008
     IF getlang$ > "Z" OR getlang$ < "A" THEN bell: GOTO 9007
     PRINT getlang$;
     glang$ = glang$ + getlang$: have = have + 1
     eval$ = UCASE$(glang$)
     IF eval$ = "EXIT" THEN have = 0: glang$ = "": NewDict = 0: newbook = no: at$ = "v": PRINT : RETURN
     IF have = 8 THEN 9008 ELSE 9007


9050 PRINT : PRINT msg$(121): RMDIR dirct$: RESUME 9010

9008 have = 0
     alternatives = alternatives + 1
     ntarget$(alternatives) = glang$
     OPEN "O", #1, Directory$ + "\dict.cfg"
     PRINT #1, alternatives
    
     FOR alphabet = 65 TO 90
     FOR goodies = 1 TO alternatives
     IF LEFT$(UCASE$(ntarget$(goodies)), 1) = CHR$(alphabet) THEN PRINT #1, ntarget$(goodies)
     NEXT goodies
     NEXT alphabet
     
     NUM = alternatives
     makebook = 2: optimax = 0: target$(trans) = ntarget$(NUM): GOSUB 2160

9010  CALL ArrangeDict(ntarget$())
      IF source$(trans) = target$(trans) OR target$(trans) = "" THEN PRINT : PRINT : PRINT msg$(121): GOTO 9000
       newbook = 1
  IF NewDict <> 1 THEN GOTO Jump

ON ERROR GOTO 9050
     CALL MakeNewDir
     IF at$ <> "N" THEN GOTO InitialTurbo

9009 PRINT : PRINT " "; source$(1); "-"; target$(1); msg$(123)
     INPUT ; " ", dirct$: dirct$ = UCASE$(dirct$)
     IF dirct$ = "EXIT" THEN GOTO Nine
     IF dirct$ = "" THEN 9009
     MKDIR dirct$: suchweg$(1) = dirct$
Nine: PRINT : PRINT : PRINT " "; source$(2); "-"; target$(2); msg$(123)
      INPUT ; " ", dirct$: dirct$ = UCASE$(dirct$)
      IF dirct$ = "EXIT" THEN GOTO InitialTurbo
      IF dirct$ = "" THEN GOTO Nine
      MKDIR dirct$: suchweg$(2) = dirct$

InitialTurbo:
  CALL InitTrb

Jump: glang$ = "": alternatives = 0: ERASE ntarget$
      NUM = 0: PRINT : at$ = "v": CLOSE #1: ON ERROR GOTO 5020
      IF newbook = no THEN RETURN
    
     optimax = 0: newloggi = 0
     fi = 0: IF learning = 1 THEN ERASE nada$: REDIM nada$(100): nunder = 0
     gada = 0: loggi = 0: REDIM pathquery(Connections)
     GOSUB 2160: PRINT : uu = CSRLIN: RETURN 7000
   
    
10000 '----------------- MORE AND OPTIMIZATION ROUTINE --------------------
      gada = 1: GOSUB 10010: PRINT msg$(63); : COLOR back, fore
      GetTurbo
      GOSUB 7000: GOTO 1490

noturbo: optimax = 0: IF NANG = 1 THEN ERASE opti$, opti
      GOTO 1490

'------------------------------- Query bar ----------------------------
10010 GOSUB 2160
      COLOR fore, back
      uu = CSRLIN
      IF pt = 0 THEN LOCATE uu - 1
      PRINT SPACE$(80); : LOCATE uu - 1: RETURN
10011 pt = 0: LOCATE , 65: PRINT msg$(102);
      GOSUB 4770: COLOR back, fore
      RETURN


10200 te$ = UCASE$(w$(m))
      FOR pop = 1 TO factor - 1
      IF UCASE$(opti$(csa, pop)) < te$ THEN optima = opti(csa, pop) ELSE EXIT FOR
      NEXT pop
      RETURN


     
      ' ####################### QUERY osaitax.cfg ##########################
11500  GOSUB 55000       'input osaitax.cfg
       RETURN

11510 PRINT msg$(76); source$(trans) + "-" + target$(trans) + msg$(77);


11525 INPUT ; ""; QEX$
      IF QEX$ = "" THEN 11530
      IF QEX$ > "z" OR QEX$ < "A" THEN 11525 ELSE 11540
11530 IF suchweg$(trans) = "" THEN 11525 ELSE pathquery(trans) = 1: PRINT : PRINT : uu = CSRLIN: RETURN
11540 PathAlt$ = UCASE$(LEFT$(QEX$, 1)) + ":\"
      pathquery(trans) = 0
      PRINT : PRINT : uu = CSRLIN: RETURN
      
      ' ################ READING ASCII-FILE ROUTINE #######################
50000 ReadActive = 1: ab$ = "": I$ = "": mode = 9: strt = 0: PRINT
      'GOSUB 2160:
      a$ = "": GOSUB 55500
      newmark = 0: ON ERROR GOTO 50520
50020 CLOSE #2
      
      PRINT msg$(39); : ranta = 1
      IF path$ <> "" THEN PRINT : PRINT msg$(40); : PRINT path$; : PRINT file$;
      PRINT ""; : csr = CSRLIN: posi = POS(c): INPUT ; ":"; query$
     
      IF query$ = "" AND file$ <> "" THEN
      goback = 1: newmark = 0: LOCATE csr, posi + 5
      PRINT msg$(27); : PRINT bookmark + 1; : INPUT ; BOO
      END IF

      IF query$ <> "" THEN path$ = query$: bookmark = 0: goback = 0: file$ = "": GOTO 50029
      IF query$ = "" AND BOO = 0 THEN 50040 ELSE bookmark = BOO - 1: GOTO 50040

50029 'PRINT : PRINT " ";
      'PRINT : FILES path$
     
      PRINT : PRINT : PRINT msg$(26);
      'PRK = CSRLIN: LOCATE PRK - 1, 45: INPUT ; "", file$
      CALL filemenu(path$)
      CALL ChangeDriveTwo
file$ = UCASE$(at$)
      
      IF file$ = CHR$(27) THEN ReadActive = 0: ranta = 0: file$ = "": vidsplit = 0: ON ERROR GOTO 5020: ranta = 0: GOSUB 2160: GOTO 1490
      csr = CSRLIN
      GOTO 50040

50520 p = ERR: RESUME 50530
50530 VIEW PRINT 2 TO 8: LOCATE 8: PRINT : PRINT
       IF p = 14 THEN PRINT msg$(126): GOTO 50020
       ms = INSTR(msg$(73), ".")
       PRINT LEFT$(msg$(73), ms)
       GOTO 50020

50040 CLOSE #2: OPEN "I", #2, path$ + file$
      vididown = 0: vidiup = 0
      CLS 2
      GOSUB 2160
      PositionView

      IF text = 1 THEN LOCATE 16: PRINT msg$(112); ath$; ile$;
      COLOR back, fore
    
50050 aw$ = UCASE$(INKEY$): IF aw$ = "" THEN 50050
      IF aw$ = CHR$(13) THEN SOUND 1500, 1: slomo = 0: IF goback = 1 THEN 50054 ELSE 50080
      IF aw$ = "L" OR aw$ = CHR$(0) + "P" THEN slomo = 1: GOTO 50054
      IF aw$ = CHR$(27) THEN VIEW PRINT: IF text = 0 THEN LOCATE 14 ELSE LOCATE 10
      IF aw$ = CHR$(27) THEN 50648
      GOTO 50050

50054 IF EOF(2) THEN 50655
      LINE INPUT #2, reading$ ': GOSUB 8000
      IF goback <> 1 OR slomo = 1 OR newmark + 10 > bookmark THEN GOSUB 8000
      IF goback <> 1 THEN 50064
50057 IF newmark < bookmark THEN 50058 ELSE 50063
50058 newmark = newmark + 1
      GOTO 50054

50063 goback = 0: bookmark = newmark

50064 reading$ = RTRIM$(reading$)
      readlen = LEN(reading$): bookmark = bookmark + 1
      IF readlen > 0 THEN 50075
      SEP = yes
      GOTO 50054

50075 IF slomo = 1 THEN 50050

50080 FOR OK = 1 TO readlen
      CALL ParseAsciiFile
      IF oversize = yes THEN GOTO 50648
      IF prebreak = yes THEN prebreak = no: GOTO 50440
      NEXT OK
     
      IF checking$ <> " " OR SEP = yes THEN converted$ = converted$ + CHR$(32): SEP = no
50440 MAXILIM = LEN(sentence$)
      MAXIMAXI = LEN(converted$)
     
50460 REDIM where(3)
      PUN$ = ".": where(1) = INSTR(sentence$, PUN$)
      PUN$ = "?": where(2) = INSTR(sentence$, PUN$)
      PUN$ = "!": where(3) = INSTR(sentence$, PUN$)

50461 SwapWhere
      IF where <> 0 THEN 50590

      MAXILIM = LEN(sentence$)
      IF MAXILIM + MAXIMAXI > 253 THEN sentence$ = LEFT$(sentence$, MAXILIM - 1): sentence$ = sentence$ + "!": GOTO 50460
      sentence$ = sentence$ + converted$
      converted$ = ""
      GOTO 50054


50590 readygo$ = LEFT$(sentence$, where + 1)
      GEDI = MAXILIM - (where + 1)
      IF GEDI < 1 THEN sentence$ = "": REMAINDER$ = "": GOTO 50645
      REMAINDER$ = RIGHT$(sentence$, GEDI + 1)
      sentence$ = REMAINDER$: MAXILIM = LEN(sentence$)
      DIDI = LEN(readygo$): DIDI$ = MID$(readygo$, DIDI, 1)
      IF DIDI$ <> " " THEN 50640 ELSE 50645

50640 readygo$ = LEFT$(readygo$, DIDI - 1): IF readygo$ = "" THEN 50460
50645 LIMITINPUT = LEN(readygo$): IF LIMITINPUT = 2 THEN 50460
      GOTO 50651

50647 IF prep = 1 THEN pep = 1: CLOSE #2: KILL path$ + file$: filnew = 0
50648 I$ = "": a$ = "": THATS = 0: OK = 0: BA$ = "": ab$ = "": STARTING = 0
      readygo$ = "": sentence$ = "": converted$ = "": REMAINDER$ = ""
      reading$ = "": ranta = 0: ReadActive = 0
      bookmark = bookmark - 1: GOSUB 56500: enter = 0: CLOSE #2
      vidsplit = 0: GOSUB 2160
      IF text = 1 THEN 50649
     
      IF pep = 1 THEN PRINT : pep = 0: esc = CSRLIN
      IF esc > 14 THEN LOCATE esc
      IF esc <= 14 AND oldi > 13 THEN LOCATE oldi: IF oldi < 14 THEN LOCATE 14
      IF y > 0 THEN LOCATE , y: GOTO 50650
     
50649 VIEW PRINT 10 TO 16
      IF esc < 16 AND esc > 9 THEN LOCATE esc ELSE LOCATE 16
      PRINT
      IF y > 0 THEN LOCATE , y
     
50650 es = CSRLIN: IF es = 13 THEN LOCATE 14
      IF oversize = yes THEN oversize = no: PRINT msg$(33)
      PRINT msg$(32)
      IF text = 1 AND prw = 0 THEN prw = 18
      IF text = 1 THEN VIEW PRINT: LOCATE prw, 1: prw = 0
      mush = 0: prep = 0
      GOTO 1500


50651 GOSUB 51000: GOTO 50460
50655 IF slomo = 1 THEN 50647
      IF sentence$ <> "" THEN readygo$ = sentence$: GOSUB 51000
      GOTO 50647
     
51000 BA$ = readygo$: LIMIS = LEN(BA$)
      IF MID$(BA$, LIMIS, 1) = " " THEN BA$ = LEFT$(BA$, LIMIS - 1): LIMIS = LIMIS - 1
      IF BA$ = "" THEN RETURN
      IF LIMIS < 2 THEN RETURN
      IF LEFT$(BA$, 1) = " " THEN BA$ = RIGHT$(BA$, LIMIS - 1)
      IF STARTING = 0 THEN LOCATE 2, 1: STARTING = 1
      IF GOBI = 1 THEN LOCATE vidiup: GOBI = 0
      GOSUB 8500
      GOSUB 875
      vididown = csr: THATS = 0: enter = 0
      IF EOF(2) THEN RETURN

53000 CALL LineUpdate(text, strt, res$, bookmark, csr)
      IF res$ = CHR$(27) THEN 53001 ELSE 53002
     
53001 COLOR back, fore: mush = 0
      IF text = 0 THEN LOCATE vididown
      IF text = 1 THEN LOCATE vididown
      RETURN 50648
     
53002 IF strt = 1 THEN COLOR back, fore: RETURN
      CALL PauseQuit(text, path$, file$, strt)
      RETURN
      
      '#################### ScanDirectory for TRB #########################
55000 ON ERROR GOTO 5020
 IF pathquery(trans) = yes THEN RETURN
CALL InputInI(PathSpec$, FileSpec$(), PathAlt$)
     RETURN
     
55500 ON ERROR GOTO 5020
      CLOSE #1: OPEN "I", #1, suchweg$(trans) + "\" + "read.cfg"
      INPUT #1, path$, file$, bookmark
      INPUT #1, ath$, ile$
      CLOSE #1: RETURN
     
      ' ################## OUTPUT read.CFG ##############################
       
56500 ON ERROR GOTO 5020
      CLOSE #1: IF mush = 1 THEN learning = 0: CALL New(pep): RETURN
      OPEN "o", #1, suchweg$(trans) + "\" + "read.cfg"
      WRITE #1, path$, file$, bookmark - 2
      WRITE #1, ath$, ile$
      CLOSE #1: RETURN
     
      '

      ' ##################### INPUT PROMPT STRINGS #########################
60000 ON ERROR GOTO 5045: OPEN "I", #1, Prpt$
      InputPrompt
      RETURN

enoughmemory:
IF ERR = 7 OR ERR = 14 THEN SCREEN 0, 7, 0: CLS : PRINT " Not enough memory to run Osaitax": bell: SYSTEM
RESUME NEXT

AltKey:
qw = CSRLIN: wq = POS(c)
CALL ColorSwitch(currrow, currcol)
SplitScreen
LOCATE qw, wq
CALL updateInfobar(totrej, totlast)
RETURN

memerr:
'   PRINT "Out of memory"; ERR;
  IF factor > 4 THEN factor = factor - 3: bell
RESUME TryResume

