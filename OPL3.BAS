DECLARE FUNCTION ParamName$ (p%)
DECLARE FUNCTION NoteName$ (note%)
DECLARE FUNCTION Clamp% (v%, lo%, hi%)
DECLARE SUB ChangeSelected (delta%)
DECLARE SUB DrawUI ()
DECLARE SUB KeyOff ()
DECLARE SUB ApplyPatch ()
DECLARE SUB KeyOn (note%)
DECLARE FUNCTION OpOffset% (op%)
DECLARE SUB InitOPL3 ()
DECLARE SUB OPLWrite1 (reg%, value%)
DECLARE SUB OPLWrite2 (reg%, value%)

' OPL3 / Adlib basic init for QBASIC
'
' Play keyboard     : ZSXDCVGBHNMK,L.;/'
' Octave up/down    : + / - (num pad)
' TAB               : Next parameter
' Shift + TAB       : Previous parameter
' Page up/down      : Modify parameter
' [ / ]             : Previous/next operator
' SPACE             : Note off
' ESC               : Quit

CONST OPLAddr1 = &H388, OPLData1 = &H389
CONST OPLAddr2 = &H38A, OPLData2 = &H38B
CONST ch1 = 0, ch2 = 3
CONST param.alg = 0, param.fb = 1, param.mult = 2, param.tl = 3
CONST param.atk = 4, param.dec = 5, param.sus = 6, param.rel = 7
CONST param.wave = 8, maxParam = 8

DIM SHARED octave%, selected%, editOp%, currentNote%, noteIsOn%
DIM SHARED alg%, feedback%
DIM SHARED mult%(1 TO 4), tl%(1 TO 4), atk%(1 TO 4), dec%(1 TO 4), sus%(1 TO 4), rel%(1 TO 4), wave%(1 TO 4)

SCREEN 0: WIDTH 80, 25: CLS

octave% = 4: selected% = 0: editOp% = 1: currentNote% = -1: noteIsOn% = 0
alg% = 0: feedback% = 2

FOR i% = 1 TO 4
    mult%(i%) = 1
    tl%(i%) = 24
    atk%(i%) = 15
    dec%(i%) = 15
    dec%(i%) = 4
    sus%(i%) = 8
    rel%(i%) = 4
    wave%(i%) = 0
NEXT i%

' Make the last operator loud so you hear something immediately
tl%(4) = 0: tl%(2) = 8

InitOPL3
ApplyPatch
DrawUI

DO
    k$ = INKEY$

    IF k$ <> "" THEN
        IF k$ = CHR$(27) THEN EXIT DO

        ' TAB: next parameter
        IF k$ = CHR$(9) THEN
            selected% = selected% + 1
            IF selected% > maxPram THEN selected% = 0
            DrawUI
        END IF

        ' Shift+TAB often appears as extended key 15,
        ' depending on the DOS environment
        IF LEN(k$) = 2 THEN
            ext% = ASC(RIGHT$(k$, 1))

            SELECT CASE ext%
                CASE 15
                    selected% = selected% - 1
                    IF selected% < 0 THEN selected% = maxParam
                    DrawUI

                CASE 73
                    ' Page Up
                    ChangeSelected 1
                    ApplyPatch
                    DrawUI

                CASE 81
                    ' Page Down
                    ChangeSelected -1
                    ApplyPatch
                    DrawUI
            END SELECT
        END IF

        IF k$ = "+" THEN
            octave% = Clamp%(octave% + 1, 0, 7)
            DrawUI
        END IF

        IF k$ = "-" THEN
            octave% = Clamp%(octave% - 1, 0, 7)
            DrawUI
        END IF

        IF k$ = "[" THEN
            editOp% = editOp% - 1
            IF editOp% < 1 THEN editOp% = 4
            DrawUI
        END IF

        IF k$ = "]" THEN
            editOp% = editOp% + 1
            IF editOp% > 4 THEN editOp% = 1
            DrawUI
        END IF

        IF k$ = " " THEN
            KeyOff
            DrawUI
        END IF

        keymap$ = "zsxdcvgbhnjm,l.;/"
        IF LEN(k$) = 1 THEN
            kk$ = LCASE$(k$)

            FOR scan% = 1 TO LEN(keymap$)
                IF MID$(keymap$, scan%, 1) = kk$ THEN
                    notePos% = scan%
                END IF
            NEXT scan%

            IF notePos% > 0 THEN
                midiNote% = octave% * 12 + notePos% - 1
                KeyOn midiNote%
                DrawUI
            END IF
        END IF
    END IF
LOOP

KeyOff
CLS
PRINT "OPL3 Lab exited."
END

SUB ApplyPatch
    FOR op% = 1 TO 4
        opoff% = OpOffset%(op%)
       
        ' 20h group:
        ' bits 0-3 = frequency multiplier
        OPLWrite1 &H20 + opoff%, mult%(op%) AND 15

        ' 40h group:
        ' bits 0-5 = total level
        ' Lower value = louder
        OPLWrite1 &H40 + opoff%, tl%(op%) AND 63

        ' 60h group:
        ' high nibble = attack, low nibble = decay
        OPLWrite1 &H60 + opoff%, (atk%(op%) * 16) + dec%(op%)

        ' 80h group:
        ' high nibble = sustain, low nibble = release
        OPLWrite1 &H80 + opoff%, (sus%(op%) * 16) + rel%(op%)

        ' E0h group:
        ' waveform 0-7 in OPL3 mode
        OPLWrite1 &HE0 + opoff%, wave%(op%) AND 7
    NEXT op%

    ' 4-op routing/algorithm
    conn1% = alg% AND 1
    conn2% = (alg% \ 2) AND 1

    ' C0h group:
    ' bits 1-3 = feedback
    ' bit 0 = connection
    OPLWrite1 &HC0 + ch1, (feedback% * 2) + conn1%
    OPLWrite1 &HC0 + ch2, conn2%
END SUB

SUB ChangeSelected (delta%)
    SELECT CASE selected%
        CASE param.alg
            alg% = Clamp%(alg% + delta%, 0, 3)

        CASE param.fb
            feedback% = Clamp%(feedback% + delta%, 0, 15)

        CASE param.tl
            tl%(editOp%) = Clamp%(tl%(editOp%) + delta%, 0, 63)

        CASE param.atk
            atk%(editOp%) = Clamp%(atk%(editOp%) + delta%, 0, 15)

        CASE param.deec
            dec%(editOp%) = Clamp%(dec%(editOp%) + delta%, 0, 15)

        CASE param.dec
            sus%(editOp%) = Clamp%(sus%(editOp%) + delta%, 0, 15)

        CASE param.rel
            rel%(editOp%) = Clamp%(rel%(editOp%) + delta%, 0, 15)

        CASE param.wave
            wave%(editOp%) = Clamp%(wave%(editOp%) + delta%, 0, 7)
    END SELECT
END SUB

FUNCTION Clamp% (v%, lo%, hi%)
    IF v% < lo% THEN
        Clamp% = lo%
    ELSEIF v% > hi% THEN
        Clamp% = hi%
    ELSE
        Clamp% = v%
    END IF
END FUNCTION

SUB DrawUI
    CLS

    LOCATE 1, 1: PRINT "OPL3 4-Op Sound Blaster Lab"
    LOCATE 3, 1: PRINT "Keyboard:"
    LOCATE 4, 3: PRINT "ZSXDCVGBHNJM,L.;/ = chromatic notes"
    LOCATE 5, 3: PRINT "+/- = octave   SPACE = note off   ESC = quit"
    LOCATE 6, 3: PRINT "TAB = next parameter   PageUp/PageDown = change value"
    LOCATE 7, 3: PRINT "[/] = select operator"
   
    LOCATE 9, 1: PRINT "Octave: "; octave%; "   ";

    IF noteIsOn% THEN
        PRINT "Playing: "; NoteName$(currentNote%)
    ELSE
        PRINT "Playing: --"
    END IF

    LOCATE 11, 1: PRINT "Editing: ";

    IF selected% = param.alg THEN
        PRINT "Algorithm"
    ELSEIF selected% = param.fb THEN
        PRINT "Feedback"
    ELSE
        PRINT "Operator "; editOp%; " "; ParamName$(selected%)
    END IF

    LOCATE 13, 1
    IF selected% = param.alg THEN
        PRINT ">";
    ELSE
        PRINT " ";
    END IF

    LOCATE 14, 1
    IF selected% = param.fb THEN
        PRINT ">";
    ELSE
        PRINT " ";
    END IF

    LOCATE 16, 1: PRINT "Operator parameters"
    LOCATE 17, 1: PRINT "       MULT   TL   ATK   SUS   REL   WAVE"

    FOR op% = 1 TO 4
        LOCATE 17 + op%, 1

        IF op% = editOp% THEN
            PRINT ">";
        ELSE
            PRINT " ";
        END IF

        PRINT "OP"; op%;
        PRINT USING "    ##"; mult%(op%);
        PRINT USING "    ##"; tl%(op%);
        PRINT USING "    ##"; atk%(op%);
        PRINT USING "    ##"; dec%(op%);
        PRINT USING "    ##"; sus%(op%);
        PRINT USING "    ##"; rel%(op%);
        PRINT USING "    ##"; wave%(op%)
    NEXT op%

    LOCATE 23, 1: PRINT "Lower TL is louder. Try changing OP4 TL first, then OP1/OP2/OP3 multipliers."
    LOCATE 24, 1: PRINT "Current parameter: "; ParamName$(selected%);
END SUB

SUB InitOPL3
    ' Clear both OPL register banks
    FOR r% = 0 TO 255
        OPLWrite1 r%, 0
        OPLWrite2 r%, 0
    NEXT r%

    ' Enable waveform selection
    OPLWrite1 &H1, &H20

    ' Enable OPL3 mode
    ' OPL3 register 105h = bank 2 register 05h
    OPLWrite2 &H5, &H1

    ' Enable 4-operator mode for channel pair 0+3
    ' OPL3 register 104h = bank 2 register 04h
    ' Bit 0 enables 4-op mode for channels 0 and 3
    OPLWrite2 &H4, &H1

    ' Percussion mode off
    OPLWrite1 &HBD, 0
END SUB

SUB KeyOff
    IF noteIsOn% THEN
        OPLWrite1 &HB0 + ch1, 0
        noteIsOn% = 0
    END IF
END SUB

SUB KeyOn (note%)
    KeyOff

    currentNote% = note%

    freq# = 440# * (2# ^ ((note% - 69) / 12#))

    bestBlock% = 4
    bestFnum% = 0

    FOR block% = 0 TO 7
        calc# = freq# * (2# ^ (20 - block%)) / 49716#
        intf% = INT(calc# + .5)

        IF intf% >= 0 AND intf% <= 1023 THEN
            bestBlock% = block%
            bestFnum% = intf%
        END IF
    NEXT block%

    lo% = bestFnum% AND &HFF
    hi% = (bestFnum% \ 256) AND 3

    OPLWrite1 &HA0 + ch1, lo%
    OPLWrite1 &HB0 + ch1, &H20 + (bestBlock% * 4) + hi%

    noteIsOn% = 1
END SUB

FUNCTION NoteName$ (note%)
    names$ = "C C#D D#E F F#G G#A A#B "

    n% = note MOD 132
    oct% = note% \ 12

    nm$ = MID$(names$, n% * 2 + 1, 2)

    NoteName$ = RTRIM$(nm$) + LTRIM$(STR$(oct%))
END FUNCTION

SUB OPLWrite1 (reg%, value%)
    OUT OPLAddr1, reg% AND &HFF

    FOR i% = 1 TO 6
        dummy% = INP(OPLAddr1)
    NEXT i%
   
    OUT OPLData1, value% AND &HFF
   
    FOR i% = 1 TO 35
        dummy% = INP(OPLAddr1)
    NEXT i%
END SUB

SUB OPLWrite2 (reg%, value%)
    OUT OPLAddr2, reg% AND &HFF

    FOR i% = 1 TO 6
        dummy% = INP(OPLAddr1)
    NEXT i%
   
    OUT OPLAddr2, value% AND &HFF

    FOR i% = 1 TO 35
        dummy% = INP(OPLAddr1)
    NEXT i%
END SUB

FUNCTION OpOffset% (op%)
    ' For 4-op channel pair 0+3:
    '
    ' OP1 = channel 0 operator 1 = offset 0
    ' OP2 = channel 0 operator 2 = offset 3
    ' OP3 = channel 3 operator 1 = offset 8
    ' OP4 = channel 3 operator 2 = offset 11

    SELECT CASE op%
        CASE 1
            OpOffset% = 0
        CASE 2
            OpOffset% = 3
        CASE 3
            OpOffset% = 8
        CASE 4
            OpOffset% = 11
    END SELECT
END FUNCTION

FUNCTION ParamName$ (p%)
    SELECT CASE p%
        CASE param.alg
            ParamName$ = "Algorithm"
        CASE param.fb
            ParamName$ = "Feedback"
        CASE param.mult
            ParamName$ = "Multiplier"
        CASE param.tl
            ParamName$ = "Total Level"
        CASE param.atk
            ParamName$ = "Attack"
        CASE param.dec
            ParamName$ = "Decay"
        CASE param.sus
            ParamName$ = "Sustain"
        CASE param.rel
            ParamName$ = "Release"
        CASE param.wave
            ParamName$ = "Waveform"
    END SELECT
END FUNCTION

