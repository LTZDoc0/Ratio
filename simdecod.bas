Const SD_UART = 1
Const SD_SPI = 2
Const SD_SYNC = 3
Const SD_I2C = 4
Const SD_OW = 5
Const SD_DIGI = 6
Const SD_GPIB = 7
Const SD_CAN = 8
Const SD_ULTIMO = 8
Const SD_MAXIT = 4000

Const SDT_DATO = 0
Const SDT_INDIRIZZO = 1
Const SDT_CONTROLLO = 2
Const SDT_ERRORE = 3

Dim Shared sdItN As Long
Dim Shared sdItT0() As LongInt
Dim Shared sdItT1() As LongInt
Dim Shared sdItTesto() As String
Dim Shared sdItNota() As String
Dim Shared sdItTipo() As Long
Dim Shared sdItDec() As Long
Dim Shared sdLimite As Long
Dim Shared sdContati As Long
Dim Shared hSdFin As HWND
Dim Shared sdSlot As Long
Dim Shared sdClassiFatte As Boolean
Dim Shared sdClasseTab As ZString * 32 = "RatioSimDecTabella"
Dim Shared sdClasseFin As ZString * 32 = "RatioSimDecFinestra"
Dim Shared sdPinElenco() As Long
Dim Shared sdPinN As Long
Dim Shared sdAggiornando As Boolean

Const SD_LOGMAX = 50000
Const IDC_SD_BLOCCA = 7790
Const IDC_SD_SVUOTA = 7791
Const IDC_SD_FILTRO = 7792
Const IDC_SD_FINESTRA = 7793
Const IDC_SD_CONFIG = 7794
Const IDC_SD_AREA = 7795

Dim Shared sdLgT0(0 To SD_LOGMAX - 1) As LongInt
Dim Shared sdLgT1(0 To SD_LOGMAX - 1) As LongInt
Dim Shared sdLgEp(0 To SD_LOGMAX - 1) As Long
Dim Shared sdLgDec(0 To SD_LOGMAX - 1) As Long
Dim Shared sdLgErr(0 To SD_LOGMAX - 1) As UByte
Dim Shared sdLgCmd(0 To SD_LOGMAX - 1) As String
Dim Shared sdLgDati(0 To SD_LOGMAX - 1) As String
Dim Shared sdLgTesto(0 To SD_LOGMAX - 1) As String
Dim Shared sdLgNota(0 To SD_LOGMAX - 1) As String
Dim Shared sdLgTesta As Long
Dim Shared sdLgN As Long
Dim Shared sdEpoca As Long
Dim Shared sdFatto(0 To SD_N - 1) As LongInt
Dim Shared sdVisto(0 To SD_N - 1) As LongInt
Dim Shared sdBaudAuto(0 To SD_N - 1) As Double
Dim Shared sdBaudDetto(0 To SD_N - 1) As Boolean
Dim Shared sdBitT(0 To SD_N - 1) As Double
Dim Shared sdOra As LongInt = &h7FFFFFFFFFFFFFFFLL
Dim Shared sdUltimaOra As LongInt
Dim Shared sdScorri As Long
Dim Shared sdBloccato As Boolean
Dim Shared sdFiltro As Long = -1
Dim Shared sdNuovi As Boolean
Dim Shared sdSelEp As Long = -1
Dim Shared sdSelT0 As LongInt = -1
Dim Shared sdSelDec As Long = -1
Dim Shared hSdLog As HWND
Dim Shared hSdLogArea As HWND
Dim Shared sdFontM As HFONT
Dim Shared sdClasseLog As ZString * 32 = "RatioSimDecLog"
Const SD_STMAX = 256
Const IDC_SD_ELENCO = 7796
Const IDC_SD_STATO = 7797
Dim Shared sdStN As Long
Dim Shared sdStDec(0 To SD_STMAX - 1) As Long
Dim Shared sdStChiave(0 To SD_STMAX - 1) As String
Dim Shared sdStEtich(0 To SD_STMAX - 1) As String
Dim Shared sdStValore(0 To SD_STMAX - 1) As String
Dim Shared sdStSignif(0 To SD_STMAX - 1) As String
Dim Shared sdStConta(0 To SD_STMAX - 1) As Long
Dim Shared sdStEp(0 To SD_STMAX - 1) As Long
Dim Shared sdStT0(0 To SD_STMAX - 1) As LongInt
Dim Shared sdStT1(0 To SD_STMAX - 1) As LongInt
Dim Shared sdStCambio(0 To SD_STMAX - 1) As Double
Dim Shared sdStUltimo As Double
Dim Shared sdStPrimo As Long
Dim Shared sdVista As Long = 1
Dim Shared sdPtr(0 To SD_N - 1, 0 To 127) As Long
Dim Shared sdCfg(0 To SD_N - 1, 0 To 127) As Long

Const IDC_SD_SLOT0 = 7701
Const IDC_SD_PROTO = 7705
Const IDC_SD_NOME = 7706
Const IDC_SD_PET0 = 7710
Const IDC_SD_PIN0 = 7730
Const IDC_SD_OET0 = 7750
Const IDC_SD_OL0 = 7760
Const IDC_SD_OE0 = 7770
Const IDC_SD_PROPONI = 7780
Const IDC_SD_CHIUDI = 7781
Const IDC_SD_AIUTO = 7782

Sub SdAzzera()
    For i As Long = 0 To SD_N - 1
        sdD(i).proto = 0
        sdD(i).nome = ""
        For r As Long = 0 To 15
            sdD(i).pin(r) = -1
        Next
        For k As Long = 0 To 5
            sdD(i).opz(k) = ""
        Next
    Next
End Sub

Function SdNomeProto(ByVal p As Long) As String
    Select Case p
        Case SD_UART
            Return "UART"
        Case SD_SPI
            Return "SPI"
        Case SD_SYNC
            Return TX("sd.p_sync", "Seriale sincrona generica")
        Case SD_I2C
            Return "I2C"
        Case SD_OW
            Return "1-Wire"
        Case SD_DIGI
            Return "Mitutoyo Digimatic"
        Case SD_GPIB
            Return "GPIB (IEEE-488)"
        Case SD_CAN
            Return "CAN"
    End Select
    Return TX("sd.p_nessuno", "Nessuno")
End Function

Function SdNumRuoli(ByVal p As Long) As Long
    Select Case p
        Case SD_UART, SD_OW, SD_CAN
            Return 1
        Case SD_I2C
            Return 2
        Case SD_SYNC, SD_DIGI
            Return 3
        Case SD_SPI
            Return 4
        Case SD_GPIB
            Return 16
    End Select
    Return 0
End Function

Function SdNomeRuolo(ByVal i As Long, ByVal r As Long) As String
    Dim p As Long = sdD(i).proto
    Select Case p
        Case SD_UART
            Return TX("sd.r_linea", "Linea (RX o TX)")
        Case SD_OW
            Return "DQ"
        Case SD_CAN
            Return TX("sd.r_can", "Linea (RX o TX del transceiver)")
        Case SD_I2C
            Return IIf(r = 0, "SDA", "SCL")
        Case SD_SPI
            Select Case r
                Case 0
                    Return "SCK"
                Case 1
                    Return "MOSI"
                Case 2
                    Return "MISO"
            End Select
            Return TX("sd.r_cs", "CS (facoltativo)")
        Case SD_SYNC
            Dim v() As String
            Dim n As Long = CpCampi(sdD(i).opz(4), ";", v())
            If r < n AndAlso Trim(v(r)) <> "" Then
                Return Trim(v(r))
            End If
            Select Case r
                Case 0
                    Return "CLOCK"
                Case 1
                    Return "DATA"
            End Select
            Return "ENABLE"
        Case SD_DIGI
            Select Case r
                Case 0
                    Return "REQ"
                Case 1
                    Return "CLK"
            End Select
            Return "DATA"
        Case SD_GPIB
            Dim l(0 To 15) As String = {"DIO1", "DIO2", "DIO3", "DIO4", "DIO5", "DIO6", "DIO7", "DIO8", "DAV", "NRFD", "NDAC", "ATN", "EOI", "IFC", "SRQ", "REN"}
            Return l(r)
    End Select
    Return ""
End Function

Function SdOpzione(ByVal p As Long, ByVal k As Long, ByRef etichetta As String, ByRef elenco As String, ByRef modificabile As Boolean, ByRef predefinito As String) As Boolean
    modificabile = False
    predefinito = "0"
    Dim noSi As String = TX("cp.o_no", "No") & "|" & TX("cp.o_si", "Sì")
    Select Case p
        Case SD_UART
            Select Case k
                Case 0
                    etichetta = TX("sd.o_baud", "Baud rate (0 = automatico):")
                    elenco = "0|1200|2400|4800|9600|19200|38400|57600|115200|250000|500000|1000000"
                    modificabile = True
                    Return True
                Case 1
                    etichetta = TX("sd.o_bit", "Bit di dati:")
                    elenco = "5|6|7|8|9"
                    predefinito = "3"
                    Return True
                Case 2
                    etichetta = TX("sd.o_parita", "Parità:")
                    elenco = TX("sd.o_par0", "Nessuna") & "|" & TX("sd.o_par1", "Pari") & "|" & TX("sd.o_par2", "Dispari")
                    Return True
                Case 3
                    etichetta = TX("sd.o_stop", "Bit di stop:")
                    elenco = "1|2"
                    Return True
                Case 4
                    etichetta = TX("sd.o_inv", "Logica invertita:")
                    elenco = noSi
                    Return True
            End Select
        Case SD_SPI
            Select Case k
                Case 0
                    etichetta = TX("cp.o_modo", "Modo:")
                    elenco = TX("cp.o_modo0", "Modo 0 (CPOL 0, CPHA 0)") & "|" & TX("cp.o_modo1", "Modo 1 (CPOL 0, CPHA 1)") & "|" & _
                             TX("cp.o_modo2", "Modo 2 (CPOL 1, CPHA 0)") & "|" & TX("cp.o_modo3", "Modo 3 (CPOL 1, CPHA 1)")
                    Return True
                Case 1
                    etichetta = TX("cp.o_ordine", "Ordine dei bit:")
                    elenco = TX("cp.o_msb", "Prima il bit più significativo (MSB)") & "|" & TX("cp.o_lsb", "Prima il bit meno significativo (LSB)")
                    Return True
                Case 2
                    etichetta = TX("sd.o_parola", "Bit per parola:")
                    elenco = "4|5|6|7|8|9|10|11|12|13|14|15|16|24|32"
                    predefinito = "8"
                    modificabile = True
                    Return True
                Case 3
                    etichetta = TX("sd.o_cs", "CS attivo:")
                    elenco = TX("cp.o_basso", "Basso") & "|" & TX("cp.o_alto", "Alto")
                    Return True
            End Select
        Case SD_SYNC
            Select Case k
                Case 0
                    etichetta = TX("sd.o_fronte", "Dato letto sul fronte:")
                    elenco = TX("cp.o_f3", "Fronte di salita") & "|" & TX("cp.o_f2", "Fronte di discesa")
                    Return True
                Case 1
                    etichetta = TX("cp.o_ordine", "Ordine dei bit:")
                    elenco = TX("cp.o_msb", "Prima il bit più significativo (MSB)") & "|" & TX("cp.o_lsb", "Prima il bit meno significativo (LSB)")
                    Return True
                Case 2
                    etichetta = TX("sd.o_abil", "Abilitazione:")
                    elenco = TX("sd.o_ab0", "Attiva bassa: la parola dura finché è bassa") & "|" & TX("sd.o_ab1", "Attiva alta: la parola dura finché è alta") & "|" & _
                             TX("sd.o_ab2", "Impulso di latch alto: chiude la parola") & "|" & TX("sd.o_ab3", "Impulso di latch basso: chiude la parola") & "|" & _
                             TX("sd.o_ab4", "Non usata: parole di lunghezza fissa")
                    Return True
                Case 3
                    etichetta = TX("sd.o_parola0", "Bit per parola (0 = libera):")
                    elenco = "0|8|16|19|21|24|32"
                    modificabile = True
                    Return True
                Case 4
                    etichetta = TX("sd.o_nomi", "Nomi dei segnali (con ;):")
                    elenco = "CLOCK;DATA;ENABLE|CLOCK;DATA;LE|CLK;DATA;LATCH"
                    predefinito = "CLOCK;DATA;ENABLE"
                    modificabile = True
                    Return True
            End Select
        Case SD_DIGI
            Select Case k
                Case 0
                    etichetta = TX("sd.o_req", "REQ attivo sul pin del micro:")
                    elenco = TX("sd.o_req0", "Alto (transistor NPN)") & "|" & TX("sd.o_req1", "Basso (diretto)")
                    Return True
                Case 1
                    etichetta = TX("cp.o_clkdata", "CLK e DATA:")
                    elenco = TX("cp.o_cd0", "Diretti con pull-up") & "|" & TX("cp.o_cd1", "Tramite transistor (invertiti)")
                    Return True
            End Select
        Case SD_GPIB
            If k = 0 Then
                etichetta = TX("sd.o_gpib", "Livello sui pin osservati:")
                elenco = TX("sd.o_g0", "Come sul bus (basso = attivo)") & "|" & TX("sd.o_g1", "Invertito (alto = attivo)")
                Return True
            End If
        Case SD_CAN
            Select Case k
                Case 0
                    etichetta = TX("sd.o_bitrate", "Bitrate (bit/s):")
                    elenco = "10000|20000|50000|100000|125000|250000|500000|800000|1000000"
                    predefinito = "125000"
                    modificabile = True
                    Return True
                Case 1
                    etichetta = TX("sd.o_campione", "Punto di campionamento (%):")
                    elenco = "50|62|75|80|87"
                    predefinito = "75"
                    modificabile = True
                    Return True
                Case 2
                    etichetta = TX("sd.o_inv", "Logica invertita:")
                    elenco = noSi
                    Return True
            End Select
    End Select
    Return False
End Function

Sub SdImpostaProto(ByVal i As Long, ByVal p As Long)
    sdD(i).proto = p
    For k As Long = 0 To 5
        Dim et As String
        Dim el As String
        Dim md As Boolean
        Dim pr As String
        If SdOpzione(p, k, et, el, md, pr) Then
            sdD(i).opz(k) = pr
        Else
            sdD(i).opz(k) = ""
        End If
    Next
    If p = SD_UART Then
        sdD(i).opz(0) = "0"
    End If
    For r As Long = 0 To 15
        sdD(i).pin(r) = -1
    Next
    If sdD(i).nome = "" OrElse InStr(sdD(i).nome, " ") = 0 Then
        sdD(i).nome = SdNomeProto(p)
    End If
End Sub

Function SdAttivi() As Long
    Dim n As Long = 0
    For i As Long = 0 To SD_N - 1
        If sdD(i).proto > 0 Then
            n += 1
        End If
    Next
    Return n
End Function

Function SdLiv(ByVal p As Long, ByVal t As LongInt) As Long
    If p < 0 OrElse smH = NULL Then
        Return 1
    End If
    If rsfEventiConta(smH, p) <= 0 Then
        Return 1
    End If
    Dim k As Long = rsfEventoCerca(smH, p, t)
    If k < 0 Then
        Return 1
    End If
    Dim te As LongInt
    Dim lv As Long = rsfEvento(smH, p, k, @te)
    Return IIf(lv = 0, 0, 1)
End Function

Function SdFronte(ByVal p As Long, ByVal t As LongInt, ByRef tf As LongInt, ByRef lvNuovo As Long) As Boolean
    If p < 0 OrElse smH = NULL Then
        Return False
    End If
    Dim n As Long = rsfEventiConta(smH, p)
    If n <= 0 Then
        Return False
    End If
    Dim lvPrec As Long = SdLiv(p, t)
    Dim k As Long = rsfEventoCerca(smH, p, t)
    If k < 0 Then
        k = -1
    End If
    Dim giri As Long = 0
    For j As Long = k + 1 To n - 1
        Dim tj As LongInt
        Dim lv As Long = IIf(rsfEvento(smH, p, j, @tj) = 0, 0, 1)
        If tj > t AndAlso lv <> lvPrec Then
            tf = tj
            lvNuovo = lv
            Return True
        End If
        giri += 1
        If giri > 100000 Then
            Exit For
        End If
    Next
    Return False
End Function

Function SdFronteVerso(ByVal p As Long, ByVal t As LongInt, ByVal livello As Long, ByVal tMax As LongInt, ByRef tf As LongInt) As Boolean
    Dim tc As LongInt = t
    Dim lv As Long
    Do
        If SdFronte(p, tc, tf, lv) = False Then
            Return False
        End If
        If tf > tMax Then
            Return False
        End If
        If lv = livello Then
            Return True
        End If
        tc = tf
    Loop
End Function

Sub SdAggiungi(ByVal d As Long, ByVal t0 As LongInt, ByVal t1 As LongInt, ByRef testo As String, ByVal tipo As Long, ByRef nota As String)
    If sdContati >= sdLimite Then
        Exit Sub
    End If
    If t1 > sdOra Then
        sdContati = sdLimite
        Exit Sub
    End If
    If sdItN > UBound(sdItT0) Then
        Dim cap As Long = IIf(sdItN < 256, 256, sdItN * 2)
        ReDim Preserve sdItT0(0 To cap - 1)
        ReDim Preserve sdItT1(0 To cap - 1)
        ReDim Preserve sdItTesto(0 To cap - 1)
        ReDim Preserve sdItNota(0 To cap - 1)
        ReDim Preserve sdItTipo(0 To cap - 1)
        ReDim Preserve sdItDec(0 To cap - 1)
    End If
    sdItT0(sdItN) = t0
    sdItT1(sdItN) = IIf(t1 > t0, t1, t0)
    sdItTesto(sdItN) = testo
    sdItNota(sdItN) = nota
    sdItTipo(sdItN) = tipo
    sdItDec(sdItN) = d
    sdItN += 1
    sdContati += 1
End Sub

Function SdHex(ByVal v As ULongInt, ByVal larg As Long) As String
    Dim cifre As Long = (larg + 3) \ 4
    If cifre < 2 Then
        cifre = 2
    End If
    Return "0x" & Hex(v, cifre)
End Function

Function SdCarattere(ByVal v As Long) As String
    If v >= 32 AndAlso v < 127 Then
        Return " '" & Chr(v) & "'"
    End If
    Select Case v
        Case 10
            Return " LF"
        Case 13
            Return " CR"
        Case 9
            Return " TAB"
    End Select
    Return ""
End Function

Function SdOpzN(ByVal d As Long, ByVal k As Long) As Long
    Return ValInt(sdD(d).opz(k))
End Function

Sub SdUart(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt)
    Dim p As Long = sdD(d).pin(0)
    If p < 0 Then
        Exit Sub
    End If
    Dim inv As Long = IIf(SdOpzN(d, 4) = 1, 1, 0)
    Dim nBit As Long = 5 + SdOpzN(d, 1)
    Dim par As Long = SdOpzN(d, 2)
    Dim nStop As Long = 1 + SdOpzN(d, 3)
    Dim baud As Double = Val(sdD(d).opz(0))
    Dim nota As String = ""
    If baud <= 0 Then
        If sdBaudAuto(d) > 0 Then
            baud = sdBaudAuto(d)
        Else
            Dim minimo As LongInt = &h7FFFFFFFFFFFFFFFLL
            Dim tc As LongInt = tA
            Dim tf As LongInt
            Dim lv As Long
            Dim tPrec As LongInt = -1
            Dim fronti As Long = 0
            For k As Long = 0 To 400
                If SdFronte(p, tc, tf, lv) = False OrElse tf > tB Then
                    Exit For
                End If
                fronti += 1
                If tPrec >= 0 AndAlso tf - tPrec < minimo Then
                    minimo = tf - tPrec
                End If
                tPrec = tf
                tc = tf
            Next
            If fronti < 24 OrElse minimo = &h7FFFFFFFFFFFFFFFLL OrElse minimo <= 0 Then
                Exit Sub
            End If
            baud = smFreq / minimo
            Dim std(0 To 13) As Double = {300, 600, 1200, 2400, 4800, 9600, 14400, 19200, 28800, 38400, 57600, 115200, 250000, 500000}
            For k As Long = 0 To 13
                If Abs(baud / std(k) - 1) < 0.06 Then
                    baud = std(k)
                    Exit For
                End If
            Next
            sdBaudAuto(d) = baud
        End If
    End If
    Dim bitT As Double = smFreq / baud
    sdBitT(d) = bitT
    Dim t As LongInt = tA
    Do
        Dim ts As LongInt
        If SdFronteVerso(p, t, IIf(inv = 1, 1, 0), tB, ts) = False Then
            Exit Do
        End If
        If (SdLiv(p, ts + CLngInt(bitT * 0.5)) Xor inv) <> 0 Then
            t = ts
            Continue Do
        End If
        Dim v As Long = 0
        Dim uni As Long = 0
        For b As Long = 0 To nBit - 1
            Dim bitv As Long = SdLiv(p, ts + CLngInt(bitT * (1.5 + b))) Xor inv
            If bitv Then
                v = v Or (1 Shl b)
                uni += 1
            End If
        Next
        Dim errore As String = ""
        Dim posB As Double = 1 + nBit
        If par > 0 Then
            Dim pb As Long = SdLiv(p, ts + CLngInt(bitT * (posB + 0.5))) Xor inv
            Dim attesa As Long = IIf(par = 1, uni And 1, 1 - (uni And 1))
            If pb <> attesa Then
                errore = TX("sd.e_parita", "errore di parità")
            End If
            posB += 1
        End If
        Dim sb As Long = SdLiv(p, ts + CLngInt(bitT * (posB + 0.5))) Xor inv
        If sb = 0 Then
            errore = TX("sd.e_frame", "errore di frame")
        End If
        Dim tFine As LongInt = ts + CLngInt(bitT * (posB + nStop))
        Dim testo As String = SdHex(v, nBit) & SdCarattere(v)
        SdAggiungi(d, ts, tFine, testo, IIf(errore <> "", SDT_ERRORE, SDT_DATO), IIf(errore <> "", errore, nota))
        t = ts + CLngInt(bitT * (posB + 0.5))
        If sdContati >= sdLimite Then
            Exit Do
        End If
    Loop
End Sub

Function SdBitsTesto(bits() As Long, ByVal n As Long, ByVal lsb As Boolean) As String
    If n <= 0 Then
        Return ""
    End If
    If n <= 64 Then
        Dim v As ULongInt = 0
        For k As Long = 0 To n - 1
            If lsb Then
                If bits(k) Then
                    v = v Or (1ULL Shl k)
                End If
            Else
                v = (v Shl 1) Or IIf(bits(k), 1ULL, 0ULL)
            End If
        Next
        Return SdHex(v, n) & IIf(n <> 8 AndAlso n <> 16 AndAlso n <> 32, " (" & CpN(n) & " bit)", "")
    End If
    Dim s As String
    For k As Long = 0 To n - 1
        s &= IIf(bits(k), "1", "0")
    Next
    Return s
End Function

Function SdProssimo(pins() As Long, ByVal np As Long, ByVal t As LongInt, ByRef tf As LongInt, ByRef quale As Long) As Boolean
    Dim trovato As Boolean = False
    For k As Long = 0 To np - 1
        If pins(k) < 0 Then
            Continue For
        End If
        Dim tk As LongInt
        Dim lv As Long
        If SdFronte(pins(k), t, tk, lv) Then
            If trovato = False OrElse tk < tf Then
                tf = tk
                quale = k
                trovato = True
            End If
        End If
    Next
    Return trovato
End Function

Sub SdSincrona(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt, ByVal spi As Boolean)
    Dim ck As Long = sdD(d).pin(0)
    Dim dat As Long = sdD(d).pin(1)
    Dim miso As Long = IIf(spi, sdD(d).pin(2), -1)
    Dim en As Long = IIf(spi, sdD(d).pin(3), sdD(d).pin(2))
    If ck < 0 OrElse dat < 0 Then
        Exit Sub
    End If
    Dim fronteSalita As Boolean
    Dim lsb As Boolean = CBool(SdOpzN(d, 1) = 1)
    Dim lung As Long
    Dim modoEn As Long
    If spi Then
        Dim m As Long = SdOpzN(d, 0) And 3
        fronteSalita = CBool(((m Shr 1) Xor (m And 1)) = 0)
        lung = SdOpzN(d, 2)
        If lung <= 0 Then
            lung = 8
        End If
        modoEn = IIf(SdOpzN(d, 3) = 1, 1, 0)
        If en < 0 Then
            modoEn = 4
        End If
    Else
        fronteSalita = CBool(SdOpzN(d, 0) = 0)
        modoEn = SdOpzN(d, 2)
        lung = SdOpzN(d, 3)
        If en < 0 Then
            modoEn = 4
        End If
        If modoEn = 4 AndAlso lung <= 0 Then
            lung = 8
        End If
    End If
    Dim nomeDati As String = IIf(spi, "MOSI", SdNomeRuolo(d, 1))
    Dim pins(0 To 1) As Long
    pins(0) = ck
    pins(1) = en
    Dim bitsA(0 To 255) As Long
    Dim bitsB(0 To 255) As Long
    Dim nb As Long = 0
    Dim t0 As LongInt = -1
    Dim tUlt As LongInt = -1
    Dim attivo As Boolean
    If modoEn = 0 Then
        attivo = CBool(SdLiv(en, tA) = 0)
    ElseIf modoEn = 1 Then
        attivo = CBool(SdLiv(en, tA) = 1)
    Else
        attivo = True
    End If
    Dim t As LongInt = tA
    Do
        Dim tf As LongInt
        Dim quale As Long
        If SdProssimo(pins(), 2, t, tf, quale) = False OrElse tf > tB Then
            Exit Do
        End If
        t = tf
        If quale = 1 Then
            Dim lvE As Long = SdLiv(en, tf)
            Dim chiudi As Boolean = False
            Select Case modoEn
                Case 0
                    If lvE = 0 Then
                        nb = 0
                        t0 = -1
                        attivo = True
                    Else
                        chiudi = True
                        attivo = False
                    End If
                Case 1
                    If lvE = 1 Then
                        nb = 0
                        t0 = -1
                        attivo = True
                    Else
                        chiudi = True
                        attivo = False
                    End If
                Case 2
                    If lvE = 1 Then
                        chiudi = True
                    End If
                Case 3
                    If lvE = 0 Then
                        chiudi = True
                    End If
            End Select
            If chiudi AndAlso nb > 0 Then
                Dim testo As String = SdBitsTesto(bitsA(), nb, lsb)
                If miso >= 0 Then
                    testo = "MOSI " & testo & "  MISO " & SdBitsTesto(bitsB(), nb, lsb)
                End If
                Dim nota As String = ""
                If modoEn >= 2 Then
                    nota = TX("sd.latch", "latch")
                ElseIf lung > 0 AndAlso nb <> lung Then
                    nota = TX("sd.parziale", "parola incompleta")
                End If
                SdAggiungi(d, t0, IIf(modoEn >= 2, tf, tUlt), testo, SDT_DATO, nota)
                nb = 0
                t0 = -1
            End If
            Continue Do
        End If
        Dim lvC As Long = SdLiv(ck, tf)
        If CBool(lvC = 1) <> fronteSalita Then
            Continue Do
        End If
        If attivo = False Then
            Continue Do
        End If
        If nb = 0 Then
            t0 = tf
        End If
        If nb <= 255 Then
            bitsA(nb) = SdLiv(dat, tf)
            bitsB(nb) = SdLiv(miso, tf)
        End If
        nb += 1
        tUlt = tf
        If lung > 0 AndAlso nb >= lung AndAlso modoEn <> 2 AndAlso modoEn <> 3 Then
            Dim testo As String = SdBitsTesto(bitsA(), nb, lsb)
            If miso >= 0 Then
                testo = "MOSI " & testo & "  MISO " & SdBitsTesto(bitsB(), nb, lsb)
            ElseIf spi = False Then
                testo = nomeDati & " " & testo
            End If
            SdAggiungi(d, t0, tf, testo, SDT_DATO, "")
            nb = 0
            t0 = -1
        End If
        If sdContati >= sdLimite Then
            Exit Do
        End If
    Loop
End Sub

Sub SdI2c(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt)
    Dim sda As Long = sdD(d).pin(0)
    Dim scl As Long = sdD(d).pin(1)
    If sda < 0 OrElse scl < 0 Then
        Exit Sub
    End If
    Dim pins(0 To 1) As Long
    pins(0) = sda
    pins(1) = scl
    Dim inTrasferimento As Boolean = False
    Dim nb As Long = 0
    Dim v As Long = 0
    Dim nByte As Long = 0
    Dim lettura As Boolean = False
    Dim tByte As LongInt
    Dim primo As Boolean = True
    Dim t As LongInt = tA
    Do
        Dim tf As LongInt
        Dim quale As Long
        If SdProssimo(pins(), 2, t, tf, quale) = False OrElse tf > tB Then
            Exit Do
        End If
        t = tf
        If quale = 0 Then
            If SdLiv(scl, tf) = 1 Then
                If SdLiv(sda, tf) = 0 Then
                    SdAggiungi(d, tf, tf, IIf(inTrasferimento, "Sr", "S"), SDT_CONTROLLO, IIf(inTrasferimento, TX("sd.start_rip", "start ripetuto"), "start"))
                    inTrasferimento = True
                    nb = 0
                    v = 0
                    nByte = 0
                Else
                    If inTrasferimento Then
                        SdAggiungi(d, tf, tf, "P", SDT_CONTROLLO, "stop")
                    End If
                    inTrasferimento = False
                End If
            End If
            Continue Do
        End If
        If inTrasferimento = False OrElse SdLiv(scl, tf) <> 1 Then
            Continue Do
        End If
        Dim b As Long = SdLiv(sda, tf)
        If nb = 0 Then
            tByte = tf
        End If
        If nb < 8 Then
            v = (v Shl 1) Or b
            nb += 1
            Continue Do
        End If
        Dim ack As String = IIf(b = 0, "ACK", "NACK")
        If nByte = 0 Then
            lettura = CBool((v And 1) = 1)
            Dim testo As String = SdHex(v Shr 1, 7) & IIf(lettura, " R", " W")
            SdAggiungi(d, tByte, tf, testo, SDT_INDIRIZZO, TX("sd.indirizzo", "indirizzo"))
        Else
            SdAggiungi(d, tByte, tf, SdHex(v, 8) & SdCarattere(v), SDT_DATO, IIf(lettura, TX("sd.letto", "letto"), TX("sd.scritto", "scritto")))
        End If
        SdAggiungi(d, tf, tf, ack, IIf(b = 0 OrElse (lettura AndAlso nByte > 0), SDT_CONTROLLO, SDT_ERRORE), "")
        nByte += 1
        nb = 0
        v = 0
        If sdContati >= sdLimite Then
            Exit Do
        End If
    Loop
End Sub

Function SdCrc8(dati() As Long, ByVal n As Long) As Long
    Dim crc As Long = 0
    For i As Long = 0 To n - 1
        Dim b As Long = dati(i)
        For k As Long = 0 To 7
            Dim mix As Long = (crc Xor b) And 1
            crc = crc Shr 1
            If mix Then
                crc = crc Xor &h8C
            End If
            b = b Shr 1
        Next
    Next
    Return crc
End Function

Function SdNomeOw(ByVal v As Long, ByVal rom As Boolean) As String
    If rom Then
        Select Case v
            Case &h33
                Return "READ ROM"
            Case &h55
                Return "MATCH ROM"
            Case &hCC
                Return "SKIP ROM"
            Case &hF0
                Return "SEARCH ROM"
            Case &hEC
                Return "ALARM SEARCH"
        End Select
        Return ""
    End If
    Select Case v
        Case &h44
            Return "CONVERT T"
        Case &hBE
            Return "READ SCRATCHPAD"
        Case &h4E
            Return "WRITE SCRATCHPAD"
        Case &h48
            Return "COPY SCRATCHPAD"
        Case &hB8
            Return "RECALL E2"
        Case &hB4
            Return "READ POWER SUPPLY"
    End Select
    Return ""
End Function

Sub SdOneWire(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt)
    Dim p As Long = sdD(d).pin(0)
    If p < 0 Then
        Exit Sub
    End If
    Dim us As Double = smFreq / 1000000.0
    Dim fase As Long = 0
    Dim nb As Long = 0
    Dim v As Long = 0
    Dim tByte As LongInt
    Dim attesi As Long = 0
    Dim raccolti(0 To 15) As Long
    Dim nr As Long = 0
    Dim t As LongInt = tA
    Do
        Dim tg As LongInt
        If SdFronteVerso(p, t, 0, tB, tg) = False Then
            Exit Do
        End If
        Dim ts As LongInt
        If SdFronteVerso(p, tg, 1, tB + CLngInt(1000 * us), ts) = False Then
            Exit Do
        End If
        Dim durata As Double = (ts - tg) / us
        t = ts
        If durata >= 400 Then
            SdAggiungi(d, tg, ts, "RESET", SDT_CONTROLLO, "")
            Dim tp As LongInt
            Dim tq As LongInt
            If SdFronteVerso(p, ts, 0, ts + CLngInt(80 * us), tp) AndAlso SdFronteVerso(p, tp, 1, tp + CLngInt(300 * us), tq) Then
                SdAggiungi(d, tp, tq, TX("sd.presenza", "PRESENZA"), SDT_CONTROLLO, "")
                t = tq
            Else
                SdAggiungi(d, ts, ts + CLngInt(60 * us), TX("sd.no_presenza", "NESSUNA PRESENZA"), SDT_ERRORE, "")
            End If
            fase = 0
            nb = 0
            v = 0
            attesi = 0
            nr = 0
            Continue Do
        End If
        Dim bitv As Long = IIf(durata < 15, 1, 0)
        If nb = 0 Then
            tByte = tg
        End If
        v = v Or (bitv Shl nb)
        nb += 1
        If nb < 8 Then
            Continue Do
        End If
        Dim nome As String = ""
        Dim tipo As Long = SDT_DATO
        If fase = 0 Then
            nome = SdNomeOw(v, True)
            tipo = SDT_INDIRIZZO
            Select Case v
                Case &h33
                    attesi = 8
                    fase = 3
                Case &h55
                    attesi = 8
                    fase = 2
                Case &hCC
                    fase = 1
                Case Else
                    fase = 9
            End Select
            nr = 0
        ElseIf fase = 1 Then
            nome = SdNomeOw(v, False)
            tipo = SDT_INDIRIZZO
            If v = &hBE Then
                attesi = 9
                fase = 3
            Else
                fase = 9
            End If
            nr = 0
        ElseIf fase = 2 Then
            nr += 1
            If nr >= attesi Then
                fase = 1
                nr = 0
            End If
        ElseIf fase = 3 Then
            If nr < 16 Then
                raccolti(nr) = v
            End If
            nr += 1
        End If
        SdAggiungi(d, tByte, ts + CLngInt(45 * us), SdHex(v, 8), tipo, nome)
        If fase = 3 AndAlso nr = attesi AndAlso attesi > 0 Then
            Dim ok As Boolean = CBool(SdCrc8(raccolti(), attesi - 1) = raccolti(attesi - 1))
            SdAggiungi(d, ts, ts + CLngInt(45 * us), IIf(ok, "CRC OK", TX("sd.crc_errato", "CRC ERRATO")), IIf(ok, SDT_CONTROLLO, SDT_ERRORE), "CRC8")
            fase = 9
        End If
        nb = 0
        v = 0
        If sdContati >= sdLimite Then
            Exit Do
        End If
    Loop
End Sub

Sub SdDigimatic(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt)
    Dim req As Long = sdD(d).pin(0)
    Dim ck As Long = sdD(d).pin(1)
    Dim dat As Long = sdD(d).pin(2)
    If req < 0 OrElse ck < 0 OrElse dat < 0 Then
        Exit Sub
    End If
    Dim reqAttivo As Long = IIf(SdOpzN(d, 0) = 1, 0, 1)
    Dim inv As Long = IIf(SdOpzN(d, 1) = 1, 1, 0)
    Dim t As LongInt = tA
    Do
        Dim tr As LongInt
        If SdFronteVerso(req, t, reqAttivo, tB, tr) = False Then
            Exit Do
        End If
        Dim cifre(0 To 12) As Long
        Dim nb As Long = 0
        Dim tc As LongInt = tr
        Dim tUlt As LongInt = tr
        Dim limite As LongInt = tr + CLngInt(smFreq * 0.5)
        Do While nb < 52
            Dim tf As LongInt
            If SdFronteVerso(ck, tc, IIf(inv = 1, 1, 0), limite, tf) = False Then
                Exit Do
            End If
            Dim b As Long = SdLiv(dat, tf) Xor inv
            If b Then
                cifre(nb \ 4) = cifre(nb \ 4) Or (1 Shl (nb Mod 4))
            End If
            nb += 1
            tc = tf
            tUlt = tf
        Loop
        t = IIf(tUlt > tr, tUlt, tr + 1)
        If nb < 52 AndAlso limite > sdOra Then
            sdContati = sdLimite
            Exit Do
        End If
        If nb < 52 Then
            SdAggiungi(d, tr, tUlt, TX("sd.digi_incompleta", "lettura incompleta"), SDT_ERRORE, CpN(nb) & " bit")
            Continue Do
        End If
        Dim valida As Boolean = True
        For i As Long = 0 To 3
            If cifre(i) <> &hF Then
                valida = False
            End If
        Next
        Dim valore As String = ""
        For i As Long = 5 To 10
            If cifre(i) > 9 Then
                valida = False
            End If
            valore &= Chr(48 + (cifre(i) And 15))
        Next
        If valida = False Then
            SdAggiungi(d, tr, tUlt, TX("sd.digi_errata", "dati non validi"), SDT_ERRORE, "")
            Continue Do
        End If
        Dim dec As Long = cifre(11)
        If dec > 0 AndAlso dec < 6 Then
            valore = Left(valore, 6 - dec) & "," & Right(valore, dec)
        End If
        Do While Len(valore) > 1 AndAlso Left(valore, 1) = "0" AndAlso Mid(valore, 2, 1) <> ","
            valore = Mid(valore, 2)
        Loop
        If cifre(4) = 8 Then
            valore = "-" & valore
        End If
        valore &= IIf(cifre(12) = 1, " in", " mm")
        SdAggiungi(d, tr, tUlt, valore, SDT_DATO, "")
        If sdContati >= sdLimite Then
            Exit Do
        End If
    Loop
End Sub

Function SdComandoGpib(ByVal v As Long) As String
    Select Case v
        Case &h01
            Return "GTL"
        Case &h04
            Return "SDC"
        Case &h05
            Return "PPC"
        Case &h08
            Return "GET"
        Case &h09
            Return "TCT"
        Case &h11
            Return "LLO"
        Case &h14
            Return "DCL"
        Case &h15
            Return "PPU"
        Case &h18
            Return "SPE"
        Case &h19
            Return "SPD"
        Case &h3F
            Return "UNL"
        Case &h5F
            Return "UNT"
    End Select
    Select Case v And &h60
        Case &h20
            Return "LISTEN " & CpN(v And 31)
        Case &h40
            Return "TALK " & CpN(v And 31)
        Case &h60
            Return "SEC " & CpN(v And 31)
    End Select
    Return SdHex(v, 8)
End Function

Sub SdGpib(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt)
    Dim dav As Long = sdD(d).pin(8)
    If dav < 0 Then
        Exit Sub
    End If
    Dim inv As Long = IIf(SdOpzN(d, 0) = 1, 1, 0)
    Dim attivo As Long = IIf(inv = 1, 1, 0)
    Dim t As LongInt = tA
    Do
        Dim ta As LongInt
        If SdFronteVerso(dav, t, attivo, tB, ta) = False Then
            Exit Do
        End If
        Dim tr As LongInt
        If SdFronteVerso(dav, ta, 1 - attivo, tB + CLngInt(smFreq * 0.01), tr) = False Then
            tr = ta
        End If
        t = IIf(tr > ta, tr, ta)
        Dim v As Long = 0
        For b As Long = 0 To 7
            If sdD(d).pin(b) >= 0 Then
                If (SdLiv(sdD(d).pin(b), ta) Xor inv) = 0 Then
                    v = v Or (1 Shl b)
                End If
            End If
        Next
        Dim conAtn As Boolean = False
        If sdD(d).pin(11) >= 0 Then
            conAtn = CBool((SdLiv(sdD(d).pin(11), ta) Xor inv) = 0)
        End If
        Dim eoi As Boolean = False
        If sdD(d).pin(12) >= 0 Then
            eoi = CBool((SdLiv(sdD(d).pin(12), ta) Xor inv) = 0)
        End If
        If conAtn Then
            SdAggiungi(d, ta, tr, SdComandoGpib(v And &h7F), SDT_INDIRIZZO, "ATN")
        Else
            SdAggiungi(d, ta, tr, SdHex(v, 8) & SdCarattere(v), SDT_DATO, IIf(eoi, "EOI", ""))
        End If
        If sdContati >= sdLimite Then
            Exit Do
        End If
    Loop
End Sub

Sub SdCan(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt)
    Dim p As Long = sdD(d).pin(0)
    If p < 0 Then
        Exit Sub
    End If
    Dim br As Double = Val(sdD(d).opz(0))
    If br <= 0 Then
        br = 125000
    End If
    Dim sp As Double = Val(sdD(d).opz(1)) / 100
    If sp <= 0.3 OrElse sp >= 0.95 Then
        sp = 0.75
    End If
    Dim inv As Long = IIf(SdOpzN(d, 2) = 1, 1, 0)
    Dim bitT As Double = smFreq / br
    Dim domin As Long = IIf(inv = 1, 1, 0)
    Dim t As LongInt = tA
    Do
        Dim tsof As LongInt
        If SdFronteVerso(p, t, domin, tB, tsof) = False Then
            Exit Do
        End If
        Dim kp As Long = rsfEventoCerca(smH, p, tsof - 1)
        Dim idle As Boolean = True
        If kp >= 0 Then
            Dim tq As LongInt
            Dim tPrima As LongInt
            Dim tcerca As LongInt = tsof - CLngInt(bitT * 7)
            Dim lvx As Long
            If SdFronte(p, tcerca, tq, lvx) AndAlso tq < tsof Then
                idle = False
            End If
            tPrima = tq
        End If
        If idle = False Then
            t = tsof
            Continue Do
        End If
        Dim bits(0 To 200) As Long
        Dim nb As Long = 0
        Dim tempi(0 To 200) As LongInt
        Dim uguali As Long = 0
        Dim ultimo As Long = -1
        Dim inizioBit As Double = tsof
        Dim errore As String = ""
        Dim totale As Long = 0
        Dim necessari As Long = 19
        Dim fineDestuff As Boolean = False
        Dim crcFine As Long = -1
        Dim tFineFrame As LongInt = tsof
        Do
            Dim campione As LongInt = CLngInt(inizioBit + bitT * sp)
            Dim raw As Long = IIf((SdLiv(p, campione) Xor inv) = 1, 1, 0)
            totale += 1
            If fineDestuff = False AndAlso uguali = 5 Then
                If raw = ultimo Then
                    errore = TX("sd.e_stuff", "errore di stuffing")
                    tFineFrame = campione
                    Exit Do
                End If
                ultimo = raw
                uguali = 1
            Else
                If raw = ultimo Then
                    uguali += 1
                Else
                    ultimo = raw
                    uguali = 1
                End If
                If nb <= 200 Then
                    bits(nb) = raw
                    tempi(nb) = CLngInt(inizioBit)
                End If
                nb += 1
                If nb = 14 Then
                    If bits(13) = 1 Then
                        necessari = 39
                    End If
                End If
                Dim posDlc As Long = IIf(necessari = 39, 35, 15)
                If nb = posDlc + 4 Then
                    Dim dlc As Long = bits(posDlc) * 8 + bits(posDlc + 1) * 4 + bits(posDlc + 2) * 2 + bits(posDlc + 3)
                    Dim rtr As Long = IIf(necessari = 39, bits(32), bits(12))
                    Dim nd As Long = IIf(rtr = 1, 0, IIf(dlc > 8, 8, dlc))
                    crcFine = nb + nd * 8 + 15
                End If
                If crcFine > 0 AndAlso nb = crcFine Then
                    fineDestuff = True
                End If
                If crcFine > 0 AndAlso nb >= crcFine + 3 Then
                    tFineFrame = CLngInt(inizioBit + bitT)
                    Exit Do
                End If
            End If
            If totale > 180 Then
                errore = TX("sd.e_forma", "frame troppo lungo")
                Exit Do
            End If
            Dim prossimo As Double = inizioBit + bitT
            Dim te As LongInt
            Dim lve As Long
            If SdFronte(p, CLngInt(inizioBit + bitT * 0.5), te, lve) Then
                If te < prossimo + bitT * 0.5 Then
                    prossimo = te
                End If
            End If
            inizioBit = prossimo
            If inizioBit > tB + bitT * 200 Then
                Exit Do
            End If
        Loop
        t = CLngInt(inizioBit) + 1
        If errore <> "" Then
            SdAggiungi(d, tsof, CLngInt(inizioBit), errore, SDT_ERRORE, "")
            Continue Do
        End If
        If crcFine < 0 OrElse nb < crcFine + 2 Then
            Continue Do
        End If
        Dim est As Boolean = CBool(necessari = 39)
        Dim id As Long = 0
        For k As Long = 1 To 11
            id = (id Shl 1) Or bits(k)
        Next
        Dim posR As Long = 12
        If est Then
            For k As Long = 14 To 31
                id = (id Shl 1) Or bits(k)
            Next
            posR = 32
        End If
        Dim rtr2 As Long = bits(posR)
        Dim pd As Long = IIf(est, 35, 15)
        Dim dlc2 As Long = bits(pd) * 8 + bits(pd + 1) * 4 + bits(pd + 2) * 2 + bits(pd + 3)
        Dim fineId As LongInt = tempi(pd)
        SdAggiungi(d, tsof, fineId, "ID " & SdHex(id, IIf(est, 29, 11)) & IIf(rtr2 = 1, " RTR", ""), SDT_INDIRIZZO, IIf(est, TX("sd.can_est", "esteso"), ""))
        SdAggiungi(d, tempi(pd), tempi(pd + 3) + CLngInt(bitT), "DLC " & CpN(dlc2), SDT_CONTROLLO, "")
        Dim crc As Long = 0
        For k As Long = 0 To crcFine - 16
            Dim nxt As Long = bits(k) Xor ((crc Shr 14) And 1)
            crc = (crc Shl 1) And &h7FFF
            If nxt Then
                crc = crc Xor &h4599
            End If
        Next
        Dim nDati As Long = (crcFine - 15 - (pd + 4)) \ 8
        For b As Long = 0 To nDati - 1
            Dim v As Long = 0
            Dim i0 As Long = pd + 4 + b * 8
            For k As Long = 0 To 7
                v = (v Shl 1) Or bits(i0 + k)
            Next
            SdAggiungi(d, tempi(i0), tempi(i0 + 7) + CLngInt(bitT), SdHex(v, 8), SDT_DATO, "")
        Next
        Dim ric As Long = 0
        For k As Long = crcFine - 15 To crcFine - 1
            ric = (ric Shl 1) Or bits(k)
        Next
        Dim tCrc As LongInt = tempi(crcFine - 15)
        SdAggiungi(d, tCrc, tempi(crcFine - 1) + CLngInt(bitT), IIf(ric = crc, "CRC OK", TX("sd.crc_errato", "CRC ERRATO")), IIf(ric = crc, SDT_CONTROLLO, SDT_ERRORE), "CRC15")
        Dim ackBit As Long = bits(crcFine + 1)
        SdAggiungi(d, tempi(crcFine + 1), tempi(crcFine + 1) + CLngInt(bitT), IIf(ackBit = 0, "ACK", "NACK"), IIf(ackBit = 0, SDT_CONTROLLO, SDT_ERRORE), "")
        If sdContati >= sdLimite Then
            Exit Do
        End If
    Loop
End Sub

Sub SdDecodifica(ByVal d As Long, ByVal tA As LongInt, ByVal tB As LongInt)
    sdContati = 0
    Select Case sdD(d).proto
        Case SD_UART
            SdUart(d, tA, tB)
        Case SD_SPI
            SdSincrona(d, tA, tB, True)
        Case SD_SYNC
            SdSincrona(d, tA, tB, False)
        Case SD_I2C
            SdI2c(d, tA, tB)
        Case SD_OW
            SdOneWire(d, tA, tB)
        Case SD_DIGI
            SdDigimatic(d, tA, tB)
        Case SD_GPIB
            SdGpib(d, tA, tB)
        Case SD_CAN
            SdCan(d, tA, tB)
    End Select
End Sub

Sub SdSvuota()
    sdItN = 0
End Sub

Function SdPassaFiltro(ByVal dec As Long) As Boolean
    Return CBool(sdFiltro < 0 OrElse dec < 0 OrElse dec = sdFiltro)
End Function

Function SdFisico(ByVal i As Long) As Long
    Return (sdLgTesta + i) Mod SD_LOGMAX
End Function

Function SdTempoLog(ByVal t As LongInt) As String
    If smFreq <= 0 OrElse t < 0 Then
        Return ""
    End If
    Dim us As LongInt = CLngInt(CDbl(t) * 1000000.0 / smFreq)
    Dim s As LongInt = us \ 1000000
    Dim f As LongInt = us Mod 1000000
    Return LTrim(Str(s)) & "," & Right("000000" & LTrim(Str(f)), 6)
End Function

Function SdValoreHex(ByRef t As String) As String
    Dim p As Long = InStr(t, "0x")
    If p = 0 Then
        Return ""
    End If
    Dim r As String
    For k As Long = p + 2 To Len(t)
        Dim c As String = Mid(t, k, 1)
        If InStr("0123456789ABCDEFabcdef", c) = 0 Then
            Exit For
        End If
        r &= c
    Next
    Return r
End Function

Function SdAsciiDa(ByRef h As String) As String
    If h = "" OrElse Len(h) > 2 Then
        Return ""
    End If
    Dim v As Long = ValInt("&h" & h)
    If v >= 32 AndAlso v < 127 Then
        Return Chr(v)
    End If
    Select Case v
        Case 13
            Return "\r"
        Case 10
            Return "\n"
        Case 9
            Return "\t"
    End Select
    Return "."
End Function

Sub SdLogInserisci(ByVal ep As Long, ByVal t0 As LongInt, ByVal t1 As LongInt, ByVal dec As Long, ByRef cmd As String, ByRef dati As String, ByRef testo As String, ByRef nota As String, ByVal errore As Boolean)
    If sdLgN >= SD_LOGMAX Then
        sdLgTesta = (sdLgTesta + 1) Mod SD_LOGMAX
        sdLgN -= 1
    End If
    Dim j As Long = sdLgN
    Dim giri As Long = 0
    Do While j > 0 AndAlso giri < 20000
        Dim qp As Long = SdFisico(j - 1)
        If sdLgEp(qp) < ep OrElse (sdLgEp(qp) = ep AndAlso sdLgT0(qp) <= t0) Then
            Exit Do
        End If
        j -= 1
        giri += 1
    Loop
    For k As Long = sdLgN To j + 1 Step -1
        Dim a As Long = SdFisico(k)
        Dim b As Long = SdFisico(k - 1)
        sdLgT0(a) = sdLgT0(b)
        sdLgT1(a) = sdLgT1(b)
        sdLgEp(a) = sdLgEp(b)
        sdLgDec(a) = sdLgDec(b)
        sdLgErr(a) = sdLgErr(b)
        Swap sdLgCmd(a), sdLgCmd(b)
        Swap sdLgDati(a), sdLgDati(b)
        Swap sdLgTesto(a), sdLgTesto(b)
        Swap sdLgNota(a), sdLgNota(b)
    Next
    Dim q As Long = SdFisico(j)
    sdLgT0(q) = t0
    sdLgT1(q) = t1
    sdLgEp(q) = ep
    sdLgDec(q) = dec
    sdLgErr(q) = IIf(errore, 1, 0)
    sdLgCmd(q) = cmd
    sdLgDati(q) = dati
    sdLgTesto(q) = testo
    sdLgNota(q) = nota
    sdLgN += 1
    If sdBloccato AndAlso SdPassaFiltro(dec) Then
        sdScorri += 1
    End If
    sdNuovi = True
End Sub

Function SdGap(ByVal d As Long, ByVal k As Long) As LongInt
    Dim dur As LongInt = sdItT1(k) - sdItT0(k)
    Select Case sdD(d).proto
        Case SD_UART
            Return dur * 10 + 1
        Case SD_SPI, SD_SYNC
            Dim g As LongInt = dur * 20
            If g < 50 Then
                g = 50
            End If
            Return g
        Case SD_OW
            Return CLngInt(smFreq * 0.002)
        Case SD_GPIB
            Return CLngInt(smFreq * 0.005)
    End Select
    Return CLngInt(smFreq * 0.001)
End Function

Sub SdGruppo(ByVal d As Long, ByVal g0 As Long, ByVal n As Long, ByVal oraEff As LongInt, ByRef g1 As Long, ByRef chiuso As Boolean)
    Dim p As Long = sdD(d).proto
    chiuso = False
    g1 = n - 1
    If p = SD_SYNC OrElse p = SD_DIGI Then
        g1 = g0
        chiuso = True
        Exit Sub
    End If
    Dim csFine As LongInt = -1
    If p = SD_SPI AndAlso sdD(d).pin(3) >= 0 Then
        Dim inattivo As Long = IIf(SdOpzN(d, 3) = 1, 0, 1)
        Dim te As LongInt
        If SdFronteVerso(sdD(d).pin(3), sdItT0(g0), inattivo, oraEff, te) Then
            csFine = te
        End If
    End If
    Dim conta As Long = 0
    For k As Long = g0 To n - 1
        If k > g0 Then
            Dim nuovo As Boolean = False
            Select Case p
                Case SD_I2C
                    nuovo = CBool(sdItTesto(k) = "S")
                Case SD_OW
                    nuovo = CBool(sdItTesto(k) = "RESET")
                Case SD_CAN
                    nuovo = CBool(Left(sdItTesto(k), 3) = "ID ")
                Case SD_GPIB
                    nuovo = CBool(sdItTipo(k) = SDT_INDIRIZZO AndAlso sdItTipo(k - 1) <> SDT_INDIRIZZO)
            End Select
            If nuovo = False AndAlso p <> SD_I2C AndAlso p <> SD_CAN Then
                If sdItT0(k) - sdItT1(k - 1) > SdGap(d, k - 1) Then
                    nuovo = True
                End If
            End If
            If nuovo = False AndAlso csFine >= 0 AndAlso sdItT0(k) > csFine Then
                nuovo = True
            End If
            If nuovo = False AndAlso conta >= 64 Then
                nuovo = True
            End If
            If nuovo Then
                g1 = k - 1
                chiuso = True
                Exit Sub
            End If
        End If
        conta += 1
        Dim fine As Boolean = False
        Select Case p
            Case SD_I2C
                fine = CBool(sdItTesto(k) = "P")
            Case SD_UART
                fine = CBool(UCase(SdValoreHex(sdItTesto(k))) = "0A")
            Case SD_CAN
                fine = CBool(sdItTesto(k) = "ACK" OrElse sdItTesto(k) = "NACK" OrElse (k = g0 AndAlso sdItTipo(k) = SDT_ERRORE))
            Case SD_GPIB
                fine = CBool(sdItNota(k) = "EOI")
            Case SD_SPI
                fine = CBool(csFine >= 0 AndAlso k = n - 1)
        End Select
        If fine Then
            g1 = k
            chiuso = True
            Exit Sub
        End If
    Next
    Dim limite As LongInt = IIf(p = SD_I2C, CLngInt(smFreq * 0.1), SdGap(d, n - 1))
    chiuso = CBool(oraEff - sdItT1(n - 1) > limite)
End Sub

Function SdUnisci(ByRef a As String, ByRef b As String, ByRef sep As String) As String
    If b = "" Then
        Return a
    End If
    If a = "" Then
        Return b
    End If
    Return a & sep & b
End Function

Sub SdAzzeraContesto()
    For d As Long = 0 To SD_N - 1
        For a As Long = 0 To 127
            sdPtr(d, a) = -1
            sdCfg(d, a) = -1
        Next
    Next
End Sub

Sub SdStato(ByVal d As Long, ByRef chiave As String, ByRef etich As String, ByRef valore As String, ByRef signif As String, ByVal t0 As LongInt, ByVal t1 As LongInt)
    Dim k As Long = -1
    For i As Long = 0 To sdStN - 1
        If sdStDec(i) = d AndAlso sdStChiave(i) = chiave Then
            k = i
            Exit For
        End If
    Next
    If k < 0 Then
        If sdStN >= SD_STMAX Then
            Exit Sub
        End If
        k = sdStN
        sdStN += 1
        sdStDec(k) = d
        sdStChiave(k) = chiave
        sdStConta(k) = 0
        sdStCambio(k) = 0
        sdStValore(k) = valore
        sdStSignif(k) = signif
    End If
    If sdStValore(k) <> valore OrElse sdStSignif(k) <> signif Then
        sdStCambio(k) = Timer()
        sdStUltimo = sdStCambio(k)
        sdStValore(k) = valore
        sdStSignif(k) = signif
    End If
    sdStEtich(k) = etich
    sdStConta(k) += 1
    sdStEp(k) = sdEpoca
    sdStT0(k) = t0
    sdStT1(k) = t1
    sdNuovi = True
End Sub

Function SdH2(ByVal v As Long) As String
    Return Right("0" & Hex(v And 255), 2)
End Function

Function SdSegno16(ByVal v As Long) As Long
    v = v And &hFFFF
    If v >= 32768 Then
        Return v - 65536
    End If
    Return v
End Function

Function SdNum(ByVal v As Double, ByVal decimali As Long) As String
    Dim m As LongInt = CLngInt(Abs(v) * (10 ^ decimali))
    Dim t As String = LTrim(Str(m))
    If decimali > 0 Then
        Do While Len(t) <= decimali
            t = "0" & t
        Loop
        t = Left(t, Len(t) - decimali) & "," & Right(t, decimali)
    End If
    If v < 0 AndAlso m <> 0 Then
        t = "-" & t
    End If
    Return t
End Function

Function SdByteDa(ByRef tk As String) As Long
    If Len(tk) < 1 OrElse Len(tk) > 2 Then
        Return -1
    End If
    For i As Long = 1 To Len(tk)
        If InStr("0123456789ABCDEFabcdef", Mid(tk, i, 1)) = 0 Then
            Return -1
        End If
    Next
    Return ValInt("&h" & tk)
End Function

Function SdElencoByte(b() As Long, ByVal da As Long, ByVal n As Long) As String
    Dim t As String
    For k As Long = da To n - 1
        t = SdUnisci(t, SdH2(b(k)), " ")
    Next
    Return t
End Function

Sub SdDividiI2c(ByRef cmd As String, ByRef dati As String, ByRef ind As Long, w() As Long, ByRef nw As Long, r() As Long, ByRef nr As Long)
    ind = ValInt("&h" & SdValoreHex(cmd)) And 127
    Dim lett As Boolean = CBool(Right(cmd, 1) = "R")
    nw = 0
    nr = 0
    Dim resto As String = dati & " "
    Do While resto <> ""
        Dim p As Long = InStr(resto, " ")
        Dim tk As String = Left(resto, p - 1)
        resto = Mid(resto, p + 1)
        If tk = "R:" Then
            lett = True
        ElseIf tk = "W:" Then
            lett = False
        Else
            Dim v As Long = SdByteDa(tk)
            If v >= 0 Then
                If lett Then
                    If nr <= UBound(r) Then
                        r(nr) = v
                        nr += 1
                    End If
                ElseIf nw <= UBound(w) Then
                    w(nw) = v
                    nw += 1
                End If
            End If
        End If
    Loop
End Sub

Function SdChipI2c(ByVal ind As Long, ByRef indBase As Long, ByRef taglia As Long) As Long
    For i As Long = 0 To smCN - 1
        Select Case smC(i).tipo
            Case SC_ADS1115, SC_MCP4725, SC_LCD_I2C
                If (smC(i).valore2 And &h7F) = ind Then
                    indBase = ind
                    Return smC(i).tipo
                End If
            Case SC_OLED_I2C
                If (smC(i).tinta And &h7F) = ind Then
                    indBase = ind
                    Return SC_OLED_I2C
                End If
            Case SC_EEPROM
                Dim b As Long = smC(i).valore2 And &h7F
                Dim blocchi As Long = 1
                Select Case smC(i).valore
                    Case 2
                        blocchi = 2
                    Case 3
                        blocchi = 4
                    Case 4
                        blocchi = 8
                End Select
                If ind >= b AndAlso ind < b + blocchi Then
                    indBase = b
                    taglia = smC(i).valore
                    Return SC_EEPROM
                End If
        End Select
    Next
    Return 0
End Function

Function SdAdsMux(ByVal cfg As Long) As String
    Dim m(0 To 7) As String = {"AIN0-AIN1", "AIN0-AIN3", "AIN1-AIN3", "AIN2-AIN3", "AIN0", "AIN1", "AIN2", "AIN3"}
    Return m((cfg Shr 12) And 7)
End Function

Function SdAdsFs(ByVal cfg As Long) As Double
    Dim f(0 To 7) As Double = {6.144, 4.096, 2.048, 1.024, 0.512, 0.256, 0.256, 0.256}
    Return f((cfg Shr 9) And 7)
End Function

Function SdAdsDr(ByVal cfg As Long) As Long
    Dim f(0 To 7) As Long = {8, 16, 32, 64, 128, 250, 475, 860}
    Return f((cfg Shr 5) And 7)
End Function

Function SdAds(ByVal d As Long, ByVal ind As Long, w() As Long, ByVal nw As Long, r() As Long, ByVal nr As Long, ByVal t0 As LongInt, ByVal t1 As LongInt) As String
    Dim nome As String = "ADS1115 " & SdHex(ind, 7)
    Dim nomiReg(0 To 3) As String = {TX("sd.ads_conv", "conversione"), TX("sd.ads_cfg", "configurazione"), TX("sd.ads_lo", "soglia bassa"), TX("sd.ads_hi", "soglia alta")}
    Dim s As String
    If nw >= 1 Then
        sdPtr(d, ind) = w(0) And 3
    End If
    Dim reg As Long = sdPtr(d, ind)
    If nw >= 3 Then
        Dim v As Long = w(1) * 256 + w(2)
        If reg = 1 Then
            sdCfg(d, ind) = v
            s = nomiReg(1) & ": " & IIf((v And &h8000) <> 0, TX("sd.ads_avvia", "avvia una conversione") & ", ", "") & SdAdsMux(v) & ", " & Chr(177) & SdNum(SdAdsFs(v), 3) & " V, " & _
                SdAdsDr(v) & " SPS, " & IIf((v And &h100) <> 0, TX("sd.ads_singola", "conversione singola"), TX("sd.ads_continua", "conversione continua"))
            SdStato(d, "a" & ind & "cfg", nome & "  " & nomiReg(1), SdH2(w(1)) & " " & SdH2(w(2)), s, t0, t1)
        ElseIf reg >= 2 Then
            s = nomiReg(reg) & " = " & SdSegno16(v)
            SdStato(d, "a" & ind & "r" & reg, nome & "  " & nomiReg(reg), SdH2(w(1)) & " " & SdH2(w(2)), s, t0, t1)
        End If
    ElseIf nw = 1 AndAlso nr = 0 Then
        s = TX("sd.puntatore", "sceglie il registro") & " " & nomiReg(reg)
    End If
    If nr >= 2 AndAlso reg >= 0 Then
        Dim v As Long = r(0) * 256 + r(1)
        Select Case reg
            Case 0
                Dim cfg As Long = sdCfg(d, ind)
                If cfg < 0 Then
                    cfg = &h8583
                End If
                Dim grezzo As Long = SdSegno16(v)
                Dim volt As Double = grezzo * SdAdsFs(cfg) / 32768.0
                Dim tq As String = SdAdsMux(cfg) & " = " & SdNum(volt, 4) & " V   (" & TX("sd.grezzo", "valore grezzo") & " " & grezzo & ")"
                s = SdUnisci(s, tq, "; ")
                SdStato(d, "a" & ind & "c" & ((cfg Shr 12) And 7), nome & "  " & SdAdsMux(cfg), SdH2(r(0)) & " " & SdH2(r(1)), tq, t0, t1)
            Case 1
                s = SdUnisci(s, TX("sd.ads_letta", "configurazione letta:") & " " & IIf((v And &h8000) <> 0, TX("sd.ads_pronta", "conversione finita"), TX("sd.ads_corso", "conversione in corso")), "; ")
            Case Else
                s = SdUnisci(s, nomiReg(reg) & " = " & SdSegno16(v), "; ")
        End Select
    End If
    Return s
End Function

Function SdMcpPd(ByVal pd As Long) As String
    Select Case pd
        Case 1
            Return ", " & TX("sd.mcp_pd1", "uscita spenta (1 kohm verso massa)")
        Case 2
            Return ", " & TX("sd.mcp_pd2", "uscita spenta (100 kohm verso massa)")
        Case 3
            Return ", " & TX("sd.mcp_pd3", "uscita spenta (500 kohm verso massa)")
    End Select
    Return ""
End Function

Function SdMcp(ByVal d As Long, ByVal ind As Long, w() As Long, ByVal nw As Long, r() As Long, ByVal nr As Long, ByVal t0 As LongInt, ByVal t1 As LongInt) As String
    Dim nome As String = "MCP4725 " & SdHex(ind, 7)
    Dim vref As Double = smVcc / 1000.0
    Dim s As String
    If nw >= 2 AndAlso (w(0) And &hC0) = 0 Then
        Dim k As Long = ((nw \ 2) - 1) * 2
        Dim codice As Long = ((w(k) And 15) Shl 8) Or w(k + 1)
        s = "DAC = " & codice & "   (" & SdNum(codice * vref / 4096.0, 4) & " V)" & SdMcpPd((w(k) Shr 4) And 3)
        SdStato(d, "m" & ind & "dac", nome & "  DAC", SdH2(w(k)) & " " & SdH2(w(k + 1)), s, t0, t1)
    ElseIf nw >= 3 AndAlso ((w(0) And &hE0) = &h40 OrElse (w(0) And &hE0) = &h60) Then
        Dim codice As Long = (w(1) Shl 4) Or (w(2) Shr 4)
        Dim ee As Boolean = CBool((w(0) And &hE0) = &h60)
        s = "DAC = " & codice & "   (" & SdNum(codice * vref / 4096.0, 4) & " V)" & SdMcpPd((w(0) Shr 1) And 3)
        SdStato(d, "m" & ind & "dac", nome & "  DAC", SdElencoByte(w(), 0, 3), s, t0, t1)
        If ee Then
            s &= ", " & TX("sd.mcp_ee", "salvato anche in EEPROM")
            SdStato(d, "m" & ind & "ee", nome & "  EEPROM", SdElencoByte(w(), 0, 3), "DAC = " & codice, t0, t1)
        End If
    End If
    If nr >= 3 Then
        Dim codice As Long = (r(1) Shl 4) Or (r(2) Shr 4)
        Dim tq As String = TX("sd.mcp_letto", "letto:") & " DAC = " & codice & "   (" & SdNum(codice * vref / 4096.0, 4) & " V)"
        If nr >= 5 Then
            tq &= ", EEPROM = " & (((r(3) And 15) Shl 8) Or r(4))
        End If
        If (r(0) And &h80) = 0 Then
            tq &= ", " & TX("sd.mcp_occupato", "scrittura in EEPROM in corso")
        End If
        s = SdUnisci(s, tq, "; ")
        SdStato(d, "m" & ind & "rd", nome & "  " & TX("sd.lettura", "lettura"), SdElencoByte(r(), 0, nr), tq, t0, t1)
    End If
    Return s
End Function

Function SdEeprom(ByVal d As Long, ByVal ind As Long, ByVal indBase As Long, ByVal taglia As Long, w() As Long, ByVal nw As Long, r() As Long, ByVal nr As Long, ByVal t0 As LongInt, ByVal t1 As LongInt) As String
    Dim nome As String = "24LCxx " & SdHex(indBase, 7)
    Dim due As Boolean = CBool(taglia >= 5)
    Dim nInd As Long = IIf(due, 2, 1)
    Dim s As String
    If nw >= nInd Then
        Dim mem As Long = IIf(due, w(0) * 256 + w(1), (ind - indBase) * 256 + w(0))
        Dim nd As Long = nw - nInd
        If nd > 0 Then
            s = TX("sd.ee_scrive", "scrive") & " " & nd & " byte " & TX("sd.ee_da", "dall'indirizzo") & " 0x" & Hex(mem, 4)
            SdStato(d, "e" & indBase & "w", nome & "  " & TX("sd.ee_scr", "ultima scrittura"), SdElencoByte(w(), nInd, nw), s, t0, t1)
            sdPtr(d, indBase) = mem + nd
        Else
            s = TX("sd.ee_ind", "si posiziona all'indirizzo") & " 0x" & Hex(mem, 4)
            sdPtr(d, indBase) = mem
        End If
    End If
    If nr > 0 Then
        Dim mem As Long = sdPtr(d, indBase)
        Dim tq As String = TX("sd.ee_legge", "legge") & " " & nr & " byte" & IIf(mem >= 0, " " & TX("sd.ee_da", "dall'indirizzo") & " 0x" & Hex(mem, 4), "")
        s = SdUnisci(s, tq, "; ")
        SdStato(d, "e" & indBase & "r", nome & "  " & TX("sd.ee_lett", "ultima lettura"), SdElencoByte(r(), 0, nr), tq, t0, t1)
        If mem >= 0 Then
            sdPtr(d, indBase) = mem + nr
        End If
    End If
    Return s
End Function

Function SdI2cGenerico(ByVal d As Long, ByVal ind As Long, ByRef nomeChip As String, w() As Long, ByVal nw As Long, r() As Long, ByVal nr As Long, ByVal t0 As LongInt, ByVal t1 As LongInt) As String
    Dim nome As String = IIf(nomeChip <> "", nomeChip & " ", "") & SdHex(ind, 7)
    If nw >= 1 Then
        sdPtr(d, ind) = w(0)
    End If
    If nw >= 2 Then
        SdStato(d, "g" & ind & "w" & w(0), nome & "  " & TX("sd.g_scritto", "scritto dopo") & " 0x" & SdH2(w(0)), SdElencoByte(w(), 1, nw), "", t0, t1)
    End If
    If nr > 0 Then
        Dim reg As Long = sdPtr(d, ind)
        SdStato(d, "g" & ind & "r" & reg, nome & "  " & TX("sd.g_letto", "letto") & IIf(reg >= 0, " " & TX("sd.g_dopo", "dopo") & " 0x" & SdH2(reg), ""), SdElencoByte(r(), 0, nr), "", t0, t1)
    End If
    Return ""
End Function

Function SdInterpreta(ByVal d As Long, ByRef cmd As String, ByRef dati As String, ByRef testo As String, ByVal errore As Boolean, ByVal continua As Boolean, ByVal t0 As LongInt, ByVal t1 As LongInt) As String
    Select Case sdD(d).proto
        Case SD_I2C
            If cmd = "" OrElse (errore AndAlso dati = "") Then
                Return ""
            End If
            Dim ind As Long
            Dim w(0 To 199) As Long
            Dim r(0 To 199) As Long
            Dim nw As Long
            Dim nr As Long
            SdDividiI2c(cmd, dati, ind, w(), nw, r(), nr)
            If nw = 0 AndAlso nr = 0 Then
                Return TX("sd.i2c_prova", "controlla se il dispositivo risponde")
            End If
            Dim indBase As Long = ind
            Dim taglia As Long = 0
            Select Case SdChipI2c(ind, indBase, taglia)
                Case SC_ADS1115
                    Return SdAds(d, ind, w(), nw, r(), nr, t0, t1)
                Case SC_MCP4725
                    Return SdMcp(d, ind, w(), nw, r(), nr, t0, t1)
                Case SC_EEPROM
                    Return SdEeprom(d, ind, indBase, taglia, w(), nw, r(), nr, t0, t1)
                Case SC_LCD_I2C
                    If nw > 0 Then
                        SdStato(d, "l" & ind, "LCD PCF8574 " & SdHex(ind, 7), SdElencoByte(w(), IIf(nw > 8, nw - 8, 0), nw), "", t0, t1)
                    End If
                    Return ""
                Case SC_OLED_I2C
                    Dim nomeO As String = "SSD1306"
                    Return SdI2cGenerico(d, ind, nomeO, w(), nw, r(), nr, t0, t1)
            End Select
            Dim nessuno As String
            Return SdI2cGenerico(d, ind, nessuno, w(), nw, r(), nr, t0, t1)
        Case SD_OW
            Dim b(0 To 63) As Long
            Dim nb As Long = 0
            Dim resto As String = dati & " "
            Do While resto <> "" AndAlso nb < 64
                Dim p As Long = InStr(resto, " ")
                Dim v As Long = SdByteDa(Left(resto, p - 1))
                resto = Mid(resto, p + 1)
                If v >= 0 Then
                    b(nb) = v
                    nb += 1
                End If
            Loop
            If cmd = "" Then
                Return TX("sd.ow_reset", "reset del bus")
            End If
            If InStr(cmd, "READ SCRATCHPAD") > 0 Then
                Dim primo As Long = 0
                Dim rom As String
                Dim famiglia As Long = &h28
                If InStr(cmd, "MATCH ROM") > 0 AndAlso nb >= 8 Then
                    primo = 8
                    famiglia = b(0)
                    For k As Long = 0 To 7
                        rom &= SdH2(b(k))
                    Next
                End If
                If nb - primo >= 2 Then
                    Dim grezzo As Long = SdSegno16(b(primo + 1) * 256 + b(primo))
                    Dim gradi As Double = IIf(famiglia = &h10, grezzo / 2.0, grezzo / 16.0)
                    Dim s As String = "T = " & SdNum(gradi, 4) & " " & Chr(176) & "C"
                    Dim nomeS As String = IIf(famiglia = &h10, "DS18S20", "DS18B20") & IIf(rom <> "", " " & rom, "")
                    SdStato(d, "t" & rom, nomeS & "  " & TX("sd.temperatura", "temperatura"), SdH2(b(primo)) & " " & SdH2(b(primo + 1)), s, t0, t1)
                    Return s
                End If
            ElseIf InStr(cmd, "CONVERT T") > 0 Then
                Return TX("sd.ow_conv", "avvia la misura della temperatura")
            ElseIf InStr(cmd, "SEARCH ROM") > 0 Then
                Return TX("sd.ow_cerca", "cerca i dispositivi collegati al bus")
            ElseIf InStr(cmd, "READ POWER SUPPLY") > 0 Then
                Return TX("sd.ow_alim", "chiede se il sensore è alimentato dal bus")
            End If
            Return ""
        Case SD_UART
            If testo <> "" Then
                SdStato(d, "riga", sdD(d).nome & "  " & TX("sd.ultima_riga", "ultimo messaggio"), testo, "", t0, t1)
            End If
            Return ""
        Case SD_SPI
            If continua = False AndAlso dati <> "" Then
                Dim primoB As String = SdValoreHex("0x" & Mid(dati, IIf(Left(dati, 6) = "MOSI: ", 7, 1)))
                SdStato(d, "s" & primoB, sdD(d).nome & "  " & TX("sd.spi_cmd", "inizia con") & " 0x" & primoB, dati, "", t0, t1)
            End If
            Return ""
        Case SD_CAN, SD_GPIB
            If cmd <> "" Then
                SdStato(d, "c" & cmd, sdD(d).nome & "  " & cmd, dati, "", t0, t1)
            End If
            Return ""
        Case SD_SYNC, SD_DIGI
            SdStato(d, "v", sdD(d).nome, dati, "", t0, t1)
            Return ""
    End Select
    Return ""
End Function

Sub SdRegistraGruppo(ByVal d As Long, ByVal g0 As Long, ByVal g1 As Long, ByVal chiusoCap As Boolean)
    Dim p As Long = sdD(d).proto
    Dim cmd As String
    Dim dati As String
    Dim testo As String
    Dim nota As String
    Dim errore As Boolean = False
    Dim t1 As LongInt = sdItT1(g0)
    For k As Long = g0 To g1
        If sdItT1(k) > t1 Then
            t1 = sdItT1(k)
        End If
    Next
    Select Case p
        Case SD_I2C
            Dim ultimoInd As Boolean = False
            For k As Long = g0 To g1
                Dim vt As String = sdItTesto(k)
                Select Case sdItTipo(k)
                    Case SDT_INDIRIZZO
                        If cmd = "" Then
                            cmd = vt
                        Else
                            dati = SdUnisci(dati, "| Sr " & vt & ":", " ")
                        End If
                        ultimoInd = True
                    Case SDT_DATO
                        Dim h As String = SdValoreHex(vt)
                        dati = SdUnisci(dati, h, " ")
                        testo &= SdAsciiDa(h)
                        ultimoInd = False
                    Case SDT_ERRORE
                        errore = True
                        If ultimoInd Then
                            nota = SdUnisci(nota, TX("sd.l_nack_ind", "nessuno risponde all'indirizzo (NACK)"), "; ")
                        Else
                            nota = SdUnisci(nota, "NACK", "; ")
                        End If
                End Select
            Next
            If sdItTesto(g1) <> "P" AndAlso chiusoCap = False Then
                nota = SdUnisci(nota, TX("sd.l_no_stop", "senza STOP"), "; ")
            End If
        Case SD_UART
            For k As Long = g0 To g1
                Dim h As String = SdValoreHex(sdItTesto(k))
                dati = SdUnisci(dati, h, " ")
                testo &= SdAsciiDa(h)
                If sdItTipo(k) = SDT_ERRORE Then
                    errore = True
                    If InStr(nota, sdItNota(k)) = 0 Then
                        nota = SdUnisci(nota, sdItNota(k), "; ")
                    End If
                End If
            Next
            If sdBaudDetto(d) = False AndAlso Val(sdD(d).opz(0)) <= 0 AndAlso sdBaudAuto(d) > 0 Then
                sdBaudDetto(d) = True
                nota = SdUnisci(nota, TX("sd.l_baud", "velocità rilevata:") & " " & CpN(CLng(sdBaudAuto(d))) & " baud", "; ")
            End If
        Case SD_SPI
            Dim mosi As String
            Dim miso As String
            For k As Long = g0 To g1
                Dim vt As String = sdItTesto(k)
                Dim pm As Long = InStr(vt, "MISO ")
                Dim h As String = SdValoreHex(vt)
                mosi = SdUnisci(mosi, h, " ")
                testo &= SdAsciiDa(h)
                If pm > 0 Then
                    miso = SdUnisci(miso, SdValoreHex(Mid(vt, pm + 5)), " ")
                End If
                If sdItNota(k) <> "" AndAlso InStr(nota, sdItNota(k)) = 0 Then
                    nota = SdUnisci(nota, sdItNota(k), "; ")
                End If
            Next
            If miso <> "" Then
                dati = "MOSI: " & mosi & "   MISO: " & miso
            Else
                dati = mosi
            End If
        Case SD_OW
            For k As Long = g0 To g1
                Dim vt As String = sdItTesto(k)
                Select Case sdItTipo(k)
                    Case SDT_INDIRIZZO
                        cmd = SdUnisci(cmd, IIf(sdItNota(k) <> "", sdItNota(k), vt), ", ")
                    Case SDT_DATO
                        dati = SdUnisci(dati, SdValoreHex(vt), " ")
                    Case SDT_CONTROLLO
                        If vt <> "RESET" Then
                            nota = SdUnisci(nota, vt, "; ")
                        End If
                    Case SDT_ERRORE
                        errore = True
                        nota = SdUnisci(nota, vt, "; ")
                End Select
            Next
        Case SD_GPIB
            For k As Long = g0 To g1
                Dim vt As String = sdItTesto(k)
                If sdItTipo(k) = SDT_INDIRIZZO Then
                    cmd = SdUnisci(cmd, vt, ", ")
                Else
                    Dim h As String = SdValoreHex(vt)
                    dati = SdUnisci(dati, h, " ")
                    testo &= SdAsciiDa(h)
                End If
                If sdItNota(k) = "EOI" Then
                    nota = "EOI"
                End If
            Next
        Case SD_CAN
            For k As Long = g0 To g1
                Dim vt As String = sdItTesto(k)
                Select Case sdItTipo(k)
                    Case SDT_INDIRIZZO
                        cmd = vt & IIf(sdItNota(k) <> "", " (" & sdItNota(k) & ")", "")
                    Case SDT_DATO
                        dati = SdUnisci(dati, SdValoreHex(vt), " ")
                    Case SDT_CONTROLLO
                        nota = SdUnisci(nota, vt, "; ")
                    Case SDT_ERRORE
                        errore = True
                        nota = SdUnisci(nota, vt, "; ")
                End Select
            Next
        Case Else
            For k As Long = g0 To g1
                dati = SdUnisci(dati, sdItTesto(k), " ")
                If sdItTipo(k) = SDT_ERRORE Then
                    errore = True
                End If
                nota = SdUnisci(nota, sdItNota(k), "; ")
            Next
    End Select
    If chiusoCap Then
        nota = SdUnisci(nota, TX("sd.l_continua", "continua sotto"), "; ")
    End If
    Dim signif As String = SdInterpreta(d, cmd, dati, testo, errore, chiusoCap, sdItT0(g0), t1)
    If signif <> "" OrElse p = SD_I2C Then
        testo = signif
    End If
    SdLogInserisci(sdEpoca, sdItT0(g0), t1, d, cmd, dati, testo, nota, errore)
End Sub

Function SdRipresa(ByVal d As Long, ByVal g1 As Long) As LongInt
    Select Case sdD(d).proto
        Case SD_UART
            Return sdItT1(g1) - CLngInt(sdBitT(d) * 0.5)
        Case SD_OW
            If Left(sdItTesto(g1), 2) = "0x" OrElse InStr(sdItNota(g1), "CRC") > 0 Then
                Return sdItT1(g1) - CLngInt(45 * smFreq / 1000000.0)
            End If
    End Select
    Return sdItT1(g1)
End Function

Sub SdAvanzaUno(ByVal d As Long, ByVal adesso As LongInt)
    SdSvuota()
    sdOra = adesso
    sdLimite = 20000
    SdDecodifica(d, sdFatto(d), adesso)
    sdOra = &h7FFFFFFFFFFFFFFFLL
    Dim limitato As Boolean = CBool(sdContati >= sdLimite)
    Dim n As Long = sdItN
    If n = 0 Then
        If limitato = False Then
            Dim w As LongInt = CLngInt(smFreq * 0.05)
            If sdD(d).proto = SD_DIGI Then
                w = CLngInt(smFreq * 0.6)
            ElseIf sdD(d).proto = SD_UART AndAlso Val(sdD(d).opz(0)) <= 0 AndAlso sdBaudAuto(d) <= 0 Then
                w = CLngInt(smFreq * 2)
            End If
            If adesso - w > sdFatto(d) Then
                sdFatto(d) = adesso - w
            End If
        End If
        SdSvuota()
        Exit Sub
    End If
    Dim oraEff As LongInt = IIf(limitato, sdItT1(n - 1), adesso)
    Dim g0 As Long = 0
    Dim ripresa As LongInt = -1
    Do While g0 < n
        Dim g1 As Long
        Dim chiuso As Boolean
        SdGruppo(d, g0, n, oraEff, g1, chiuso)
        If chiuso = False Then
            Exit Do
        End If
        Dim perCap As Boolean = False
        If g1 + 1 < n AndAlso g1 - g0 + 1 >= 64 Then
            perCap = True
        End If
        SdRegistraGruppo(d, g0, g1, perCap)
        ripresa = SdRipresa(d, g1)
        g0 = g1 + 1
    Loop
    If g0 < n Then
        If sdItT0(g0) - 1 > sdFatto(d) Then
            sdFatto(d) = sdItT0(g0) - 1
        End If
    ElseIf ripresa > sdFatto(d) Then
        sdFatto(d) = ripresa
    End If
    SdSvuota()
End Sub

Sub SdAvanza()
    If smH = NULL Then
        Exit Sub
    End If
    Dim adesso As LongInt = rsfCiclo(smH)
    If adesso < sdUltimaOra Then
        SdSegnaReset()
    End If
    sdUltimaOra = adesso
    For d As Long = 0 To SD_N - 1
        If sdD(d).proto = 0 OrElse adesso = sdVisto(d) Then
            Continue For
        End If
        sdVisto(d) = adesso
        SdAvanzaUno(d, adesso)
    Next
    If sdNuovi OrElse CBool(sdVista = 1 AndAlso Timer() - sdStUltimo < 1.0) Then
        sdNuovi = False
        SdAggiornaTabella()
    End If
End Sub

Sub SdSincronizzaBlocca()
    Dim s As Long = IIf(sdBloccato, BST_CHECKED, BST_UNCHECKED)
    If hSim <> NULL Then
        CheckDlgButton(hSim, IDC_SD_BLOCCA, s)
    End If
    If hSdLog <> NULL Then
        CheckDlgButton(hSdLog, IDC_SD_BLOCCA, s)
    End If
End Sub

Sub SdRiempiCombo(ByVal hc As HWND)
    If hc = NULL Then
        Exit Sub
    End If
    SendMessage(hc, CB_RESETCONTENT, 0, 0)
    Dim t As String = TX("sd.l_tutti", "Tutti i decodificatori")
    SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
    SendMessage(hc, CB_SETITEMDATA, 0, -1)
    Dim sel As Long = 0
    For d As Long = 0 To SD_N - 1
        If sdD(d).proto = 0 Then
            Continue For
        End If
        Dim v As String = CpN(d + 1) & ": " & sdD(d).nome
        Dim k As Long = SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(v)))
        SendMessage(hc, CB_SETITEMDATA, k, d)
        If d = sdFiltro Then
            sel = k
        End If
    Next
    SendMessage(hc, CB_SETCURSEL, sel, 0)
End Sub

Sub SdRiempiFiltro()
    If sdFiltro >= 0 Then
        If sdFiltro >= SD_N OrElse sdD(sdFiltro).proto = 0 Then
            sdFiltro = -1
        End If
    End If
    If hSim <> NULL Then
        SdRiempiCombo(GetDlgItem(hSim, IDC_SD_FILTRO))
    End If
    If hSdLog <> NULL Then
        SdRiempiCombo(GetDlgItem(hSdLog, IDC_SD_FILTRO))
    End If
End Sub

Sub SdAggiornaTabella()
    If hSdTab <> NULL AndAlso IsWindowVisible(hSdTab) Then
        InvalidateRect(hSdTab, NULL, FALSE)
    End If
    If hSdLogArea <> NULL Then
        InvalidateRect(hSdLogArea, NULL, FALSE)
    End If
End Sub

Sub SdSvuotaLog()
    sdStN = 0
    sdStPrimo = 0
    sdLgN = 0
    sdLgTesta = 0
    sdScorri = 0
    sdBloccato = False
    sdSelT0 = -1
    sdSelDec = -1
    SdSincronizzaBlocca()
    SdAggiornaTabella()
End Sub

Sub SdRiparti()
    For d As Long = 0 To SD_N - 1
        sdFatto(d) = 0
        sdVisto(d) = -1
        sdBaudAuto(d) = 0
        sdBaudDetto(d) = False
    Next
    sdUltimaOra = 0
    SdAzzeraContesto()
    SdRiempiFiltro()
    SdSvuotaLog()
End Sub

Sub SdSegnaReset()
    sdEpoca += 1
    SdAzzeraContesto()
    For d As Long = 0 To SD_N - 1
        sdFatto(d) = 0
        sdVisto(d) = -1
    Next
    sdUltimaOra = 0
    If sdLgN > 0 Then
        Dim vuoto As String
        Dim t As String = TX("sd.l_reset", "--- reset del micro ---")
        SdLogInserisci(sdEpoca, -1, -1, -1, vuoto, t, vuoto, vuoto, False)
    End If
    SdAggiornaTabella()
End Sub

Function SdContaFiltrati() As Long
    If sdFiltro < 0 Then
        Return sdLgN
    End If
    Dim n As Long = 0
    For i As Long = 0 To sdLgN - 1
        If SdPassaFiltro(sdLgDec(SdFisico(i))) Then
            n += 1
        End If
    Next
    Return n
End Function

Sub SdGeometria(ByVal w As Long, ByVal h As Long, ByRef ampio As Boolean, ByRef hr As Long, ByRef yTesta As Long, ByRef righe As Long)
    ampio = CBool(w >= 700)
    hr = IIf(ampio, 18, 34)
    yTesta = IIf(ampio, 24, 4)
    righe = (h - yTesta - 4) \ hr
    If sdBloccato Then
        righe -= 1
    End If
    If righe < 1 Then
        righe = 1
    End If
End Sub

Function SdElenco(ByVal righe As Long, idx() As Long) As Long
    Dim totale As Long = SdContaFiltrati()
    Dim massimo As Long = totale - righe
    If massimo < 0 Then
        massimo = 0
    End If
    If sdScorri > massimo Then
        sdScorri = massimo
    End If
    Dim salta As Long = sdScorri
    Dim c As Long = 0
    Dim tmp(0 To righe - 1) As Long
    For i As Long = sdLgN - 1 To 0 Step -1
        If SdPassaFiltro(sdLgDec(SdFisico(i))) = False Then
            Continue For
        End If
        If salta > 0 Then
            salta -= 1
            Continue For
        End If
        tmp(c) = i
        c += 1
        If c >= righe Then
            Exit For
        End If
    Next
    For r As Long = 0 To c - 1
        idx(r) = tmp(c - 1 - r)
    Next
    Return c
End Function

Function SdTaglia(ByVal dc As HDC, ByRef s As String, ByVal f As HFONT, ByVal larg As Long) As String
    If larg <= 8 Then
        Return ""
    End If
    If SmLarghezzaTesto(dc, s, f) <= larg Then
        Return s
    End If
    Dim a As Long = 0
    Dim b As Long = Len(s)
    Do While a < b
        Dim m As Long = (a + b + 1) \ 2
        Dim prova As String = Left(s, m) & Chr(133)
        If SmLarghezzaTesto(dc, prova, f) <= larg Then
            a = m
        Else
            b = m - 1
        End If
    Loop
    Return Left(s, a) & Chr(133)
End Function

Function SdColoreDec(ByVal d As Long) As Long
    Select Case d
        Case 0
            Return Colore(0, 90, 170)
        Case 1
            Return Colore(170, 80, 0)
        Case 2
            Return Colore(0, 125, 55)
        Case 3
            Return Colore(140, 0, 140)
    End Select
    Return Colore(100, 100, 100)
End Function

Sub SdDipingi(ByVal dc As HDC, ByVal w As Long, ByVal h As Long)
    If sdFontM = NULL Then
        sdFontM = CreateFont(-13, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, FIXED_PITCH Or FF_MODERN, "Consolas")
    End If
    SmRett(dc, 0, 0, w, h, Colore(255, 255, 255), Colore(170, 170, 170))
    Dim ampio As Boolean
    Dim hr As Long
    Dim yTesta As Long
    Dim righe As Long
    SdGeometria(w, h, ampio, hr, yTesta, righe)
    Dim xT As Long = 6
    Dim xD As Long = 96
    Dim xC As Long = 230
    Dim xDa As Long = 400
    Dim xA As Long = w - 470
    Dim xN As Long = w - 230
    If ampio Then
        SmRett(dc, 1, 1, w - 1, yTesta - 2, Colore(240, 240, 240), -1)
        SmTesto(dc, xT, 4, TX("sd.c_tempo", "Tempo (s)"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xD, 4, TX("sd.c_dec", "Decodificatore"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xC, 4, TX("sd.c_cmd", "Indirizzo / comando"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xDa, 4, TX("sd.c_dati", "Dati (esadecimale)"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xA, 4, TX("sd.c_testo2", "Testo / significato"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xN, 4, TX("sd.c_nota", "Note"), Colore(70, 70, 70), smFontB, 0)
    End If
    Dim idx(0 To righe - 1) As Long
    Dim nv As Long = SdElenco(righe, idx())
    If nv = 0 Then
        Dim msg As String
        If SdAttivi() = 0 Then
            msg = TX("sd.l_nessuno", "Nessun decodificatore attivo: premi Decodificatori... e scegli protocollo e pin.")
        Else
            msg = TX("sd.l_attesa", "In attesa di dati sui pin dei decodificatori.")
        End If
        SmTesto(dc, 8, yTesta + 6, SdTaglia(dc, msg, smFontP, w - 16), Colore(120, 120, 120), smFontP, 0)
    End If
    For r As Long = 0 To nv - 1
        Dim q As Long = SdFisico(idx(r))
        Dim y As Long = yTesta + r * hr
        Dim dec As Long = sdLgDec(q)
        If dec >= 0 AndAlso sdLgEp(q) = sdSelEp AndAlso sdLgT0(q) = sdSelT0 AndAlso dec = sdSelDec Then
            SmRett(dc, 1, y, w - 1, y + hr, Colore(205, 225, 255), -1)
        ElseIf (idx(r) Mod 2) = 1 Then
            SmRett(dc, 1, y, w - 1, y + hr, Colore(246, 247, 250), -1)
        End If
        If dec < 0 Then
            SmTesto(dc, w \ 2, y + (hr - 16) \ 2, sdLgDati(q), Colore(130, 130, 130), smFontB, 1)
            Continue For
        End If
        Dim errore As Boolean = CBool(sdLgErr(q) <> 0)
        If errore Then
            SmRett(dc, 1, y + 1, 4, y + hr - 1, Colore(210, 30, 30), -1)
        End If
        Dim nome As String = sdD(dec).nome
        Dim tintaNota As Long = IIf(errore, Colore(200, 0, 0), Colore(110, 110, 110))
        If ampio Then
            Dim yt As Long = y + 1
            SmTesto(dc, xT, yt, SdTempoLog(sdLgT0(q)), Colore(90, 90, 90), sdFontM, 0)
            SmTesto(dc, xD, yt, SdTaglia(dc, nome, smFontP, xC - xD - 8), SdColoreDec(dec), smFontP, 0)
            SmTesto(dc, xC, yt, SdTaglia(dc, sdLgCmd(q), sdFontM, xDa - xC - 8), Colore(0, 50, 130), sdFontM, 0)
            SmTesto(dc, xDa, yt, SdTaglia(dc, sdLgDati(q), sdFontM, xA - xDa - 8), Colore(20, 20, 20), sdFontM, 0)
            SmTesto(dc, xA, yt, SdTaglia(dc, sdLgTesto(q), sdFontM, xN - xA - 8), Colore(0, 110, 40), sdFontM, 0)
            SmTesto(dc, xN, yt, SdTaglia(dc, sdLgNota(q), smFontP, w - xN - 6), tintaNota, smFontP, 0)
        Else
            Dim tempo As String = SdTempoLog(sdLgT0(q)) & " s"
            SmTesto(dc, 8, y + 1, tempo, Colore(90, 90, 90), sdFontM, 0)
            Dim x1 As Long = 8 + SmLarghezzaTesto(dc, tempo, sdFontM) + 8
            Dim riga1 As String = nome
            SmTesto(dc, x1, y + 1, SdTaglia(dc, riga1, smFontP, w - x1 - 6), SdColoreDec(dec), smFontP, 0)
            Dim x2 As Long = x1 + SmLarghezzaTesto(dc, riga1, smFontP) + 8
            If sdLgCmd(q) <> "" AndAlso x2 < w - 20 Then
                SmTesto(dc, x2, y + 1, SdTaglia(dc, sdLgCmd(q), sdFontM, w - x2 - 6), Colore(0, 50, 130), sdFontM, 0)
            End If
            Dim riga2 As String
            If sdLgTesto(q) <> "" AndAlso sdD(dec).proto <> SD_SPI Then
                riga2 = sdLgTesto(q)
            Else
                riga2 = sdLgDati(q)
            End If
            If errore AndAlso sdLgNota(q) <> "" Then
                riga2 = SdUnisci(riga2, "[" & sdLgNota(q) & "]", "  ")
            End If
            SmTesto(dc, 18, y + 17, SdTaglia(dc, riga2, sdFontM, w - 24), IIf(errore, Colore(180, 0, 0), Colore(20, 20, 20)), sdFontM, 0)
        End If
    Next
    If sdBloccato Then
        Dim yb As Long = yTesta + righe * hr
        SmRett(dc, 1, yb, w - 1, h - 1, Colore(255, 243, 205), Colore(210, 170, 60))
        Dim avviso As String = TX("sd.l_bloccata", "Vista bloccata. Messaggi più recenti sotto:") & " " & CpN(sdScorri) & ". " & _
                              TX("sd.l_sblocca", "Rotellina giù fino in fondo, o Blocca vista, per tornare a seguire.")
        SmTesto(dc, 8, yb + (h - yb - 16) \ 2, SdTaglia(dc, avviso, smFontP, w - 16), Colore(110, 70, 0), smFontP, 0)
    End If
End Sub

Sub SdGeometriaStato(ByVal w As Long, ByVal h As Long, ByRef ampio As Boolean, ByRef hr As Long, ByRef yTesta As Long, ByRef righe As Long)
    ampio = CBool(w >= 700)
    hr = IIf(ampio, 20, 34)
    yTesta = IIf(ampio, 24, 4)
    righe = (h - yTesta - 4) \ hr
    If righe < 1 Then
        righe = 1
    End If
End Sub

Function SdElencoStato(idx() As Long, ByVal righe As Long) As Long
    Dim tutti(0 To SD_STMAX - 1) As Long
    Dim ne As Long = 0
    For i As Long = 0 To sdStN - 1
        If SdPassaFiltro(sdStDec(i)) Then
            tutti(ne) = i
            ne += 1
        End If
    Next
    Dim massimo As Long = ne - righe
    If massimo < 0 Then
        massimo = 0
    End If
    If sdStPrimo > massimo Then
        sdStPrimo = massimo
    End If
    If sdStPrimo < 0 Then
        sdStPrimo = 0
    End If
    Dim c As Long = 0
    For j As Long = sdStPrimo To ne - 1
        If c >= righe Then
            Exit For
        End If
        idx(c) = tutti(j)
        c += 1
    Next
    Return c
End Function

Sub SdDipingiStato(ByVal dc As HDC, ByVal w As Long, ByVal h As Long)
    SmRett(dc, 0, 0, w, h, Colore(255, 255, 255), Colore(170, 170, 170))
    Dim ampio As Boolean
    Dim hr As Long
    Dim yTesta As Long
    Dim righe As Long
    SdGeometriaStato(w, h, ampio, hr, yTesta, righe)
    Dim xD As Long = 6
    Dim xE As Long = 130
    Dim xV As Long = 400
    Dim xS As Long = 590
    Dim xC As Long = w - 150
    Dim xU As Long = w - 136
    If ampio Then
        SmRett(dc, 1, 1, w - 1, yTesta - 2, Colore(240, 240, 240), -1)
        SmTesto(dc, xD, 4, TX("sd.c_dec", "Decodificatore"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xE, 4, TX("sd.c_disp", "Dispositivo / registro"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xV, 4, TX("sd.c_valore", "Valore (esadecimale)"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xS, 4, TX("sd.c_signif", "Significato"), Colore(70, 70, 70), smFontB, 0)
        SmTesto(dc, xC, 4, TX("sd.c_volte", "Volte"), Colore(70, 70, 70), smFontB, 2)
        SmTesto(dc, xU, 4, TX("sd.c_ultima", "Ultima volta (s)"), Colore(70, 70, 70), smFontB, 0)
    End If
    Dim idx(0 To righe - 1) As Long
    Dim nv As Long = SdElencoStato(idx(), righe)
    If nv = 0 Then
        Dim msg As String
        If SdAttivi() = 0 Then
            msg = TX("sd.l_nessuno", "Nessun decodificatore attivo: premi Decodificatori... e scegli protocollo e pin.")
        Else
            msg = TX("sd.l_attesa", "In attesa di dati sui pin dei decodificatori.")
        End If
        SmTesto(dc, 8, yTesta + 6, SdTaglia(dc, msg, smFontP, w - 16), Colore(120, 120, 120), smFontP, 0)
    End If
    Dim ora As Double = Timer()
    For r As Long = 0 To nv - 1
        Dim i As Long = idx(r)
        Dim y As Long = yTesta + r * hr
        Dim dec As Long = sdStDec(i)
        If sdStCambio(i) > 0 AndAlso ora - sdStCambio(i) < 0.8 Then
            SmRett(dc, 1, y, w - 1, y + hr, Colore(255, 232, 140), -1)
        ElseIf (r Mod 2) = 1 Then
            SmRett(dc, 1, y, w - 1, y + hr, Colore(246, 247, 250), -1)
        End If
        If ampio Then
            Dim yt As Long = y + 2
            SmTesto(dc, xD, yt, SdTaglia(dc, sdD(dec).nome, smFontP, xE - xD - 8), SdColoreDec(dec), smFontP, 0)
            SmTesto(dc, xE, yt, SdTaglia(dc, sdStEtich(i), smFontB, xV - xE - 8), Colore(0, 50, 130), smFontB, 0)
            SmTesto(dc, xV, yt, SdTaglia(dc, sdStValore(i), sdFontM, xS - xV - 8), Colore(20, 20, 20), sdFontM, 0)
            SmTesto(dc, xS, yt, SdTaglia(dc, sdStSignif(i), smFontB, xC - 70 - xS), Colore(0, 100, 30), smFontB, 0)
            SmTesto(dc, xC, yt, CpN(sdStConta(i)), Colore(90, 90, 90), smFontP, 2)
            SmTesto(dc, xU, yt, SdTempoLog(sdStT0(i)), Colore(90, 90, 90), sdFontM, 0)
        Else
            Dim conta As String = Chr(215) & " " & CpN(sdStConta(i))
            Dim lc As Long = SmLarghezzaTesto(dc, conta, smFontP)
            SmTesto(dc, 8, y + 1, SdTaglia(dc, sdStEtich(i), smFontB, w - lc - 24), SdColoreDec(dec), smFontB, 0)
            SmTesto(dc, w - 6, y + 1, conta, Colore(110, 110, 110), smFontP, 2)
            Dim riga2 As String = IIf(sdStSignif(i) <> "", sdStSignif(i), sdStValore(i))
            SmTesto(dc, 18, y + 17, SdTaglia(dc, riga2, sdFontM, w - 24), IIf(sdStSignif(i) <> "", Colore(0, 100, 30), Colore(20, 20, 20)), sdFontM, 0)
        End If
    Next
End Sub

Sub SdSincronizzaVista()
    Dim finestre(0 To 1) As HWND = {hSim, hSdLog}
    For k As Long = 0 To 1
        If finestre(k) <> NULL Then
            CheckDlgButton(finestre(k), IDC_SD_ELENCO, IIf(sdVista = 0, BST_CHECKED, BST_UNCHECKED))
            CheckDlgButton(finestre(k), IDC_SD_STATO, IIf(sdVista = 1, BST_CHECKED, BST_UNCHECKED))
            EnableWindow(GetDlgItem(finestre(k), IDC_SD_BLOCCA), IIf(sdVista = 0, TRUE, FALSE))
        End If
    Next
End Sub

Sub SdVaiTempo(ByVal ep As Long, ByVal t0 As LongInt, ByVal t1 As LongInt, ByVal dec As Long)
    sdSelEp = ep
    sdSelT0 = t0
    sdSelDec = dec
    SdAggiornaTabella()
    If smH = NULL OrElse ep <> sdEpoca OrElse hSimOnde = NULL Then
        Exit Sub
    End If
    Dim rc As RECT
    GetClientRect(hSimOnde, @rc)
    Dim larg As Long = rc.right - SM_ETICHETTE - 6
    If larg < 50 Then
        Exit Sub
    End If
    Dim durata As LongInt = t1 - t0
    If durata < 10 Then
        durata = 10
    End If
    smScala = durata * 1.5 / larg
    If smScala < 0.02 Then
        smScala = 0.02
    End If
    SimImpostaModo(SM_FERMO)
    smVistaFine = t1 + CLngInt(durata * 0.25)
    Dim adesso As LongInt = rsfCiclo(smH)
    If smVistaFine > adesso Then
        smVistaFine = adesso
    End If
    smCurA = t0
    smCurB = t1
    InvalidateRect(hSimOnde, NULL, FALSE)
End Sub

Sub SdVaiA(ByVal i As Long)
    Dim q As Long = SdFisico(i)
    If sdLgDec(q) < 0 Then
        Exit Sub
    End If
    SdVaiTempo(sdLgEp(q), sdLgT0(q), sdLgT1(q), sdLgDec(q))
End Sub

Sub SdScorriDi(ByVal n As Long)
    sdScorri += n
    If sdScorri <= 0 Then
        sdScorri = 0
        sdBloccato = False
    Else
        sdBloccato = True
    End If
    SdSincronizzaBlocca()
    SdAggiornaTabella()
End Sub

Function WndProcSdTab(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dcF As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim dc As HDC = CreateCompatibleDC(dcF)
            Dim bm As HBITMAP = CreateCompatibleBitmap(dcF, rc.right, rc.bottom)
            Dim vb As HGDIOBJ = SelectObject(dc, bm)
            If sdFontM = NULL Then
                sdFontM = CreateFont(-13, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, FIXED_PITCH Or FF_MODERN, "Consolas")
            End If
            If sdVista = 1 Then
                SdDipingiStato(dc, rc.right, rc.bottom)
            Else
                SdDipingi(dc, rc.right, rc.bottom)
            End If
            BitBlt(dcF, 0, 0, rc.right, rc.bottom, dc, 0, 0, SRCCOPY)
            SelectObject(dc, vb)
            DeleteObject(bm)
            DeleteDC(dc)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_ERASEBKGND
            Return 1
        Case WM_MOUSEWHEEL
            If SimRotellaAltrove(hWin, wParam, lParam) Then
                Return 0
            End If
            Dim delta As Long = CShort(HiWord(wParam))
            Dim passi As Long = delta \ 120
            If passi = 0 Then
                passi = IIf(delta > 0, 1, -1)
            End If
            If sdVista = 1 Then
                sdStPrimo -= passi * 3
                If sdStPrimo < 0 Then
                    sdStPrimo = 0
                End If
                SdAggiornaTabella()
            Else
                SdScorriDi(passi * 3)
            End If
            Return 0
        Case WM_LBUTTONDOWN
            SetFocus(hWin)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim ampio As Boolean
            Dim hr As Long
            Dim yTesta As Long
            Dim righe As Long
            SdGeometria(rc.right, rc.bottom, ampio, hr, yTesta, righe)
            Dim yM As Long = CShort(HiWord(lParam))
            If sdVista = 1 Then
                SdGeometriaStato(rc.right, rc.bottom, ampio, hr, yTesta, righe)
                If yM >= yTesta Then
                    Dim rs As Long = (yM - yTesta) \ hr
                    Dim ids(0 To righe - 1) As Long
                    Dim ns As Long = SdElencoStato(ids(), righe)
                    If rs < ns Then
                        Dim k As Long = ids(rs)
                        SdVaiTempo(sdStEp(k), sdStT0(k), sdStT1(k), sdStDec(k))
                    End If
                End If
                Return 0
            End If
            If yM >= yTesta Then
                Dim r As Long = (yM - yTesta) \ hr
                Dim idx(0 To righe - 1) As Long
                Dim nv As Long = SdElenco(righe, idx())
                If r < nv Then
                    SdVaiA(idx(r))
                End If
            End If
            Return 0
        Case WM_KEYDOWN
            Select Case wParam
                Case VK_END
                    sdScorri = 0
                    SdScorriDi(0)
                Case VK_PRIOR
                    SdScorriDi(10)
                Case VK_NEXT
                    SdScorriDi(-10)
            End Select
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function WndProcSdLog(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_CREATE
            hSdLog = hWin
            Dim vecchio As HWND = hGenitoreControlli
            hGenitoreControlli = hWin
            CreaControllo("BUTTON", TX("sd.v_stato", "Stato"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE Or WS_GROUP Or WS_TABSTOP, 8, 8, 90, 28, IDC_SD_STATO)
            CreaControllo("BUTTON", TX("sd.v_elenco", "Elenco"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE, 102, 8, 90, 28, IDC_SD_ELENCO)
            CreaControllo("BUTTON", TX("sd.blocca", "Blocca vista"), BS_AUTOCHECKBOX Or BS_PUSHLIKE Or WS_GROUP Or WS_TABSTOP, 206, 8, 120, 28, IDC_SD_BLOCCA)
            CreaControllo("BUTTON", TX("sd.svuota", "Svuota"), BS_PUSHBUTTON Or WS_TABSTOP, 332, 8, 100, 28, IDC_SD_SVUOTA)
            CreaControllo("BUTTON", TX("sim.esporta_csv", "Esporta in CSV..."), BS_PUSHBUTTON Or WS_TABSTOP, 438, 8, 160, 28, IDC_SM_DECESP)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 606, 10, 300, 300, IDC_SD_FILTRO)
            hGenitoreControlli = vecchio
            hSdLogArea = CreateWindowEx(0, @sdClasseTab, NULL, WS_CHILD Or WS_VISIBLE, 0, 44, 10, 10, hWin, Cast(HMENU, Cast(INT_PTR, IDC_SD_AREA)), hIst, NULL)
            SdRiempiFiltro()
            SdSincronizzaBlocca()
            SdSincronizzaVista()
            Return 0
        Case WM_SIZE
            If hSdLogArea <> NULL Then
                MoveWindow(hSdLogArea, 0, 44, LoWord(lParam), HiWord(lParam) - 44, TRUE)
            End If
            Return 0
        Case WM_COMMAND
            SdComando(hWin, LoWord(wParam), HiWord(wParam))
            Return 0
        Case WM_CLOSE
            DestroyWindow(hWin)
            Return 0
        Case WM_DESTROY
            hSdLogArea = NULL
            hSdLog = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub SdRegistraClassi()
    If sdClassiFatte Then
        Exit Sub
    End If
    sdClassiFatte = True
    Dim wc As WNDCLASSEX
    wc.cbSize = SizeOf(WNDCLASSEX)
    wc.lpfnWndProc = @WndProcSdTab
    wc.hInstance = hIst
    wc.hCursor = LoadCursor(NULL, IDC_ARROW)
    wc.lpszClassName = @sdClasseTab
    RegisterClassEx(@wc)
    Dim wl As WNDCLASSEX
    wl.cbSize = SizeOf(WNDCLASSEX)
    wl.lpfnWndProc = @WndProcSdLog
    wl.hInstance = hIst
    wl.hCursor = LoadCursor(NULL, IDC_ARROW)
    wl.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
    wl.lpszClassName = @sdClasseLog
    RegisterClassEx(@wl)
End Sub

Sub SdApriLog()
    If hSdLog <> NULL Then
        ShowWindow(hSdLog, SW_RESTORE)
        SetForegroundWindow(hSdLog)
        Exit Sub
    End If
    SdRegistraClassi()
    Dim mi As MONITORINFO
    mi.cbSize = SizeOf(MONITORINFO)
    GetMonitorInfo(MonitorFromWindow(hSim, MONITOR_DEFAULTTOPRIMARY), @mi)
    Dim area As RECT = mi.rcWork
    Dim larg As Long = (area.right - area.left) * 85 \ 100
    Dim alt As Long = (area.bottom - area.top) * 75 \ 100
    Dim titolo As String = TX("sd.l_titolo", "Monitor dei protocolli")
    Dim h As HWND = CreateWindowEx(0, @sdClasseLog, StrPtr(titolo), WS_OVERLAPPEDWINDOW, _
                                   area.left + (area.right - area.left - larg) \ 2, area.top + (area.bottom - area.top - alt) \ 2, larg, alt, hSim, NULL, hIst, NULL)
    If h = NULL Then
        Exit Sub
    End If
    ShowWindow(h, SW_SHOW)
End Sub

Function SdComando(ByVal hWin As HWND, ByVal id As Long, ByVal notifica As Long) As Boolean
    Select Case id
        Case IDC_SD_CONFIG
            SdApriFinestra(-1)
        Case IDC_SM_DECESP
            SdEsporta()
        Case IDC_SD_BLOCCA
            sdBloccato = CBool(IsDlgButtonChecked(hWin, IDC_SD_BLOCCA) = BST_CHECKED)
            If sdBloccato = False Then
                sdScorri = 0
            End If
            SdSincronizzaBlocca()
            SdAggiornaTabella()
        Case IDC_SD_SVUOTA
            SdSvuotaLog()
        Case IDC_SD_FILTRO
            If notifica = CBN_SELCHANGE Then
                Dim hc As HWND = GetDlgItem(hWin, IDC_SD_FILTRO)
                Dim k As Long = SendMessage(hc, CB_GETCURSEL, 0, 0)
                sdFiltro = IIf(k > 0, CLng(SendMessage(hc, CB_GETITEMDATA, k, 0)), -1)
                sdScorri = 0
                sdBloccato = False
                SdRiempiFiltro()
                SdSincronizzaBlocca()
                SdAggiornaTabella()
            End If
        Case IDC_SD_FINESTRA
            SdApriLog()
        Case IDC_SD_ELENCO, IDC_SD_STATO
            sdVista = IIf(id = IDC_SD_STATO, 1, 0)
            SdSincronizzaVista()
            SdAggiornaTabella()
        Case Else
            Return False
    End Select
    Return True
End Function

Sub SdCreaTabella(ByVal genitore As HWND)
    SdRegistraClassi()
    Dim vecchio As HWND = hGenitoreControlli
    hGenitoreControlli = genitore
    CreaControllo("BUTTON", TX("sim.decodificatori", "Decodificatori..."), BS_PUSHBUTTON Or WS_TABSTOP, 0, 0, 10, 10, IDC_SD_CONFIG)
    CreaControllo("BUTTON", TX("sd.blocca", "Blocca vista"), BS_AUTOCHECKBOX Or BS_PUSHLIKE Or WS_TABSTOP, 0, 0, 10, 10, IDC_SD_BLOCCA)
    CreaControllo("BUTTON", TX("sd.svuota", "Svuota"), BS_PUSHBUTTON Or WS_TABSTOP, 0, 0, 10, 10, IDC_SD_SVUOTA)
    CreaControllo("BUTTON", TX("sd.finestra", "Apri in una finestra"), BS_PUSHBUTTON Or WS_TABSTOP, 0, 0, 10, 10, IDC_SD_FINESTRA)
    CreaControllo("BUTTON", TX("sd.v_stato", "Stato"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE Or WS_GROUP Or WS_TABSTOP, 0, 0, 10, 10, IDC_SD_STATO)
    CreaControllo("BUTTON", TX("sd.v_elenco", "Elenco"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE, 0, 0, 10, 10, IDC_SD_ELENCO)
    CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_GROUP Or WS_TABSTOP, 0, 0, 10, 10, IDC_SD_FILTRO)
    hGenitoreControlli = vecchio
    hSdTab = CreateWindowEx(0, @sdClasseTab, NULL, WS_CHILD, 0, 0, 10, 10, genitore, Cast(HMENU, Cast(INT_PTR, IDC_SM_DECTAB)), hIst, NULL)
    SdRiempiFiltro()
    SdSincronizzaVista()
End Sub

Sub SdDisponi(ByVal xR As Long, ByVal yC As Long, ByVal fondo As Long)
    MoveWindow(GetDlgItem(hSim, IDC_SD_CONFIG), xR, yC, 170, 26, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SM_DECESP), xR + 174, yC, 170, 26, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SD_BLOCCA), xR, yC + 30, 110, 26, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SD_SVUOTA), xR + 114, yC + 30, 80, 26, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SD_FINESTRA), xR + 198, yC + 30, 146, 26, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SD_STATO), xR, yC + 60, 64, 26, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SD_ELENCO), xR + 68, yC + 60, 64, 26, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SD_FILTRO), xR + 136, yC + 60, 208, 300, TRUE)
    MoveWindow(hSdTab, xR, yC + 92, 344, fondo - yC - 92, TRUE)
End Sub

Sub SdMostra(ByVal mostra As Boolean)
    Dim s As Long = IIf(mostra, SW_SHOW, SW_HIDE)
    ShowWindow(GetDlgItem(hSim, IDC_SD_CONFIG), s)
    ShowWindow(GetDlgItem(hSim, IDC_SM_DECESP), s)
    ShowWindow(GetDlgItem(hSim, IDC_SD_BLOCCA), s)
    ShowWindow(GetDlgItem(hSim, IDC_SD_SVUOTA), s)
    ShowWindow(GetDlgItem(hSim, IDC_SD_FINESTRA), s)
    ShowWindow(GetDlgItem(hSim, IDC_SD_FILTRO), s)
    ShowWindow(GetDlgItem(hSim, IDC_SD_STATO), s)
    ShowWindow(GetDlgItem(hSim, IDC_SD_ELENCO), s)
    ShowWindow(hSdTab, s)
End Sub

Function SdNomePin(ByVal p As Long) As String
    If p < 0 Then
        Return "-"
    End If
    Return SimNomePin(p)
End Function

Function SdTestoSchema() As String
    Dim t As String
    For i As Long = 0 To SD_N - 1
        If sdD(i).proto = 0 Then
            Continue For
        End If
        Dim pins As String
        For r As Long = 0 To 15
            pins &= IIf(r > 0, ",", "") & SdNomePin(sdD(i).pin(r))
        Next
        t &= "dec" & CpN(i) & "=" & CpN(sdD(i).proto) & "|" & SostituisciTesto(sdD(i).nome, "|", "/") & "|" & pins
        For k As Long = 0 To 5
            t &= "|" & SostituisciTesto(sdD(i).opz(k), "|", "/")
        Next
        t &= NL()
    Next
    Return t
End Function

Sub SdLeggiSchema(ByRef chiave As String, ByRef valore As String)
    Dim i As Long = ValInt(Mid(chiave, 4))
    If i < 0 OrElse i >= SD_N Then
        Exit Sub
    End If
    Dim p As Long = ValInt(SimCampo(valore, 0))
    If p < 1 OrElse p > SD_ULTIMO Then
        Exit Sub
    End If
    sdD(i).proto = p
    sdD(i).nome = SimCampo(valore, 1)
    Dim pins() As String
    Dim np As Long = CpCampi(SimCampo(valore, 2), ",", pins())
    For r As Long = 0 To 15
        sdD(i).pin(r) = IIf(r < np, SimIndiceDaNome(pins(r)), -1)
    Next
    For k As Long = 0 To 5
        sdD(i).opz(k) = SimCampo(valore, 3 + k)
    Next
End Sub

Function SdCsv(ByRef s As String) As String
    Return """" & SostituisciTesto(s, """", """""") & """"
End Function

Sub SdEsporta()
    If sdLgN = 0 Then
        Exit Sub
    End If
    Dim buffer As ZString * 1024 = "protocolli.csv"
    Dim filtro As String = "CSV (*.csv)" & Chr(0) & "*.csv" & Chr(0) & Chr(0)
    Dim ofn As OPENFILENAME
    ofn.lStructSize = SizeOf(OPENFILENAME)
    ofn.hwndOwner = IIf(hSdLog <> NULL, hSdLog, hSim)
    ofn.lpstrFilter = StrPtr(filtro)
    ofn.lpstrFile = @buffer
    ofn.nMaxFile = 1024
    Dim estensione As String = "csv"
    ofn.lpstrDefExt = StrPtr(estensione)
    ofn.Flags = OFN_OVERWRITEPROMPT Or OFN_PATHMUSTEXIST
    If GetSaveFileName(@ofn) = 0 Then
        Exit Sub
    End If
    Dim t As String = "tempo_s;decodificatore;comando;dati;testo;nota;errore" & NL()
    For i As Long = 0 To sdLgN - 1
        Dim q As Long = SdFisico(i)
        If sdLgDec(q) < 0 Then
            t &= ";;;" & SdCsv(sdLgDati(q)) & ";;;" & NL()
            Continue For
        End If
        t &= SdTempoLog(sdLgT0(q)) & ";" & SdCsv(sdD(sdLgDec(q)).nome) & ";" & SdCsv(sdLgCmd(q)) & ";" & SdCsv(sdLgDati(q)) & ";" & _
             SdCsv(sdLgTesto(q)) & ";" & SdCsv(sdLgNota(q)) & ";" & IIf(sdLgErr(q) <> 0, "1", "0") & NL()
    Next
    Dim percorso As String = buffer
    If ScriviFileBinario(percorso, t) = False Then
        MessaggioVoce(hSim, TX("msg.non_sono_riuscito_a_salvare_il_file", "Non sono riuscito a salvare il file:") & NL() & percorso, NOME_APP, MB_ICONERROR)
    End If
End Sub

Sub SdRiempiPin()
    sdPinN = 0
    Erase sdPinElenco
    For p As Long = 0 To SM_NPORTE - 1
        If (smPorte And (1 Shl p)) = 0 Then
            Continue For
        End If
        For b As Long = 0 To 7
            If SimPinEsiste(p * 8 + b) = False Then
                Continue For
            End If
            ReDim Preserve sdPinElenco(0 To sdPinN)
            sdPinElenco(sdPinN) = p * 8 + b
            sdPinN += 1
        Next
    Next
End Sub

Sub SdAggiornaFinestra()
    If hSdFin = NULL Then
        Exit Sub
    End If
    sdAggiornando = True
    For s As Long = 0 To SD_N - 1
        Dim t As String = CpN(s + 1) & ": " & IIf(sdD(s).proto > 0, CpNomeCorto(sdD(s).nome, 14), "-")
        SetWindowText(GetDlgItem(hSdFin, IDC_SD_SLOT0 + s), StrPtr(t))
    Next
    CheckRadioButton(hSdFin, IDC_SD_SLOT0, IDC_SD_SLOT0 + SD_N - 1, IDC_SD_SLOT0 + sdSlot)
    Dim i As Long = sdSlot
    SendMessage(GetDlgItem(hSdFin, IDC_SD_PROTO), CB_SETCURSEL, sdD(i).proto, 0)
    Dim hn As HWND = GetDlgItem(hSdFin, IDC_SD_NOME)
    SetWindowText(hn, StrPtr(sdD(i).nome))
    EnableWindow(hn, IIf(sdD(i).proto > 0, TRUE, FALSE))
    Dim nr As Long = SdNumRuoli(sdD(i).proto)
    For r As Long = 0 To 15
        Dim hEt As HWND = GetDlgItem(hSdFin, IDC_SD_PET0 + r)
        Dim hP As HWND = GetDlgItem(hSdFin, IDC_SD_PIN0 + r)
        If r < nr Then
            Dim et As String = SdNomeRuolo(i, r) & ":"
            SetWindowText(hEt, StrPtr(et))
            Dim sel As Long = 0
            For k As Long = 0 To sdPinN - 1
                If sdPinElenco(k) = sdD(i).pin(r) Then
                    sel = k + 1
                End If
            Next
            SendMessage(hP, CB_SETCURSEL, sel, 0)
            ShowWindow(hEt, SW_SHOW)
            ShowWindow(hP, SW_SHOW)
        Else
            ShowWindow(hEt, SW_HIDE)
            ShowWindow(hP, SW_HIDE)
        End If
    Next
    Dim etq As String
    Dim elq As String
    Dim mdq As Boolean
    Dim prq As String
    ShowWindow(GetDlgItem(hSdFin, IDC_SD_AIUTO + 1), IIf(SdOpzione(sdD(i).proto, 0, etq, elq, mdq, prq), SW_SHOW, SW_HIDE))
    For k As Long = 0 To 5
        Dim et As String
        Dim el As String
        Dim md As Boolean
        Dim pr As String
        Dim hEt As HWND = GetDlgItem(hSdFin, IDC_SD_OET0 + k)
        Dim hL As HWND = GetDlgItem(hSdFin, IDC_SD_OL0 + k)
        Dim hE As HWND = GetDlgItem(hSdFin, IDC_SD_OE0 + k)
        If SdOpzione(sdD(i).proto, k, et, el, md, pr) Then
            SetWindowText(hEt, StrPtr(et))
            ShowWindow(hEt, SW_SHOW)
            If md Then
                CpRiempiCombo(hE, el, -1)
                SetWindowText(hE, StrPtr(sdD(i).opz(k)))
                ShowWindow(hE, SW_SHOW)
                ShowWindow(hL, SW_HIDE)
            Else
                CpRiempiCombo(hL, el, ValInt(sdD(i).opz(k)))
                ShowWindow(hL, SW_SHOW)
                ShowWindow(hE, SW_HIDE)
            End If
        Else
            ShowWindow(hEt, SW_HIDE)
            ShowWindow(hL, SW_HIDE)
            ShowWindow(hE, SW_HIDE)
        End If
    Next
    sdAggiornando = False
End Sub

Sub SdAssicuraCanali(ByVal i As Long)
    For r As Long = 0 To SdNumRuoli(sdD(i).proto) - 1
        If sdD(i).pin(r) >= 0 Then
            SimAggiungiCanale(sdD(i).pin(r))
        End If
    Next
End Sub

Sub SdProponi()
    Dim c As String = CartellaProgetto()
    Dim testo As String
    If c = "" OrElse CpLeggiFile(c & "\pin_config.ini", testo) = False Then
        MessaggioVoce(hSdFin, TX("sd.no_config", "Nel progetto non c'è pin_config.ini: assegna i pin con il configuratore pin e periferiche, oppure a mano."), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    Dim mcuS As String
    Dim schS As String
    Dim contS As String
    Dim codS As String
    CpLeggiConfig(testo, mcuS, schS, contS, codS)
    Dim aggiunti As Long = 0
    For b As Long = 0 To cpBN - 1
        Dim p As Long = 0
        Dim mappa(0 To 15) As Long
        For r As Long = 0 To 15
            mappa(r) = -1
        Next
        Select Case cpB(b).tipo
            Case CPT_UART, CPT_SUART
                p = SD_UART
                mappa(0) = 1
            Case CPT_SPI, CPT_SSPI
                p = SD_SPI
                mappa(0) = 2
                mappa(1) = 0
                mappa(2) = 1
            Case CPT_I2C, CPT_SI2C
                p = SD_I2C
                mappa(0) = 0
                mappa(1) = 1
            Case CPT_OW
                p = SD_OW
                mappa(0) = 0
            Case CPT_DIGI
                p = SD_DIGI
                mappa(0) = 0
                mappa(1) = 1
                mappa(2) = 2
            Case CPT_GPIB
                p = SD_GPIB
                For r As Long = 0 To 15
                    mappa(r) = r
                Next
        End Select
        If p = 0 Then
            Continue For
        End If
        Dim libero As Long = -1
        For s As Long = 0 To SD_N - 1
            If sdD(s).proto = 0 Then
                libero = s
                Exit For
            End If
        Next
        If libero < 0 Then
            Exit For
        End If
        SdImpostaProto(libero, p)
        sdD(libero).nome = cpB(b).nome
        For r As Long = 0 To 15
            If mappa(r) >= 0 Then
                Dim pad As String = cpB(b).pad(mappa(r))
                If (cpB(b).tipo = CPT_UART OrElse cpB(b).tipo = CPT_SUART) AndAlso pad = "" Then
                    pad = cpB(b).pad(0)
                End If
                If pad <> "" AndAlso CpPorta(pad) Then
                    sdD(libero).pin(r) = SimIndiceDaNome(pad)
                End If
            End If
        Next
        Select Case cpB(b).tipo
            Case CPT_UART
                sdD(libero).opz(0) = cpB(b).opz(1)
            Case CPT_SUART
                sdD(libero).opz(0) = cpB(b).opz(0)
            Case CPT_SPI
                sdD(libero).opz(0) = cpB(b).opz(1)
                sdD(libero).opz(1) = cpB(b).opz(2)
                sdD(libero).pin(3) = SimIndiceDaNome(CpPadConFunzione("SS"))
            Case CPT_SSPI
                sdD(libero).opz(0) = cpB(b).opz(0)
                sdD(libero).opz(1) = cpB(b).opz(1)
            Case CPT_DIGI
                sdD(libero).opz(0) = cpB(b).opz(0)
                sdD(libero).opz(1) = cpB(b).opz(1)
            Case CPT_GPIB
                sdD(libero).opz(0) = IIf(ValInt(cpB(b).opz(1)) = 2, "1", "0")
        End Select
        SdAssicuraCanali(libero)
        aggiunti += 1
    Next
    If aggiunti = 0 Then
        MessaggioVoce(hSdFin, TX("sd.niente_da_proporre", "Nel configuratore non ci sono periferiche da decodificare, oppure i quattro decodificatori sono già tutti usati."), NOME_APP, MB_ICONINFORMATION)
    End If
    SdAggiornaFinestra()
    InvalidateRect(hSimOnde, NULL, FALSE)
End Sub

Function WndProcSdFin(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_CREATE
            hSdFin = hWin
            sdAggiornando = True
            hGenitoreControlli = hWin
            For s As Long = 0 To SD_N - 1
                CreaControllo("BUTTON", CpN(s + 1), BS_AUTORADIOBUTTON Or BS_PUSHLIKE Or IIf(s = 0, WS_GROUP, 0) Or WS_TABSTOP, 12 + s * 166, 12, 160, 28, IDC_SD_SLOT0 + s)
            Next
            CreaControllo("STATIC", TX("sd.protocollo", "Protocollo:"), SS_LEFT, 12, 56, 120, 20, 0)
            Dim hp As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 136, 52, 300, 300, IDC_SD_PROTO)
            For p As Long = 0 To SD_ULTIMO
                Dim tp As String = SdNomeProto(p)
                SendMessage(hp, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tp)))
            Next
            SendMessage(hp, CB_SETMINVISIBLE, SD_ULTIMO + 1, 0)
            CreaControllo("STATIC", TX("sd.nome", "Nome:"), SS_LEFT, 12, 90, 120, 20, 0)
            CreaControllo("EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, 136, 86, 300, 24, IDC_SD_NOME, WS_EX_CLIENTEDGE)
            CreaControllo("STATIC", TX("sd.pin", "Pin osservati:"), SS_LEFT, 12, 124, 300, 20, 0)
            SdRiempiPin()
            For r As Long = 0 To 15
                Dim x As Long = IIf(r < 8, 12, 340)
                Dim y As Long = 148 + (r Mod 8) * 30
                CreaControllo("STATIC", "", SS_LEFT, x, y + 4, 150, 20, IDC_SD_PET0 + r)
                Dim hc As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, x + 152, y, 150, 400, IDC_SD_PIN0 + r)
                Dim nessuno As String = "-"
                SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(nessuno)))
                For k As Long = 0 To sdPinN - 1
                    Dim tn As String = SimNomePinLungo(sdPinElenco(k))
                    SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tn)))
                Next
                SendMessage(hc, CB_SETMINVISIBLE, IIf(sdPinN + 1 > 40, 40, sdPinN + 1), 0)
            Next
            CreaControllo("STATIC", TX("sd.opzioni", "Opzioni:"), SS_LEFT, 12, 394, 300, 20, IDC_SD_AIUTO + 1)
            For k As Long = 0 To 5
                Dim y As Long = 418 + k * 32
                CreaControllo("STATIC", "", SS_LEFT, 12, y + 4, 300, 20, IDC_SD_OET0 + k)
                CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 316, y, 346, 300, IDC_SD_OL0 + k)
                CreaControllo("COMBOBOX", "", CBS_DROPDOWN Or WS_TABSTOP, 316, y, 346, 300, IDC_SD_OE0 + k)
            Next
            CreaControllo("STATIC", TX("sd.aiuto2", "Come si usa: scegli il protocollo e i pin su cui passano i segnali, poi avvia la simulazione. " & _
                          "La decodifica è continua: i messaggi si accodano uno dopo l'altro nella scheda Protocolli del pannello di destra " & _
                          "(pulsante Apri in una finestra per vederli in grande). Un clic su un messaggio porta l'analizzatore logico sui segnali di quel messaggio."), _
                          SS_LEFT, 12, 612, 650, 66, IDC_SD_AIUTO)
            CreaControllo("BUTTON", TX("sd.proponi", "Proponi dal configuratore pin"), BS_PUSHBUTTON Or WS_TABSTOP, 12, 686, 300, 30, IDC_SD_PROPONI)
            CreaControllo("BUTTON", TX("cp.chiudi", "Chiudi"), BS_DEFPUSHBUTTON Or WS_TABSTOP, 562, 686, 100, 30, IDC_SD_CHIUDI)
            sdAggiornando = False
            SdAggiornaFinestra()
            Return 0
        Case WM_COMMAND
            If sdAggiornando Then
                Return 0
            End If
            Dim id As Long = LoWord(wParam)
            Dim nt As Long = HiWord(wParam)
            Dim i As Long = sdSlot
            Select Case id
                Case IDC_SD_SLOT0 To IDC_SD_SLOT0 + SD_N - 1
                    If nt = BN_CLICKED Then
                        sdSlot = id - IDC_SD_SLOT0
                        SdAggiornaFinestra()
                    End If
                Case IDC_SD_PROTO
                    If nt = CBN_SELCHANGE Then
                        Dim p As Long = SendMessage(GetDlgItem(hWin, IDC_SD_PROTO), CB_GETCURSEL, 0, 0)
                        sdD(i).nome = ""
                        SdImpostaProto(i, p)
                        If p = 0 Then
                            sdD(i).nome = ""
                        End If
                        SdAggiornaFinestra()
                        InvalidateRect(hSimOnde, NULL, FALSE)
                    End If
                Case IDC_SD_NOME
                    If nt = EN_CHANGE Then
                        sdD(i).nome = CpTestoCombo(GetDlgItem(hWin, IDC_SD_NOME))
                        sdAggiornando = True
                        Dim t As String = CpN(i + 1) & ": " & CpNomeCorto(sdD(i).nome, 14)
                        SetWindowText(GetDlgItem(hWin, IDC_SD_SLOT0 + i), StrPtr(t))
                        sdAggiornando = False
                        InvalidateRect(hSimOnde, NULL, FALSE)
                    End If
                Case IDC_SD_PIN0 To IDC_SD_PIN0 + 15
                    If nt = CBN_SELCHANGE Then
                        Dim r As Long = id - IDC_SD_PIN0
                        Dim k As Long = SendMessage(GetDlgItem(hWin, id), CB_GETCURSEL, 0, 0)
                        sdD(i).pin(r) = IIf(k >= 1 AndAlso k <= sdPinN, sdPinElenco(k - 1), -1)
                        SdAssicuraCanali(i)
                        InvalidateRect(hSimOnde, NULL, FALSE)
                    End If
                Case IDC_SD_OL0 To IDC_SD_OL0 + 5
                    If nt = CBN_SELCHANGE Then
                        sdD(i).opz(id - IDC_SD_OL0) = CpN(SendMessage(GetDlgItem(hWin, id), CB_GETCURSEL, 0, 0))
                        If sdD(i).proto = SD_SYNC Then
                            SdAggiornaFinestra()
                        End If
                        InvalidateRect(hSimOnde, NULL, FALSE)
                    End If
                Case IDC_SD_OE0 To IDC_SD_OE0 + 5
                    Dim k As Long = id - IDC_SD_OE0
                    Dim h As HWND = GetDlgItem(hWin, id)
                    If nt = CBN_SELCHANGE Then
                        Dim s As Long = SendMessage(h, CB_GETCURSEL, 0, 0)
                        If s >= 0 Then
                            sdD(i).opz(k) = CpTestoVoce(h, s)
                        End If
                    ElseIf nt = CBN_EDITCHANGE Then
                        sdD(i).opz(k) = CpTestoCombo(h)
                    Else
                        Return 0
                    End If
                    If sdD(i).proto = SD_SYNC AndAlso k = 4 Then
                        sdAggiornando = True
                        For r As Long = 0 To 2
                            Dim et As String = SdNomeRuolo(i, r) & ":"
                            SetWindowText(GetDlgItem(hWin, IDC_SD_PET0 + r), StrPtr(et))
                        Next
                        sdAggiornando = False
                    End If
                    InvalidateRect(hSimOnde, NULL, FALSE)
                Case IDC_SD_PROPONI
                    SdProponi()
                Case IDC_SD_CHIUDI, IDCANCEL
                    SendMessage(hWin, WM_CLOSE, 0, 0)
            End Select
            Return 0
        Case WM_CLOSE
            SimSalvaSchema()
            DestroyWindow(hWin)
            Return 0
        Case WM_DESTROY
            hSdFin = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub SdApriFinestra(ByVal slot As Long)
    If hSdFin <> NULL Then
        SetForegroundWindow(hSdFin)
        Exit Sub
    End If
    If slot >= 0 AndAlso slot < SD_N Then
        sdSlot = slot
    End If
    Static fatta As Boolean
    If fatta = False Then
        fatta = True
        Dim wc As WNDCLASSEX
        wc.cbSize = SizeOf(WNDCLASSEX)
        wc.lpfnWndProc = @WndProcSdFin
        wc.hInstance = hIst
        wc.hCursor = LoadCursor(NULL, IDC_ARROW)
        wc.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
        wc.lpszClassName = @sdClasseFin
        RegisterClassEx(@wc)
    End If
    Dim primaConf As String = SdTestoSchema()
    Dim titolo As String = TX("sd.titolo", "Decodificatori dei protocolli")
    Dim h As HWND = SelCreaFinestra(hSim, sdClasseFin, titolo, 674, 728)
    If h = NULL Then
        Exit Sub
    End If
    SelCicloModale(hSim, hSdFin)
    If SdTestoSchema() <> primaConf Then
        SdRiparti()
    End If
    If SdAttivi() > 0 Then
        SimMostraScheda(3)
    End If
    InvalidateRect(hSimOnde, NULL, FALSE)
End Sub
