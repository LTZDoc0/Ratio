#ifdef __FB_WIN32__
Const CP_SEP = "\"
#else
Const CP_SEP = "/"
#endif

Function CpCampi(ByRef t As String, ByRef sep As String, v() As String) As Long
    Dim n As Long = 0
    Dim p As Long = 1
    Erase v
    If t = "" Then
        Return 0
    End If
    Do
        Dim q As Long = InStr(p, t, sep)
        ReDim Preserve v(0 To n)
        If q = 0 Then
            v(n) = Mid(t, p)
            n += 1
            Exit Do
        End If
        v(n) = Mid(t, p, q - p)
        n += 1
        p = q + Len(sep)
    Loop
    Return n
End Function

Function CpLeggiFile(ByRef percorso As String, ByRef s As String) As Boolean
    Dim f As Long = FreeFile
    s = ""
    If Open(percorso For Binary Access Read As #f) <> 0 Then
        Return False
    End If
    Dim n As LongInt = LOF(f)
    If n > 0 Then
        s = Space(n)
        Get #f, , s
    End If
    Close #f
    Return True
End Function

Function CpRighe(ByRef s As String, v() As String) As Long
    Dim t As String = s
    Dim p As Long = InStr(t, Chr(13))
    Do While p > 0
        t = Left(t, p - 1) & Mid(t, p + 1)
        p = InStr(p, t, Chr(13))
    Loop
    Return CpCampi(t, Chr(10), v())
End Function

Function CpSostituisci(ByRef s As String, ByRef da As String, ByRef a As String) As String
    If da = "" Then
        Return s
    End If
    Dim r As String
    Dim p As Long = 1
    Do
        Dim q As Long = InStr(p, s, da)
        If q = 0 Then
            r &= Mid(s, p)
            Exit Do
        End If
        r &= Mid(s, p, q - p) & a
        p = q + Len(da)
    Loop
    Return r
End Function

Function CpN(ByVal v As LongInt) As String
    Return LTrim(Str(v))
End Function

Function CpDefinito(ByRef nome As String) As Boolean
    Return CBool(InStr(cpDef, " " & nome & " ") > 0)
End Function

Function CpIndicePin(ByRef pad As String) As Long
    For i As Long = 0 To cpPinN - 1
        If cpPinPad(i) = pad Then
            Return i
        End If
    Next
    Return -1
End Function

Function CpFunzioni(ByRef pad As String) As String
    Dim i As Long = CpIndicePin(pad)
    If i < 0 Then
        Return ""
    End If
    Return cpPinFun(i)
End Function

Function CpHa(ByRef pad As String, ByRef f As String) As Boolean
    Return CBool(InStr("," & CpFunzioni(pad) & ",", "," & f & ",") > 0)
End Function

Function CpFunzioneCon(ByRef pad As String, ByRef prefisso As String) As String
    If cpFam <> "" Then
        Return CpArmToken(pad, prefisso)
    End If
    Dim v() As String
    Dim n As Long = CpCampi(CpFunzioni(pad), ",", v())
    For k As Long = 0 To n - 1
        If Left(v(k), Len(prefisso)) = prefisso Then
            Dim resto As String = Mid(v(k), Len(prefisso) + 1)
            If resto <> "" AndAlso Asc(resto) >= 48 AndAlso Asc(resto) <= 57 Then
                Return v(k)
            End If
        End If
    Next
    Return ""
End Function

Function CpPadConFunzione(ByRef f As String) As String
    For i As Long = 0 To cpPinN - 1
        If InStr("," & cpPinFun(i) & ",", "," & f & ",") > 0 Then
            Return cpPinPad(i)
        End If
    Next
    Return ""
End Function

Function CpPorta(ByRef pad As String) As Boolean
    If cpFam <> "" Then
        Return CBool(CpIndicePin(pad) >= 0)
    End If
    Return CBool(Len(pad) = 3 AndAlso Left(pad, 1) = "P" AndAlso Asc(pad, 3) >= 48 AndAlso Asc(pad, 3) <= 55)
End Function

Function CpCaricaMicro(ByRef mcu As String) As Boolean
    Dim s As String
    Dim nome As String = LCase(mcu)
    If cpFam <> "" Then
        nome = CpArmFile(mcu)
        If nome = "" OrElse CpLeggiSezioneArm(nome, s) = False Then
            Return False
        End If
    End If
    For giro As Long = 0 To 2
        If cpFam <> "" Then
            Exit For
        End If
        If CpLeggiFile(cpCartella & CP_SEP & nome & ".txt", s) = False Then
            Return False
        End If
        If Left(s, 6) = "alias=" Then
            nome = Trim(Mid(s, 7))
            nome = CpSostituisci(CpSostituisci(nome, Chr(13), ""), Chr(10), "")
        Else
            Exit For
        End If
    Next
    cpMcu = IIf(cpFam <> "", mcu, nome)
    cpNomeMcu = UCase(nome)
    cpDef = " "
    cpSerie = ""
    cpRiservati = ","
    cpPinN = 0
    cpContN = 0
    cpReset = ""
    cpXtal = ","
    For k As Long = 0 To 9
        cpTimer(k) = ""
    Next
    Erase cpPinPad, cpPinFun, cpContNome, cpContPad
    Dim r() As String
    Dim nr As Long = CpRighe(s, r())
    For i As Long = 0 To nr - 1
        Dim u As Long = InStr(r(i), "=")
        If u = 0 Then
            Continue For
        End If
        Dim k As String = Left(r(i), u - 1)
        Dim v As String = Mid(r(i), u + 1)
        Dim b As Long = InStr(v, "|")
        Select Case k
            Case "nome"
                cpNomeMcu = v
            Case "contenitore"
                ReDim Preserve cpContNome(0 To cpContN)
                ReDim Preserve cpContPad(0 To cpContN)
                cpContNome(cpContN) = Left(v, b - 1)
                cpContPad(cpContN) = Mid(v, b + 1)
                cpContN += 1
            Case "pin"
                ReDim Preserve cpPinPad(0 To cpPinN)
                ReDim Preserve cpPinFun(0 To cpPinN)
                cpPinPad(cpPinN) = Left(v, b - 1)
                cpPinFun(cpPinN) = Mid(v, b + 1)
                cpPinN += 1
            Case "timer"
                Dim t As Long = Val(Left(v, b - 1))
                If t >= 0 AndAlso t <= 9 Then
                    cpTimer(t) = Mid(v, b + 1)
                End If
            Case "reset"
                cpReset = v
            Case "xtal"
                cpXtal = "," & v & ","
            Case "def"
                cpDef = " " & v & " "
            Case "serie"
                cpSerie = Mid(v, 6)
            Case "riservati"
                cpRiservati = "," & v & ","
        End Select
    Next
    cpCont = 0
    Return CBool(cpPinN > 0)
End Function

Sub CpCaricaSchede()
    cpSchN = 0
    cpVarN = 0
    Erase cpSchId, cpSchNome, cpSchFqbn, cpSchVar, cpSchCont, cpSchFile, cpVarNome, cpVarA0, cpVarDig
    Dim s As String
    If CpLeggiFile(cpCartella & CP_SEP & "schede.txt", s) = False Then
        Exit Sub
    End If
    Dim r() As String
    Dim nr As Long = CpRighe(s, r())
    Dim tipo As Long = 0
    For i As Long = 0 To nr - 1
        Dim l As String = Trim(r(i))
        If l = "" Then
            Continue For
        End If
        If Left(l, 10) = "[variante:" Then
            ReDim Preserve cpVarNome(0 To cpVarN)
            ReDim Preserve cpVarA0(0 To cpVarN)
            ReDim Preserve cpVarDig(0 To cpVarN)
            cpVarNome(cpVarN) = Mid(l, 11, Len(l) - 11)
            cpVarN += 1
            tipo = 1
            Continue For
        End If
        If Left(l, 8) = "[scheda:" Then
            ReDim Preserve cpSchId(0 To cpSchN)
            ReDim Preserve cpSchNome(0 To cpSchN)
            ReDim Preserve cpSchFqbn(0 To cpSchN)
            ReDim Preserve cpSchVar(0 To cpSchN)
            ReDim Preserve cpSchCont(0 To cpSchN)
            ReDim Preserve cpSchFile(0 To cpSchN)
            cpSchId(cpSchN) = Mid(l, 9, Len(l) - 9)
            cpSchN += 1
            tipo = 2
            Continue For
        End If
        Dim u As Long = InStr(l, "=")
        If u = 0 Then
            Continue For
        End If
        Dim k As String = Left(l, u - 1)
        Dim v As String = Mid(l, u + 1)
        If tipo = 1 Then
            If k = "a0" Then
                cpVarA0(cpVarN - 1) = Val(v)
            ElseIf k = "digitali" Then
                cpVarDig(cpVarN - 1) = v
            End If
        ElseIf tipo = 2 Then
            Dim j As Long = cpSchN - 1
            Select Case k
                Case "nome"
                    cpSchNome(j) = v
                Case "fqbn"
                    cpSchFqbn(j) = v
                Case "variante"
                    cpSchVar(j) = v
                Case "contenitore"
                    cpSchCont(j) = v
                Case "fila"
                    If cpSchFile(j) <> "" Then
                        cpSchFile(j) &= Chr(10)
                    End If
                    cpSchFile(j) &= v
            End Select
        End If
    Next
End Sub

Function CpVariante() As Long
    If cpScheda < 0 OrElse cpScheda >= cpSchN Then
        Return -1
    End If
    For i As Long = 0 To cpVarN - 1
        If cpVarNome(i) = cpSchVar(cpScheda) Then
            Return i
        End If
    Next
    Return -1
End Function

Function CpArdNumero(ByRef pad As String) As Long
    Dim vi As Long = CpVariante()
    If vi < 0 OrElse CpPorta(pad) = False Then
        Return -1
    End If
    Dim d() As String
    Dim n As Long = CpCampi(cpVarDig(vi), ",", d())
    For k As Long = 0 To n - 1
        If d(k) = pad Then
            Return k
        End If
    Next
    Return -1
End Function

Function CpArdEtichetta(ByRef pad As String) As String
    Dim vi As Long = CpVariante()
    If vi < 0 Then
        Return ""
    End If
    If Left(pad, 3) = "ADC" Then
        Return "A" & Mid(pad, 4)
    End If
    Dim n As Long = CpArdNumero(pad)
    If n < 0 Then
        Return ""
    End If
    If n >= cpVarA0(vi) AndAlso n < cpVarA0(vi) + 16 Then
        Return "A" & CpN(n - cpVarA0(vi))
    End If
    Return "D" & CpN(n)
End Function

Function CpArdCodice(ByRef pad As String) As String
    If CpVariante() < 0 Then
        Return ""
    End If
    If Left(pad, 3) = "ADC" Then
        Return "A" & Mid(pad, 4)
    End If
    Dim n As Long = CpArdNumero(pad)
    If n < 0 Then
        Return ""
    End If
    Return CpN(n)
End Function

Function CpPadEtichetta(ByRef et As String) As String
    Dim vi As Long = CpVariante()
    If et = "SCL" OrElse et = "SDA" Then
        Return CpPadConFunzione(et)
    End If
    If vi < 0 Then
        Return ""
    End If
    Dim d() As String
    Dim n As Long = CpCampi(cpVarDig(vi), ",", d())
    If Left(et, 1) = "D" AndAlso Len(et) > 1 Then
        Dim k As Long = Val(Mid(et, 2))
        If CpN(k) = Mid(et, 2) AndAlso k < n Then
            Return d(k)
        End If
    ElseIf Left(et, 1) = "A" AndAlso Len(et) > 1 AndAlso et <> "AREF" Then
        Dim k As Long = Val(Mid(et, 2))
        If CpN(k) = Mid(et, 2) Then
            Dim j As Long = cpVarA0(vi) + k
            If j < n AndAlso j < cpVarA0(vi) + 6 Then
                Return d(j)
            End If
            If CpIndicePin("ADC" & CpN(k)) >= 0 AndAlso cpVarNome(vi) = "standard" Then
                Return "ADC" & CpN(k)
            End If
            If j < n Then
                Return d(j)
            End If
        End If
    End If
    Return ""
End Function

Function CpSullaScheda(ByRef pad As String) As Boolean
    If cpScheda < 0 Then
        Return True
    End If
    Dim f() As String
    Dim nf As Long = CpCampi(cpSchFile(cpScheda), Chr(10), f())
    For i As Long = 0 To nf - 1
        Dim b As Long = InStr(f(i), "|")
        Dim e() As String
        Dim ne As Long = CpCampi(CpSostituisci(Mid(f(i), b + 1), "|", ","), ",", e())
        For k As Long = 0 To ne - 1
            If CpPadEtichetta(e(k)) = pad Then
                Return True
            End If
        Next
    Next
    Return False
End Function

Function CpChiaveRuolo(ByVal t As Long, ByVal r As Long) As String
    Select Case t
        Case CPT_IN To CPT_PCINT
            Return "PIN"
        Case CPT_UART, CPT_SUART
            Return IIf(r = 0, "TX", "RX")
        Case CPT_SPI, CPT_SSPI
            Select Case r
                Case 0
                    Return "MOSI"
                Case 1
                    Return "MISO"
            End Select
            Return "SCK"
        Case CPT_I2C, CPT_SI2C
            Return IIf(r = 0, "SDA", "SCL")
        Case CPT_OW
            Return "DQ"
        Case CPT_GPIB
            Dim linee As String = "DIO1,DIO2,DIO3,DIO4,DIO5,DIO6,DIO7,DIO8,DAV,NRFD,NDAC,ATN,EOI,IFC,SRQ,REN,TE,PE,DC"
            Dim v() As String
            CpCampi(linee, ",", v())
            If r < 19 Then
                Return v(r)
            End If
            Return "L_" & v(r - 19)
        Case CPT_DIGI
            Select Case r
                Case 0
                    Return "REQ"
                Case 1
                    Return "CLK"
            End Select
            Return "DATA"
    End Select
    Return ""
End Function

Function CpNumRuoli(ByVal t As Long) As Long
    Select Case t
        Case CPT_IN To CPT_PCINT, CPT_OW
            Return 1
        Case CPT_UART, CPT_SUART, CPT_I2C, CPT_SI2C
            Return 2
        Case CPT_SPI, CPT_SSPI, CPT_DIGI
            Return 3
        Case CPT_GPIB
            Return 35
    End Select
    Return 0
End Function

Function CpNomeRuolo(ByVal t As Long, ByVal r As Long) As String
    Dim k As String = CpChiaveRuolo(t, r)
    If t = CPT_GPIB AndAlso r >= 19 Then
        Return Mid(k, 3) & " " & TX("cp.lettura", "(lettura)")
    End If
    If t = CPT_UART Then
        Return k & "D"
    End If
    If k = "PIN" Then
        Return TX("cp.pin", "Pin")
    End If
    Return k
End Function

Function CpNomeTipo(ByVal t As Long) As String
    Select Case t
        Case CPT_IN
            Return TX("cp.t_in", "Ingresso digitale")
        Case CPT_INPU
            Return TX("cp.t_inpu", "Ingresso digitale con pull-up")
        Case CPT_OUT
            Return TX("cp.t_out", "Uscita digitale")
        Case CPT_PWM
            Return TX("cp.t_pwm", "Uscita PWM")
        Case CPT_ADC
            Return TX("cp.t_adc", "Ingresso analogico (ADC)")
        Case CPT_INT
            Return TX("cp.t_int", "Interrupt esterno (INT)")
        Case CPT_PCINT
            Return TX("cp.t_pcint", "Interrupt di cambio livello (PCINT)")
        Case CPT_UART
            Return TX("cp.t_uart", "UART hardware")
        Case CPT_SPI
            Return TX("cp.t_spi", "SPI hardware (master)")
        Case CPT_I2C
            Return TX("cp.t_i2c", "I2C hardware (master)")
        Case CPT_SUART
            Return TX("cp.t_suart", "UART software")
        Case CPT_SSPI
            Return TX("cp.t_sspi", "SPI software (master)")
        Case CPT_SI2C
            Return TX("cp.t_si2c", "I2C software (master)")
        Case CPT_OW
            Return TX("cp.t_ow", "1-Wire")
        Case CPT_GPIB
            Return TX("cp.t_gpib", "GPIB (IEEE-488)")
        Case CPT_DIGI
            Return TX("cp.t_digi", "Mitutoyo Digimatic")
    End Select
    Return ""
End Function

Function CpNomeBase(ByVal t As Long) As String
    Select Case t
        Case CPT_IN, CPT_INPU
            Return "INGRESSO"
        Case CPT_OUT
            Return "USCITA"
        Case CPT_PWM
            Return "PWM"
        Case CPT_ADC
            Return "ANALOGICO"
        Case CPT_INT
            Return "INTERRUPT"
        Case CPT_PCINT
            Return "CAMBIO"
        Case CPT_UART
            Return "SERIALE"
        Case CPT_SPI
            Return "SPI"
        Case CPT_I2C
            Return "I2C"
        Case CPT_SUART
            Return "SERIALE_SW"
        Case CPT_SSPI
            Return "SPI_SW"
        Case CPT_SI2C
            Return "I2C_SW"
        Case CPT_OW
            Return "ONEWIRE"
        Case CPT_GPIB
            Return "GPIB"
        Case CPT_DIGI
            Return "DIGIMATIC"
    End Select
    Return "PIN"
End Function

Function CpGpibUsa(ByVal m As Long, ByVal l As Long) As Boolean
    If m = 2 Then
        Return CBool(l <= 12)
    End If
    Return True
End Function

Function CpGpibPilota(ByVal m As Long, ByVal l As Long) As Boolean
    Select Case m
        Case 0
            Return CBool(l <> 14)
        Case 1
            Return CBool(l <= 10 OrElse l = 12 OrElse l = 14)
    End Select
    Return CBool(l = 9 OrElse l = 10)
End Function

Function CpGpibLegge(ByVal m As Long, ByVal l As Long) As Boolean
    Select Case m
        Case 0
            Return CBool(l <= 10 OrElse l = 12 OrElse l = 14)
        Case 1
            Return CBool(l <> 14)
    End Select
    Return CBool(l <= 8 OrElse l = 11 OrElse l = 12)
End Function

Function CpRichiesto(ByVal b As Long, ByVal r As Long) As Boolean
    Dim t As Long = cpB(b).tipo
    Select Case t
        Case CPT_UART
            Dim usoU As Long = Val(cpB(b).opz(2))
            Return IIf(r = 0, CBool(usoU <> 2), CBool(usoU <> 1))
        Case CPT_SUART
            Dim usoS As Long = Val(cpB(b).opz(1))
            Return IIf(r = 0, CBool(usoS <> 2), CBool(usoS <> 1))
        Case CPT_SSPI
            If r = 1 Then
                Return CBool(Val(cpB(b).opz(2)) <> 1)
            End If
            Return True
        Case CPT_GPIB
            Dim m As Long = Val(cpB(b).opz(0))
            Dim c As Long = Val(cpB(b).opz(1))
            If r < 16 Then
                If c <= 1 Then
                    Return CpGpibUsa(m, r)
                End If
                Return CpGpibPilota(m, r)
            End If
            If r < 19 Then
                Return CBool(c = 1)
            End If
            Return CBool(c >= 2) AndAlso CpGpibLegge(m, r - 19)
    End Select
    Return CBool(r < CpNumRuoli(t))
End Function

Function CpPadFisso(ByVal b As Long, ByVal r As Long) As String
    If cpFam <> "" Then
        Return ""
    End If
    Select Case cpB(b).tipo
        Case CPT_UART
            Dim n As String = CpN(Val(cpB(b).opz(0)))
            Return CpPadConFunzione(IIf(r = 0, "TXD", "RXD") & n)
        Case CPT_SPI
            Return CpPadConFunzione(CpChiaveRuolo(CPT_SPI, r))
        Case CPT_I2C
            Return CpPadConFunzione(CpChiaveRuolo(CPT_I2C, r))
    End Select
    Return ""
End Function

Function CpOpzDefault(ByVal t As Long, ByVal k As Long) As String
    Select Case t
        Case CPT_PWM
            If k = 1 Then
                Return "0"
            End If
        Case CPT_UART, CPT_SUART
            If k = IIf(t = CPT_UART, 1, 0) Then
                Return "9600"
            End If
        Case CPT_GPIB
            If k = 3 Then
                Return "1"
            End If
        Case CPT_SPI
            If k = 0 Then
                Return "2"
            End If
    End Select
    If t = CPT_PWM AndAlso k = 0 Then
        Return ""
    End If
    Return "0"
End Function

Function CpNomeUsato(ByRef nome As String, ByVal salvo As Long) As Boolean
    For i As Long = 0 To cpBN - 1
        If i <> salvo AndAlso UCase(cpB(i).nome) = UCase(nome) Then
            Return True
        End If
    Next
    Return False
End Function

Function CpNomeLibero(ByRef radice As String) As String
    If CpNomeUsato(radice, -1) = False Then
        Return radice
    End If
    Dim k As Long = 2
    Do While CpNomeUsato(radice & CpN(k), -1)
        k += 1
    Loop
    Return radice & CpN(k)
End Function

Function CpNuovoBlocco(ByVal tipo As Long, ByVal n As Long) As Long
    ReDim Preserve cpB(0 To cpBN)
    Dim b As Long = cpBN
    cpBN += 1
    cpB(b).tipo = tipo
    For k As Long = 0 To CP_OPZ - 1
        cpB(b).opz(k) = CpOpzDefault(tipo, k)
    Next
    For r As Long = 0 To CP_RUOLI - 1
        cpB(b).pad(r) = ""
    Next
    If cpFam <> "" AndAlso tipo = CPT_SPI Then
        cpB(b).opz(0) = "1000000"
    End If
    If tipo = CPT_UART Then
        cpB(b).opz(0) = CpN(n)
        cpB(b).nome = CpNomeLibero(CpNomeBase(tipo) & CpN(n))
    Else
        cpB(b).nome = CpNomeLibero(CpNomeBase(tipo))
    End If
    Return b
End Function

Sub CpTogliBlocco(ByVal b As Long)
    If b < 0 OrElse b >= cpBN Then
        Exit Sub
    End If
    For i As Long = b To cpBN - 2
        cpB(i) = cpB(i + 1)
    Next
    cpBN -= 1
    If cpBN = 0 Then
        Erase cpB
    Else
        ReDim Preserve cpB(0 To cpBN - 1)
    End If
End Sub

Sub CpTogliPad(ByRef pad As String)
    For i As Long = 0 To cpBN - 1
        For r As Long = 0 To CP_RUOLI - 1
            If cpB(i).pad(r) = pad Then
                cpB(i).pad(r) = ""
            End If
        Next
    Next
    For i As Long = cpBN - 1 To 0 Step -1
        If cpB(i).tipo <= CPT_PCINT AndAlso cpB(i).pad(0) = "" Then
            CpTogliBlocco(i)
        End If
    Next
End Sub

Function CpUsi(ByRef pad As String) As Long
    Dim c As Long = 0
    For i As Long = 0 To cpBN - 1
        For r As Long = 0 To CP_RUOLI - 1
            If cpB(i).pad(r) = pad Then
                c += 1
            End If
        Next
    Next
    Return c
End Function

Function CpBloccoDi(ByRef pad As String) As Long
    For i As Long = 0 To cpBN - 1
        For r As Long = 0 To CP_RUOLI - 1
            If cpB(i).pad(r) = pad Then
                Return i
            End If
        Next
    Next
    Return -1
End Function

Function CpRuoloDi(ByVal b As Long, ByRef pad As String) As Long
    For r As Long = 0 To CP_RUOLI - 1
        If cpB(b).pad(r) = pad Then
            Return r
        End If
    Next
    Return -1
End Function

Function CpTimerPwm(ByRef oc As String) As String
    Return Mid(oc, 3, 1)
End Function

Function CpPwmUsabile(ByRef pad As String, ByRef oc As String) As Boolean
    If cpFam <> "" Then
        Return True
    End If
    Dim tipo As String = cpTimer(Val(CpTimerPwm(oc)))
    If tipo = "8" OrElse tipo = "16" OrElse tipo = "8v" Then
        Return True
    End If
    Return cpArduino AndAlso CBool(CpArdNumero(pad) >= 0)
End Function

Function CpJtag(ByRef pad As String) As Boolean
    Return CpHa(pad, "TDI") OrElse CpHa(pad, "TDO") OrElse CpHa(pad, "TMS") OrElse CpHa(pad, "TCK")
End Function

Function CpRiservato(ByRef pad As String) As Boolean
    If cpFam <> "" Then
        Return CBool(InStr(cpRiservati, "," & pad & ",") > 0)
    End If
    Return CBool(pad = cpReset) OrElse CBool(InStr(cpXtal, "," & pad & ",") > 0)
End Function

Function CpArduinoSeriale0(ByRef pad As String) As Boolean
    If cpScheda < 0 Then
        Return False
    End If
    If cpSchVar(cpScheda) = "leonardo" Then
        Return False
    End If
    Return CpHa(pad, "TXD0") OrElse CpHa(pad, "RXD0")
End Function

Function CpPadAdatto(ByVal b As Long, ByVal r As Long, ByRef pad As String) As Boolean
    Dim t As Long = cpB(b).tipo
    If CpIndicePin(pad) < 0 OrElse CpSullaScheda(pad) = False Then
        Return False
    End If
    If cpFam <> "" Then
        Return CpPadAdattoArm(b, r, pad)
    End If
    Select Case t
        Case CPT_ADC
            Return CBool(CpFunzioneCon(pad, "ADC") <> "")
        Case CPT_PWM
            Dim v() As String
            Dim n As Long = CpCampi(CpFunzioni(pad), ",", v())
            For k As Long = 0 To n - 1
                If Left(v(k), 2) = "OC" AndAlso Len(v(k)) >= 3 AndAlso Asc(v(k), 3) >= 48 AndAlso Asc(v(k), 3) <= 57 Then
                    If CpPwmUsabile(pad, v(k)) Then
                        Return True
                    End If
                End If
            Next
            Return False
        Case CPT_INT
            Return CBool(CpFunzioneCon(pad, "INT") <> "")
        Case CPT_PCINT
            Return CpPorta(pad) AndAlso CBool(CpFunzioneCon(pad, "PCINT") <> "")
        Case CPT_SUART
            If r = 1 AndAlso cpArduino AndAlso CpFunzioneCon(pad, "PCINT") = "" Then
                Return False
            End If
    End Select
    Return CpPorta(pad)
End Function

Function CpPunteggio(ByRef pad As String) As Long
    If cpFam <> "" Then
        Return CpPunteggioArm(pad)
    End If
    Dim v() As String
    Dim p As Long = CpCampi(CpFunzioni(pad), ",", v()) * 2
    If CpJtag(pad) Then
        p += 20
    End If
    If CpRiservato(pad) Then
        p += 100
    End If
    If CpArduinoSeriale0(pad) Then
        p += 40
    End If
    If CpFunzioneCon(pad, "ADC") <> "" Then
        p += 3
    End If
    If CpFunzioneCon(pad, "INT") <> "" Then
        p += 4
    End If
    If CpFunzioneCon(pad, "OC") <> "" Then
        p += 3
    End If
    Dim hw(0 To 13) As String = {"MOSI", "MISO", "SCK", "SS", "SDA", "SCL", "TXD0", "RXD0", "TXD1", "RXD1", "TXD2", "RXD2", "TXD3", "RXD3"}
    For k As Long = 0 To UBound(hw)
        If CpHa(pad, hw(k)) Then
            p += 8
        End If
    Next
    Return p
End Function

Sub CpAutoAssegna(ByVal b As Long)
    If b < 0 OrElse b >= cpBN Then
        Exit Sub
    End If
    For r As Long = 0 To CpNumRuoli(cpB(b).tipo) - 1
        If CpRichiesto(b, r) = False OrElse cpB(b).pad(r) <> "" Then
            Continue For
        End If
        Dim fisso As String = CpPadFisso(b, r)
        If fisso <> "" Then
            cpB(b).pad(r) = fisso
            Continue For
        End If
        If cpFam <> "" Then
            CpAutoAssegnaArm(b, r)
            Continue For
        End If
        Select Case cpB(b).tipo
            Case CPT_UART, CPT_SPI, CPT_I2C
                Continue For
        End Select
        Dim migliore As String = ""
        Dim punti As Long = &h7FFFFFFF
        For i As Long = 0 To cpPinN - 1
            Dim pad As String = cpPinPad(i)
            If CpUsi(pad) > 0 OrElse CpPadAdatto(b, r, pad) = False Then
                Continue For
            End If
            If cpScheda < 0 AndAlso CpRiservato(pad) Then
                Continue For
            End If
            Dim p As Long = CpPunteggio(pad)
            If p < punti Then
                punti = p
                migliore = pad
            End If
        Next
        cpB(b).pad(r) = migliore
        If cpB(b).tipo = CPT_PWM AndAlso migliore <> "" Then
            Dim v() As String
            Dim n As Long = CpCampi(CpFunzioni(migliore), ",", v())
            For k As Long = 0 To n - 1
                If Left(v(k), 2) = "OC" AndAlso CpPwmUsabile(migliore, v(k)) Then
                    cpB(b).opz(3) = v(k)
                    Exit For
                End If
            Next
        End If
    Next
End Sub

Function CpBloccoTipo(ByVal t As Long, ByVal n As Long) As Long
    For i As Long = 0 To cpBN - 1
        If cpB(i).tipo = t Then
            If t <> CPT_UART OrElse Val(cpB(i).opz(0)) = n Then
                Return i
            End If
        End If
    Next
    Return -1
End Function

Function CpAssegna(ByRef pad As String, ByRef codice As String, ByVal preferito As Long) As Long
    Dim v() As String
    Dim n As Long = CpCampi(codice, ":", v())
    Dim t As Long = Val(v(0))
    Dim r As Long = IIf(n > 1, Val(v(1)), 0)
    Dim x As String = IIf(n > 2, v(2), "")
    Dim vecchio As String = ""
    For i As Long = 0 To cpBN - 1
        If cpB(i).tipo <= CPT_PCINT AndAlso cpB(i).pad(0) = pad Then
            vecchio = cpB(i).nome
        End If
    Next
    Dim prefNome As String = ""
    If preferito >= 0 AndAlso preferito < cpBN Then
        prefNome = cpB(preferito).nome
    End If
    CpTogliPad(pad)
    preferito = -1
    If prefNome <> "" Then
        For i As Long = 0 To cpBN - 1
            If cpB(i).nome = prefNome Then
                preferito = i
            End If
        Next
    End If
    If t = 0 Then
        Return -1
    End If
    Dim b As Long = -1
    Select Case t
        Case CPT_IN To CPT_PCINT
            b = CpNuovoBlocco(t, 0)
            If vecchio <> "" AndAlso CpNomeUsato(vecchio, b) = False Then
                cpB(b).nome = vecchio
            Else
                Dim et As String = CpArdEtichetta(pad)
                cpB(b).nome = CpNomeLibero(CpNomeBase(t) & "_" & IIf(et <> "", et, pad))
            End If
            cpB(b).pad(0) = pad
            If t = CPT_PWM Then
                cpB(b).opz(3) = x
            End If
        Case CPT_UART, CPT_SPI, CPT_I2C
            If cpFam <> "" Then
                b = CpBloccoArm(t, x)
                If b < 0 Then
                    b = CpNuovoBloccoArm(t, x)
                End If
                cpB(b).pad(r) = pad
                If t = CPT_UART AndAlso CpRichiesto(b, r) = False Then
                    cpB(b).opz(2) = "0"
                End If
                CpAutoAssegna(b)
                Return b
            End If
            b = CpBloccoTipo(t, Val(x))
            If b < 0 Then
                b = CpNuovoBlocco(t, Val(x))
            End If
            For k As Long = 0 To CpNumRuoli(t) - 1
                If CpRichiesto(b, k) OrElse k = r Then
                    cpB(b).pad(k) = CpPadFisso(b, k)
                End If
            Next
            If t = CPT_UART AndAlso CpRichiesto(b, r) = False Then
                cpB(b).opz(2) = "0"
                cpB(b).pad(0) = CpPadFisso(b, 0)
                cpB(b).pad(1) = CpPadFisso(b, 1)
            End If
        Case Else
            If preferito >= 0 AndAlso cpB(preferito).tipo = t AndAlso cpB(preferito).pad(r) = "" Then
                b = preferito
            Else
                For i As Long = 0 To cpBN - 1
                    If cpB(i).tipo = t AndAlso cpB(i).pad(r) = "" Then
                        b = i
                        Exit For
                    End If
                Next
            End If
            If b < 0 Then
                b = CpNuovoBlocco(t, 0)
            End If
            cpB(b).pad(r) = pad
    End Select
    Return b
End Function

Sub CpAggiungiScelta(ByRef cod As String, ByRef testo As String, codici() As String, testi() As String, ByRef n As Long)
    ReDim Preserve codici(0 To n)
    ReDim Preserve testi(0 To n)
    codici(n) = cod
    testi(n) = testo
    n += 1
End Sub

Function CpScelte(ByRef pad As String, codici() As String, testi() As String) As Long
    Dim n As Long = 0
    Erase codici, testi
    CpAggiungiScelta("0", TX("cp.f_nessuna", "Nessuna funzione"), codici(), testi(), n)
    Dim porta As Boolean = CpPorta(pad)
    If porta Then
        CpAggiungiScelta(CPT_IN & ":0", CpNomeTipo(CPT_IN), codici(), testi(), n)
        CpAggiungiScelta(CPT_INPU & ":0", CpNomeTipo(CPT_INPU), codici(), testi(), n)
        CpAggiungiScelta(CPT_OUT & ":0", CpNomeTipo(CPT_OUT), codici(), testi(), n)
    End If
    Dim v() As String
    Dim nf As Long = CpCampi(CpFunzioni(pad), ",", v())
    Dim f As String
    If cpFam <> "" Then
        n = CpScelteArmHw(pad, codici(), testi(), n)
        GoTo CpScelteSoft
    End If
    For k As Long = 0 To nf - 1
        If Left(v(k), 2) = "OC" AndAlso Len(v(k)) >= 3 AndAlso Asc(v(k), 3) >= 48 AndAlso Asc(v(k), 3) <= 57 Then
            If CpPwmUsabile(pad, v(k)) Then
                CpAggiungiScelta(CPT_PWM & ":0:" & v(k), CpNomeTipo(CPT_PWM) & " (" & v(k) & ")", codici(), testi(), n)
            End If
        End If
    Next
    f = CpFunzioneCon(pad, "ADC")
    If f <> "" Then
        CpAggiungiScelta(CPT_ADC & ":0", TX("cp.t_adc_breve", "Ingresso analogico") & " (" & f & ")", codici(), testi(), n)
    End If
    f = CpFunzioneCon(pad, "INT")
    If f <> "" Then
        CpAggiungiScelta(CPT_INT & ":0", TX("cp.t_int_breve", "Interrupt esterno") & " (" & f & ")", codici(), testi(), n)
    End If
    f = CpFunzioneCon(pad, "PCINT")
    If porta AndAlso f <> "" Then
        CpAggiungiScelta(CPT_PCINT & ":0", TX("cp.t_pcint_breve", "Interrupt di cambio livello") & " (" & f & ")", codici(), testi(), n)
    End If
    For u As Long = 0 To 3
        If CpHa(pad, "TXD" & CpN(u)) Then
            CpAggiungiScelta(CPT_UART & ":0:" & CpN(u), CpNomeTipo(CPT_UART) & " " & CpN(u) & " (TXD)", codici(), testi(), n)
        End If
        If CpHa(pad, "RXD" & CpN(u)) Then
            CpAggiungiScelta(CPT_UART & ":1:" & CpN(u), CpNomeTipo(CPT_UART) & " " & CpN(u) & " (RXD)", codici(), testi(), n)
        End If
    Next
    For r As Long = 0 To 2
        If CpHa(pad, CpChiaveRuolo(CPT_SPI, r)) Then
            CpAggiungiScelta(CPT_SPI & ":" & CpN(r), CpNomeTipo(CPT_SPI) & " (" & CpChiaveRuolo(CPT_SPI, r) & ")", codici(), testi(), n)
        End If
    Next
    For r As Long = 0 To 1
        If CpHa(pad, CpChiaveRuolo(CPT_I2C, r)) Then
            CpAggiungiScelta(CPT_I2C & ":" & CpN(r), CpNomeTipo(CPT_I2C) & " (" & CpChiaveRuolo(CPT_I2C, r) & ")", codici(), testi(), n)
        End If
    Next
CpScelteSoft:
    If porta = False Then
        Return n
    End If
    Dim tipi(0 To 5) As Long = {CPT_SUART, CPT_SSPI, CPT_SI2C, CPT_OW, CPT_DIGI, CPT_GPIB}
    For k As Long = 0 To 5
        Dim t As Long = tipi(k)
        If t = CPT_GPIB Then
            Dim g As Long = CpBloccoTipo(CPT_GPIB, 0)
            Dim tmp As Long = -1
            If g < 0 Then
                tmp = CpNuovoBlocco(CPT_GPIB, 0)
                g = tmp
            End If
            For r As Long = 0 To CpNumRuoli(t) - 1
                If CpRichiesto(g, r) Then
                    CpAggiungiScelta(CpN(t) & ":" & CpN(r), CpNomeTipo(t) & ": " & CpNomeRuolo(t, r), codici(), testi(), n)
                End If
            Next
            If tmp >= 0 Then
                CpTogliBlocco(tmp)
            End If
        Else
            For r As Long = 0 To CpNumRuoli(t) - 1
                If CBool(t = CPT_SUART) AndAlso CBool(r = 1) AndAlso cpArduino AndAlso CBool(f = "") AndAlso CBool(cpFam = "") Then
                    Continue For
                End If
                CpAggiungiScelta(CpN(t) & ":" & CpN(r), CpNomeTipo(t) & ": " & CpNomeRuolo(t, r), codici(), testi(), n)
            Next
        End If
    Next
    Return n
End Function

Function CpCodiceAttuale(ByRef pad As String) As String
    Dim b As Long = CpBloccoDi(pad)
    If b < 0 Then
        Return "0"
    End If
    Dim t As Long = cpB(b).tipo
    Dim r As Long = CpRuoloDi(b, pad)
    Select Case t
        Case CPT_PWM
            Return CpN(t) & ":0:" & cpB(b).opz(3)
        Case CPT_UART
            If cpFam <> "" Then
                Return CpN(t) & ":" & CpN(r) & ":" & cpB(b).opz(3)
            End If
            Return CpN(t) & ":" & CpN(r) & ":" & CpN(Val(cpB(b).opz(0)))
        Case CPT_SPI, CPT_I2C
            If cpFam <> "" Then
                Return CpN(t) & ":" & CpN(r) & ":" & cpB(b).opz(3)
            End If
    End Select
    Return CpN(t) & ":" & CpN(r)
End Function

Function CpTipiDisponibili(codici() As String, testi() As String) As Long
    Dim n As Long = 0
    Erase codici, testi
    Dim t1(0 To 6) As Long = {CPT_IN, CPT_INPU, CPT_OUT, CPT_PWM, CPT_ADC, CPT_INT, CPT_PCINT}
    For k As Long = 0 To 6
        Dim prova As Long = CpNuovoBlocco(t1(k), 0)
        Dim ok As Boolean = False
        For i As Long = 0 To cpPinN - 1
            If CpPadAdatto(prova, 0, cpPinPad(i)) Then
                ok = True
                Exit For
            End If
        Next
        CpTogliBlocco(prova)
        If ok Then
            CpAggiungiScelta(CpN(t1(k)), CpNomeTipo(t1(k)), codici(), testi(), n)
        End If
    Next
    If cpFam <> "" Then
        n = CpTipiArmHw(codici(), testi(), n)
    End If
    For u As Long = 0 To 3
        If CpPadConFunzione("TXD" & CpN(u)) <> "" Then
            CpAggiungiScelta(CPT_UART & ":" & CpN(u), CpNomeTipo(CPT_UART) & " " & CpN(u), codici(), testi(), n)
        End If
    Next
    If CpPadConFunzione("MOSI") <> "" Then
        CpAggiungiScelta(CpN(CPT_SPI), CpNomeTipo(CPT_SPI), codici(), testi(), n)
    End If
    If CpPadConFunzione("SDA") <> "" Then
        CpAggiungiScelta(CpN(CPT_I2C), CpNomeTipo(CPT_I2C), codici(), testi(), n)
    End If
    Dim t2(0 To 5) As Long = {CPT_SUART, CPT_SSPI, CPT_SI2C, CPT_OW, CPT_GPIB, CPT_DIGI}
    For k As Long = 0 To 5
        CpAggiungiScelta(CpN(t2(k)), CpNomeTipo(t2(k)), codici(), testi(), n)
    Next
    Return n
End Function

Function CpAggiungiTipo(ByRef codice As String) As Long
    Dim v() As String
    Dim n As Long = CpCampi(codice, ":", v())
    Dim t As Long = Val(v(0))
    Dim u As Long = IIf(n > 1, Val(v(1)), 0)
    If cpFam <> "" AndAlso (t = CPT_SPI OrElse t = CPT_I2C OrElse t = CPT_UART) Then
        Dim ga As Long = CpBloccoArm(t, v(1))
        If ga >= 0 Then
            Return ga
        End If
        Dim ba As Long = CpNuovoBloccoArm(t, v(1))
        CpAutoAssegna(ba)
        Return ba
    End If
    If t = CPT_SPI OrElse t = CPT_I2C OrElse t = CPT_UART Then
        Dim g As Long = CpBloccoTipo(t, u)
        If g >= 0 Then
            Return g
        End If
    End If
    Dim b As Long = CpNuovoBlocco(t, u)
    CpAutoAssegna(b)
    If t <= CPT_PCINT AndAlso cpB(b).pad(0) <> "" Then
        Dim et As String = CpArdEtichetta(cpB(b).pad(0))
        cpB(b).nome = ""
        cpB(b).nome = CpNomeLibero(CpNomeBase(t) & "_" & IIf(et <> "", et, cpB(b).pad(0)))
    End If
    Return b
End Function

Function CpNomeValido(ByRef nome As String) As Boolean
    If nome = "" OrElse Len(nome) > 40 Then
        Return False
    End If
    For i As Long = 1 To Len(nome)
        Dim c As Long = Asc(nome, i)
        Dim lettera As Boolean = CBool((c >= 65 AndAlso c <= 90) OrElse (c >= 97 AndAlso c <= 122) OrElse c = 95)
        Dim cifra As Boolean = CBool(c >= 48 AndAlso c <= 57)
        If lettera = False AndAlso (cifra = False OrElse CBool(i = 1)) Then
            Return False
        End If
    Next
    Return True
End Function

Sub CpAvviso(ByVal livello As Long, ByRef testo As String)
    ReDim Preserve cpAvvTesto(0 To cpAvvN)
    ReDim Preserve cpAvvLiv(0 To cpAvvN)
    cpAvvTesto(cpAvvN) = testo
    cpAvvLiv(cpAvvN) = livello
    cpAvvN += 1
End Sub

Function CpEtPad(ByRef pad As String) As String
    Dim et As String = CpArdEtichetta(pad)
    If et <> "" Then
        Return pad & " (" & et & ")"
    End If
    Return pad
End Function

Function CpBaudUart(ByVal baud As Double, ByRef ubrr As Long, ByRef u2x As Boolean) As Double
    Dim migliore As Double = 1e9
    For d As Long = 0 To 1
        Dim divisore As Double = IIf(d = 1, 8, 16)
        Dim u As Long = CLng(cpFcpu / (divisore * baud)) - 1
        If u < 0 Then
            u = 0
        End If
        If u > 4095 Then
            u = 4095
        End If
        Dim reale As Double = cpFcpu / (divisore * (u + 1))
        Dim e As Double = Abs(reale / baud - 1)
        If e < migliore - 1e-9 Then
            migliore = e
            ubrr = u
            u2x = CBool(d = 1)
        End If
    Next
    Return migliore
End Function

Function CpPrescalerTimer(ByRef n As String, valori() As Long) As Long
    If n = "2" AndAlso CpDefinito("ASSR") Then
        Dim a(0 To 6) As Long = {1, 8, 32, 64, 128, 256, 1024}
        ReDim valori(0 To 6)
        For k As Long = 0 To 6
            valori(k) = a(k)
        Next
        Return 7
    End If
    Dim b(0 To 4) As Long = {1, 8, 64, 256, 1024}
    ReDim valori(0 To 4)
    For k As Long = 0 To 4
        valori(k) = b(k)
    Next
    Return 5
End Function

Sub CpCalcolaPwm(ByRef n As String, ByVal f As Double, ByRef cs As Long, ByRef top As Long, ByRef reale As Double)
    Dim p() As Long
    Dim np As Long = CpPrescalerTimer(n, p())
    Dim tipo As String = cpTimer(Val(n))
    cs = 1
    top = 255
    reale = 0
    If f <= 0 Then
        f = 1000
    End If
    If tipo = "16" Then
        For k As Long = 0 To np - 1
            Dim t As Double = cpFcpu / (p(k) * f) - 1
            If t <= 65535 OrElse k = np - 1 Then
                If t > 65535 Then
                    t = 65535
                End If
                If t < 1 Then
                    t = 1
                End If
                cs = k + 1
                top = CLng(t)
                reale = cpFcpu / (p(k) * (top + 1))
                Exit Sub
            End If
        Next
    Else
        Dim errore As Double = 1e18
        For k As Long = 0 To np - 1
            Dim fr As Double = cpFcpu / (p(k) * 256)
            If Abs(fr - f) < errore Then
                errore = Abs(fr - f)
                cs = k + 1
                reale = fr
            End If
        Next
        top = 255
    End If
End Sub

Function CpFrequenzaPwm(ByVal b As Long) As Double
    Dim f As Double = Val(cpB(b).opz(0))
    If f <= 0 AndAlso cpArduino = False Then
        f = 1000
    End If
    Return f
End Function

Function CpPwmArduino(ByVal b As Long) As Boolean
    If cpFam <> "" Then
        Return True
    End If
    If cpArduino = False OrElse CpArdNumero(cpB(b).pad(0)) < 0 Then
        Return False
    End If
    Return CBool(Val(cpB(b).opz(0)) <= 0)
End Function

Function CpUartSeriale(ByVal n As Long) As String
    If Left(cpMcu, 8) = "atmega32" AndAlso InStr(cpMcu, "u") > 0 Then
        Return "Serial" & CpN(n)
    End If
    If Left(cpMcu, 8) = "atmega16" AndAlso InStr(cpMcu, "u") > 0 Then
        Return "Serial" & CpN(n)
    End If
    If Left(cpMcu, 7) = "atmega8" AndAlso InStr(cpMcu, "u") > 0 Then
        Return "Serial" & CpN(n)
    End If
    If n = 0 Then
        Return "Serial"
    End If
    Return "Serial" & CpN(n)
End Function

Function CpSuartArduino(ByVal b As Long) As Boolean
    If cpFam <> "" Then
        Return False
    End If
    If cpArduino = False Then
        Return False
    End If
    If CpRichiesto(b, 0) = False OrElse CpRichiesto(b, 1) = False Then
        Return False
    End If
    Dim padTx As String = cpB(b).pad(0)
    Dim padRx As String = cpB(b).pad(1)
    Return CBool(CpArdNumero(padTx) >= 0 AndAlso CpArdNumero(padRx) >= 0 AndAlso CpFunzioneCon(padRx, "PCINT") <> "")
End Function

Function CpFormato1(ByVal v As Double) As String
    Dim s As String = CpN(CLngInt(v * 10))
    If Len(s) < 2 Then
        s = "0" & s
    End If
    Return Left(s, Len(s) - 1) & "," & Right(s, 1)
End Function

Sub CpVerifica()
    cpAvvN = 0
    Erase cpAvvTesto, cpAvvLiv
    Dim usati As String = ","
    For i As Long = 0 To cpBN - 1
        Dim t As Long = cpB(i).tipo
        Dim nome As String = cpB(i).nome
        If CpNomeValido(nome) = False Then
            CpAvviso(2, TX("cp.v_nome", "Nome non valido per il C:") & " """ & nome & """ " & TX("cp.v_nome2", "(solo lettere, cifre e _, senza cifra iniziale)"))
        ElseIf CpNomeUsato(nome, i) Then
            CpAvviso(2, TX("cp.v_nome_doppio", "Due elementi hanno lo stesso nome:") & " " & nome)
        End If
        For r As Long = 0 To CpNumRuoli(t) - 1
            Dim pad As String = cpB(i).pad(r)
            If pad = "" Then
                If CpRichiesto(i, r) Then
                    CpAvviso(2, nome & ": " & TX("cp.v_manca", "manca il pin") & " " & CpNomeRuolo(t, r))
                End If
                Continue For
            End If
            If CpUsi(pad) > 1 AndAlso InStr(usati, "," & pad & ",") = 0 Then
                usati &= pad & ","
                Dim chi As String = ""
                For j As Long = 0 To cpBN - 1
                    For q As Long = 0 To CP_RUOLI - 1
                        If cpB(j).pad(q) = pad Then
                            If chi <> "" Then
                                chi &= ", "
                            End If
                            chi &= cpB(j).nome & " " & CpNomeRuolo(cpB(j).tipo, q)
                        End If
                    Next
                Next
                CpAvviso(2, TX("cp.v_conflitto", "Il pin") & " " & CpEtPad(pad) & " " & TX("cp.v_conflitto2", "ha più funzioni:") & " " & chi)
            End If
            If CpSullaScheda(pad) = False Then
                CpAvviso(2, nome & ": " & TX("cp.v_non_scheda", "il pin") & " " & pad & " " & TX("cp.v_non_scheda2", "non arriva a nessun piedino della scheda"))
            End If
            If pad = cpReset Then
                CpAvviso(1, nome & ": " & pad & " " & TX("cp.v_reset", "è il pin di RESET: funziona come I/O solo con il fuse RSTDISBL, e dopo il micro non si programma più via ISP"))
            ElseIf InStr(cpXtal, "," & pad & ",") > 0 AndAlso cpScheda < 0 Then
                CpAvviso(1, nome & ": " & pad & " " & TX("cp.v_xtal", "è un pin del quarzo: funziona come I/O solo se il micro usa l'oscillatore interno"))
            End If
            If cpFam <> "" Then
                Continue For
            End If
            If CpArduinoSeriale0(pad) AndAlso t <> CPT_UART Then
                CpAvviso(1, nome & ": " & CpEtPad(pad) & " " & TX("cp.v_seriale0", "serve anche al caricamento del programma e al monitor seriale"))
            End If
            If CBool(t = CPT_SUART) AndAlso CBool(r = 1) AndAlso cpArduino AndAlso CBool(CpFunzioneCon(pad, "PCINT") = "") Then
                CpAvviso(1, nome & ": " & TX("cp.v_rx_pcint", "il pin RX non ha l'interrupt di cambio livello: il codice usa la ricezione in attesa attiva al posto di SoftwareSerial"))
            End If
        Next
        If cpFam <> "" Then
            CpVerificaArm(i)
            Select Case t
                Case CPT_I2C, CPT_SI2C
                    CpAvviso(0, nome & ": " & TX("cp.i_pullup", "servono le resistenze di pull-up su SDA e SCL (da 2,2 a 10 kohm)"))
                Case CPT_OW
                    CpAvviso(0, nome & ": " & TX("cp.i_ow", "serve una resistenza di pull-up da 4,7 kohm sulla linea dati"))
                Case CPT_SUART
                    If Val(cpB(i).opz(0)) <= 0 Then
                        CpAvviso(2, nome & ": " & TX("cp.v_baud", "baud rate non valido"))
                    End If
                Case CPT_GPIB
                    Dim ind As Long = Val(cpB(i).opz(2))
                    If ind < 0 OrElse ind > 30 Then
                        CpAvviso(2, nome & ": " & TX("cp.v_gpib_ind", "l'indirizzo GPIB deve stare tra 0 e 30"))
                    End If
                Case CPT_DIGI
                    CpAvviso(0, nome & ": " & TX("cp.i_digi_arm", "lo strumento lavora a 1,5 V: REQ va pilotato con un transistor, CLK e DATA devono superare la soglia del micro (3,3 V)"))
            End Select
            Continue For
        End If
        Select Case t
            Case CPT_UART
                Dim ub As Long
                Dim u2 As Boolean
                Dim e As Double = CpBaudUart(Val(cpB(i).opz(1)), ub, u2)
                If Val(cpB(i).opz(1)) <= 0 Then
                    CpAvviso(2, nome & ": " & TX("cp.v_baud", "baud rate non valido"))
                ElseIf e > 0.02 Then
                    CpAvviso(1, nome & ": " & TX("cp.v_baud_errore", "errore sul baud rate del") & " " & CpFormato1(e * 100) & "% " & TX("cp.v_baud_errore2", "con questo clock (oltre il 2%)"))
                End If
            Case CPT_SUART
                Dim bd As Double = Val(cpB(i).opz(0))
                If bd <= 0 Then
                    CpAvviso(2, nome & ": " & TX("cp.v_baud", "baud rate non valido"))
                ElseIf cpFcpu / bd < 60 Then
                    CpAvviso(2, nome & ": " & TX("cp.v_baud_sw", "baud rate troppo alto per la UART software con questo clock"))
                End If
            Case CPT_PWM
                Dim oc As String = cpB(i).opz(3)
                Dim tn As String = CpTimerPwm(oc)
                If CpPwmArduino(i) = False Then
                    If cpTimer(Val(tn)) = "x" Then
                        CpAvviso(2, nome & ": " & TX("cp.v_pwm_speciale", "il timer di questo pin si usa solo con la frequenza predefinita di Arduino"))
                    End If
                    If cpArduino AndAlso tn = "0" Then
                        CpAvviso(1, nome & ": " & TX("cp.v_timer0", "il Timer0 serve a millis() e delay(): cambiando la sua frequenza i tempi di Arduino diventano sbagliati"))
                    End If
                    For j As Long = i + 1 To cpBN - 1
                        If CBool(cpB(j).tipo = CPT_PWM) AndAlso CBool(CpTimerPwm(cpB(j).opz(3)) = tn) AndAlso CpPwmArduino(j) = False Then
                            If CpFrequenzaPwm(j) <> CpFrequenzaPwm(i) Then
                                CpAvviso(2, nome & ", " & cpB(j).nome & ": " & TX("cp.v_pwm_freq", "usano lo stesso timer con frequenze diverse"))
                            End If
                        End If
                    Next
                End If
            Case CPT_INT
                Dim f As String = CpFunzioneCon(cpB(i).pad(0), "INT")
                If CBool(f = "INT2") AndAlso CpDefinito("ISC2") AndAlso CpDefinito("ISC21") = False AndAlso CBool(Val(cpB(i).opz(0)) < 2) Then
                    CpAvviso(2, nome & ": " & TX("cp.v_int2", "INT2 su questo micro reagisce solo ai fronti (discesa o salita)"))
                End If
            Case CPT_SPI
                Dim ss As String = CpPadConFunzione("SS")
                If ss <> "" Then
                    Dim bs As Long = CpBloccoDi(ss)
                    If bs >= 0 AndAlso (cpB(bs).tipo = CPT_IN OrElse cpB(bs).tipo = CPT_INPU OrElse cpB(bs).tipo = CPT_INT OrElse cpB(bs).tipo = CPT_PCINT) Then
                        CpAvviso(2, nome & ": " & TX("cp.v_ss", "il pin SS") & " " & CpEtPad(ss) & " " & TX("cp.v_ss2", "deve restare un'uscita, altrimenti lo SPI esce dal modo master"))
                    End If
                End If
            Case CPT_I2C, CPT_SI2C
                CpAvviso(0, nome & ": " & TX("cp.i_pullup", "servono le resistenze di pull-up su SDA e SCL (da 2,2 a 10 kohm)"))
            Case CPT_OW
                CpAvviso(0, nome & ": " & TX("cp.i_ow", "serve una resistenza di pull-up da 4,7 kohm sulla linea dati"))
            Case CPT_GPIB
                Dim c As Long = Val(cpB(i).opz(1))
                If c = 0 Then
                    CpAvviso(0, nome & ": " & TX("cp.i_gpib_diretto", "collegamento diretto: un pin regge circa 20 mA, quindi uno o due strumenti con cavo corto"))
                ElseIf c >= 2 Then
                    CpAvviso(0, nome & ": " & TX("cp.i_gpib_driver", "driver open-collector: ogni linea usa un pin per pilotare il driver e uno per leggere il bus"))
                End If
                Dim ind As Long = Val(cpB(i).opz(2))
                If ind < 0 OrElse ind > 30 Then
                    CpAvviso(2, nome & ": " & TX("cp.v_gpib_ind", "l'indirizzo GPIB deve stare tra 0 e 30"))
                End If
            Case CPT_DIGI
                CpAvviso(0, nome & ": " & TX("cp.i_digi", "lo strumento lavora a 1,5 V: REQ va pilotato con un transistor, CLK e DATA devono superare la soglia del micro"))
        End Select
    Next
    Dim jt As Boolean = False
    For i As Long = 0 To cpBN - 1
        For r As Long = 0 To CP_RUOLI - 1
            If cpB(i).pad(r) <> "" AndAlso CpJtag(cpB(i).pad(r)) Then
                jt = True
            End If
        Next
    Next
    If cpFam <> "" Then
        Exit Sub
    End If
    If jt AndAlso CpDefinito("JTD") Then
        CpAvviso(0, TX("cp.i_jtag", "Alcuni pin usati sono pin JTAG: il codice generato disattiva il JTAG all'avvio"))
    End If
    Dim ref0 As String = ""
    For i As Long = 0 To cpBN - 1
        If cpB(i).tipo = CPT_ADC Then
            If ref0 = "" Then
                ref0 = cpB(i).opz(0)
            ElseIf Val(ref0) <> Val(cpB(i).opz(0)) Then
                CpAvviso(1, TX("cp.v_ref", "Gli ingressi analogici chiedono riferimenti diversi: vale quello del primo"))
                Exit For
            End If
        End If
    Next
End Sub

Function CpModello(ByRef nome As String) As String
    Dim k As Long = InStr(cpModelli, Chr(10) & "@@" & nome & Chr(10))
    If k = 0 Then
        cpErrore = "@@" & nome
        Return ""
    End If
    k += Len(nome) + 4
    Dim f As Long = InStr(k, cpModelli, Chr(10) & "@@")
    If f = 0 Then
        f = Len(cpModelli) + 1
    End If
    Return Mid(cpModelli, k, f - k)
End Function

Function CpMacro(ByRef n As String, ByRef ruolo As String, ByRef pad As String) As String
    If cpFam <> "" Then
        Return CpMacroArm(n, ruolo, pad)
    End If
    If CpPorta(pad) = False Then
        Return ""
    End If
    Dim p As String = Mid(pad, 2, 1)
    Dim b As String = Mid(pad, 3, 1)
    Dim pre As String = "#define " & n & "_" & ruolo
    Dim s As String
    s &= pre & "_ALTO() (PORT" & p & " |= (1 << " & b & "))" & Chr(10)
    s &= pre & "_BASSO() (PORT" & p & " &= (uint8_t)~(1 << " & b & "))" & Chr(10)
    s &= pre & "_USCITA() (DDR" & p & " |= (1 << " & b & "))" & Chr(10)
    s &= pre & "_INGRESSO() (DDR" & p & " &= (uint8_t)~(1 << " & b & "))" & Chr(10)
    s &= pre & "_LETTO() ((PIN" & p & " >> " & b & ") & 1)" & Chr(10)
    Return s
End Function

Function CpBit(ByRef pad As String) As String
    Return Mid(pad, 3, 1)
End Function

Function CpAdcRiferimento(ByVal r As Long) As String
    Dim tiny As Boolean = CBool(Left(cpMcu, 6) = "attiny")
    Select Case r
        Case 1
            If tiny Then
                Return "(1 << REFS1)"
            End If
            Return "(1 << REFS1) | (1 << REFS0)"
        Case 2
            If tiny Then
                Return "(1 << REFS0)"
            End If
            Return "0"
    End Select
    If tiny Then
        Return "0"
    End If
    Return "(1 << REFS0)"
End Function

Function CpBitCs(ByRef n As String, ByVal cs As Long) As String
    Dim s As String
    For k As Long = 2 To 0 Step -1
        If (cs Shr k) And 1 Then
            If s <> "" Then
                s &= " | "
            End If
            s &= "(1 << CS" & n & CpN(k) & ")"
        End If
    Next
    If s = "" Then
        s = "0"
    End If
    Return s
End Function

Function CpRiga(ByRef s As String) As String
    Return "    " & s & Chr(10)
End Function

Function CpBlocchiTesto(ByRef corpo As String) As String
    Return corpo
End Function

Function CpSe(ByRef cond As String, ByRef allora As String, ByRef altrimenti As String, ByRef rientro As String) As String
    Dim s As String
    s = rientro & "if (" & cond & ")" & Chr(10) & rientro & "{" & Chr(10) & rientro & "    " & allora & Chr(10) & rientro & "}" & Chr(10)
    If altrimenti <> "" Then
        s &= rientro & "else" & Chr(10) & rientro & "{" & Chr(10) & rientro & "    " & altrimenti & Chr(10) & rientro & "}" & Chr(10)
    End If
    Return s
End Function

Function CpGpibLinea(ByVal l As Long) As String
    Return CpChiaveRuolo(CPT_GPIB, l)
End Function

Function CpGeneraGpib(ByVal b As Long, ByRef init As String) As String
    Dim n As String = cpB(b).nome
    Dim m As Long = Val(cpB(b).opz(0))
    Dim c As Long = Val(cpB(b).opz(1))
    Dim s As String
    For l As Long = 0 To 15
        Dim ln As String = CpGpibLinea(l)
        Dim pre As String = "#define " & n & "_" & ln
        Dim pad As String = cpB(b).pad(l)
        Dim padL As String = cpB(b).pad(19 + l)
        If c <= 1 Then
            If pad = "" Then
                s &= pre & "_ATTIVA() do { } while (0)" & Chr(10)
                s &= pre & "_RILASCIA() do { } while (0)" & Chr(10)
                s &= pre & "_ATTIVA_LETTA() 0" & Chr(10)
            ElseIf c = 0 Then
                s &= pre & "_ATTIVA() do { " & n & "_" & ln & "_BASSO(); " & n & "_" & ln & "_USCITA(); } while (0)" & Chr(10)
                s &= pre & "_RILASCIA() do { " & n & "_" & ln & "_INGRESSO(); " & n & "_" & ln & "_ALTO(); } while (0)" & Chr(10)
                s &= pre & "_ATTIVA_LETTA() (!" & n & "_" & ln & "_LETTO())" & Chr(10)
            Else
                s &= pre & "_ATTIVA() " & n & "_" & ln & "_BASSO()" & Chr(10)
                s &= pre & "_RILASCIA() " & n & "_" & ln & "_ALTO()" & Chr(10)
                s &= pre & "_ATTIVA_LETTA() (!" & n & "_" & ln & "_LETTO())" & Chr(10)
            End If
        Else
            If pad = "" Then
                s &= pre & "_ATTIVA() do { } while (0)" & Chr(10)
                s &= pre & "_RILASCIA() do { } while (0)" & Chr(10)
            ElseIf c = 2 Then
                s &= pre & "_ATTIVA() " & n & "_" & ln & "_ALTO()" & Chr(10)
                s &= pre & "_RILASCIA() " & n & "_" & ln & "_BASSO()" & Chr(10)
            Else
                s &= pre & "_ATTIVA() " & n & "_" & ln & "_BASSO()" & Chr(10)
                s &= pre & "_RILASCIA() " & n & "_" & ln & "_ALTO()" & Chr(10)
            End If
            If padL = "" Then
                s &= pre & "_ATTIVA_LETTA() 0" & Chr(10)
            Else
                s &= pre & "_ATTIVA_LETTA() (!" & n & "_L_" & ln & "_LETTO())" & Chr(10)
            End If
        End If
    Next
    s &= Chr(10)
    Dim parla As String
    Dim ascolta As String
    If c = 1 Then
        parla &= CpRiga(n & "_TE_ALTO();")
        parla &= CpRiga(n & "_PE_ALTO();")
        ascolta &= CpRiga(n & "_TE_BASSO();")
        ascolta &= CpRiga(n & "_PE_BASSO();")
        For l As Long = 0 To 12
            If cpB(b).pad(l) = "" OrElse l = 11 Then
                Continue For
            End If
            Dim ln As String = CpGpibLinea(l)
            If l = 9 OrElse l = 10 Then
                parla &= CpRiga(n & "_" & ln & "_INGRESSO();")
                parla &= CpRiga(n & "_" & ln & "_ALTO();")
                ascolta &= CpRiga(n & "_" & ln & "_BASSO();")
                ascolta &= CpRiga(n & "_" & ln & "_USCITA();")
            Else
                parla &= CpRiga(n & "_" & ln & "_ALTO();")
                parla &= CpRiga(n & "_" & ln & "_USCITA();")
                ascolta &= CpRiga(n & "_" & ln & "_INGRESSO();")
                ascolta &= CpRiga(n & "_" & ln & "_ALTO();")
            End If
        Next
    Else
        parla &= CpRiga(n & "_NRFD_RILASCIA();")
        parla &= CpRiga(n & "_NDAC_RILASCIA();")
        ascolta &= CpRiga(n & "_dio_rilascia();")
        ascolta &= CpRiga(n & "_DAV_RILASCIA();")
        ascolta &= CpRiga(n & "_EOI_RILASCIA();")
        ascolta &= CpRiga(n & "_NRFD_ATTIVA();")
        ascolta &= CpRiga(n & "_NDAC_ATTIVA();")
    End If
    Dim metti As String
    Dim leggi As String
    Dim rilascia As String
    For l As Long = 0 To 7
        Dim ln As String = CpGpibLinea(l)
        Dim mask As String = "0x" & Right("0" & Hex(1 Shl l), 2)
        metti &= CpSe("c & " & mask, n & "_" & ln & "_ATTIVA();", n & "_" & ln & "_RILASCIA();", "    ")
        leggi &= CpSe(n & "_" & ln & "_ATTIVA_LETTA()", "c |= " & mask & ";", "", "    ")
        rilascia &= CpRiga(n & "_" & ln & "_RILASCIA();")
    Next
    Dim corpoG As String = CpModello("gpib_base")
    corpoG = CpSostituisci(corpoG, "$DIOMETTI$", metti)
    corpoG = CpSostituisci(corpoG, "$DIOLEGGI$", leggi)
    corpoG = CpSostituisci(corpoG, "$DIORILASCIA$", rilascia)
    Dim term As Long = Val(cpB(b).opz(3))
    Dim fineTesto As String = ""
    Select Case term
        Case 0
            corpoG = CpSostituisci(corpoG, "$ULTIMOEOI$", "1")
        Case 1
            corpoG = CpSostituisci(corpoG, "$ULTIMOEOI$", "0")
            fineTesto = CpSe(n & "_invia_byte('\n', 1) < 0", "return -1;", "", "    ")
        Case 2
            corpoG = CpSostituisci(corpoG, "$ULTIMOEOI$", "0")
            fineTesto = CpSe(n & "_invia_byte('\r', 0) < 0 || " & n & "_invia_byte('\n', 1) < 0", "return -1;", "", "    ")
        Case Else
            corpoG = CpSostituisci(corpoG, "$ULTIMOEOI$", "0")
            fineTesto = CpSe(n & "_invia_byte('\n', 0) < 0", "return -1;", "", "    ")
    End Select
    corpoG = CpSostituisci(corpoG, "$TERMINA$", fineTesto)
    Dim dirTesto As String
    dirTesto = "static inline void " & n & "_dio_rilascia(void);" & Chr(10) & Chr(10)
    s &= dirTesto
    Dim fz As String
    fz = "static inline void " & n & "_parla(void)" & Chr(10) & "{" & Chr(10) & parla & "}" & Chr(10) & Chr(10)
    fz &= "static inline void " & n & "_ascolta(void)" & Chr(10) & "{" & Chr(10) & ascolta & "}" & Chr(10) & Chr(10)
    s &= corpoG & fz
    Select Case m
        Case 0
            s &= CpModello("gpib_ctrl")
        Case 1
            s &= CpModello("gpib_dev")
        Case Else
            s &= CpModello("gpib_lo")
    End Select
    s = CpSostituisci(s, "$IND$", CpN(Val(cpB(b).opz(2))))
    For r As Long = 0 To 34
        Dim pad As String = cpB(b).pad(r)
        If pad = "" Then
            Continue For
        End If
        Dim rn As String = CpChiaveRuolo(CPT_GPIB, r)
        If r >= 19 Then
            init &= CpRiga(n & "_" & rn & "_INGRESSO();")
            Continue For
        End If
        If c = 0 Then
            init &= CpRiga(n & "_" & rn & "_INGRESSO();")
            init &= CpRiga(n & "_" & rn & "_ALTO();")
        ElseIf c = 1 Then
            Select Case r
                Case 16, 17
                    init &= CpRiga(n & "_" & rn & "_BASSO();")
                    init &= CpRiga(n & "_" & rn & "_USCITA();")
                Case 18
                    If m = 0 Then
                        init &= CpRiga(n & "_" & rn & "_BASSO();")
                    Else
                        init &= CpRiga(n & "_" & rn & "_ALTO();")
                    End If
                    init &= CpRiga(n & "_" & rn & "_USCITA();")
                Case 11, 13, 15
                    init &= CpRiga(n & "_" & rn & "_ALTO();")
                    If m = 0 Then
                        init &= CpRiga(n & "_" & rn & "_USCITA();")
                    Else
                        init &= CpRiga(n & "_" & rn & "_INGRESSO();")
                    End If
                Case 14
                    init &= CpRiga(n & "_" & rn & "_ALTO();")
                    If m = 1 Then
                        init &= CpRiga(n & "_" & rn & "_USCITA();")
                    Else
                        init &= CpRiga(n & "_" & rn & "_INGRESSO();")
                    End If
                Case Else
                    init &= CpRiga(n & "_" & rn & "_ALTO();")
                    init &= CpRiga(n & "_" & rn & "_INGRESSO();")
            End Select
        Else
            init &= CpRiga(n & "_" & rn & "_RILASCIA();")
            init &= CpRiga(n & "_" & rn & "_USCITA();")
        End If
    Next
    If m = 0 Then
        init &= CpRiga(n & "_parla();")
        init &= CpRiga(n & "_ifc();")
    Else
        init &= CpRiga(n & "_ascolta();")
    End If
    Return s
End Function

Function CpGenera() As String
    cpErrore = ""
    If cpMpy Then
        Return CpGeneraMpy()
    End If
    Dim s As String
    Dim macro As String
    Dim corpo As String
    Dim init As String
    Dim fine As String
    Dim conInterrupt As Boolean = False
    s = "/* pin_config.h - " & TX("cp.generato", "generato dal Configuratore pin e periferiche di Ratio: non modificarlo a mano") & " */" & Chr(10) & Chr(10)
    s &= "#ifndef PIN_CONFIG_H" & Chr(10) & "#define PIN_CONFIG_H" & Chr(10) & Chr(10)
    Dim conSoft As Boolean = False
    If cpFam <> "" Then
        CpArmAzzera()
        s &= "$TESTA_ARM$"
        For i As Long = 0 To cpBN - 1
            If cpB(i).tipo >= CPT_SUART Then
                conSoft = True
            End If
        Next
    Else
        s &= CpModello(IIf(cpArduino, "testa_arduino", "testa_avr"))
    End If
    Dim jt As Boolean = False
    For i As Long = 0 To cpBN - 1
        For r As Long = 0 To CP_RUOLI - 1
            If cpB(i).pad(r) <> "" AndAlso CpJtag(cpB(i).pad(r)) Then
                jt = True
            End If
        Next
    Next
    If jt AndAlso CpDefinito("JTD") Then
        init &= CpRiga("uint8_t mcucr = (uint8_t)(MCUCR | (1 << JTD));")
        init &= CpRiga("MCUCR = mcucr;")
        init &= CpRiga("MCUCR = mcucr;")
    End If
    Dim adcFatto As Boolean = False
    Dim timerFatto As String = ","
    Dim pcintGruppi As String = ","
    Dim spiFatto As Boolean = False
    For i As Long = 0 To cpBN - 1
        Dim n As String = cpB(i).nome
        Dim t As Long = cpB(i).tipo
        Dim pad As String = cpB(i).pad(0)
        Dim ard As String = CpArdCodice(pad)
        Dim usaArd As Boolean = cpArduino AndAlso CBool(ard <> "")
        Dim sez As String = ""
        If cpFam <> "" AndAlso t < CPT_SUART Then
            sez = CpGeneraArmBlocco(i, macro, init)
            sez = CpSostituisci(sez, "$n$", n)
            corpo &= sez
            Continue For
        End If
        Select Case t
            Case CPT_IN, CPT_INPU, CPT_OUT
                If pad = "" Then
                    Continue For
                End If
                If usaArd Then
                    sez = CpModello(IIf(t = CPT_OUT, "out_ard", "in_ard"))
                    sez = CpSostituisci(sez, "$P$", ard)
                    If t = CPT_OUT Then
                        init &= CpRiga("digitalWrite(" & n & "_PIN, " & IIf(Val(cpB(i).opz(0)) = 1, "HIGH", "LOW") & ");")
                        init &= CpRiga("pinMode(" & n & "_PIN, OUTPUT);")
                    Else
                        init &= CpRiga("pinMode(" & n & "_PIN, " & IIf(t = CPT_INPU, "INPUT_PULLUP", "INPUT") & ");")
                    End If
                Else
                    macro &= CpMacro(n, "PIN", pad)
                    sez = CpModello(IIf(t = CPT_OUT, "out", "in"))
                    If t = CPT_OUT Then
                        init &= CpRiga(n & "_PIN_" & IIf(Val(cpB(i).opz(0)) = 1, "ALTO", "BASSO") & "();")
                        init &= CpRiga(n & "_PIN_USCITA();")
                    Else
                        init &= CpRiga(n & "_PIN_INGRESSO();")
                        init &= CpRiga(n & "_PIN_" & IIf(t = CPT_INPU, "ALTO", "BASSO") & "();")
                    End If
                End If
            Case CPT_ADC
                If pad = "" Then
                    Continue For
                End If
                Dim canale As Long = Val(Mid(CpFunzioneCon(pad, "ADC"), 4))
                If usaArd Then
                    sez = CpSostituisci(CpModello("adc_ard"), "$P$", ard)
                    If adcFatto = False Then
                        adcFatto = True
                        Dim rf As String
                        Select Case Val(cpB(i).opz(0))
                            Case 1
                                rf = IIf(cpMcu = "atmega2560" OrElse cpMcu = "atmega1280", "INTERNAL2V56", "INTERNAL")
                            Case 2
                                rf = "EXTERNAL"
                            Case Else
                                rf = "DEFAULT"
                        End Select
                        init &= CpRiga("analogReference(" & rf & ");")
                    End If
                Else
                    If adcFatto = False Then
                        adcFatto = True
                        Dim mask As String = "0x0F"
                        Dim can As String = "0x0F"
                        Dim alto As String = ""
                        If Left(cpMcu, 8) = "attiny84" Then
                            mask = "0x3F"
                            can = "0x3F"
                        ElseIf CpDefinito("MUX5") AndAlso CpDefinito("MUX4") Then
                            mask = "0x1F"
                            can = "0x07"
                            alto = CpSe("canale & 8", "ADCSRB |= (1 << MUX5);", "ADCSRB &= (uint8_t)~(1 << MUX5);", "    ")
                        ElseIf CpDefinito("MUX4") Then
                            mask = "0x1F"
                            can = "0x1F"
                        End If
                        Dim ac As String = CpModello("adc_comune")
                        ac = CpSostituisci(ac, "$MUXALTO$", alto)
                        ac = CpSostituisci(ac, "$MUXMASK$", mask)
                        ac = CpSostituisci(ac, "$MUXCAN$", can)
                        corpo &= ac
                        Dim ps As Long = 7
                        For k As Long = 1 To 7
                            If cpFcpu / (1 Shl k) <= 200000 Then
                                ps = k
                                Exit For
                            End If
                        Next
                        Dim psb As String
                        For k As Long = 2 To 0 Step -1
                            If (ps Shr k) And 1 Then
                                psb &= " | (1 << ADPS" & CpN(k) & ")"
                            End If
                        Next
                        init &= CpRiga("ADMUX = " & CpAdcRiferimento(Val(cpB(i).opz(0))) & ";")
                        init &= CpRiga("ADCSRA = (1 << ADEN)" & psb & ";")
                    End If
                    sez = CpSostituisci(CpModello("adc"), "$C$", CpN(canale))
                End If
                If CpPorta(pad) AndAlso usaArd = False Then
                    macro &= CpMacro(n, "PIN", pad)
                    init &= CpRiga(n & "_PIN_INGRESSO();")
                    init &= CpRiga(n & "_PIN_BASSO();")
                End If
            Case CPT_PWM
                If pad = "" Then
                    Continue For
                End If
                Dim oc As String = cpB(i).opz(3)
                Dim tn As String = CpTimerPwm(oc)
                Dim duty As Double = Val(cpB(i).opz(1))
                If CpPwmArduino(i) Then
                    sez = CpSostituisci(CpModello("pwm_ard"), "$P$", ard)
                    init &= CpRiga("pinMode(" & n & "_PIN, OUTPUT);")
                    init &= CpRiga("analogWrite(" & n & "_PIN, " & CpN(CLng(duty * 255 / 100)) & ");")
                Else
                    Dim cs As Long
                    Dim top As Long
                    Dim reale As Double
                    CpCalcolaPwm(tn, CpFrequenzaPwm(i), cs, top, reale)
                    Dim tipoT As String = cpTimer(Val(tn))
                    Dim ocr As String = "OCR" & Mid(oc, 3)
                    sez = CpModello("pwm")
                    sez = CpSostituisci(sez, "$TOP$", CpN(top))
                    sez = CpSostituisci(sez, "$OCR$", ocr)
                    sez = CpSostituisci(sez, "$CAST$", IIf(tipoT = "16", "", "(uint8_t)"))
                    macro &= CpMacro(n, "PIN", pad)
                    If InStr(timerFatto, "," & tn & ",") = 0 Then
                        timerFatto &= tn & ","
                        Dim com As String = ""
                        For j As Long = 0 To cpBN - 1
                            If CBool(cpB(j).tipo = CPT_PWM) AndAlso CBool(cpB(j).pad(0) <> "") AndAlso CBool(CpTimerPwm(cpB(j).opz(3)) = tn) AndAlso CpPwmArduino(j) = False Then
                                Dim ch As String = Mid(cpB(j).opz(3), 4)
                                com &= " | (1 << COM" & tn & ch & "1)"
                            End If
                        Next
                        If tipoT = "16" Then
                            init &= CpRiga("ICR" & tn & " = " & CpN(top) & ";")
                            init &= CpRiga("TCCR" & tn & "A = (1 << WGM" & tn & "1)" & com & ";")
                            init &= CpRiga("TCCR" & tn & "B = (1 << WGM" & tn & "3) | (1 << WGM" & tn & "2) | " & CpBitCs(tn, cs) & ";")
                        ElseIf tipoT = "8v" Then
                            init &= CpRiga("TCCR" & tn & " = (1 << WGM" & tn & "0) | (1 << WGM" & tn & "1)" & com & " | " & CpBitCs(tn, cs) & ";")
                        Else
                            init &= CpRiga("TCCR" & tn & "A = (1 << WGM" & tn & "1) | (1 << WGM" & tn & "0)" & com & ";")
                            init &= CpRiga("TCCR" & tn & "B = " & CpBitCs(tn, cs) & ";")
                        End If
                    End If
                    init &= CpRiga(ocr & " = " & CpN(CLng(duty * top / 100)) & ";")
                    init &= CpRiga(n & "_PIN_USCITA();")
                End If
            Case CPT_INT, CPT_PCINT
                If pad = "" Then
                    Continue For
                End If
                Dim pu As Boolean = CBool(Val(cpB(i).opz(1)) = 1)
                If t = CPT_INT AndAlso usaArd Then
                    sez = CpSostituisci(CpModello("int_ard"), "$P$", ard)
                    Dim modo As String
                    Select Case Val(cpB(i).opz(0))
                        Case 0
                            modo = "LOW"
                        Case 1
                            modo = "CHANGE"
                        Case 3
                            modo = "RISING"
                        Case Else
                            modo = "FALLING"
                    End Select
                    init &= CpRiga("pinMode(" & n & "_PIN, " & IIf(pu, "INPUT_PULLUP", "INPUT") & ");")
                    init &= CpRiga("attachInterrupt(digitalPinToInterrupt(" & n & "_PIN), " & n & "_interrupt, " & modo & ");")
                    fine &= "void " & n & "_interrupt(void)" & Chr(10)
                ElseIf t = CPT_INT Then
                    macro &= CpMacro(n, "PIN", pad)
                    Dim f As String = CpFunzioneCon(pad, "INT")
                    Dim k As Long = Val(Mid(f, 4))
                    sez = CpSostituisci(CpModello("int"), "$V$", IIf(CpDefinito(f & "_vect") = False AndAlso CpDefinito("EXT_" & f & "_vect"), "EXT_" & f & "_vect", f & "_vect"))
                    init &= CpRiga(n & "_PIN_INGRESSO();")
                    init &= CpRiga(n & "_PIN_" & IIf(pu, "ALTO", "BASSO") & "();")
                    Dim md As Long = Val(cpB(i).opz(0))
                    If CpDefinito("ISC" & CpN(k) & "1") Then
                        Dim reg As String
                        If CpDefinito("EICRA") Then
                            reg = IIf(k >= 4, "EICRB", "EICRA")
                        Else
                            reg = "MCUCR"
                        End If
                        init &= CpRiga(reg & " = (uint8_t)((" & reg & " & (uint8_t)~((1 << ISC" & CpN(k) & "1) | (1 << ISC" & CpN(k) & "0)))" & _
                            IIf((md And 2) <> 0, " | (1 << ISC" & CpN(k) & "1)", "") & IIf((md And 1) <> 0, " | (1 << ISC" & CpN(k) & "0)", "") & ");")
                    ElseIf CpDefinito("ISC" & CpN(k)) Then
                        If md = 3 Then
                            init &= CpRiga("MCUCSR |= (1 << ISC" & CpN(k) & ");")
                        Else
                            init &= CpRiga("MCUCSR &= (uint8_t)~(1 << ISC" & CpN(k) & ");")
                        End If
                    End If
                    If CpDefinito("EIMSK") Then
                        init &= CpRiga("EIMSK |= (1 << " & f & ");")
                    ElseIf CpDefinito("GICR") Then
                        init &= CpRiga("GICR |= (1 << " & f & ");")
                    Else
                        init &= CpRiga("GIMSK |= (1 << " & f & ");")
                    End If
                    conInterrupt = True
                    fine &= "void " & n & "_interrupt(void)" & Chr(10)
                Else
                    macro &= CpMacro(n, "PIN", pad)
                    sez = CpModello("pcint_pin")
                    Dim f As String = CpFunzioneCon(pad, "PCINT")
                    Dim k As Long = Val(Mid(f, 6))
                    Dim g As Long = k \ 8
                    Dim msk As String = IIf(CpDefinito("PCMSK" & CpN(g)), "PCMSK" & CpN(g), "PCMSK")
                    Dim en As String = IIf(CpDefinito("PCICR"), "PCICR", "GIMSK")
                    Dim eb As String = IIf(CpDefinito("PCIE" & CpN(g)), "PCIE" & CpN(g), "PCIE")
                    init &= CpRiga(n & "_PIN_INGRESSO();")
                    init &= CpRiga(n & "_PIN_" & IIf(pu, "ALTO", "BASSO") & "();")
                    init &= CpRiga(n & "_precedente = " & n & "_PIN_LETTO();")
                    init &= CpRiga(msk & " |= (1 << " & f & ");")
                    init &= CpRiga(en & " |= (1 << " & eb & ");")
                    If InStr(pcintGruppi, "," & CpN(g) & ",") = 0 Then
                        pcintGruppi &= CpN(g) & ","
                    End If
                    conInterrupt = True
                    fine &= "void " & n & "_interrupt(void)" & Chr(10)
                End If
            Case CPT_UART
                Dim un As Long = Val(cpB(i).opz(0))
                Dim uso As Long = Val(cpB(i).opz(2))
                Dim baud As Long = Val(cpB(i).opz(1))
                If cpArduino Then
                    sez = CpSostituisci(CpModello("uart_ard"), "$SER$", CpUartSeriale(un))
                    init &= CpRiga(n & "_seriale.begin(" & CpN(baud) & "UL);")
                Else
                    Dim sf As String = IIf(CpDefinito("UDR" & CpN(un)), CpN(un), "")
                    sez = CpSostituisci(CpModello("uart"), "$s$", sf)
                    Dim ub As Long
                    Dim u2 As Boolean
                    CpBaudUart(baud, ub, u2)
                    init &= CpRiga("UBRR" & sf & "H = " & CpN(ub Shr 8) & ";")
                    init &= CpRiga("UBRR" & sf & "L = " & CpN(ub And 255) & ";")
                    init &= CpRiga("UCSR" & sf & "A = " & IIf(u2, "(1 << U2X" & sf & ")", "0") & ";")
                    Dim en As String
                    If uso <> 1 Then
                        en = "(1 << RXEN" & sf & ")"
                    End If
                    If uso <> 2 Then
                        en &= IIf(en <> "", " | ", "") & "(1 << TXEN" & sf & ")"
                    End If
                    init &= CpRiga("UCSR" & sf & "B = " & en & ";")
                End If
            Case CPT_SPI
                Dim divs(0 To 6) As Long = {2, 4, 8, 16, 32, 64, 128}
                Dim dv As Long = Val(cpB(i).opz(0))
                If dv < 0 OrElse dv > 6 Then
                    dv = 2
                End If
                Dim modo As Long = Val(cpB(i).opz(1)) And 3
                Dim lsb As Boolean = CBool(Val(cpB(i).opz(2)) = 1)
                If cpArduino Then
                    sez = CpModello("spi_ard")
                    sez = CpSostituisci(sez, "$HZ$", CpN(cpFcpu \ divs(dv)))
                    sez = CpSostituisci(sez, "$ORD$", IIf(lsb, "LSBFIRST", "MSBFIRST"))
                    sez = CpSostituisci(sez, "$MODO$", "SPI_MODE" & CpN(modo))
                    init &= CpRiga("SPI.begin();")
                Else
                    sez = CpModello("spi")
                    Dim pm As String = CpPadConFunzione("MOSI")
                    Dim pk As String = CpPadConFunzione("SCK")
                    Dim pi As String = CpPadConFunzione("MISO")
                    Dim pss As String = CpPadConFunzione("SS")
                    macro &= CpMacro(n, "MOSI", pm) & CpMacro(n, "SCK", pk) & CpMacro(n, "MISO", pi)
                    If pss <> "" AndAlso CpBloccoDi(pss) < 0 Then
                        macro &= CpMacro(n, "SS", pss)
                        init &= CpRiga(n & "_SS_ALTO();")
                        init &= CpRiga(n & "_SS_USCITA();")
                    End If
                    init &= CpRiga(n & "_MOSI_USCITA();")
                    init &= CpRiga(n & "_SCK_USCITA();")
                    init &= CpRiga(n & "_MISO_INGRESSO();")
                    Dim spr(0 To 6) As Long = {0, 0, 1, 1, 2, 2, 3}
                    Dim x2(0 To 6) As Long = {1, 0, 1, 0, 1, 0, 0}
                    Dim spcr As String = "(1 << SPE) | (1 << MSTR)"
                    If lsb Then
                        spcr &= " | (1 << DORD)"
                    End If
                    If modo And 2 Then
                        spcr &= " | (1 << CPOL)"
                    End If
                    If modo And 1 Then
                        spcr &= " | (1 << CPHA)"
                    End If
                    If spr(dv) And 1 Then
                        spcr &= " | (1 << SPR0)"
                    End If
                    If spr(dv) And 2 Then
                        spcr &= " | (1 << SPR1)"
                    End If
                    init &= CpRiga("SPCR = " & spcr & ";")
                    init &= CpRiga("SPSR = " & IIf(x2(dv) = 1, "(1 << SPI2X)", "0") & ";")
                End If
            Case CPT_I2C
                Dim fr As Long = IIf(Val(cpB(i).opz(0)) = 1, 400000, 100000)
                If cpArduino Then
                    sez = CpModello("i2c_ard")
                    init &= CpRiga("Wire.begin();")
                    init &= CpRiga("Wire.setClock(" & CpN(fr) & "UL);")
                Else
                    sez = CpModello("i2c")
                    Dim tw As LongInt = (cpFcpu \ fr - 16) \ 2
                    Dim pre As Long = 0
                    If tw > 255 Then
                        tw = (cpFcpu \ fr - 16) \ 8
                        pre = 1
                    End If
                    If tw > 255 Then
                        tw = (cpFcpu \ fr - 16) \ 32
                        pre = 2
                    End If
                    If tw < 0 Then
                        tw = 0
                    End If
                    init &= CpRiga("TWSR = " & CpN(pre) & ";")
                    init &= CpRiga("TWBR = " & CpN(tw) & ";")
                End If
            Case CPT_SUART
                Dim baud As Long = Val(cpB(i).opz(0))
                If CpSuartArduino(i) Then
                    sez = CpModello("suart_ard")
                    sez = CpSostituisci(sez, "$RX$", CpArdCodice(cpB(i).pad(1)))
                    sez = CpSostituisci(sez, "$TX$", CpArdCodice(cpB(i).pad(0)))
                    init &= CpRiga(n & "_seriale.begin(" & CpN(baud) & "UL);")
                Else
                    If cpB(i).pad(0) <> "" Then
                        macro &= CpMacro(n, "TX", cpB(i).pad(0))
                        sez &= CpSostituisci(CpModello(IIf(cpFam <> "", "suart_tx_arm", "suart_tx")), "$BAUD$", CpN(baud))
                        init &= CpRiga(n & "_TX_ALTO();")
                        init &= CpRiga(n & "_TX_USCITA();")
                    End If
                    If cpB(i).pad(1) <> "" Then
                        macro &= CpMacro(n, "RX", cpB(i).pad(1))
                        sez &= CpSostituisci(CpModello(IIf(cpFam <> "", "suart_rx_arm", "suart_rx")), "$BAUD$", CpN(baud))
                        init &= CpRiga(n & "_RX_INGRESSO();")
                        init &= CpRiga(n & "_RX_ALTO();")
                    End If
                End If
            Case CPT_SSPI
                Dim modo As Long = Val(cpB(i).opz(0)) And 3
                Dim lsb As Boolean = CBool(Val(cpB(i).opz(1)) = 1)
                Dim soloScrive As Boolean = CBool(Val(cpB(i).opz(2)) = 1)
                macro &= CpMacro(n, "MOSI", cpB(i).pad(0)) & CpMacro(n, "SCK", cpB(i).pad(2))
                If soloScrive = False Then
                    macro &= CpMacro(n, "MISO", cpB(i).pad(1))
                End If
                Dim r8 As String = "        "
                Dim bo As String
                If lsb Then
                    bo = CpSe("valore & 0x01", n & "_MOSI_ALTO();", n & "_MOSI_BASSO();", r8) & r8 & "valore >>= 1;" & Chr(10)
                Else
                    bo = CpSe("valore & 0x80", n & "_MOSI_ALTO();", n & "_MOSI_BASSO();", r8) & r8 & "valore <<= 1;" & Chr(10)
                End If
                Dim bi As String
                If soloScrive Then
                    bi = ""
                ElseIf lsb Then
                    bi = r8 & "letto >>= 1;" & Chr(10) & CpSe(n & "_MISO_LETTO()", "letto |= 0x80;", "", r8)
                Else
                    bi = r8 & "letto <<= 1;" & Chr(10) & CpSe(n & "_MISO_LETTO()", "letto |= 0x01;", "", r8)
                End If
                Dim attivo As String = r8 & n & "_SCK_" & IIf((modo And 2) <> 0, "BASSO", "ALTO") & "();" & Chr(10)
                Dim riposo As String = r8 & n & "_SCK_" & IIf((modo And 2) <> 0, "ALTO", "BASSO") & "();" & Chr(10)
                sez = CpModello("sspi")
                If (modo And 1) = 0 Then
                    sez = CpSostituisci(sez, "$BITOUT$" & Chr(10), bo)
                    sez = CpSostituisci(sez, "$FRONTE1$" & Chr(10), attivo)
                    sez = CpSostituisci(sez, "$BITIN$" & Chr(10), bi)
                    sez = CpSostituisci(sez, "$FRONTE2$" & Chr(10), riposo)
                Else
                    sez = CpSostituisci(sez, "$BITOUT$" & Chr(10), attivo & bo)
                    sez = CpSostituisci(sez, "$FRONTE1$" & Chr(10), riposo)
                    sez = CpSostituisci(sez, "$BITIN$" & Chr(10), bi)
                    sez = CpSostituisci(sez, "$FRONTE2$" & Chr(10), "")
                End If
                init &= CpRiga(n & "_MOSI_BASSO();")
                init &= CpRiga(n & "_MOSI_USCITA();")
                init &= CpRiga(n & "_SCK_" & IIf((modo And 2) <> 0, "ALTO", "BASSO") & "();")
                init &= CpRiga(n & "_SCK_USCITA();")
                If soloScrive = False Then
                    init &= CpRiga(n & "_MISO_INGRESSO();")
                End If
            Case CPT_SI2C
                Dim pu As Boolean = CBool(Val(cpB(i).opz(1)) = 1)
                macro &= CpMacro(n, "SDA", cpB(i).pad(0)) & CpMacro(n, "SCL", cpB(i).pad(1))
                sez = CpModello("si2c")
                sez = CpSostituisci(sez, "$US$", IIf(Val(cpB(i).opz(0)) = 1, "1", "4"))
                sez = CpSostituisci(sez, "$PUSDA$", IIf(pu, CpRiga(n & "_SDA_ALTO();"), ""))
                sez = CpSostituisci(sez, "$PUSCL$", IIf(pu, CpRiga(n & "_SCL_ALTO();"), ""))
                init &= CpRiga(n & "_SDA_INGRESSO();")
                init &= CpRiga(n & "_SCL_INGRESSO();")
                init &= CpRiga(n & "_SDA_" & IIf(pu, "ALTO", "BASSO") & "();")
                init &= CpRiga(n & "_SCL_" & IIf(pu, "ALTO", "BASSO") & "();")
            Case CPT_OW
                Dim pu As Boolean = CBool(Val(cpB(i).opz(0)) = 1)
                macro &= CpMacro(n, "DQ", pad)
                sez = CpModello("ow")
                sez = CpSostituisci(sez, "$PUDQ$", IIf(pu, CpRiga(n & "_DQ_ALTO();"), ""))
                init &= CpRiga(n & "_DQ_INGRESSO();")
                init &= CpRiga(n & "_DQ_" & IIf(pu, "ALTO", "BASSO") & "();")
            Case CPT_GPIB
                For r As Long = 0 To 34
                    If cpB(i).pad(r) <> "" Then
                        macro &= CpMacro(n, CpChiaveRuolo(CPT_GPIB, r), cpB(i).pad(r))
                    End If
                Next
                sez = CpGeneraGpib(i, init)
            Case CPT_DIGI
                Dim reqDiretto As Boolean = CBool(Val(cpB(i).opz(0)) = 1)
                Dim inv As Boolean = CBool(Val(cpB(i).opz(1)) = 1)
                macro &= CpMacro(n, "REQ", cpB(i).pad(0)) & CpMacro(n, "CLK", cpB(i).pad(1)) & CpMacro(n, "DATA", cpB(i).pad(2))
                Dim d As String
                If reqDiretto Then
                    d &= "#define " & n & "_REQ_ATTIVA() do { " & n & "_REQ_BASSO(); " & n & "_REQ_USCITA(); } while (0)" & Chr(10)
                    d &= "#define " & n & "_REQ_RILASCIA() " & n & "_REQ_INGRESSO()" & Chr(10)
                    init &= CpRiga(n & "_REQ_BASSO();")
                    init &= CpRiga(n & "_REQ_INGRESSO();")
                Else
                    d &= "#define " & n & "_REQ_ATTIVA() " & n & "_REQ_ALTO()" & Chr(10)
                    d &= "#define " & n & "_REQ_RILASCIA() " & n & "_REQ_BASSO()" & Chr(10)
                    init &= CpRiga(n & "_REQ_BASSO();")
                    init &= CpRiga(n & "_REQ_USCITA();")
                End If
                If inv Then
                    d &= "#define " & n & "_CLK_VALORE() (!" & n & "_CLK_LETTO())" & Chr(10)
                    d &= "#define " & n & "_DATA_VALORE() (!" & n & "_DATA_LETTO())" & Chr(10)
                Else
                    d &= "#define " & n & "_CLK_VALORE() " & n & "_CLK_LETTO()" & Chr(10)
                    d &= "#define " & n & "_DATA_VALORE() " & n & "_DATA_LETTO()" & Chr(10)
                End If
                init &= CpRiga(n & "_CLK_INGRESSO();")
                init &= CpRiga(n & "_DATA_INGRESSO();")
                init &= CpRiga(n & "_CLK_" & IIf(inv, "BASSO", "ALTO") & "();")
                init &= CpRiga(n & "_DATA_" & IIf(inv, "BASSO", "ALTO") & "();")
                sez = d & Chr(10) & CpModello("digi")
        End Select
        sez = CpSostituisci(sez, "$n$", n)
        corpo &= sez
    Next
    Dim gruppi() As String
    Dim ng As Long = CpCampi(Mid(pcintGruppi, 2, Len(pcintGruppi) - 2), ",", gruppi())
    For k As Long = 0 To ng - 1
        Dim g As String = gruppi(k)
        If g = "" Then
            Continue For
        End If
        Dim vett As String = IIf(CpDefinito("PCINT" & g & "_vect"), "PCINT" & g & "_vect", "PCINT_vect")
        corpo &= "ISR(" & vett & ")" & Chr(10) & "{" & Chr(10)
        For i As Long = 0 To cpBN - 1
            If cpB(i).tipo = CPT_PCINT AndAlso cpB(i).pad(0) <> "" Then
                Dim f As String = CpFunzioneCon(cpB(i).pad(0), "PCINT")
                If CpN(Val(Mid(f, 6)) \ 8) = g Then
                    Dim n As String = cpB(i).nome
                    corpo &= "    {" & Chr(10)
                    corpo &= "        uint8_t ora = " & n & "_PIN_LETTO();" & Chr(10)
                    corpo &= CpSe("ora != " & n & "_precedente", n & "_precedente = ora;" & Chr(10) & "            " & n & "_interrupt();", "", "        ")
                    corpo &= "    }" & Chr(10)
                End If
            End If
        Next
        corpo &= "}" & Chr(10) & Chr(10)
    Next
    If conInterrupt Then
        init &= CpRiga("sei();")
    End If
    If cpFam <> "" Then
        corpo = CpArmAdattaSoft(corpo) & CpArmChiusura()
        If conSoft Then
            cpgClk &= CpRiga("ratio_tempo_avvia();")
        End If
        init = cpgClk & CpArmJtag() & init
        s = CpSostituisci(s, "$TESTA_ARM$", CpArmTesta(conSoft))
    End If
    s &= macro & Chr(10) & corpo
    s &= "static inline void pin_config_init(void)" & Chr(10) & "{" & Chr(10) & init & "}" & Chr(10) & Chr(10)
    s &= "#endif" & Chr(10)
    Dim pulito As String = s
    Do While InStr(pulito, Chr(10) & Chr(10) & Chr(10)) > 0
        pulito = CpSostituisci(pulito, Chr(10) & Chr(10) & Chr(10), Chr(10) & Chr(10))
    Loop
    Return pulito
End Function

Function CpFunzioniCallback() As String
    Dim s As String
    For i As Long = 0 To cpBN - 1
        If cpB(i).tipo = CPT_INT OrElse cpB(i).tipo = CPT_PCINT Then
            If cpB(i).pad(0) <> "" Then
                If s <> "" Then
                    s &= Chr(10)
                End If
                s &= cpB(i).nome & "_interrupt"
            End If
        End If
    Next
    Return s
End Function

Function CpTestoConfig() As String
    Dim s As String
    s = "mcu=" & cpMcu & Chr(10)
    s &= "scheda=" & IIf(cpScheda >= 0 AndAlso cpScheda < cpSchN, cpSchId(cpScheda), "") & Chr(10)
    s &= "contenitore=" & IIf(cpCont >= 0 AndAlso cpCont < cpContN, cpContNome(cpCont), "") & Chr(10)
    s &= "codice=" & IIf(cpArduino, "arduino", IIf(cpFam <> "", "nativo", "avr")) & Chr(10)
    For i As Long = 0 To cpBN - 1
        s &= "[blocco]" & Chr(10)
        s &= "tipo=" & CpN(cpB(i).tipo) & Chr(10)
        s &= "nome=" & cpB(i).nome & Chr(10)
        For k As Long = 0 To CP_OPZ - 1
            s &= "opz" & CpN(k) & "=" & cpB(i).opz(k) & Chr(10)
        Next
        For r As Long = 0 To CP_RUOLI - 1
            If cpB(i).pad(r) <> "" Then
                s &= "pad" & CpN(r) & "=" & cpB(i).pad(r) & Chr(10)
            End If
        Next
    Next
    Return s
End Function

Sub CpLeggiConfig(ByRef testo As String, ByRef mcu As String, ByRef scheda As String, ByRef cont As String, ByRef codice As String)
    cpBN = 0
    Erase cpB
    Dim r() As String
    Dim nr As Long = CpRighe(testo, r())
    Dim b As Long = -1
    For i As Long = 0 To nr - 1
        Dim l As String = r(i)
        If l = "[blocco]" Then
            ReDim Preserve cpB(0 To cpBN)
            b = cpBN
            cpBN += 1
            Continue For
        End If
        Dim u As Long = InStr(l, "=")
        If u = 0 Then
            Continue For
        End If
        Dim k As String = Left(l, u - 1)
        Dim v As String = Mid(l, u + 1)
        If b < 0 Then
            Select Case k
                Case "mcu"
                    mcu = v
                Case "scheda"
                    scheda = v
                Case "contenitore"
                    cont = v
                Case "codice"
                    codice = v
            End Select
        Else
            If k = "tipo" Then
                cpB(b).tipo = Val(v)
            ElseIf k = "nome" Then
                cpB(b).nome = v
            ElseIf Left(k, 3) = "opz" Then
                Dim j As Long = Val(Mid(k, 4))
                If j >= 0 AndAlso j < CP_OPZ Then
                    cpB(b).opz(j) = v
                End If
            ElseIf Left(k, 3) = "pad" Then
                Dim j As Long = Val(Mid(k, 4))
                If j >= 0 AndAlso j < CP_RUOLI Then
                    cpB(b).pad(j) = v
                End If
            End If
        End If
    Next
End Sub

Sub CpPulisciPadInesistenti()
    For i As Long = 0 To cpBN - 1
        For r As Long = 0 To CP_RUOLI - 1
            If cpB(i).pad(r) <> "" AndAlso CpIndicePin(cpB(i).pad(r)) < 0 Then
                cpB(i).pad(r) = ""
            End If
        Next
    Next
    For i As Long = cpBN - 1 To 0 Step -1
        If cpB(i).tipo <= CPT_PCINT AndAlso cpB(i).pad(0) = "" Then
            CpTogliBlocco(i)
        End If
    Next
End Sub
