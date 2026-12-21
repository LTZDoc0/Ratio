

Function CpArmFw() As String
    If cpMpy Then
        Return "mpy"
    End If
    If cpArduino Then
        Return "ard"
    End If
    If cpFam = "rp" Then
        Return "sdk"
    End If
    If cpFam = "stm32" Then
        Return "hal"
    End If
    Return "ard"
End Function

Sub CpCaricaElenco()
    cpElencoN = 0
    Erase cpElencoId, cpElencoNome, cpElencoFile
    Dim s As String
    If CpLeggiFile(cpCartella & CP_SEP & "elenco.txt", s) = False Then
        Exit Sub
    End If
    Dim r() As String
    Dim nr As Long = CpRighe(s, r())
    For i As Long = 0 To nr - 1
        Dim u As Long = InStr(r(i), "=")
        Dim b As Long = InStr(r(i), "|")
        If u = 0 OrElse b < u Then
            Continue For
        End If
        ReDim Preserve cpElencoId(0 To cpElencoN)
        ReDim Preserve cpElencoNome(0 To cpElencoN)
        ReDim Preserve cpElencoFile(0 To cpElencoN)
        cpElencoId(cpElencoN) = Left(r(i), u - 1)
        cpElencoNome(cpElencoN) = Mid(r(i), u + 1, b - u - 1)
        cpElencoFile(cpElencoN) = Mid(r(i), b + 1)
        cpElencoN += 1
    Next
End Sub

Function CpLeggiSezioneArm(ByRef nome As String, ByRef s As String) As Boolean
    If cpArmDatiCartella <> cpCartella OrElse cpArmDati = "" Then
        If CpLeggiFile(cpCartella & CP_SEP & "micro.txt", cpArmDati) = False Then
            cpArmDati = ""
            Return False
        End If
        cpArmDati = Chr(10) & CpSostituisci(cpArmDati, Chr(13), "")
        cpArmDatiCartella = cpCartella
    End If
    Dim k As Long = InStr(cpArmDati, Chr(10) & "@@" & nome & Chr(10))
    If k = 0 Then
        Return False
    End If
    k += Len(nome) + 4
    Dim f As Long = InStr(k, cpArmDati, Chr(10) & "@@")
    If f = 0 Then
        f = Len(cpArmDati) + 1
    End If
    s = Mid(cpArmDati, k, f - k)
    Return True
End Function

Function CpElencoIndice(ByRef id As String) As Long
    For i As Long = 0 To cpElencoN - 1
        If UCase(cpElencoId(i)) = UCase(id) Then
            Return i
        End If
    Next
    Return -1
End Function

Function CpArmFile(ByRef id As String) As String
    If cpElencoN = 0 Then
        CpCaricaElenco()
    End If
    Dim i As Long = CpElencoIndice(id)
    If i < 0 Then
        Return ""
    End If
    Return cpElencoFile(i)
End Function

Function CpArmSpezza(ByRef tok As String, ByRef ist As String, ByRef ruolo As String, ByRef af As String) As Boolean
    If InStr(tok, ":") > 0 Then
        Return False
    End If
    Dim t As String = tok
    af = ""
    Dim a As Long = InStr(t, "@")
    If a > 0 Then
        af = Mid(t, a + 1)
        t = Left(t, a - 1)
    End If
    Dim u As Long = InStrRev(t, "_")
    If u <= 1 Then
        Return False
    End If
    ist = Left(t, u - 1)
    ruolo = Mid(t, u + 1)
    Return True
End Function

Function CpArmTipoRuolo(ByRef ruolo As String, ByRef r As Long) As Long
    Select Case ruolo
        Case "TX"
            r = 0
            Return CPT_UART
        Case "RX"
            r = 1
            Return CPT_UART
        Case "MOSI"
            r = 0
            Return CPT_SPI
        Case "MISO"
            r = 1
            Return CPT_SPI
        Case "SCK"
            r = 2
            Return CPT_SPI
        Case "SDA"
            r = 0
            Return CPT_I2C
        Case "SCL"
            r = 1
            Return CPT_I2C
    End Select
    r = -1
    Return 0
End Function

Function CpArmToken(ByRef pad As String, ByRef prefisso As String) As String
    If prefisso = "INT" Then
        Return IIf(CpHa(pad, "INT"), "INT", "")
    End If
    Dim v() As String
    Dim n As Long = CpCampi(CpFunzioni(pad), ",", v())
    For k As Long = 0 To n - 1
        If Left(v(k), Len(prefisso) + 1) = prefisso & ":" Then
            Return v(k)
        End If
    Next
    Return ""
End Function

Function CpArmTokenHw(ByRef pad As String, ByRef ist As String, ByRef ruolo As String) As String
    If ist = "" Then
        Return ""
    End If
    Dim v() As String
    Dim n As Long = CpCampi(CpFunzioni(pad), ",", v())
    For k As Long = 0 To n - 1
        Dim i2 As String
        Dim r2 As String
        Dim af As String
        If CpArmSpezza(v(k), i2, r2, af) Then
            If i2 = ist AndAlso r2 = ruolo Then
                Return v(k)
            End If
        End If
    Next
    Return ""
End Function

Function CpArmAf(ByRef tok As String) As String
    Dim a As Long = InStr(tok, "@")
    If a = 0 Then
        Return ""
    End If
    Return Mid(tok, a + 1)
End Function

Function CpArmSenzaAf(ByRef tok As String) As String
    Dim a As Long = InStr(tok, "@")
    If a = 0 Then
        Return tok
    End If
    Return Left(tok, a - 1)
End Function

Function CpArmChiave(ByRef ist As String) As String
    Dim k As Long = Len(ist)
    Do While k > 0 AndAlso Asc(ist, k) >= 48 AndAlso Asc(ist, k) <= 57
        k -= 1
    Loop
    Return UCase(Left(ist, k)) & Right("000" & Mid(ist, k + 1), 3)
End Function

Function CpArmIstanze(ByVal t As Long, v() As String) As Long
    Dim n As Long = 0
    Erase v
    For i As Long = 0 To cpPinN - 1
        Dim f() As String
        Dim nf As Long = CpCampi(cpPinFun(i), ",", f())
        For k As Long = 0 To nf - 1
            Dim ist As String
            Dim ruolo As String
            Dim af As String
            Dim r As Long
            If CpArmSpezza(f(k), ist, ruolo, af) AndAlso CpArmTipoRuolo(ruolo, r) = t Then
                Dim gia As Boolean = False
                For j As Long = 0 To n - 1
                    If v(j) = ist Then
                        gia = True
                    End If
                Next
                If gia = False Then
                    ReDim Preserve v(0 To n)
                    v(n) = ist
                    n += 1
                End If
            End If
        Next
    Next
    For i As Long = 1 To n - 1
        Dim x As String = v(i)
        Dim j As Long = i - 1
        Do While j >= 0 AndAlso CpArmChiave(v(j)) > CpArmChiave(x)
            v(j + 1) = v(j)
            j -= 1
        Loop
        v(j + 1) = x
    Next
    Return n
End Function

Function CpArmRuoloHw(ByVal t As Long, ByVal r As Long) As String
    Return CpChiaveRuolo(t, r)
End Function

Function CpArmPwmTesto(ByRef x As String) As String
    Select Case cpFam
        Case "rp"
            Return "PWM" & Left(x, Len(x) - 1) & " " & Right(x, 1)
        Case "teensy"
            Return ""
    End Select
    Return CpArmSenzaAf(x)
End Function

Function CpArmAdcTesto(ByRef tok As String) As String
    Dim x As String = Mid(tok, 5)
    If cpFam = "rp" Then
        Return "ADC" & x
    End If
    Return x
End Function

Function CpArmPinArd(ByRef pad As String) As String
    Select Case cpFam
        Case "rp"
            Return Mid(pad, 3)
        Case "teensy"
            Return Mid(pad, 2)
    End Select
    Return pad
End Function

Function CpPadAdattoArm(ByVal b As Long, ByVal r As Long, ByRef pad As String) As Boolean
    Dim t As Long = cpB(b).tipo
    Select Case t
        Case CPT_ADC
            Return CBool(CpArmToken(pad, "ADC") <> "")
        Case CPT_PWM
            Return CBool(CpArmToken(pad, "PWM") <> "")
        Case CPT_INT
            Return CpHa(pad, "INT")
        Case CPT_PCINT
            Return False
        Case CPT_UART, CPT_SPI, CPT_I2C
            Return CBool(CpArmTokenHw(pad, cpB(b).opz(3), CpArmRuoloHw(t, r)) <> "")
    End Select
    Return True
End Function

Function CpPunteggioArm(ByRef pad As String) As Long
    Dim v() As String
    Dim n As Long = CpCampi(CpFunzioni(pad), ",", v())
    Dim p As Long = n * 2
    If CpRiservato(pad) Then
        p += 100
    End If
    For k As Long = 0 To n - 1
        If InStr(v(k), "_") > 0 Then
            p += 6
        ElseIf Left(v(k), 4) = "ADC:" Then
            p += 3
        End If
    Next
    Return p
End Function

Function CpBloccoArm(ByVal t As Long, ByRef ist As String) As Long
    For i As Long = 0 To cpBN - 1
        If cpB(i).tipo = t AndAlso cpB(i).opz(3) = ist Then
            Return i
        End If
    Next
    Return -1
End Function

Function CpNuovoBloccoArm(ByVal t As Long, ByRef ist As String) As Long
    Dim b As Long = CpNuovoBlocco(t, 0)
    cpB(b).opz(3) = ist
    cpB(b).nome = ""
    cpB(b).nome = CpNomeLibero(CpNomeBase(t) & "_" & UCase(ist))
    If t = CPT_UART Then
        cpB(b).opz(0) = "0"
    End If
    Return b
End Function

Function CpArmSuffissoBlocco(ByVal b As Long, ByVal salta As Long) As String
    Dim t As Long = cpB(b).tipo
    For r As Long = 0 To CpNumRuoli(t) - 1
        If r <> salta AndAlso cpB(b).pad(r) <> "" Then
            Return "@" & CpArmAf(CpArmTokenHw(cpB(b).pad(r), cpB(b).opz(3), CpArmRuoloHw(t, r)))
        End If
    Next
    Return ""
End Function

Sub CpAutoAssegnaArm(ByVal b As Long, ByVal r As Long)
    Dim t As Long = cpB(b).tipo
    Dim f1 As Boolean = CBool(cpSerie = "F1")
    Dim suff As String = ""
    If f1 AndAlso CBool(t = CPT_UART OrElse t = CPT_SPI OrElse t = CPT_I2C) Then
        suff = CpArmSuffissoBlocco(b, r)
    End If
    Dim migliore As String = ""
    Dim punti As Long = &h7FFFFFFF
    For i As Long = 0 To cpPinN - 1
        Dim pad As String = cpPinPad(i)
        If CpUsi(pad) > 0 OrElse CpPadAdatto(b, r, pad) = False Then
            Continue For
        End If
        Dim p As Long = CpPunteggioArm(pad)
        If f1 AndAlso CBool(t = CPT_UART OrElse t = CPT_SPI OrElse t = CPT_I2C) Then
            Dim tk As String = CpArmTokenHw(pad, cpB(b).opz(3), CpArmRuoloHw(t, r))
            If suff <> "" AndAlso "@" & CpArmAf(tk) <> suff Then
                p += 1000
            ElseIf suff = "" AndAlso CpArmAf(tk) <> "" Then
                p += 50
            End If
        End If
        If f1 AndAlso t = CPT_PWM AndAlso Left(CpArmAf(Mid(CpArmToken(pad, "PWM"), 5)), 2) = "__" Then
            p += 50
        End If
        If p < punti Then
            punti = p
            migliore = pad
        End If
    Next
    cpB(b).pad(r) = migliore
    If t = CPT_PWM AndAlso migliore <> "" Then
        cpB(b).opz(3) = Mid(CpArmToken(migliore, "PWM"), 5)
    End If
End Sub

Function CpScelteArmHw(ByRef pad As String, codici() As String, testi() As String, ByVal n As Long) As Long
    Dim v() As String
    Dim nf As Long = CpCampi(CpFunzioni(pad), ",", v())
    For k As Long = 0 To nf - 1
        If Left(v(k), 4) = "PWM:" Then
            Dim x As String = Mid(v(k), 5)
            Dim et As String = CpArmPwmTesto(x)
            CpAggiungiScelta(CPT_PWM & ":0:" & x, CpNomeTipo(CPT_PWM) & IIf(et <> "", " (" & et & ")", ""), codici(), testi(), n)
        End If
    Next
    Dim f As String = CpArmToken(pad, "ADC")
    If f <> "" Then
        CpAggiungiScelta(CPT_ADC & ":0", TX("cp.t_adc_breve", "Ingresso analogico") & " (" & CpArmAdcTesto(f) & ")", codici(), testi(), n)
    End If
    If CpHa(pad, "INT") Then
        CpAggiungiScelta(CPT_INT & ":0", TX("cp.t_int_breve", "Interrupt esterno"), codici(), testi(), n)
    End If
    For k As Long = 0 To nf - 1
        Dim ist As String
        Dim ruolo As String
        Dim af As String
        Dim r As Long
        If CpArmSpezza(v(k), ist, ruolo, af) Then
            Dim t As Long = CpArmTipoRuolo(ruolo, r)
            If t <> 0 Then
                CpAggiungiScelta(CpN(t) & ":" & CpN(r) & ":" & ist, CpNomeTipo(t) & " " & ist & " (" & ruolo & ")", codici(), testi(), n)
            End If
        End If
    Next
    Return n
End Function

Function CpTipiArmHw(codici() As String, testi() As String, ByVal n As Long) As Long
    Dim tipi(0 To 2) As Long = {CPT_UART, CPT_SPI, CPT_I2C}
    For k As Long = 0 To 2
        Dim v() As String
        Dim ni As Long = CpArmIstanze(tipi(k), v())
        For j As Long = 0 To ni - 1
            CpAggiungiScelta(CpN(tipi(k)) & ":" & v(j), CpNomeTipo(tipi(k)) & " " & v(j), codici(), testi(), n)
        Next
    Next
    Return n
End Function

Function CpAdcMassimo() As Long
    If cpFam <> "" AndAlso cpArduino = False Then
        Return 4095
    End If
    Return 1023
End Function

Function CpArmSerieHalAdc() As String
    Select Case cpSerie
        Case "F1"
            Return "f1"
        Case "F2", "F4", "F7"
            Return "f4"
        Case "F0", "L0"
            Return "f0"
        Case "G0", "C0", "U0", "WL"
            Return "g0"
        Case "L4", "G4", "WB", "L5"
            Return "l4"
        Case "F3"
            If Left(UCase(cpMcu), 7) = "STM32F3" AndAlso Mid(UCase(cpMcu), 8, 1) = "7" Then
                Return ""
            End If
            Return "l4"
        Case "H7"
            Return "h7"
    End Select
    Return ""
End Function

Function CpArmEstiCallback() As Boolean
    Select Case cpSerie
        Case "G0", "C0", "U0", "L5", "U5", "H5", "U3", "WBA", "WB0", "WL3"
            Return True
    End Select
    Return False
End Function

Function CpArmIrqExti(ByVal linea As Long) As String
    Select Case cpSerie
        Case "F0", "G0", "C0", "L0", "U0", "WB0", "WL3"
            If linea <= 1 Then
                Return "EXTI0_1"
            ElseIf linea <= 3 Then
                Return "EXTI2_3"
            End If
            Return "EXTI4_15"
        Case "L5", "U5", "H5", "U3", "WBA"
            Return "EXTI" & CpN(linea)
    End Select
    If linea <= 4 Then
        If linea = 2 AndAlso cpSerie = "F3" Then
            Return "EXTI2_TSC"
        End If
        Return "EXTI" & CpN(linea)
    End If
    If linea <= 9 Then
        Return "EXTI9_5"
    End If
    Return "EXTI15_10"
End Function

Function CpArmApb2(ByRef ist As String) As Boolean
    Select Case cpSerie
        Case "F0", "G0", "C0", "U0"
            Return False
    End Select
    Select Case ist
        Case "TIM1", "TIM8", "TIM9", "TIM10", "TIM11", "TIM15", "TIM16", "TIM17", "TIM20", "TIM21", "TIM22", "SPI1", "SPI4", "SPI5", "SPI6"
            Return True
    End Select
    Return False
End Function

Function CpArmI2cV1() As Boolean
    Select Case cpSerie
        Case "F1", "F2", "F4", "L1"
            Return True
    End Select
    Return False
End Function

Function CpArmPwmTimer(ByRef x As String) As String
    Select Case cpFam
        Case "rp"
            Return "S" & Left(x, Len(x) - 1)
        Case "teensy"
            Return ""
    End Select
    Dim s As String = CpArmSenzaAf(x)
    Dim u As Long = InStr(s, "_")
    If u = 0 Then
        Return s
    End If
    Return Left(s, u - 1)
End Function

Sub CpVerificaArm(ByVal i As Long)
    Dim t As Long = cpB(i).tipo
    Dim nome As String = cpB(i).nome
    Dim fw As String = CpArmFw()
    For r As Long = 0 To CpNumRuoli(t) - 1
        Dim pad As String = cpB(i).pad(r)
        If pad <> "" AndAlso CpRiservato(pad) Then
            CpAvviso(1, nome & ": " & pad & " " & TX("cp.v_riservato_arm", "serve al debug (SWD) o al quarzo: usalo solo se non ti servono"))
        End If
    Next
    Select Case t
        Case CPT_UART, CPT_SPI, CPT_I2C
            If cpSerie = "F1" Then
                Dim primo As String = ""
                Dim visto As Boolean = False
                For r As Long = 0 To CpNumRuoli(t) - 1
                    If cpB(i).pad(r) <> "" Then
                        Dim a As String = CpArmAf(CpArmTokenHw(cpB(i).pad(r), cpB(i).opz(3), CpArmRuoloHw(t, r)))
                        If visto AndAlso a <> primo Then
                            CpAvviso(2, nome & ": " & TX("cp.v_remap", "i pin scelti richiedono rimappature diverse della periferica: sull'STM32F1 devono stare tutti nella stessa rimappatura"))
                            Exit For
                        End If
                        primo = a
                        visto = True
                    End If
                Next
            End If
            If t = CPT_UART AndAlso cpFam = "stm32" AndAlso fw = "ard" Then
                If cpB(i).pad(0) = "" OrElse cpB(i).pad(1) = "" Then
                    CpAvviso(2, nome & ": " & TX("cp.v_uart_stm_ard", "con STM32duino la UART hardware usa sempre sia TX sia RX: scegli tutti e due i pin"))
                End If
            End If
            If t = CPT_SPI AndAlso fw = "sdk" AndAlso Val(cpB(i).opz(2)) = 1 Then
                CpAvviso(2, nome & ": " & TX("cp.v_spi_lsb_rp", "lo SPI dell'RP2040/RP2350 trasmette solo con il bit più significativo per primo"))
            End If
            If t = CPT_SPI AndAlso Val(cpB(i).opz(0)) <= 0 Then
                CpAvviso(2, nome & ": " & TX("cp.v_spi_hz", "clock SPI non valido"))
            End If
            If t = CPT_UART AndAlso Val(cpB(i).opz(1)) <= 0 Then
                CpAvviso(2, nome & ": " & TX("cp.v_baud", "baud rate non valido"))
            End If
        Case CPT_PWM
            Dim tm As String = CpArmPwmTimer(cpB(i).opz(3))
            Dim fi As String = cpB(i).opz(0)
            For j As Long = i + 1 To cpBN - 1
                If cpB(j).tipo = CPT_PWM AndAlso cpB(j).pad(0) <> "" Then
                    Dim stesso As Boolean = CBool(tm <> "" AndAlso CpArmPwmTimer(cpB(j).opz(3)) = tm)
                    If fw = "ard" AndAlso cpFam <> "teensy" Then
                        stesso = True
                    End If
                    If stesso AndAlso Val(cpB(j).opz(0)) <> Val(fi) Then
                        If fw = "ard" AndAlso cpFam <> "teensy" Then
                            CpAvviso(2, nome & ", " & cpB(j).nome & ": " & TX("cp.v_pwm_freq_ard", "con Arduino la frequenza PWM è una sola per tutti i pin"))
                        Else
                            CpAvviso(2, nome & ", " & cpB(j).nome & ": " & TX("cp.v_pwm_freq", "usano lo stesso timer con frequenze diverse"))
                        End If
                    End If
                    If CBool(cpSerie = "F1") AndAlso CBool(tm <> "") AndAlso CBool(CpArmPwmTimer(cpB(j).opz(3)) = tm) Then
                        If CpArmAf(cpB(j).opz(3)) <> CpArmAf(cpB(i).opz(3)) Then
                            CpAvviso(2, nome & ", " & cpB(j).nome & ": " & TX("cp.v_remap_tim", "usano lo stesso timer con rimappature diverse"))
                        End If
                    End If
                End If
            Next
            If fw <> "ard" AndAlso Val(fi) > 0 AndAlso Val(fi) < 1 Then
                CpAvviso(2, nome & ": " & TX("cp.v_pwm_bassa", "frequenza PWM troppo bassa"))
            End If
        Case CPT_INT
            If cpFam = "stm32" AndAlso Val(cpB(i).opz(0)) = 0 Then
                CpAvviso(2, nome & ": " & TX("cp.v_int_livello", "sugli STM32 l'interrupt esterno scatta solo sui fronti: scegli discesa, salita o ogni cambio"))
            End If
            If cpFam = "stm32" AndAlso cpB(i).pad(0) <> "" Then
                Dim linea As String = Mid(cpB(i).pad(0), 3)
                For j As Long = i + 1 To cpBN - 1
                    If cpB(j).tipo = CPT_INT AndAlso cpB(j).pad(0) <> "" Then
                        If Mid(cpB(j).pad(0), 3) = linea Then
                            CpAvviso(2, nome & ", " & cpB(j).nome & ": " & TX("cp.v_exti", "due interrupt sullo stesso numero di pin di porte diverse: l'EXTI ne gestisce uno solo"))
                        End If
                    End If
                Next
            End If
        Case CPT_ADC
            If fw = "hal" AndAlso CpArmSerieHalAdc() = "" Then
                CpAvviso(2, nome & ": " & TX("cp.v_adc_hal", "per questa famiglia il codice HAL dell'ADC non viene generato: usa il codice Arduino"))
            End If
    End Select
End Sub

Function CpMacroArm(ByRef n As String, ByRef ruolo As String, ByRef pad As String) As String
    If CpIndicePin(pad) < 0 Then
        Return ""
    End If
    Dim x As String
    Select Case cpFam
        Case "rp"
            x = Mid(pad, 3)
        Case "teensy"
            x = Mid(pad, 2)
        Case Else
            x = "GPIO" & Mid(pad, 2, 1) & ", " & Mid(pad, 3) & "U"
            CpArmClockPorta(pad)
    End Select
    If InStr(cpgFatto, ",pin,") = 0 Then
        cpgFatto &= "pin,"
    End If
    Dim pre As String = "#define " & n & "_" & ruolo
    Dim s As String
    s &= pre & "_ALTO() ratio_pin_alto(" & x & ")" & Chr(10)
    s &= pre & "_BASSO() ratio_pin_basso(" & x & ")" & Chr(10)
    s &= pre & "_USCITA() ratio_pin_uscita(" & x & ")" & Chr(10)
    s &= pre & "_INGRESSO() ratio_pin_ingresso(" & x & ")" & Chr(10)
    Select Case cpFam
        Case "rp"
            s &= pre & "_LETTO() (gpio_get(" & x & ") ? 1 : 0)" & Chr(10)
            cpgClk &= CpRiga("gpio_init(" & x & ");")
        Case "teensy"
            s &= pre & "_LETTO() (digitalReadFast(" & x & ") ? 1 : 0)" & Chr(10)
        Case Else
            s &= pre & "_LETTO() ((GPIO" & Mid(pad, 2, 1) & "->IDR >> " & Mid(pad, 3) & "U) & 1U)" & Chr(10)
    End Select
    Return s
End Function

Sub CpArmClockPorta(ByRef pad As String)
    If cpFam <> "stm32" Then
        Exit Sub
    End If
    Dim p As String = Mid(pad, 2, 1)
    If InStr(cpgFatto, ",clk" & p & ",") = 0 Then
        cpgFatto &= "clk" & p & ","
        cpgClk = CpRiga("__HAL_RCC_GPIO" & p & "_CLK_ENABLE();") & cpgClk
    End If
End Sub

Function CpArmSegna(ByRef chiave As String) As Boolean
    If InStr(cpgFatto, "," & chiave & ",") > 0 Then
        Return False
    End If
    cpgFatto &= chiave & ","
    Return True
End Function

Sub CpArmLib(ByRef libreria As String, ByRef inc As String)
    If InStr(" " & cpgLib & " ", " " & libreria & " ") = 0 Then
        cpgLib &= IIf(cpgLib <> "", " ", "") & libreria
    End If
    If inc <> "" AndAlso InStr(cpgInclude, inc) = 0 Then
        cpgInclude &= "#include """ & inc & """" & Chr(10)
    End If
End Sub

Function CpStmPorta(ByRef pad As String) As String
    Return "GPIO" & Mid(pad, 2, 1)
End Function

Function CpStmPin(ByRef pad As String) As String
    Return "GPIO_PIN_" & Mid(pad, 3)
End Function

Function CpArmGpioHal(ByRef pad As String, ByRef modo As String, ByRef pull As String, ByRef af As String) As String
    CpArmClockPorta(pad)
    CpArmSegna("gpio")
    Dim a As String = af
    If a = "" OrElse Left(a, 2) = "__" Then
        a = "0"
    End If
    Return CpRiga("ratio_gpio(" & CpStmPorta(pad) & ", " & CpStmPin(pad) & ", " & modo & ", " & pull & ", " & a & ");")
End Function

Function CpArmRemap(ByRef af As String) As String
    If Left(af, 17) <> "__HAL_AFIO_REMAP_" Then
        Return ""
    End If
    Dim s As String
    If CpArmSegna("afio") Then
        s &= CpRiga("__HAL_RCC_AFIO_CLK_ENABLE();")
    End If
    If CpArmSegna(af) Then
        s &= CpRiga(af & "();")
    End If
    Return s
End Function

Function CpArmIstNum(ByRef ist As String) As String
    Dim k As Long = Len(ist)
    Do While k > 0 AndAlso Asc(ist, k) >= 48 AndAlso Asc(ist, k) <= 57
        k -= 1
    Loop
    Return Mid(ist, k + 1)
End Function

Function CpArmOggettoArd(ByVal t As Long, ByRef ist As String) As String
    Dim nu As Long = Val(CpArmIstNum(ist))
    Select Case cpFam
        Case "rp"
            Select Case t
                Case CPT_UART
                    Return "Serial" & CpN(nu + 1)
                Case CPT_SPI
                    Return IIf(nu = 0, "SPI", "SPI1")
                Case CPT_I2C
                    Return IIf(nu = 0, "Wire", "Wire1")
            End Select
    End Select
    Return ist
End Function

Function CpGeneraArmBlocco(ByVal i As Long, ByRef macro As String, ByRef init As String) As String
    Dim n As String = cpB(i).nome
    Dim t As Long = cpB(i).tipo
    Dim pad As String = cpB(i).pad(0)
    Dim fw As String = CpArmFw()
    Dim ard As String = CpArmPinArd(pad)
    Dim gp As String = Mid(pad, 3)
    Dim sez As String
    Select Case t
        Case CPT_IN, CPT_INPU, CPT_OUT
            If pad = "" Then
                Return ""
            End If
            Dim alto As Boolean = CBool(Val(cpB(i).opz(0)) = 1)
            Select Case fw
                Case "ard"
                    sez = CpSostituisci(CpModello(IIf(t = CPT_OUT, "out_ard", "in_ard")), "$P$", ard)
                    If t = CPT_OUT Then
                        init &= CpRiga("pinMode(" & n & "_PIN, OUTPUT);")
                        init &= CpRiga("digitalWrite(" & n & "_PIN, " & IIf(alto, "HIGH", "LOW") & ");")
                    Else
                        init &= CpRiga("pinMode(" & n & "_PIN, " & IIf(t = CPT_INPU, "INPUT_PULLUP", "INPUT") & ");")
                    End If
                Case "sdk"
                    sez = CpSostituisci(CpModello(IIf(t = CPT_OUT, "out_sdk", "in_sdk")), "$GP$", gp)
                    init &= CpRiga("gpio_init(" & n & "_PIN);")
                    If t = CPT_OUT Then
                        init &= CpRiga("gpio_put(" & n & "_PIN, " & IIf(alto, "1", "0") & ");")
                        init &= CpRiga("gpio_set_dir(" & n & "_PIN, GPIO_OUT);")
                    Else
                        init &= CpRiga("gpio_set_dir(" & n & "_PIN, GPIO_IN);")
                        init &= CpRiga(IIf(t = CPT_INPU, "gpio_pull_up(", "gpio_disable_pulls(") & n & "_PIN);")
                    End If
                Case Else
                    sez = CpModello(IIf(t = CPT_OUT, "out_hal", "in_hal"))
                    sez = CpSostituisci(CpSostituisci(sez, "$G$", CpStmPorta(pad)), "$PIN$", CpStmPin(pad))
                    If t = CPT_OUT Then
                        init &= CpRiga("HAL_GPIO_WritePin(" & n & "_PORTA, " & n & "_PIN, " & IIf(alto, "GPIO_PIN_SET", "GPIO_PIN_RESET") & ");")
                        init &= CpArmGpioHal(pad, "GPIO_MODE_OUTPUT_PP", "GPIO_NOPULL", "")
                    Else
                        init &= CpArmGpioHal(pad, "GPIO_MODE_INPUT", IIf(t = CPT_INPU, "GPIO_PULLUP", "GPIO_NOPULL"), "")
                    End If
            End Select
        Case CPT_ADC
            If pad = "" Then
                Return ""
            End If
            Dim tok As String = Mid(CpArmToken(pad, "ADC"), 5)
            Select Case fw
                Case "ard"
                    sez = CpSostituisci(CpModello("adc_arm_ard"), "$P$", ard)
                Case "sdk"
                    CpArmLib("hardware_adc", "hardware/adc.h")
                    sez = CpSostituisci(CpSostituisci(CpModello("adc_sdk"), "$GP$", gp), "$C$", tok)
                    If CpArmSegna("adc") Then
                        init &= CpRiga("adc_init();")
                    End If
                    init &= CpRiga("adc_gpio_init(" & n & "_PIN);")
                Case Else
                    Dim u As Long = InStr(tok, "_IN")
                    Dim ist As String = Left(tok, u - 1)
                    Dim num As String = Mid(tok, u + 3)
                    Dim grp As String = CpArmSerieHalAdc()
                    Dim h As String = "ratio_" & LCase(ist)
                    sez = CpModello("adc_hal")
                    sez = CpSostituisci(sez, "$H$", h)
                    sez = CpSostituisci(sez, "$C$", IIf(grp = "f0", num & "U", "ADC_CHANNEL_" & num))
                    If CpArmSegna("adcaiuto") Then
                        Dim ta As String = CpModello("aiuto_adc_" & grp)
                        ta = CpSostituisci(ta, "$CALIB$", IIf(cpSerie = "L0", CpRiga("HAL_ADCEx_Calibration_Start(h, ADC_SINGLE_ENDED);"), CpRiga("HAL_ADCEx_Calibration_Start(h);")))
                        ta = CpSostituisci(ta, "$OVS$", IIf(cpSerie = "F3", "", CpRiga("h->Init.OversamplingMode = DISABLE;")))
                        ta = CpSostituisci(ta, "$SMP$", IIf(cpSerie = "F3", "ADC_SAMPLETIME_601CYCLES_5", "ADC_SAMPLETIME_640CYCLES_5"))
                        cpgAiuti &= CpModello("aiuto_adc_comune") & Chr(10) & ta & Chr(10)
                    End If
                    If CpArmSegna(h) Then
                        cpgAiuti &= "static ADC_HandleTypeDef " & h & ";" & Chr(10) & Chr(10)
                        Dim k As String = CpArmIstNum(ist)
                        Dim clk As String = "#if defined(__HAL_RCC_ADC" & k & "_CLK_ENABLE)" & Chr(10) & CpRiga("__HAL_RCC_ADC" & k & "_CLK_ENABLE();")
                        If Val(k) <= 2 Then
                            clk &= "#elif defined(__HAL_RCC_ADC12_CLK_ENABLE)" & Chr(10) & CpRiga("__HAL_RCC_ADC12_CLK_ENABLE();")
                        Else
                            clk &= "#elif defined(__HAL_RCC_ADC345_CLK_ENABLE)" & Chr(10) & CpRiga("__HAL_RCC_ADC345_CLK_ENABLE();")
                        End If
                        clk &= "#elif defined(__HAL_RCC_ADC_CLK_ENABLE)" & Chr(10) & CpRiga("__HAL_RCC_ADC_CLK_ENABLE();") & "#endif" & Chr(10)
                        cpgClk &= clk
                        Dim istC As String = ist
                        If ist = "ADC1" Then
                            istC = "RATIO_ADC1"
                            cpgAiuti &= "#if defined(ADC1)" & Chr(10) & "#define RATIO_ADC1 ADC1" & Chr(10) & "#else" & Chr(10) & "#define RATIO_ADC1 ADC" & Chr(10) & "#endif" & Chr(10) & Chr(10)
                        End If
                        cpgClk &= CpRiga("ratio_adc_avvia(&" & h & ", " & istC & ");")
                    End If
                    CpArmSegna("analogico")
                    init &= CpArmGpioHal(pad, "RATIO_GPIO_ANALOGICO", "GPIO_NOPULL", "")
            End Select
        Case CPT_PWM
            If pad = "" Then
                Return ""
            End If
            Dim x As String = cpB(i).opz(3)
            Dim duty As Double = Val(cpB(i).opz(1))
            Dim fr As Long = Val(cpB(i).opz(0))
            Select Case fw
                Case "ard"
                    sez = CpSostituisci(CpModello("pwm_arm_ard"), "$P$", ard)
                    If fr > 0 Then
                        Select Case cpFam
                            Case "rp"
                                If CpArmSegna("pwmfreq") Then
                                    init &= CpRiga("analogWriteFreq(" & CpN(fr) & ");")
                                End If
                            Case "stm32"
                                If CpArmSegna("pwmfreq") Then
                                    init &= CpRiga("analogWriteFrequency(" & CpN(fr) & ");")
                                End If
                            Case Else
                                init &= CpRiga("analogWriteFrequency(" & n & "_PIN, " & CpN(fr) & ");")
                        End Select
                    End If
                    init &= CpRiga("analogWrite(" & n & "_PIN, " & CpN(CLng(duty * 255 / 100)) & ");")
                Case "sdk"
                    CpArmLib("hardware_pwm", "hardware/pwm.h")
                    CpArmLib("hardware_clocks", "hardware/clocks.h")
                    Dim sl As String = Left(x, Len(x) - 1)
                    If fr <= 0 Then
                        fr = 1000
                    End If
                    If CpArmSegna("pwmtop") Then
                        cpgAiuti &= "static uint16_t ratio_pwm_top[12];" & Chr(10) & Chr(10)
                    End If
                    sez = CpModello("pwm_sdk")
                    sez = CpSostituisci(sez, "$GP$", gp)
                    sez = CpSostituisci(sez, "$TOP$", "ratio_pwm_top[" & sl & "]")
                    init &= CpRiga("gpio_set_function(" & n & "_PIN, GPIO_FUNC_PWM);")
                    If CpArmSegna("slice" & sl) Then
                        init &= CpRiga("{")
                        init &= CpRiga("    uint32_t clock = clock_get_hz(clk_sys);")
                        init &= CpRiga("    uint32_t div = (clock / " & CpN(fr) & "U + 65535U) / 65536U;")
                        init &= CpRiga("    if (div < 1U)")
                        init &= CpRiga("    {")
                        init &= CpRiga("        div = 1U;")
                        init &= CpRiga("    }")
                        init &= CpRiga("    if (div > 255U)")
                        init &= CpRiga("    {")
                        init &= CpRiga("        div = 255U;")
                        init &= CpRiga("    }")
                        init &= CpRiga("    ratio_pwm_top[" & sl & "] = (uint16_t)(clock / (" & CpN(fr) & "U * div) - 1U);")
                        init &= CpRiga("    pwm_config c = pwm_get_default_config();")
                        init &= CpRiga("    pwm_config_set_clkdiv_int(&c, div);")
                        init &= CpRiga("    pwm_config_set_wrap(&c, ratio_pwm_top[" & sl & "]);")
                        init &= CpRiga("    pwm_init(" & sl & ", &c, true);")
                        init &= CpRiga("}")
                    End If
                    init &= CpRiga("pwm_set_gpio_level(" & n & "_PIN, (uint16_t)((uint32_t)ratio_pwm_top[" & sl & "] * " & CpN(CLng(duty)) & "U / 100U));")
                Case Else
                    Dim tim As String = CpArmPwmTimer(x)
                    Dim chs As String = Mid(CpArmSenzaAf(x), Len(tim) + 2)
                    Dim h As String = "ratio_" & LCase(tim)
                    Dim canale As String = "TIM_CHANNEL_" & Mid(chs, 3)
                    If fr <= 0 Then
                        fr = 1000
                    End If
                    sez = CpModello("pwm_hal")
                    sez = CpSostituisci(sez, "$H$", h)
                    sez = CpSostituisci(sez, "$CH$", canale)
                    CpArmSegna("clock")
                    Dim af As String = CpArmAf(x)
                    init &= CpArmRemap(af)
                    init &= CpArmGpioHal(pad, "GPIO_MODE_AF_PP", "GPIO_NOPULL", af)
                    If CpArmSegna(h) Then
                        cpgAiuti &= "static TIM_HandleTypeDef " & h & ";" & Chr(10) & Chr(10)
                        init &= CpRiga("__HAL_RCC_" & tim & "_CLK_ENABLE();")
                        init &= CpRiga("{")
                        init &= CpRiga("    uint32_t passi = ratio_clock_tim(" & IIf(CpArmApb2(tim), "1U", "0U") & ") / " & CpN(fr) & "U;")
                        init &= CpRiga("    uint32_t pre = passi / 65536U;")
                        init &= CpRiga("    " & h & ".Instance = " & tim & ";")
                        init &= CpRiga("    " & h & ".Init.Prescaler = pre;")
                        init &= CpRiga("    " & h & ".Init.CounterMode = TIM_COUNTERMODE_UP;")
                        init &= CpRiga("    " & h & ".Init.Period = passi / (pre + 1U) - 1U;")
                        init &= CpRiga("    " & h & ".Init.ClockDivision = TIM_CLOCKDIVISION_DIV1;")
                        init &= CpRiga("    " & h & ".Init.AutoReloadPreload = TIM_AUTORELOAD_PRELOAD_ENABLE;")
                        init &= CpRiga("    HAL_TIM_PWM_Init(&" & h & ");")
                        init &= CpRiga("}")
                    End If
                    init &= CpRiga("{")
                    init &= CpRiga("    TIM_OC_InitTypeDef oc = {0};")
                    init &= CpRiga("    oc.OCMode = TIM_OCMODE_PWM1;")
                    init &= CpRiga("    oc.Pulse = (" & h & ".Init.Period + 1U) * " & CpN(CLng(duty)) & "U / 100U;")
                    init &= CpRiga("    oc.OCPolarity = TIM_OCPOLARITY_HIGH;")
                    init &= CpRiga("    oc.OCFastMode = TIM_OCFAST_DISABLE;")
                    init &= CpRiga("    HAL_TIM_PWM_ConfigChannel(&" & h & ", &oc, " & canale & ");")
                    init &= CpRiga("    HAL_TIM_PWM_Start(&" & h & ", " & canale & ");")
                    init &= CpRiga("}")
            End Select
        Case CPT_INT
            If pad = "" Then
                Return ""
            End If
            Dim pu As Boolean = CBool(Val(cpB(i).opz(1)) = 1)
            Dim md As Long = Val(cpB(i).opz(0))
            Select Case fw
                Case "ard"
                    sez = CpSostituisci(CpModello("int_ard"), "$P$", ard)
                    Dim modo As String
                    Select Case md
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
                Case "sdk"
                    sez = CpSostituisci(CpModello("int_sdk"), "$GP$", gp)
                    Dim ev As String
                    Select Case md
                        Case 0
                            ev = "GPIO_IRQ_LEVEL_LOW"
                        Case 1
                            ev = "GPIO_IRQ_EDGE_RISE | GPIO_IRQ_EDGE_FALL"
                        Case 3
                            ev = "GPIO_IRQ_EDGE_RISE"
                        Case Else
                            ev = "GPIO_IRQ_EDGE_FALL"
                    End Select
                    init &= CpRiga("gpio_init(" & n & "_PIN);")
                    init &= CpRiga("gpio_set_dir(" & n & "_PIN, GPIO_IN);")
                    init &= CpRiga(IIf(pu, "gpio_pull_up(", "gpio_disable_pulls(") & n & "_PIN);")
                    init &= CpRiga("gpio_set_irq_enabled_with_callback(" & n & "_PIN, " & ev & ", true, &ratio_gpio_irq);")
                    cpgFine &= CpRiga("if (gpio == " & n & "_PIN)") & CpRiga("{") & CpRiga("    " & n & "_interrupt();") & CpRiga("}")
                Case Else
                    sez = CpModello("int_hal")
                    sez = CpSostituisci(CpSostituisci(sez, "$G$", CpStmPorta(pad)), "$PIN$", CpStmPin(pad))
                    Dim modo As String
                    Select Case md
                        Case 3
                            modo = "GPIO_MODE_IT_RISING"
                        Case 2
                            modo = "GPIO_MODE_IT_FALLING"
                        Case Else
                            modo = "GPIO_MODE_IT_RISING_FALLING"
                    End Select
                    init &= CpArmGpioHal(pad, modo, IIf(pu, "GPIO_PULLUP", "GPIO_NOPULL"), "")
                    Dim irq As String = CpArmIrqExti(Val(Mid(pad, 3)))
                    If CpArmSegna("irq" & irq) Then
                        init &= CpRiga("HAL_NVIC_SetPriority(" & irq & "_IRQn, 2, 0);")
                        init &= CpRiga("HAL_NVIC_EnableIRQ(" & irq & "_IRQn);")
                    End If
                    cpgFine &= CpRiga("if (GPIO_Pin == " & n & "_PIN)") & CpRiga("{") & CpRiga("    " & n & "_interrupt();") & CpRiga("}")
            End Select
        Case CPT_UART
            Dim ist As String = cpB(i).opz(3)
            Dim uso As Long = Val(cpB(i).opz(2))
            Dim baud As Long = Val(cpB(i).opz(1))
            Dim ptx As String = cpB(i).pad(0)
            Dim prx As String = cpB(i).pad(1)
            Select Case fw
                Case "ard"
                    Dim ser As String
                    If cpFam = "stm32" Then
                        ser = n & "_hw"
                        sez = "#if defined(STM32_CORE_VERSION_MAJOR) && (STM32_CORE_VERSION_MAJOR >= 3)" & Chr(10) & "static Uart " & ser & "(" & prx & ", " & ptx & ");" & Chr(10) & _
                              "#else" & Chr(10) & "static HardwareSerial " & ser & "(" & prx & ", " & ptx & ");" & Chr(10) & "#endif" & Chr(10) & Chr(10)
                    Else
                        ser = CpArmOggettoArd(CPT_UART, ist)
                        If ptx <> "" Then
                            init &= CpRiga(ser & ".setTX(" & CpArmPinArd(ptx) & ");")
                        End If
                        If prx <> "" Then
                            init &= CpRiga(ser & ".setRX(" & CpArmPinArd(prx) & ");")
                        ElseIf cpFam = "rp" Then
                            init &= CpRiga(ser & ".setRX(UART_PIN_NOT_DEFINED);")
                        End If
                    End If
                    sez &= CpSostituisci(CpModello("uart_ard"), "$SER$", ser)
                    init &= CpRiga(n & "_seriale.begin(" & CpN(baud) & "UL);")
                Case "sdk"
                    Dim u As String = "uart" & CpArmIstNum(ist)
                    sez = CpSostituisci(CpModello("uart_sdk"), "$U$", u)
                    init &= CpRiga("uart_init(" & u & ", " & CpN(baud) & "U);")
                    If ptx <> "" Then
                        init &= CpRiga("gpio_set_function(" & Mid(ptx, 3) & ", GPIO_FUNC_UART);")
                    End If
                    If prx <> "" Then
                        init &= CpRiga("gpio_set_function(" & Mid(prx, 3) & ", GPIO_FUNC_UART);")
                    End If
                Case Else
                    sez = CpModello("uart_hal")
                    Dim h As String = n & "_uart"
                    init &= CpRiga("__HAL_RCC_" & ist & "_CLK_ENABLE();")
                    If ptx <> "" Then
                        Dim af As String = CpArmAf(CpArmTokenHw(ptx, ist, "TX"))
                        init &= CpArmRemap(af)
                        init &= CpArmGpioHal(ptx, "GPIO_MODE_AF_PP", "GPIO_PULLUP", af)
                    End If
                    If prx <> "" Then
                        Dim af As String = CpArmAf(CpArmTokenHw(prx, ist, "RX"))
                        init &= CpArmRemap(af)
                        init &= CpArmGpioHal(prx, IIf(cpSerie = "F1", "GPIO_MODE_INPUT", "GPIO_MODE_AF_PP"), "GPIO_PULLUP", af)
                    End If
                    init &= CpRiga(h & ".Instance = " & ist & ";")
                    init &= CpRiga(h & ".Init.BaudRate = " & CpN(baud) & "U;")
                    init &= CpRiga(h & ".Init.WordLength = UART_WORDLENGTH_8B;")
                    init &= CpRiga(h & ".Init.StopBits = UART_STOPBITS_1;")
                    init &= CpRiga(h & ".Init.Parity = UART_PARITY_NONE;")
                    init &= CpRiga(h & ".Init.Mode = " & IIf(uso = 1, "UART_MODE_TX", IIf(uso = 2, "UART_MODE_RX", "UART_MODE_TX_RX")) & ";")
                    init &= CpRiga(h & ".Init.HwFlowCtl = UART_HWCONTROL_NONE;")
                    If Left(ist, 6) <> "LPUART" Then
                        init &= CpRiga(h & ".Init.OverSampling = UART_OVERSAMPLING_16;")
                    End If
                    init &= CpRiga("HAL_UART_Init(&" & h & ");")
            End Select
        Case CPT_SPI
            Dim ist As String = cpB(i).opz(3)
            Dim hz As Long = Val(cpB(i).opz(0))
            Dim modo As Long = Val(cpB(i).opz(1)) And 3
            Dim lsb As Boolean = CBool(Val(cpB(i).opz(2)) = 1)
            Dim pmo As String = cpB(i).pad(0)
            Dim pmi As String = cpB(i).pad(1)
            Dim psk As String = cpB(i).pad(2)
            Select Case fw
                Case "ard"
                    Dim o As String
                    Dim ogg As String = ""
                    If cpFam = "stm32" Then
                        o = n & "_hw"
                        ogg = "static SPIClass " & o & "(" & pmo & ", " & pmi & ", " & psk & ");" & Chr(10) & Chr(10)
                    Else
                        o = CpArmOggettoArd(CPT_SPI, ist)
                        If cpFam = "rp" Then
                            init &= CpRiga(o & ".setTX(" & CpArmPinArd(pmo) & ");")
                            init &= CpRiga(o & ".setRX(" & CpArmPinArd(pmi) & ");")
                            init &= CpRiga(o & ".setSCK(" & CpArmPinArd(psk) & ");")
                        Else
                            init &= CpRiga(o & ".setMOSI(" & CpArmPinArd(pmo) & ");")
                            init &= CpRiga(o & ".setMISO(" & CpArmPinArd(pmi) & ");")
                            init &= CpRiga(o & ".setSCK(" & CpArmPinArd(psk) & ");")
                        End If
                    End If
                    sez = CpModello("spi_arm_ard")
                    sez = CpSostituisci(sez, "$OGG$", ogg)
                    sez = CpSostituisci(sez, "$S$", o)
                    sez = CpSostituisci(sez, "$HZ$", CpN(hz))
                    sez = CpSostituisci(sez, "$ORD$", IIf(lsb, "LSBFIRST", "MSBFIRST"))
                    sez = CpSostituisci(sez, "$MODO$", "SPI_MODE" & CpN(modo))
                    init &= CpRiga(o & ".begin();")
                Case "sdk"
                    CpArmLib("hardware_spi", "hardware/spi.h")
                    Dim sp As String = "spi" & CpArmIstNum(ist)
                    sez = CpSostituisci(CpModello("spi_sdk"), "$S$", sp)
                    init &= CpRiga("spi_init(" & sp & ", " & CpN(hz) & "U);")
                    init &= CpRiga("spi_set_format(" & sp & ", 8, " & IIf((modo And 2) <> 0, "SPI_CPOL_1", "SPI_CPOL_0") & ", " & IIf((modo And 1) <> 0, "SPI_CPHA_1", "SPI_CPHA_0") & ", SPI_MSB_FIRST);")
                    For r As Long = 0 To 2
                        If cpB(i).pad(r) <> "" Then
                            init &= CpRiga("gpio_set_function(" & Mid(cpB(i).pad(r), 3) & ", GPIO_FUNC_SPI);")
                        End If
                    Next
                Case Else
                    sez = CpModello("spi_hal")
                    Dim h As String = n & "_spi"
                    CpArmSegna("spiaiuto")
                    init &= CpRiga("__HAL_RCC_" & ist & "_CLK_ENABLE();")
                    For r As Long = 0 To 2
                        Dim p As String = cpB(i).pad(r)
                        If p <> "" Then
                            Dim af As String = CpArmAf(CpArmTokenHw(p, ist, CpArmRuoloHw(CPT_SPI, r)))
                            init &= CpArmRemap(af)
                            init &= CpArmGpioHal(p, IIf(r = 1 AndAlso cpSerie = "F1", "GPIO_MODE_INPUT", "GPIO_MODE_AF_PP"), "GPIO_NOPULL", af)
                        End If
                    Next
                    Dim ck As String
                    If cpSerie = "H7" Then
                        Dim nu As Long = Val(CpArmIstNum(ist))
                        ck = "HAL_RCCEx_GetPeriphCLKFreq(" & IIf(nu <= 3, "RCC_PERIPHCLK_SPI123", IIf(nu <= 5, "RCC_PERIPHCLK_SPI45", "RCC_PERIPHCLK_SPI6")) & ")"
                    Else
                        CpArmSegna("clock")
                        ck = "ratio_clock_apb(" & IIf(CpArmApb2(ist), "1U", "0U") & ")"
                    End If
                    init &= CpRiga(h & ".Instance = " & ist & ";")
                    init &= CpRiga(h & ".Init.Mode = SPI_MODE_MASTER;")
                    init &= CpRiga(h & ".Init.Direction = SPI_DIRECTION_2LINES;")
                    init &= CpRiga(h & ".Init.DataSize = SPI_DATASIZE_8BIT;")
                    init &= CpRiga(h & ".Init.CLKPolarity = " & IIf((modo And 2) <> 0, "SPI_POLARITY_HIGH", "SPI_POLARITY_LOW") & ";")
                    init &= CpRiga(h & ".Init.CLKPhase = " & IIf((modo And 1) <> 0, "SPI_PHASE_2EDGE", "SPI_PHASE_1EDGE") & ";")
                    init &= CpRiga(h & ".Init.NSS = SPI_NSS_SOFT;")
                    init &= CpRiga(h & ".Init.BaudRatePrescaler = ratio_spi_divisore(" & ck & ", " & CpN(hz) & "U);")
                    init &= CpRiga(h & ".Init.FirstBit = " & IIf(lsb, "SPI_FIRSTBIT_LSB", "SPI_FIRSTBIT_MSB") & ";")
                    init &= CpRiga(h & ".Init.TIMode = SPI_TIMODE_DISABLE;")
                    init &= CpRiga(h & ".Init.CRCCalculation = SPI_CRCCALCULATION_DISABLE;")
                    init &= CpRiga(h & ".Init.CRCPolynomial = 7;")
                    init &= CpRiga("HAL_SPI_Init(&" & h & ");")
            End Select
        Case CPT_I2C
            Dim ist As String = cpB(i).opz(3)
            Dim fr As Long = IIf(Val(cpB(i).opz(0)) = 1, 400000, 100000)
            Dim psda As String = cpB(i).pad(0)
            Dim pscl As String = cpB(i).pad(1)
            Select Case fw
                Case "ard"
                    Dim o As String
                    Dim ogg As String = ""
                    If cpFam = "stm32" Then
                        o = n & "_hw"
                        ogg = "static TwoWire " & o & "(" & psda & ", " & pscl & ");" & Chr(10) & Chr(10)
                    Else
                        o = CpArmOggettoArd(CPT_I2C, ist)
                        init &= CpRiga(o & ".setSDA(" & CpArmPinArd(psda) & ");")
                        init &= CpRiga(o & ".setSCL(" & CpArmPinArd(pscl) & ");")
                    End If
                    sez = CpModello("i2c_arm_ard")
                    sez = CpSostituisci(sez, "$OGG$", ogg)
                    sez = CpSostituisci(sez, "$W$", o)
                    init &= CpRiga(o & ".begin();")
                    init &= CpRiga(o & ".setClock(" & CpN(fr) & "UL);")
                Case "sdk"
                    CpArmLib("hardware_i2c", "hardware/i2c.h")
                    Dim ic As String = "i2c" & CpArmIstNum(ist)
                    sez = CpSostituisci(CpModello("i2c_sdk"), "$I$", ic)
                    init &= CpRiga("i2c_init(" & ic & ", " & CpN(fr) & "U);")
                    init &= CpRiga("gpio_set_function(" & Mid(psda, 3) & ", GPIO_FUNC_I2C);")
                    init &= CpRiga("gpio_set_function(" & Mid(pscl, 3) & ", GPIO_FUNC_I2C);")
                Case Else
                    sez = CpModello("i2c_hal")
                    Dim h As String = n & "_i2c"
                    init &= CpRiga("__HAL_RCC_" & ist & "_CLK_ENABLE();")
                    For r As Long = 0 To 1
                        Dim p As String = cpB(i).pad(r)
                        If p <> "" Then
                            Dim af As String = CpArmAf(CpArmTokenHw(p, ist, CpArmRuoloHw(CPT_I2C, r)))
                            init &= CpArmRemap(af)
                            init &= CpArmGpioHal(p, "GPIO_MODE_AF_OD", "GPIO_NOPULL", af)
                        End If
                    Next
                    init &= CpRiga(h & ".Instance = " & ist & ";")
                    If CpArmI2cV1() Then
                        init &= CpRiga(h & ".Init.ClockSpeed = " & CpN(fr) & "U;")
                        init &= CpRiga(h & ".Init.DutyCycle = I2C_DUTYCYCLE_2;")
                    Else
                        CpArmSegna("i2caiuto")
                        Dim ck As String
                        If (cpSerie = "F0" OrElse cpSerie = "F3") AndAlso ist = "I2C1" Then
                            ck = "8000000U"
                        Else
                            CpArmSegna("clock")
                            ck = "ratio_clock_apb(0U)"
                        End If
                        init &= CpRiga(h & ".Init.Timing = ratio_i2c_timing(" & ck & ", " & CpN(fr) & "U);")
                    End If
                    init &= CpRiga(h & ".Init.OwnAddress1 = 0;")
                    init &= CpRiga(h & ".Init.AddressingMode = I2C_ADDRESSINGMODE_7BIT;")
                    init &= CpRiga(h & ".Init.DualAddressMode = I2C_DUALADDRESS_DISABLE;")
                    init &= CpRiga(h & ".Init.GeneralCallMode = I2C_GENERALCALL_DISABLE;")
                    init &= CpRiga(h & ".Init.NoStretchMode = I2C_NOSTRETCH_DISABLE;")
                    init &= CpRiga("HAL_I2C_Init(&" & h & ");")
            End Select
    End Select
    Return sez
End Function

Function CpArmTesta(ByVal conSoft As Boolean) As String
    Dim fw As String = CpArmFw()
    Dim s As String
    Select Case fw
        Case "ard"
            s = CpModello("testa_arm_ard")
            If cpFam = "rp" AndAlso conSoft Then
                s &= "#include ""hardware/gpio.h""" & Chr(10) & "#include ""hardware/sync.h""" & Chr(10) & Chr(10)
            End If
        Case "sdk"
            s = CpSostituisci(CpModello("testa_sdk"), "$INCLUDE$", cpgInclude)
        Case Else
            s = CpSostituisci(CpModello("testa_hal"), "$HAL$", "stm32" & LCase(cpSerie) & "xx_hal.h")
    End Select
    Dim a As String
    If conSoft Then
        a &= CpModello("aiuto_irq")
        Select Case cpFam
            Case "rp"
                a &= CpModello("aiuto_tempo_rp")
            Case "teensy"
                a &= CpModello("aiuto_tempo_teensy")
            Case Else
                a &= CpModello("aiuto_tempo_stm")
        End Select
    End If
    If InStr(cpgFatto, ",pin,") > 0 Then
        Select Case cpFam
            Case "rp"
                a &= CpModello("aiuto_pin_rp")
            Case "teensy"
                a &= CpModello("aiuto_pin_teensy")
            Case Else
                a &= CpModello(IIf(cpSerie = "F1", "aiuto_pin_stm_f1", "aiuto_pin_stm"))
        End Select
    End If
    If fw = "hal" Then
        If InStr(cpgFatto, ",gpio,") > 0 Then
            a &= CpSostituisci(CpModello("aiuto_gpio_hal"), "$AF$", IIf(cpSerie = "F1", "    (void)af;" & Chr(10), "    g.Alternate = af;" & Chr(10)))
        End If
        If InStr(cpgFatto, ",analogico,") > 0 Then
            a &= "#if defined(GPIO_MODE_ANALOG_ADC_CONTROL)" & Chr(10) & "#define RATIO_GPIO_ANALOGICO GPIO_MODE_ANALOG_ADC_CONTROL" & Chr(10) & _
                 "#else" & Chr(10) & "#define RATIO_GPIO_ANALOGICO GPIO_MODE_ANALOG" & Chr(10) & "#endif" & Chr(10) & Chr(10)
        End If
        If InStr(cpgFatto, ",clock,") > 0 Then
            Dim apb As String
            Select Case cpSerie
                Case "F0", "G0", "C0", "U0"
                    apb = CpRiga("(void)apb2;") & CpRiga("return HAL_RCC_GetPCLK1Freq();")
                Case Else
                    apb = CpRiga("return apb2 ? HAL_RCC_GetPCLK2Freq() : HAL_RCC_GetPCLK1Freq();")
            End Select
            a &= CpSostituisci(CpModello("aiuto_clock_hal"), "$APB$", apb)
        End If
        If InStr(cpgFatto, ",spiaiuto,") > 0 Then
            a &= CpModello("aiuto_spi_hal")
        End If
        If InStr(cpgFatto, ",i2caiuto,") > 0 Then
            a &= CpModello("aiuto_i2c_hal")
        End If
    End If
    Return s & a & cpgAiuti
End Function

Function CpArmChiusura() As String
    Dim fw As String = CpArmFw()
    If cpgFine = "" Then
        Return ""
    End If
    Dim s As String
    If fw = "sdk" Then
        s = "static void ratio_gpio_irq(uint gpio, uint32_t eventi)" & Chr(10) & "{" & Chr(10) & CpRiga("(void)eventi;") & cpgFine & "}" & Chr(10) & Chr(10)
        Return s
    End If
    If fw <> "hal" Then
        Return ""
    End If
    Dim gruppi As String = ","
    For i As Long = 0 To cpBN - 1
        If cpB(i).tipo = CPT_INT AndAlso cpB(i).pad(0) <> "" Then
            Dim irq As String = CpArmIrqExti(Val(Mid(cpB(i).pad(0), 3)))
            If InStr(gruppi, "," & irq & ",") = 0 Then
                gruppi &= irq & ","
            End If
        End If
    Next
    Dim g() As String
    Dim ng As Long = CpCampi(Mid(gruppi, 2, Len(gruppi) - 2), ",", g())
    For k As Long = 0 To ng - 1
        If g(k) = "" Then
            Continue For
        End If
        s &= "void " & g(k) & "_IRQHandler(void)" & Chr(10) & "{" & Chr(10)
        For i As Long = 0 To cpBN - 1
            If cpB(i).tipo = CPT_INT AndAlso cpB(i).pad(0) <> "" Then
                If CpArmIrqExti(Val(Mid(cpB(i).pad(0), 3))) = g(k) Then
                    s &= CpRiga("HAL_GPIO_EXTI_IRQHandler(" & cpB(i).nome & "_PIN);")
                End If
            End If
        Next
        s &= "}" & Chr(10) & Chr(10)
    Next
    If CpArmEstiCallback() Then
        s &= "void HAL_GPIO_EXTI_Rising_Callback(uint16_t GPIO_Pin)" & Chr(10) & "{" & Chr(10) & cpgFine & "}" & Chr(10) & Chr(10)
        s &= "void HAL_GPIO_EXTI_Falling_Callback(uint16_t GPIO_Pin)" & Chr(10) & "{" & Chr(10) & cpgFine & "}" & Chr(10) & Chr(10)
    Else
        s &= "void HAL_GPIO_EXTI_Callback(uint16_t GPIO_Pin)" & Chr(10) & "{" & Chr(10) & cpgFine & "}" & Chr(10) & Chr(10)
    End If
    Return s
End Function

Function CpArmAdattaSoft(ByRef corpo As String) As String
    Dim s As String = corpo
    s = CpSostituisci(s, "uint8_t sreg = SREG;", "uint32_t sreg = ratio_irq_stato();")
    s = CpSostituisci(s, "SREG = sreg;", "ratio_irq_ripristina(sreg);")
    s = CpSostituisci(s, "ratio_cicli();", Chr(1))
    s = CpSostituisci(s, "cli();", "ratio_irq_spegni();")
    s = CpSostituisci(s, Chr(1), "ratio_cicli();")
    s = CpSostituisci(s, "_delay_us(", "ratio_ritardo_us(")
    Return s
End Function

Function CpArmJtag() As String
    If cpFam <> "stm32" OrElse cpSerie <> "F1" Then
        Return ""
    End If
    For i As Long = 0 To cpBN - 1
        For r As Long = 0 To CP_RUOLI - 1
            Dim p As String = cpB(i).pad(r)
            If p = "PA15" OrElse p = "PB3" OrElse p = "PB4" Then
                Dim s As String
                If CpArmSegna("afio") Then
                    s &= CpRiga("__HAL_RCC_AFIO_CLK_ENABLE();")
                End If
                Return s & CpRiga("__HAL_AFIO_REMAP_SWJ_NOJTAG();")
            End If
        Next
    Next
    Return ""
End Function

Sub CpArmAzzera()
    cpgClk = ""
    cpgFatto = ","
    cpgAiuti = ""
    cpgFine = ""
    cpgLib = ""
    cpgInclude = ""
End Sub

Function CpMpyPin(ByRef pad As String) As String
    Select Case cpFam
        Case "rp"
            Return "Pin(" & Mid(pad, 3)
        Case "teensy"
            Return "Pin(""D" & Mid(pad, 2) & """"
    End Select
    Return "Pin(""" & pad & """"
End Function

Function CpMpyId(ByRef ist As String) As String
    Dim n As String = CpArmIstNum(ist)
    If n = "" Then
        Return "0"
    End If
    Return n
End Function

Function CpGeneraMpy() As String
    Dim s As String = "# pin_config.py - " & TX("cp.generato", "generato dal Configuratore pin e periferiche di Ratio: non modificarlo a mano") & Chr(10)
    s &= "# " & TX("cp.mpy_uso", "Nel programma:  from pin_config import *") & Chr(10) & Chr(10)
    Dim corpo As String = ""
    Dim usaPyb As Boolean = False
    Dim importati As String = ",Pin,"
    For i As Long = 0 To cpBN - 1
        Dim n As String = cpB(i).nome
        Dim t As Long = cpB(i).tipo
        Dim pad As String = cpB(i).pad(0)
        Select Case t
            Case CPT_IN, CPT_INPU
                If pad <> "" Then
                    corpo &= n & " = " & CpMpyPin(pad) & ", Pin.IN" & IIf(t = CPT_INPU, ", Pin.PULL_UP", "") & ")" & Chr(10)
                End If
            Case CPT_OUT
                If pad <> "" Then
                    corpo &= n & " = " & CpMpyPin(pad) & ", Pin.OUT, value=" & IIf(Val(cpB(i).opz(0)) = 1, "1", "0") & ")" & Chr(10)
                End If
            Case CPT_ADC
                If pad <> "" Then
                    If InStr(importati, ",ADC,") = 0 Then importati &= "ADC,"
                    corpo &= n & " = ADC(" & CpMpyPin(pad) & "))" & Chr(10)
                End If
            Case CPT_PWM
                If pad <> "" Then
                    Dim fr As Long = Val(cpB(i).opz(0))
                    Dim duty As Double = Val(cpB(i).opz(1))
                    If cpFam = "stm32" Then
                        Dim tok As String = cpB(i).opz(3)
                        If InStr(tok, "TIM") = 0 Then
                            tok = CpArmToken(pad, "PWM")
                        End If
                        Dim kt As Long = InStr(tok, "TIM")
                        Dim kc As Long = InStr(tok, "_CH")
                        If kt > 0 AndAlso kc > kt Then
                            usaPyb = True
                            Dim tim As String = Mid(tok, kt + 3, kc - kt - 3)
                            Dim ch As String = CpArmIstNum(Left(Mid(tok, kc + 3), IIf(InStr(Mid(tok, kc + 3), "@") > 0, InStr(Mid(tok, kc + 3), "@") - 1, 3)))
                            corpo &= n & "_timer = pyb.Timer(" & tim & ", freq=" & CpN(fr) & ")" & Chr(10)
                            corpo &= n & " = " & n & "_timer.channel(" & ch & ", pyb.Timer.PWM, pin=" & CpMpyPin(pad) & "), pulse_width_percent=" & LTrim(Str(duty)) & ")" & Chr(10)
                        End If
                    Else
                        If InStr(importati, ",PWM,") = 0 Then importati &= "PWM,"
                        corpo &= n & " = PWM(" & CpMpyPin(pad) & "), freq=" & CpN(fr) & ", duty_u16=" & CpN(CLng(duty * 65535 / 100)) & ")" & Chr(10)
                    End If
                End If
            Case CPT_INT
                If pad <> "" Then
                    Dim md As Long = Val(cpB(i).opz(0))
                    Dim ev As String
                    Select Case md
                        Case 1
                            ev = "Pin.IRQ_RISING | Pin.IRQ_FALLING"
                        Case 3
                            ev = "Pin.IRQ_RISING"
                        Case Else
                            ev = "Pin.IRQ_FALLING"
                    End Select
                    corpo &= n & " = " & CpMpyPin(pad) & ", Pin.IN" & IIf(Val(cpB(i).opz(1)) = 1, ", Pin.PULL_UP", "") & ")" & Chr(10)
                    corpo &= Chr(10) & "def " & n & "_interrupt(pin):" & Chr(10) & "    pass" & Chr(10) & Chr(10)
                    corpo &= n & ".irq(trigger=" & ev & ", handler=" & n & "_interrupt)" & Chr(10)
                End If
            Case CPT_UART
                If InStr(importati, ",UART,") = 0 Then importati &= "UART,"
                Dim baud As Long = Val(cpB(i).opz(1))
                Dim id As String = CpMpyId(cpB(i).opz(3))
                If cpFam = "rp" Then
                    corpo &= n & " = UART(" & id & ", baudrate=" & CpN(baud) & IIf(cpB(i).pad(0) <> "", ", tx=" & CpMpyPin(cpB(i).pad(0)) & ")", "") & IIf(cpB(i).pad(1) <> "", ", rx=" & CpMpyPin(cpB(i).pad(1)) & ")", "") & ")" & Chr(10)
                Else
                    corpo &= "# " & cpB(i).opz(3) & ": TX " & cpB(i).pad(0) & ", RX " & cpB(i).pad(1) & " (" & TX("cp.mpy_pin_fissi", "pin fissati dal firmware della scheda") & ")" & Chr(10)
                    corpo &= n & " = UART(" & id & ", " & CpN(baud) & ")" & Chr(10)
                End If
            Case CPT_SPI
                If InStr(importati, ",SPI,") = 0 Then importati &= "SPI,"
                Dim hz As Long = Val(cpB(i).opz(0))
                Dim modo As Long = Val(cpB(i).opz(1)) And 3
                Dim lsb As Boolean = CBool(Val(cpB(i).opz(2)) = 1)
                Dim id As String = CpMpyId(cpB(i).opz(3))
                Dim parametri As String = "baudrate=" & CpN(hz) & ", polarity=" & IIf(modo >= 2, "1", "0") & ", phase=" & IIf((modo And 1) = 1, "1", "0") & IIf(lsb, ", firstbit=SPI.LSB", "")
                If cpFam = "rp" Then
                    corpo &= n & " = SPI(" & id & ", " & parametri & ", sck=" & CpMpyPin(cpB(i).pad(2)) & "), mosi=" & CpMpyPin(cpB(i).pad(0)) & ")" & IIf(cpB(i).pad(1) <> "", ", miso=" & CpMpyPin(cpB(i).pad(1)) & ")", "") & ")" & Chr(10)
                Else
                    corpo &= "# " & cpB(i).opz(3) & ": MOSI " & cpB(i).pad(0) & ", MISO " & cpB(i).pad(1) & ", SCK " & cpB(i).pad(2) & " (" & TX("cp.mpy_pin_fissi", "pin fissati dal firmware della scheda") & ")" & Chr(10)
                    corpo &= n & " = SPI(" & id & ", " & parametri & ")" & Chr(10)
                End If
            Case CPT_I2C
                If InStr(importati, ",I2C,") = 0 Then importati &= "I2C,"
                Dim fr As Long = IIf(Val(cpB(i).opz(0)) = 1, 400000, 100000)
                Dim id As String = CpMpyId(cpB(i).opz(3))
                If cpFam = "rp" Then
                    corpo &= n & " = I2C(" & id & ", sda=" & CpMpyPin(cpB(i).pad(0)) & "), scl=" & CpMpyPin(cpB(i).pad(1)) & "), freq=" & CpN(fr) & ")" & Chr(10)
                Else
                    corpo &= "# " & cpB(i).opz(3) & ": SDA " & cpB(i).pad(0) & ", SCL " & cpB(i).pad(1) & " (" & TX("cp.mpy_pin_fissi", "pin fissati dal firmware della scheda") & ")" & Chr(10)
                    corpo &= n & " = I2C(" & id & ", freq=" & CpN(fr) & ")" & Chr(10)
                End If
            Case CPT_SSPI
                If InStr(importati, ",SoftSPI,") = 0 Then importati &= "SoftSPI,"
                corpo &= n & " = SoftSPI(baudrate=" & CpN(Val(cpB(i).opz(0))) & ", sck=" & CpMpyPin(cpB(i).pad(2)) & "), mosi=" & CpMpyPin(cpB(i).pad(0)) & "), miso=" & CpMpyPin(cpB(i).pad(1)) & "))" & Chr(10)
            Case CPT_SI2C
                If InStr(importati, ",SoftI2C,") = 0 Then importati &= "SoftI2C,"
                corpo &= n & " = SoftI2C(sda=" & CpMpyPin(cpB(i).pad(0)) & "), scl=" & CpMpyPin(cpB(i).pad(1)) & "), freq=100000)" & Chr(10)
            Case Else
                corpo &= "# " & n & ": " & TX("cp.mpy_non_gestito", "questo tipo di periferica non ha un equivalente diretto in MicroPython") & Chr(10)
        End Select
    Next
    Dim nomi As String = Mid(importati, 2, Len(importati) - 2)
    s &= "from machine import " & CpSostituisci(nomi, ",", ", ") & Chr(10)
    If usaPyb Then
        s &= "import pyb" & Chr(10)
    End If
    s &= Chr(10) & corpo
    Return s
End Function
