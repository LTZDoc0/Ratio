
Dim Shared dbgStato As Long
Dim Shared dbgToken As Long
Dim Shared dbgScopoTok(0 To 511) As Long
Dim Shared dbgScopo(0 To 511) As String
Dim Shared dbgIndirizzo As String
Dim Shared dbgSaltaCarica As Boolean
Dim Shared dbgForzaHw As Boolean
Dim Shared dbgTempoCarica As Double

Dim Shared dbgBpFile() As String
Dim Shared dbgBpRiga() As Long
Dim Shared dbgBpNum() As Long
Dim Shared dbgBpN As Long
Dim Shared dbgCoda() As String
Dim Shared dbgCodaN As Long
Dim Shared dbgRiprendi As Boolean

Dim Shared dbgVarNome() As String
Dim Shared dbgVarValore() As String
Dim Shared dbgVarTipo() As String
Dim Shared dbgVarN As Long
Dim Shared dbgFrFunz() As String
Dim Shared dbgFrFile() As String
Dim Shared dbgFrRiga() As Long
Dim Shared dbgFrInd() As String
Dim Shared dbgFrN As Long
Dim Shared dbgFrSel As Long
Dim Shared dbgWExpr() As String
Dim Shared dbgWVal() As String
Dim Shared dbgWN As Long
Dim Shared dbgRegNome() As String
Dim Shared dbgRegNum() As Long
Dim Shared dbgRegVal() As String
Dim Shared dbgRegN As Long
Dim Shared dbgRegTutti() As String
Dim Shared dbgRegTuttiN As Long
Dim Shared dbgEventi(0 To 6) As String
Dim Shared dbgMotivo As String
Dim Shared dbgPcFile As String
Dim Shared dbgPcRiga As Long
Dim Shared dbgPcFunz As String
Dim Shared dbgPcInd As String
Dim Shared dbgRaw As String
Dim Shared dbgUltimoErrore As String

Const DBG_INATTIVO = 0
Const DBG_COMPILA = 1
Const DBG_OPENOCD = 2
Const DBG_COLLEGA = 3
Const DBG_FERMO = 4
Const DBG_CORRE = 5

Sub DbgEvento(ByRef t As String)
    For k As Long = 0 To 5
        dbgEventi(k) = dbgEventi(k + 1)
    Next
    dbgEventi(6) = Left(Time, 8) & "  " & t
    DbgHostAggiorna()
End Sub

Sub DbgRegistraRaw(ByRef t As String)
    dbgRaw &= t & Chr(13, 10)
    If Len(dbgRaw) > 400000 Then
        dbgRaw = Mid(dbgRaw, Len(dbgRaw) - 300000)
    End If
End Sub

Function MiFineValore(ByRef t As String, ByVal i As Long) As Long
    Dim n As Long = Len(t)
    If i > n Then
        Return i
    End If
    Dim c As String = Mid(t, i, 1)
    If c = """" Then
        Dim k As Long = i + 1
        Do While k <= n
            Dim d As String = Mid(t, k, 1)
            If d = "\" Then
                k += 2
            ElseIf d = """" Then
                Return k + 1
            Else
                k += 1
            End If
        Loop
        Return n + 1
    End If
    If c = "{" OrElse c = "[" Then
        Dim livello As Long = 0
        Dim k As Long = i
        Do While k <= n
            Dim d As String = Mid(t, k, 1)
            If d = """" Then
                k = MiFineValore(t, k)
                Continue Do
            End If
            If d = "{" OrElse d = "[" Then
                livello += 1
            ElseIf d = "}" OrElse d = "]" Then
                livello -= 1
                If livello = 0 Then
                    Return k + 1
                End If
            End If
            k += 1
        Loop
        Return n + 1
    End If
    Dim k As Long = i
    Do While k <= n AndAlso Mid(t, k, 1) <> ","
        k += 1
    Loop
    Return k
End Function

Function MiValore(ByRef t As String, ByRef chiave As String) As String
    Dim n As Long = Len(t)
    Dim i As Long = 1
    If Left(t, 1) = "{" OrElse Left(t, 1) = "[" Then
        i = 2
    End If
    Do While i <= n
        Dim k As Long = i
        Do While k <= n AndAlso Mid(t, k, 1) <> "=" AndAlso Mid(t, k, 1) <> "," AndAlso Mid(t, k, 1) <> "{" AndAlso Mid(t, k, 1) <> """"
            k += 1
        Loop
        If k > n Then
            Exit Do
        End If
        If Mid(t, k, 1) = "=" Then
            Dim nome As String = Mid(t, i, k - i)
            Dim fine As Long = MiFineValore(t, k + 1)
            If nome = chiave Then
                Return Mid(t, k + 1, fine - k - 1)
            End If
            i = fine + 1
        Else
            Dim fine As Long = MiFineValore(t, k)
            i = fine + 1
        End If
    Loop
    Return ""
End Function

Function MiStringa(ByRef r As String) As String
    If Left(r, 1) <> """" Then
        Return r
    End If
    Dim s As String = ""
    Dim n As Long = Len(r) - 1
    Dim k As Long = 2
    Do While k <= n
        Dim c As String = Mid(r, k, 1)
        If c = "\" AndAlso k < n Then
            Dim d As String = Mid(r, k + 1, 1)
            Select Case d
                Case "n"
                    s &= Chr(10)
                    k += 2
                Case "t"
                    s &= Chr(9)
                    k += 2
                Case "r"
                    k += 2
                Case "0", "1", "2", "3"
                    s &= Chr(ValInt("&O" & Mid(r, k + 1, 3)))
                    k += 4
                Case Else
                    s &= d
                    k += 2
            End Select
        Else
            s &= c
            k += 1
        End If
    Loop
    Return s
End Function

Function MiCampo(ByRef t As String, ByRef chiave As String) As String
    Return MiStringa(MiValore(t, chiave))
End Function

Function MiLista(ByRef r As String, el() As String) As Long
    Dim n As Long = 0
    If Len(r) < 2 Then
        Return 0
    End If
    Dim t As String = Mid(r, 2, Len(r) - 2)
    Dim i As Long = 1
    Dim lt As Long = Len(t)
    Do While i <= lt
        Dim inizio As Long = i
        Dim k As Long = i
        If Mid(t, k, 1) <> "{" AndAlso Mid(t, k, 1) <> "[" AndAlso Mid(t, k, 1) <> """" Then
            Do While k <= lt AndAlso Mid(t, k, 1) <> "=" AndAlso Mid(t, k, 1) <> ","
                k += 1
            Loop
            If k <= lt AndAlso Mid(t, k, 1) = "=" Then
                inizio = k + 1
            Else
                inizio = i
            End If
        End If
        Dim fine As Long = MiFineValore(t, inizio)
        ReDim Preserve el(0 To n)
        el(n) = Mid(t, inizio, fine - inizio)
        n += 1
        i = fine + 1
    Loop
    Return n
End Function

Function MiQuota(ByRef s As String) As String
    Dim r As String = """"
    For k As Long = 1 To Len(s)
        Dim c As String = Mid(s, k, 1)
        If c = """" OrElse c = "\" Then
            r &= "\"
        End If
        r &= c
    Next
    Return r & """"
End Function

Sub DbgCmd(ByRef c As String, ByRef scopo As String)
    dbgToken += 1
    Dim k As Long = dbgToken Mod 512
    dbgScopoTok(k) = dbgToken
    dbgScopo(k) = scopo
    DbgRegistraRaw("-> " & dbgToken & c)
    DbgHostInvia(dbgToken & c)
End Sub

Function DbgScopoDi(ByVal tok As Long) As String
    Dim k As Long = tok Mod 512
    If dbgScopoTok(k) = tok Then
        Return dbgScopo(k)
    End If
    Return ""
End Function

Function DbgNomeFile(ByRef p As String) As String
    Dim q As String = p
    For k As Long = 1 To Len(q)
        If Mid(q, k, 1) = "\" Then
            Mid(q, k, 1) = "/"
        End If
    Next
    Dim k As Long = InStrRev(q, "/")
    Return Mid(q, k + 1)
End Function

Sub DbgInserisciBp(ByVal i As Long)
    DbgCmd("-break-insert -f " & IIf(dbgForzaHw, "-h ", "") & MiQuota(DbgNomeFile(dbgBpFile(i)) & ":" & dbgBpRiga(i)), "bp:" & i)
End Sub

Sub DbgSequenza()
    If dbgIndirizzo = "" Then
        dbgIndirizzo = "localhost:3333"
    End If
    dbgStato = DBG_COLLEGA
    dbgVarN = 0
    dbgFrN = 0
    dbgRegN = 0
    dbgRegTuttiN = 0
    dbgCodaN = 0
    dbgRiprendi = False
    For k As Long = 0 To dbgBpN - 1
        dbgBpNum(k) = 0
    Next
    DbgCmd("-gdb-set mi-async on", "i1")
End Sub

Sub DbgPasso(ByRef scopo As String, ByRef riga As String)
    Select Case scopo
        Case "i1"
            DbgEvento(TX("dbg.e_collega", "GDB collegato a OpenOCD su") & " " & dbgIndirizzo & "...")
            DbgCmd("-target-select extended-remote " & dbgIndirizzo, "i2")
        Case "i2"
            DbgCmd("-interpreter-exec console ""monitor reset halt""", "i3")
        Case "i3"
            If dbgSaltaCarica Then
                DbgPasso("i4", "")
                Exit Sub
            End If
            DbgEvento(TX("dbg.e_carico", "Scrivo il programma nella flash..."))
            dbgTempoCarica = Timer()
            DbgCmd("-target-download", "i4")
        Case "i4"
            If dbgSaltaCarica = False Then
                DbgEvento(TX("dbg.e_caricato", "Programma scritto nella flash in") & " " & LTrim(Str(CLng((Timer() - dbgTempoCarica) * 10) / 10)) & " s")
            End If
            DbgCmd("-interpreter-exec console ""monitor reset halt""", "i5")
        Case "i5"
            For k As Long = 0 To dbgBpN - 1
                DbgInserisciBp(k)
            Next
            DbgCmd("-break-insert -t " & IIf(dbgForzaHw, "-h ", "") & "main", "i6")
        Case "i6"
            DbgEvento(TX("dbg.e_main", "Avvio del programma: si ferma all'inizio di main()"))
            DbgCmd("-exec-continue", "cont")
    End Select
End Sub

Sub DbgChiediViste()
    DbgCmd("-stack-list-frames 0 7", "fr")
    DbgChiediVariabili()
End Sub

Sub DbgChiediVariabili()
    DbgCmd("-stack-list-variables --thread 1 --frame " & dbgFrSel & " --simple-values", "var")
    For k As Long = 0 To dbgWN - 1
        DbgCmd("-data-evaluate-expression --thread 1 --frame " & dbgFrSel & " " & MiQuota(dbgWExpr(k)), "w:" & k)
    Next
    If dbgRegTuttiN = 0 Then
        DbgCmd("-data-list-register-names", "regn")
    Else
        DbgChiediRegistri()
    End If
End Sub

Sub DbgChiediRegistri()
    If dbgRegN = 0 Then
        Exit Sub
    End If
    Dim c As String = "-data-list-register-values --skip-unavailable x"
    For k As Long = 0 To dbgRegN - 1
        c &= " " & dbgRegNum(k)
    Next
    DbgCmd(c, "reg")
End Sub

Sub DbgNomiRegistri(ByRef riga As String)
    Dim el() As String
    Dim n As Long = MiLista(MiValore(riga, "register-names"), el())
    Dim voluti As String = "|r0|r1|r2|r3|r4|r5|r6|r7|r8|r9|r10|r11|r12|sp|lr|pc|xpsr|msp|psp|primask|basepri|faultmask|control|"
    dbgRegTuttiN = n
    ReDim dbgRegTutti(0 To IIf(n > 0, n - 1, 0))
    dbgRegN = 0
    For k As Long = 0 To n - 1
        Dim nome As String = MiStringa(el(k))
        dbgRegTutti(k) = nome
        If nome <> "" AndAlso InStr(voluti, "|" & LCase(nome) & "|") > 0 AndAlso dbgRegN < 24 Then
            ReDim Preserve dbgRegNome(0 To dbgRegN)
            ReDim Preserve dbgRegNum(0 To dbgRegN)
            ReDim Preserve dbgRegVal(0 To dbgRegN)
            dbgRegNome(dbgRegN) = nome
            dbgRegNum(dbgRegN) = k
            dbgRegVal(dbgRegN) = ""
            dbgRegN += 1
        End If
    Next
    DbgChiediRegistri()
End Sub

Sub DbgValoriRegistri(ByRef riga As String)
    Dim el() As String
    Dim n As Long = MiLista(MiValore(riga, "register-values"), el())
    For k As Long = 0 To n - 1
        Dim num As Long = ValInt(MiCampo(el(k), "number"))
        For j As Long = 0 To dbgRegN - 1
            If dbgRegNum(j) = num Then
                dbgRegVal(j) = MiCampo(el(k), "value")
            End If
        Next
    Next
End Sub

Sub DbgFrame(ByRef riga As String)
    Dim el() As String
    Dim n As Long = MiLista(MiValore(riga, "stack"), el())
    dbgFrN = n
    If n > 0 Then
        ReDim dbgFrFunz(0 To n - 1)
        ReDim dbgFrFile(0 To n - 1)
        ReDim dbgFrRiga(0 To n - 1)
        ReDim dbgFrInd(0 To n - 1)
    End If
    For k As Long = 0 To n - 1
        dbgFrFunz(k) = MiCampo(el(k), "func")
        dbgFrFile(k) = MiCampo(el(k), "fullname")
        If dbgFrFile(k) = "" Then
            dbgFrFile(k) = MiCampo(el(k), "file")
        End If
        dbgFrRiga(k) = ValInt(MiCampo(el(k), "line"))
        dbgFrInd(k) = MiCampo(el(k), "addr")
    Next
End Sub

Sub DbgVariabili(ByRef riga As String)
    Dim el() As String
    Dim n As Long = MiLista(MiValore(riga, "variables"), el())
    dbgVarN = n
    If n > 0 Then
        ReDim dbgVarNome(0 To n - 1)
        ReDim dbgVarValore(0 To n - 1)
        ReDim dbgVarTipo(0 To n - 1)
    End If
    For k As Long = 0 To n - 1
        dbgVarNome(k) = MiCampo(el(k), "name")
        dbgVarTipo(k) = MiCampo(el(k), "type")
        Dim v As String = MiValore(el(k), "value")
        If v = "" Then
            dbgVarValore(k) = "{...}"
        Else
            dbgVarValore(k) = MiStringa(v)
        End If
        If MiCampo(el(k), "arg") = "1" Then
            dbgVarNome(k) = dbgVarNome(k) & " (" & TX("dbg.argomento", "argomento") & ")"
        End If
    Next
End Sub

Function DbgTrovaBp(ByRef f As String, ByVal riga As Long) As Long
    For k As Long = 0 To dbgBpN - 1
        If LCase(dbgBpFile(k)) = LCase(f) AndAlso dbgBpRiga(k) = riga Then
            Return k
        End If
    Next
    Return -1
End Function

Function DbgAggiungiBpLista(ByRef f As String, ByVal riga As Long) As Long
    ReDim Preserve dbgBpFile(0 To dbgBpN)
    ReDim Preserve dbgBpRiga(0 To dbgBpN)
    ReDim Preserve dbgBpNum(0 To dbgBpN)
    dbgBpFile(dbgBpN) = f
    dbgBpRiga(dbgBpN) = riga
    dbgBpNum(dbgBpN) = 0
    dbgBpN += 1
    Return dbgBpN - 1
End Function

Sub DbgTogliBpLista(ByVal i As Long)
    For k As Long = i To dbgBpN - 2
        dbgBpFile(k) = dbgBpFile(k + 1)
        dbgBpRiga(k) = dbgBpRiga(k + 1)
        dbgBpNum(k) = dbgBpNum(k + 1)
    Next
    dbgBpN -= 1
End Sub

Sub DbgAccoda(ByRef c As String)
    ReDim Preserve dbgCoda(0 To dbgCodaN)
    dbgCoda(dbgCodaN) = c
    dbgCodaN += 1
End Sub

Sub DbgBpCambiato(ByVal i As Long, ByVal num As Long)
    If dbgStato <> DBG_FERMO AndAlso dbgStato <> DBG_CORRE Then
        Exit Sub
    End If
    Dim c As String
    If i >= 0 Then
        c = "+" & i
    ElseIf num > 0 Then
        c = "-" & num
    Else
        Exit Sub
    End If
    If dbgStato = DBG_FERMO Then
        DbgEseguiCoda1(c)
    Else
        DbgAccoda(c)
        If dbgRiprendi = False Then
            dbgRiprendi = True
            DbgCmd("-exec-interrupt", "int")
        End If
    End If
End Sub

Sub DbgEseguiCoda1(ByRef c As String)
    If Left(c, 1) = "+" Then
        Dim i As Long = ValInt(Mid(c, 2))
        If i >= 0 AndAlso i < dbgBpN Then
            DbgInserisciBp(i)
        End If
    Else
        DbgCmd("-break-delete " & Mid(c, 2), "bpdel")
    End If
End Sub

Sub DbgComando(ByRef quale As String)
    Select Case quale
        Case "continua"
            If dbgStato = DBG_FERMO Then
                DbgCmd("-exec-continue", "cont")
            End If
        Case "pausa"
            If dbgStato = DBG_CORRE Then
                DbgCmd("-exec-interrupt", "int")
            End If
        Case "passo"
            If dbgStato = DBG_FERMO Then
                DbgCmd("-exec-next", "cont")
            End If
        Case "entra"
            If dbgStato = DBG_FERMO Then
                DbgCmd("-exec-step", "cont")
            End If
        Case "esci"
            If dbgStato = DBG_FERMO Then
                DbgCmd("-exec-finish", "cont")
            End If
    End Select
End Sub

Sub DbgScegliFrame(ByVal k As Long)
    If dbgStato <> DBG_FERMO OrElse k < 0 OrElse k >= dbgFrN Then
        Exit Sub
    End If
    dbgFrSel = k
    DbgChiediVariabili()
    DbgHostMostraFrame(k)
    DbgHostAggiorna()
End Sub

Sub DbgAggiungiWatch(ByRef e As String)
    Dim t As String = Trim(e)
    If t = "" OrElse dbgWN >= 6 Then
        Exit Sub
    End If
    ReDim Preserve dbgWExpr(0 To dbgWN)
    ReDim Preserve dbgWVal(0 To dbgWN)
    dbgWExpr(dbgWN) = t
    dbgWVal(dbgWN) = ""
    dbgWN += 1
    If dbgStato = DBG_FERMO Then
        DbgCmd("-data-evaluate-expression --thread 1 --frame " & dbgFrSel & " " & MiQuota(t), "w:" & (dbgWN - 1))
    End If
    DbgHostAggiorna()
End Sub

Sub DbgTogliWatch(ByVal k As Long)
    If k < 0 OrElse k >= dbgWN Then
        Exit Sub
    End If
    For j As Long = k To dbgWN - 2
        dbgWExpr(j) = dbgWExpr(j + 1)
        dbgWVal(j) = dbgWVal(j + 1)
    Next
    dbgWN -= 1
    DbgHostAggiorna()
End Sub

Function DbgTestoMotivo(ByRef riga As String) As String
    Dim r As String = MiCampo(riga, "reason")
    Select Case r
        Case "breakpoint-hit"
            If MiCampo(riga, "disp") = "del" Then
                Return TX("dbg.m_inizio", "Inizio del programma")
            End If
            Return TX("dbg.m_bp", "Breakpoint") & " " & MiCampo(riga, "bkptno")
        Case "end-stepping-range"
            Return TX("dbg.m_passo", "Passo eseguito")
        Case "function-finished"
            Dim v As String = MiCampo(riga, "return-value")
            Return TX("dbg.m_uscito", "Uscito dalla funzione") & IIf(v <> "", ", " & TX("dbg.m_restituisce", "restituisce") & " " & v, "")
        Case "signal-received"
            Dim s As String = MiCampo(riga, "signal-name")
            If s = "SIGINT" Then
                Return TX("dbg.m_pausa", "Fermato con Pausa")
            End If
            Return TX("dbg.m_segnale", "Fermato dal segnale") & " " & s & " (" & MiCampo(riga, "signal-meaning") & ")"
        Case "exited", "exited-normally", "exited-signalled"
            Return TX("dbg.m_finito", "Il programma è terminato")
        Case ""
            Return TX("dbg.m_fermo", "Fermo")
    End Select
    Return r
End Function

Function DbgTraduciErrore(ByRef m As String) As String
    Dim l As String = LCase(m)
    If InStr(l, "hardware breakpoint") > 0 OrElse InStr(l, "cannot insert breakpoint") > 0 Then
        Return TX("dbg.e_troppi", "Troppi breakpoint: il core Cortex-M ne ha pochi in hardware (4 sui Cortex-M0/M0+, 6 sui Cortex-M3/M4/M7). Togline qualcuno.") & "  (" & m & ")"
    End If
    If InStr(l, "outermost frame") > 0 Then
        Return TX("dbg.e_esterno", "Esci non funziona nella funzione più esterna (main).")
    End If
    If InStr(l, "no symbol") > 0 Then
        Return TX("dbg.e_simbolo", "Il nome non esiste in questo punto del programma:") & " " & m
    End If
    If InStr(l, "no source file named") > 0 Then
        Return TX("dbg.e_sorgente", "GDB non trova il file del breakpoint fra quelli compilati:") & " " & m
    End If
    If InStr(l, "connection timed out") > 0 OrElse InStr(l, "connection refused") > 0 Then
        Return TX("dbg.e_porta", "GDB non riesce a collegarsi a OpenOCD:") & " " & m
    End If
    Return m
End Function

Sub DbgRigaGdb(ByRef riga0 As String)
    Dim riga As String = RTrim(riga0, Any Chr(13, 10))
    If riga = "" OrElse riga = "(gdb) " OrElse riga = "(gdb)" Then
        Exit Sub
    End If
    DbgRegistraRaw("<- " & riga)
    Dim k As Long = 1
    Do While k <= Len(riga) AndAlso Mid(riga, k, 1) >= "0" AndAlso Mid(riga, k, 1) <= "9"
        k += 1
    Loop
    Dim tok As Long = IIf(k > 1, ValInt(Left(riga, k - 1)), -1)
    Dim tipo As String = Mid(riga, k, 1)
    Dim corpo As String = Mid(riga, k + 1)
    Select Case tipo
        Case "^"
            Dim classe As String = corpo
            Dim virg As Long = InStr(corpo, ",")
            Dim resto As String = ""
            If virg > 0 Then
                classe = Left(corpo, virg - 1)
                resto = "{" & Mid(corpo, virg + 1) & "}"
            End If
            DbgRisposta(DbgScopoDi(tok), classe, resto)
        Case "*"
            If Left(corpo, 7) = "running" Then
                dbgStato = DBG_CORRE
                DbgHostCorre()
                DbgHostAggiorna()
            ElseIf Left(corpo, 7) = "stopped" Then
                DbgFermato("{" & Mid(corpo, 9) & "}")
            End If
        Case "~", "@", "&"
            Dim t As String = RTrim(MiStringa(corpo), Any Chr(10, 13))
            If tipo = "&" AndAlso (InStr(LCase(t), "error") > 0 OrElse InStr(LCase(t), "warning") > 0) Then
                dbgUltimoErrore = t
            End If
    End Select
End Sub

Sub DbgRisposta(ByRef scopo As String, ByRef classe As String, ByRef resto As String)
    Dim errore As Boolean = CBool(classe = "error")
    Dim msg As String = IIf(errore, MiCampo(resto, "msg"), "")
    Select Case scopo
        Case "i1", "i3", "i5"
            DbgPasso(scopo, resto)
        Case "i2"
            If errore Then
                DbgHostErrore(DbgTraduciErrore(msg))
                Exit Sub
            End If
            DbgEvento(TX("dbg.e_collegato", "Collegato al microcontrollore"))
            DbgPasso(scopo, resto)
        Case "i4"
            If errore Then
                DbgHostErrore(TX("dbg.e_flash", "GDB non riesce a scrivere il programma nella flash:") & " " & msg)
                Exit Sub
            End If
            DbgPasso(scopo, resto)
        Case "i6"
            If errore Then
                DbgEvento(TX("dbg.e_nomain", "Non trovo main(): il programma parte senza fermarsi") & " (" & msg & ")")
            End If
            DbgPasso(scopo, resto)
        Case "cont"
            If errore Then
                DbgEvento(DbgTraduciErrore(msg))
                DbgHostAvviso(DbgTraduciErrore(msg))
            End If
        Case "int"
            If errore Then
                DbgEvento(msg)
            End If
        Case "fr"
            If errore = False Then
                DbgFrame(resto)
            End If
            DbgHostAggiorna()
        Case "var"
            If errore = False Then
                DbgVariabili(resto)
            Else
                dbgVarN = 0
            End If
            DbgHostAggiorna()
        Case "regn"
            If errore = False Then
                DbgNomiRegistri(resto)
            End If
        Case "reg"
            If errore = False Then
                DbgValoriRegistri(resto)
            End If
            DbgHostAggiorna()
        Case "bpdel"
            If errore Then
                DbgEvento(msg)
            End If
        Case Else
            If Left(scopo, 3) = "bp:" Then
                Dim i As Long = ValInt(Mid(scopo, 4))
                If i >= 0 AndAlso i < dbgBpN Then
                    If errore Then
                        DbgEvento(TX("dbg.e_bp_no", "Breakpoint non inserito alla riga") & " " & dbgBpRiga(i) & ": " & DbgTraduciErrore(msg))
                    Else
                        Dim b As String = MiValore(resto, "bkpt")
                        dbgBpNum(i) = ValInt(MiCampo(b, "number"))
                        Dim r As Long = ValInt(MiCampo(b, "line"))
                        If r > 0 AndAlso r <> dbgBpRiga(i) Then
                            DbgEvento(TX("dbg.e_spostato", "La riga") & " " & dbgBpRiga(i) & " " & TX("dbg.e_spostato2", "non ha codice: breakpoint spostato alla riga") & " " & r)
                            dbgBpRiga(i) = r
                            DbgHostSpostaBp(i)
                        End If
                    End If
                End If
            ElseIf Left(scopo, 2) = "w:" Then
                Dim w As Long = ValInt(Mid(scopo, 3))
                If w >= 0 AndAlso w < dbgWN Then
                    dbgWVal(w) = IIf(errore, "? " & msg, MiCampo(resto, "value"))
                End If
                DbgHostAggiorna()
            End If
    End Select
End Sub

Sub DbgFermato(ByRef riga As String)
    If dbgStato = DBG_COLLEGA Then
        Exit Sub
    End If
    If dbgCodaN > 0 Then
        For k As Long = 0 To dbgCodaN - 1
            DbgEseguiCoda1(dbgCoda(k))
        Next
        dbgCodaN = 0
        If dbgRiprendi Then
            dbgRiprendi = False
            dbgStato = DBG_FERMO
            DbgCmd("-exec-continue", "cont")
            Exit Sub
        End If
    End If
    dbgRiprendi = False
    dbgStato = DBG_FERMO
    dbgMotivo = DbgTestoMotivo(riga)
    Dim fr As String = MiValore(riga, "frame")
    dbgPcFile = MiCampo(fr, "fullname")
    If dbgPcFile = "" Then
        dbgPcFile = MiCampo(fr, "file")
    End If
    dbgPcRiga = ValInt(MiCampo(fr, "line"))
    dbgPcFunz = MiCampo(fr, "func")
    dbgPcInd = MiCampo(fr, "addr")
    dbgFrSel = 0
    If dbgPcRiga > 0 Then
        DbgEvento(dbgMotivo & ": " & dbgPcFunz & "() " & DbgNomeFile(dbgPcFile) & " " & TX("dbg.riga", "riga") & " " & dbgPcRiga)
    Else
        DbgEvento(dbgMotivo & ": " & IIf(dbgPcFunz <> "", dbgPcFunz & "() ", "") & TX("dbg.indirizzo", "indirizzo") & " " & dbgPcInd & " " & TX("dbg.senza_sorgente", "(senza sorgente)"))
    End If
    If MiCampo(riga, "reason") = "exited" OrElse Left(MiCampo(riga, "reason"), 7) = "exited-" Then
        DbgHostErrore(TX("dbg.m_finito", "Il programma è terminato"))
        Exit Sub
    End If
    DbgHostFermo()
    DbgChiediViste()
    DbgHostAggiorna()
End Sub
