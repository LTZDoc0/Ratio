
Dim Shared dbgOcdProc As HANDLE
Dim Shared dbgOcdOut As HANDLE
Dim Shared dbgOcdThr As Any Ptr
Dim Shared dbgGdbProc As HANDLE
Dim Shared dbgGdbIn As HANDLE
Dim Shared dbgGdbOut As HANDLE
Dim Shared dbgGdbThr As Any Ptr
Dim Shared dbgMutex As Any Ptr
Dim Shared dbgBuf(0 To 1) As String
Dim Shared dbgResto As String
Dim Shared dbgOcdTesto As String
Dim Shared dbgGen As Long
Dim Shared dbgElf As String
Dim Shared dbgTarget As String
Dim Shared dbgFontN As HFONT
Dim Shared dbgFontB As HFONT
Dim Shared dbgFontM As HFONT
Dim Shared dbgClasseFatta As Boolean
Dim Shared dbgRcW(0 To 5) As RECT
Dim Shared dbgRcF(0 To 7) As RECT

Const DBG_W = 560
Const DBG_H = 884
Const IDC_DBG_B0 = 7701
Const IDC_DBG_EXPR = 7710
Const IDC_DBG_AGGIUNGI = 7711
Const ID_TIMER_DBG = 1

Type DbgParam
    quale As Long
    gen As Long
    h As HANDLE
End Type

Sub DbgLettore(ByVal p As Any Ptr)
    Dim q As DbgParam Ptr = p
    Dim buf As ZString * 4097
    Dim letti As DWORD
    Do
        letti = 0
        If ReadFile(q->h, @buf, 4096, @letti, NULL) = 0 OrElse letti = 0 Then
            Exit Do
        End If
        buf[letti] = 0
        MutexLock(dbgMutex)
        dbgBuf(q->quale) &= Left(buf, letti)
        MutexUnlock(dbgMutex)
        PostMessage(hFinestra, WM_DBG_DATI, q->quale, q->gen)
    Loop
    PostMessage(hFinestra, WM_DBG_DATI, q->quale + 2, q->gen)
    Deallocate(q)
End Sub

Function DbgLancia(ByRef comando As String, ByVal conIngresso As Boolean, ByRef proc As HANDLE, ByRef hIn As HANDLE, ByRef hOut As HANDLE, ByRef cartella As String) As Boolean
    Dim sa As SECURITY_ATTRIBUTES
    sa.nLength = SizeOf(SECURITY_ATTRIBUTES)
    sa.bInheritHandle = TRUE
    Dim outL As HANDLE
    Dim outS As HANDLE
    Dim inL As HANDLE
    Dim inS As HANDLE
    If CreatePipe(@outL, @outS, @sa, 0) = 0 Then
        Return False
    End If
    SetHandleInformation(outL, HANDLE_FLAG_INHERIT, 0)
    If conIngresso Then
        If CreatePipe(@inL, @inS, @sa, 0) = 0 Then
            CloseHandle(outL)
            CloseHandle(outS)
            Return False
        End If
        SetHandleInformation(inS, HANDLE_FLAG_INHERIT, 0)
    Else
        inL = CreateFile("NUL", GENERIC_READ, FILE_SHARE_READ Or FILE_SHARE_WRITE, @sa, OPEN_EXISTING, 0, NULL)
    End If
    Dim si As STARTUPINFO
    si.cb = SizeOf(STARTUPINFO)
    si.dwFlags = STARTF_USESTDHANDLES Or STARTF_USESHOWWINDOW
    si.wShowWindow = SW_HIDE
    si.hStdInput = inL
    si.hStdOutput = outS
    si.hStdError = outS
    Dim info As PROCESS_INFORMATION
    Dim riga As String = comando
    Dim ok As Boolean = CBool(CreateProcess(NULL, StrPtr(riga), NULL, NULL, TRUE, CREATE_NO_WINDOW, NULL, _
                                            IIf(cartella <> "", StrPtr(cartella), NULL), @si, @info) <> 0)
    CloseHandle(outS)
    CloseHandle(inL)
    If ok = False Then
        CloseHandle(outL)
        If conIngresso Then
            CloseHandle(inS)
        End If
        Return False
    End If
    CloseHandle(info.hThread)
    proc = info.hProcess
    hOut = outL
    hIn = IIf(conIngresso, inS, NULL)
    Return True
End Function

Function DbgThread(ByVal quale As Long, ByVal h As HANDLE) As Any Ptr
    Dim q As DbgParam Ptr = Allocate(SizeOf(DbgParam))
    q->quale = quale
    q->gen = dbgGen
    q->h = h
    Return ThreadCreate(@DbgLettore, q)
End Function

Sub DbgChiudiProcesso(ByRef proc As HANDLE, ByRef hIn As HANDLE, ByRef hOut As HANDLE, ByRef thr As Any Ptr)
    If hIn <> NULL Then
        CloseHandle(hIn)
        hIn = NULL
    End If
    If proc <> NULL Then
        If WaitForSingleObject(proc, 600) <> WAIT_OBJECT_0 Then
            TerminateProcess(proc, 0)
            WaitForSingleObject(proc, 3000)
        End If
        CloseHandle(proc)
        proc = NULL
    End If
    If thr <> 0 Then
        ThreadWait(thr)
        thr = 0
    End If
    If hOut <> NULL Then
        CloseHandle(hOut)
        hOut = NULL
    End If
End Sub

Function DbgGdbExe() As String
    Return StmToolchain() & "\bin\arm-none-eabi-gdb.exe"
End Function

Sub DbgFinestraApri()
    If hDbg <> NULL Then
        ShowWindow(hDbg, SW_SHOWNOACTIVATE)
        Exit Sub
    End If
    DbgCreaFinestra()
End Sub

Sub DbgAvvia()
    If dbgStato = DBG_FERMO Then
        DbgComando("continua")
        Exit Sub
    End If
    If dbgStato <> DBG_INATTIVO Then
        DbgFinestraApri()
        Exit Sub
    End If
    If ProgettoStm() = False Then
        MessaggioVoce(hFinestra, TX("dbg.solo_stm", "Il debugger per ora funziona con i progetti STM32 con l'SDK nativo (HAL/LL) e con l'ST-Link."), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    If inCorso Then
        ScriviStato(TX("dbg.attendi", "Aspetta che finisca l'operazione in corso, poi avvia il debug."))
        Exit Sub
    End If
    LeggiConfigStm()
    Dim i As Long = StmTrovaMcu(stmMcu)
    If i < 0 Then
        MessaggioVoce(hFinestra, TX("stm.mcu_sconosciuto", "Microcontrollore sconosciuto in stm32.ini:") & " " & stmMcu, NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    If stmProg <> 0 Then
        MessaggioVoce(hFinestra, TX("dbg.serve_stlink", "Il debug passa dall'ST-Link: sceglilo come programmatore in Setup compilatore."), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    If StmControllaStrumento(0, i, hFinestra) = False Then
        Exit Sub
    End If
    If FileExists(DbgGdbExe()) = 0 Then
        MessaggioVoce(hFinestra, TX("dbg.no_gdb", "Nella toolchain Arm manca il debugger GDB:") & NL() & DbgGdbExe(), NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    dbgTarget = smR(i).ocd
    For k As Long = 0 To 6
        dbgEventi(k) = ""
    Next
    dbgRaw = ""
    dbgVarN = 0
    dbgFrN = 0
    dbgPcFile = ""
    DbgSalvaMarcatori()
    DbgFinestraApri()
    dbgStato = DBG_COMPILA
    DbgEvento(TX("dbg.e_compila", "Compilo per il debug: ottimizzazione -Og, niente funzioni inline, informazioni di debug -g"))
    dbgDopoCompila = True
    stmForzaDebug = True
    ComandoCompilaStm(False)
    stmForzaDebug = False
    If inCorso = False Then
        dbgDopoCompila = False
        dbgStato = DBG_INATTIVO
        DbgEvento(TX("dbg.e_annullato", "Debug annullato: la compilazione non è partita"))
    End If
    DbgHostAggiorna()
End Sub

Sub DbgCompilazioneFallita()
    dbgStato = DBG_INATTIVO
    DbgEvento(TX("dbg.e_comp_no", "Compilazione non riuscita: debug annullato"))
    DbgHostAggiorna()
End Sub

Sub DbgDopoCompilazione()
    dbgElf = stmElf
    If dbgMutex = 0 Then
        dbgMutex = MutexCreate()
    End If
    dbgGen += 1
    dbgBuf(0) = ""
    dbgBuf(1) = ""
    dbgResto = ""
    dbgOcdTesto = ""
    Dim cmd As String = StmBaseOcd(dbgTarget) & " -c ""gdb_port 3333"" -c ""telnet_port disabled"" -c ""tcl_port disabled"""
    DbgRegistraRaw("OpenOCD> " & cmd)
    Dim nulla As HANDLE
    If DbgLancia(cmd, False, dbgOcdProc, nulla, dbgOcdOut, "") = False Then
        DbgHostErrore(TX("dbg.no_ocd", "Non riesco ad avviare OpenOCD:") & " " & cmd)
        Exit Sub
    End If
    dbgOcdThr = DbgThread(1, dbgOcdOut)
    dbgStato = DBG_OPENOCD
    DbgEvento(TX("dbg.e_ocd", "Avvio OpenOCD con l'ST-Link, target") & " " & dbgTarget & "...")
    SetTimer(hDbg, ID_TIMER_DBG, 15000, NULL)
    DbgHostAggiorna()
End Sub

Sub DbgAvviaGdb()
    KillTimer(hDbg, ID_TIMER_DBG)
    Dim cmd As String = """" & DbgGdbExe() & """ --interpreter=mi2 -nx -q """ & StmFwd(dbgElf) & """"
    DbgRegistraRaw("GDB> " & cmd)
    If DbgLancia(cmd, True, dbgGdbProc, dbgGdbIn, dbgGdbOut, CartellaDelFile(dbgElf)) = False Then
        DbgHostErrore(TX("dbg.no_gdb_avvio", "Non riesco ad avviare GDB:") & " " & cmd)
        Exit Sub
    End If
    dbgGdbThr = DbgThread(0, dbgGdbOut)
    DbgEvento(TX("dbg.e_ocd_ok", "OpenOCD collegato all'ST-Link e al microcontrollore. Avvio GDB..."))
    DbgSequenza()
End Sub

Sub DbgScriviRegistro()
    ScriviFileBinario(CartellaCompilaPico() & "\debug_gdb.log", dbgRaw & Chr(13, 10) & "----- OpenOCD -----" & Chr(13, 10) & dbgOcdTesto)
End Sub

Sub DbgFerma()
    If dbgStato = DBG_INATTIVO Then
        Exit Sub
    End If
    If dbgStato = DBG_COMPILA Then
        dbgDopoCompila = False
    End If
    If hDbg <> NULL Then
        KillTimer(hDbg, ID_TIMER_DBG)
    End If
    If dbgGdbIn <> NULL Then
        If dbgStato = DBG_FERMO OrElse dbgStato = DBG_CORRE Then
            If dbgStato = DBG_CORRE Then
                DbgHostInvia("-exec-interrupt")
                Sleep 200, 1
            End If
            DbgHostInvia("-interpreter-exec console ""monitor reset run""")
            DbgHostInvia("-target-detach")
        End If
        DbgHostInvia("-gdb-exit")
        If dbgGdbProc <> NULL Then
            WaitForSingleObject(dbgGdbProc, 2500)
        End If
    End If
    dbgGen += 1
    DbgChiudiProcesso(dbgGdbProc, dbgGdbIn, dbgGdbOut, dbgGdbThr)
    Dim nulla As HANDLE
    DbgChiudiProcesso(dbgOcdProc, nulla, dbgOcdOut, dbgOcdThr)
    dbgStato = DBG_INATTIVO
    dbgPcFile = ""
    dbgCodaN = 0
    dbgRiprendi = False
    For k As Long = 0 To dbgBpN - 1
        dbgBpNum(k) = 0
    Next
    DbgScriviRegistro()
    If hEditor <> NULL Then
        DbgApplicaMarcatori()
    End If
    DbgEvento(TX("dbg.e_chiusa", "Sessione di debug chiusa. Registro completo:") & " debug_gdb.log")
    ScriviStato(TX("dbg.chiusa", "Debug terminato."))
End Sub

Sub DbgDati(ByVal quale As WPARAM, ByVal gen As LPARAM)
    If gen <> dbgGen OrElse dbgMutex = 0 Then
        Exit Sub
    End If
    Dim q As Long = CLng(quale) And 1
    MutexLock(dbgMutex)
    Dim t As String = dbgBuf(q)
    dbgBuf(q) = ""
    MutexUnlock(dbgMutex)
    If q = 0 Then
        dbgResto &= t
        Do
            Dim k As Long = InStr(dbgResto, Chr(10))
            If k = 0 Then
                Exit Do
            End If
            Dim riga As String = Left(dbgResto, k - 1)
            dbgResto = Mid(dbgResto, k + 1)
            DbgRigaGdb(riga)
            If gen <> dbgGen Then
                Exit Sub
            End If
        Loop
    Else
        dbgOcdTesto &= t
        If Len(dbgOcdTesto) > 100000 Then
            dbgOcdTesto = Right(dbgOcdTesto, 80000)
        End If
        Dim righe() As String
        Dim n As Long = DividiRighe(t, righe())
        For k As Long = 0 To n - 1
            If Left(LTrim(righe(k)), 6) = "Error:" Then
                DbgEvento("OpenOCD: " & Trim(righe(k), Any " " & Chr(13)))
            End If
        Next
        If dbgStato = DBG_OPENOCD AndAlso InStr(dbgOcdTesto, "for gdb connections") > 0 Then
            DbgAvviaGdb()
        End If
    End If
    If quale >= 2 Then
        If q = 1 AndAlso dbgStato = DBG_OPENOCD Then
            DbgHostErrore(StmTraduciErrore(dbgOcdTesto, 0))
        ElseIf dbgStato <> DBG_INATTIVO Then
            DbgHostErrore(IIf(q = 0, TX("dbg.gdb_chiuso", "GDB si è chiuso."), TX("dbg.ocd_chiuso", "OpenOCD si è chiuso: l'ST-Link è stato scollegato?")))
        End If
    End If
End Sub

Sub DbgHostInvia(ByRef t As String)
    If dbgGdbIn = NULL Then
        Exit Sub
    End If
    Dim s As String = t & Chr(10)
    Dim scritti As DWORD
    WriteFile(dbgGdbIn, StrPtr(s), Len(s), @scritti, NULL)
End Sub

Sub DbgHostErrore(ByRef t As String)
    DbgEvento(t)
    DbgFerma()
    DbgHostAggiorna()
    MessaggioVoce(hFinestra, t, TX("dbg.titolo", "Debugger"), MB_ICONWARNING)
End Sub

Sub DbgHostAvviso(ByRef t As String)
    ScriviStato(t)
End Sub

Function DbgPercorsoProgetto(ByRef f As String) As String
    Dim p As String = SostituisciTesto(f, "/", "\")
    Dim sorg As String = LCase(CartellaCompilaPico() & "\sorgente\")
    If LCase(Left(p, Len(sorg))) = sorg AndAlso nomeFile <> "" Then
        Return CartellaDelFile(nomeFile) & "\" & Mid(p, Len(sorg) + 1)
    End If
    Return p
End Function

Function DbgPercorsoDoc() As String
    If docN <= 0 OrElse docCorrente < 0 Then
        Return ""
    End If
    Dim p As String = docPercorso(docCorrente)
    If p = "" AndAlso docCorrente = 0 Then
        p = nomeFile
    End If
    Return p
End Function

Sub DbgVaiA(ByRef f As String, ByVal riga As Long)
    If f = "" OrElse riga <= 0 Then
        Exit Sub
    End If
    Dim p As String = DbgPercorsoProgetto(f)
    Dim d As Long = DocPerPercorso(p)
    If d >= 0 Then
        MostraDocumento(d)
    ElseIf FileExists(p) Then
        If ApriInScheda(p) < 0 Then
            Exit Sub
        End If
    Else
        DbgEvento(TX("dbg.no_file", "File non trovato sul disco:") & " " & p)
        Exit Sub
    End If
    Dim riga0 As Long = riga - 1
    Sci(SCI_ENSUREVISIBLE, riga0)
    Sci(SCI_GOTOLINE, riga0)
    Dim visibili As LRESULT = Sci(SCI_LINESONSCREEN)
    Dim primo As LRESULT = riga0 - visibili \ 2
    If primo < 0 Then
        primo = 0
    End If
    Sci(SCI_SETFIRSTVISIBLELINE, primo)
    DbgApplicaMarcatori()
End Sub

Sub DbgHostFermo()
    DbgVaiA(dbgPcFile, dbgPcRiga)
    DbgApplicaMarcatori()
    If dbgPcRiga > 0 Then
        ScriviStato(dbgMotivo & " - " & dbgPcFunz & "() " & TX("dbg.riga", "riga") & " " & dbgPcRiga)
    Else
        ScriviStato(dbgMotivo & " - " & TX("dbg.indirizzo", "indirizzo") & " " & dbgPcInd)
    End If
    If hDbg <> NULL Then
        ShowWindow(hDbg, SW_SHOWNOACTIVATE)
    End If
End Sub

Sub DbgHostCorre()
    DbgApplicaMarcatori()
    ScriviStato(TX("dbg.corre", "Il programma è in esecuzione sul microcontrollore. Pausa (F6) per fermarlo."))
End Sub

Sub DbgHostSpostaBp(ByVal i As Long)
    DbgApplicaMarcatori()
End Sub

Sub DbgHostMostraFrame(ByVal k As Long)
    If k >= 0 AndAlso k < dbgFrN Then
        DbgVaiA(dbgFrFile(k), dbgFrRiga(k))
    End If
End Sub

Sub DbgDefinisciMarcatori()
    Sci(SCI_SETMARGINSENSITIVEN, 1, 1)
    Sci(SCI_MARKERDEFINE, MARK_BP, SC_MARK_CIRCLE)
    Sci(SCI_MARKERSETFORE, MARK_BP, Colore(120, 0, 0))
    Sci(SCI_MARKERSETBACK, MARK_BP, Colore(220, 30, 30))
    Sci(SCI_MARKERDEFINE, MARK_PC, 2)
    Sci(SCI_MARKERSETFORE, MARK_PC, Colore(120, 90, 0))
    Sci(SCI_MARKERSETBACK, MARK_PC, Colore(255, 210, 0))
    Sci(SCI_MARKERDEFINE, MARK_PCRIGA, 22)
    Sci(SCI_MARKERSETBACK, MARK_PCRIGA, Colore(255, 243, 170))
End Sub

Sub DbgSalvaMarcatori()
    If hEditor = NULL Then
        Exit Sub
    End If
    Dim p As String = DbgPercorsoDoc()
    If p = "" Then
        Exit Sub
    End If
    Dim righe() As Long
    Dim nr As Long = 0
    Dim r As LRESULT = Sci(SCI_MARKERNEXT, 0, 1 Shl MARK_BP)
    Do While r >= 0
        ReDim Preserve righe(0 To nr)
        righe(nr) = CLng(r) + 1
        nr += 1
        r = Sci(SCI_MARKERNEXT, r + 1, 1 Shl MARK_BP)
    Loop
    Dim k As Long = 0
    Do While k < dbgBpN
        If LCase(dbgBpFile(k)) = LCase(p) Then
            Dim c As Boolean = False
            For j As Long = 0 To nr - 1
                If righe(j) = dbgBpRiga(k) Then
                    c = True
                End If
            Next
            If c = False Then
                DbgTogliBpLista(k)
                Continue Do
            End If
        End If
        k += 1
    Loop
    For j As Long = 0 To nr - 1
        If DbgTrovaBp(p, righe(j)) < 0 Then
            DbgAggiungiBpLista(p, righe(j))
        End If
    Next
End Sub

Sub DbgApplicaMarcatori()
    If hEditor = NULL Then
        Exit Sub
    End If
    Sci(SCI_MARKERDELETEALL, MARK_BP)
    Sci(SCI_MARKERDELETEALL, MARK_PC)
    Sci(SCI_MARKERDELETEALL, MARK_PCRIGA)
    Dim p As String = LCase(DbgPercorsoDoc())
    If p = "" Then
        Exit Sub
    End If
    For k As Long = 0 To dbgBpN - 1
        If LCase(dbgBpFile(k)) = p Then
            Sci(SCI_MARKERADD, dbgBpRiga(k) - 1, MARK_BP)
        End If
    Next
    If dbgStato = DBG_FERMO AndAlso dbgPcRiga > 0 AndAlso LCase(DbgPercorsoProgetto(dbgPcFile)) = p Then
        Sci(SCI_MARKERADD, dbgPcRiga - 1, MARK_PC)
        Sci(SCI_MARKERADD, dbgPcRiga - 1, MARK_PCRIGA)
    End If
End Sub

Sub DbgToggleRiga(ByVal riga0 As Long)
    If ProgettoStm() = False Then
        ScriviStato(TX("dbg.bp_solo_stm", "I breakpoint servono al debugger, che per ora funziona con i progetti STM32 nativi e l'ST-Link."))
        Exit Sub
    End If
    Dim p As String = DbgPercorsoDoc()
    If p = "" Then
        Exit Sub
    End If
    DbgSalvaMarcatori()
    Dim i As Long = DbgTrovaBp(p, riga0 + 1)
    If i >= 0 Then
        Dim num As Long = dbgBpNum(i)
        DbgTogliBpLista(i)
        Sci(SCI_MARKERDELETE, riga0, MARK_BP)
        DbgBpCambiato(-1, num)
        ScriviStato(TX("dbg.bp_tolto", "Breakpoint tolto dalla riga") & " " & (riga0 + 1))
    Else
        i = DbgAggiungiBpLista(p, riga0 + 1)
        Sci(SCI_MARKERADD, riga0, MARK_BP)
        DbgBpCambiato(i, 0)
        ScriviStato(TX("dbg.bp_messo", "Breakpoint alla riga") & " " & (riga0 + 1) & ".  " & TX("dbg.bp_nota", "Il core Cortex-M ne ha 4 o 6 in hardware."))
    End If
    DbgHostAggiorna()
End Sub

Sub DbgTogliTutti()
    For k As Long = dbgBpN - 1 To 0 Step -1
        Dim num As Long = dbgBpNum(k)
        DbgTogliBpLista(k)
        DbgBpCambiato(-1, num)
    Next
    DbgApplicaMarcatori()
    ScriviStato(TX("dbg.bp_tutti", "Tolti tutti i breakpoint."))
    DbgHostAggiorna()
End Sub

Sub DbgComandoMenu(ByVal id As Long)
    Select Case id
        Case IDM_DBG_AVVIA
            DbgAvvia()
        Case IDM_DBG_PAUSA
            DbgComando("pausa")
        Case IDM_DBG_PASSO
            DbgComando("passo")
        Case IDM_DBG_ENTRA
            DbgComando("entra")
        Case IDM_DBG_ESCI
            DbgComando("esci")
        Case IDM_DBG_FERMA
            DbgFerma()
            DbgHostAggiorna()
        Case IDM_DBG_BP
            DbgToggleRiga(CLng(Sci(SCI_LINEFROMPOSITION, Sci(SCI_GETCURRENTPOS))))
        Case IDM_DBG_TOGLI_BP
            DbgTogliTutti()
        Case IDM_DBG_FINESTRA
            DbgFinestraApri()
    End Select
End Sub

Sub DbgHostAggiorna()
    If hDbg = NULL Then
        Exit Sub
    End If
    Dim fermo As Boolean = CBool(dbgStato = DBG_FERMO)
    EnableWindow(GetDlgItem(hDbg, IDC_DBG_B0), CBool(dbgStato = DBG_INATTIVO OrElse fermo))
    EnableWindow(GetDlgItem(hDbg, IDC_DBG_B0 + 1), CBool(dbgStato = DBG_CORRE))
    For k As Long = 2 To 4
        EnableWindow(GetDlgItem(hDbg, IDC_DBG_B0 + k), fermo)
    Next
    EnableWindow(GetDlgItem(hDbg, IDC_DBG_B0 + 5), CBool(dbgStato <> DBG_INATTIVO))
    Dim t As String = IIf(dbgStato = DBG_INATTIVO, TX("dbg.b_avvia", "Avvia"), TX("dbg.b_continua", "Continua"))
    SetWindowText(GetDlgItem(hDbg, IDC_DBG_B0), StrPtr(t))
    InvalidateRect(hDbg, NULL, FALSE)
End Sub

Sub DbgScrivi(ByVal dc As HDC, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByRef t As String, ByVal tinta As COLORREF, ByVal carattere As HFONT)
    SelectObject(dc, carattere)
    SetTextColor(dc, tinta)
    Dim r As RECT
    r.left = x
    r.top = y
    r.right = x + w
    r.bottom = y + 18
    DrawText(dc, StrPtr(t), Len(t), @r, DT_LEFT Or DT_SINGLELINE Or DT_NOPREFIX Or DT_END_ELLIPSIS)
End Sub

Sub DbgTitolo(ByVal dc As HDC, ByVal y As Long, ByRef t As String)
    Dim r As RECT
    r.left = 6
    r.top = y
    r.right = DBG_W - 6
    r.bottom = y + 17
    Dim b As HBRUSH = CreateSolidBrush(Colore(225, 232, 245))
    FillRect(dc, @r, b)
    DeleteObject(b)
    DbgScrivi(dc, 10, y + 1, DBG_W - 20, t, Colore(20, 50, 110), dbgFontB)
End Sub

Function DbgTestoStato() As String
    Select Case dbgStato
        Case DBG_INATTIVO
            Return TX("dbg.s_inattivo", "Nessuna sessione di debug. Avvia: compila, carica con l'ST-Link e si ferma all'inizio di main().")
        Case DBG_COMPILA
            Return TX("dbg.s_compila", "Compilazione per il debug in corso...")
        Case DBG_OPENOCD
            Return TX("dbg.s_ocd", "Collegamento all'ST-Link con OpenOCD...")
        Case DBG_COLLEGA
            Return TX("dbg.s_collega", "GDB si collega e scrive il programma nella flash...")
        Case DBG_CORRE
            Return TX("dbg.s_corre", "In esecuzione sul microcontrollore")
        Case DBG_FERMO
            Return dbgMotivo
    End Select
    Return ""
End Function

Sub DbgDisegna(ByVal dc As HDC)
    Dim rc As RECT
    rc.right = DBG_W
    rc.bottom = DBG_H
    Dim sfondo As HBRUSH = CreateSolidBrush(Colore(250, 250, 248))
    FillRect(dc, @rc, sfondo)
    DeleteObject(sfondo)
    SetBkMode(dc, TRANSPARENT)
    Dim nero As COLORREF = Colore(30, 30, 30)
    Dim grigio As COLORREF = Colore(110, 110, 110)
    Dim blu As COLORREF = Colore(0, 80, 160)
    Dim tintaStato As COLORREF = IIf(dbgStato = DBG_FERMO, Colore(160, 90, 0), IIf(dbgStato = DBG_CORRE, Colore(0, 130, 40), nero))
    DbgScrivi(dc, 8, 44, DBG_W - 16, DbgTestoStato(), tintaStato, dbgFontB)
    Dim dove As String = ""
    If dbgStato = DBG_FERMO Then
        If dbgPcRiga > 0 Then
            dove = dbgPcFunz & "()   " & DbgNomeFile(dbgPcFile) & "   " & TX("dbg.riga", "riga") & " " & dbgPcRiga & "   (" & dbgPcInd & ")"
        Else
            dove = dbgPcFunz & "   " & TX("dbg.indirizzo", "indirizzo") & " " & dbgPcInd
        End If
    ElseIf dbgStato <> DBG_INATTIVO Then
        dove = "ST-Link, OpenOCD " & dbgTarget & ",  " & DbgNomeFile(dbgElf)
    End If
    DbgScrivi(dc, 8, 62, DBG_W - 16, dove, grigio, dbgFontN)
    Dim y As Long = 86
    DbgTitolo(dc, y, TX("dbg.t_var", "Variabili locali") & IIf(dbgFrSel > 0 AndAlso dbgFrSel < dbgFrN, "  -  " & dbgFrFunz(dbgFrSel) & "()", ""))
    y += 19
    Dim maxV As Long = 12
    For k As Long = 0 To IIf(dbgVarN < maxV, dbgVarN, maxV) - 1
        If k = maxV - 1 AndAlso dbgVarN > maxV Then
            DbgScrivi(dc, 10, y, 400, "... " & TX("dbg.altre", "e altre") & " " & (dbgVarN - maxV + 1), grigio, dbgFontN)
            y += 17
            Exit For
        End If
        DbgScrivi(dc, 10, y, 150, dbgVarNome(k), nero, dbgFontN)
        DbgScrivi(dc, 165, y, 250, dbgVarValore(k), blu, dbgFontM)
        DbgScrivi(dc, 420, y, 130, dbgVarTipo(k), grigio, dbgFontN)
        y += 17
    Next
    If dbgVarN = 0 AndAlso dbgStato = DBG_FERMO Then
        DbgScrivi(dc, 10, y, 500, TX("dbg.nessuna_var", "nessuna variabile locale in questo punto"), grigio, dbgFontN)
    End If
    y = 105 + maxV * 17 + 6
    DbgTitolo(dc, y, TX("dbg.t_espr", "Espressioni da tenere d'occhio (massimo 6)"))
    y += 46
    For k As Long = 0 To 5
        dbgRcW(k).left = 0
        dbgRcW(k).right = 0
        If k < dbgWN Then
            dbgRcW(k).left = 10
            dbgRcW(k).top = y
            dbgRcW(k).right = 26
            dbgRcW(k).bottom = y + 16
            DbgScrivi(dc, 10, y, 16, "x", Colore(190, 30, 30), dbgFontB)
            DbgScrivi(dc, 28, y, 170, dbgWExpr(k), nero, dbgFontN)
            DbgScrivi(dc, 205, y, 345, dbgWVal(k), blu, dbgFontM)
        End If
        y += 17
    Next
    y += 4
    DbgTitolo(dc, y, TX("dbg.t_stack", "Chiamate (clic per vedere quella funzione)") & "   -   " & TX("dbg.t_bp", "breakpoint:") & " " & dbgBpN)
    y += 19
    For k As Long = 0 To 5
        dbgRcF(k).right = 0
        If k < dbgFrN Then
            dbgRcF(k).left = 6
            dbgRcF(k).top = y
            dbgRcF(k).right = DBG_W - 6
            dbgRcF(k).bottom = y + 17
            If k = dbgFrSel Then
                Dim b As HBRUSH = CreateSolidBrush(Colore(255, 243, 170))
                FillRect(dc, @dbgRcF(k), b)
                DeleteObject(b)
            End If
            Dim dov As String = IIf(dbgFrRiga(k) > 0, DbgNomeFile(dbgFrFile(k)) & "  " & TX("dbg.riga", "riga") & " " & dbgFrRiga(k), dbgFrInd(k))
            DbgScrivi(dc, 10, y, 24, "#" & k, grigio, dbgFontN)
            DbgScrivi(dc, 36, y, 230, dbgFrFunz(k) & "()", nero, dbgFontB)
            DbgScrivi(dc, 270, y, 280, dov, grigio, dbgFontN)
        End If
        y += 17
    Next
    y += 4
    DbgTitolo(dc, y, TX("dbg.t_reg", "Registri del core"))
    y += 19
    For k As Long = 0 To dbgRegN - 1
        If k >= 24 Then
            Exit For
        End If
        Dim cx As Long = 10 + (k \ 8) * 182
        Dim cy As Long = y + (k Mod 8) * 16
        DbgScrivi(dc, cx, cy, 62, dbgRegNome(k), grigio, dbgFontN)
        DbgScrivi(dc, cx + 64, cy, 116, dbgRegVal(k), blu, dbgFontM)
    Next
    y += 8 * 16 + 4
    DbgTitolo(dc, y, TX("dbg.t_eventi", "Ultimi eventi"))
    y += 19
    For k As Long = 0 To 6
        DbgScrivi(dc, 10, y, DBG_W - 20, dbgEventi(k), IIf(k = 6, nero, grigio), dbgFontN)
        y += 16
    Next
End Sub

Function WndProcDbg(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_COMMAND
            Dim id As Long = LOWORD(wParam)
            Select Case id
                Case IDC_DBG_B0
                    DbgAvvia()
                Case IDC_DBG_B0 + 1
                    DbgComando("pausa")
                Case IDC_DBG_B0 + 2
                    DbgComando("passo")
                Case IDC_DBG_B0 + 3
                    DbgComando("entra")
                Case IDC_DBG_B0 + 4
                    DbgComando("esci")
                Case IDC_DBG_B0 + 5
                    DbgFerma()
                    DbgHostAggiorna()
                Case IDC_DBG_AGGIUNGI
                    Dim t As String = TestoControlloIntero(GetDlgItem(hWin, IDC_DBG_EXPR))
                    DbgAggiungiWatch(t)
                    SetWindowText(GetDlgItem(hWin, IDC_DBG_EXPR), "")
            End Select
            Return 0
        Case WM_LBUTTONDOWN
            Dim x As Long = CShort(LOWORD(lParam))
            Dim y As Long = CShort(HIWORD(lParam))
            For k As Long = 0 To 5
                If dbgRcW(k).right > 0 AndAlso x >= dbgRcW(k).left AndAlso x < dbgRcW(k).right AndAlso y >= dbgRcW(k).top AndAlso y < dbgRcW(k).bottom Then
                    DbgTogliWatch(k)
                    Return 0
                End If
            Next
            For k As Long = 0 To 5
                If dbgRcF(k).right > 0 AndAlso x >= dbgRcF(k).left AndAlso x < dbgRcF(k).right AndAlso y >= dbgRcF(k).top AndAlso y < dbgRcF(k).bottom Then
                    DbgScegliFrame(k)
                    Return 0
                End If
            Next
            Return 0
        Case WM_TIMER
            If wParam = ID_TIMER_DBG Then
                KillTimer(hWin, ID_TIMER_DBG)
                If dbgStato = DBG_OPENOCD Then
                    DbgHostErrore(TX("dbg.ocd_tempo", "OpenOCD non si è collegato entro 15 secondi.") & NL() & NL() & StmTraduciErrore(dbgOcdTesto, 0))
                End If
            End If
            Return 0
        Case WM_ERASEBKGND
            Return 1
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dc As HDC = BeginPaint(hWin, @ps)
            Dim mem As HDC = CreateCompatibleDC(dc)
            Dim bmp As HBITMAP = CreateCompatibleBitmap(dc, DBG_W, DBG_H)
            Dim vecchia As HGDIOBJ = SelectObject(mem, bmp)
            DbgDisegna(mem)
            BitBlt(dc, 0, 0, DBG_W, DBG_H, mem, 0, 0, SRCCOPY)
            SelectObject(mem, vecchia)
            DeleteObject(bmp)
            DeleteDC(mem)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_CLOSE
            ShowWindow(hWin, SW_HIDE)
            Return 0
        Case WM_DESTROY
            hDbg = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub DbgCreaFinestra()
    Static classe As ZString * 16 = "RatioDebugger"
    If dbgClasseFatta = False Then
        Dim wc As WNDCLASSEX
        wc.cbSize = SizeOf(WNDCLASSEX)
        wc.lpfnWndProc = @WndProcDbg
        wc.hInstance = hIst
        wc.hCursor = LoadCursor(NULL, IDC_ARROW)
        wc.hbrBackground = NULL
        wc.lpszClassName = @classe
        RegisterClassEx(@wc)
        dbgClasseFatta = True
        dbgFontN = CreateFont(-12, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, CLEARTYPE_QUALITY, 0, "Segoe UI")
        dbgFontB = CreateFont(-12, 0, 0, 0, FW_BOLD, 0, 0, 0, DEFAULT_CHARSET, 0, 0, CLEARTYPE_QUALITY, 0, "Segoe UI")
        dbgFontM = CreateFont(-12, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, CLEARTYPE_QUALITY, FIXED_PITCH, "Consolas")
    End If
    Dim stile As DWORD = WS_POPUP Or WS_CAPTION Or WS_SYSMENU Or WS_CLIPCHILDREN
    Dim rc As RECT
    rc.right = DBG_W
    rc.bottom = DBG_H
    AdjustWindowRectEx(@rc, stile, FALSE, WS_EX_TOOLWINDOW)
    Dim larghezza As Long = rc.right - rc.left
    Dim altezza As Long = rc.bottom - rc.top
    Dim rm As RECT
    GetWindowRect(hFinestra, @rm)
    Dim x As Long = rm.right - larghezza - 24
    Dim y As Long = rm.top + 70
    Dim lav As RECT
    SystemParametersInfo(SPI_GETWORKAREA, 0, @lav, 0)
    If y + altezza > lav.bottom Then
        y = lav.bottom - altezza
    End If
    If y < lav.top Then
        y = lav.top
    End If
    If x < lav.left Then
        x = lav.left
    End If
    Dim titolo As String = TX("dbg.titolo_f", "Debugger STM32 (ST-Link)")
    hDbg = CreateWindowEx(WS_EX_TOOLWINDOW, @classe, StrPtr(titolo), stile, x, y, larghezza, altezza, hFinestra, NULL, hIst, NULL)
    If hDbg = NULL Then
        Exit Sub
    End If
    Dim nomi(0 To 5) As String = {TX("dbg.b_avvia", "Avvia") & " Ctrl+F5", TX("dbg.b_pausa", "Pausa") & " F6", TX("dbg.b_passo", "Passo") & " F10", _
                                 TX("dbg.b_entra", "Entra") & " F11", TX("dbg.b_esci", "Esci") & " Sh+F11", TX("dbg.b_ferma", "Ferma")}
    For k As Long = 0 To 5
        Dim h As HWND = CreateWindowEx(0, "BUTTON", StrPtr(nomi(k)), WS_CHILD Or WS_VISIBLE Or BS_PUSHBUTTON Or WS_TABSTOP, _
                                       6 + k * 92, 6, 88, 28, hDbg, Cast(HMENU, Cast(INT_PTR, IDC_DBG_B0 + k)), hIst, NULL)
        SendMessage(h, WM_SETFONT, Cast(WPARAM, dbgFontN), TRUE)
    Next
    Dim he As HWND = CreateWindowEx(WS_EX_CLIENTEDGE, "EDIT", "", WS_CHILD Or WS_VISIBLE Or ES_AUTOHSCROLL Or WS_TABSTOP, _
                                    8, 334, 420, 22, hDbg, Cast(HMENU, Cast(INT_PTR, IDC_DBG_EXPR)), hIst, NULL)
    SendMessage(he, WM_SETFONT, Cast(WPARAM, dbgFontM), TRUE)
    Dim t As String = TX("dbg.b_aggiungi", "Aggiungi")
    Dim hb As HWND = CreateWindowEx(0, "BUTTON", StrPtr(t), WS_CHILD Or WS_VISIBLE Or BS_PUSHBUTTON Or WS_TABSTOP, _
                                    434, 333, 118, 24, hDbg, Cast(HMENU, Cast(INT_PTR, IDC_DBG_AGGIUNGI)), hIst, NULL)
    SendMessage(hb, WM_SETFONT, Cast(WPARAM, dbgFontN), TRUE)
    ShowWindow(hDbg, SW_SHOWNOACTIVATE)
    DbgHostAggiorna()
End Sub
