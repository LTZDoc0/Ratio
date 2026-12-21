#pragma once

#include "rp_base.h"

class CortexM33 : public Processore
{
public:
    CortexM33(Bus *b, int n);
    void reset(uint32_t vtor) override;
    int passo() override;
    void impostaIrq(int n, bool livello) override;
    void evento() override;
    bool inAttesa() const override
    {
        return attesa;
    }
    void sveglia() override;
    uint32_t pc() const override
    {
        return r[15];
    }
    uint32_t registro(int n) const override;
    uint32_t leggiPpb(uint32_t off) override;
    void scriviPpb(uint32_t off, uint32_t v) override;
    int64_t cicliAlProssimoSystick() const override;
    void avanzaSystick(int64_t c) override;
    void impostaRegistro(int n, uint32_t v) override;
    void avvia(uint32_t pc, uint32_t sp, uint32_t vtor) override;

private:
    static const int N_ECC = 16 + 64;
    uint32_t r[16];
    uint32_t spAlt = 0;
    bool fN = false;
    bool fZ = false;
    bool fC = false;
    bool fV = false;
    bool fQ = false;
    uint32_t ge = 0;
    uint32_t itStato = 0;
    bool primask = false;
    bool faultmask = false;
    uint32_t basepri = 0;
    bool spsel = false;
    bool npriv = false;
    bool fpca = false;
    bool gestore = false;
    uint32_t ipsr = 0;
    uint32_t msplim = 0;
    uint32_t psplim = 0;
    bool attivo[N_ECC];
    bool pendente[N_ECC];
    uint64_t irqLinee = 0;
    uint64_t irqAbilitati = 0;
    uint64_t irqPendenti = 0;
    uint8_t prioIrq[64];
    uint8_t prioSis[16];
    uint32_t vtor = 0;
    uint32_t aircr = 0;
    uint32_t scr = 0;
    uint32_t ccr = 0x201;
    uint32_t shcsr = 0;
    uint32_t cpacr = 0;
    uint32_t fpccr = 0xc0000004u;
    uint32_t fpcar = 0;
    uint32_t fpdscr = 0;
    uint32_t demcr = 0;
    uint32_t dwtCtrl = 0x40000000u;
    uint32_t cyccntBase = 0;
    uint64_t cicliCyccnt = 0;
    uint32_t mpuRnr = 0;
    uint32_t mpuCtrl = 0;
    uint32_t mpuRbar[8];
    uint32_t mpuRlar[8];
    uint32_t mpuMair[2];
    uint32_t sauCtrl = 0;
    uint32_t sauRnr = 0;
    uint32_t sauRbar[8];
    uint32_t sauRlar[8];
    bool registroEvento = false;
    bool attesa = false;
    bool daControllare = true;
    bool bloccato = false;
    uint32_t stCsr = 0;
    uint32_t stRvr = 0;
    uint32_t stCvr = 0;
    bool stConta = false;
    int64_t stResto = 0;
    uint32_t s[32];
    uint32_t fpscr = 0;
    double dcpX = 0;
    double dcpY = 0;
    bool dcpSoloX = false;
    bool dcpArrotonda = false;
    uint32_t pcAtt = 0;
    uint32_t prossimo = 0;
    int costo = 1;
    bool ritornoEcc = false;

    uint32_t xpsr() const;
    void impostaApsr(uint32_t v, bool conGe);
    void cambiaStack(bool processo);
    uint32_t spMain() const;
    uint32_t spProcess() const;
    void impostaSpMain(uint32_t v);
    void impostaSpProcess(uint32_t v);
    int prioEccezione(int n) const;
    int gruppo(int p) const;
    int prioEsecuzione() const;
    int eccezionePendente(int limite) const;
    bool controllaEccezioni();
    void entraEccezione(int n);
    void esceEccezione(uint32_t exc);
    void errore(const char *t, uint32_t a);
    bool condizione(int c) const;
    uint32_t leggiSpeciale(int sysm) const;
    void scriviSpeciale(int sysm, uint32_t mask, uint32_t v);
    void aggiornaPendentiIrq();

    uint32_t rd32(uint32_t a);
    uint32_t rd16(uint32_t a);
    uint32_t rd8(uint32_t a);
    void wr32(uint32_t a, uint32_t v);
    void wr16(uint32_t a, uint32_t v);
    void wr8(uint32_t a, uint32_t v);
    uint32_t leggiR(int n) const;
    void scriviR(int n, uint32_t v);
    void scriviPcAlu(uint32_t v);
    void scriviPcBx(uint32_t v);
    bool inIt() const
    {
        return (itStato & 0xf) != 0;
    }
    bool ultimoIt() const
    {
        return (itStato & 0xf) == 0x8;
    }
    void flagsNZ(uint32_t v);
    uint32_t somma(uint32_t a, uint32_t b, uint32_t c, bool flags);
    uint32_t scorri(uint32_t v, int tipo, int n, bool &carry);
    uint32_t espandiImm(uint32_t imm12, bool &carry);
    bool esegui16(uint32_t h);
    bool esegui32(uint32_t h1, uint32_t h2);
    bool dpImmModificato(uint32_t h1, uint32_t h2);
    bool dpImmPiano(uint32_t h1, uint32_t h2);
    bool saltiMisc(uint32_t h1, uint32_t h2);
    bool caricaSalvaMultiplo(uint32_t h1, uint32_t h2);
    bool caricaSalvaDoppio(uint32_t h1, uint32_t h2);
    bool dpRegistroScorrimento(uint32_t h1, uint32_t h2);
    bool caricaSalvaSingolo(uint32_t h1, uint32_t h2);
    bool dpRegistro(uint32_t h1, uint32_t h2);
    bool moltiplica(uint32_t h1, uint32_t h2);
    bool moltiplicaLungo(uint32_t h1, uint32_t h2);
    bool coprocessore(uint32_t h1, uint32_t h2);
    bool aluOp(int op, int rd, int rn, uint32_t a, uint32_t b, bool sFlag, bool carry);
    bool gpioc(bool lettura, bool doppio, int opc1, int crm, int rt, int rt2);
    bool dcp(int tipo, int opc1, int opc2, int crn, int crm, int rt, int rt2);
    bool fpDati(uint32_t h1, uint32_t h2);
    bool fpCaricaSalva(uint32_t h1, uint32_t h2);
    bool fpTrasferimento(uint32_t h1, uint32_t h2);
    float sf(int n) const;
    void ssf(int n, float v);
    void fpFlag(uint32_t nzcv);
    void usaFp();
};
