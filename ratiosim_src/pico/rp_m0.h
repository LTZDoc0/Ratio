#pragma once

#include "rp_base.h"

class CortexM0 : public Processore
{
public:
    CortexM0(Bus *b, int n);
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
    uint32_t registro(int n) const override
    {
        if (n == 16)
        {
            return xpsr();
        }
        if (n == 17)
        {
            return primask ? 1u : 0u;
        }
        if (n == 18)
        {
            return spAlt;
        }
        return r[n & 15];
    }
    uint32_t leggiPpb(uint32_t off) override;
    void scriviPpb(uint32_t off, uint32_t v) override;
    int64_t cicliAlProssimoSystick() const override;
    void avanzaSystick(int64_t c) override;

private:
    uint32_t r[16];
    uint32_t spAlt = 0;
    bool fN = false;
    bool fZ = false;
    bool fC = false;
    bool fV = false;
    bool primask = false;
    bool spsel = false;
    bool npriv = false;
    bool gestore = false;
    uint32_t ipsr = 0;
    bool attivo[48];
    bool pendente[48];
    uint32_t irqLinee = 0;
    uint32_t irqAbilitati = 0;
    uint32_t irqPendenti = 0;
    uint8_t prioIrq[32];
    uint32_t vtor = 0;
    uint32_t shpr2 = 0;
    uint32_t shpr3 = 0;
    uint32_t scr = 0;
    bool registroEvento = false;
    bool attesa = false;
    bool daControllare = true;
    bool bloccato = false;
    uint32_t stCsr = 0;
    uint32_t stRvr = 0;
    uint32_t stCvr = 0;
    bool stConta = false;
    int64_t stResto = 0;

    uint32_t xpsr() const;
    void impostaApsr(uint32_t v);
    void cambiaStack(bool processo);
    uint32_t spMain() const;
    uint32_t spProcess() const;
    void impostaSpMain(uint32_t v);
    void impostaSpProcess(uint32_t v);
    int prioEccezione(int n) const;
    int prioEsecuzione() const;
    int eccezionePendente(int limite) const;
    bool controllaEccezioni();
    void entraEccezione(int n);
    void esceEccezione(uint32_t exc);
    void bxScriviPc(uint32_t v);
    void errore(const char *t, uint32_t a);
    uint32_t somma(uint32_t a, uint32_t b, uint32_t c);
    bool condizione(int c) const;
    uint32_t leggiSpeciale(int sysm) const;
    void scriviSpeciale(int sysm, uint32_t v);
    void aggiornaPendentiIrq();
};
