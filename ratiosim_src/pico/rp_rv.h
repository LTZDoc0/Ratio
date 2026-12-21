#pragma once

#include "rp_base.h"

class Hazard3 : public Processore
{
public:
    Hazard3(Bus *b, int n);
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
        return pcr;
    }
    uint32_t registro(int n) const override;
    uint32_t leggiPpb(uint32_t off) override
    {
        return 0;
    }
    void scriviPpb(uint32_t off, uint32_t v) override
    {
    }
    int64_t cicliAlProssimoSystick() const override
    {
        return INT64_MAX;
    }
    void avanzaSystick(int64_t c) override
    {
        mcycle += (uint64_t)c;
    }
    void impostaRegistro(int n, uint32_t v) override;
    void avvia(uint32_t pc, uint32_t sp, uint32_t vtor) override;
    void impostaIrqLocale(int tipo, bool livello) override;
    bool riscv() const override
    {
        return true;
    }

private:
    uint32_t x[32];
    uint32_t pcr = 0;
    uint32_t mstatus = 0x1800;
    uint32_t mie = 0;
    uint32_t mtvec = 0;
    uint32_t mscratch = 0;
    uint32_t mepc = 0;
    uint32_t mcause = 0;
    uint32_t mtval = 0;
    uint32_t mcountinhibit = 0;
    uint32_t meicontext = 0x8000;
    uint32_t msleep = 0;
    uint32_t pmpcfg[4];
    uint32_t pmpaddr[16];
    uint32_t tdata[3];
    uint64_t mcycle = 0;
    uint64_t minstret = 0;
    uint64_t irqLinee = 0;
    uint64_t irqAbilitati = 0;
    uint64_t irqForzati = 0;
    uint8_t prio[64];
    bool mtip = false;
    bool msip = false;
    bool attesa = false;
    bool bloccoH3 = false;
    bool eventoH3 = false;
    int cicliIstr = 1;

    uint32_t leggiCsr(uint32_t n, bool &ok);
    void scriviCsr(uint32_t n, uint32_t v, bool &ok);
    void trappola(uint32_t causa, uint32_t tval);
    bool controllaInterrupt();
    uint32_t mip() const;
    int irqMigliore(int sogliaPrio) const;
    bool esegui32(uint32_t ins);
    bool esegui16(uint16_t ins);
    uint32_t carica(uint32_t a, int dim, bool segno, bool &ok);
    bool salva(uint32_t a, int dim, uint32_t v);
    void illegale(uint32_t ins);
    void accessoArray(uint32_t csr, uint32_t op, uint32_t v, uint32_t rd);
};
