#pragma once

#include <cstdint>
#include <cstring>
#include <string>
#include <vector>

class Bus
{
public:
    virtual ~Bus()
    {
    }
    virtual uint32_t leggi32(int core, uint32_t a) = 0;
    virtual uint16_t leggi16(int core, uint32_t a) = 0;
    virtual uint8_t leggi8(int core, uint32_t a) = 0;
    virtual void scrivi32(int core, uint32_t a, uint32_t v) = 0;
    virtual void scrivi16(int core, uint32_t a, uint16_t v) = 0;
    virtual void scrivi8(int core, uint32_t a, uint8_t v) = 0;
    virtual void segnalaEvento(int core) = 0;
    virtual int attesaAccesso(uint32_t a) = 0;
    virtual bool chiamataRom(int core, uint32_t pc)
    {
        return false;
    }
};

class Processore
{
public:
    explicit Processore(Bus *b, int n) : bus(b), indice(n)
    {
    }
    virtual ~Processore()
    {
    }
    virtual void reset(uint32_t vtor) = 0;
    virtual int passo() = 0;
    virtual void impostaIrq(int n, bool livello) = 0;
    virtual void evento() = 0;
    virtual bool inAttesa() const = 0;
    virtual void sveglia() = 0;
    virtual uint32_t pc() const = 0;
    virtual uint32_t registro(int n) const = 0;
    virtual uint32_t leggiPpb(uint32_t off) = 0;
    virtual void scriviPpb(uint32_t off, uint32_t v) = 0;
    virtual int64_t cicliAlProssimoSystick() const = 0;
    virtual void avanzaSystick(int64_t cicli) = 0;
    virtual void impostaRegistro(int n, uint32_t v)
    {
    }
    virtual void avvia(uint32_t pc, uint32_t sp, uint32_t vtor)
    {
    }
    virtual void impostaIrqLocale(int tipo, bool livello)
    {
    }
    virtual bool riscv() const
    {
        return false;
    }
    int cicliPerTickEsterno = 125;

    Bus *bus;
    int indice;
    bool fermo = false;
    uint64_t cicli = 0;
    std::string ultimoErrore;
    bool riservaAttiva = false;
    uint32_t riservaIndirizzo = 0;
};
