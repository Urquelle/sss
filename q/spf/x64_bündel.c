// Bündel im x64-Backend (k/bündel.md 6.2; Teil von spf/x64.c). Die Befehle wählt spf/x64_vektor.c; hier steht, wo die
// Operanden liegen und wohin das Ergebnis kommt. Hilfsregister sind XMM0, XMM1, RAX und R10. Bündel zu 32 Byte gibt es
// hier nur in Routinen mit `#prozessor /Avx2`, und nie als Argument oder Rückgabe (spf/ir_teilen.c).

// Sichert ein Bündel aus XMM-Register `reg` oder (-1) vom Stapel des Aufrufers in den Rahmen
static void
x64_bündel_parameter_sichern(SPF_x64_kodierer_t* kod, g32 ziel_disp, g32 reg, g32* quell_disp)
{
    if (reg >= 0)
    {
        spf_x64_movups_mx(kod, SPF_X64_RBP, ziel_disp, (SPF_x64_xmm_e)reg);
        return;
    }
    for (g32 t = 0; t < 2; ++t, *quell_disp += 8)
    {
        spf_x64_mov_rm64(kod, SPF_X64_RAX, SPF_X64_RBP, *quell_disp);
        spf_x64_mov_mr64(kod, SPF_X64_RBP, ziel_disp + t * 8, SPF_X64_RAX);
    }
}

// Liefert false, wenn die Anweisung nicht mit Bündeln rechnet. Laden, Speichern, Kopien und Aufrufe behandelt x64.c
static w32
x64_bündel_anweisung(SPF_x64_routine_bau_t* rb, const SPF_ir_anweisung_t* ia, w32 überlauf_prüfung)
{
    w32 auslesen = ia->op == SPF_IR_OP_BÜNDEL_BAHN_LESEN || ia->op == SPF_IR_OP_BÜNDEL_BITS;
    if (!auslesen && (!spf_ir_typ_ist_bündel(ia->typ) || !spf_x64_vek_rechnet(ia->op)))
    {
        return false;
    }
    SPF_x64_platz_t ziel = x64_platz(rb, ia->ziel, 0);
    if (ia->op == SPF_IR_OP_KONST_BÜNDEL)
    {
        x64_umzug(rb, ziel, (SPF_x64_platz_t){
            .art = SPF_X64_PLATZ_BÜNDEL, .zahl = ia->ganz_wert, .hoch = ia->ganz_hoch, .bündel = true,
            .breit = spf_ir_typ_ist_breites_bündel(ia->typ) });
        return true;
    }
    SPF_x64_platz_t a = x64_platz(rb, ia->op1, 0);
    if (ia->op == SPF_IR_OP_BÜNDEL_RECHNEN && ia->ganz_wert == SPF_BÜNDEL_UMDEUTEN)
    {
        x64_umzug(rb, ziel, a);
        return true;
    }

    x64_vek_wirt_t wirt = { .rb = rb, .ia = ia };
    SPF_x64_vek_bau_t bau = x64_vek_bau(&wirt);
    SPF_x64_vek_befehl_t bef = {
        .op = ia->op,
        .typ = ia->typ,
        .quelle = x64_wert_typ(rb->routine, ia->op1),
        .zahl = ia->ganz_wert,
        .hoch = ia->ganz_hoch,
        .a = a,
        .b = x64_platz(rb, ia->op2, 0),
        .ziel = -1,
        .prüfen = überlauf_prüfung,
    };
    switch (ia->op)
    {
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            bef.c = x64_platz(rb, bis_sf_wert(&rb->routine->aufruf_argumente, (n64)ia->arg_start), 0);
            break;
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            if (bef.b.art != SPF_X64_PLATZ_KONST)
            {
                x64_wert_laden_gpr(rb, ia->op2, SPF_X64_R10);
                bef.b = x64_platz_gpr(SPF_X64_R10);
                bef.ablage = x64_platz_rahmen(x64_128_temp(rb, 0));
            }
            break;
        case SPF_IR_OP_BÜNDEL_ALLE:
            if (a.art != SPF_X64_PLATZ_KONST && a.art != SPF_X64_PLATZ_DEZIMAL)
            {
                bef.a = spf_ir_typ_ist_dezimal(spf_ir_typ_bahn(ia->typ))
                    ? x64_platz_xmm(x64_quelle_xmm(rb, ia->op1, SPF_X64_XMM0))
                    : x64_platz_gpr(x64_quelle_gpr(rb, ia->op1, SPF_X64_RAX));
            }
            break;
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
            bef.b = spf_ir_typ_ist_dezimal(spf_ir_typ_bahn(ia->typ))
                ? x64_platz_xmm(x64_quelle_xmm(rb, ia->op2, SPF_X64_XMM1))
                : x64_platz_gpr(x64_quelle_gpr(rb, ia->op2, SPF_X64_RAX));
            break;
        default:
            break;
    }
    if (auslesen && !spf_ir_typ_ist_dezimal(ia->typ))
    {
        bef.ziel = ziel.art == SPF_X64_PLATZ_GPR ? ziel.reg : -1;
        SPF_x64_reg_e reg = spf_x64_vek_auslesen(&bau, &bef);
        if (!spf_ir_typ_ist_vorzeichenlos(ia->typ))
        {
            x64_ganzzahl_zuschneiden(rb->mb->kod, ia->typ, reg, reg); // sonst stehen die oberen Bits schon auf 0
        }
        x64_wert_speichern_gpr(rb, ia->ziel, reg);
        return true;
    }
    bef.ziel = ziel.art == SPF_X64_PLATZ_XMM ? ziel.reg : -1;
    x64_wert_speichern_xmm(rb, ia->ziel, spf_x64_vek_ausgeben(&bau, &bef));
    return true;
}
