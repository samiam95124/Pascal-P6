#
# Wrapper series for the gevent module
#
# Name coining only: each entry is a jump from the Pascaline mangled symbol
# to the C wrapper function, as in graphics_wrapper.asm.
# The event record digest in autoevent's name is that of graphics.evtrec: it
# changes with the record, and the entry must be remade from the z lines of
# the gevent deck.
#

    .globl  gevent.autoeventname$p_vc
    .globl  gevent.autoeventbeside$p_vc_vc
    .globl  gevent.autoeventframe$p_i_i
    .globl  gevent.autoeventready$f
    .globl  gevent.autoeventstep$f
    .globl  gevent.autoevent$p_fc_r$winid$0$i$handled$8$b$etype$9$x$etchar$etup$etdown$etleft$etright$etleftw$etrightw$ethome$ethomes$ethomel$etend$etends$etendl$etscrl$etscrr$etscru$etscrd$etpagd$etpagu$ettab$etenter$etinsert$etinsertl$etinsertt$etdel$etdell$etdelcf$etdelcb$etcopy$etcopyl$etcan$etstop$etcont$etprint$etprintb$etprints$etfun$etmenu$etmouba$etmoubd$etmoumov$ettim$etjoyba$etjoybd$etjoymov$etresize$etfocus$etnofocus$ethover$etnohover$etterm$etframe$etmoumovg$etredraw$etredrawg$etmin$etmax$etnorm$etmenus$etbutton$etchkbox$etradbut$etsclull$etscldrl$etsclulp$etscldrp$etsclpos$etedtbox$etnumbox$etlstbox$etdrpbox$etdrebox$etsldpos$ettabbar$etusize$etdsize$etsys$etman$etwidget$etuser$$79$$78$$77$$76$$75$$74$$57$$56$$55$$51$$50$$49$$48$$47$$46$$37$$35$$34$$33$$32$$31$$30$$29$$28$$27$$26$$25$$24$$23$$22$$21$$20$$19$$18$$17$$16$$15$$14$$13$$12$$11$$10$$9$$8$$7$$6$$5$$4$$3$$2$$1$$73$tabid$20$i$tabsel$12$i$72$sldpid$20$i$sldpos$12$i$71$drebid$12$i$70$drpbid$20$i$drpbsl$12$i$69$lstbid$20$i$lstbsl$12$i$68$numbid$20$i$numbsl$12$i$67$edtbid$12$i$66$sclpid$20$i$sclpos$12$i$65$scldpid$12$i$64$sclupid$12$i$63$scldrid$12$i$62$sclulid$12$i$61$radbid$12$i$60$ckbxid$12$i$59$butid$12$i$58$menuid$12$i$54$rsx$36$i$rsy$28$i$rex$20$i$rey$12$i$53$rsx$36$i$rsy$28$i$rex$20$i$rey$12$i$52$mmoung$28$i$moupxg$20$i$moupyg$12$i$45$rszx$36$i$rszy$28$i$rszxg$20$i$rszyg$12$i$36$fkey$12$i$44$mjoyn$60$i$joypx$52$i$joypy$44$i$joypz$36$i$joyp4$28$i$joyp5$20$i$joyp6$12$i$43$djoyn$20$i$djoybn$12$i$42$ajoyn$20$i$ajoybn$12$i$39$dmoun$20$i$dmoubn$12$i$38$amoun$20$i$amoubn$12$i$40$mmoun$28$i$moupx$20$i$moupy$12$i$41$timnum$12$i$0$echar$12$c$$$
    .globl  gevent.automouse$f_fc
    .globl  gevent.automousebutton$f_fc_i
    .globl  gevent.autojoystick$f_fc
    .globl  gevent.autojoybutton$f_fc_i
    .globl  gevent.autojoyaxis$f_fc_i

    .text

gevent.autoeventname$p_vc:
    jmp     wrapper_autoeventname

gevent.autoeventbeside$p_vc_vc:
    jmp     wrapper_autoeventbeside

gevent.autoeventframe$p_i_i:
    jmp     wrapper_autoeventframe

gevent.autoeventready$f:
    jmp     wrapper_autoeventready

gevent.autoeventstep$f:
    jmp     wrapper_autoeventstep

gevent.autoevent$p_fc_r$winid$0$i$handled$8$b$etype$9$x$etchar$etup$etdown$etleft$etright$etleftw$etrightw$ethome$ethomes$ethomel$etend$etends$etendl$etscrl$etscrr$etscru$etscrd$etpagd$etpagu$ettab$etenter$etinsert$etinsertl$etinsertt$etdel$etdell$etdelcf$etdelcb$etcopy$etcopyl$etcan$etstop$etcont$etprint$etprintb$etprints$etfun$etmenu$etmouba$etmoubd$etmoumov$ettim$etjoyba$etjoybd$etjoymov$etresize$etfocus$etnofocus$ethover$etnohover$etterm$etframe$etmoumovg$etredraw$etredrawg$etmin$etmax$etnorm$etmenus$etbutton$etchkbox$etradbut$etsclull$etscldrl$etsclulp$etscldrp$etsclpos$etedtbox$etnumbox$etlstbox$etdrpbox$etdrebox$etsldpos$ettabbar$etusize$etdsize$etsys$etman$etwidget$etuser$$79$$78$$77$$76$$75$$74$$57$$56$$55$$51$$50$$49$$48$$47$$46$$37$$35$$34$$33$$32$$31$$30$$29$$28$$27$$26$$25$$24$$23$$22$$21$$20$$19$$18$$17$$16$$15$$14$$13$$12$$11$$10$$9$$8$$7$$6$$5$$4$$3$$2$$1$$73$tabid$20$i$tabsel$12$i$72$sldpid$20$i$sldpos$12$i$71$drebid$12$i$70$drpbid$20$i$drpbsl$12$i$69$lstbid$20$i$lstbsl$12$i$68$numbid$20$i$numbsl$12$i$67$edtbid$12$i$66$sclpid$20$i$sclpos$12$i$65$scldpid$12$i$64$sclupid$12$i$63$scldrid$12$i$62$sclulid$12$i$61$radbid$12$i$60$ckbxid$12$i$59$butid$12$i$58$menuid$12$i$54$rsx$36$i$rsy$28$i$rex$20$i$rey$12$i$53$rsx$36$i$rsy$28$i$rex$20$i$rey$12$i$52$mmoung$28$i$moupxg$20$i$moupyg$12$i$45$rszx$36$i$rszy$28$i$rszxg$20$i$rszyg$12$i$36$fkey$12$i$44$mjoyn$60$i$joypx$52$i$joypy$44$i$joypz$36$i$joyp4$28$i$joyp5$20$i$joyp6$12$i$43$djoyn$20$i$djoybn$12$i$42$ajoyn$20$i$ajoybn$12$i$39$dmoun$20$i$dmoubn$12$i$38$amoun$20$i$amoubn$12$i$40$mmoun$28$i$moupx$20$i$moupy$12$i$41$timnum$12$i$0$echar$12$c$$$:
    jmp     wrapper_autoevent

gevent.automouse$f_fc:
    jmp     wrapper_automouse

gevent.automousebutton$f_fc_i:
    jmp     wrapper_automousebutton

gevent.autojoystick$f_fc:
    jmp     wrapper_autojoystick

gevent.autojoybutton$f_fc_i:
    jmp     wrapper_autojoybutton

gevent.autojoyaxis$f_fc_i:
    jmp     wrapper_autojoyaxis
