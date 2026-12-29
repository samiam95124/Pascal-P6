#
# Wrapper series for the tevent module
#
# Name coining only: each entry is a jump from the Pascaline mangled symbol
# to the C wrapper function, as in terminal_wrapper.asm. The event record
# digest in autoevent's name is that of terminal.evtrec: it changes with the
# record, and the entry must be remade from the z lines of the tevent deck.
#

    .globl  tevent.autoeventname$p_vc
    .globl  tevent.autoeventbeside$p_vc_vc
    .globl  tevent.autoeventframe$p_i_i
    .globl  tevent.autoeventready$f
    .globl  tevent.autoeventstep$f
    .globl  tevent.autoevent$p_fc_r$winid$0$i$handled$8$b$etype$9$x$etchar$etup$etdown$etleft$etright$etleftw$etrightw$ethome$ethomes$ethomel$etend$etends$etendl$etscrl$etscrr$etscru$etscrd$etpagd$etpagu$ettab$etenter$etinsert$etinsertl$etinsertt$etdel$etdell$etdelcf$etdelcb$etcopy$etcopyl$etcan$etstop$etcont$etprint$etprintb$etprints$etfun$etmenu$etmouba$etmoubd$etmoumov$ettim$etjoyba$etjoybd$etjoymov$etresize$etfocus$etnofocus$ethover$etnohover$etterm$etframe$etmoumovg$etredraw$etmin$etmax$etnorm$etmenus$$56$$55$$54$$53$$52$$51$$50$$49$$48$$47$$46$$37$$35$$34$$33$$32$$31$$30$$29$$28$$27$$26$$25$$24$$23$$22$$21$$20$$19$$18$$17$$16$$15$$14$$13$$12$$11$$10$$9$$8$$7$$6$$5$$4$$3$$2$$1$$57$menuid$12$i$45$rszx$20$i$rszy$12$i$36$fkey$12$i$44$mjoyn$60$i$joypx$52$i$joypy$44$i$joypz$36$i$joyp4$28$i$joyp5$20$i$joyp6$12$i$43$djoyn$20$i$djoybn$12$i$42$ajoyn$20$i$ajoybn$12$i$39$dmoun$20$i$dmoubn$12$i$38$amoun$20$i$amoubn$12$i$40$mmoun$28$i$moupx$20$i$moupy$12$i$41$timnum$12$i$0$echar$12$c$$$
    .globl  tevent.automouse$f_fc
    .globl  tevent.automousebutton$f_fc_i
    .globl  tevent.autojoystick$f_fc
    .globl  tevent.autojoybutton$f_fc_i
    .globl  tevent.autojoyaxis$f_fc_i

    .text

tevent.autoeventname$p_vc:
    jmp     wrapper_autoeventname

tevent.autoeventbeside$p_vc_vc:
    jmp     wrapper_autoeventbeside

tevent.autoeventframe$p_i_i:
    jmp     wrapper_autoeventframe

tevent.autoeventready$f:
    jmp     wrapper_autoeventready

tevent.autoeventstep$f:
    jmp     wrapper_autoeventstep

tevent.autoevent$p_fc_r$winid$0$i$handled$8$b$etype$9$x$etchar$etup$etdown$etleft$etright$etleftw$etrightw$ethome$ethomes$ethomel$etend$etends$etendl$etscrl$etscrr$etscru$etscrd$etpagd$etpagu$ettab$etenter$etinsert$etinsertl$etinsertt$etdel$etdell$etdelcf$etdelcb$etcopy$etcopyl$etcan$etstop$etcont$etprint$etprintb$etprints$etfun$etmenu$etmouba$etmoubd$etmoumov$ettim$etjoyba$etjoybd$etjoymov$etresize$etfocus$etnofocus$ethover$etnohover$etterm$etframe$etmoumovg$etredraw$etmin$etmax$etnorm$etmenus$$56$$55$$54$$53$$52$$51$$50$$49$$48$$47$$46$$37$$35$$34$$33$$32$$31$$30$$29$$28$$27$$26$$25$$24$$23$$22$$21$$20$$19$$18$$17$$16$$15$$14$$13$$12$$11$$10$$9$$8$$7$$6$$5$$4$$3$$2$$1$$57$menuid$12$i$45$rszx$20$i$rszy$12$i$36$fkey$12$i$44$mjoyn$60$i$joypx$52$i$joypy$44$i$joypz$36$i$joyp4$28$i$joyp5$20$i$joyp6$12$i$43$djoyn$20$i$djoybn$12$i$42$ajoyn$20$i$ajoybn$12$i$39$dmoun$20$i$dmoubn$12$i$38$amoun$20$i$amoubn$12$i$40$mmoun$28$i$moupx$20$i$moupy$12$i$41$timnum$12$i$0$echar$12$c$$$:
    jmp     wrapper_autoevent

tevent.automouse$f_fc:
    jmp     wrapper_automouse

tevent.automousebutton$f_fc_i:
    jmp     wrapper_automousebutton

tevent.autojoystick$f_fc:
    jmp     wrapper_autojoystick

tevent.autojoybutton$f_fc_i:
    jmp     wrapper_autojoybutton

tevent.autojoyaxis$f_fc_i:
    jmp     wrapper_autojoyaxis
