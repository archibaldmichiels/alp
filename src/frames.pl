
% FRAMES
%%%%%%%%

% frames.pl

% companion to ALP 221
%%%%%%%%%%%%%%%%%%%%%%

% Latest Update : December 2026
% � Archibald Michiels
% amichiels@uliege.be

% a SWI-Prolog program 
% https://www.swi-prolog.org/

% This file is read in by alpxxx.pl
% and provides templates and entries for verbs

% to check that no frame imposes a sem slot that numbers more than a single feature, run the following sed/grep command:
 
% sed -n '1,10000p' frames.pl | grep -nE 'sem:\[[^]]*,[^]]*\]' 

% adjusting '10000' so that it should point to the last line
% of the 'frames' section stricto sensu in this very file


:- style_check(-discontiguous).


%%%%%%%%
% VERBS
%%%%%%%%

/*
The lexarg structure associates the arg pattern of the verb with its lemma form.
A verb may include a number of different arglists, sometimes corresponding to different
readings of the verb - it all depends on the semantic granularity we want to achieve.
There is in the arglist a slot ('clause:List') reserved for storing constraints set on the clause
at the level of the whole clause, for instance polarity requirements set by multi-word units
(haud magni facere / non pili facere, etc).

Each arg is declared obligatory or optional ; only optional args can be skipped by the 'match' procedure
applied to each arg, whose task is to work out which bit of the input string can be parsed as a textual embodiment
of the argument.

The type of the arg indicates the nature of the string we are looking for to fill the arg position (np etc.).

The 'constraints' can store any constraint we wish to impose on the arg filler.

The 'mwuw' feature records a bonus value associated with the multi-word unit reading of a syntactic configuration.

Note that the value of the sem feature must be a list, even if the list is to contain one element only
(the most usual case).

In the morphological info slot, a row of three xs (xxx) means that the form is missing - no word forms will be
produced that need the missing root.

We make use of this facility, accompanied by the distinction between standard and deponent verbs, to account for the behaviour
of 'coepi' or 'audere':

verb([v(coepi,3,xxx,coept)],tr_cod,dep).    % treated as a deponent - semantically preserves 'active' voice
                                            % generates the 'coeptus' of 'coeptus sum' and friends, with 'active' meaning

verb([v(coepi,3,xxx,coep,xxx)],tr_cod,std). % treated as lacking everything except perfect tense and derived variants
                                            % enables the generation of 'coeperam', 'coepisse', etc.

To claim that 'coepi' is used in the passive voice with a passive infinitive does not seem to make much sense,
pace Jacques Michel, Grammaire de base du latin,
$ 257 : "Coepi prend la voix de l'infinitif avec lequel il se construit".

Marius Lavency (VSVS, $ 285)  is more cautious:
"Les verbes coepisse, 'commencer', desisse, 'cesser', prennent des formes passives
lorsque l'infinitif qui les complète est lui-même passif."

The treatment proposed here seems adequate for PARSING purposes (in a generator it would overgenerate, as a parsing component
it allows the 'active' reading of coepi to be maintained). I don't know that the following is interpretable if a passive VOICE is
insisted on: 'Cum procinctae igitur classes erant et instructa acies coeptumque in hostem progredi,
tibicines inter exercitum positi canere inceptabant.' Aulus Gellius, Noctes Atticae 1.11.pr.1.

The point is that inchoatives such as 'coepi' simply do not take part in the assignment of voice.
Their aspectual value is transparent with respect to diathesis.

*/



/*

% auxiliaries and impersonal verbs catered for by lex clauses - see below

% verb([v(pertinere,2,pertine,pertinu,xxx)],intr,std).
% verb([v(posse,3,xxx,potu,xxx)],tr_inf,std).
% verb([v(constare,1,const,constau,constat)],intr,std).
% verb([v(licere,2,lice,licu,licitum)],intr,std).
% verb([v(iuuare,1,iuu,iuu,iut)],tr_cod,std).
% verb([v(paenitere,2,paenite,paenitu,xxx)],tr_cod,std).
% verb([v(oportere,2,oporte,oportu,xxx)],tr_inf,std).
% verb([v(interesse,3,xxx,interfu,xxx)],intr,std).
% verb([v(nolle,3,xxx,nolu,xxx)],tr_inf,std).
% verb([v(malle,3,xxx,malu,xxx)],tr_inf,std).
% verb([v(fieri,5,xxx,fact)],intr,dep).
% verb([v(uelle,3,xxx,uolu,xxx)],tr_inf,std).




verb([v(abducere,3,abduc,abdux,abduct)],tr_cod,std).
verb([v(abesse,3,xxx,abfu,xxx)],intr,std). 
verb([v(abhorrere,2,abhorre,abhorru,xxx)],intr,std).
verb([v(abire,4,xxx,abi,abit)],intr,std).
verb([v(abscidere,3,abscid,abscid,abscis)],tr_cod,std).
verb([v(absoluere,3,absolu,absolu,absolut)],tr_cod,std).
verb([v(abstinere,2,abstine,abstinu,abstent)],intr,std).
verb([v(absumere,3,absum,absumps,absumpt)],tr_cod,std).
verb([v(abundare,1,abund,abundau,abundat)],intr,std).
verb([v(abuti,3,abut,abus)],tr_cod,dep).
verb([v(accedere,3,acced,access,access)],intr,std).
verb([v(accendere,3,accend,accend,accens)],tr_cod,std).
verb([v(accidere,3,accid,accid,xxx)],intr,std).
verb([v(accipere,5,accip,accep,accept)],tr_cod,std).
verb([v(accusare,1,accus,accusau,accusat)],tr_cod,std).
verb([v(acquirere,3,acquir,acquisiu,acquisit)],tr_cod,std).
verb([v(addere,3,add,addid,addit)],tr_cod_coi,std).
verb([v(addere,3,add,addid,addit)],tr_cod,std).
verb([v(adducere,3,adduc,addux,adduct)],tr_cod,std).
verb([v(adesse,3,xxx,adfu,xxx)],intr,std). 
verb([v(adfingere,3,adfing,adfinx,adfict)],tr_cod,std).
verb([v(adhibere,2,adhibe,adhibu,adhibit)],tr_cod,std).          
verb([v(adicere,5,adic,adiec,adiect)],tr_cod,std).
verb([v(adimere,3,adim,adem,adempt)],tr_cod,std).
verb([v(adipisci,3,adipisc,adept)],tr_cod,dep).
verb([v(adire,4,xxx,adi,adit)],intr,std).
verb([v(adire,4,xxx,adi,adit)],tr_cod,std).
verb([v(adiungere,3,adiung,adiunx,adiunct)],tr_cod,std).
verb([v(adiuuare,1,adiuu,adiuu,adiut)],tr_cod,std).
verb([v(administrare,1,administr,administrau,administrat)],tr_cod,std).
verb([v(admirari,1,admir,admirat)],tr_cod,dep).
verb([v(admittere,3,admitt,admis,admiss)],tr_cod,std).
verb([v(admonere,2,admone,admonu,admonit)],tr_cod,std).
verb([v(adorare,1,ador,adorau,adorat)],tr_cod,std).
verb([v(adoriri,4,adori,adort)],tr_cod,dep).
verb([v(adscribere,3,adscrib,adscrips,adscript)],tr_cod_coi,std).
verb([v(aduenire,4,adueni,aduen,aduent)],intr,std).
verb([v(aduertere,3,aduert,aduert,aduers)],tr_cod,std).
verb([v(aedificare,1,aedific,aedificau,aedificat)],tr_cod,std).
verb([v(aequare,1,aequ,aequau,aequat)],tr_cod,std).
verb([v(aestimare,1,aestim,aestimau,aestimat)],tr_cod,std).
verb([v(afferre,3,xxx,attul,allat)],tr_cod,std).
verb([v(afficere,5,affic,affec,affect)],tr_cod,std).
verb([v(affirmare,1,affirm,affirmau,affirmat)],tr_inf,std).
verb([v(affligere,3,afflig,afflix,afflict)],tr_cod,std).
verb([v(agere,3,ag,eg,act)],tr_cod,std).
verb([v(aggredi,5,aggred,aggress)],tr_cod,dep).
verb([v(agitare,1,agit,agitau,agitat)],intr,std).
verb([v(agnoscere,3,agnosc,agnou,agnit)],tr_cod,std).
verb([v(alere,3,al,alu,alt)],tr_cod,std).
verb([v(alienare,1,alien,alienau,alienat)],tr_cod,std).
verb([v(alloqui,3,alloqu,allocut)],tr_cod,dep).
verb([v(amare,1,am,amau,amat)],tr_cod,std).
verb([v(ambulare,1,ambul,ambulau,ambulat)],intr,std).
verb([v(amicire,4,amici,amix,amict)],tr_cod,std).
verb([v(amittere,3,amitt,amis,amiss)],tr_cod,std).
verb([v(amplecti,3,amplect,amplex)],tr_cod,dep).
verb([v(angere,3,ang,xxx,xxx)],tr_cod,std).
verb([v(animaduertere,3,animaduert,animaduert,animaduers)],tr_cod,std).
verb([v(antecedere,3,anteced,antecess,antecess)],tr_cod,std).
verb([v(anteponere,3,antepon,anteposu,anteposit)],tr_cod,std).
verb([v(aperire,4,aperi,aperu,apert)],tr_cod,std).
verb([v(apparere,2,appare,apparu,apparit)],intr,std).
verb([v(apparere,2,appare,apparu,xxx)],intr,std).
verb([v(appellare,1,appell,appellau,appellat)],tr_cod,std).
verb([v(appetere,3,appet,appetiu,appetit)],tr_cod,std).
verb([v(approbare,1,approb,approbau,approbat)],tr_cod,std).
verb([v(appropinquare,1,appropinqu,appropinquau,appropinquat)],intr,std).
verb([v(arbitrari,1,arbitr,arbitrat)],intr,dep).
verb([v(arbitrari,1,arbitr,arbitrat)],tr_inf,dep).
verb([v(arcere,2,arce,arcu,xxx)],tr_cod,std).
verb([v(arcessere,3,arcess,arcessiu,arcessit)],tr_cod,std).
verb([v(ardere,2,arde,ars,ars)],intr,std).
 % verb([v(ardere,2,arde,ars,ars)],tr_cod,std).
verb([v(arguere,3,argu,argu,argut)],tr_cod,std).
verb([v(armare,1,arm,armau,armat)],tr_cod,std).
verb([v(ascendere,3,ascend,ascend,ascens)],tr_cod,std).
verb([v(aspernari,1,aspern,aspernat)],tr_cod,dep).
verb([v(aspicere,5,aspic,aspex,aspect)],tr_cod,std).
verb([v(assentire,4,assenti,assens,assens)],intr,std).
verb([v(assentiri,4,assenti,assens)],intr,dep).
verb([v(assequi,3,assequ,assecut)],tr_cod,dep).
verb([v(attinere,2,attine,attinu,attent)],intr,std).
verb([v(attingere,3,atting,attig,attact)],tr_cod,std).
verb([v(attribuere,3,attribu,attribu,attribut)],tr_cod_coi,std).
verb([v(auctorare,1,auctor,auctorau,auctorat)],tr_cod,std).
verb([v(audere,2,aude,xxx,xxx)],tr_cod,std).
verb([v(audere,2,xxx,aus)],tr_cod,dep).
verb([v(audire,4,audi,audiu,audit)],tr_cod,std).
verb([v(auellere,3,auell,auuls,auuls)],tr_cod,std).
verb([v(auertere,3,auert,auert,auers)],tr_cod,std).
verb([v(auferre,3,xxx,abstul,ablat)],tr_cod,std).
verb([v(augere,2,auge,aux,auct)],tr_cod,std).
verb([v(auocare,1,auoc,auocau,auocat)],tr_cod,std).
verb([v(auxiliari,1,auxili,auxiliat)],intr,dep).
verb([v(bellare,1,bell,bellau,bellat)],intr,std).
verb([v(benedicere,3,benedic,bendix,benedict)],tr_coi,std).
verb([v(bibere,3,bib,bib,bibit)],tr_cod,std).
verb([v(blandiri,4,blandi,blandit)],intr,dep).
verb([v(cadere,3,cad,cecid,cas)],intr,std).
verb([v(caedere,3,caed,cecid,caes)],tr_cod,std).
verb([v(calcare,1,calc,calcau,calcat)],tr_cod,std).
verb([v(canere,3,can,cecin,cant)],tr_cod,std).
verb([v(cantare,1,cant,cantau,cantat)],tr_cod,std).
verb([v(capere,5,cap,cep,capt)],tr_cod,std).
verb([v(carere,2,care,caru,carit)],intr,std).
verb([v(carpere,3,carp,carps,carpt)],tr_cod,std).
verb([v(castigare,1,castig,castigau,castigat)],tr_cod,std).
verb([v(cauere,2,caue,cau,caut)],tr_cod,std).
verb([v(cedere,3,ced,cess,cess)],intr,std).
verb([v(celare,1,cel,celau,celat)],tr_cod,std).
verb([v(celebrare,1,celebr,celebrau,celebrat)],tr_cod,std).
verb([v(cenare,1,cen,cenau,cenat)],intr,std).
verb([v(censere,2,cense,censu,cens)],tr_cod,std).
verb([v(cernere,3,cern,creu,cret)],tr_cod,std).
verb([v(certare,1,cert,certau,certat)],intr,std).
verb([v(cessare,1,cess,cessau,cessat)],intr,std).
verb([v(cingere,3,cing,cinx,cinct)],tr_cod,std).
verb([v(circumdare,1,circumd,circumded,circumdat)],tr_cod,std).
verb([v(circumuenire,4,circumueni,circumuen,circumuent)],tr_cod,std).
verb([v(citare,1,cit,citau,citat)],tr_cod,std).
verb([v(clamare,1,clam,clamau,clamat)],tr_cod,std).
verb([v(claudere,3,claud,claus,claus)],tr_cod,std).
verb([v(coepi,3,xxx,coep,coept)],tr_cod,std). 			
verb([v(coepi,3,xxx,coept)],tr_cod,dep).    			
verb([v(coercere,2,coerce,coercu,coercit)],tr_cod,std).
verb([v(cogere,3,cog,coeg,coact)],tr_cod,std).
verb([v(cogitare,1,cogit,cogitau,cogitat)],tr_cod,std).
verb([v(cogitare,1,cogit,cogitau,cogitat)],tr_inf,std).
verb([v(cognoscere,3,cognosc,cognou,cognit)],tr_cod,std).
verb([v(cohibere,2,cohibe,cohibu,cohibit)],tr_cod,std).
verb([v(colere,3,col,colu,cult)],tr_cod,std).
verb([v(colligere,3,collig,colleg,collect)],tr_cod,std).
verb([v(collocare,1,colloc,collocau,collocat)],tr_cod,std).
verb([v(comitari,1,comit,comitat)],tr_cod,dep).
verb([v(commendare,1,commend,commendau,commendat)],tr_cod_coi,std).
verb([v(committere,3,committ,commis,commiss)],tr_cod,std).
verb([v(commouere,2,commoue,commou,commot)],tr_cod,std).
verb([v(communicare,1,communic,communicau,communicat)],tr_cod,std).
verb([v(commutare,1,commut,commutau,commutat)],tr_cod,std).
verb([v(comparare,1,compar,comparau,comparat)],tr_cod,std).
verb([v(compellere,3,compell,compul,compuls)],tr_cod,std).
verb([v(comperire,4,comperi,comper,compert)],tr_cod,std).
verb([v(complecti,3,complect,complex)],tr_cod,dep).
verb([v(complere,2,comple,compleu,complet)],tr_cod,std).
verb([v(componere,3,compon,composu,composit)],tr_cod,std).
verb([v(comprehendere,3,comprehend,comprehend,comprehens)],tr_cod,std).
verb([v(comprimere,3,comprim,compress,compress)],tr_cod,std).
verb([v(conari,1,con,conat)],tr_cod,dep).
verb([v(concedere,3,conced,concess,concess)],tr_cod_coi,std).
verb([v(concedere,3,conced,concess,concess)],tr_cod,std).
verb([v(concidere,3,concid,concid,xxx)],intr,std).
verb([v(conciliare,1,concili,conciliau,conciliat)],tr_cod_coi,std).
verb([v(concitare,1,concit,concitau,concitat)],tr_cod,std).
verb([v(concupiscere,3,concupisc,concupiu,concupit)],tr_cod,std).
verb([v(concurrere,3,concurr,concurr,concurs)],intr,std).
verb([v(condemnare,1,condemn,condemnau,condemnat)],tr_cod,std).
verb([v(condere,3,cond,condid,condit)],tr_cod,std).
verb([v(conferre,3,xxx,contul,collat)],tr_cod,std).
verb([v(conficere,5,confic,confec,confect)],tr_cod,std).
verb([v(confidere,3,confid,xxx,xxx)],tr_cod,std).     
verb([v(confidere,3,xxx,confis)],tr_cod,dep).         
verb([v(confiteri,2,confite,confess)],tr_cod,dep).
verb([v(confluere,3,conflu,conflux,xxx)],intr,std).
verb([v(confundere,3,confund,confud,confus)],tr_cod,std).
verb([v(congredi,5,congred,congress)],intr,dep).
verb([v(congregare,1,congreg,congregau,congregat)],tr_cod,std).
verb([v(conicere,5,conic,coniec,coniect)],tr_cod,std).
verb([v(coniungere,3,coniung,coniunx,coniunct)],tr_cod,std).
verb([v(coniurare,1,coniur,coniurau,coniurat)],intr,std).
verb([v(conquirere,3,conquir,conquisiu,conquisit)],tr_cod,std).
verb([v(conscendere,3,conscend,conscend,conscens)],tr_cod,std).
verb([v(conscire,4,consci,consciu,conscit)],tr_cod,std).
verb([v(conscribere,3,conscrib,conscrips,conscript)],tr_cod,std).
verb([v(consecrare,1,consecr,consecrau,consecrat)],tr_cod,std).
verb([v(consequi,3,consequ,consecut)],tr_cod,dep).
verb([v(conserere,3,conser,conseru,consert)],tr_cod,std).
verb([v(conseruare,1,conseru,conseruau,conseruat)],tr_cod,std).
verb([v(considere,3,consid,consed,consess)],intr,std).
verb([v(consistere,3,consist,constit,constit)],intr,std).
verb([v(consistere,3,consist,constit,xxx)],intr,std).
verb([v(consolari,1,consol,consolat)],tr_cod,dep).
verb([v(conspicari,1,conspic,conspicat)],tr_cod,dep).
verb([v(conspicere,5,conspic,conspex,conspect)],tr_cod,std).
verb([v(constituere,3,constitu,constitu,constitut)],tr_cod,std).
verb([v(consulere,3,consul,consulu,consult)],intr,std).
verb([v(consultare,1,consult,consultau,consultat)],intr,std).
verb([v(consumere,3,consum,consumps,consumpt)],tr_cod,std).
verb([v(contemnere,3,contemn,contemps,contempt)],tr_cod,std).
verb([v(contendere,3,contend,contend,content)],intr,std).
verb([v(continere,2,contine,continu,content)],tr_cod,std).
verb([v(contingere,3,conting,contig,contact)],intr,std).
verb([v(contingere,3,conting,contig,contact)],tr_cod,std).
verb([v(contrahere,3,contrah,contrax,contract)],tr_cod,std).
verb([v(conuenire,4,conueni,conuen,conuent)],intr,std).
verb([v(conuertere,3,conuert,conuert,conuers)],tr_cod,std).
verb([v(conuocare,1,conuoc,conuocau,conuocat)],tr_cod,std).
verb([v(cooperire,4,cooperi,cooperu,coopert)],tr_cod,std).
verb([v(corrigere,3,corrig,correx,correct)],tr_cod,std).
verb([v(corripere,5,corrip,corripu,corrept)],tr_cod,std).
verb([v(corruere,3,corru,corru,xxx)],intr,std).
verb([v(corrumpere,3,corrump,corrup,corrupt)],tr_cod,std).
verb([v(creare,1,cre,creau,creat)],tr_cod,std).
verb([v(credere,3,cred,credid,credit)],tr_inf,std).
verb([v(crescere,3,cresc,creu,cret)],intr,std).
verb([v(criminari,1,crimin,criminat)],tr_cod,dep).
verb([v(cruciare,1,cruci,cruciau,cruciat)],tr_cod,std).
verb([v(cubare,1,cub,cubu,cubit)],intr,std).
verb([v(culpare,1,culp,culpau,culpat)],tr_cod,std).
verb([v(cupere,5,cup,cupiu,cupit)],tr_cod,std).
verb([v(curare,1,cur,curau,curat)],tr_cod,std).
verb([v(currere,3,curr,cucurr,curs)],intr,std).
verb([v(custodire,4,custodi,custodiu,custodit)],tr_cod,std).
verb([v(damnare,1,damn,damnau,damnat)],tr_cod,std).
verb([v(dare,1,d,ded,dat)],tr_cod_coi,std).
verb([v(debere,2,debe,debu,debit)],tr_cod,std).
verb([v(decedere,3,deced,decess,decess)],intr,std).
verb([v(decernere,3,decern,decreu,decret)],tr_cod,std).
verb([v(decidere,3,decid,decid,xxx)],intr,std).
verb([v(decipere,5,decip,decep,decept)],tr_cod,std).
verb([v(declarare,1,declar,declarau,declarat)],tr_cod,std).
verb([v(dedere,3,ded,dedid,dedit)],tr_cod_coi,std).
verb([v(deducere,3,deduc,dedux,deduct)],tr_cod,std).
verb([v(deesse,3,xxx,defu,xxx)],intr,std). 
verb([v(defendere,3,defend,defend,defens)],tr_cod,std).
verb([v(defendere,3,defend,defens,defens)],tr_cod,std).
verb([v(deferre,3,xxx,detul,delat)],tr_cod,std).
verb([v(deficere,5,defic,defec,defect)],intr,std).
verb([v(deficere,5,defic,defec,defect)],tr_cod,std).
verb([v(degenerare,1,degener,degenerau,degenerat)],intr,std).
verb([v(deicere,5,deic,deiec,deiect)],tr_cod,std).
verb([v(delectare,1,delect,delectau,delectat)],tr_cod,std).
verb([v(delere,2,dele,deleu,delet)],tr_cod,std).
verb([v(deliberare,1,deliber,deliberau,deliberat)],intr,std).
verb([v(deligere,3,delig,deleg,delect)],tr_cod,std).
verb([v(dementare,1,dement,dementau,dementat)],tr_cod,std).
verb([v(demonstrare,1,demonstr,demonstrau,demonstrat)],tr_inf,std).
verb([v(denuntiare,1,denunti,denuntiau,denuntiat)],tr_cod_coi,std).
verb([v(deponere,3,depon,deposu,deposit)],tr_cod,std).
verb([v(deprecari,1,deprec,deprecat)],tr_cod,dep).
verb([v(deprimere,3,deprim,depress,depress)],tr_cod,std).
verb([v(deridere,2,deride,deris,deris)],tr_cod,std).
verb([v(descendere,3,descend,descend,descens)],intr,std).
verb([v(describere,3,describ,descrips,descript)],tr_cod,std).
verb([v(deserere,3,deser,deseru,desert)],tr_cod,std).
verb([v(desiderare,1,desider,desiderau,desiderat)],tr_cod,std).
verb([v(desilire,4,desili,desilu,desult)],intr,std).
verb([v(desinere,3,desin,desi,desit)],tr_cod,std).
verb([v(desperare,1,desper,desperau,desperat)],intr,std).
verb([v(despicere,5,despic,despex,despect)],tr_cod,std).
verb([v(destinare,1,destin,destinau,destinat)],tr_cod,std).
verb([v(destituere,3,destitu,destitu,destitut)],tr_cod,std).
verb([v(deterrere,2,deterre,deterru,deterrit)],tr_cod,std).
verb([v(detinere,2,detine,detinu,detent)],tr_cod,std).
verb([v(detrahere,3,detrah,detrax,detract)],tr_cod,std).
verb([v(deuenire,4,deueni,deuen,deuent)],intr,std).
verb([v(deuincere,3,deuinc,deuic,deuict)],tr_cod,std).
verb([v(deuorare,1,deuor,deuorau,deuorat)],tr_cod,std).
verb([v(deuouere,2,deuoue,deuou,deuot)],tr_cod,std).
verb([v(dicere,3,dic,dix,dict)],tr_inf,std).
verb([v(diffamare,1,diffam,diffamau,diffamat)],tr_cod,std).
verb([v(differre,3,xxx,distul,dilat)],tr_cod,std).
verb([v(differre,3,xxx,distul,dislat)],tr_cod,std).
verb([v(dignari,1,dign,dignat)],tr_cod,dep).
verb([v(diligere,3,dilig,dilex,dilect)],tr_cod,std).
verb([v(dimicare,1,dimic,dimicau,dimicat)],intr,std).
verb([v(diminuere,3,diminu,diminu,diminut)],tr_cod,std).
verb([v(dimittere,3,dimitt,dimis,dimiss)],tr_cod,std).
verb([v(dirigere,3,dirig,direx,direct)],tr_cod,std).
verb([v(diripere,5,dirip,diripu,dirept)],tr_cod,std).
verb([v(discedere,3,disced,discess,discess)],intr,std).
verb([v(discere,3,disc,didic,discit)],tr_cod,std).
verb([v(discernere,3,discern,discreu,discret)],tr_cod,std).
verb([v(dispergere,3,disperg,dispers,dispers)],tr_cod,std).
verb([v(disperire,4,xxx,disperi,disperit)],intr,std).
verb([v(disponere,3,dispon,disposu,disposit)],tr_cod,std).
verb([v(disputare,1,disput,disputau,disputat)],intr,std).
verb([v(dissentire,4,dissenti,dissens,dissens)],intr,std).
verb([v(disserere,3,disser,disseru,dissert)],intr,std).
verb([v(dissimulare,1,dissimul,dissimulau,dissimulat)],tr_cod,std).
verb([v(dissoluere,3,dissolu,dissolu,dissolut)],tr_cod,std).
verb([v(distribuere,3,distribu,distribu,distribut)],tr_cod_coi,std).
verb([v(diuidere,3,diuid,diuis,diuis)],tr_cod,std).
verb([v(docere,2,doce,docu, doct)],tr_cod_coi,std).
verb([v(dolere,2,dole,dolu,dolit)],intr,std).
verb([v(dolere,2,dole,dolu,xxx)],intr,std).
verb([v(domare,1,dom,domu,domit)],tr_cod,std).
verb([v(dominari,1,domin,dominat)],intr,dep).
verb([v(donare,1,don,donau,donat)],tr_cod_coi,std).
verb([v(dormire,4,dormi,dormiu,dormit)],intr,std).
verb([v(dubitare,1,dubit,dubitau,dubitat)],intr,std).
verb([v(ducere,3,duc,dux,duct)],tr_cod,std).
verb([v(edere_1,3,ed,ed,es)],tr_cod,std).
verb([v(edere_2,3,ed,edid,edit)],tr_cod,std).
verb([v(edere_3,3,ed,edid,edit)],tr_cod,std).
verb([v(edicere,3,edic,edix,edict)],tr_cod,std).
verb([v(educere,3,educ,edux,educt)],tr_cod,std).
verb([v(efficere,5,effic,effec,effect)],tr_cod,std).
verb([v(effringere,3,effring,effreg,effract)],tr_cod,std).
verb([v(effugere,5,effug,effug,xxx)],tr_cod,std).
verb([v(effundere,3,effund,effud,effus)],tr_cod,std).
verb([v(egredi,5,egred,egress)],intr,dep).
verb([v(eiicere,5,eiic,eiec,eiect)],tr_cod,std).  
verb([v(eligere,3,elig,eleg,elect)],tr_cod,std).
verb([v(emere,3,em,em,empt)],tr_cod,std).
verb([v(eminere,2,emine,eminu,xxx)],intr,std).
verb([v(emittere,3,emitt,emis,emiss)],tr_cod,std).
verb([v(enarrare,1,enarr,enarrau,enarrat)],tr_cod,std).
verb([v(eniti,3,enit,enix)],intr,dep).
verb([v(erigere,3,erig,erex,erect)],tr_cod,std).
verb([v(eripere,5,erip,eripu,erept)],tr_cod,std).  
verb([v(errare,1,err,errau,errat)],intr,std).
verb([v(erudire,4,erudi,erudiu,erudit)],tr_cod,std).
verb([v(erumpere,3,erump,erup,erupt)],intr,std).
verb([v(euadere,3,euad,euas,euas)],intr,std).
verb([v(euenire,4,eueni,euen,euent)],intr,std).
verb([v(euertere,3,euert,euert,euers)],tr_cod,std).
verb([v(euocare,1,euoc,euocau,euocat)],tr_cod,std).
verb([v(exagitare,1,exagit,exagitau,exagitat)],tr_cod,std).
verb([v(exardescere,3,exardesc,exars,exars)],intr,std).
verb([v(exaudire,4,exaudi,exaudiu,exaudit)],tr_cod,std).
verb([v(excedere,3,exced,excess,excess)],intr,std).
verb([v(excellere,3,excell,excellu,excels)],intr,std).
verb([v(excipere,5,excip,excep,except)],tr_cod,std).
verb([v(excitare,1,excit,excitau,excitat)],tr_cod,std).
verb([v(exclamare,1,exclam,exclamau,exclamat)],tr_cod,std).
verb([v(excludere,3,exclud,exclus,exclus)],tr_cod,std).
verb([v(excolere,3,excol,excolu,excult)],tr_cod,std).
verb([v(excusare,1,excus,excusau,excusat)],tr_cod,std).
verb([v(exercere,2,exerce,exercu,exercit)],tr_cod,std).
verb([v(exhaurire,4,exhauri,exhaus,exhaust)],tr_cod,std).
verb([v(exigere,3,exig,exeg,exact)],tr_cod,std).
verb([v(exire,4,xxx,exi,exit)],intr,std).
verb([v(exire,4,xxx,exiu,exit)],intr,std).       
verb([v(existimare,1,existim,existimau,existimat)],tr_inf,std).
verb([v(exoriri,4,exori,exort)],intr,dep).
verb([v(expectare,1,expect,expectau,expectat)],tr_cod,std).
verb([v(expedire,4,expedi,expediu,expedit)],tr_cod,std).
verb([v(expellere,3,expell,expepul,expuls)],tr_cod,std).
verb([v(experiri,4,experi,expert)],tr_cod,dep).
verb([v(explere,2,exple,expleu,explet)],tr_cod,std).
verb([v(explicare,1,explic,explicau,explicat)],tr_cod,std).
verb([v(explorare,1,explor,explorau,explorat)],tr_cod,std).
verb([v(exponere,3,expon,exposu,exposit)],tr_cod,std).
verb([v(exprimere,3,exprim,express,express)],tr_cod,std).
verb([v(exprobrare,1,exprobr,exprobrau,exprobrat)],tr_cod,std).
verb([v(expugnare,1,expugn,expugnau,expugnat)],tr_cod,std).
verb([v(exsequi,3,exsequ,exsecut)],tr_cod,dep).
verb([v(exsistere,3,exsist,exstit,exstit)],intr,std).
verb([v(exspectare,1,exspect,exspectau,exspectat)],tr_cod,std).
verb([v(exstinguere,3,exstingu,exstinx,exstinct)],tr_cod,std).
verb([v(exstruere,3,exstru,exstrux,exstruct)],tr_cod,std).
verb([v(exsulare,1,exsul,exsulau,exsulat)],intr,std).
verb([v(extendere,3,extend,extend,extens)],tr_cod,std).
verb([v(extrahere,3,extrah,extrax,extract)],tr_cod,std).
verb([v(fabricare,1,fabric,fabricau,fabricat)],tr_cod,std).
verb([v(facere,5,fac,fec,fact)],tr_cod,std).
verb([v(fallere,3,fall,fefell,fals)],tr_cod,std).
verb([v(fateri,2,fate,fass)],intr,dep).
verb([v(fateri,2,fate,fass)],tr_cod,dep).
verb([v(fatigare,1,fatig,fatigau,fatigat)],tr_cod,std).
verb([v(fauere,2,faue,fau,faut)],intr,std).
verb([v(ferire,4,feri,xxx,xxx)],tr_cod,std).
verb([v(ferre,3,xxx,tul,lat)],tr_cod,std).
verb([v(festinare,1,festin,festinau,festinat)],tr_cod,std).
verb([v(fidere,3,fid,xxx,xxx)],intr,std).
verb([v(fidere,3,xxx,fis)],intr,dep).
verb([v(figere,3,fig,fix,fix)],tr_cod,std).
verb([v(fingere,3,fing,finx,fict)],tr_cod,std).
verb([v(finire,4,fini,finiu,finit)],tr_cod,std).
verb([v(firmare,1,firm,firmau,firmat)],tr_cod,std).
verb([v(flagitare,1,flagit,flagitau,flagitat)],tr_cod,std).
verb([v(flere,2,fle,fleu,flet)],intr,std).
verb([v(flere,2,fle,fleu,flet)],tr_cod,std).
verb([v(florere,2,flore,floru,xxx)],intr,std).
verb([v(fluere,3,flu,flux,fluct)],intr,std).
verb([v(fluere,3,flu,flux,flux)],intr,std).
verb([v(fodere,5,fod,fod,foss)],tr_cod,std).
verb([v(formare,1,form,formau,format)],tr_cod,std).
verb([v(fouere,2,foue,fou,fot)],tr_cod,std).
verb([v(frangere,3,frang,freg,fract)],tr_cod,std).
verb([v(fremere,3,frem,fremu,fremit)],intr,std).
verb([v(frui,3,fru,fruct)],tr_cod,dep).
verb([v(fugare,1,fug,fugau,fugat)],tr_cod,std).
verb([v(fugere,5,fug,fug,fugit)],intr,std).
verb([v(fulgere,2,fulge,fuls,xxx)],intr,std).
verb([v(fundare,1,fund,fundau,fundat)],tr_cod,std).
verb([v(fundere,3,fund,fud,fus)],tr_cod,std).
verb([v(fungi,3,fung,funct)],intr,dep).
verb([v(gaudere,2,gaude,xxx,xxx)],intr,std).
verb([v(gaudere,2,xxx,gauis)],tr_cod,dep).
verb([v(gemere,3,gem,gemu,gemit)],intr,std).
verb([v(generare,1,gener,generau,generat)],tr_cod,std).
verb([v(gerere,3,ger,gess,gest)],tr_cod,std).
verb([v(gestare,1,gest,gestau,gestat)],tr_cod,std).
verb([v(gignere,3,gign,genu,genit)],tr_cod,std).
verb([v(gloriari,1,glori,gloriat)],intr,dep).
verb([v(gradi,5,grad,gress)],intr,dep).
verb([v(grassari,1,grass,grassat)],tr_cod,dep).
verb([v(gratulari,1,gratul,gratulat)],intr,dep).
verb([v(gubernare,1,gubern,gubernau,gubernat)],tr_cod,std).
verb([v(gustare,1,gust,gustau,gustat)],tr_cod,std).
verb([v(habere,2,habe,habu,habit)],tr_cod,std).
verb([v(habitare,1,habit,habitau,habitat)],tr_cod,std).
verb([v(haerere,2,haere,haes,haes)],intr,std).
verb([v(haurire,4,hauri,haus,haust)],tr_cod,std).
verb([v(honorare,1,honor,honorau,honorat)],tr_cod,std).
verb([v(horrere,2,horre,horru,xxx)],intr,std).
verb([v(horrere,2,horre,horru,xxx)],tr_cod,std).
verb([v(hortari,1,hort,hortat)],tr_cod,dep).
verb([v(iacere,2,iace,iacui,xxx)],intr,std).
verb([v(iacere,5,iac,iec,iact)],intr,std).
verb([v(iacere,5,iac,iec,iact)],tr_cod,std).
verb([v(iactare,1,iact,iactau,iactat)],tr_cod,std).
verb([v(ignorare,1,ignor,ignorau,ignorat)],tr_cod,std).
verb([v(ignoscere,3,ignosc,ignou,ignot)],tr_cod,std).
verb([v(illustrare,1,illustr,illustrau,illustrat)],tr_cod,std).
verb([v(imitari,1,imit,imitat)],tr_cod,dep).
verb([v(imminere,2,immine,xxx,xxx)],intr,std).
verb([v(immittere,3,immitt,immis,immiss)],tr_cod,std).
verb([v(impedire,4,impedi,impediu,impedit)],tr_cod,std).
verb([v(impellere,3,impell,impul,impuls)],tr_cod,std).
verb([v(imperare,1,imper,imperau,imperat)],intr,std).
verb([v(imperare,1,imper,imperau,imperat)],tr_cod,std).
verb([v(impetrare,1,impetr,impetrau,impetrat)],tr_cod,std).
verb([v(implere,2,imple,impleu,implet)],tr_cod,std).
verb([v(implicare,1,implic,implicau,implicat)],tr_cod,std).
verb([v(imponere,3,impon,imposu,imposit)],tr_cod,std).
verb([v(incedere,3,inced,incess,incess)],intr,std).
verb([v(incendere,3,incend,incend,incens)],tr_cod,std).
verb([v(inchoare,1,incho,inchoau,inchoat)],tr_cod,std).
verb([v(incidere,3,incid,incid,incas)],intr,std).
verb([v(incidere,3,incid,incid,xxx)],intr,std).
verb([v(incipere,5,incip,incep,incept)],tr_cod,std).
verb([v(incitare,1,incit,incitau,incitat)],tr_cod,std).
verb([v(includere,3,includ,inclus,inclus)],tr_cod,std).
verb([v(incolere,3,incol,incolu,incult)],tr_cod,std).
verb([v(incumbere,3,incumb,incubu,incubit)],intr,std).
verb([v(incusare,1,incus,incusau,incusat)],tr_cod,std).
verb([v(indagare,1,indag,indagau,indagat)],tr_cod,std).
verb([v(indicare,1,indic,indicau,indicat)],tr_cod,std).
verb([v(indicere,3,indic,indix,indict)],tr_cod_coi,std).
verb([v(inducere,3,induc,indux,induct)],tr_cod,std).
verb([v(induere,3,indu,indu,indut)],tr_cod,std).
verb([v(indulgere,2,indulge,induls,indult)],intr,std).
verb([v(ineptire,4,inepti,xxx,xxx)],intr,std).
verb([v(inesse,3,xxx,infu,xxx)],intr,std).
verb([v(inferre,3,xxx,intul,illat)],tr_cod_coi,std).
verb([v(inferre,3,xxx,intul,illat)],tr_cod,std).
verb([v(inficere,5,infic,infec,infect)],tr_cod,std).
verb([v(infigere,3,infig,infix,infict)],tr_cod,std).
verb([v(ingredi,5,ingred,ingress)],tr_cod,dep).
verb([v(inicere,5,inic,iniec,iniect)],tr_cod_coi,std).
verb([v(inire,4,xxx,ini,init)],tr_cod,std).
verb([v(inniti,3,innit,innix)],intr,dep).
verb([v(inquirere,3,inquir,inquisiu,inquisit)],intr,std).
verb([v(insanire,4,insani,insaniu,insanit)],intr,std).
verb([v(inscribere,3,inscrib,inscrips,inscript)],tr_cod,std).
verb([v(insequi,3,insequ,insecut)],tr_cod,dep).
verb([v(inserere,3,inser,inseru,insert)],tr_cod,std).
verb([v(insidiari,1,insidi,insidiat)],intr,dep).
verb([v(insistere,3,insist,instit,xxx)],intr,std).
verb([v(instare,1,inst,instit,xxx)],intr,std).
verb([v(instituere,3,institu,institu,institut)],tr_cod,std).
verb([v(instruere,3,instru,instrux,instruct)],tr_cod,std).
verb([v(intellegere,3,intelleg,intellex,intellect)],tr_cod,std).
verb([v(intendere,3,intend,intend,intent)],tr_cod,std).
verb([v(intercedere,3,interced,intercess,intercess)],intr,std).
verb([v(interdicere,3,interdic,interdix,interdict)],tr_cod_cplt,std).
verb([v(interficere,5,interfic,interfec,interfect)],tr_cod,std).
verb([v(interire,4,xxx,interi,interit)],intr,std).
verb([v(intermittere,3,intermitt,intermis,intermiss)],tr_cod,std).
verb([v(interponere,3,interpon,interposu,interposit)],tr_cod,std).
verb([v(interpretari,1,interpret,interpretat)],tr_cod,dep).
verb([v(interrogare,1,interrog,interrogau,interrogat)],tr_cod,std).
verb([v(intrare,1,intr,intrau,intrat)],tr_cod,std).
verb([v(intueri,2,intue,intuit)],tr_cod,dep).
verb([v(inuadere,3,inuad,inuas,inuas)],tr_cod,std).
verb([v(inuenire,4,inueni,inuen,inuent)],tr_cod,std).
verb([v(inuidere,2,inuide,inuid,inuis)],intr,std).
verb([v(inuitare,1,inuit,inuitau,inuitat)],tr_cod,std).
verb([v(inuoluere,3,inuolu,inuolu,inuolut)],tr_cod,std).
verb([v(irasci,3,irasc,irat)],intr,dep).
verb([v(ire,4,xxx,i,it)],intr,std).
verb([v(ire,4,xxx,iu,it)],intr,std).                               
verb([v(irrumpere,3,irrump,irrup,irrupt)],intr,std).
verb([v(iubere,2,iube,iuss,iuss)],tr_inf,std).
verb([v(iudicare,1,iudic,iudicau,iudicat)],tr_cod,std).
verb([v(iudicare,1,iudic,iudicau,iudicat)],tr_inf,std).
verb([v(iungere,3,iung,iunx,iunct)],tr_cod,std).
verb([v(iurare,1,iur,iurau,iurat)],intr,std).
verb([v(iurare,1,iur,iurau,iurat)],tr_cod,std).
verb([v(labi,3,lab,laps)],intr,dep).
verb([v(laborare,1,labor,laborau,laborat)],intr,std).
verb([v(lacessere,3,lacess,lacessiu,lacessit)],tr_cod,std).
verb([v(lacrimare,1,lacrim,lacrimau,lacrimat)],intr,std).
verb([v(laedere,3,laed,laes,laes)],tr_cod,std).
verb([v(laetari,1,laet,laetat)],intr,dep).
verb([v(largiri,4,largi,largit)],tr_cod,dep).
verb([v(latere,2,late,latu,xxx)],intr,std).
verb([v(lauare,1,lau,lau,laut)],tr_cod,std).
verb([v(laudare,1,laud,laudau,laudat)],tr_cod,std).
verb([v(legare,1,leg,legau,legat)],tr_cod,std).
verb([v(legere,3,leg,leg,lect)],tr_cod,std).
verb([v(lenire,4,leni,leniu,lenit)],tr_cod,std).
verb([v(leuare,1,leu,leuau,leuat)],tr_cod,std).
verb([v(liberare,1,liber,liberau,liberat)],tr_cod,std).
verb([v(ligare,1,lig,ligau,ligat)],tr_cod,std).
verb([v(linquere,3,linqu,liqu,lict)],tr_cod,std).
verb([v(litare,1,lit,litau,litat)],intr,std).
verb([v(locare,1,loc,locau,locat)],tr_cod,std).
verb([v(loqui,3,loqu,locut)],intr,dep).
verb([v(loqui,3,loqu,locut)],tr_cod,dep).
verb([v(lucere,2,luce,lux,xxx)],intr,std).
verb([v(luctari,1,luct,luctat)],intr,dep).
verb([v(ludere,3,lud,lus,lus)],intr,std).
verb([v(ludere,3,lud,lus,lus)],tr_cod,std).
verb([v(luere,3,lu,lu,lut)],tr_cod,std).
verb([v(lugere,2,luge,lux,luct)],tr_cod,std).
verb([v(lustrare,1,lustr,lustrau,lustrat)],tr_cod,std).
verb([v(macerare,1,macer,macerau,macerat)],tr_cod,std).
verb([v(mactare,1,mact,mactau,mactat)],tr_cod,std).
verb([v(maerere,2,maere,xxx,xxx)],intr,std).
verb([v(maledicere,3,maledic,maledix,maledict)],intr,std).
verb([v(mandare,1,mand,mandau,mandat)],tr_cod_coi,std).
verb([v(manducare,1,manduc,manducau,manducat)],tr_cod,std).
verb([v(manere,2,mane,mans,mans)],intr,std).
verb([v(maturare,1,matur,maturau,maturat)],tr_cod,std).
verb([v(maturare,1,matur,maturau,maturat)],tr,std).
verb([v(mederi,2,mede,xxx)],intr,dep).
verb([v(meditari,1,medit,meditat)],tr_cod,dep).
verb([v(meminisse,3,xxx,memin,xxx)],tr_cod,std).
verb([v(memorare,1,memor,memorau,memorat)],tr_cod,std).
verb([v(mentiri,4,menti,mentit)],intr,dep).
verb([v(merere,2,mere,meru,merit)],tr_cod,std).
verb([v(mereri,2,mere,merit)],tr_cod,dep).
verb([v(mergere,3,merg,mers,mers)],tr_cod,std).
verb([v(metere,3,met,messu,mess)],tr_cod,std).
verb([v(metiri,4,meti,mens)],tr_cod,dep).
verb([v(metuere,3,metu,metu,metut)],tr_cod,std).
verb([v(migrare,1,migr,migrau,migrat)],intr,std).
verb([v(minari,1,min,minat)],tr_cod_coi,dep).
verb([v(minuere,3,minu,minu,minut)],tr_cod,std).
verb([v(mirari,1,mir,mirat)],intr,dep).
verb([v(mirari,1,mir,mirat)],tr_cod,dep).
verb([v(miscere,2,misce,miscu,mixt)],tr_cod,std).
verb([v(misereri,2,misere,miserit)],intr,dep).
verb([v(mittere,3,mitt,mis,miss)],tr_cod_coi,std).
verb([v(mittere,3,mitt,mis,miss)],tr_cod,std).
verb([v(moderari,1,moder,moderat)],tr_cod,dep).
verb([v(moliri,4,moli,molit)],tr_cod,dep).
verb([v(mollire,4,molli,molliui,mollit)],tr_cod,std).
verb([v(monere,2,mone,monu,monit)],tr_cod,std).
verb([v(monstrare,1,monstr,monstrau,monstrat)],tr_cod_coi,std).
verb([v(morari,1,mor,morat)],intr,dep).
verb([v(morari,1,mor,morat)],tr_cod,dep).
verb([v(mori,5,mor,mortu)],intr,dep).
verb([v(mouere,2,moue,mou,mot)],tr_cod,std).
verb([v(mulcere,2,mulce,muls,muls)],tr_cod,std).
verb([v(munire,4,muni,muniu,munit)],tr_cod,std).
verb([v(mutare,1,mut,mutau,mutat)],tr_cod,std).
verb([v(nancisci,3,nancisc,nact)],tr_cod,dep).
verb([v(narrare,1,narr,narrau,narrat)],tr_cod_coi,std).
verb([v(narrare,1,narr,narrau,narrat)],tr_cod,std).
verb([v(nasci,3,nasc,nat)],intr,dep).
verb([v(natare,1,nat,natau,natat)],intr,std).
verb([v(nauigare,1,nauig,nauigau,nauigat)],intr,std).
verb([v(necare,1,nec,necau,necat)],tr_cod,std).
verb([v(negare,1,neg,negau,negat)],tr_inf,std).
verb([v(neglegere,3,negleg,neglex,neglect)],tr_cod,std).
verb([v(nescire,4,nesci,nesciu,nescit)],tr_cod,std).
verb([v(nescire,4,nesci,nesciu,nescit)],tr_inf,std).
verb([v(niti,3,nit,nis)],intr,dep).
verb([v(niti,3,nit,nix)],intr,dep).
verb([v(nocere,2,noce,nocu,nocit)],intr,std).
verb([v(nocere,2,noce,nocu,xxx)],intr,std).
verb([v(nominare,1,nomin,nominau,nominat)],tr_cod,std).
verb([v(noscere,3,nosc,nou,not)],tr_cod,std).
verb([v(notare,1,not,notau,notat)],tr_cod,std).
verb([v(nouare,1,nou,nouau,nouat)],tr_cod,std).
verb([v(nubere,3,nub,nups,nupt)],intr,std).
verb([v(nudare,1,nud,nudau,nudat)],tr_cod,std).
verb([v(numerare,1,numer,numerau,numerat)],tr_cod,std).
verb([v(nuntiare,1,nunti,nuntiau,nuntiat)],tr_inf,std).
verb([v(nutrire,4,nutri,nutriu,nutrit)],tr_cod,std).
verb([v(obicere,5,obic,obiec,obiect)],tr_cod_coi,std).
verb([v(obiectare,1,obiect,obiectau,obiectat)],tr_cod,std).
verb([v(obiicere,5,obiic,obiec,obiect)],tr_cod,std).  
verb([v(obire,4,xxx,obi,obit)],tr_cod,std).
verb([v(obliuisci,3,obliuisc,oblit)],tr_cod,dep).
verb([v(obniti,3,obnit,obnix)],intr,dep).
verb([v(oboedire,4,oboedi,oboediu,oboedit)],intr,std).
verb([v(obsecrare,1,obsecr,obsecrau,obsecrat)],tr_cod,std).
verb([v(obsequi,3,obsequ,obsecut)],intr,dep).
verb([v(obseruare,1,obseru,obseruau,obseruat)],tr_cod,std).
verb([v(obsidere,2,obside,obsed,obsess)],tr_cod,std).
verb([v(obstare,1,obst,obstit,xxx)],intr,std).
verb([v(obtemperare,1,obtemper,obtemperau,obtemperat)],intr,std).
verb([v(obtinere,2,obtine,obtinu,obtent)],tr_cod,std).
verb([v(occidere_1,3,occid,occid,occas)],intr,std).
verb([v(occidere_2,3,occid,occid,occis)],tr_cod,std).
verb([v(occulere,3,occul,occulu,occult)],tr_cod,std).
verb([v(occultare,1,occult,occultau,occultat)],tr_cod,std).
verb([v(occupare,1,occup,occupau,occupat)],tr_cod,std).
verb([v(occurrere,3,occurr,occurr,occurs)],intr,std).
verb([v(odisse,3,xxx,od,xxx)],tr_cod,std).
verb([v(offendere,3,offend,offend,offens)],tr_cod,std).
verb([v(offerre,3,xxx,obtul,oblat)],tr_cod_coi,std).
verb([v(offerre,3,xxx,obtul,oblat)],tr_cod,std).
verb([v(olfacere,5,olfac,olfec,olfact)],tr_cod,std).
verb([v(omittere,3,omitt,omis,omiss)],tr_cod,std).
verb([v(onerare,1,oner,onerau,onerat)],tr_cod,std).
verb([v(operire,4,operi,operu,opert)],tr_cod,std).
verb([v(opinari,1,opin,opinat)],tr_inf,dep).
verb([v(opperiri,4,opperi,oppert)],tr_cod,dep).
verb([v(opponere,3,oppon,opposu,opposit)],tr_cod_coi,std).
verb([v(opprimere,3,opprim,oppress,oppress)],tr_cod,std).
verb([v(oppugnare,1,oppugn,oppugnau,oppugnat)],tr_cod,std).
verb([v(optare,1,opt,optau,optat)],tr_cod,std).
verb([v(orare,1,or,orau,orat)],tr_cod,std).
verb([v(ordinare,1,ordin,ordinau,ordinat)],tr_cod,std).
verb([v(ordiri,4,ordi,ors)],tr_cod,dep).
verb([v(oriri,4,ori,ort)],intr,dep).
verb([v(oriri,5,ori,ort)],intr,dep).
verb([v(ornare,1,orn,ornau,ornat)],tr_cod,std).
verb([v(osculari,1,oscul,osculat)],tr_cod,dep).
verb([v(ostendere,3,ostend,ostend,ostent)],tr_cod_coi,std).
verb([v(ostendere,3,ostend,ostend,ostent)],tr_cod,std).
verb([v(ostentare,1,ostent,ostentau,ostentat)],tr_cod,std).
verb([v(pacare,1,pac,pacau,pacat)],tr_cod,std).
verb([v(pallere,2,palle,pallu,xxx)],intr,std).
verb([v(pandere,3,pand,pand,pans)],tr_cod,std).
verb([v(parare,1,par,parau,parat)],tr_cod,std).
verb([v(parcere,3,parc,peperc,pars)],intr,std).
verb([v(parcere,3,parc,peperc,pars)],tr_cod,std).
verb([v(parere_1,2,pare,paru,parit)],intr,std).
verb([v(parere_2,5,par,peper,part)],tr_cod,std).
verb([v(parere,2,pare,paru,xxx)],intr,std).
verb([v(parere,5,par,peper,part)],tr_cod,std).
verb([v(partiri,4,parti,partit)],tr_cod,dep).
verb([v(pascere,3,pasc,pau,past)],tr_cod,std).
verb([v(patefacere,5,patefac,patefec,patefact)],tr_cod,std).
verb([v(patere,2,pate,patu,xxx)],intr,std).
verb([v(pati,5,pat,pass)],tr_cod,dep).
verb([v(pauere,2,paue,pau,xxx)],intr,std).
verb([v(peccare,1,pecc,peccau,peccat)],intr,std).
verb([v(pellere,3,pell,pepul,puls)],tr_cod,std).
verb([v(pendere_1,2,pende,pepend,xxx)],intr,std).
verb([v(pendere_2,3,pend,pepend,pens)],tr_cod,std).
verb([v(peragere,3,perag,pereg,peract)],tr_cod,std).
verb([v(percipere,5,percip,percep,percept)],tr_cod,std).
verb([v(percutere,5,percut,percuss,percuss)],tr_cod,std).
verb([v(perdere,3,perd,perdid,perdit)],tr_cod,std).
verb([v(perducere,3,perduc,perdux,perduct)],tr_cod,std).
verb([v(perferre,3,xxx,pertul,perlat)],tr_cod,std).
verb([v(perficere,5,perfic,perfec,perfect)],tr_cod,std).
verb([v(perfundere,3,perfund,perfud,perfus)],tr_cod,std).
verb([v(pergere,3,perg,perrex,perrect)],intr,std).
verb([v(perire,4,xxx,peri,perit)],intr,std).
verb([v(permanere,2,permane,permans,permans)],intr,std).
verb([v(permittere,3,permitt,permis,permiss)],tr_cod_coi,std).
verb([v(permouere,2,permoue,permou,permot)],tr_cod,std).
verb([v(persequi,3,persequ,persecut)],tr_cod,dep).
verb([v(perspicere,5,perspic,perspex,perspect)],tr_cod,std).
verb([v(persuadere,2,persuade,persuas,persuas)],intr,std).
verb([v(perterrere,2,perterre,perterru,perterrit)],tr_cod,std).
verb([v(perturbare,1,perturb,perturbau,perturbat)],tr_cod,std).
verb([v(peruenire,4,perueni,peruen,peruent)],intr,std).
verb([v(petere,3,pet,petiu,petit)],tr_cod,std).
verb([v(placare,1,plac,placau,placat)],tr_cod,std).
verb([v(placere,2,place,placu,placit)],intr,std).
verb([v(placere,2,place,placu,placit)],tr_coi,std).
verb([v(plaudere,3,plaud,plaus,plaus)],intr,std).
verb([v(polliceri,2,pollice,pollicit)],tr_cod_coi,dep).
verb([v(polliceri,2,pollice,pollicit)],tr_cod,dep).
verb([v(ponere,3,pon,posu,posit)],tr_cod,std).
verb([v(populari,1,popul,populat)],tr_cod,dep).
verb([v(porrigere,3,porrig,porrex,porrect)],tr_cod,std).
verb([v(portare,1,port,portau,portat)],tr_cod,std).
verb([v(poscere,3,posc,poposc,xxx)],tr_cod,std).
verb([v(possidere,2,posside,possed,possess)],tr_cod,std).
verb([v(postulare,1,postul,postulau,postulat)],tr_cod,std).
verb([v(potiri,4,poti,potit)],tr_cod,dep).

verb([v(praebere,2,praebe,praebu,praebit)],tr_cod_coi,std).
verb([v(praebere,2,praebe,praebu,praebit)],tr_cod,std).
verb([v(praecedere,3,praeced,praecess,praecess)],tr_cod,std).
verb([v(praecipere,5,praecip,praecep,praecept)],tr_cod_coi,std).
verb([v(praedicare,1,praedic,praedicau,praedicat)],tr_cod,std).
verb([v(praedicere,3,praedic,praedix,praedict)],tr_inf,std).
verb([v(praeesse,3,xxx,praefu,xxx)],intr,std).
verb([v(praeferre,3,xxx,praetul,praelat)],tr_cod_coi,std).
verb([v(praeficere,5,praefic,praefec,praefect)],tr_cod_coi,std).
verb([v(praemittere,3,praemitt,praemis,praemiss)],tr_cod,std).
verb([v(praescribere,3,praescrib,praescrips,praescript)],tr_cod_coi,std).
verb([v(praestare,1,praest,praestit,praestat)],intr,std).
verb([v(praestare,1,praest,praestit,praestat)],tr_cod,std).
verb([v(praeterire,4,xxx,praeteri,praeterit)],tr_cod,std).
verb([v(precari,1,prec,precat)],intr,dep).
verb([v(precari,1,prec,precat)],tr_cod,dep).
verb([v(premere,3,prem,press,press)],tr_cod,std).
verb([v(probare,1,prob,probau,probat)],tr_cod,std).
verb([v(procedere,3,proced,process,process)],intr,std).
verb([v(proculcare,1,proculc,proculcau,proculcat)],tr_cod,std).
verb([v(procurare,1,procur,procurau,procurat)],tr_cod,std).
verb([v(prodere,3,prod,prodid,prodit)],tr_cod,std).
verb([v(prodesse,3,xxx,profu,xxx)],intr,std).
verb([v(producere,3,produc,produx,product)],tr_cod,std).
verb([v(proeliari,1,proeli,proeliat)],intr,dep).
verb([v(proficisci,3,proficisc,profect)],intr,dep).
verb([v(profiteri,2,profite,profess)],tr_cod,dep).
verb([v(profugere,5,profug,profug,xxx)],intr,std).
verb([v(progredi,5,progred,progress)],intr,dep).
verb([v(prohibere,2,prohibe,prohibu,prohibit)],tr_cod,std).
verb([v(proicere,5,proic,proiec,proiect)],tr_cod,std).
verb([v(promittere,3,promitt,promis,promiss)],tr_cod_coi,std).
verb([v(promittere,3,promitt,promis,promiss)],tr_cod,std).
verb([v(pronuntiare,1,pronunti,pronuntiau,pronuntiat)],tr_cod,std).
verb([v(properare,1,proper,properau,properat)],intr,std).
verb([v(proponere,3,propon,proposu,proposit)],tr_cod_coi,std).
verb([v(proponere,3,propon,proposu,proposit)],tr_cod,std).
verb([v(prosequi,3,prosequ,prosecut)],tr_cod,dep).
verb([v(prospicere,5,prospic,prospex,prospect)],tr_cod,std).
verb([v(prouidere,2,prouide,prouid,prouis)],tr_cod,std).
verb([v(prouocare,1,prouoc,prouocau,prouocat)],tr_cod,std).
verb([v(pudere,2,pude,pudu,pudit)],tr_cod,std).
verb([v(pugnare,1,pugn,pugnau,pugnat)],intr,std).
verb([v(punire,4,puni,puniu,punit)],tr_cod,std).
verb([v(putare,1,put,putau,putat)],tr_inf,std).
verb([v(quaerere,3,quaer,quaesi,quaesit)],tr_cod,std).
verb([v(quaerere,3,quaer,quaesiu,quaesit)],tr_cod,std).
verb([v(quatere,5,quat,xxx,quass)],tr_cod,std).
verb([v(queri,3,quer,quest)],tr_cod,dep).
verb([v(quiescere,3,quiesc,quieu,quiet)],intr,std).
verb([v(rapere,5,rap,rapu,rapt)],tr_cod,std).
verb([v(recedere,3,reced,recess,recess)],intr,std).
verb([v(recipere,5,recip,recep,recept)],tr_cod,std).
verb([v(recitare,1,recit,recitau,recitat)],tr_cod,std).
verb([v(recognoscere,3,recognosc,recognou,recognit)],tr_cod,std).
verb([v(recreare,1,recre,recreau,recreat)],tr_cod,std).
verb([v(recubare,1,recub,recubau,recubat)],intr,std).
verb([v(recusare,1,recus,recusau,recusat)],tr_cod,std).
verb([v(reddere,3,redd,reddid,reddit)],tr_cod_coi,std).
verb([v(reddere,3,redd,reddid,reddit)],tr_cod,std).
verb([v(redigere,3,redig,redeg,redact)],tr_cod,std).
verb([v(redimere,3,redim,redem,redempt)],tr_cod,std).
verb([v(redire,4,xxx,redi,redit)],intr,std).
verb([v(reducere,3,reduc,redux,reduct)],tr_cod,std).
verb([v(referre,3,xxx,rettul,relat)],tr_cod_coi,std).
verb([v(referre,3,xxx,rettul,relat)],tr_cod,std).
verb([v(reficere,5,refic,refec,refect)],tr_cod,std).
verb([v(regere,3,reg,rex,rect)],tr_cod,std).
verb([v(regnare,1,regn,regnau,regnat)],intr,std).
verb([v(reicere,5,reic,reiec,reiect)],tr_cod,std).
verb([v(relinquere,3,relinqu,reliqu,relict)],tr_cod,std).
verb([v(remanere,2,remane,remans,remans)],intr,std).
verb([v(remittere,3,remitt,remis,remiss)],tr_cod,std).
verb([v(remouere,2,remoue,remou,remot)],tr_cod,std).
verb([v(renouare,1,renou,renouau,renouat)],tr_cod,std).
verb([v(renuntiare,1,renunti,renuntiau,renuntiat)],tr_cod_coi,std).
verb([v(repellere,3,repell,reppul,repuls)],tr_cod,std).
verb([v(reperire,4,reperi,reper,repert)],tr_cod,std).
verb([v(repetere,3,repet,repetiu,repetit)],tr_cod,std).
verb([v(reponere,3,repon,reposu,reposit)],tr_cod,std).
verb([v(reprehendere,3,reprehend,reprehend,reprehens)],tr_cod,std).
verb([v(reprimere,3,reprim,repress,repress)],tr_cod,std).
verb([v(repudiare,1,repudi,repudiau,repudiat)],tr_cod,std).
verb([v(requirere,3,requir,requisiu,requisit)],tr_cod,std).
verb([v(reri,2,re,rat)],tr_inf,dep).
verb([v(resistere,3,resist,restit,xxx)],intr,std).
verb([v(resistere,3,resist,restit,xxx)],tr_coi,std).
verb([v(respicere,5,respic,respex,respect)],tr_cod,std).
verb([v(respondere,2,responde,respond,respons)],tr_cod,std).
verb([v(respondere,2,responde,respond,respons)],tr_inf,std).
verb([v(restituere,3,restitu,restitu,restitut)],tr_cod_coi,std).
verb([v(restituere,3,restitu,restitu,restitut)],tr_cod,std).
verb([v(retinere,2,retine,retinu,retent)],tr_cod,std).
verb([v(reuerti,3,reuert,reuers)],intr,dep).
verb([v(reuocare,1,reuoc,reuocau,reuocat)],tr_cod,std).
verb([v(reuertere,3,reuert,reuert,reuers)],tr_cod,std).
verb([v(ridere,2,ride,ris,ris)],intr,std).
verb([v(ridere,2,ride,ris,ris)],tr_cod,std).
verb([v(rogare,1,rog,rogau,rogat)],tr_cod,std).
verb([v(ruere,3,ru,ru,rut)],intr,std).
verb([v(rumpere,3,rump,rup,rupt)],tr_cod,std).
verb([v(sacrificare,1,sacrific,sacrificau,sacrificat)],tr_cod_coi,std).
verb([v(saeuire,4,saeui,saeuiu,saeuit)],intr,std).
verb([v(saluere,2,salue,xxx,xxx)],intr,std).
verb([v(salutare,1,salut,salutau,salutat)],tr_cod,std).
verb([v(sanare,1,san,sanau,sanat)],tr_cod,std).
verb([v(sancire,4,sanci,sanx,sanct)],tr_cod,std).
verb([v(sapere,5,sap,sapiu,xxx)],intr,std).
verb([v(satisfacere,5,satisfac,satisfec,satisfact)],intr,std).
verb([v(satisfacere,5,satisfac,satisfec,satisfact)],tr_cod,std).
verb([v(scindere,3,scind,scid,sciss)],tr_cod,std).
verb([v(scire,4,sci,sciu,scit)],tr_inf,std).
verb([v(scribere,3,scrib,scrips,script)],tr_cod,std).
verb([v(secare,1,sec,secu,sect)],tr_cod,std).
verb([v(secedere,3,seced,secess,secess)],intr,std).
verb([v(secernere,3,secern,secreu,secret)],tr_cod,std).
verb([v(sedare,1,sed,sedau,sedat)],tr_cod,std).
verb([v(sedere,2,sede,sed,sess)],intr,std).
verb([v(segregare,1,segreg,segregau,segregat)],tr_cod,std).
verb([v(sentire_1,4,senti,sens,sens)],tr_cod,std).                         
verb([v(sentire_2,4,senti,sens,sens)],intr,std).                           
verb([v(sentire,4,senti,sens,sens)],tr_inf,std).
verb([v(sepelire,4,sepeli,sepeliu,sepult)],tr_cod,std).
verb([v(sequi_1,3,sequ,secut)],intr,dep).
verb([v(sequi_2,3,sequ,secut)],tr_cod,dep).
verb([v(sequi,3,sequ,secut)],tr_cod,dep).
verb([v(serere_1,3,ser,seu,sat)],tr_cod,std).
verb([v(serere_2,3,ser,seru,sert)],tr_cod,std).
verb([v(serpere,3,serp,serps,xxx)],intr,std).
verb([v(seruare,1,seru,seruau,seruat)],tr_cod,std).
verb([v(seruire,4,serui,seruiu,seruit)],intr,std).
verb([v(signare,1,sign,signau,signat)],tr_cod,std).
verb([v(significare,1,signific,significau,significat)],tr_inf,std).
verb([v(silere,2,sile,silu,xxx)],intr,std).
verb([v(simulare,1,simul,simulau,simulat)],tr_cod,std).
verb([v(sinere,3,sin,siu,sit)],tr_inf,std).
verb([v(sistere,3,sist,stit,stat)],tr_cod,std).
verb([v(sociare,1,soci,sociau,sociat)],tr_cod,std).
verb([v(solere,2,sole,xxx,xxx)],tr_cod,std).
verb([v(solere,2,sole,xxx,xxx)],tr_inf,std).
verb([v(solere,2,xxx,solit)],tr_cod,dep).
verb([v(solere,2,xxx,solit)],tr_inf,dep).
verb([v(sollicitare,1,sollicit,sollicitau,sollicitat)],tr_cod,std).
verb([v(soluere,3,solu,solu,solut)],tr_cod,std).
verb([v(sonare,1,son,sonau,sonat)],tr_cod,std).
verb([v(spargere,3,sparg,spars,spars)],tr_cod,std).
verb([v(spectare,1,spect,spectau,spectat)],tr_cod,std).
verb([v(sperare,1,sper,sperau,sperat)],tr_cod,std).
verb([v(sperare,1,sper,sperau,sperat)],tr_inf,std).
verb([v(spernere,3,spern,spreu,spret)],tr_cod,std).
verb([v(spirare,1,spir,spirau,spirat)],intr,std).
verb([v(spoliare,1,spoli,spoliau,spoliat)],tr_cod,std).
verb([v(spondere,2,sponde,spopond,spons)],tr_cod,std).
verb([v(stare,1,st,stet,stat)],intr,std).
verb([v(statuere,3,statu,statu,statut)],tr_cod,std).
verb([v(sternere,3,stern,strau,strat)],tr_cod,std).
verb([v(stringere,3,string,strinx,strict)],tr_cod,std).
verb([v(studere,2,stude,studu,xxx)],intr,std).
verb([v(studere,2,stude,studu,xxx)],tr_cod_dat,std).
verb([v(suadere,2,suade,suas,suas)],tr_cod_coi,std).
verb([v(subducere,3,subduc,subdux,subduct)],tr_cod,std).
verb([v(subicere,5,subic,subiec,subiect)],tr_cod_coi,std).
verb([v(subigere,3,subig,subeg,subact)],tr_cod,std).
verb([v(subire,4,xxx,subi,subit)],intr,std).
verb([v(subire,4,xxx,subi,subit)],tr_cod,std).
verb([v(subleuare,1,subleu,subleuau,subleuat)],tr_cod,std).
verb([v(submittere,3,submitt,submis,submiss)],tr_cod,std).
verb([v(subsequi,3,subsequ,subsecut)],tr_cod,dep).
verb([v(subuenire,4,subueni,subuen,subuent)],intr,std).
verb([v(succedere,3,succed,success,success)],intr,std).
verb([v(succurrere,3,succurr,succurr,succurs)],intr,std).
verb([v(sudare,1,sud,sudau,sudat)],intr,std).
verb([v(sufficere,5,suffic,suffec,suffect)],intr,std).
verb([v(sumere,3,sum,sumps,sumpt)],tr_cod,std).
verb([v(superare,1,super,superau,superat)],tr_cod,std).
verb([v(superesse,3,xxx,superfu,xxx)],intr,std).
verb([v(supplicare,1,supplic,supplicau,supplicat)],intr,std).
verb([v(supprimere,3,supprim,suppress,suppress)],tr_cod,std).                
verb([v(surgere,3,surg,surrex,surrect)],intr,std).
verb([v(suscipere,5,suscip,suscep,suscept)],tr_cod,std).
verb([v(suspendere,3,suspend,suspend,suspens)],tr_cod_coi,std).
verb([v(suspicari,1,suspic,suspicat)],tr_inf,dep).
verb([v(sustinere,2,sustine,sustinu,sustent)],tr_cod,std).
verb([v(tacere,2,tace,tacu,tacit)],intr,std).
verb([v(tangere,3,tang,tetig,tact)],tr_cod,std).
verb([v(tardare,1,tard,tardau,tardat)],intr,std).
verb([v(tardare,1,tard,tardau,tardat)],tr_cod,std).
verb([v(tegere,3,teg,tex,tect)],tr_cod,std).
verb([v(temnere,3,temn,temps,tempt)],tr_cod,std).
verb([v(temperare,1,temper,temperau,temperat)],tr_cod,std).
verb([v(temptare,1,tempt,temptau,temptat)],tr_cod,std).
verb([v(tendere,3,tend,tetend,tens)],tr_cod,std).
verb([v(tendere,3,tend,tetend,tent)],tr_cod,std).
verb([v(tenere,2,tene,tenu,tent)],tr_cod,std).
verb([v(tentare,1,tent,tentau,tentat)],tr_cod,std).
verb([v(tenuare,1,tenu,tenuau,tenuat)],tr_cod,std).
verb([v(terere,3,ter,triu,trit)],tr_cod,std).
verb([v(tergere,2,terge,ters,ters)],tr_cod,std).
verb([v(terrere,2,terre,terru,territ)],tr_cod,std).
verb([v(testari,1,test,testat)],tr_cod,dep).
verb([v(texere,3,tex,texu,text)],tr_cod,std).
verb([v(timere,2,time,timu,xxx)],tr_cod,std).
verb([v(tingere,3,ting,tinx,tinct)],tr_cod,std).
verb([v(tolerare,1,toler,tolerau,tolerat)],tr_cod,std).
verb([v(tollere,3,toll,sustul,sublat)],tr_cod,std).
verb([v(torquere,2,torque,tors,tort)],tr_cod,std).
verb([v(tradere,3,trad,tradid,tradit)],tr_cod_coi,std).
verb([v(tradere,3,trad,tradid,tradit)],tr_inf,std).
verb([v(traducere,3,traduc,tradux,traduct)],tr_cod,std).
verb([v(trahere,3,trah,trax,tract)],tr_cod,std).
verb([v(traicere,5,traic,traiec,traiect)],tr_cod,std).
verb([v(transducere,3,transduc,transdux,transduct)],tr_cod,std).
verb([v(transferre,3,xxx,transtul,translat)],tr_cod,std).
verb([v(transire,4,xxx,transi,transit)],tr_cod,std).
verb([v(tremere,3,trem,tremu,xxx)],intr,std).
verb([v(tribuere,3,tribu,tribu,tribut)],tr_cod_coi,std).
verb([v(triumphare,1,triumph,triumphau,triumphat)],intr,std).
verb([v(trucidare,1,trucid,trucidau,trucidat)],tr_cod,std).
verb([v(tueri,2,tue,tuit)],tr_cod,dep).
verb([v(turbare,1,turb,turbau,turbat)],tr_cod,std).
verb([v(uacare,1,uac,uacau,uacat)],intr,std).
verb([v(uadere,3,uad,uas,xxx)],intr,std).
verb([v(uagari,1,uag,uagat)],intr,dep).
verb([v(ualere,2,uale,ualu,ualit)],intr,std).
verb([v(ualere,2,uale,ualu,xxx)],intr,std).
verb([v(uallare,1,uall,uallau,uallat)],tr_cod,std).
verb([v(uastare,1,uast,uastau,uastat)],tr_cod,std).
verb([v(uehere,3,ueh,uex,uect)],tr_cod,std).
verb([v(uendere,3,uend,uendid,uendit)],tr_cod_coi,std).
verb([v(uenerari,1,uener,uenerat)],intr,dep).
verb([v(uenerari,1,uener,uenerat)],tr_cod,dep).
verb([v(uenire,4,ueni,uen,uent)],intr,std).
verb([v(uereri,2,uere,uerit)],tr_cod,dep).
verb([v(uersari,1,uers,uersat)],intr,dep).
verb([v(uertere,3,uert,uert,uers)],tr_cod,std).
verb([v(uesperascere,3,uesperasc,uesperau,xxx)],intr,std).
verb([v(uestire,4,uesti,uestiu,uestit)],tr_cod,std).
verb([v(uetare,1,uet,uetau,uetat)],tr_cod,std).
verb([v(uetare,1,uet,uetu,uetit)],tr_inf,std).
verb([v(uexare,1,uex,uexau,uexat)],tr_cod,std).
verb([v(uidere,2,uide,uid,uis)],tr_cod,std).
verb([v(uideri,2,uide,uis)],intr,dep).
verb([v(uigere,2,uige,uigu,xxx)],intr,std).
verb([v(uigilare,1,uigil,uigilau,uigilat)],intr,std).
verb([v(uincere,3,uinc,uic,uict)],tr_cod,std).
verb([v(uincire,4,uinci,uinx,uinct)],tr_cod,std).
verb([v(uindicare,1,uindic,uindicau,uindicat)],tr_cod,std).
verb([v(uiolare,1,uiol,uiolau,uiolat)],tr_cod,std).
verb([v(uisere,3,uis,uis,uis)],tr_cod,std).
verb([v(uitare,1,uit,uitau,uitat)],tr_cod,std).
verb([v(uiuere,3,uiu,uix,uict)],intr,std).
verb([v(ulcisci,3,ulcisc,ult)],tr_cod,dep).
verb([v(uocare,1,uoc,uocau,uocat)],tr_cod,std).
verb([v(uolare,1,uol,uolau,uolat)],intr,std).
verb([v(uoluere,3,uolu,uolu,uolut)],tr_cod,std).
verb([v(uomere,3,uom,uomu,uomit)],intr,std).
verb([v(uouere,2,uoue,uou,uot)],tr_cod,std).
verb([v(urere,3,ur,uss,ust)],tr_cod,std).
verb([v(urgere,2,urge,urs,xxx)],tr_cod,std).
verb([v(usurpare,1,usurp,usurpau,usurpat)],tr_cod,std).
% verb([v(uti,3,ut,us)],tr_cod_abl,dep).
verb([v(uti,3,ut,us)],tr_cod,dep).
verb([v(uulnerare,1,uulner,uulnerau,uulnerat)],tr_cod,std).


verb([v(aux,posse,possum,potes,potest,possumus,potestis,possunt,
            possim,possis,possit,possimus,possitis,possint,
            poteram,poteras,poterat,poteramus,poteratis,poterant,
            potero,poteris,poterit,poterimus,poteritis,poterunt,
            possem,posses,posset,possemus,possetis,possent,
            posse,potu)],tr_inf_no_subj,std).
verb([v(aux,uelle,uolo,uis,uult,uolumus,uultis,uolunt,
        uelim,uelis,uelit,uelimus,uelitis,uelint,
        uolebam,uolebas,uolebat,uolebamus,uolebatis,uolebant,
        uolam,uoles,uolet,uolemus,uoletis,uolent,
        uellem,uelles,uellet,uollemus,uolletis,uollent,
        uelle,uolu)],tr_inf_no_subj,std).
verb([v(aux,nolle,nolo,xxx,xxx,nolumus,xxx,nolunt,
        nolim,nolis,nolit,nolimus,nolitis,nolint,
        nolebam,nolebas,nolebat,nolebamus,nolebatis,nolebant,
        xxx,xxx,xxx,xxx,xxx,xxx,
        nollem,nolles,nollet,nollemus,nolletis,nollent,
        nolle,nolu)],tr_inf_no_subj,std).
verb([v(aux,malle,malo,mauis,mauult,malumus,mauultis,malunt,
        malim,malis,malit,malimus,malitis,malint,
        malebam,malebas,malebat,malebamus,malebatis,malebant,
        xxx,xxx,xxx,xxx,xxx,xxx,
        mallem,malles,mallet,mallemus,malletis,mallent,
        malle,malu)],tr_inf_no_subj,std).
verb([v(aux,fieri,fio, fis,fit,fimus, fitis, fiunt,
        fiam, fias, fiat, fiamus, fiatis, fiant,
        fiebam,fiebas,fiebat,fiebamus,fiebatis,fiebant,
        fiam,fies,fiet,fiemus,fietis,fient,
        fierem,fieres,fieret,fieremus,fieretis,fierent,
        fieri,xxx)],vpred,std).


verb([v(imp,decet,decet,deceat,decebat,decebit,deceret,decere,decu)],vimp,std).
verb([v(imp,oportet,oportet,oporteat,oportebat,oportebit,oporteret,oportere,oportu)],vimp,std).
verb([v(imp,paenitet,paenitet,paeniteat,paenitebat,paenitebit,paeniteret,paenitere,paenitu)],vimp,std).
verb([v(imp,pertinet,pertinet,pertineat,pertinebat,pertinebit,pertineret,pertinere,pertinu)],vimp,std).
verb([v(imp,placet,placet,placeat,placebat,placebit,placeret,placere,placu)],vimp,std).
verb([v(imp,libet,libet,libeat,libebat,libebit,liberet,libere,libu)],vimp,std).
verb([v(imp,licet,licet,liceat,licebat,licebit,liceret,licere,licu)],vimp,std).
verb([v(imp,iuuat,iuuat,iuuet,iuuabat,iuuabit,iuuaret,iuuare,iuu)],vimp,std).
verb([v(imp,constat,constat,constet,constabat,constabit,constaret,constare,constit)],vimp,std).
verb([v(imp,fugit,fugit,fugiat,fugiebat,fugiet,fugeret,fugere,fug)],vimp,std).
verb([v(imp,fallit,fallit,fallat,fallebat,fallet,falleret,fallere,fefell)],vimp,std).
verb([v(imp,interest,interest,intersit,intererat,intererit,interesset,interesse,interfu)],vimp,std).

verb([v(esse,3,xxx,fu,xxx)],v_esse,std).


*/


/*

%%%%%%%%%%%%%%%%%%%
% VERB TEMPLATES
%%%%%%%%%%%%%%%%%%%

only some of the most frequent arg patterns are catered for in the following list

Intransitives with human subject
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).

Intransitives no constraint
%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).

Intransitive with infinitive cplt
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).


Intransitives with prep cplt (prep specified) and human subject
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:PREP]]])]).

prep unspecified
%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[]]])]).



Simple transitive verbs with human subject
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[
             ws(v_v,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).

human OBJECT
%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]]])]).


with human dative object and human subject
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:dat]]])]).


Transitive with prep cplt and human subject
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:PREP]] ])]).


ab/ex alternative
%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex])]] ])]).



tr with adjunct with specified CASE
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


lexarg(Xre,
       arglist:[ws(v_v,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:CASE]]])]).




verbs with nonfinite_i object (and human subject)
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% nonfinite_i : infinitives without subject : servare pacem vs ciceronem pacem servare 
% where ciceronem is subject and pacem object, which is bare nonfinite 

lexarg(Xre,
       arglist:[ws(v_v,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).


transitive with NP object or indirect question
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(v_v,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,
                       constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]])]).


with indirect object
%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[thing]]]])]).


with indirect object alone (human)
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]]])]).

with double acc
%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[abstract]]]])]).


object and object cplt
%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[
         % adj as object_cplt
                ws(v_v,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, type:std]]]),

         % np as object_cplt
                 ws(v_v,tr_cod_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       object_cplt:[type:np,oblig:yes,constraints:[class:common,case:acc]]])]).


alternance
%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]]]),

                 ws(v_v,tr_cod_prep_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       prep_cplt:[type:pp,oblig:no,constraints:[case:acc,sem:[hum], prep:ad]]])]).



acc cum infinitive
%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).


with indirect object and finite clause object
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
lexarg(Xre,
       arglist:[ws(v_v,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:acc]],
                      object:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:or([ne,ut])]]])]).

with finite clause arg
%%%%%%%%%%%%%%%%%%%%%%%%

lexarg(Xre,
       arglist:[ws(v_v,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:or([ne,ut])]]])]).



%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


prep_cplt:[type:pp,oblig:no,constraints:[prep:PREP]]

prep_cplt:[type:pp,oblig:yes,constraints:[]]

prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex])]]
prep_cplt:[type:pp,oblig:yes,constraints:[prep:or([ad,in]), case:acc]]


object:[type:pred,oblig:yes,constraints:[type:nonfinite]]
object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]
object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]

object:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:or([ne,ut])]]

object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]



object:[type:np,oblig:yes,constraints:[sem:[hum],case:dat]]
object:[type:np,oblig:yes,constraints:[case:abl]]


i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]]
i_object:[type:np,oblig:no,constraints:[sem:[hum],case:dat]]

object:[type:np,oblig:yes,constraints:[case:acc]],
object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, type:std]]

object:[type:np,oblig:yes,constraints:[case:acc]],
object_cplt:[type:np,oblig:yes,constraints:[class:common,case:acc]]



*/


%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% FRAMES
%%%%%%%%


% ABDICARE
lexarg(abdicare,
       arglist:[ws(abdico_resign_disown,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(abdico_resign_from,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% ABDUCERE
lexarg(abducere,
       arglist:[ws(abduco_lead_away,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% ABESSE
lexarg(abesse,
       arglist:[ws(absum_be_absent,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% ABHORRERE
lexarg(abhorrere,
       arglist:[ws(abhorreo_detest,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ab]]])]).



% ABIRE
lexarg(abire,
       arglist:[ws(abeo_depart,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex,de]),case:abl]]])]).



% ABROGARE
lexarg(abrogare,
       arglist:[ws(abrogo_repeal,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% ABSCIDERE
lexarg(abscidere,
       arglist:[ws(abscido_cut_off,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% ABSOLUERE
lexarg(absoluere,
       arglist:[ws(absoluo_acquit,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:gen]]]),

                ws(absoluo_complete,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).	



% ABSTINERE
lexarg(abstinere,
       arglist:[ws(abstineo_abstain_from,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ab,case:abl]]]),

                ws(abstineo_refrain_from,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% ABSUMERE
lexarg(absumere,
       arglist:[ws(absumo_consume,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ABUNDARE
lexarg(abundare,
       arglist:[ws(abundo_abound_in,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% ABUTI
lexarg(abuti,
       arglist:[ws(abutor_misuse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:yes,constraints:[case:abl]]])]).



% ACCEDERE
lexarg(accedere,
       arglist:[ws(accedo_assent,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:yes,constraints:[case:dat]]])]).



% ACCENDERE
lexarg(accendere,
       arglist:[ws(accendo_inflame,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ACCIDERE
lexarg(accidere,
       arglist:[ws(accidere_happen,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% ACCIPERE
% Rex accepit dona ab hostibus.
lexarg(accipere,
       arglist:[ws(accipio_receive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex])]] ])]).



% ACCUSARE
lexarg(accusare,
       arglist:[ws(accuso_accuse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:gen]]])]).					  



% ACQUIRERE
lexarg(acquirere,
       arglist:[ws(acquiro_acquire,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% ADDERE
lexarg(addere,
       arglist:[ws(addo_add,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]), case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% ADDUCERE
% Cupiditate regni adductus nouis rebus studebat. (Caesar, De Bello Gallico)
	lexarg(adducere,
        arglist:[ws(adduco_drive,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                     prep_cplt:[type:pp,oblig:no,constraints:[]]])]).



% ADESSE
 lexarg(adesse,
     arglist:[ ws(adsum_assist,intr,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[]],
                       predicative:[type:np,oblig:no,constraints:[case:nom,class:common]],
                       cplt:[type:np,oblig:yes,constraints:[case:dat]]]),

              ws(adsum_be_present,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in]]])]).



% ADFINGERE
lexarg(adfingere,
       arglist:[ws(adfingo_impute,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[abstract]]]])]).



% ADHIBERE
lexarg(adhibere,
       arglist:[ws(adhibeo_use,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad]), case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in, case:abl]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]]),

                ws(adhibeo_use_as,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]],
                      object_cplt:[type:np,oblig:yes,constraints:[lex:or([patronus,dux,arbiter]),case:acc]]])]).



% ADICERE
lexarg(adicere,
       arglist:[ws(adicio_add,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ADIMERE
lexarg(adimere,
       arglist:[ws(adimo_deprive,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ADIPISCI
lexarg(adipisci,
       arglist:[
             ws(adipiscor_obtain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% ADIRE
lexarg(adire,
       arglist:[ws(adeo_go_to,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]]),

                ws(adeo_approach,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ADIUNGERE
lexarg(adiungere,
       arglist:[ws(adiungo_join_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% ADIUUARE
lexarg(adiuuare,
       arglist:[ws(adiuuo_help,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% ADMINISTRARE
lexarg(administrare,
       arglist:[ws(administro_manage,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).	



% ADMIRARI
lexarg(admirari,
       arglist:[ws(admiror_admire,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(admiror_wonder_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).		



% ADMITTERE
lexarg(admittere,
       arglist:[ws(admitto_admit,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).		



% ADMONERE
lexarg(admonere,
       arglist:[ws(admoneo_warn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]]),

                ws(admoneo_warn_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% ADORARE
lexarg(adorare,
       arglist:[ws(adoro_worship,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ADORIRI
lexarg(adoriri,
       arglist:[ws(adorior_attack,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).															  					  			  			  				  



% ADSCRIBERE
lexarg(adscribere,
       arglist:[ws(adscribo_ascribe,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% ADUENIRE
lexarg(aduenire,
       arglist:[ws(aduenire_happen,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% ADVERTERE
lexarg(aduertere,
       arglist:[ws(aduerto_notice,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ADULARE
lexarg(adulare,
       arglist:[ws(adulo_flatter,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% ADUOCARE
lexarg(aduocare,
       arglist:[ws(aduoco_summon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% AEDIFICARE
lexarg(aedificare,
       arglist:[ws(aedifico_build,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% AEQUARE
lexarg(aequare,
       arglist:[ws(aequo_equal,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% AESTIMARE
lexarg(aestimare,
       arglist:[ws(aestimo_value,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:or([gen,abl])]]])]).



% AFFERRE
lexarg(afferre,
       arglist:[ws(affero_bring,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% AFFICERE
lexarg(afficere,
       arglist:[ws(afficio_provide,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% AFFIRMARE
lexarg(affirmare,
       arglist:[ws(affirmo_assert_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(affirmo_affirm,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% AFFLIGERE
lexarg(affligere,
       arglist:[
             ws(adfligo_strike,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% AGERE
% Rem age.
% Ausus est in ecclesia tua agere negotium procurandi fructus mortis.
lexarg(agere,
       arglist:[ ws(negotium_ago_take_care_of_IDIOM,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, lex:negotium]],
                      object_cplt:[type:pred, oblig:yes,constraints:[local_case:gen,type:gerund]] ]),

                ws(gratias_ago_thank_IDIOM,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, lex:gratia]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]] ]),
                     
                ws(ago_be,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in]] ]),

                ws(ago_do,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]] ])]).



% AGGREDI
lexarg(aggredi,
       arglist:[ws(aggredior_attack,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% AGITARE
lexarg(agitare,
       arglist:[ws(agito_deliberate,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:de]]])]).



% AGNOSCERE
lexarg(agnoscere,
       arglist:[ws(agnosco_recognize,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ALERE
 lexarg(alere,
       arglist:[
             ws(alo_nourish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      arg:[type:np,oblig:no,constraints:[case:abl]]])]). 



% ALIENARE
lexarg(alienare,
       arglist:[ws(alieno_estrange,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% ALLOQUI
lexarg(alloqui,
       arglist:[ws(alloquor_address,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% AMARE
% Regina deam amat.
lexarg(amare,
       arglist:[
             ws(amo_love,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% AMBULARE
% Ambulo in horto.
lexarg(ambulare,
       arglist:[ws(ambulo_walk,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% AMICIRE
lexarg(amicire,
       arglist:[ws(amicio_clothe,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% AMITTERE
% Angebat Hamilcarem amissa Sicilia.
lexarg(amittere,
       arglist:[ws(amitto_let_go,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% AMPLECTI
lexarg(amplecti,
       arglist:[ws(amplector_embrace,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ANGERE
% Angebat Hamilcarem amissa Sicilia.
% 25 Cicero De Amicitia 10 1.
% Suis autem incommodis graviter angi non amicum sed se ipsum amantis est.

lexarg(angere,
       arglist:[ws(ango_torment,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]]])]).
                     
/*
% 154 Cicero Ad Att 4 18 2.
% Nullus dolor me angit unum omnia posse.

lexarg(angere,
       arglist:[ws(ango_torment,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]],
                      cplt:[type:pred,oblig:no,constraints:[type:nonfinite]]])]).
*/



% ANIMADUERTERE
lexarg(animaduertere,
       arglist:[ws(animaduerto_notice,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(animaduerto_notice_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(animaduerto_punish,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,case:acc,sem:[hum]]]])]).



% ANTECEDERE
lexarg(antecedere,
       arglist:[ws(antecedo_precede,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ANTEPONERE
lexarg(anteponere,
       arglist:[ws(antepono_prefer,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% APERIRE
lexarg(aperire,
       arglist:[ws(aperio_open,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% APPARERE
lexarg(apparere,
       arglist:[ws(appareo_appear,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% APPELLARE
lexarg(appellare,
       arglist:[ws(appello_call,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(appello_call,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc,type:std]]]),

                ws(appello_appeal_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).					  



% APPETERE
lexarg(appetere,
       arglist:[ws(appeto_seek_after,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(appeto_approach,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% APPROBARE
lexarg(approbare,
       arglist:[ws(approbo_approve,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).		



% APPROPINQUARE
lexarg(appropinquare,
       arglist:[ws(appropinquo_approach,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]]),

                ws(appropinquo_approach,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ad,case:acc]]])]).



% ARBITRARI
lexarg(arbitrari,
       arglist:[ws(arbitror_think_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(arbitror_judge_to_be,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc,type:std]]]),

                ws(arbitror_judge,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).					  



% ARCERE
lexarg(arcere,
       arglist:[ws(arceo_keep_off,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% ARCESSERE
lexarg(arcessere,
       arglist:[ws(arcesso_summon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% ARDERE
lexarg(ardere,
       arglist:[
	   
	          %  ws(ardeo_burn,tr_cod,clause:[],mwuw:0,
              %  args:[subject:[type:np,oblig:yes,constraints:[]],
               %       object:[type:np,oblig:no,constraints:[case:acc]]]),

				ws(ardeo_burn,intr,clause:[],mwuw:0,
				  args:[subject:[type:np,oblig:yes,constraints:[sem:[thing]]]])]).



% ARGUERE
lexarg(arguere,
       arglist:[ws(arguo_accuse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:gen]]]),

                ws(arguo_prove_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).		



% ARMARE
lexarg(armare,
       arglist:[ws(armo_arm,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% ASCENDERE
lexarg(ascendere,
       arglist:[ws(ascendo_climb,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,super]), case:acc]]])]).



% ASPERNARI
lexarg(aspernari,
       arglist:[ws(aspernor_spurn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ASPICERE
lexarg(aspicere,
       arglist:[ws(aspicio_look_at,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ASSENTIRI
lexarg(assentiri,
       arglist:[ws(assentior_agree_with,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).					  



% ASSEQUI
lexarg(assequi,
       arglist:[
             ws(assequor_understand,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% ASSEUERARE
lexarg(asseuerare,
       arglist:[ws(asseuero_assert_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(asseuero_assert,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ATTINERE
lexarg(attinere,
       arglist:[ws(attineo_pertain_to,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ad,case:acc]]])]).



% ATTINGERE
lexarg(attingere,
       arglist:[ws(attingo_touch,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ATTRIBUERE
lexarg(attribuere,
       arglist:[ws(attribuo_assign,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% AUCTORARE
lexarg(auctorare,
       arglist:[ws(auctoro_bind,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% AUDERE

% verb([v(audere,2,aude,xxx,xxx)],tr_cod,std).
% verb([v(audere,2,xxx,aus)],tr_cod,dep).

lexarg(audere,
       arglist:[ws(audeo_dare,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).

			 					 



% AUDIRE
lexarg(audire,
       arglist:[
             ws(audio_hear,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

             ws(audio_hear_that,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, type:std]]]),
			
			ws(audio_hear_that,tr_cod,clause:[],mwuw:0,		  
	        args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
	                        object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),		  

             ws(audio_hear_that,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,
                       constraints:[type:finite,gap:[],argbound:yes,subordinator:or([quod, quia, quoniam])]]])]).



% AUELLERE
lexarg(auellere,
       arglist:[ws(auello_tear_away,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% AUERTERE
lexarg(auertere,
       arglist:[ws(auerto_turn_away,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% AUFERRE
lexarg(auferre,
       arglist:[ws(aufero_take_away,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% AUGERE
lexarg(augere,
       arglist:[ws(augeo_increase,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(augeo_increase,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% AUOCARE
lexarg(auocare,
       arglist:[ws(auoco_call_away,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% AUSPICARI
lexarg(auspicari,
       arglist:[ws(auspicor_begin_take_auspices,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% AUXILIARI
lexarg(auxiliari,
       arglist:[ws(auxilior_help,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% BELLARE
lexarg(bellare,
       arglist:[ws(bello_wage_war,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([cum,aduersus])]]])]).



% BENEDICERE
lexarg(benedicere,
       arglist:[ws(benedico_bless,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% BIBERE
lexarg(bibere,
       arglist:[
             ws(bibo_drink,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% BLANDIRI
lexarg(blandiri,
       arglist:[ws(blandior_flatter,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% CADERE
lexarg(cadere,
       arglist:[ws(cado_fall,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% CAEDERE
lexarg(caedere,
       arglist:[ws(caedo_kill,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% CALCARE
lexarg(calcare,
       arglist:[ws(calco_trample,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CALUMNIARI
lexarg(calumniari,
       arglist:[ws(calumnior_slander,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CANERE
lexarg(canere,
       arglist:[
             ws(cano_sing,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% CANTARE
lexarg(cantare,
       arglist:[ws(canto_sing,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% CAPERE
% Caesar mittit legiones legato urbis capiendae causa.
lexarg(capere,
       arglist:[ws(capio_take,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CARERE
lexarg(carere,
       arglist:[ws(careo_lack,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% CARPERE
lexarg(carpere,
       arglist:[ws(carpo_pluck,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CASTIGARE
lexarg(castigare,
       arglist:[ws(castigo_rebuke,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% CAUERE
lexarg(cauere,
       arglist:[ws(caueo_mind,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,cum,de])]],
                      cplt:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:ne]],
                      cplt:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive]]])]).



% CAUILLARI
lexarg(cauillari,
       arglist:[ws(cauillor_quibble_jest,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([cum,de]),case:abl]]])]).



% CEDERE
lexarg(cedere,
       arglist:[ws(cedo_in_medium_be_shared,intr,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                       prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,lex:medium]]]),

                ws(cedo_go,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                       prep_cplt:[type:pp,oblig:no,constraints:[]]]),

                ws(cedo_leave,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                       cplt:[type:np,oblig:yes,constraints:[case:abl]]]),

                 ws(cedo_yield,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]) ]).



% CELARE
lexarg(celare,
       arglist:[ws(celo_conceal_from,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(celo_hide,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]])]).



% CELEBRARE
lexarg(celebrare,
       arglist:[
             ws(celebro_celebrate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% CENARE
% Cenabis bene.
lexarg(cenare,
       arglist:[ws(ceno_dine,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% CENSERE
lexarg(censere,
       arglist:[ws(censeo_decide_that,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:gerund, local_case:acc]]]),

               ws(censeo_decide,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]]),

		ws(censeo_decide_to,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

		ws(censeo_decide_that,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(censeo_decide_that,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]]),

                ws(censeo_decide_that,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                              argbound:yes,subordinator:or([ne,ut])]]])]).



% CERNERE
lexarg(cernere,
       arglist:[ws(cerno_distinguish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CERTARE
lexarg(certare,
       arglist:[ws(certo_fight,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% CESSARE
lexarg(cessare,
       arglist:[ws(cesso_cease,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,in])]]]),

                ws(cesso_cease_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% CINGERE
lexarg(cingere,
       arglist:[ws(cingo_surround,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CIRCUMDARE
lexarg(circumdare,
       arglist:[ws(circumdo_surround,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]]),

                ws(circumdo_put_around,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% CIRCUMUENIRE
lexarg(circumuenire,
       arglist:[ws(circumuenio_surround,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CITARE
lexarg(citare,
       arglist:[ws(cito_summon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% CLAMARE
% Magna voce clamat.
lexarg(clamare,
       arglist:[ws(clamo_call,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% CLAUDERE
lexarg(claudere,
       arglist:[
             ws(claudo_close,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% COEPI
% Patrem amare coepi.
% Coeptus sum a patre amari.

% verb([v(coepi,3,xxx,coept)],tr_cod,dep).    % treated as a deponent - semantically preserves 'active' voice
% verb([v(coepi,3,xxx,coep,xxx)],tr_cod,std). % treated as lacking everything except perfect tense and derived variants

lexarg(coepi,
       arglist:[ ws(coepi_begin,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]]),

               ws(coepi_begin_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[case:or([nom,acc])]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

               ws(coepi_begin,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[case:or([nom,acc]),sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COERCERE
lexarg(coercere,
       arglist:[ws(coerceo_constrain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).   % such an addition is advisable if text-based



% COGERE
lexarg(cogere,
       arglist:[ws(cogo_compel,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:ut]]]),

                ws(cogo_compel,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ad]]]),

                ws(cogo_compel,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% COGITARE
lexarg(cogitare,
       arglist:[ws(cogito_think_about,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(cogito_think_about,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:de,case:abl]]]),

                ws(cogito_think_about,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     prep_cplt:[type:pp,oblig:yes,constraints:[prep:de,case:abl]]]),

               ws(cogito_think_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(cogito_think_that_sby_should,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:or([ne,ut])]]]),

               ws(cogito_think_whether,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,
                       constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]])]).



% COGNOSCERE
% Cognouerat virtutem tuam.
% Qui sim ex eo quem ad te misi cognosces.

lexarg(cognoscere,
       arglist:[ws(cognosco_learn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
				     prep_cplt:[type:pp,oblig:no,constraints:[prep:ex]],
                     object:[type:pred,oblig:yes,
                                        constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]]),
										
				ws(cognosco_learn,tr_cod,clause:[],mwuw:0,
			    args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					  object:[type:np,oblig:yes,constraints:[case:acc]]] )]).



% COHIBERE
lexarg(cohibere,
       arglist:[ws(cohibeo_restrain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% COLERE
lexarg(colere,
       arglist:[ws(colo_inhabit,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[loc]]]]),
					  
		     ws(colo_honour,tr_cod,clause:[],mwuw:0,
					                  args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					                        object:[type:np,oblig:yes,constraints:[case:acc, sem:[divinity]]]]),
			  ws(colo_cultivate,tr_cod,clause:[],mwuw:0,
							   	      args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
							   				object:[type:np,oblig:yes,constraints:[case:acc, sem:[agricultural_land]]]]),
			ws(colo_protect,tr_cod,clause:[],mwuw:0,
									args:[subject:[type:np,oblig:yes,constraints:[sem:[divinity]]],
									     object:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]]]),
																		
		   	ws(colo_practise_cherish_seek,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[quality]]]])]).



% COLLIGERE
lexarg(colligere,
       arglist:[ws(colligo_gather,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COLLOCARE
lexarg(collocare,
       arglist:[ws(colloco_place,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% COMITARI
lexarg(comitari,
       arglist:[ws(comitor_accompany,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COMMENDARE
lexarg(commendare,
       arglist:[ws(commendo_entrust,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% COMMITTERE
lexarg(committere,
       arglist:[ws(committo_put_together,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COMMOUERE
lexarg(commouere,
       arglist:[ws(commoueo_move,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COMMUNICARE
lexarg(communicare,
       arglist:[ws(communico_share,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum]]])]).



% COMMUTARE
lexarg(commutare,
       arglist:[ws(commuto_change_into,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[case:acc, prep:in]]]),
	   
	   
	            ws(commuto_change,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).





% COMPARARE
lexarg(comparare,
       arglist:[ws(comparo_prepare,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
					  prep_cplt:[type:pp,oblig:no,constraints:[prep:ad]]]),

                ws(comparo_compare_prepare,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]]),

                ws(comparo_compare,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:cum,case:abl]]])]).



% COMPELLERE
lexarg(compellere,
       arglist:[ws(compello_drive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% COMPERIRE
lexarg(comperire,
       arglist:[ws(comperio_find_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]]),

                ws(comperio_find_out_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% COMPLECTI
lexarg(complecti,
       arglist:[ws(complector_embrace,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COMPLERE
lexarg(complere,
       arglist:[ws(compleo_complete,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COMPONERE
lexarg(componere,
       arglist:[ws(compono_bring_together,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COMPREHENDERE
lexarg(comprehendere,
       arglist:[ws(comprehendo_seize,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% COMPRIMERE
lexarg(comprimere,
       arglist:[ws(comprimo_restrain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONARI
lexarg(conari,
       arglist:[ ws(conor_endeavour,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(conor_undertake,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONCEDERE
lexarg(concedere,
       arglist:[ws(concedo_grant,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[sem:[hum],case:dat]]])]).



% CONCIDERE
lexarg(concidere,
       arglist:[ws(concido_fall_down,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% CONCILIARE
lexarg(conciliare,
       arglist:[ws(concilio_gain,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONCITARE
lexarg(concitare,
       arglist:[ws(concito_arouse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% CONCUPISCERE
lexarg(concupiscere,
       arglist:[ws(concupisco_desire,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONCURRERE
lexarg(concurrere,
       arglist:[ws(concurro_run_together,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% CONDEMNARE
lexarg(condemnare,
       arglist:[ws(condemno_condemn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:gen]]])]).



% CONDERE
lexarg(condere,
       arglist:[ws(condo_establish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONFERRE
lexarg(conferre,
       arglist:[ws(confero_bring_together,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]]),

                ws(confero_compare,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% CONFICERE
lexarg(conficere,
       arglist:[ws(conficio_do,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



 % CONFIDERE
 lexarg(confidere,
	   arglist:[ws(confido_trust,tr_cod,clause:[],mwuw:0,
			   args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					 object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% CONFITERI
  lexarg(confiteri,
       arglist:[      

         % direct object and dative (both optional)
              ws(confiteor_acknowledge,tr_cod_cplt,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]]),

         % + object and np as object cplt 
               ws(confiteor_acknowledge,tr_cod_cplt,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:np,oblig:yes,constraints:[case:acc]]]),
       
         % + object and adjp as object cplt 
             ws(confiteor_acknowledge,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, type:std]]]),
         % + acc_cum_inf
             ws(confiteor_acknowledge,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])
                 ]).



% CONFLUERE
lexarg(confluere,
       arglist:[ws(confluo_flow_together,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% CONFUNDERE
lexarg(confundere,
       arglist:[ws(confundo_trouble,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONGREDI
lexarg(congredi,
       arglist:[ws(congredior_meet_fight,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]])]).



% CONGREGARE
lexarg(congregare,
       arglist:[ws(congrego_gather,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% CONICERE
lexarg(conicere,
       arglist:[ws(conicio_throw,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% CONIECTARE
lexarg(coniectare,
       arglist:[ws(coniecto_conjecture,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(coniecto_conjecture_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% CONIUNGERE
lexarg(coniungere,
       arglist:[ws(coniungo_join,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]]),

                ws(coniungo_join,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% CONIURARE
lexarg(coniurare,
       arglist:[ws(coniuro_conspire,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:contra,case:acc]]])]).



% CONQUIRERE
lexarg(conquirere,
       arglist:[ws(conquiro_seek_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONSCENDERE
lexarg(conscendere,
       arglist:[ws(conscendo_embark_mount,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% CONSCIRE
lexarg(conscire,
       arglist:[ws(conscio_commit_suicide,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,case:dat,constraints:[case:dat, lex:pp3refl]],
                      object:[type:np,oblig:yes,constraints:[case:acc, lex:mors]]])]).



/*
% all right but commented out on account of patres conscripti...
% CONSCRIBERE
lexarg(conscribere,
       arglist:[ws(conscribo_enlist,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).
*/ 



% CONSECRARE
lexarg(consecrare,
       arglist:[ws(consecro_consecrate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% CONSEQUI
lexarg(consequi,
       arglist:[ws(consequor_reach,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONSERERE
lexarg(conserere,
       arglist:[ws(consero_join_engage,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]])]).



% CONSERUARE
lexarg(conseruare,
       arglist:[ws(conseruo_preserve,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% CONSIDERE
lexarg(considere,
       arglist:[ws(consido_sit_down_encamp,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% CONSISTERE
lexarg(consistere,
       arglist:[ws(consisto_stop,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% CONSOLARI
lexarg(consolari,
       arglist:[ws(consolor_console,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]])]).



% CONSPICARI
lexarg(conspicari,
       arglist:[ws(conspicor_catch_sight_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONSPICERE
lexarg(conspicere,
       arglist:[ws(conspicio_catch_sight_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONSTARE
lexarg(constare,
       arglist:[ws(consto_consist_in,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ex]]])]).



% CONSTERNARE
lexarg(consternare,
       arglist:[ws(consterno_dismay,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% CONSTITUERE
lexarg(constituere,
       arglist:[ws(constituo_establish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(constituo_decide_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(constituo_decide_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% CONSULERE
lexarg(consulere,
       arglist:[ws(consulo_care_for,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:yes,case:dat,constraints:[]]])]).



% CONSULTARE
lexarg(consultare,
       arglist:[ws(consulto_deliberate,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:de]]])]).



% CONSUMERE
lexarg(consumere,
       arglist:[ws(consumo_consume_spend,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% CONTAMINARE
lexarg(contaminare,
       arglist:[ws(contamino_defile,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% CONTEMNERE
lexarg(contemnere,
       arglist:[ws(contemno_despise,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CONTENDERE
lexarg(contendere,
       arglist:[ws(contendo_strive_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(contendo_march_hasten,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]]),

                ws(contendo_fight,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]])]).



% CONTINERE
lexarg(continere,
       arglist:[ws(contineo_contain_restrain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% CONTINGERE
lexarg(contingere,
       arglist:[ws(contingo_touch_reach,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(contingit_happen_to,intr,clause:[],mwuw:0,
                args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(contingit_happen,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% CONTRAHERE
lexarg(contrahere,
       arglist:[ws(contraho_draw_together,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).





% CONUENIRE
lexarg(conuenire,
       arglist:[ws(conuenio_meet,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]]),

                ws(conuenio_assemble,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]]),

                ws(conuenio_gather,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]), case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:acc,sem:[city]]],
                      cplt:[type:pred,oblig:no,constraints:[type:nonfinite_i, mood:supine]]]),

                ws(conuenit_be_fitting,intr,clause:[],mwuw:0,
                args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% CONUERTERE
lexarg(conuertere,
       arglist:[ws(conuerto_turn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



/*					  
% CONVERTERE
       lexarg(conuertere,
       arglist:[
             ws(conuerto_turn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in])]] ])]).
*/					  



% CONUOCARE
lexarg(conuocare,
       arglist:[ws(conuoco_call_together,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% COOPERIRE
lexarg(cooperire,
       arglist:[ws(cooperio_cover,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% CORRIGERE
lexarg(corrigere,
       arglist:[ws(corrigo_correct,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CORRIPERE
lexarg(corripere,
       arglist:[ws(corripio_seize,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CORRUERE
lexarg(corruere,
       arglist:[ws(corruo_collapse,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% CORRUMPERE
lexarg(corrumpere,
       arglist:[ws(corrumpo_corrupt,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CREARE
lexarg(creare,
       arglist:[ws(creo_create_appoint,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object_cplt:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(creo_create,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CREDERE
% Mihi crede.
% Crediderunt Ciceronem oratorem optimum.
% Credunt Ciceronem oratorem optimum esse.

lexarg(credere,
       arglist:[
                  
                 ws(credo_believe,tr_cod,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]]),

	            ws(credo_believe_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
				      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                 % adj as object_cplt
                ws(credo_believe_to_be,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc]]]),

                % np as object_cplt
                 ws(credo_believe_to_be,tr_cod_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       object_cplt:[type:np,oblig:yes,case:acc,constraints:[case:acc]]])]).



% CRESCERE
lexarg(crescere,
       arglist:[ws(cresco_grow,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% CRIMINARI
lexarg(criminari,
       arglist:[ws(criminor_accuse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]]),

                ws(criminor_allege_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% CRUCIARE
lexarg(cruciare,
       arglist:[ws(crucio_torture,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% CUBARE
lexarg(cubare,
       arglist:[ws(cubo_lie_down,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% CULPARE
lexarg(culpare,
       arglist:[ws(culpo_blame,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% CUPERE
lexarg(cupere,
       arglist:[ ws(cupio_want,tr_inf,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(cupio_want,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                              argbound:yes, subordinator:or([ne,ut])]]]),

                ws(cupio_want,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                 ws(cupio_want_sbd_to,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                 ws(cupio_want_sbd_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]])]).



% CURARE
lexarg(curare,
       arglist:[ws(curo_cure,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(curo_see_to_it_that,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]])]).



% CURRERE
lexarg(currere,
       arglist:[ws(curro_run,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% CUSTODIRE
lexarg(custodire,
       arglist:[ws(custodio_protect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DAMNARE
lexarg(damnare,
       arglist:[ws(damno_condemn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:or([gen,abl])]]])]).



% DARE
% Dedimus profecto grande documentum patientiae.
lexarg(dare,
       arglist:[ws(do_give,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

              ws(poenas_do_be_punished,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, lex:poena, number:pl]]]),

			  ws(verba_do_give_the_slip,tr_cod_coi,clause:[],mwuw:2,
				 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					   i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]],
					   object:[type:np,oblig:yes,constraints:[lex:uerbum,number:pl,case:acc]]]),

              ws(uela_do_set_sail,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc, lex:uelum, number:pl]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:or([in,ex,ab,ad])]]])]).



% DEBERE
lexarg(debere,
       arglist:[ws(debeo_owe,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(debeo_must,tr_inf_no_subj,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:Sem]], % attempt to catch subject semantics and pass it on
									 % does NOT work
                      arg:[type:pred,oblig:yes,constraints:[sem:Sem,type:nonfinite_i]]])]).



% DEBILITARE
lexarg(debilitare,
       arglist:[ws(debilito_weaken,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% DECEDERE
lexarg(decedere,
       arglist:[ws(decedo_depart,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]]),

                ws(decedo_withdraw_from,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% DECERNERE
lexarg(decernere,
       arglist:[ws(decerno_decree,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(decerno_decide_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(decerno_decree_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% DECIDERE
lexarg(decidere,
       arglist:[ws(decido_fall_down,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% DECIPERE
lexarg(decipere,
       arglist:[ws(decipio_deceive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% DECLAMARE
lexarg(declamare,
       arglist:[ws(declamo_declaim,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([de,in])]]])]).



% DECLARARE
lexarg(declarare,
       arglist:[ws(declaro_announce,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     i_object:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DEDERE
lexarg(dedere,
       arglist:[ws(dedo_surrender,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% DEDISCERE
lexarg(dediscere,
       arglist:[ws(dedisco_unlearn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(dedisco_forget_how_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% DEDUCERE
lexarg(deducere,
       arglist:[ws(deduco_lead_down,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]]),

                ws(deduco_escort,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% DEESSE
lexarg(deesse,
       arglist:[ws(desum_be_absent,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:no,constraints:[case:dat]]])]).



% DEFENDERE
 lexarg(defendere,
    arglist:[ws(defendo_defend,tr_cod,clause:[],mwuw:0,
					                  args:[subject:[type:np,oblig:yes,constraints:[]],
									        prep_cplt:[type:pp,oblig:no,constraints:[prep:aduersus]],
					                        object:[type:np,oblig:yes,constraints:[case:acc]]])]).		



% DEFERRE
lexarg(deferre,
       arglist:[ws(defero_carry_report,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% DEFICERE
lexarg(deficere,
       arglist:[ws(deficio_fail,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]]),

                ws(deficio_revolt_from,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ab,case:abl]]])]).



% DEGENERARE
lexarg(degenerare,
       arglist:[ws(degenero_degenerate,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ab]]])]).



% DEHONESTARE
lexarg(dehonestare,
       arglist:[ws(dehonesto_dishonour,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DEICERE
lexarg(deicere,
       arglist:[ws(deicio_throw_down,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% DELECTARE
lexarg(delectare,
       arglist:[ws(delecto_delight,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% DELERE
% Karthago delenda est.
lexarg(delere,
       arglist:[ws(deleo_destroy,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DELIBERARE
lexarg(deliberare,
       arglist:[ws(delibero_deliberate,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]]),

                ws(delibero_deliberate_whether,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,checkint:yes]]])]).



% DELIGERE
lexarg(deligere,
       arglist:[ws(deligo_choose,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

             ws(deligo_choose,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,
                       constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]])]).



% DELITESCERE
lexarg(delitescere,
       arglist:[ws(delitesco_hide_away,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% DEMENTARE
% Quos vult perdere dementat.
lexarg(dementare,
       arglist:[ws(demento_madden,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% DEMONSTRARE
lexarg(demonstrare,
       arglist:[ws(demonstro_point_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(demonstro_show_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% DENUNTIARE
lexarg(denuntiare,
       arglist:[ws(denuntio_announce_threaten,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]]),

                ws(denuntio_warn_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% DEPELLERE
lexarg(depellere,
       arglist:[ws(depello_drive_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% DEPLORARE
lexarg(deplorare,
       arglist:[ws(deploro_lament,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DEPONERE
lexarg(deponere,
       arglist:[ws(depono_lay_aside,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% DEPRECARI
lexarg(deprecari,
       arglist:[ws(deprecor_entreat_avert,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% DEPRIMERE
lexarg(deprimere,
       arglist:[ws(deprimo_press_down_sink,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DERIDERE
lexarg(deridere,
       arglist:[ws(derideo_mock,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DESCENDERE
lexarg(descendere,
       arglist:[ws(descendo_descend,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% DESCRIBERE
lexarg(describere,
       arglist:[ws(describo_describe_assign,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% DESERERE
lexarg(deserere,
       arglist:[ws(desero_abandon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DESIDERARE
lexarg(desiderare,
       arglist:[ws(desidero_miss,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DESILIRE
	lexarg(desilire,
	       arglist:[ws(desilio_get_off,intr,clause:[],mwuw:0,
	                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ex,de,ab]), case:abl]]  ])]).					  



% DESINERE
lexarg(desinere,
       arglist:[ ws(desino_stop,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

              ws(desino_stop,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]]),

              ws(desino_stop,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DESPERARE
lexarg(desperare,
       arglist:[ws(despero_despair_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(despero_despair_of,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:de,case:abl]]])]).



% DESPICERE
lexarg(despicere,
       arglist:[ws(despicio_despise,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DESTINARE
lexarg(destinare,
       arglist:[ws(destino_fix_appoint,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% DESTITUERE
lexarg(destituere,
       arglist:[ws(destituo_abandon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DETERRERE
lexarg(deterrere,
       arglist:[ws(deterreo_deter,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de]),case:abl]]]),

                ws(deterreo_deter_from,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,quominus])]]])]).



% DETESTARI
lexarg(detestari,
       arglist:[ws(detestor_execrate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DETINERE
lexarg(detinere,
       arglist:[ws(detineo_detain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DETRAHERE
lexarg(detrahere,
       arglist:[ws(detraho_take_away,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% DEUENIRE
	lexarg(deuenire,
        arglist:[ws(deuenio_reach,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:or([ad,in]), case:acc]]] )  ]).        



% DEUINCERE
lexarg(deuincere,
       arglist:[ws(deuinco_conquer,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DEUORARE
lexarg(deuorare,
       arglist:[ws(deuoro_devour,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DEUOUERE
lexarg(deuouere,
       arglist:[ws(deuoueo_devote_vow,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% DICERE
% Elige cui dicas : tu mihi sola places.
% Dicunt militibus malis aqua et igni praetorem interdixisse.
% Marcus dixit regi magno salutem longam.
lexarg(dicere,
       arglist:[ws(dico_say_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

	                  ws(dico_say_that,tr_cod,clause:[],mwuw:0,
	                  args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
	                        object:[type:pred,oblig:yes,constraints:[type:gerund, local_case:acc]]]), 

         % + object and np as object cplt 
               ws(dico_call_sby_sth,tr_cod_cplt,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[lextype:full,case:acc]],
                      object_cplt:[type:np,oblig:yes,constraints:[lextype:full,case:acc]]]),
       
         % + object and adjp as object cplt 
             ws(dico_call_sby_sth,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, type:std]]]),

         % + finite clause as object
              ws(dico_say_that,tr_f,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                    object:[type:pred,oblig:yes,constraints:[type:finite,gap:[], add:colon]]]),        % colon in front of direct speech

         % + unspecified np object
                ws(dico_say,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc]]]),

         % mwu ALICUI SALUTEM DICERE
              ws(mwu_salutem_dico_greet_IDIOM,tr_cod_coi,clause:[],mwuw:2,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    i_object:[type:np,oblig:yes,case:dat,constraints:[case:dat, sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc, lex:salus]]])]).



% DIFFAMARE
lexarg(diffamare,
       arglist:[ws(diffamo_slander,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]]])]).



% DIFFERRE
lexarg(differre,
       arglist:[ws(differre_postpone,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in, case:acc, sem:[time]]] ])]).



% DIGNARI
lexarg(dignari,
       arglist:[ws(dignor_deem_worthy_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(dignor_deem_worthy_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% DILIGERE
lexarg(diligere,
       arglist:[ws(diligo_love,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DIMICARE
lexarg(dimicare,
       arglist:[ws(dimico_fight,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de]]])]).



% DIMINUERE
lexarg(diminuere,
       arglist:[ws(diminuo_diminish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DIMITTERE
lexarg(dimittere,
       arglist:[ws(dimitto_dismiss,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(domum_dimitto_send_home,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:yes,constraints:[txt:domum,lex:domus, case:acc, gender:fem, number:sing]]])]).



% DIRIGERE
lexarg(dirigere,
       arglist:[ws(dirigo_direct,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% DIRIPERE
lexarg(diripere,
       arglist:[ws(diripio_sack_destroy,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DISCEDERE
lexarg(discedere,
       arglist:[ws(discedo_part_from,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:pp,oblig:yes,constraints:[prep:ab]]]),

                ws(discedo_depart,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% DISCERE
lexarg(discere,
       arglist:[ws(disco_learn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(disco_learn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),  

                ws(disco_learn_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% DISCERNERE
lexarg(discernere,
       arglist:[ws(discerno_distinguish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% DISPERGERE
lexarg(dispergere,
       arglist:[ws(dispergo_scatter,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DISPERIRE
lexarg(disperire,
       arglist:[ws(dispereo_perish,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      cplt:[type:pred,oblig:no,constraints:[type:finite,gap:[],
                                                              argbound:no, subordinator:nisi]]])]).



% DISPONERE
lexarg(disponere,
       arglist:[ws(dispono_arrange,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DISPUTARE
lexarg(disputare,
       arglist:[ws(disputo_discuss,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]]),

                ws(disputo_argue_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% DISSENTIRE
lexarg(dissentire,
       arglist:[ws(dissentio_disagree,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% DISSERERE
lexarg(disserere,
       arglist:[ws(dissero_discourse,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]])]).



% DISSIMULARE
lexarg(dissimulare,
       arglist:[ws(dissimulo_hide,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DISSOLUERE
lexarg(dissoluere,
       arglist:[ws(dissoluo_dissolve_destroy,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DISTRIBUERE
lexarg(distribuere,
       arglist:[ws(distribuo_distribute,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% DIUIDERE
lexarg(diuidere,
       arglist:[ws(diuidere_divide,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in, case:acc]] ])]).



% DIUULGARE
lexarg(diuulgare,
       arglist:[ws(diuulgo_spread_abroad,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(diuulgo_publish_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% DOCERE
% Credo ancillam grammaticam pueros docere.
lexarg(docere,
       arglist:[ws(doceo_teach,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],            % person teaching
                      object_i:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]],   % person being taught
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[abstract]]]])]). % topic being taught

% object_i is like a direct object in that it requires the accusative case,
% but like an indirect object (i.e. an i_object, standard dative case indirect object) in the semantic role it fulfils



% DOLERE
lexarg(dolere,
       arglist:[ws(doleo_grieve_over,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(doleo_grieve_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(doleo_grieve_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],argbound:yes,
                                                              subordinator:quod]]])]).



% DOMARE
lexarg(domare,
       arglist:[ws(domo_tame_subdue,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% DOMINARI
lexarg(dominari,
       arglist:[ws(dominor_rule_over,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]]),

                ws(dominor_rule_over,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% DONARE
% Marco donat ciuitas immortalitatem.
% Marcum donat ciuitas immortalitate.
lexarg(donare,
       arglist:[ws(dono_donate,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[thing]]],
                      i_object:[type:np,oblig:yes,case:dat,constraints:[case:dat, sem:[hum]]]]),

                 ws(dono_donate,tr_cod_coi,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object_i:[type:np,oblig:yes,constraints:[case:abl, sem:[thing]]],
                       i_object:[type:np,oblig:yes,case:acc,constraints:[case:acc, sem:[hum]]]])]).



% DORMIRE
lexarg(dormire,
       arglist:[ws(dormio_sleep,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% DUBITARE
lexarg(dubitare,
       arglist:[ws(dubito_doubt,tr,clause:[[polarity:neg]],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:quin]]]),
                ws(dubito_hesitate,tr,clause:[[polarity:neg]],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(dubito_doubt,tr,clause:[[illocutionary_force:question]],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:quin]]]),
                ws(dubito_hesitate,tr,clause:[[illocutionary_force:question]],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% DUCERE
% Imperator legiones ad proelium duxit.
lexarg(ducere,
       arglist:[ws(duco_lead,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]],
                     prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,ex,ab])]]])]).

% EDERE_1
lexarg(edere_1,
       arglist:[
             ws(edere_1_eat_consume,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EDERE_1a
lexarg(edere_1a,
       arglist:[
             ws(edere_1a_devour,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[lex:or([medulla,animus,ador,lolium]),case:acc]]])]).  
	
        % lexical restrictions to be assigned on a textual basis (Verg., Hor., etc)



% EDERE_2
lexarg(edere_2,
       arglist:[
             ws(edere_2_bring_forth,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EDERE_3
lexarg(edere_3,
       arglist:[ws(edere_3_utter_publish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).

/*
lex(est, v, [pos:v, class:tr_cod, type:finite, lex:edere_1a, voice:act, txt:est, tense:present, kind:std, mood:indicative, number:sing, person:3]).
lex(es, v, [pos:v, class:tr_cod, type:finite, lex:edere_1a, voice:act, txt:es, tense:present, kind:std, mood:indicative, number:sing, person:2]).
lex(estis, v, [pos:v, class:tr_cod, type:finite, lex:edere_1a, voice:act, txt:estis, tense:present, kind:std, mood:indicative, number:pl, person:2]).
lex(esse, v, [pos:v, class:tr_cod, type:nonfinite, lex:edere_1a, voice:act, txt:esse, tense:present, kind:std, mood:infinitive, number:_, person:_]).
lex(esset, v, [txt:esset, lex:edere_1a, pos:v, class:tr_cod, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:3]).
lex(esses, v, [txt:esses, lex:edere_1a, pos:v, class:tr_cod, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:2]).
lex(essem, v, [txt:essem, lex:edere_1a, pos:v, class:tr_cod, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:1]).
lex(essemus, v, [txt:essemus, lex:edere_1a, pos:v, class:tr_cod, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:pl, person:1]).
lex(essetis, v, [txt:essetis, lex:edere_1a, pos:v, class:tr_cod, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:pl, person:2]).
lex(essent, v, [txt:essent, lex:edere_1a, pos:v, class:tr_cod, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:pl, person:3]).
lex(es,v,[pos:v,class:tr_cod,type:finite,lex:edere_1a,voice:act,txt:es ,tense:present,kind:std,mood:imperative,number:sing,person:2]).
lex(este,v,[pos:v,class:tr_cod,type:finite,lex:edere_1a,voice:act,txt:este,tense:present,kind:std,mood:imperative,number:pl,person:2]).
lex(esto,v,[pos:v,class:tr_cod,type:finite,lex:edere_1a,voice:act,txt:esto ,tense:future,kind:std,mood:imperative,number:sing,person:2]).
lex(estote,v,[pos:v,class:tr_cod,type:finite,lex:edere_1a,voice:act,txt:estote,tense:future,kind:std,mood:imperative,number:pl,person:2]).
lex(esto,v,[pos:v,class:tr_cod,type:finite,lex:edere_1a,voice:act,txt:esto,tense:future,kind:std,mood:imperative,number:sing,person:3]).

*/



% EDICERE
lexarg(edicere,
       arglist:[ws(edico_proclaim,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(edico_decree_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% EDUCERE
        lexarg(educere,
        arglist:[ws(educo_take_out,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                     prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ex,ab])]]])]).



% EFFICERE
lexarg(efficere,
       arglist:[ws(efficio_bring_about,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(efficio_bring_about_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% EFFRENARE
lexarg(effrenare,
       arglist:[ws(effreno_unbridle,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EFFRINGERE
lexarg(effringere,
       arglist:[ws(effringo_smash,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).		



% EFFUGERE
lexarg(effugere,
       arglist:[ws(effugio_escape,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(effugio_escape,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% EFFUNDERE
lexarg(effundere,
       arglist:[ws(effundo_pour_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% EGREDI
lexarg(egredi,
       arglist:[ws(egredior_go_out,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]]),

                ws(egredior_go_beyond,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EIICERE
lexarg(eiicere,
       arglist:[
             ws(eiicio_expulse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex])]] ]),
					  
            ws(eiicio_send_in_exile,tr_cod,clause:[],mwuw:2,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]],
                     prep_cplt:[type:pp,oblig:yes,constraints:[prep:in, lex:exilium, case:acc]] ]),		  

             ws(eiicio_expulse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]] ])]).



% EIULARE
lexarg(eiulare,
       arglist:[ws(eiulo_wail,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% ELIGERE
% Elige cui dicas : tu mihi sola places.
lexarg(eligere,
       arglist:[ws(eligo_choose,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EMENDARE
lexarg(emendare,
       arglist:[ws(emendo_correct,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EMERE
lexarg(emere,
       arglist:[ws(emo_buy,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de]),case:abl]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% EMINERE
lexarg(eminere,
       arglist:[ws(emineo_stand_out,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ex,in]),case:abl]]])]).



% EMITTERE
lexarg(emittere,
       arglist:[ws(emitto_send_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% ENARRARE
lexarg(enarrare,
       arglist:[ws(enarro_recount,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% ENITI
lexarg(eniti,
       arglist:[ws(enitor_strive_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(enitor_strive,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% ERIGERE
lexarg(erigere,
       arglist:[ws(erigo_raise_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ERIPERE
lexarg(eripere,
       arglist:[
             ws(eripio_snatch,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex])]] ])]).



% ERRARE
% Errare humanum est.
lexarg(errare,
       arglist:[ws(erro_be_mistaken,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),
				
				ws(erro_err,intr,clause:[],mwuw:0,
				                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
							          adjunct:[type:np,oblig:no,constraints:[case:abl]]	])]).



% ERUDIRE
lexarg(erudire,
       arglist:[ws(erudio_instruct,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de]]])]).



% ERUMPERE
lexarg(erumpere,
       arglist:[ws(erumpo_burst_forth,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ex,in])]]])]).



% EUADERE
lexarg(euadere,
       arglist:[ws(euado_escape,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]]),

                ws(euado_turn_out_to_be,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      predicative:[type:np,oblig:yes,constraints:[case:nom]]])]).



% EUENIRE
lexarg(euenire,
       arglist:[ws(euenio_turn_out_happen,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(euenit_happen_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:ut]]])]).



% EUERTERE
lexarg(euertere,
       arglist:[ws(euerto_overthrow,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EUOCARE
lexarg(euocare,
       arglist:[ws(euoco_call_out_summon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% EXAGGERARE
lexarg(exaggerare,
       arglist:[ws(exaggero_heap_up_exaggerate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXAGITARE
lexarg(exagitare,
       arglist:[ws(exagito_harass_stir_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXARDESCERE
lexarg(exardescere,
       arglist:[ws(exardesco_blaze_up,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% EXAUDIRE
 lexarg(exaudire,
		  arglist:[
				  ws(exaudio_hear,tr_cod,clause:[],mwuw:0,
				     args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					       object:[type:np,oblig:yes,constraints:[case:acc]]])	]).			   



% EXCEDERE
lexarg(excedere,
       arglist:[ws(excedo_depart,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]]),

                ws(excedo_exceed,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXCELLERE
lexarg(excellere,
       arglist:[ws(excello_excel,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% EXCIPERE
lexarg(excipere,
       arglist:[
             ws(excipio_take_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% EXCITARE
lexarg(excitare,
       arglist:[ws(excito_arouse_excite,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% EXCLAMARE
lexarg(exclamare,
       arglist:[ws(exclamo_cry_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(exclamo_cry_out_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% EXCLUDERE
lexarg(excludere,
       arglist:[ws(excludo_throw_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab]] ])]).



% EXCOLERE
lexarg(excolere,
       arglist:[ws(excolo_cultivate_refine,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXCUSARE
lexarg(excusare,
       arglist:[ws(excuso_excuse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]])]).



% EXERCERE
lexarg(exercere,
       arglist:[ws(exerceo_train,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% EXHAURIRE
lexarg(exhaurire,
       arglist:[ws(exhaurio_endure,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXIGERE
lexarg(exigere,
       arglist:[ws(exigo_drive_out_exact,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% EXIRE
lexarg(exire,
       arglist:[ws(exeo_go_out,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% EXISTIMARE (+acc_cum_inf)
% Cicero epistulas optimas scripsisse existimabatur.
lexarg(existimare,
       arglist:[ws(existimo_deem_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

    % aliud sibi consilium capiendum existimavit  Caes. B C LIBER III XLI 2             
                
                ws(existimo_deem_that,tr_cod,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       i_object:[type:np,oblig:no,constraints:[case:dat]],                          % actually subj of the pred
                       object:[type:pred,oblig:yes,constraints:[type:gerund, local_case:acc]] ]) ]).



% EXORIRI
lexarg(exoriri,
       arglist:[ws(exorior_arise,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% EXPECTARE	  
lexarg(expectare,
       arglist:[ws(expecto_expect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
				prep_cplt:[type:pp,oblig:no,constraints:[prep:ab]],
                object:[type:np,oblig:yes,constraints:[case:acc]]] )]).



% EXPEDIRE
lexarg(expedire,
       arglist:[ws(expedio_extricate_prepare,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]]),

                ws(expedit_be_expedient,intr,clause:[],mwuw:0,
                args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% EXPELLERE
lexarg(expellere,
       arglist:[ws(expello_drive_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% EXPERIRI
lexarg(experiri,
       arglist:[ws(experior_test,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(experior_try_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% EXPLERE
lexarg(explere,
       arglist:[ws(expleo_fill_up_fulfill,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% EXPLICARE
lexarg(explicare,
       arglist:[ws(explico_explain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% EXPLORARE
lexarg(explorare,
       arglist:[ws(exploro_reconnoitre_investigate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXPONERE
lexarg(exponere,
       arglist:[ws(expono_set_forth_disembark,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% EXPRIMERE
lexarg(exprimere,
       arglist:[ws(exprimo_press_out_express,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXPROBRARE
lexarg(exprobrare,
       arglist:[ws(exprobro_reproach,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]] ])]).



% EXPUGNARE
lexarg(expugnare,
       arglist:[ws(expugno_storm,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXSECRARI
lexarg(exsecrari,
       arglist:[ws(exsecror_curse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXSEQUI
lexarg(exsequi,
       arglist:[ws(exsequor_follow_out_accomplish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXSISTERE
lexarg(exsistere,
       arglist:[ws(exsisto_step_forth_arise,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% EXSPECTARE
lexarg(exspectare,
       arglist:[ws(exspecto_await,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]]),

                ws(exspecto_wait_to_see_whether,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,checkint:yes]]])]).



% EXSTINGUERE
lexarg(exstinguere,
       arglist:[ws(exstinguo_extinguish_destroy,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXSTRUERE
lexarg(exstruere,
       arglist:[ws(exstruo_build_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXSULARE
lexarg(exsulare,
       arglist:[ws(exsulo_be_in_exile,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% EXTENDERE
lexarg(extendere,
       arglist:[ws(extendo_stretch_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% EXTRAHERE
lexarg(extrahere,
       arglist:[ws(extraho_drag_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).

% FABRICARE
lexarg(fabricare,
       arglist:[ws(fabrico_construct_craft,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% EXULTARE
lexarg(exultare,
       arglist:[ws(exulto_exult,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% FACERE
	% ALIQUEM/QUOD (NON) PILI FACERE
	% Praetor non amabat milites nec faciebat pili cohortem.
	lexarg(facere,
        arglist:[ws(mwu_non_pili_facio_not_give_a_damn_IDIOM,tr_cod_cplt,clause:[[polarity:neg]],mwuw:2,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       object_cplt:[type:phrase,frozen:yes,oblig:yes,constraints:[lex:pili]]]),
                 ws(mwu_tanti_facio_appreciate_IDIOM,tr_cod_cplt,clause:[],mwuw:2,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       object_cplt:[type:phrase,frozen:yes,oblig:yes,constraints:[lex:tanti]]]),

	% Verba facere
	% Partibus factis, fecit verba leo.
                 ws(uerba_facio_speak_IDIOM,tr_cod,clause:[],mwuw:2,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc, lex:uerbum, number:pl]]]),
	% Iter facere
	% Iter feci per Galliam
                ws(iter_facio_travel_IDIOM,tr_cod,clause:[],mwuw:2,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc, lex:iter, number:sing]],
                    prep_cplt:[type:pp,oblig:no,constraints:[]]]),
        
         % Standard facio
      		  ws(facio_make,tr_cod,clause:[],mwuw:0,
              	args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc]],
                     object_cplt:[type:np,oblig:yes,case:acc,constraints:[case:acc]]]),
 
               ws(facio_make,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[]],
                    object:[type:np,oblig:no,constraints:[case:acc]]])]).



% FALLERE
lexarg(fallere,
       arglist:[ws(fallo_deceive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[sem:[hum],case:acc]]])]).



% FARI
lexarg(fari,
       arglist:[ws(for_speak_say,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(for_say_direct,tr_f,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,
                              constraints:[type:finite,gap:[],add:colon]]])]).



% FATERI
lexarg(fateri,
       arglist:[ws(fateor_confess,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(fateor_confess_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% FATIGARE
lexarg(fatigare,
       arglist:[ws(fatigo_weary_harass,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% FAUERE
lexarg(fauere,
       arglist:[ws(faueo_favour,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% FERIRE
lexarg(ferire,
       arglist:[ws(ferio_strike,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FERRE
% Timeo Danaos et dona ferentes.
lexarg(ferre,
       arglist:[ws(fero_bear,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad]]]),

                ws(fero_bear,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FESTINARE
lexarg(festinare,
       arglist:[ws(festino_hasten,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% FIDERE
lexarg(fidere,
       arglist:[ws(fido_trust,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(fido_rely_on,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% FIERI
lexarg(fieri,
       arglist:[ws(fio_become,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      predicative:[type:np,oblig:yes,constraints:[case:nom]]]),

                ws(fio_become,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      predicative:[type:adjp,oblig:yes,constraints:[case:nom,type:std]]]),

                ws(fio_happen,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% FIGERE
lexarg(figere,
       arglist:[ws(figo_fix_fasten,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% FINGERE
lexarg(fingere,
       arglist:[ws(fingo_invent,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

			    ws(fingo_imagine,tr_cod,clause:[],mwuw:0,
			                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
			                     object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).	  



% FINIRE
lexarg(finire,
       arglist:[ws(finio_limit_finish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FIRMARE
lexarg(firmare,
       arglist:[ws(firmo_strengthen_confirm,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FLAGITARE
lexarg(flagitare,
       arglist:[ws(flagito_demand_urgently,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% FLAGRARE
lexarg(flagrare,
       arglist:[ws(flagro_burn_glow,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% FLERE
lexarg(flere,
       arglist:[ws(fleo_weep,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(fleo_weep_for,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FLORERE
lexarg(florere,
       arglist:[ws(floreo_flourish,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% FLUERE
lexarg(fluere,
       arglist:[ws(fluo_flow,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex,in])]]])]).



% FODERE
lexarg(fodere,
       arglist:[ws(fodio_dig_pierce,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FORE
lexarg(fore,
         arglist:[ws(fore_ut_future_passive,intr,clause:[],mwuw:2,
                        args:[subject:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                                        subordinator:ut]]])]).



% FORMARE
lexarg(formare,
       arglist:[ws(formo_shape_form,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FOUERE
lexarg(fouere,
       arglist:[ws(foueo_cherish_foster,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FRANGERE
lexarg(frangere,
       arglist:[
             ws(frango_break,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% FREMERE
lexarg(fremere,
       arglist:[ws(fremo_roar_murmur,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% FRUI
lexarg(frui,
       arglist:[ws(fruor_enjoy,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:yes,constraints:[case:abl]]])]).



% FRUSTRARI
lexarg(frustrari,
       arglist:[ws(frustror_deceive_thwart,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% FUGARE
lexarg(fugare,
       arglist:[ws(fugo_put_to_flight,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% FUGERE
lexarg(fugere,
       arglist:[ws(fugio_flee,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(fugio_flee,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[]]])]).



% FULGERE
lexarg(fulgere,
       arglist:[ws(fulgeo_shine_flash,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% FUNDARE
lexarg(fundare,
       arglist:[ws(fundo_found_establish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FUNDERE
lexarg(fundere,
       arglist:[ws(fundo_pour_rout,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% FUNGI
lexarg(fungi,
       arglist:[ws(fungor_perform,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]])]).



% GAUDERE
lexarg(gaudere,
       arglist:[ws(gaudeo_rejoice,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% GEMERE
lexarg(gemere,
       arglist:[ws(gemo_groan,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(gemo_lament,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% GENERARE
lexarg(generare,
       arglist:[ws(genero_beget,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% GERERE
lexarg(gerere,
       arglist:[
             ws(gero_manage,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

              ws(bellum_gero_make_war_IDIOM,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, lex:bellum]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum, case:abl]]])]).



% GESTARE
lexarg(gestare,
       arglist:[ws(gesto_carry,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% GIGNERE
lexarg(gignere,
       arglist:[ws(gigno_bring_forth,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% GLORIARI
lexarg(gloriari,
       arglist:[ws(glorior_boast,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([de,in]),case:abl]]]),

                ws(glorior_boast_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% GRADI
lexarg(gradi,
       arglist:[ws(gradior_walk,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,per]),case:acc]]])]).



% GRASSARI
lexarg(grassari,
       arglist:[ws(grassor_proceed,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(grassor_attack,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% GRATULARI
lexarg(gratulari,
       arglist:[ws(gratulor_congratulate,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]])]).



% GUBERNARE
lexarg(gubernare,
       arglist:[ws(guberno_steer_govern,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% GUSTARE
lexarg(gustare,
       arglist:[ws(gusto_taste,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% HABERE
% Libellos Marci habet rex impudicos.
% Libellos impudicos habet regina documenta ingenii humani.
% Catilina nihil pensi neque sancti habere dicitur.
lexarg(habere,
       arglist:[ ws(habeo_have,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

         % adj as object_cplt
                ws(habeo_consider_as,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,gender:G,number:N]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, type:std, gender:G,number:N]]]),

         % np as object_cplt
                 ws(habeo_consider_as,tr_cod_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc,number:N1]],
                       object_cplt:[type:np,oblig:yes,constraints:[class:common,case:acc,number:N1]]]),

         % mwu  NIHIL PENSI NEQUE SANCTI HABERE
                 ws(mwu_nihil_pensi_neque_sancti_habeo_fear_neither_god_nor_man_IDIOM,tr_cod_cplt,clause:[],mwuw:2,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object_cplt:[type:phrase,frozen:yes,oblig:yes,constraints:[lex:nihil_pensi_neque_sancti]]])]).



% HABITARE
lexarg(habitare,
       arglist:[ws(habito_live_in,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% HAERERE
lexarg(haerere,
       arglist:[ws(haereo_stick,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]]),

                ws(haereo_cling_to,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% HAURIRE
lexarg(haurire,
       arglist:[ws(haurio_draw_drain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% HONORARE
lexarg(honorare,
       arglist:[ws(honoro_honour,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% HORRERE
lexarg(horrere,
       arglist:[ws(horreo_shudder_at,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(horreo_bristle_with,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% HORTARI
% Caesari erat eundum Romam ad senatores hortandos.
lexarg(hortari,
        arglist:[ws(hortor_exhort_to,tr,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                       object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                               argbound:yes,subordinator:or([ne,ut])]]])]).



% IACERE iaceo
lexarg(iacere,
       arglist:[ws(iaceo_lie_down,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% IACERE iacio
lexarg(iacere,
       arglist:[ws(iacio_throw,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).				



% IACTARE
lexarg(iactare,
       arglist:[ws(iacto_throw_boast,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% IGNORARE
lexarg(ignorare,
       arglist:[ws(ignoro_not_know,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(ignoro_not_know_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(ignoro_not_know_whether,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,
                              constraints:[type:finite,gap:[],mood:subjunctive,checkint:yes]]])]).



% IGNOSCERE
% Orat te mater ut filio ignoscas suo.
lexarg(ignoscere,
       arglist:[ws(ignosco_pardon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[sem:[hum],case:dat]]])]).



% ILLUSTRARE
lexarg(illustrare,
       arglist:[ws(illustro_illuminate_make_famous,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% IMITARI
lexarg(imitari,
       arglist:[ws(imitor_imitate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% IMMINERE
lexarg(imminere,
       arglist:[ws(immineo_hang_over_threaten,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% IMMITTERE
lexarg(immittere,
       arglist:[ws(immitto_send_in_discharge,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% IMPEDIRE
lexarg(impedire,
       arglist:[ws(impedio_hinder,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]]),

                ws(impedio_prevent_from,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,quominus])]]])]).



% IMPELLERE
lexarg(impellere,
       arglist:[ws(impello_incite_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:ut]]]),

                ws(impello_drive_on,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% IMPERARE
lexarg(imperare,
       arglist:[ws(impero_order_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]]),

                ws(impero_demand,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]]),

                ws(impero_rule_over,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% IMPETRARE
lexarg(impetrare,
       arglist:[ws(impetro_obtain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]]),

                ws(impetro_obtain_permission_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% IMPLERE
lexarg(implere,
       arglist:[ws(impleo_fill_fulfill,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:or([abl,gen])]]])]).



% IMPLICARE
lexarg(implicare,
       arglist:[ws(implico_entangle_involve,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% IMPONERE
lexarg(imponere,
       arglist:[ws(impono_impose,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% IMPRIMERE
lexarg(imprimere,
		arglist:[ws(imprimo_impress,tr_cod_coi,clause:[],mwuw:0,
           args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                 i_object:[type:np,oblig:yes,case:dat,constraints:[case:dat]],
                 object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INCEDERE
lexarg(incedere,
       arglist:[ws(incedo_advance_march,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,per]),case:acc]]])]).



% INCENDERE
lexarg(incendere,
       arglist:[ws(incendo_set_fire_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INCHOARE
lexarg(inchoare,
       arglist:[ws(inchoo_begin,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INCIDERE
lexarg(incidere,
       arglist:[ws(incido_fall_into,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,case:acc]]]),

                ws(incido_happen_to,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% INCIPERE
lexarg(incipere,
       arglist:[ ws(incipio_begin,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

               ws(incipio_begin,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]) ]).



% INCITARE
lexarg(incitare,
       arglist:[ws(incito_urge_on_arouse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% INCLUDERE
lexarg(includere,
       arglist:[ws(includo_shut_in_enclose,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% INCOLERE
lexarg(incolere,
       arglist:[ws(incolo_inhabit,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[loc]]]])]).



% INCUMBERE
lexarg(incumbere,
       arglist:[ws(incumbo_lean_upon_apply_oneself,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]]),

                ws(incumbo_lean_upon,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% INCUSARE
lexarg(incusare,
       arglist:[ws(incuso_accuse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      arg:[type:pred,oblig:no,constraints:[type:finite, subordinator:quod, gap:[], argbound:yes,mood:subjunctive]]])]).



% INDAGARE
lexarg(indagare,
       arglist:[ws(indago_track_down_investigate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INDICARE
% Me tabula sacer votiva paries indicat uvida suspendisse potenti vestimenta maris deo.
lexarg(indicare,
       arglist:[ws(indico_show_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% INDICERE
	  					  
   % mwu ALICUI BELLUM INDICERE
        lexarg(indicere,
		arglist:[ws(mwu_bellum_indico_declare_war_IDIOM,tr_cod_coi,clause:[],mwuw:2,
           args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                 i_object:[type:np,oblig:yes,case:dat,constraints:[case:dat, sem:[hum]]],
                 object:[type:np,oblig:yes,constraints:[case:acc, lex:bellum]]])]).



% INDUCERE
lexarg(inducere,
       arglist:[ws(induco_lead_into,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]]),

                ws(induco_persuade_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:ut]]])]).



% INDUERE
lexarg(induere,
       arglist:[ws(induo_put_on_clothe,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% INDULGERE
lexarg(indulgere,
       arglist:[ws(indulgeo_indulge_grant,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% INEPTIRE
lexarg(ineptire,
       arglist:[ws(ineptio_be_a_fool,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% INESSE
lexarg(inesse,
       arglist:[ws(insum_be_in,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]]),

                ws(insum_be_in,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% INFERRE
lexarg(inferre,
       arglist:[ws(infero_bring_in,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]]),

                ws(mwu_bellum_infero_wage_war_against_IDIOM,tr_cod_coi,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,lex:bellum]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% INFICERE
lexarg(inficere,
       arglist:[ws(inficio_stain_taint,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% INFIGERE
lexarg(infigere,
			  					         arglist:[ws(infigo_stick,tr_cod,clause:[],mwuw:0,
			  					                  args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
			  									  object_i:[type:np,oblig:yes,constraints:[case:dat]],
			  					                        object:[type:np,oblig:yes,constraints:[case:acc]]])]).						



% INGEMISCERE
lexarg(ingemiscere,
       arglist:[ws(ingemisco_groan_over,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% INGREDI
lexarg(ingredi,
       arglist:[ws(ingredior_enter,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(ingredior_enter,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,case:acc]]])]).



% INICERE
lexarg(inicere,
       arglist:[ws(inicio_throw_into_inspire,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(inicio_throw_into,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% INIRE
lexarg(inire,
       arglist:[ws(ineo_enter_upon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INNITI
lexarg(inniti,
       arglist:[ws(innitor_lean_upon_rely_on,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]]]),

                ws(innitor_lean_upon,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% INQUIRERE
lexarg(inquirere,
       arglist:[ws(inquiro_inquire_into,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([de,in]),case:abl]]]),

                ws(inquiro_search_into,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,case:acc]]])]).



% INSANIRE
% Insanit rex.
lexarg(insanire,
       arglist:[ws(insanio_be_mad,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% INSCRIBERE
lexarg(inscribere,
       arglist:[ws(inscribo_inscribe_entitle,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% INSEQUI
lexarg(insequi,
       arglist:[ws(insequor_pursue,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INSERERE
lexarg(inserere,
       arglist:[ws(insero_insert_graft,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% INSIDIARI
lexarg(insidiari,
       arglist:[ws(insidior_lie_in_wait_for,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% INSISTERE
lexarg(insistere,
       arglist:[ws(insisto_tread_upon_pursue,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(insisto_stand_upon,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,case:abl]]])]).



% INSTARE
lexarg(instare,
       arglist:[ws(insto_press_upon_be_at_hand,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% INSTITUERE
lexarg(instituere,
       arglist:[ws(instituo_establish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(instituo_begin_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% INSTRUERE
lexarg(instruere,
       arglist:[ws(instruo_draw_up_equip,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% INTELLEGERE
lexarg(intellegere,
       arglist:[ws(intellego_understand,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]]),

               ws(intellego_understand_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% INTENDERE
lexarg(intendere,
       arglist:[ws(intendo_intensify,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INTERCEDERE
lexarg(intercedere,
       arglist:[ws(intercedo_intervene,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:inter,case:acc]]])]).



% INTERDICERE (ALICUI AQUA ET IGNI INTERDICERE)
% Dicunt militibus malis aqua et igni praetorem interdixisse.
lexarg(interdicere,
       arglist:[ws(mwu_aqua_et_igni_interdico_exile_IDIOM,tr_cod_cplt,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:dat]],
                      object_cplt:[type:phrase,frozen:yes,oblig:yes,constraints:[lex:aqua_et_igni]]])]).



% INTERESSE
lexarg(interesse,
       arglist:[ws(intersum_be_present_at,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(intersum_be_between,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:inter,case:acc]]])]).



% INTERFICERE
% Rex, cum interfecisset Marcum, magnitudinem sceleris sui perspexit.
lexarg(interficere,
       arglist:[ws(interficio_kill,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% INTERIRE
lexarg(interire,
       arglist:[ws(intereo_perish,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% INTERMITTERE
lexarg(intermittere,
       arglist:[ws(intermitto_interrupt_neglect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(intermitto_cease_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% INTERPONERE
lexarg(interponere,
       arglist:[ws(interpono_place_between_interpose,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:inter,case:acc]]])]).



% INTERPRETARI
lexarg(interpretari,
       arglist:[ws(interpretor_interpret_explain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INTERROGARE					  
 lexarg(interrogare,
	    arglist:[ ws(interrogo_ask,tr_cod,clause:[],mwuw:0,
					                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					                       object:[type:pred,oblig:yes,
					                       constraints:[type:finite,gap:[],mood:subjunctive,checkint:yes]]])]).



% INTRARE
lexarg(intrare,
       arglist:[ws(intro_enter,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(intro_enter,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,case:acc]]])]).



% INTUERI
lexarg(intueri,
       arglist:[ws(intueor_look_at_consider,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% INUADERE
lexarg(inuadere,
       arglist:[ws(inuado_invade_attack,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(inuado_rush_into,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,case:acc]]])]).



% INVENIRE
lexarg(inuenire,
       arglist:[ws(inuenio_find_that_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(inuenio_find,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% INUIDERE
lexarg(inuidere,
       arglist:[ws(inuideo_envy,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% INUIDIARE
lexarg(inuidiare,
       arglist:[ws(inuidio_envy,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% INUITARE
lexarg(inuitare,
       arglist:[ws(inuito_invite,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% INUOLUERE
lexarg(inuoluere,
       arglist:[ws(inuoluo_wrap_up_envelop,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% IRASCI
lexarg(irasci,
       arglist:[ws(irascor_be_angry_with,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% IRE
% Eo Romam.
% Eo auxilium rogatum.
% Itum est in templum.
lexarg(ire,
       arglist:[ws(eo_go,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]), case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl,sem:[loc]]],
                      cplt:[type:np,oblig:no,constraints:[index:i(_),case:acc,sem:[city]]],                   % index:i(_) avoids dummy_nps
                      cplt:[type:pred,oblig:no,constraints:[type:nonfinite_i, mood:supine]] ]),

       % MWU : in sententiam alicuius pedibus ire 
                 ws(in_sententiam_alicujus_pedibus_eo_take_sides_with_IDIOM,intr,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:in,lex:sententia, case:acc]],
                      cplt:[type:np, oblig:yes, constraints:[case:abl, lex:pes, constituent_structure:pedibus]] ]), 
                                           % c_str constraint to make sure the whole cplt boils down to 'pedibus'

        % MWU : obuiam ire + datif
                 ws(obuiam_eo_oppose_IDIOM,intr,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:obuiam]] ])]).



% IRRITARE
lexarg(irritare,
       arglist:[ws(irrito_provoke,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% IRRUMPERE
lexarg(irrumpere,
       arglist:[ws(irrumpo_burst_into,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% IUBERE (+acc_cum_inf)
% Iussit omnes tacere.
lexarg(iubere,
       arglist:[ws(iubeo_order_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

               ws(iubeo_order,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],    % simple order ALP 196
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(iubeo_bid_goodday_IDIOM,tr_inf,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite, constituent_structure:[vg:[selected_reading:salveo_be_well]]
                     ]]])]).



% IUDICARE
lexarg(iudicare,
       arglist:[ws(iudico_judge,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(iudico_judge_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(iudico_judge_to_be,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc,type:std]]])]).					  



% IUNGERE
lexarg(iungere,
       arglist:[
             ws(iungo_yoke,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% IURARE
lexarg(iurare,
       arglist:[ws(iuro_swear_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(iuro_swear,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:per,case:acc]]]),

                ws(iuro_swear_by,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% IUUARE
lexarg(iuuare,
       arglist:[
             ws(iuuo_help,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% LABI
lexarg(labi,
       arglist:[ws(labor_slip_glide,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex,in])]]])]).



% LABORARE
lexarg(laborare,
       arglist:[ws(laboro_work,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% LACESSERE
lexarg(lacessere,
       arglist:[ws(lacesso_provoke,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% LACRIMARE
lexarg(lacrimare,
       arglist:[ws(lacrimo_weep,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(lacrimo_weep_for,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% LAEDERE
lexarg(laedere,
       arglist:[ws(laedo_harm,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% LAETARI
lexarg(laetari,
       arglist:[ws(laetor_rejoice,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% LAETIFICARE
lexarg(laetificare,
       arglist:[ws(laetifico_gladden,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% LARGIRI
lexarg(largiri,
       arglist:[ws(largior_bestow,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% LATERE
lexarg(latere,
       arglist:[ws(lateo_lie_hidden,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]]),

                ws(lateo_escape_notice_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% LAUARE
lexarg(lauare,
       arglist:[ws(lauo_wash,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% LAUDARE
% Laudamus te.
lexarg(laudare,
       arglist:[ws(laudo_praise,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% LEGARE
lexarg(legare,
       arglist:[ws(lego_dispatch_as_envoy,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]]),

                ws(lego_bequeath,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% LEGERE
lexarg(legere,
       arglist:[ws(lego_read,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(lego_choose,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% LENIRE
lexarg(lenire,
       arglist:[ws(lenio_soften,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



 % LEUARE
lexarg(leuare,
	   arglist:[ws(leuo_lessen,tr_cod,clause:[],mwuw:0,
			    args:[subject:[type:np,oblig:yes,constraints:[]],
					  object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% LIBERARE
lexarg(liberare,
       arglist:[ws(libero_free,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% LIGARE
lexarg(ligare,
       arglist:[ws(ligo_bind,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% LINQUERE
lexarg(linquere,
       arglist:[ws(linquo_leave,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% LITARE
lexarg(litare,
       arglist:[ws(lito_sacrifice_favourably,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% LOCARE
lexarg(locare,
       arglist:[ws(loco_place,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]]),

                ws(loco_contract_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:pred,oblig:yes,constraints:[type:gerund,local_case:acc]]])]).



% LOQUI
lexarg(loqui,
       arglist:[ws(loquor_speak,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de, case:abl]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum, case:abl, sem:[hum]]] ])]).



% LUCERE
lexarg(lucere,
       arglist:[ws(luceo_shine,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% LUCTARI
lexarg(luctari,
       arglist:[ws(luctor_wrestle_struggle,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]])]).



% LUDERE
% Eant lusum.
lexarg(ludere,
       arglist:[ws(ludo_play,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% LUERE
lexarg(luere,
       arglist:[ws(luo_atone_for,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% LUGERE
lexarg(lugere,
       arglist:[ws(lugeo_be_afflicted,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(lugeo_mourn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]]]),

                 ws(lugeo_lament,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).									  



% LUSTRARE
lexarg(lustrare,
       arglist:[ws(lustro_purify_traverse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MACERARE
lexarg(macerare,
       arglist:[ws(macero_torment,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% MACTARE
lexarg(mactare,
       arglist:[ws(macto_sacrifice_slay,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[divinity]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% MAERERE
lexarg(maerere,
       arglist:[ws(maereo_be_afflicted,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% MALEDICERE
lexarg(maledicere,
       arglist:[ws(maledico_revile,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% MALLE
lexarg(malle,
       arglist:[ws(malo_prefer,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(malo_prefer_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(malo_prefer_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



 % MANDARE
	 lexarg(mandare,
		  arglist:[ws(mando_entrust,tr_cod,clause:[],mwuw:0,
			    args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
			         object:[type:np,oblig:yes,constraints:[case:acc]],
					 i_object:[type:np,oblig:yes,constraints:[sem:[hum],case:dat]]])]).
					  



% MANDUCARE
lexarg(manducare,
       arglist:[ws(manduco_chew_eat,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MANERE
lexarg(manere,
       arglist:[ws(maneo_stay,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                prep_cplt:[type:pp,oblig:no,constraints:[prep:in, case:abl]]])]).



% MATURARE
lexarg(maturare,
       arglist:[ws(maturo_bring_to_maturity,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).
					  



% MEDERI
lexarg(mederi,
       arglist:[ws(medeor_heal,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% MEDITARI
lexarg(meditari,
       arglist:[ws(meditor_contemplate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(meditor_plan_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% MEMINI
% conjugated forms too few to be linked to a pattern
% entered separately as lex clauses
% Memento documenti patientiae nostrae.
lexarg(memini,
       arglist:[ws(memini_remember,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object_i:[type:np,oblig:no,constraints:[case:gen]]]),
					
				ws(memini_remember,tr_cod,clause:[],mwuw:0,
				               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
				                    object:[type:np,oblig:no,constraints:[case:acc]]]),	

                ws(memini_remember,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% MEMORARE
lexarg(memorare,
       arglist:[
             ws(memoro_recall,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MENTIRI
lexarg(mentiri,
       arglist:[ws(mentior_lie,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(mentior_falsely_claim_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% MERERE / MERERI
lexarg(merere,
       arglist:[ws(mereo_deserve_earn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(mereo_deserve_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% MERERI
lexarg(mereri,
       arglist:[ws(mereor_deserve_earn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(mereor_deserve_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% MERGERE
lexarg(mergere,
       arglist:[ws(mergo_plunge_sink,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% METERE
lexarg(metere,
       arglist:[ws(meto_reap,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% METIRI
lexarg(metiri,
       arglist:[ws(metior_measure,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% METUERE
lexarg(metuere,
       arglist:[
             ws(metuo_fear,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MIGRARE
lexarg(migrare,
       arglist:[ws(migro_migrate_depart,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ex,in])]]])]).



% MINARI
lexarg(minari,
       arglist:[ws(minor_threaten,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(minor_threaten_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% MINUERE
lexarg(minuere,
       arglist:[ws(minuo_diminish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MIRARI
lexarg(mirari,
       arglist:[ws(miror_wonder_at,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(miror_wonder_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% MISCERE
lexarg(miscere,
       arglist:[
             ws(misco_mix,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MISERERI
lexarg(misereri,
       arglist:[ws(misereor_pity,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      cplt:[type:np,oblig:yes,constraints:[case:gen,sem:[hum]]]])]).



% MITTERE
% Regina putat regem epistulas longas ad ancillam misisse.
% Dixit rex reginam librum pulchrum misisse Marco.
lexarg(mittere,
       arglist:[ws(mitto_send,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:pred,oblig:no,constraints:[type:nonfinite_i, mood:supine]], 
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]]]),

                 ws(mitto_send,tr_cod_prep_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       cplt:[type:pred,oblig:no,constraints:[type:nonfinite_i, mood:supine]],
                       prep_cplt:[type:pp,oblig:no,constraints:[case:acc,sem:[hum], prep:ad]]]),

                  ws(mitto_send,tr_cod_prep_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       prep_cplt:[type:pp,oblig:yes,constraints:[case:acc, prep:or([ad,in])]]])]).



% MODERARI
lexarg(moderari,
       arglist:[ws(moderor_restrain_govern,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(moderor_regulate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MOLIRI
lexarg(moliri,
       arglist:[ws(molior_contrive_build,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MOLLIRE
lexarg(mollire,
       arglist:[
             ws(mollio_appease,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% MONERE
lexarg(monere,
       arglist:[
             ws(moneo_advise,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]],
                      cplt:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% MONSTRARE
lexarg(monstrare,
       arglist:[ws(monstro_show_point_out,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]]),

                ws(monstro_show_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% MORARI
lexarg(morari,
       arglist:[ws(moror_tarry,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(moror_detain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MORI
lexarg(mori,
       arglist:[ws(mori_die,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[number:Nb,gender:Gender,case:Case,sem:[hum]]],
                      predicative:[type:adjp,oblig:no, 
     					         constraints:[number:Nb,gender:Gender,case:Case]]])]).



% MOVERE
lexarg(mouere,
       arglist:[ws(moueo_move,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(moueo_move,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MULCERE
lexarg(mulcere,
       arglist:[ws(mulceo_soothe_stroke,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% MUNIRE
lexarg(munire,
       arglist:[ws(munio_fortify,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% MUTARE
lexarg(mutare,
       arglist:[ws(muto_change,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]]),

                ws(muto_change,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% NANCISCI
lexarg(nancisci,
       arglist:[ws(nanciscor_obtain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% NARRARE
lexarg(narrare,
       arglist:[ws(narro_tell,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[abstract],case:acc]]]),

                ws(narro_tell_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% NASCI
lexarg(nasci,
       arglist:[ws(nasci_be_born,intr,clause:[],mwuw:0,
       args:[subject:[type:np,oblig:yes,constraints:[number:Nb,gender:Gender,case:Case]],
       predicative:[type:adjp,oblig:no, 
			         constraints:[number:Nb,gender:Gender,case:Case]]])]).
                



% NATARE
lexarg(natare,
       arglist:[ws(nato_swim,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% NAUIGARE
lexarg(nauigare,
       arglist:[ws(nauigo_sail,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,per]),case:acc]]]),

                ws(nauigo_sail_across,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% NECARE
lexarg(necare,
       arglist:[ws(neco_kill,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% NEGARE (+acc_cum_inf)
% Negat se libellos impudicos scribere.

% Cicero,  Epistulae ad Familiares 9.14.1.1:
% ***negant*** enim [se dubitare ***quin*** tu meis praeceptis et consiliis obtemperans
% praestantissimum te civem et singularem consulem praebeas].

% if the object arg is of type:pred, we add a feature inherited_pol:neg to the object pred
% when a constraint on neg polarity is checked, both the pol feature and the inherited_pol feature are queried
% if one of them matches, the constraint is deemed to be satisfied
% not clear yet how to make it work... !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

%  object:[type:pred,oblig:yes,inherited_pol:neg,constraints:[type:nonfinite]]])]). NEGARE Object Specs
% arglist:[ws(dubito_doubt,tr,clause:[[polarity:neg]],mwuw:0,                       DUBITARE Clause Constraints

lexarg(negare,
       arglist:[ws(nego_deny_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% NEGLEGERE
lexarg(neglegere,
       arglist:[ws(neglego_neglect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(neglego_neglect_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% NESCIRE
lexarg(nescire,
       arglist:[ws(nescio_not_know,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(nescio_not_know_how_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(nescio_not_know_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(nescio_not_know_whether,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,
                              constraints:[type:finite,gap:[],mood:subjunctive,checkint:yes]]])]).



% NITI
lexarg(niti,
       arglist:[ ws(nitor_endeavour,tr_inf,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(nitor_endeavour,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                              argbound:yes, subordinator:or([ne,ut])]]])]).



% NOCERE
lexarg(nocere,
       arglist:[ws(noceo_harm,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).
					  



% NOLLE
lexarg(nolle,
       arglist:[ws(nolo_be_unwilling_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(nolo_not_wish_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(nolo_not_wish_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% NOMINARE
lexarg(nominare,
       arglist:[ws(nomino_name,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(nomino_call_sby_sth,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:np,oblig:yes,constraints:[case:acc]]])]).



% NOSCERE
	% Nouerat virtutem tuam.
	lexarg(noscere,
       arglist:[ws(novi_know,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).
											  



% NOTARE
lexarg(notare,
       arglist:[ws(noto_blame,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:yes,constraints:[case:abl]]])]).



% NOUARE
lexarg(nouare,
       arglist:[ws(nouo_renew,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(mwu_res_nouo_revolt_IDIOM,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,lex:res,number:pl]]])]).



% NUBERE
lexarg(nubere,
       arglist:[ws(nubo_marry,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum],gender:fem]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum],gender:masc]]])]).



% NUDARE
lexarg(nudare,
       arglist:[ws(nudo_strip_expose,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% NUMERARE
lexarg(numerare,
       arglist:[ws(numero_number,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).
               



% NUNTIARE (+acc_cum_inf)
% Nuntiatum est hostes vinum amare.
lexarg(nuntiare,
       arglist:[ws(nuntio_announce_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% NUTRIRE
lexarg(nutrire,
       arglist:[ws(nutrio_nourish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).
					  



% OBICERE
lexarg(obicere,
       arglist:[ws(obicio_throw_in_way_expose,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% OBIECTARE
lexarg(obiectare,
       arglist:[ws(obiecto_reproach,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OBIIECERE
lexarg(obiicere,
       arglist:[ws(obiicio_throw,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OBIRE
lexarg(obire,
       arglist:[ws(obeo_go_to_discharge_die,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OBLIUISCI
% Non obliviscar sermones tuos - Pascal, Mémorial
% Oblita est periculi ancilla fortior dominis multis
% Obliuiscitur rex reginam epistulas longas scripsisse ancillae Marci.
lexarg(obliuisci,
       arglist:[ws(obliuiscor_forget,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object_i:[type:np,oblig:no,constraints:[case:gen]]]),
					 
				ws(obliuiscor_forget,tr_cod,clause:[],mwuw:0,
				               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
				                     object:[type:np,oblig:no,constraints:[case:acc]]]),	 
              
                ws(obliuiscor_forget_to,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

               ws(obliuiscor_forget,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,
                       constraints:[type:finite,gap:[],mood:subjunctive, flagint:wh_question]]]),

                ws(obliuiscor_forget_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% OBMUTESCERE
lexarg(obmutescere,
       arglist:[ws(obmutesco_grow_dumb,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% OBNITI
lexarg(obniti,
       arglist:[ws(obnitor_oppose,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% OBOEDIRE
lexarg(oboedire,
       arglist:[ws(oboedio_obey,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% OBSECRARE
lexarg(obsecrare,
       arglist:[ws(obsecro_beseech,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]]),

                ws(obsecro_implore_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% OBSEQUI
lexarg(obsequi,
       arglist:[ws(obsequor_comply_with,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% OBSERUARE
lexarg(obseruare,
       arglist:[ws(obseruo_watch_observe,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OBSIDERE
lexarg(obsidere,
       arglist:[ws(obsideo_besiege,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OBSTARE
lexarg(obstare,
       arglist:[ws(obsto_stand_in_the_way_of,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(obsto_prevent_from,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,quominus])]]])]).



% OBTEMPERARE
lexarg(obtemperare,
       arglist:[ws(obtempero_obey,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% OBTINERE
lexarg(obtinere,
       arglist:[ws(obtineo_hold_obtain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).					  





% OCCIDERE_1
lexarg(occidere_1,
       arglist:[ws(occido_1_fall_set,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% OCCIDERE_2
lexarg(occidere_2,
       arglist:[ws(occido_2_kill,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% OCCULERE
lexarg(occulere,
       arglist:[ws(occulo_conceal,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OCCULTARE
lexarg(occultare,
       arglist:[ws(occulto_hide,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% OCCUPARE
lexarg(occupare,
       arglist:[ws(occupo_invade,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OCCURRERE
lexarg(occurrere,
       arglist:[ws(occurro_occur,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     i_object:[type:np,oblig:no,constraints:[sem:[hum],case:dat]]])]).



% ODI
lexarg(odi,
       arglist:[ws(odi_hate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(odi_hate_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% OFFENDERE
lexarg(offendere,
       arglist:[ws(offendo_offend_strike,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OFFERRE
lexarg(offerre,
       arglist:[ws(offero_offer,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% OLFACERE
          lexarg(olfacere,
         arglist:[ ws(olfacio_smell,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc]]])]).
					  



% OMITTERE
lexarg(omittere,
       arglist:[ws(omitto_neglect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ONERARE
lexarg(onerare,
       arglist:[ws(onero_load_burden,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% OPERIRE
lexarg(operire,
       arglist:[ws(operio_cover,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% OPINARI
lexarg(opinari,
       arglist:[ws(opinor_suppose_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(opinor_think,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% OPORTERE
lexarg(oportere,
       arglist:[ws(oportet_it_is_necessary_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(oportet_it_is_necessary_that,intr,clause:[],mwuw:0,
                args:[subject:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]])]).



% OPPERIRI
lexarg(opperiri,
       arglist:[ws(opperior_wait_for,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% OPPONERE
lexarg(opponere,
       arglist:[ws(oppono_set_against,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% OPPRIMERE
lexarg(opprimere,
       arglist:[
             ws(opprimo_oppress,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:per]] ])]).



% OPPUGNARE
% Decem annos urbem oppugnaverunt.
lexarg(oppugnare,
       arglist:[ws(oppugno_attack,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% OPTARE
lexarg(optare,
       arglist:[ws(opto_choose,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
				      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab]],
                      object:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:or([ne,ut])]]]),

                ws(opto_choose,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ORARE
% Orat te mater ut filio ignoscas suo.
lexarg(orare,
       arglist:[ws(oro_ask,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:acc]],
                      object:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:or([ne,ut])]]])]).



% ORDINARE
lexarg(ordinare,
       arglist:[ws(ordino_arrange,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% ORDIRI
lexarg(ordiri,
       arglist:[ws(ordior_begin,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(ordior_begin_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% ORIRI
lexarg(oriri,
       arglist:[ws(orior_rise_spring_from,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% ORNARE
lexarg(ornare,
       arglist:[ws(orno_adorn_equip,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% OSCULARI
lexarg(osculari,
       arglist:[ws(osculor_kiss,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% OSTENDERE
lexarg(ostendere,
       arglist:[ws(ostendo_show_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                 ws(ostendo_show,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,
                       constraints:[type:finite,gap:[],mood:subjunctive, flagint:wh_question]]]),

                ws(ostendo_show,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]) ]).



% OSTENTARE
lexarg(ostentare,
       arglist:[ws(ostento_display_boast_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PACARE
lexarg(pacare,
       arglist:[ws(paco_pacify,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PAENITERE
lexarg(paenitere,
       arglist:[ws(paenitet_repent_of,tr_cod,clause:[],mwuw:0,
                args:[object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:gen]]]),

                ws(paenitet_repent_of_doing,tr_inf,clause:[],mwuw:0,
                args:[object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% PALLERE
lexarg(pallere,
       arglist:[ws(palleo_be_pale,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% PANDERE
lexarg(pandere,
       arglist:[ws(pando_spread_open,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PARARE
lexarg(parare,
       arglist:[
             ws(paro_prepare,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad]] ]),
					  
		      ws(paro_intend,tr_cod,clause:[],mwuw:0,
		                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
		                       object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]    ])  
					  
					  ]).



% PARCERE
lexarg(parcere,
       arglist:[ws(parco_spare,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(parco_abstain_from,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]) ]).



% PARERE_1 (parēre - obey / appear)
lexarg(parere_1,
       arglist:[ws(pareo_1_obey,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(paret_1_it_is_clear_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PARERE_2 (parĕre - bring forth / acquire)
lexarg(parere_2,
       arglist:[ws(pario_2_bring_forth_acquire,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% PARTIRI
lexarg(partiri,
       arglist:[ws(partior_divide_share,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% PASCERE
lexarg(pascere,
       arglist:[ws(pasco_feed,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% PATEFACERE
lexarg(patefacere,
       arglist:[ws(patefacio_discover,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PATERE
lexarg(patere,
       arglist:[ws(pateo_lie_open,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% PATI
lexarg(pati,
       arglist:[ws(patior_bear,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PAUERE
lexarg(pauere,
       arglist:[ws(paueo_fear,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% PECCARE
lexarg(peccare,
       arglist:[ws(pecco_sin_err,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% PELLERE
lexarg(pellere,
       arglist:[
             ws(pello_expulse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex])]] ]),

             ws(pello_expulse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]],
                      cplt:[type:np,oblig:yes,constraints:[case:abl]] ])]).



% PENDERE (pendēre - hang / depend on)
lexarg(pendere,
       arglist:[ws(pendeo_hang_depend,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% PENDERE_1 (pendēre - hang / depend on)
lexarg(pendere_1,
       arglist:[ws(pendeo_1_hang_depend,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% PENDERE_2 (pendĕre - weigh / pay)
lexarg(pendere_2,
       arglist:[ws(pendo_2_weigh_pay,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% PERAGERE
lexarg(peragere,
       arglist:[ws(perago_complete_carry_through,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERCIPERE
lexarg(percipere,
       arglist:[ws(percipio_perceive_receive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERCUTERE
lexarg(percutere,
       arglist:[ws(percutio_strike_pierce,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% PERDERE
% Quos uult perdere.
lexarg(perdere,
       arglist:[ws(perdo_ruin_or_lose,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERDUCERE
lexarg(perducere,
       arglist:[ws(perduco_lead_through_bring,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% PERFERRE
lexarg(perferre,
       arglist:[ws(perfero_endure_deliver,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% PERFICERE
lexarg(perficere,
       arglist:[ws(perficio_carry_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERFUNDERE
lexarg(perfundere,
       arglist:[ws(perfundo_drench,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERGERE
lexarg(pergere,
       arglist:[ws(pergo_proceed_continue_to,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]]),

                ws(pergo_continue_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% PERIRE
lexarg(perire,
       arglist:[ws(perire_perish,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% PERMANERE
lexarg(permanere,
       arglist:[ws(permaneo_remain,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).
					  



% PERMITTERE
lexarg(permittere,
       arglist:[ws(permitto_grant,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERMOVERE
       lexarg(permouere,
       arglist:[ ws(permoueo_move,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).
					  



% PERSEQUI
lexarg(persequi,
       arglist:[ws(persequor_pursue_follow_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERSPICERE
% Rex, cum interfecisset Marcum, magnitudinem sceleris sui perspexit.
lexarg(perspicere,
       arglist:[ws(perspicio_see,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERSUADERE
lexarg(persuadere,
       arglist:[ws(persuadeo_persuade_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]]),

                ws(persuadeo_convince_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PERTERRERE
lexarg(perterrere,
       arglist:[ws(perterreo_terrify_thoroughly,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% PERTINERE
lexarg(pertinere,
       arglist:[ws(pertineo_pertain_to,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ad,case:acc]]])]).



% PERTURBARE
lexarg(perturbare,
       arglist:[ws(perturbo_throw_into_confusion,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PERUENIRE
lexarg(peruenire,
       arglist:[ws(peruenio_arrive_at,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:or([ad,in]),case:acc]]])]).



% PETERE
% Petiuit consulatum magna cum cura.
% Thessaliam ex negotio petebam.
lexarg(petere,
       arglist:[ws(peto_try_to_reach_or_get,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(peto_consulatum_run_for_consul_IDIOM,tr_cod,clause:[],mwuw:2,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,lex:consulatus]]])]).



% PLACARE
lexarg(placare,
       arglist:[ws(placo_appease,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PLACERE
% Elige cui dicas : tu mihi sola places.
lexarg(placere,
       arglist:[ws(placeo_please,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]]])]).



% PLAUDERE
lexarg(plaudere,
       arglist:[ws(plaudo_applaud,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% POLLICERI
lexarg(polliceri,
		 arglist:[ws(polliceor_promise,tr_cod,clause:[],mwuw:0,
			     args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					   object:[type:np,oblig:yes,constraints:[case:acc]]])]).					 



% PONERE
% Italiam peto causa videndae Romae in montibus positae.
lexarg(ponere,
       arglist:[ws(pono_put,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[]]])]).



% POPULARI
lexarg(populari,
       arglist:[ws(populor_ravage_plunder,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PORRIGERE
lexarg(porrigere,
       arglist:[ws(porrigo_hand_out,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PORTARE
					  lexarg(portare,
					         arglist:[ws(porto_carry,tr_cod,clause:[],mwuw:0,
					                  args:[subject:[type:np,oblig:yes,constraints:[]],
					                        object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% POSCERE
lexarg(poscere,
       arglist:[ws(posco_demand,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% POSSE
lexarg(posse,
       arglist:[ws(possum_be_able_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% POSSIDERE
% Nostrae artes admirabilem utilitatem possident.
lexarg(possidere,
       arglist:[ws(possideo_possess,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% POSTULARE
lexarg(postulare,
       arglist:[ws(postulo_request,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]]),

               ws(postulo_require,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[thing]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(postulo_request,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% POTIRI
lexarg(potiri,
       arglist:[
             ws(potior_take_possession_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object_i:[type:np,oblig:yes,constraints:[case:or([gen,abl])]]])]).



% PRAEBERE
lexarg(praebere,
       arglist:[
         % adj as object_cplt
                ws(se_praebere_prove_oneself_to_be,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,lex:or([pp3refl,pp1sg,pp2sg,pp1pl,pp2pl])]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, type:std]]]),

         % np as object_cplt
                 ws(v_v,tr_cod_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc,lex:or([pp3refl,pp1sg,pp2sg,pp1pl,pp2pl])]],
                       object_cplt:[type:np,oblig:yes,constraints:[class:common,case:acc]]])]).



% PRAECEDERE
lexarg(praecedere,
       arglist:[ws(praecedo_go_before_surpass,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PRAECIPERE
lexarg(praecipere,
       arglist:[ws(praecipio_instruct_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]]),

                ws(praecipio_prescribe,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% PRAEDICARE
lexarg(praedicare,
       arglist:[ws(praedico_proclaim_praise,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(praedico_declare_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PRAEDICERE
      lexarg(praedicere,
       arglist:[ws(praedico_foretell,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).					  



% PRAEESSE
lexarg(praeesse,
       arglist:[ws(praesum_be_in_command_of,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% PRAEFERRE
lexarg(praeferre,
       arglist:[ws(praefero_prefer_carry_before,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% PRAEFICERE
lexarg(praeficere,
       arglist:[ws(praeficio_put_in_charge_of,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% PRAEMITTERE
lexarg(praemittere,
       arglist:[ws(praemitto_send_ahead,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% PRAESCRIBERE
lexarg(praescribere,
       arglist:[ws(praescribo_prescribe_order,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(praescribo_direct_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% PRAESTARE
lexarg(praestare,
       arglist:[ws(praesto_excel,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% PRAETERIRE
lexarg(praeterire,
       arglist:[ws(praetereo_pass_by_omit,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PRECARI
lexarg(precari,
       arglist:[ws(precor_pray_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(precor_pray_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% PREMERE
lexarg(premere,
       arglist:[ws(premo_oppress,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[thing]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% PROBARE
lexarg(probare,
       arglist:[ws(probo_approve_prove,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(probo_prove_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PROCEDERE
lexarg(procedere,
       arglist:[ws(procedo_advance_proceed,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% PROCULCARE
lexarg(proculcare,
       arglist:[ws(proculco_trample_down,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PROCURARE
lexarg(procurare,
       arglist:[ws(procuro_procure,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% PRODERE
lexarg(prodere,
       arglist:[ws(prodo_give_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
					  i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]]])]).



% PRODESSE
lexarg(prodesse,
       arglist:[ws(prosum_help,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     i_object:[type:np,oblig:yes,constraints:[case:dat, sem:[hum]]]])]).



% PRODUCERE
lexarg(producere,
       arglist:[ws(produco_lead_forth_prolong,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% PROELIARI
lexarg(proeliari,
       arglist:[ws(proelior_fight_battle,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]])]).



% PROFICISCI
lexarg(proficisci,
       arglist:[ws(proficiscor_leave,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      arg:[type:np,oblig:no,constraints:[case:acc,sem:[city]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ex,ab])]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad]]])]).



% PROFITERI
lexarg(profiteri,
       arglist:[ws(profiteor_declare_profess,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(profiteor_profess_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PROFUGERE
lexarg(profugere,
       arglist:[ws(profugio_flee_escape,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% PROGREDI
lexarg(progredi,
       arglist:[ws(progredior_advance,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% PROHIBERE
lexarg(prohibere,
       arglist:[ws(prohibeo_prevent_from,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]]),

                ws(prohibeo_forbid_to,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PROICERE
lexarg(proicere,
       arglist:[ws(proicio_throw_forth_abandon,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% PROMITTERE
lexarg(promittere,
       arglist:[ws(promitto_promise,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(promitto_promise_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PRONUNTIARE
lexarg(pronuntiare,
       arglist:[ws(pronuntio_proclaim_announce,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(pronuntio_declare_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PROPERARE
lexarg(properare,
       arglist:[ws(propero_hasten,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]]),

                ws(propero_hasten_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% PROPONERE
lexarg(proponere,
       arglist:[ws(propono_set_forth_propose,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(propono_declare_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% PROSEQUI
lexarg(prosequi,
       arglist:[ws(prosequor_escort_pursue,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% PROSPICERE
lexarg(prospicere,
       arglist:[ws(prospicio_look_out_forsee,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(prospicio_provide_for,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% PROUIDERE
lexarg(prouidere,
       arglist:[ws(prouideo_foresee_provide,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(prouideo_provide_for,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

                ws(prouideo_see_to_it_that_not,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                              argbound:yes, subordinator:ne]]])]).



% PROUOCARE
lexarg(prouocare,
       arglist:[ws(prouoco_call_forth_challenge,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).



% PUDERE
lexarg(pudere,
       arglist:[ws(pudet_be_ashamed_of,tr_cod,clause:[],mwuw:0,
                args:[object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      cplt:[type:np,oblig:no,constraints:[case:gen]]]),

                ws(pudet_be_ashamed_to,tr_inf,clause:[],mwuw:0,
                args:[object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% PUGNARE
% Pugnavere Romani cum Germanis.
lexarg(pugnare,
       arglist:[ws(pugno_fight,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum]]])]).



% PUNIRE
lexarg(punire,
       arglist:[ws(punio_punish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% PUTARE (+acc_cum_inf)
% Rex quem putas reginam amare amat ancillam reginae.
% Humani nihil a me alienum puto
lexarg(putare,
       arglist:[ws(puto_think_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

               ws(puto_think_that,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:gerund, local_case:acc]]]), 

               ws(puto_deem,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc,number:N,gender:G]],
                       object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, number:N,gender:G]]]),

                ws(puto_deem,tr_cod_cplt,clause:[],mwuw:0,                                       % ALP 196
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       object_cplt:[type:np,oblig:yes,constraints:[case:acc]]])]).



% QUAERERE
% Rex quaerebat uitam beatam in natura.
% Quaero num pater tuus uenerit.
% Quaero ueneritne pater tuus.
lexarg(quaerere,
       arglist:[ws(quaero_seek,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(quaero_ask,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,
                     constraints:[type:finite,gap:[],mood:subjunctive,checkint:yes]]])]).
                       



% QUATERE
lexarg(quatere,
       arglist:[
             ws(quatio_shake,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% QUERI
lexarg(queri,
       arglist:[
             ws(queror_complain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

             ws(queror_complain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:or([cum,apud])]],
                      object:[type:pred,oblig:no,constraints:[type:finite,gap:[],
                                                              argbound:yes, subordinator:quod]]]),
              ws(queror_complain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:de]]]),  

              ws(queror_complain,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

             ws(queror_complain,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],
                                                              argbound:yes, subordinator:quod]]])]).



% QUIESCERE
lexarg(quiescere,
       arglist:[ws(quiesco_rest_keep_quiet,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% RAPERE
lexarg(rapere,
       arglist:[ws(rapio_seize,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad]] ])]).



% RECEDERE
lexarg(recedere,
       arglist:[ws(recedo_withdraw_retire,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% RECIPERE
lexarg(recipere,
       arglist:[
             ws(recipio_receive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% RECITARE
lexarg(recitare,
       arglist:[ws(recito_read_aloud,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% RECOGNOSCERE
lexarg(recognoscere,
       arglist:[ws(recognosco_recognize_review,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% RECREARE
lexarg(recreare,
       arglist:[ws(recreo_refresh_revive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% RECUBARE
% Rege sub tegmine fagi recubante scribit regina epistulam ad servum Marci.
lexarg(recubare,
       arglist:[ws(recubo_lie_down,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[]]])]).



% RECUSARE
lexarg(recusare,
       arglist:[ws(recuso_refuse,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(recuso_refuse_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(recuso_refuse_to,tr,clause:[[polarity:neg]],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,quin,quominus])]]])]).



% REDDERE
lexarg(reddere,
       arglist:[ws(reddo_give_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
				      i_object:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(reddo_make,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc,number:N,gender:G]],
                       object_cplt:[type:adjp,oblig:yes,constraints:[case:acc, number:N,gender:G]]])]).



% REDIGERE
lexarg(redigere,
       arglist:[ws(redigo_reduce_bring_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% REDIMERE
lexarg(redimere,
       arglist:[ws(redimo_ransom_buy_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% REDIRE
	lexarg(redire,
        arglist:[ws(redeo_return,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]), case:acc]]  ])]).					  




% REDUCERE
lexarg(reducere,
       arglist:[ws(reduco_lead_back_restore,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% REFERRE
	% De re refertur.
	lexarg(referre,
       arglist:[ws(refero_relate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[]]])]).					  



% REFICERE
lexarg(reficere,
       arglist:[ws(reficio_repair_refresh,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% REGERE
lexarg(regere,
       arglist:[ws(rego_rule_guide,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% REGNARE
% Tres annos regnavit.
lexarg(regnare,
       arglist:[ws(regno_reign,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[number:Nb,gender:Gender,case:Case]],
                predicative:[type:adjp,oblig:no, 
     					         constraints:[number:Nb,gender:Gender,case:Case]]])]).



% REICERE
lexarg(reicere,
       arglist:[ws(reicio_reject_drive_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% RELINQUERE
lexarg(relinquere,
       arglist:[ws(relinquo_leave,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



					 
% REMANERE
      lexarg(remanere,
       arglist:[ws(remaneo_stay,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).					 



% REMITTERE
lexarg(remittere,
       arglist:[ws(remitto_send_back_relax,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% REMOUERE
lexarg(remouere,
       arglist:[ws(remoueo_remove_move_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% RENOVARE
% quies renovavit corpora animosque
lexarg(renouare,
       arglist:[ws(renouo_renew,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% RENUNTIARE
lexarg(renuntiare,
       arglist:[ws(renuntio_report_proclaim,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(renuntio_report_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% REPELLERE
lexarg(repellere,
       arglist:[ws(repello_drive_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% REPERIRE
lexarg(reperire,
					         arglist:[ws(reperio_find,tr_cod,clause:[],mwuw:0,
					                  args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					                        object:[type:np,oblig:yes,constraints:[case:acc]],
					                        prep_cplt:[type:pp,oblig:no,constraints:[]] ])]).



% REPETERE
lexarg(repetere,
       arglist:[ws(repeto_seek_again_reclaim,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% REPONERE
lexarg(reponere,
       arglist:[ws(repono_put_back_lay_aside,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% REPREHENDERE
lexarg(reprehendere,
       arglist:[ws(reprehendo_blame_criticize,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% REPRIMERE
lexarg(reprimere,
       arglist:[ws(reprimo_check_repress,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% REPUDIARE
lexarg(repudiare,
       arglist:[ws(repudio1_reject,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[abstract]]]]),

                ws(repudio2_repudiate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% REQUIRERE
lexarg(requirere,
       arglist:[ws(requiro_seek_require,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,ex]),case:abl]]])]).



% REOR (+acc_cum_inf)
% Omnes hostes rogaturos esse auxilium ratus est.
lexarg(reri,
       arglist:[ws(reor_think_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),
               
                ws(reor_think_it_appropriate_to,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:gerund,local_case:acc]]])]).



% RESIPISCERE
lexarg(resipiscere,
       arglist:[ws(resipisco_recover_senses,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% RESISTERE
lexarg(resistere,
       arglist:[ws(resisto_resist,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% RESPICERE
lexarg(respicere,
       arglist:[ws(respicio_look_back_at_regard,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(respicio_look_back,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]])]).
					  



% RESPONDERE
lexarg(respondere,
       arglist:[ws(respondo_answer,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]]),

                ws(respondo_answer_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(respondo_answer,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% RESTITUERE
lexarg(restituere,
       arglist:[ws(restituo_restore,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% RETINERE
lexarg(retinere,
       arglist:[ws(retineo_hold_back_retain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% REVERTERE
lexarg(reuertere,
       arglist:[ws(reuerto_turn_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% REUERTI
lexarg(reuerti,
       arglist:[ws(reuertor_return,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% REUOCARE
	lexarg(reuocare,
       arglist:[ws(reuoco_call_back,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]]])]).
					  



% RIDERE
lexarg(ridere,
       arglist:[ws(rideo_laugh,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                prep_cplt:[type:pp,oblig:no,constraints:[prep:ad]], 
                i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% ROGARE
% Eo auxilium rogatum.
% Rogebant quae fortuna exercitus esset.
% rogant tenerae sibi dem praecepta puellae

lexarg(rogare,
       arglist:[ws(rogo_ask_for,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(rogo_ask,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:acc]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:or([ne,ut])]]]),
                ws(rogo_ask,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]]),

               ws(rogo_ask,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,
                       constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]])]).



% RUERE
lexarg(ruere,
       arglist:[ws(ruo_rush_collapse,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% RUMPERE
lexarg(rumpere,
       arglist:[ws(rumpo_break_burst,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SACRIFICARE
lexarg(sacrificare,
       arglist:[ws(sacrifico_sacrifice,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% SAEUIRE
lexarg(saeuire,
       arglist:[ws(saeuio_rage,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% SALVERE
lexarg(saluere,
       arglist:[ws(salveo_be_well,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% SALUTARE
lexarg(salutare,
       arglist:[
             ws(saluto_greet,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc,sem:[hum]]]])]).
					  



% SANARE
lexarg(sanare,
       arglist:[ws(sano_heal,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% SANCIRE
lexarg(sancire,
       arglist:[ws(sancio_ratify_ordain,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% SAPERE
lexarg(sapere,
       arglist:[ws(sapio_be_wise,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),

                ws(sapio_taste_of,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SATISFACERE
            lexarg(satisfacere,
         arglist:[ ws(satisfacio_satisfy,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[sem:[hum],case:dat]]])]).
					  



% SCINDERE
lexarg(scindere,
       arglist:[ws(scindo_tear_split,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SCIRE (+acc_cum_inf)
% Vincere scis.
% Caesar se Germanos vicisse sciebat.
lexarg(scire,
       arglist:[ws(scio_know_that,tr_inf,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
			    prep_cplt:[type:pp,oblig:no,constraints:[prep:ex]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

			ws(scio_know_wh,tr_inf,clause:[],mwuw:0,
					                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
			   				        prep_cplt:[type:pp,oblig:no,constraints:[prep:ex]],
			                        object:[type:pred,oblig:yes,
			                                           constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]]),

         % + subjectless nonfinite clause - vincere scis
              ws(scio_know_how_to,tr_inf_no_subj,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
			    prep_cplt:[type:pp,oblig:no,constraints:[prep:ex]],
                    object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% SCRIBERE
lexarg(scribere,
       arglist:[ws(scribo_write,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,case:dat,constraints:[case:dat, sem:[hum]]]]),

                 ws(scribo_write,tr_cod_prep_cplt,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc]],
                       prep_cplt:[type:pp,oblig:no,constraints:[case:acc,sem:[hum], prep:ad]]])]).



% SECARE
lexarg(secare,
       arglist:[ws(seco_cut,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% SECEDERE
lexarg(secedere,
       arglist:[ws(secedo_withdraw_secede,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% SECERNERE
lexarg(secernere,
       arglist:[ws(secerno_separate_distinguish,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% SEDARE
lexarg(sedare,
       arglist:[
             ws(sedo_appease,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% SEDERE
lexarg(sedere,
       arglist:[ws(sedeo_sit,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% SEGREGARE
lexarg(segregare,
       arglist:[ws(segrego_separate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SENTIRE 
lexarg(sentire,
       arglist:[ws(sentio_perceive,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(sentio_perceive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(sentio_perceive,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,
                              constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]]]),

                ws(sentio_judge,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:de]]])]).



% SEPELIRE
lexarg(sepelire,
       arglist:[ws(sepelio_bury,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:abl]]])]).



% SEQUI I
% Sequuntur caedes.
lexarg(sequi_1,
       arglist:[ws(sequor_follow,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% SEQUI II
% Crediderunt me te secutum fuisse.
lexarg(sequi_2,
       arglist:[ws(sequor_follow,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SERERE (serō, sēuī, satum - sow)
lexarg(serere,
       arglist:[ws(sero_sow_plant,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SERERE_1 (serō, sēuī, satum - sow / plant)
lexarg(serere_1,
       arglist:[ws(sero_1_sow_plant,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SERERE_2 (serō, seruī, sertum - join / entwine)
lexarg(serere_2,
       arglist:[ws(sero_2_join_entwine,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]])]).



% SERPERE
% specifically handcrafted for Virgil's "Hanc sine tempora circum inter victrices hederam tibi serpere lauros"
lexarg(serpere,
       arglist:[ws(serpo_crawl,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     prep_cplt:[type:pp,oblig:yes,constraints:[prep:inter]],
                     prep_cplt:[type:pp,oblig:yes,constraints:[prep:circum]]])]).
					 



% SERUARE
% Aestiuo serues ubi piscem tempore quaeris? (Martial, 2.78)
% Aequam memento rebus in arduis servare mentem.(Hor.)
% Sic me servavit Apollo.(Hor.)
% Utinam omnes Marcus servare potuisset ! (Usus)

lexarg(seruare,
       arglist:[ws(servo_keep_safe,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[thing]]]]),
					  
	                  ws(servo_save,tr_cod,clause:[],mwuw:0,
	                  args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
	                        object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]]),		  

                ws(servo_keep,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:adjp,oblig:yes,constraints:[case:acc]]])]). 




% SERUIRE
lexarg(seruire,
       arglist:[ws(seruio_serve,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% SIGNARE
lexarg(signare,
       arglist:[ws(signo_mark_seal,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% SIGNIFICARE
lexarg(significare,
       arglist:[ws(significo_indicate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(significo_indicate_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% SILERE
lexarg(silere,
       arglist:[ws(sileo_be_silent,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]]),

                ws(sileo_keep_silent_about,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SIMULARE
lexarg(simulare,
       arglist:[ws(simulo_pretend,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(simulo_pretend_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% SINERE
lexarg(sinere,
arglist:[ws(sino_allow,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

           ws(sino_allow,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]])]).



% SISTERE
lexarg(sistere,
       arglist:[ws(sisto_stop_present,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(sisto_halt_stand,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% SOCIARE
lexarg(sociare,
       arglist:[ws(socio_unite_share,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:cum,case:abl]]])]).



% SOLERE
		  
% verb([v(solere,2,sole,xxx,xxx)],tr_cod,std).
% verb([v(solere,2,xxx,solit)],tr_cod,dep).

lexarg(solere,
       arglist:[ws(soleo_be_used_to,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[]],
                   object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).
					  



% SOLLICITARE
lexarg(sollicitare,
       arglist:[ws(sollicito_disturb_incite,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% SOLUERE
lexarg(soluere,
       arglist:[ws(soluo_release,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SONARE
lexarg(sonare,
       arglist:[ws(sono_sound_resound,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]]),

                ws(sono_utter_celebrate,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SPARGERE
lexarg(spargere,
       arglist:[ws(spargo_scatter_sprinkle,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:in,case:acc]]])]).



% SPECTARE
					  % spectatum veniunt Ovidius
					  lexarg(spectare,
					         arglist:[ws(specto_,tr_cod,clause:[],mwuw:0,
					                  args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
					                        object:[type:np,oblig:no,constraints:[case:acc]]]
					  )]).					  



% SPERARE
lexarg(sperare,
       arglist:[ws(spero_hope_for,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(spero_hope_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% SPERNERE
lexarg(spernere,
       arglist:[ws(sperno_spurn_despise,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SPIRARE
lexarg(spirare,
       arglist:[ws(spiro_breathe_blow,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]]),

                ws(spiro_breathe_forth,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SPOLIARE
lexarg(spoliare,
       arglist:[ws(spolio_strip_plunder,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:abl]]])]).



% SPONDERE
lexarg(spondere,
       arglist:[ws(spondeo_pledge,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(spondeo_promise_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% STARE
lexarg(stare,
       arglist:[ws(sto_stand,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]]),
				
				ws(sto_be_valid,intr,clause:[],mwuw:0,
				 args:[subject:[type:np,oblig:yes,constraints:[sem:[abstract]]]])]).



% STATUERE
lexarg(statuere,
       arglist:[ws(statuo_set_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(statuo_decide_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(statuo_decide_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% STERNERE
lexarg(sternere,
       arglist:[ws(sterno_spread_lay_low,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% STRINGERE
lexarg(stringere,
       arglist:[ws(stringo_draw_tighten,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% STUDERE
% nouis rebus studebat.
lexarg(studere,
       arglist:[ws(studeo_desire,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

               ws(studeo_want_to,tr_inf_no_subj,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% SUADERE
lexarg(suadere,
       arglist:[ws(suadeo_advise,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]]),

                ws(suadeo_advise_to,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:or([ne,ut])]]])]).



% SUBDUCERE
lexarg(subducere,
       arglist:[ws(subduco_withdraw_lead_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% SUBICERE
lexarg(subicere,
       arglist:[ws(subicio_place_under_subject,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% SUBIGERE
lexarg(subigere,
       arglist:[ws(subigo_compel,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes, subordinator:ut]]])]).



% SUBIRE
lexarg(subire,
       arglist:[ws(subeo_undergo_approach,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(subeo_go_under_come_up,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,sub]),case:acc]]])]).



% SUBLEUARE
lexarg(subleuare,
       arglist:[ws(subleuo_lift_up_relieve,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% SUBMITTERE
lexarg(submittere,
       arglist:[ws(submitto_lower_send_as_aid,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]])]).



% SUBSEQUI
lexarg(subsequi,
       arglist:[ws(subsequor_follow_closely,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SUBUENIRE
lexarg(subuenire,
       arglist:[ws(subuenio_come_to_aid_of,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% SUCCEDERE
lexarg(succedere,
       arglist:[ws(succedo_succeed_approach,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]]),

                ws(succedo_go_under_come_up,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,sub]),case:acc]]])]).



% SUCCURRERE
lexarg(succurrere,
       arglist:[ws(succurro_help,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% SUDARE
lexarg(sudare,
       arglist:[ws(sudo_sweat,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% SUFFICERE
lexarg(sufficere,
       arglist:[ws(sufficio_suffice_for,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% SUMERE
lexarg(sumere,
       arglist:[ws(sumo_take_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SUPERARE
lexarg(superare,
       arglist:[ws(supero_surmount,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SUPERESSE
lexarg(superesse,
       arglist:[ws(supersum_survive_remain_over,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      i_object:[type:np,oblig:no,constraints:[case:dat]]])]).



% SUPPLICARE
lexarg(supplicare,
       arglist:[ws(supplico_supplicate,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% SUPPRIMERE                                                                       
lexarg(supprimere,
       arglist:[
             ws(supprimo_stifle,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SURGERE
lexarg(surgere,
       arglist:[ws(surgo_rise,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ab,de,ex]),case:abl]]])]).



% SUSCIPERE
lexarg(suscipere,
       arglist:[ws(suscipio_undertake,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SUSPENDERE
% Me tabula sacer votiva paries indicat uvida suspendisse potenti vestimenta maris deo.
lexarg(suspendere,
       arglist:[ws(suspendo_dedicate,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[thing]]]])]).



% SUSPICARI
lexarg(suspicari,
       arglist:[ws(suspicor_suspect_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(suspicor_suspect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% SUSTINERE
lexarg(sustinere,
       arglist:[ws(sustineo_endure_withstand,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(sustineo_bear_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% TACERE
% Tacebant omnes oratores.
lexarg(tacere,
       arglist:[ws(taceo_keep_silent,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% TANGERE
lexarg(tangere,
       arglist:[ws(tango_touch,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TARDARE
lexarg(tardare,
       arglist:[ws(tardo_delay,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(tardo_linger,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% TEGERE
lexarg(tegere,
       arglist:[
             ws(tego_cover,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% TEMNERE
lexarg(temnere,
       arglist:[ws(temno_despise_scorn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TEMPERARE
lexarg(temperare,
       arglist:[ws(tempero_moderate_govern,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(tempero_refrain_from,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat]]])]).



% TEMPTARE
lexarg(temptare,
       arglist:[ws(tempto_try,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),
                ws(tempto_tempt,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TENDERE
lexarg(tendere,
       arglist:[ws(tendo_stretch_extend,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ad,case:acc]]]),

                ws(tendo_strive_head_for,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% TENERE
lexarg(tenere,
       arglist:[ws(teneo_hold,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]]),

                 ws(teneo_confine_to,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]],
                     adjunct:[type:adjunct,oblig:yes,constraints:[value:place]]
                     ]),
               
                 ws(teneo_consider,tr_cod_cplt,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                       object:[type:np,oblig:yes,constraints:[case:acc,number:N,gender:G]],
                       object_cplt:[type:np,oblig:yes,constraints:[case:acc, number:N,gender:G]]])]).



% TENTARE
  lexarg(tentare,
       arglist:[ws(tento_try,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                 ws(tento_tempt,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TENUARE
lexarg(tenuare,
       arglist:[ws(tenuo_lessen,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TERERE
lexarg(terere,
       arglist:[ws(tero_rub_wear_away_spend,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TERGERE
lexarg(tergere,
       arglist:[ws(tergeo_wipe_clean,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TERRERE
lexarg(terrere,
       arglist:[ws(terreo_frighten,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]]])]).



% TESTARI
lexarg(testari,
       arglist:[ws(testor_bear_witness,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(testor_declare_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).



% TEXERE
lexarg(texere,
       arglist:[ws(texo_weave,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TIMERE
% Timeo Danaos et dona ferentes.
% Timeo amicis meis.
% Timeo ne veniant ad urbem capiendam.
lexarg(timere,
       arglist:[ws(timeo_fear,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object:[type:np,oblig:yes,constraints:[case:acc]]]),

               ws(timeo_fear_for,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     i_object:[type:np,oblig:yes,constraints:[case:dat]]]),

               ws(timeo_fear_that,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,
                              constraints:[type:finite,gap:[],mood:subjunctive, argbound:yes,subordinator:or([ne,ut])]]])]).



% TINGERE
lexarg(tingere,
       arglist:[ws(tingo_dip_dye,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% TOLERARE
lexarg(tolerare,
       arglist:[ws(tolero_endure,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TOLLERE
lexarg(tollere,
       arglist:[
             ws(tollo_raise_up,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[]] ] )] ).



% TORQUERE
lexarg(torquere,
       arglist:[ws(torqueo_twist_torture,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TRADERE (+acc_cum_inf)
% Cicero litteras longas scribere traditur.
lexarg(tradere,
       arglist:[ws(trado_report_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),
             
                ws(trado_report,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]]]),

                ws(trado_yield,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% TRADUCERE
lexarg(traducere,
       arglist:[ws(traduco_lead_across_transfer,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,trans]),case:acc]]])]).



% TRAHERE
lexarg(trahere,
       arglist:[
             ws(traho_drag,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% TRAICERE
lexarg(traicere,
       arglist:[ws(traicio_throw_across_pierce,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([in,trans]),case:acc]]]),

                ws(traicio_cross_over,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% TRANSDUCERE
lexarg(transducere,
       arglist:[ws(transduco_lead_across,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:trans,case:acc]]])]).



% TRANSFERRE
lexarg(transferre,
       arglist:[ws(transfero_carry_across,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]),case:acc]]])]).



% TRANSIRE
lexarg(transire,
       arglist:[ws(transeo_spend,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc, sem:[time]]],
                       adjunct:[type:adjunct,oblig:yes,constraints:[value:manner_means]]])]).



% TREMERE
lexarg(tremere,
       arglist:[ws(tremo_tremble,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]]),

                ws(tremo_tremble_at,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% TRIBUERE
lexarg(tribuere,
       arglist:[ws(tribuo_assign_bestow,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:yes,constraints:[case:dat,sem:[hum]]]])]).



% TRIUMPHARE
lexarg(triumphare,
       arglist:[ws(triumpho_triumph,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:de,case:abl]]])]).



% TRUCIDARE
lexarg(trucidare,
       arglist:[
             ws(trucido_kill,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[sem:[hum],case:acc]]])]).



% TUERI
lexarg(tueri,
       arglist:[ws(tueor_protect_watch_over,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).
					  



% TURBARE
lexarg(turbare,
       arglist:[ws(turbo_disturb_throw_into_disorder,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UACARE
lexarg(uacare,
       arglist:[
             ws(uaco_be_available,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      arg:[type:np,oblig:no,constraints:[case:dat]]])]).
					  



% UADERE
lexarg(uadere,
       arglist:[ws(uado_go_advance,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in,per]),case:acc]]])]).



% UAGARI
lexarg(uagari,
       arglist:[ws(uagor_wander,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([in,per])]]])]).



% UALERE
lexarg(ualere,
       arglist:[ws(ualeo_be_strong_well,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]]),

                ws(ualeo_have_power_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(ualeo_avail_against,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,aduersus,contra]),case:acc]]])]).



% UALLARE
lexarg(uallare,
       arglist:[ws(uallo_protect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).	



% UASTARE
lexarg(uastare,
       arglist:[ws(uasto_lay_waste,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UEHERE
lexarg(uehere,
       arglist:[ws(ueho_carry_convey,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% UELLE
lexarg(uelle,
       arglist:[ws(uolo_wish_want,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(uolo_wish_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(uolo_wish_that,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(uolo_wish_that,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]])]).



% UENDERE
lexarg(uendere,
       arglist:[ws(uendo_sell,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% UENERARI
lexarg(uenerari,
       arglist:[ 
                ws(ueneror_adore,tr_cod,clause:[],mwuw:0,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[case:acc,sem:[divinity]]]])]).
					  



% UENIRE
% Timeo ne veniant.
lexarg(uenire,
       arglist:[ws(uenio_come,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]), case:acc]],
                      cplt:[type:np,oblig:no,constraints:[case:acc,sem:[city]]],
                      cplt:[type:pred,oblig:no,constraints:[type:nonfinite_i, mood:supine]] ])]).



% UERERI
% Ne hostis vincat vereor.
% Vereor Italiam petere.
lexarg(uereri,
       arglist:[ws(uereor_fear,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(uereor_fear,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                              argbound:yes, subordinator:or([ne,ut])]]])]).



% UERSARI
lexarg(uersari,
       arglist:[ws(uersor_dwell,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:or([cum,in]), case:abl]]])]).



% UERTERE
lexarg(uertere,
       arglist:[
             ws(uerto_turn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in])]] ])]).


% UESCI
lexarg(uesci,
       arglist:[ws(uescor_eat,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                     object_i:[type:np,oblig:yes,constraints:[case:abl]] ])]).
                   

% UESPERASCERE
lexarg(uesperascere,
       arglist:[ws(dies_uesperascit_it_is_getting_dark,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[lex:dies]]])]).



% UESTIRE
lexarg(uestire,
       arglist:[ws(uestio_clothe,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% UETARE
lexarg(uetare,
       arglist:[ws(ueto_forbid_to,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(ueto_forbid,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UEXARE
lexarg(uexare,
       arglist:[ws(uexo_harass,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UIDERE
% Italiam peto causa videndae Romae in montibus positae.
lexarg(uidere,
       arglist:[ws(uideo_see,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]]),

                ws(uideo_see,tr_inf,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),  

                ws(uideo_see,tr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:indicative,
                              argbound:yes, subordinator:ut]]])]).



% UIDERI
lexarg(uideri,
       arglist:[ws(uideor_seem,intr,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,                constraints:[case:C]],
                     i_object:[type:np,oblig:no,                constraints:[case:dat,sem:[hum]]],
                     predicative:[type:np,oblig:yes, 	
                                                                constraints:[case:C,class:common]]]),
             ws(uideor_seem,intr,clause:[],mwuw:0, 
              args:[subject:[type:np,oblig:yes,constraints:[]],
                     i_object:[type:np,oblig:no,                constraints:[case:dat,sem:[hum]]],
                     arg:[type:pred,oblig:yes,               constraints:[type:nonfinite_i]]]),

             ws(uideor_seem_appropriate,intr,clause:[],mwuw:2,                                      % weightier 
              args:[ arg:[type:np,oblig:yes,                constraints:[case:dat,sem:[hum]]],
                     subject:[type:pred,oblig:yes,               constraints:[type:nonfinite_i]]]),

             ws(uideor_seem,intr,clause:[],mwuw:0,  
               args:[subject:[type:np,oblig:yes,                 constraints:[number:Nb2,gender:Gender2,case:Case2]],
                     i_object:[type:np,oblig:no,                 constraints:[case:dat,sem:[hum]]],    
                     predicative:[type:adjp,oblig:yes, 
                   					         constraints:[number:Nb2,gender:Gender2,case:Case2]]]),

              ws(uideor_seem,intr,clause:[],mwuw:0,  
              args:[subject:[type:pred,oblig:yes,                 constraints:[type:nonfinite_i, mood:except([supine])]],
                              predicative:[type:adjp,oblig:yes,  constraints:[number:sing,gender:neuter,case:nom]]])]).



% UIGERE
lexarg(uigere,
       arglist:[ws(uigeo_thrive_flourish,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% UIGILARE
lexarg(uigilare,
       arglist:[ws(uigilo_keep_watch,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]]])]).



% UINCERE
% Vincere scis.
lexarg(uincere,
       arglist:[ws(uinco_win,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:no,constraints:[sem:[hum],case:acc]]])]).



% UINCIRE
lexarg(uincire,
       arglist:[ws(uincio_bind_fetter,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).



% UINDICARE
lexarg(uindicare,
       arglist:[ws(uindico_claim_avenge,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:ab,case:abl]]])]).



% UIOLARE
lexarg(uiolare,
       arglist:[ws(uiolo_violate_profane,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UISERE
lexarg(uisere,
       arglist:[ws(uiso_visit_inspect,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UITARE
% Parsimonia est ars uitandi sumptus superuacuos.
lexarg(uitare,
       arglist:[ws(uito_avoid,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UIUERE
% Vixerunt.
% Vixit vitam longam beatamque.
lexarg(uiuere,
       arglist:[ws(uiuo_live,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[number:Nb,gender:Gender,case:Case]],
                      predicative:[type:adjp,oblig:no, 
     					         constraints:[number:Nb,gender:Gender,case:Case]],
                      object:[type:np,oblig:no,constraints:[lex:uita,case:acc]]])]).



% ULCISCI
% contumeliam ultum ibat
lexarg(ulcisci,
       arglist:[ws(ulciscor_avenge,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UOCARE
% Nauta rationes puellae in dubium uocat.
% Vocavit matrem eius et non uenit.
lexarg(uocare,
       arglist:[ws(uoco_call,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      object_cplt:[type:np,oblig:no,constraints:[case:acc]]]),

                ws(uoco_call,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      prep_cplt:[type:pp,oblig:yes,constraints:[prep:ad, case:acc]]]),

                ws(uoco_call,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]]]),

         % mwu IN IUS VOCARE
             ws(mwu_in_ius_uoco_bring_to_court_IDIOM,tr_cod_cplt,clause:[],mwuw:2,
             args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                   object:[type:np,oblig:yes,constraints:[sem:[hum],case:acc]],
                   object_cplt:[type:phrase,frozen:yes,oblig:yes,constraints:[lex:in_ius]]]),
				   
        % mwu IN IUDICIUM VOCARE
            ws(mwu_in_iudicium_uoco_bring_to_court_IDIOM,tr_cod_cplt,clause:[],mwuw:2,
            args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                  object:[type:np,oblig:yes,constraints:[case:acc]],
                  object_cplt:[type:phrase,frozen:yes,oblig:yes,constraints:[lex:in_iudicium]]]),		   

         % mwu IN DUBIUM VOCARE
              ws(mwu_in_dubium_uoco_call_into_doubt_IDIOM,tr_cod_cplt,clause:[],mwuw:2,
              args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                    object:[type:np,oblig:yes,constraints:[sem:[abstract],case:acc]],
                    object_cplt:[type:phrase,frozen:yes,oblig:yes,constraints:[lex:in_dubium]]])]).



% UOLARE
       lexarg(uolare,
       arglist:[ws(uolo_fly,intr,clause:[],mwuw:0,
                  args:[subject:[type:np,oblig:yes,constraints:[]],
                      prep_cplt:[type:pp,oblig:no,constraints:[prep:or([ad,in]), case:acc]]])]).



% UOLUERE
lexarg(uoluere,
       arglist:[ws(uoluo_roll_revolve,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% UOMERE
lexarg(uomere,
       arglist:[ws(uomo_vomit,intr,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]]])]).



% UOUERE
lexarg(uouere,
       arglist:[ws(uoueo_vow,tr_cod_coi,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc]],
                      i_object:[type:np,oblig:no,constraints:[case:dat,sem:[divinity]]]]),

                ws(uoueo_vow_to,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]])]).



% URERE
lexarg(urere,
       arglist:[ws(uro_burn,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[case:acc]]])]).



% URGERE
lexarg(urgere,
       arglist:[ws(urgeo_press,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object:[type:np,oblig:no,constraints:[case:acc]]])]).



% USURPARE
lexarg(usurpare,
       arglist:[
             ws(usurpo_use,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:no,constraints:[case:acc]]])]).



% UTI
% Cicerone magistro usi sunt multi magistri.
lexarg(uti,
       arglist:[ws(utor_use,tr_cod,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     object_i:[type:np,oblig:yes,constraints:[case:abl]],
                     object_cplt:[type:np,oblig:no,constraints:[case:abl,lextype:full]]])]).
                    % prep_cplt:[type:pp,oblig:no,constraints:[prep:in, case:abl]]])]).




% UULNERARE
lexarg(uulnerare,
       arglist:[ws(uulnero_wound,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[sem:[hum]]],
                      object:[type:np,oblig:yes,constraints:[case:acc,sem:[hum]]],
                      adjunct:[type:np,oblig:no,constraints:[case:abl]]])]).
					  






%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%






% POSSE VELLE NOLLE MALLE and FIERI
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%




aux(posse, value:possibility_capacity).
aux(uelle, value:will).
% aux(cupere, value:will).
aux(studere, value:will).
aux(nolle, value:negative_will).
aux(malle, value:preference).
aux(solere, value:habit).
aux(debere, value:deontic).
aux(coepi, value:inchoative).
aux(incipere, value:inchoative).
aux(desinere, value:cessative).
aux(uideri, value:plausibility).
% aux(audere, value:dare).


% We regard the above verbs as aux when governing an infinitive, not an acc-cum-inf clause or a finite one


% POSSE (+ subjectless nonfinite clause)
% Legere possunt.
verb([v(aux,posse,possum,potes,potest,possumus,potestis,possunt,
            possim,possis,possit,possimus,possitis,possint,
            poteram,poteras,poterat,poteramus,poteratis,poterant,
            potero,poteris,poterit,poterimus,poteritis,poterunt,
            possem,posses,posset,possemus,possetis,possent,
            posse,potu)],tr_inf_no_subj,std).

lexarg(posse,
       arglist:[ws(possum_be_able_to,tr_inf_no_subj,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                
				% unum omnia posse
                
                ws(possum_be_able_to_do,tr_cod,clause:[],mwuw:0,
                args:[subject:[type:np,oblig:yes,constraints:[]],
                      object:[type:np,oblig:yes,constraints:[lex:or([omnis, nihil, nil]) ] ] ])]).  % ad hoc !!!





% VELLE (+ subjectless nonfinite clause)
%  Epistulas tuas legere uolo.
verb([v(aux,uelle,uolo,uis,uult,uolumus,uultis,uolunt,
        uelim,uelis,uelit,uelimus,uelitis,uelint,
        uolebam,uolebas,uolebat,uolebamus,uolebatis,uolebant,
        uolam,uoles,uolet,uolemus,uoletis,uolent,
        uellem,uelles,uellet,uollemus,uolletis,uollent,
        uelle,uolu)],tr_inf_no_subj,std).
		


% NOLLE (+ subjectless nonfinite clause)
% Nolite Lugdunum ire.
verb([v(aux,nolle,nolo,xxx,xxx,nolumus,xxx,nolunt,
        nolim,nolis,nolit,nolimus,nolitis,nolint,
        nolebam,nolebas,nolebat,nolebamus,nolebatis,nolebant,
        xxx,xxx,xxx,xxx,xxx,xxx,
        nollem,nolles,nollet,nollemus,nolletis,nollent,
        nolle,nolu)],tr_inf_no_subj,std).
		
		
% MALLE (+ subjectless nonfinite clause)
%  Rex Italiam petere mavult.
verb([v(aux,malle,malo,mauis,mauult,malumus,mauultis,malunt,
        malim,malis,malit,malimus,malitis,malint,
        malebam,malebas,malebat,malebamus,malebatis,malebant,
        xxx,xxx,xxx,xxx,xxx,xxx,
        mallem,malles,mallet,mallemus,malletis,mallent,
        malle,malu)],tr_inf_no_subj,std).



% FIERI
% Fit ut omnes me  libellos impudicos legere sciant.
% Fiat lux et facta est lux.
verb([v(aux,fieri,fio, fis,fit,fimus, fitis, fiunt,
        fiam, fias, fiat, fiamus, fiatis, fiant,
        fiebam,fiebas,fiebat,fiebamus,fiebatis,fiebant,
        fiam,fies,fiet,fiemus,fietis,fient,
        fierem,fieres,fieret,fieremus,fieretis,fierent,
        fieri,xxx)],vpred,std).

lexarg(fieri,
       arglist:[  ws(fio_become,vpred,clause:[],mwuw:0,
                 args:[subject:[type:np,oblig:yes,constraints:[case:or([nom,acc])]],
                 predicative:[type:np,oblig:yes, constraints:[case:or([nom,acc]), class:common]]]),

               ws(fio_become,vpred,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]]]),

               ws(fio_become,vpred,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                              argbound:yes,subordinator:ut]]])]).





% IMPERSONAL VERBS
%%%%%%%%%%%%%%%%%%

% CONSTAT
verb([v(imp,constat,constat,constet,constabat,constabit,constaret,constare,constit)],vimp,std).
lexarg(constat,
       arglist:[ws(constat_it_is_established_that,intr,clause:[],mwuw:0,
               args:[arg:[type:pred,oblig:yes,constraints:[type:nonfinite]]])]).
% DECET
verb([v(imp,decet,decet,deceat,decebat,decebit,deceret,decere,decu)],vimp,std).

lexarg(decet,
       arglist:[

               ws(decet_it_is_proper,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(decet_it_is_proper,tr_coi,clause:[],mwuw:0,
                args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                     arg:[type:np, oblig:no, constraints:[sem:[hum],case:or([dat,acc])] ]]),

  
                ws(decet_it_is_proper,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:np,oblig:yes,constraints:[]],
                     arg:[type:np, oblig:yes,constraints:[case:or([dat,acc]), sem:[hum]] ]])
  
               ] ).

% Note that we do not assign a frame where the subject is a non-finite incomplete predication (it lacks a subject) 
% and the arg is a noun phrase in the accusative,
% with a human referent.
% The problem with such treatment is that it does not make clear that the arg is in fact the subject of the non-finite predication; 
% the arg provides the subject that
% such predication lacks.
% We do not have 
% [0/omnes,1/homines,2/qui,3/de,4/dubiis,5/rebus,6/consultant,7/ab,8/ira,9/atque,10/misericordia,11/* uacuum,12/esse,13/decet,endpos(14)].
% We need uacuos, an accusative plural; similarly, the arg omnes homines is not a nominative, but an accusative; omnes * uiri is out.
% The obvious conclusion is that the accusative arg has to be the subject of the infinitive.
% The frame  has a single arg, an infinitive clause assigned as subject of decet.

              
% FALLIT
verb([v(imp,fallit,fallit,fallat,fallebat,fallet,falleret,fallere,fefell)],vimp,std).
lexarg(fallit,
       arglist:[ws(fallit_it_escapes,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                     arg:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]]])]).
% FUGIT
verb([v(imp,fugit,fugit,fugiat,fugiebat,fugiet,fugeret,fugere,fug)],vimp,std).
lexarg(fugit,
       arglist:[ws(fugit_it_escapes,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                    arg:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]]])]).
% INTEREST
verb([v(imp,interest,interest,intersit,intererat,intererit,interesset,interesse,interfu)],vimp,std).
lexarg(interest,
       arglist:[ws(interest_it_matters_that,intr,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite]],
                     arg:[type:np,oblig:no,constraints:[case:gen]],
                     arg:[type:adjp,oblig:no,constraints:[case:abl, type:poss]],
                      prep_cplt:[type:pp,oblig:no,constraints:[case:acc, prep:ad]]]),

                ws(interest_it_matters_that,intr,clause:[],mwuw:0,
               args:[arg:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]],
                      arg:[type:np,oblig:no,constraints:[case:gen]],
                     arg:[type:adjp,oblig:no,constraints:[case:abl, type:poss]],
                      prep_cplt:[type:pp,oblig:no,constraints:[case:acc, prep:ad]]] ),

                 ws(interest_it_matters_that,intr,clause:[],mwuw:0,
               args:[arg:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,argbound:yes, subordinator:or([ut,ne])]],
                     arg:[type:np,oblig:no,constraints:[case:gen]],
                     arg:[type:adjp,oblig:no,constraints:[case:abl, type:poss]],
                      prep_cplt:[type:pp,oblig:no,constraints:[case:acc, prep:ad]]] )]).
% IUUAT
verb([v(imp,iuuat,iuuat,iuuet,iuuabat,iuuabit,iuuaret,iuuare,iuu)],vimp,std).
lexarg(iuuat,
       arglist:[ws(iuuat_it_pleases,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                     arg:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]]])]).

% LIBET
verb([v(imp,libet,libet,libeat,libebat,libebit,liberet,libere,libu)],vimp,std).
lexarg(libet,
       arglist:[ws(libet_it_pleases,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                     arg:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]]])]).

% LICET
verb([v(imp,licet,licet,liceat,licebat,licebit,liceret,licere,licu)],vimp,std).

lexarg(licet,
       arglist:[ws(licet_permission_is_given_to,tr_coi,clause:[],mwuw:0,
               args:[arg:[type:np, oblig:no, constraints:[sem:[hum],case:dat]],
			   subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),
                
                 ws(licet_permission_is_given_to,intr,clause:[],mwuw:0,
               args:[arg:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]])]).


% OPORTET
verb([v(imp,oportet,oportet,oporteat,oportebat,oportebit,oporteret,oportere,oportu)],vimp,std).
lexarg(oportet,
       arglist:[ws(oportet_it_is_necessary_for_X_to,intr,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite]]]),

                ws(oportet_it_is_necessary_to,intr,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]]]),

                ws(oportet_it_is_necessary_that,intr,clause:[],mwuw:0,
               args:[arg:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive]]])]).

% PAENITET
verb([v(imp,paenitet,paenitet,paeniteat,paenitebat,paenitebit,paeniteret,paenitere,paenitu)],vimp,std).
lexarg(paenitet,
       arglist:[ws(paenitet_regret_doing,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
                     arg:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]]]),

                  % eos peccatorum paenitet
                ws(paenitet_regret,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:dummy],                  % the arglist needs a subject, a dummy one is provided. ????????????????????
                     arg:[type:np,oblig:yes,constraints:[case:gen]],
                     cplt:[type:np,oblig:yes,constraints:[case:acc, sem:[hum]]]])]).
% PERTINET
verb([v(imp,pertinet,pertinet,pertineat,pertinebat,pertinebit,pertineret,pertinere,pertinu)],vimp,std).
lexarg(pertinet,
       arglist:[ws(pertinet_it_is_important_that,intr,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite]],
                     prep_cplt:[type:pp,oblig:no,constraints:[case:acc, prep:ad]]]),

                ws(pertinet_it_is_important_that,intr,clause:[],mwuw:0,
               args:[arg:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive, checkint:yes]],
                     prep_cplt:[type:pp,oblig:no,constraints:[case:acc, prep:ad]]])]).
% PLACET
verb([v(imp,placet,placet,placeat,placebat,placebit,placeret,placere,placu)],vimp,std).
lexarg(placet,
       arglist:[ws(placet_it_be_decided_to,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
		arg:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]]]),

               ws(placet_it_be_decided_to,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite]]  ,
		arg:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]]]),

               ws(placet_it_be_decided_to,tr_coi,clause:[],mwuw:0,
               args:[arg:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,argbound:yes,subordinator:ut]],
		arg:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]]])]).

% Coniuratis tamen metu proditionis permotis placitum maturare caedem 15.52.1 Tac. Ann

/*

Reminder:

% PLACITUM

lex(placitum,v,[pos:v,class:vimp,type:supine,lex:placet,
                  voice:act,txt:placitum ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:3]).

lex(placitum,v,[pos:v,class:vimp,type:finite,lex:placet,
                  voice:act,txt:placitum ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:3]).
*/

/*

% Catered for under uideri
% UIDETUR
verb([v(imp,uidetur,uidetur,uideatur,uidebatur,uidebitur,uideretur,uideri,????)],vimp,std).
lexarg(uidetur,
       arglist:[ws(uidetur_it_seems_appropriate_to,tr_coi,clause:[],mwuw:0,
               args:[subject:[type:pred,oblig:yes,constraints:[type:nonfinite_i]],
		arg:[type:np,oblig:no,constraints:[case:dat, sem:[hum]]]])]).

*/             

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% SUM
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% ESSE is MUCH TOO expensive in the present framework
% sth will have to be done to improve efficiency

% !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
% ESSE, coordination and clause-level adjuncts are responsible for a large part of the inefficiency plaguing ALP
% !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

% problem with dummy subjects, very frequent here
% sumus enim sodomitae igne tantum perituri  --> we do not belong to a sodomita, we are sodomitae.....



verb([v(esse,3,xxx,fu,xxx)],v_esse,std).

lexarg(esse,
       arglist:[     % Marcus legatus est.
		 
                     ws(sum_be,v_esse,clause:[],mwuw:4,                              % priority to the most frequent case ALP 218
                        args:[subject:[type:np,oblig:yes,	
                                                                constraints:[number:Nb1,gender:Gender1,case:Case1]],
                              predicative:[type:np,oblig:yes, 	
                                                                constraints:[number:Nb1,gender:Gender1,case:Case1]]]),

                      % gender and nber constraints apply here because of the assigned priority in mwu slot
                    
                 
				   
				      % Pecunia magna documentum est avaritiae.
					  
                     ws(sum_be,v_esse,clause:[],mwuw:0,                              
                        args:[subject:[type:np,oblig:yes,	
                                                                constraints:[case:C]],
                              predicative:[type:np,oblig:yes, 	
                                                                constraints:[case:C]]]),

                      % gender and nber constraints on the predicative np would be too hard -
                      % the case constraint is the only one to be really binding
				 

                    
					 % Marcus bonus est.

                     ws(sum_be,v_esse,clause:[],mwuw:4,                       % weight assignment ALP 221
                        args:[subject:[type:np,oblig:yes,
                   					         constraints:[number:Nb2,gender:Gender2,case:Case2]],
                              predicative:[type:adjp,oblig:yes, 
                   					         constraints:[number:Nb2,gender:Gender2,case:Case2]]]),
                     % here the triple constraint is necessary



                     % Karthago delenda est.

                     ws(sum_be,v_esse,clause:[],mwuw:0,
                         args:[subject:[type:np,oblig:yes,
                                                                  constraints:[number:Nb2,gender:Gender2,case:Case2]],
                               predicative:[type:gerundive,oblig:yes, 
                                                                  constraints:[number:Nb2,gender:Gender2,case:Case2]]]),

                                 % if an arg is opened (dative np) for the subject of the gerund,
                                 % we have a case of 'est_alicui_have_to', for which see below

     
                     % Gallia est omnis divisa in partes tres.

                    % could also be a simple passive voice
                    % passive voice is preferred only if pp and esse are adjacent
                    % or esse is missing
                    % gallia divisa in partes tres (a Caesare)  / gallia est divisa / divisa est -> passive

    
                   ws(sum_be,v_esse,clause:[],mwuw:0,
                         args:[subject:[type:np,oblig:yes,
                                                                  constraints:[number:Nb2,gender:Gender2,case:Case2]],
                               predicative:[type:participle_clause,oblig:yes, 
                                                                  constraints:[number:Nb2,gender:Gender2,case:Case2]]]),


 

                   % Malum est insanire / quod boni maerebant incitamentum erat / Malum erat quod boni maerebant    


                          ws(sum_be,v_esse,clause:[],mwuw:0,
                       args:[subject:[type:pred,oblig:yes,
                                                                 constraints:[type:nonfinite_i, mood:except([supine])]],
                              predicative:[type:adjp,oblig:yes,  constraints:[number:sing,gender:neuter,case:nom]]]),

                      ws(sum_be,v_esse,clause:[],mwuw:0,
                          args:[subject:[type:free_sub,oblig:yes,
                                                                   constraints:[]],
                                predicative:[type:adjp,oblig:yes,  constraints:[number:sing,gender:neuter,case:nom]]]),

                       ws(sum_be,v_esse,clause:[],mwuw:0,
                          args:[subject:[type:free_sub,oblig:yes,
                                                                   constraints:[]],
                                predicative:[type:np,oblig:yes,    constraints:[number:sing,gender:neuter,case:nom]]]),



                  % Obliuisci est in nostra potestate.

                     ws(sum_be,v_esse,clause:[],mwuw:0,
                          args:[subject:[type:pred,oblig:yes,       constraints:[mood:except([supine])]],
                                predicative:[type:pp,oblig:yes,     constraints:[sem:[abstract]]]]),

             
              
			      % Marcus erat in templo.

                     ws(sum_be,v_esse,clause:[],mwuw:0,                              % severe semantic constraint - watch ... ALP 221
                         args:[subject:[type:np,oblig:yes,         constraints:[]],
                               predicative:[type:pp,oblig:yes,     constraints:[sem:[loc]]]]),


            
			       % Marcus erat Lugduni, domi

                     ws(sum_be_in,v_esse,clause:[],mwuw:0,
                        args:[subject:[type:np,oblig:yes,      constraints:[sem:[hum]]],
                              adjunct:[type:adjunct,oblig:yes, constraints:[value:place]]]),


           
		           % ubi, quando, cur, quare, etc. with esse

                     ws(sum_be_in,v_esse,clause:[],mwuw:0,
                        args:[subject:[type:np,oblig:yes,       constraints:[case:or([nom,acc])]],
                              predicative:[type:advp,oblig:yes, constraints:[type:int]]]),


               
			       % note below the semantic values assigned, perceptible in the translations:
                   % note also the bonuses assigned in the mwuw feature value
                   % for multi-word unit readings of configurations involving sum and extra
                   % syntactic and lexical material

                   % Opus est mihi Marci patientia.

                   ws(opus_est_need_IDIOM,v_esse,clause:[],mwuw:0,
                         args:[subject:[type:np,oblig:yes,      constraints:[number:sing,gender:neuter, lex:opus,txt:opus,pathlist:[_]]],
                               i_object:[type:np,oblig:yes,      constraints:[case:dat,sem:[hum]]],		% not really obligatory
                               object:[type:np,oblig:yes,       constraints:[case:abl]]]),

	        	% note the constraints on the subject:
		        % it must be a wordform whose lex is opus (used to avoid a context-retrievable subject being posited)
		        % it must be the wordform opus itself (opera, etc are not ok here)
		        % it must be on its own (pathlist value is made up of a single p(x,y) structure
                        % (the word opus cannot be qualified: * opus populorum)

            %         ws(facto_opus_est_need_to_be_done_IDIOM,v_esse,clause:[],mwuw:2,
             %            args:[subject:[type:np,oblig:yes,      constraints:[lex:opus,txt:opus,pathlist:[_]]],
              %                 i_object:[type:np,oblig:yes,      constraints:[case:dat,sem:[hum]]],		% not really obligatory
               %                object:[type:np,oblig:yes,       constraints:[case:abl]]]),



	        
				% Sapientis est consilium explicare suum  Cic
                % Suis autem incommodis graviter angi non amicum sed se ipsum amantis est. Cic

                   ws(est_alicuius_be_the_mark_of_IDIOM,v_esse,clause:[],mwuw:0,
                      args:[subject:[type:pred,oblig:yes,   constraints:[type:nonfinite_i,mood:except([supine])]],
                               arg:[type:np,oblig:yes,    constraints:[case:gen,sem:[hum]]]]),
                                                                                
	
        	% Caesari urbs erat capienda. (2)
                % Caesari eundum Romam erat.  (1)
                % the i_object slot houses the subject of the verb derived from the gerund

                % with true gerund (1):

                    ws(est_alicui_have_to_IDIOM,v_esse,clause:[],mwuw:2,
                        args:[subject:[type:pred,oblig:yes,     constraints:[type:gerund]],
                              agent:[type:np,oblig:yes,      constraints:[case:dat,sem:[hum]]]]),

                % with gerundive  (2):

                    ws(est_alicui_have_to_IDIOM,v_esse,clause:[],mwuw:2,
                       args:[subject:[type:np,oblig:yes,         constraints:[number:Nb2,gender:Gender2,case:Case2]],
                            predicative:[type:adjp,oblig:yes,   constraints:[type:gdiv,number:Nb2,gender:Gender2,case:Case2]],
                             agent:[type:np,oblig:yes,        constraints:[case:dat,sem:[hum]]]]),
							 
			
                      
		                     ws(est_alicui_have_to_IDIOM,v_esse,clause:[],mwuw:2,
		                        args:[subject:[type:np,oblig:yes,         constraints:[number:Nb2,gender:Gender2,case:Case2]],
		                             predicative:[type:adjp,oblig:yes,   constraints:[type:gdiv,number:Nb2,gender:Gender2,case:Case2]],
		                              agent:[type:pp,oblig:yes,        constraints:[prep:ab,sem:[hum]]]]),
						 

    
	
	            % necesse est


                    ws(necesse_est_be_necessary_IDIOM,v_esse,clause:[],mwuw:2,
                      args:[subject:[type:pred,oblig:yes,        constraints:[type:nonfinite_i, mood:except([supine])]],
                            predicative:[type:adjp,oblig:yes,    constraints:[lex:necesse]],
                            arg:[type:np,oblig:no,               constraints:[case:dat,sem:[hum]]]]),

                    ws(necesse_est_be_necessary_IDIOM,v_esse,clause:[],mwuw:2,
                       args:[subject:[type:pred,oblig:yes,        constraints:[type:nonfinite]],
                             predicative:[type:adjp,oblig:yes,    constraints:[lex:necesse]]]),

                    ws(necesse_est_be_necessary_IDIOM,v_esse,clause:[],mwuw:2,
                        args:[subject:[type:pred,oblig:yes,
                                                                   constraints:[type:finite,gap:[],mood:subjunctive,
                                                                                         argbound:yes, subordinator:ut]],
                              predicative:[type:adjp,oblig:yes,    constraints:[lex:necesse]]]),

                    ws(necesse_est_be_necessary_IDIOM,v_esse,clause:[],mwuw:2,
                         args:[arg:[type:pred,oblig:yes,
                                                                   constraints:[type:finite,gap:[],mood:subjunctive, 
                                                                                          argbound:no]],  % note arg, not subject
                               predicative:[type:adjp,oblig:yes,   constraints:[lex:necesse]]]),
                  

        
		         % Caesari est pecunia magna.

                    ws(est_alicui_possess_IDIOM,v_esse,clause:[],mwuw:1,                               % mwu weight was 2 modif ALP 218
                        args:[subject:[type:np,oblig:yes,         constraints:[case:or([nom,acc])]],
                              i_object:[type:np,oblig:yes,        constraints:[case:dat,sem:[hum]]]])]).





        

/*

			   
% FORE
lexarg(fore,
         arglist:[ws(fore_ut_future_passive,intr,clause:[],mwuw:2,
                        args:[subject:[type:pred,oblig:yes,constraints:[type:finite,gap:[],mood:subjunctive,
                                                                        subordinator:ut]]])]).
																		

																		
  % FORE as ESSE
  lex(fore,v,[pos:v,class:v_esse,type:nonfinite,lex:esse,
                     voice:act,txt:fore,tense:future,kind:std,mood:infinitive,
                     number:Nb,person:P]).

  % FORE as FORE
  lex(fore,v,[pos:v,class:v_fore,type:nonfinite,lex:fore,
                     voice:act,txt:fore,tense:future,kind:std,mood:infinitive,
                     number:Nb,person:P]).
  % ESSE
  lex(esse,v,[pos:v,class:v_esse,type:nonfinite,lex:esse,
                     voice:act,txt:esse,tense:present,kind:std,mood:infinitive,
                     number:Nb,person:P]).
        						   
				   			 
*/

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% ADJECTIVE AND NOUN ARG BEARERS
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


% TWO-TIER NOMINAL ARGUMENT SYSTEM (ADJECTIVES & NOUNS)

% Unified lookup called by arg_bearing adjs and nouns :
% Check per-lemma lexarg overrides first, then semantic/syntactic classes.

nominal_arg(Lex, Cat, ArgSpec) :-
    lexarg(Lex, arg:ArgSpec).
	
nominal_arg(Lex, Cat, ArgSpec) :-
    lex_class(Lex, Cat, Class),
    class_arg(Class, Cat, ArgSpec).


% --- CLASS-LEVEL ARGUMENT FRAMES ---

% 1. Desire / knowledge / skill adjectives (+ genitive NP or genitive gerund/gerundive)

class_arg(adj_gen_gerund, adj, [type:np,   constraints:[case:gen]]).
class_arg(adj_gen_gerund, adj, [type:pred, constraints:[local_case:gen, type:gerund]]).

% 2. Affect / proximity / utility adjectives (+ dative NP)

class_arg(adj_dat, adj, [type:np, constraints:[case:dat]]).

% 3. Fullness / abundance adjectives (+ genitive or ablative NP)

class_arg(adj_abundance, adj, [type:np, constraints:[case:or([gen, abl])]]).

% 4. Privation / separation adjectives (+ ab + abl PP or bare gen/abl NP)

class_arg(adj_privation, adj, [type:pp, constraints:[prep:ab, case:abl]]).
class_arg(adj_privation, adj, [type:np, constraints:[case:or([gen, abl])]]).

% 5. Abstract nouns licensing adnominal genitive gerunds / gerundives

class_arg(noun_gerund_gen, noun, [type:pred, constraints:[local_case:gen, type:gerund]]).

% 6. Nouns of report / thought / resolution licensing AcI complements

class_arg(noun_aci, noun, [type:pred, constraints:[type:nonfinite]]).

% 7. Deverbal / relational nouns taking a thematic genitive NP argument

class_arg(noun_theme_gen, noun, [type:np, constraints:[case:gen]]).


% --- CLASS-LEVEL FRAMES FOR FINITE CLAUSE COMPLEMENTS ---

% 8. Adjectives taking an indirect question (subjunctive + interrogative element)

class_arg(adj_ind_q, adj, [type:pred, constraints:[type:finite, gap:[], mood:subjunctive, checkint:yes]]).

% 9. Nouns taking an indirect question (e.g. quaestio, cura)

class_arg(noun_ind_q, noun, [type:pred, constraints:[type:finite, gap:[], mood:subjunctive, checkint:yes]]).

% 10. Nouns taking an ut/ne substantive clause (e.g. periculum, metus, cura, consilium, lex, edictum)

class_arg(noun_ut_ne, noun, [type:pred, constraints:[type:finite, gap:[], mood:subjunctive, argbound:yes, subordinator:or([ut, ne])]]).

% --- LEXICAL CLASS ASSIGNMENTS ---

% Adjectives

lex_class(auidus,    adj, adj_gen_gerund).
lex_class(cupidus,   adj, adj_gen_gerund).
lex_class(ignarus,   adj, adj_gen_gerund).
lex_class(peritus,   adj, adj_gen_gerund).
lex_class(conscius,  adj, adj_gen_gerund).
lex_class(memor,     adj, adj_gen_gerund).
lex_class(immemor,   adj, adj_gen_gerund).
lex_class(studiosus, adj, adj_gen_gerund).

lex_class(carus,     adj, adj_dat).
lex_class(supremus,  adj, adj_dat).
lex_class(ultimus,   adj, adj_dat).
lex_class(similis,   adj, adj_dat).
lex_class(dissimilis,adj, adj_dat).
lex_class(utilis,    adj, adj_dat).
lex_class(idoneus,   adj, adj_dat).
lex_class(proximus,  adj, adj_dat).

lex_class(plenus,    adj, adj_abundance).
lex_class(diues,     adj, adj_abundance).
lex_class(refertus,  adj, adj_abundance).
lex_class(onustus,   adj, adj_abundance).

lex_class(alienus,   adj, adj_privation).
lex_class(expers,    adj, adj_privation).
lex_class(uacuus,    adj, adj_privation).
lex_class(liber,     adj, adj_privation).

lex_class(incertus,   adj, adj_ind_q).
lex_class(dubius,     adj, adj_ind_q).
lex_class(nescius,    adj, adj_ind_q).
lex_class(ignarus,    adj, adj_ind_q).
lex_class(curiosus,   adj, adj_ind_q).

% Nouns

lex_class(amor,      noun, noun_gerund_gen).
lex_class(ars,       noun, noun_gerund_gen).
lex_class(causa,     noun, noun_gerund_gen).
lex_class(consilium, noun, noun_gerund_gen).
lex_class(facultas,  noun, noun_gerund_gen).
lex_class(initium,   noun, noun_gerund_gen).
lex_class(occasio,   noun, noun_gerund_gen).
lex_class(potestas,  noun, noun_gerund_gen).
lex_class(scientia,  noun, noun_gerund_gen).
lex_class(spes,      noun, noun_gerund_gen).
lex_class(studium,   noun, noun_gerund_gen).
lex_class(tempus,    noun, noun_gerund_gen).

lex_class(animus,    noun, noun_aci).
lex_class(consilium, noun, noun_aci).
lex_class(fama,      noun, noun_aci).
lex_class(nuntius,   noun, noun_aci).
lex_class(opinio,    noun, noun_aci).
lex_class(rumor,     noun, noun_aci).
lex_class(spes,      noun, noun_aci).


lex_class(defensor,    noun, noun_theme_gen).
lex_class(euentus,     noun, noun_theme_gen).
lex_class(auctor,      noun, noun_theme_gen).
lex_class(custos,      noun, noun_theme_gen).
lex_class(dux,         noun, noun_theme_gen).
lex_class(interfector, noun, noun_theme_gen).
lex_class(uictor,      noun, noun_theme_gen).
lex_class(amor,        noun, noun_theme_gen).
lex_class(cupiditas,   noun, noun_theme_gen).
lex_class(metus,       noun, noun_theme_gen).
lex_class(spes,        noun, noun_theme_gen).
lex_class(timor,       noun, noun_theme_gen).


% lex_class(dubitatio,  noun, noun_ind_q).
lex_class(quaestio,   noun, noun_ind_q).
lex_class(cura,       noun, noun_ind_q).

lex_class(consilium,  noun, noun_ut_ne).
lex_class(cura,       noun, noun_ut_ne).
lex_class(edictum,    noun, noun_ut_ne).
lex_class(lex,        noun, noun_ut_ne).
lex_class(metus,      noun, noun_ut_ne).
lex_class(periculum,  noun, noun_ut_ne).



% --- PER-LEMMA OVERRIDES (IDIOSYNCRATIC QUIRKS ONLY) ---


lexarg(infamis,    arg:[type:np,   constraints:[case:abl]]).
lexarg(ratus,      arg:[type:pp,   constraints:[prep:in, case:acc, lex:aeternum]]). % Tacitus

lexarg(crimen,     arg:[type:pp,   constraints:[prep:in, case:acc]]).
lexarg(diuersitas, arg:[type:pp,   constraints:[prep:inter, case:acc]]). % Tacitus
lexarg(quies,      arg:[type:pp,   constraints:[prep:inter, case:acc]]). % Livy
lexarg(studium,    arg:[type:pp,   constraints:[prep:in, case:acc]]).    % Cicero
  

/*
% arg-bearing adjectives
%%%%%%%%%%%%%%%%%%%%%%%%

% having two lexarg structures rather than a single one with optional arg seems to prove more efficient


lexarg(alienus,
      arg:[type:pp,oblig:no,constraints:[case:abl,sem:[hum], prep:ab]]).
	  
lexarg(auidus,
	        arg:[type:np,oblig:no,constraints:[case:gen]]).
			
lexarg(carus,
      arg:[type:np,oblig:no,constraints:[case:dat]]).

lexarg(cupidus,
      arg:[type:np,oblig:no,constraints:[case:gen]]).
lexarg(cupidus,
      arg:[type:pred, oblig:no,constraints:[local_case:gen,type:gerund]]).
	  
lexarg(expers,
	        arg:[type:np,oblig:no,constraints:[case:gen]]).	  	  
	  
lexarg(ignarus,
	        arg:[type:np,oblig:no,constraints:[case:gen]]).	  

lexarg(incertus,
      arg:[type:pred,oblig:no,constraints:[type:finite,gap:[],mood:subjunctive]]).

lexarg(infamis,
      arg:[type:np,oblig:no,constraints:[case:abl]]).

lexarg(peritus,
      arg:[type:np,oblig:no,constraints:[case:gen]]).
lexarg(peritus,
      arg:[type:pred, oblig:no,constraints:[local_case:gen,type:gerund]]).

lexarg(plenus,
      arg:[type:np,oblig:no,constraints:[case:or([gen,abl])]]).

lexarg(ratus,
      arg:[type:pp,oblig:yes,constraints:[prep:in,case:acc,lex:aeternum]]).


lexarg(supremus,
      arg:[type:np,oblig:no,constraints:[case:dat]]).

lexarg(ultimus,
      arg:[type:np,oblig:no,constraints:[case:dat]]).

lexarg(uacuus,
      arg:[type:pp,oblig:no,constraints:[case:abl,prep:ab]]).
lexarg(uacuus,
      arg:[type:np,oblig:no,constraints:[case:abl]]).




% arg-bearing nouns
%%%%%%%%%%%%%%%%%%%


lexarg(amor,
        arg:[type:pred, constraints:[local_case:gen,type:gerund]]).

% illum suis locis se tenere    animum                Caesar De Bello Civile Liber Tertius XLI 2
lexarg(animus,
       arg:[type:pred,constraints:[type:nonfinite]]).


lexarg(ars,
        arg:[type:pred, constraints:[local_case:gen,type:gerund]]).
		
lexarg(crimen,
       arg:[type:pp,constraints:[prep:in, case:acc]]).		

% defensor eius : his defensor
lexarg(defensor,
       arg:[type:np,constraints:[case:gen]]).

lexarg(diuersitas,
       arg:[type:pp,constraints:[prep:inter, case:acc]]).

% euentus eius : his death
lexarg(euentus,
       arg:[type:np,constraints:[case:gen]]).

% nuntium ... alam silianam sacramento Vitellii accessisse
lexarg(nuntius,
       arg:[type:pred,constraints:[type:nonfinite]]).


% quies inter labores
lexarg(quies,
       arg:[type:pp,constraints:[prep:inter, case:acc]]).

lexarg(scientia,
        arg:[type:pred, constraints:[local_case:gen,type:gerund]]).

% senatusconsultum - senatusconsultum de mathematicis Italia pellendis Tacitus Ann XII 52 3
% lexarg(senatusconsultum,
 %     arg:[type:pp,constraints:[prep:de]]).
% correct but time-consuming...

% spes 
 lexarg(spes,
       arg:[type:pred, constraints:[local_case:gen,type:gerund]]).


% studium - studia in eos a quibus prouincias contemni intellegunt Cic Pro Murena XX 42
 lexarg(studium,
       arg:[type:pp,constraints:[prep:in, case:acc]]).

% studium - studio uidendae nouae urbis TL Ab Urb 1982
 lexarg(studium,
       arg:[type:pred, constraints:[local_case:gen,type:gerund]]).


% initium - initium ferendi ad uespasianum imperii
 lexarg(initium,
       arg:[type:pred, constraints:[local_case:gen,type:gerund]]).


% tempus - differs curandi tempus in annum?
 lexarg(tempus,
       arg:[type:pred, constraints:[local_case:gen,type:gerund]]).

*/


/*
% included in the phrase negotium agere + gerund

lexarg(negotium,
        arg:[type:pred, constraints:[local_case:gen,type:gerund]]).
*/


% either we extend the args of scribere with ad+HUM or we associate the AD+NP as prep_cplt of
% an arg-bearing noun - not BOTH


/*
lexarg(epistula,
      arg:[type:pp,constraints:[case:acc,sem:[hum], prep:ad]]).

lexarg(litterae,
      arg:[type:pp,constraints:[case:acc,sem:[hum], prep:ad]]).
*/


%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


% ADJ and NOUN clauses need to be accessible as such, not only through the corresponding lex clauses
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%



adj(acer,acer,1,std,n:no,[acr,acerrim],[]).
adj(acer,acr,b2,std,n:no,[acer,acerrim],[]).
adj(acerbus,acerb,1,std,n:no,[acerb,acerbissim],[]).
adj(acutus,acut,1,std,n:no,[acut,acutissim],[]).
adj(admirabilis,admirabil,2,std,n:no,[admirabil,xxx],[]).
adj(aduersus,aduers,1,std,n:yes,[aduers,aduersissim],[]).
adj(aeger,aegr,1,std,n:no,[aegr,aegrissim],[]).
adj(aequalis,aequal,2,std,n:hpl,[aequal,aequalissim],[]).
adj(aequus,aequ,1,std,n:no,[aequ,aequissim],[]).
adj(aestiuus,aestiu,1,std,n:no,[xxx,xxx],[time]).
adj(aeternus,aetern,1,std,n:no,[xxx,xxx],[]).
adj(agrestis,agrest,2,std,n:no,[xxx,xxx],[]).
adj(alacer,alacr,b2,std,n:hpl,[alacr,xxx],[]).
adj(albus,alb,1,std,n:no,[xxx,xxx],[]).
adj(alienus,alien,1,std,n:no,[alien,alienissim],[]).
adj(alius,ali,a1,tool,n:no,[xxx,xxx],[]).
adj(alter,alter,a1,tool,n:yes,[xxx,xxx],[]).
adj(altus,alt,1,std,n:no,[alt,altissim],[]).
adj(amabilis,amabil,2,std,n:no,[amabil,amabilissim],[]).
adj(amarus,amar,1,std,n:no,[amar,amarissim],[]).
adj(amoenus,amoen,1,std,n:no,[amoen,amoenissim],[]).
adj(amplus,ampl,1,std,n:no,[ampl,amplissim],[]).
adj(anceps,ancipit,a2,std,n:no,[xxx,xxx],[]).
adj(angustus,angust,1,std,n:no,[angust,angustissim],[]).
adj(antiquus,antiqu,1,std,n:hpl,[antiqu,antiquissim],[]).
adj(anxius,anxi,1,std,n:hpl,[anxi,anxissim],[]).
adj(apertus,apert,1,std,n:no,[apert,apertissim],[]).
adj(aptus,apt,1,std,n:no,[apt,aptissim],[]).
adj(arduus,ardu,1,std,n:no,[ardu,arduissim],[]).
adj(argiletanus,argiletan,1,std,n:no,[xxx,xxx],[]).
adj(aridus,arid,1,std,n:no,[arid,aridissim],[]).
adj(armatus,armat,1,std,n:hpl,[armat,armatissim],[]).
adj(asper,asper,1,std,n:no,[asper,asperim],[]).
adj(assiduus,assidu,1,std,n:no,[assidu,assiduissim],[]).
adj(ater,atr,1,std,n:no,[atr,aterrim],[]).
adj(atrox,atroc,a2,std,n:no,[atroc,atrocissim],[]).
adj(attentus,attent,1,std,n:no,[attent,attentissim],[]).
adj(attonitus,attonit,1,std,n:hpl,[xxx,xxx],[]).
adj(auarus,auar,1,std,n:hpl,[auar,auarissim],[]).
adj(audax,audac,a2,std,n:hpl,[audac,audacissim],[]).
adj(auidus,auid,1,std,n:no,[auid,auidissim],[]).
adj(aureus,aure,1,std,n:no,[xxx,xxx],[]).
adj(barbarus,barbar,1,std,n:hpl,[barbar,barbarissim],[]).
adj(beatus,beat,1,std,n:hpl,[beat,beatissim],[]).
adj(bellus,bell,1,std,n:no,[bell,bellissim],[]).
adj(benignus,benign,1,std,n:hpl,[benign,benignissim],[]).
adj(blandus,bland,1,std,n:no,[bland,blandissim],[]).
adj(bonus,bon,1,std,n:hpl,[mel,optim],[]).
adj(breuis,breu,2,std,n:no,[breu,breuissim],[]).
adj(britannicus,britannic,1,std,n:no,[xxx,xxx],[]).
adj(caecus,caec,1,std,n:hpl,[caec,caecissim],[]).
adj(caelestis,caelest,2,std,n:no,[caelest,caelestissim],[]).
adj(calidus,calid,1,std,n:no,[calid,calidissim],[]).
adj(callidus,callid,1,std,n:hpl,[callid,callidissim],[]).
adj(candidus,candid,1,std,n:no,[candid,xxx],[]).
adj(canus,can,1,std,n:hpl,[xxx,xxx],[]).
adj(capitolinus,capitolin,1,std,n:no,[xxx,xxx],[]).
adj(carus,car,1,std,n:hpl,[car,carissim],[]).
adj(castus,cast,1,std,n:hpl,[cast,castissim],[]).
adj(cauus,cau,1,std,n:no,[xxx,xxx],[]).
adj(celeber,celebr,b2,std,n:no,[celebr,celeberrim],[]).
adj(celer,celer,a2,std,n:no,[celer,celerrim],[]).
adj(celerus,celer,1,std,n:no,[xxx,xxx],[]).
adj(celsus,cels,1,std,n:no,[cels,celsissim],[]).
adj(certus,cert,1,std,n:no,[cert,certissim],[]).
adj(ceterus,ceter,1,std,n:hpl,[xxx,xxx],[]).
adj(citus,cit,1,std,n:no,[cit,xxx],[]).
adj(ciuilis,ciuil,2,std,n:no,[xxx,xxx],[]).
adj(clarus,clar,1,std,n:yes,[clar,clarissim],[]).
adj(claudus,claud,1,std,n:hpl,[xxx,xxx],[]).
adj(clemens,clement,a2,std,n:hpl,[clement,clementissim],[]).
adj(commodus,commod,1,std,n:n,[commod,commodissim],[]).
adj(communis,commun,2,std,n:no,[commun,communissim],[]).
adj(concords,concord,a2,std,n:hpl,[concord,concordissim],[]).
adj(congruens,congruent,a2,std,n:no,[xxx,xxx],[]).
adj(conscriptus,conscript,1,std,n:hpl,[xxx,xxx],[hum]).
adj(constans,constant,a2,std,n:no,[constant,constantissim],[]).
adj(contentus,content,1,std,n:no,[content,contentissim],[]).
adj(continuus,continu,1,std,n:no,[xxx,xxx],[]).
adj(contrarius,contrari,1,std,n:no,[xxx,xxx],[]).
adj(copiosus,copios,1,std,n:no,[copios,copiosissim],[]).
adj(crassus,crass,1,std,n:no,[crass,crassissim],[]).
adj(creber,crebr,1,std,n:no,[crebr,creberrim],[]).
adj(crudelis,crudel,2,std,n:no,[crudel,crudelissim],[]).
adj(cunctus,cunct,1,std,n:yes,[xxx,xxx],[]).
adj(cupidus,cupid,1,std,n:hpl,[cupid,cupidissim],[hum]).
adj(curuus,curu,1,std,n:no,[xxx,xxx],[]).
adj(densus,dens,1,std,n:no,[dens,densissim],[]).
adj(desertus,desert,1,std,n:no,[desert,desertissim],[]).
adj(designatus,designat,1,std,n:hpl,[xxx,xxx],[hum]).
adj(dexter,dextr,1,std,n:no,[xxx,xxx],[]).
adj(difficilis,difficil,2,std,n:no,[difficil,difficilim],[]).
adj(dignus,dign,1,std,n:hpl,[dign,dignissim],[]).
adj(diligens,diligent,a2,std,n:hpl,[diligent,diligentissim],[]).
adj(dirus,dir,1,std,n:no,[dir,dirissim],[]).
adj(dissimilis,dissimil,2,std,n:no,[dissimil,dissimillim],[]).
adj(diuersus,diuers,1,std,n:yes,[xxx,xxx],[]).
adj(diues,diuit,b2,std,n:hpl,[diuit,diuitissim],[]).
adj(diuinus,diuin,1,std,n:no,[xxx,xxx],[]).
adj(diuturnus,diuturn,1,std,n:no,[diuturn,diuturnissim],[]).
adj(doctus,doct,1,std,n:yes,[doct,doctissim],[]).
adj(dubius,dubi,1,std,n:no,[xxx,xxx],[]).
adj(dulcis,dulc,2,std,n:no,[dulc,dulcissim],[]).
adj(durus,dur,1,std,n:no,[dur,durissim],[]).
adj(ebrius,ebri,1,std,n:hpl,[xxx,xxx],[]).
adj(egregius,egregi,1,std,n:no,[egregi,egregissim],[]).
adj(elegans,elegant,a2,std,n:no,[elegant,elegantissim],[]).
adj(euangelicus,euangelic,1,std,n:no,[xxx,xxx],[]).   % ALP 196
adj(exiguus,exigu,1,std,n:no,[exigu,exiguissim],[]).
adj(eximius,eximi,1,std,n:no,[xxx,xxx],[]).
adj(externus,extern,1,std,n:yes,[xxx,xxx],[]).
adj(extremus,extrem,1,std,n:yes,[xxx,xxx],[]).
adj(facetus,facet,1,std,n:hpl,[facet,facetissim],[]).
adj(facilis,facil,2,std,n:no,[facil,facillim],[]).
adj(falsus,fals,1,std,n:no,[xxx,xxx],[]).
adj(familiaris,familiar,2,std,n:no,[familiar,familiarissim],[]).
adj(famosus,famos,1,std,n:no,[famos,famosissim],[]).
adj(fatalis,fatal,2,std,n:no,[xxx,xxx],[]).
adj(felix,felic,a2,std,n:yes,[felic,felicissim],[]).
adj(ferox,feroc,a2,std,n:hpl,[feroc,ferocissim],[]).
adj(ferus,fer,1,std,n:no,[feroc,ferocissim],[]).
adj(fessus,fess,1,std,n:hpl,[xxx,xxx],[]).
adj(festus,fest,1,std,n:no,[xxx,xxx],[]).
adj(fidelis,fidel,2,std,n:hpl,[fidel,fidelissim],[]).
adj(fidus,fid,1,std,n:hpl,[fid,fidissim],[]).
adj(firmus,firm,1,std,n:no,[firm,firmissim],[]).
adj(flauus,flau,1,std,n:no,[xxx,xxx],[]).
adj(foedus,foed,1,std,n:no,[foed,foedissim],[]).
adj(formosus,formos,1,std,n:no,[formos,formosissim],[]).
adj(fortis,fort,2,std,n:no,[fort,fortissim],[]).
adj(fortunatus,fortunat,1,std,n:yes,[fortunat,fortunatissim],[]).
adj(fragilis,fragil,2,std,n:no,[fragil,fragilissim],[]).
adj(frequens,frequent,a2,std,n:no,[frequent,frequentissim],[]).
adj(frigidus,frigid,1,std,n:no,[frigid,frigidissim],[]).
adj(fuluus,fulu,1,std,n:no,[xxx,xxx],[]).
adj(geminus,gemin,1,std,n:hpl,[xxx,xxx],[]).
adj(germanicus,germanic,1,std,n:no,[xxx,xxx],[]).
adj(gloriosus,glorios,1,std,n:no,[glorios,gloriosissim],[]).
adj(gracilis,gracil,2,std,n:no,[gracil,gracilissim],[]).
adj(graecus,graec,1,std,n:no,[xxx,xxx],[]).
adj(grandis,grand,2,std,n:no,[grand,grandissim],[]).
adj(gratus,grat,1,std,n:hpl,[grat,gratissim],[]).
adj(grauis,grau,2,std,n:no,[grau,grauissim],[]).
adj(honestus,honest,1,std,n:hpl,[honest,honestissim],[]).
adj(humanus,human,1,std,n:no,[human,humanissim],[]).
adj(humilis,humil,2,std,n:hpl,[humil,humillim],[]).
adj(ignarus,ignar,1,std,n:hpl,[xxx,xxx],[]).
adj(ignauus,ignau,1,std,n:hpl,[ignau,ignauissim],[]).
adj(ignotus,ignot,1,std,n:hpl,[ignot,ignotissim],[]).
adj(immortalis,immortal,2,std,n:hpl,[xxx,xxx],[]).
adj(immotus,immot,1,std,n:no,[xxx,xxx],[]).
adj(impius,impi,1,std,n:hpl,[xxx,xxx],[]).
adj(improbus,improb,1,std,n:hpl,[improb,improbissim],[]).
adj(improuidus,improuid,1,std,n:no,[improuid,improuidissim],[]).
adj(impudicus,impudic,1,std,n:no,[impudic,impudicissim],[]).
adj(imus,im,1,std,n:yes,[xxx,xxx],[]).
adj(inanis,inan,2,std,n:no,[inan,inanissim],[]).
adj(incertus,incert,1,std,n:no,[incert,incertissim],[]).
adj(inclytus,inclyt,1,std,n:no,[xxx,xxx],[]).
adj(incolumis,incolum,2,std,n:hpl,[xxx,xxx],[]).
adj(incommodus,incommod,1,std,n:no,[incommod,incommodissim],[]).
adj(indignus,indign,1,std,n:hpl,[indign,indignissim],[]).
adj(inermis,inerm,2,std,n:hpl,[xxx,xxx],[]).
adj(infamis,infam,2,std,n:no,[infam,infamissim],[]).
adj(inferus,infer,1,std,n:no,[infer,xxx],[]).
adj(infirmus,infirm,1,std,n:hpl,[infirm,infirmissim],[]).
adj(ingens,ingent,a2,std,n:no,[ingent,ingentissim],[]).
adj(ingenuus,ingenu,1,std,n:hpl,[xxx,xxx],[]).
adj(ingratus,ingrat,1,std,n:hpl,[ingrat,ingratissim],[]).
adj(ingratus,ingrat,1,std,n:no,[ingrat,ingratissim],[]).
adj(inimicus,inimic,1,std,n:hpl,[inimic,inimicissim],[]).
adj(iniquus,iniqu,1,std,n:hpl,[iniqu,iniquissim],[]).
adj(iniustus,iniust,1,std,n:hpl,[iniust,iniustissim],[]).
adj(innocens,innocent,a2,std,n:hpl,[innocent,innocentissim],[]).
adj(innoxius,innoxi,1,std,n:no,[xxx,xxx],[]).
adj(insanus,insan,1,std,n:no,[insan,insanissim],[]).           
adj(insignis,insign,2,std,n:no,[insign,insignissim],[]).
adj(intactus,intact,1,std,n:no,[xxx,xxx],[]).
adj(integer,integr,1,std,n:no,[integr,integrissim],[]).
adj(intentus,intent,1,std,n:no,[intent,intentissim],[]).
adj(inuidus,inuid,1,std,n:hpl,[inuid,inuidissim],[]).
adj(inuitus,inuit,1,std,n:hpl,[xxx,xxx],[]).
adj(iocundus,iocund,1,std,n:hpl,[iocund,iocundissim],[]).
adj(iratus,irat,1,std,n:hpl,[irat,iratissim],[]).
adj(irritabilis,irritabil,2,std,n:no,[irritabil,irritabilissim],[]).
adj(irritus,irrit,1,std,n:no,[irrit,irritissim],[]).
adj(iucundus,iucund,1,std,n:hpl,[iucund,iucundissim],[]).
adj(iustus,iust,1,std,n:hpl,[iust,iustissim],[]).
adj(iuuenis,iuuen,2,std,n:hpl,[iuuen,iuuenissim],[]).
adj(laetus,laet,1,std,n:hpl,[laet,laetissim],[]).
adj(largus,larg,1,std,n:no,[larg,largissim],[]).
adj(lassus,lass,1,std,n:hpl,[xxx,xxx],[]).
adj(latus,lat,1,std,n:no,[lat,latissim],[]).
adj(lenis,len,2,std,n:no,[len,lenissim],[]).
adj(lentus,lent,1,std,n:no,[lent,lentissim],[]).
adj(leuis,leu,2,std,n:no,[leu,leuissim],[]).
adj(liber,liber,1,std,n:no,[liber,liberrim],[]).
adj(libidinosus,libidinos,1,std,n:hpl,[libidinos,libidinosissim],[]).
adj(liquidus,liquid,1,std,n:no,[liquid,liquidissim],[]).
adj(locuples,locuplet,a2,std,n:hpl,[locuplet,locupletissim],[]).
adj(longus,long,1,std,n:no,[long,longissim],[]).
adj(lubricus,lubric,1,std,n:no,[xxx,xxx],[]).
adj(lucidus,lucid,1,std,n:no,[lucid,lucidissim],[]).
adj(maestus,maest,1,std,n:hpl,[maest,maestissim],[]).
adj(magnus,magn,1,std,n:n,[ma,maxim],[]).
adj(malus,mal,1,std,n:n,[pe,pessim],[]).
adj(manifestus,manifest,1,std,n:no,[manifest,manifestissim],[]).
adj(maturus,matur,1,std,n:no,[matur,maturissim],[]).
adj(medius,medi,1,std,n:yes,[xxx,xxx],[]).
adj(memor,memor,a2,std,n:hpl,[xxx,xxx],[]).
adj(meus,me,1,poss,n:no,[xxx,xxx],[]).
adj(mirus,mir,1,std,n:no,[mir,mirissim],[]).
adj(miser,miser,1,std,n:hpl,[miser,miserrim],[]).
adj(mitis,mit,2,std,n:no,[mit,mitissim],[]).
adj(modestus,modest,1,std,n:hpl,[modest,modestissim],[]).
adj(molestus,molest,1,std,n:no,[molest,molestissim],[]).
adj(mollis,moll,2,std,n:no,[moll,mollissim],[]).
adj(mortalis,mortal,2,std,n:hpl,[xxx,xxx],[]).
adj(mortuus,mortu,1,std,n:hpl,[xxx,xxx],[]).
adj(multus,mult,1,std,n:pl,[xxx,xxx],[]).
adj(mundus,mund,1,std,n:no,[mund,mundissim],[]).
adj(mutus,mut,1,std,n:hpl,[xxx,xxx],[]).
adj(necessarius,necessari,1,std,n:hpl,[xxx,xxx],[]).
adj(nefarius,nefari,1,std,n:no,[nefari,nefarissim],[]).
adj(neuter,neutr,a1,tool,n:yes,[xxx,xxx],[]).
adj(niger,nigr,1,std,n:hpl,[nigr,nigrissim],[]).
adj(nimius,nimi,1,std,n:no,[xxx,xxx],[]).
adj(nobilis,nobil,2,std,n:hpl,[nobil,nobilissim],[]).
adj(nonnullus,nonnull,a1,tool,n:no,[xxx,xxx],[]).
adj(noster,nostr,1,poss,n:no,[xxx,xxx],[]).
adj(notus,not,1,std,n:no,[xxx,xxx],[]).
adj(nouus,nou,1,std,n:hpl,[recent,recentissim],[]).
adj(noxius,noxi,1,std,n:no,[xxx,xxx],[]).
adj(nudus,nud,1,std,n:hpl,[xxx,nudissim],[]).
adj(nullus,null,a1,tool,n:no,[xxx,xxx],[]).
adj(obnoxius,obnoxi,1,std,n:no,[xxx,xxx],[]).
adj(obscurus,obscur,1,std,n:no,[obscur,obscurissim],[]).
adj(omnis,omn,2,std,n:yes,[xxx,xxx],[]).
adj(onerosus,oneros,1,std,n:no,[oneros,onerosissim],[]).
adj(opportunus,opportun,1,std,n:no,[opportun,opportunissim],[]).
adj(otiosus,otios,1,std,n:hpl,[otios,otiosissim],[]).
adj(pallidus,pallid,1,std,n:no,[pallid,pallidissim],[]).
adj(par,par,a2,std,n:no,[xxx,xxx],[]).
adj(paratus,parat,1,std,n:no,[parat,paratissim],[]).
adj(paruulus,paruul,1,std,n:hpl,[xxx,xxx],[]).
adj(paruus,paru,1,std,n:hpl,[min,minim],[]).
adj(patiens,patient,a2,std,n:hpl,[patient,patientissim],[]).
adj(patulus,patul,1,std,n:no,[patul,patulissim],[]).
adj(paucus,pauc,1,std,n:pl,[pauc,paucissim],[]).
adj(pauidus,pauid,1,std,n:hpl,[pauid,pauidissim],[]).
adj(pauper,pauper,b2,std,n:hpl,[pauper,pauperrim],[]).
adj(perfidus,perfid,1,std,n:hpl,[xxx,xxx],[]).
adj(pergratus,pergrat,1,std,n:no,[pergrat,pergratissim],[]).
adj(periculosus,periculos,1,std,n:no,[periculos,periculosissim],[]).
adj(peritus,perit,1,std,n:hpl,[perit,peritissim],[]).
adj(perpetuus,perpetu,1,std,n:no,[xxx,xxx],[]).
adj(piger,pigr,1,std,n:hpl,[pigr,pigerrim],[]).
adj(pinguis,pingu,2,std,n:no,[pingu,pinguissim],[]).
adj(pius,pi,1,std,n:no,[xxx,xxx],[]).
adj(placidus,placid,1,std,n:no,[placid,placidissim],[]).
adj(plenus,plen,1,std,n:no,[plen,plenissim],[]).
adj(posterus,poster,1,std,n:hpl,[poster,xxx],[]).
adj(potens,potent,a2,std,n:yes,[potent,potentissim],[]).
adj(praeceps,praecipit,a2,std,n:no,[xxx,xxx],[]).
adj(praecipuus,praecipu,1,std,n:no,[xxx,xxx],[]).
adj(praeditus,praedit,1,std,n:no,[xxx,xxx],[]).
adj(praesens,praesent,a2,std,n:hpl,[praesent,praesentissim],[]).
adj(praestans,praestant,a2,std,n:no,[praestant,praestantissim],[]).
adj(praeteritus,praeterit,1,std,n:no,[xxx,xxx],[]).
adj(primus,prim,1,std,n:yes,[xxx,xxx],[]).
adj(princeps,princip,a2,std,n:no,[xxx,xxx],[]).
adj(priuatus,priuat,1,std,n:no,[priuat,priuatissim],[]).
adj(probrosus,probros,1,std,n:no,[probros,probrosissim],[]).
adj(probus,prob,1,std,n:hpl,[prob,probissim],[]).
adj(profundus,profund,1,std,n:no,[profund,profundissim],[]).
adj(promptus,prompt,1,std,n:no,[prompt,promptissim],[]).
adj(pronus,pron,1,std,n:no,[pron,pronissim],[]).
adj(propinquus,propinqu,1,std,n:no,[prop,proxim],[]).
adj(proprius,propri,1,std,n:no,[xxx,xxx],[]).
adj(prosper,prosper,1,std,n:hpl,[prosper,prosperrim],[]).
adj(prudens,prudent,a2,std,n:hpl,[prudent,prudentissim],[]).
adj(publicus,public,1,std,n:no,[public,publicissim],[]).
adj(pudicus,pudic,1,std,n:hpl,[pudic,pudicissim],[]).
adj(pulcher,pulchr,1,std,n:hpl,[pulchr,pulcherrim],[]).
adj(purus,pur,1,std,n:no,[pur,purissim],[]).
adj(qualis,qual,2,int,n:no,[xxx,xxx],[]).
adj(quantus,quant,1,int,[xxx,xxx],[]).
adj(quietus,quiet,1,std,n:no,[quiet,quietissim],[]).
adj(rapidus,rapid,1,std,n:no,[rapid,rapidissim],[]).
adj(rarus,rar,1,std,n:no,[rar,rarissim],[]).
adj(ratus,rat,1,std,n:n,[xxx,xxx],[]).
adj(recens,recent,a2,std,n:no,[recent,recentissim],[]).
adj(rectus,rect,1,std,n:no,[rect,rectissim],[]).
adj(regius,regi,1,std,n:no,[xxx,xxx],[]).
adj(reliquus,reliqu,1,std,n:no,[xxx,xxx],[]).
adj(repentinus,repentin,1,std,n:no,[xxx,xxx],[]).
adj(robustus,robust,1,std,n:no,[robust,robustissim],[]).
adj(romanus,roman,1,std,n:no,[xxx,xxx],[]).
adj(ruber,rubr,1,std,n:no,[rubr,ruberrim],[]).
adj(rudis,rud,2,std,n:hpl,[rud,rudissim],[]).
adj(rusticus,rustic,1,std,n:no,[rustic,rusticissim],[]).
adj(sacer,sacr,1,std,n:n,[sanct,sanctissim],[]).
adj(saeuus,saeu,1,std,n:hpl,[saeu,saeuissim],[]).
adj(saluber,salubr,b2,std,n:no,[salubr,saluberrim],[]).
adj(saluus,salu,1,std,n:hpl,[xxx,xxx],[]).
adj(sanctus,sanct,1,std,n:hpl,[sanct,sanctissim],[]).
adj(sanus,san,1,std,n:no,[san,sanissim],[]).
adj(sapiens,sapient,a2,std,n:yes,[sapient,sapientissim],[]).
adj(saucia,sauci,1,std,n:hpl,[xxx,xxx],[]).
adj(scelestus,scelest,1,std,n:hpl,[scelest,scelestissim],[]).
adj(secundus,secund,1,std,n:no,[xxx,xxx],[]).
adj(securus,secur,1,std,n:no,[secur,securissim],[]).
adj(senatorius,senatori,1,std,n:hpl,[xxx,xxx],[]).
adj(septimus,septim,1,std,n:no,[xxx,xxx],[]).
adj(serenus,seren,1,std,n:no,[seren,serenissim],[]).
adj(serius,seri,1,std,n:no,[xxx,xxx],[]).
adj(seuerus,seuer,1,std,n:hpl,[seuer,seuerissim],[]).
adj(siccus,sicc,1,std,n:no,[sicc,siccissim],[]).
adj(silianus,silian,1,std,n:no,[xxx,xxx],[]).
adj(similis,simil,2,std,n:no,[simil,similissim],[]).
adj(simplex,simplic,a2,std,n:hpl,[simplic,simplicissim],[]).
adj(singularis,singular,2,std,n:no,[singular,singularissim],[]).
adj(sinister,sinistr,1,std,n:no,[xxx,xxx],[]).
adj(sobrius,sobri,1,std,n:hpl,[xxx,xxx],[]).
adj(sollicitus,sollicit,1,std,n:hpl,[sollicit,sollicitissim],[]).
adj(solus,sol,a1,std,n:no,[xxx,xxx],[]).   
adj(sordidus,sordid,1,std,n:no,[sordid,sordidissim],[]).
adj(sospes,sospit,a2,std,n:no,[xxx,xxx],[]).
adj(splendidus,splendid,1,std,n:no,[splendid,splendidissim],[]).
adj(strenuus,strenu,1,std,n:hpl,[strenu,strenuissim],[]).
adj(stultus,stult,1,std,n:hpl,[stult,stultissim],[]).
adj(suauis,suau,2,std,n:no,[suau,suauissim],[]).
adj(subitus,subit,1,std,n:no,[xxx,xxx],[]).
adj(sublimis,sublim,2,std,n:no,[sublim,sublimissim],[]).
adj(summus,summ,1,std,n:n,[xxx,xxx],[]).
adj(superbus,superb,1,std,n:hpl,[superb,superbissim],[]).
adj(superstiosus,superstitios,1,std,n:hpl,[superstitios,superstitiosissim],[]).
adj(superuacuus,superuacu,1,std,n:no,[xxx,xxx],[]).
adj(superus,super,1,std,n:yes,[xxx,xxx],[]).
adj(supremus,suprem,1,std,n:hpl,[xxx,xxx],[]).
adj(surdus,surd,1,std,n:hpl,[xxx,xxx],[]).
adj(suus,su,1,poss,n:no,[xxx,xxx],[]).
adj(tacitus,tacit,1,std,n:no,[tacit,tacitissim],[]).
adj(taeter,taetr,1,std,n:no,[taetr,taeterrim],[]).
adj(talis,tal,2,std,n:no,[xxx,xxx],[]).
adj(tardus,tard,1,std,n:no,[tard,tardissim],[]).
adj(temerarius,temerari,1,std,n:hpl,[temerari,temerarissim],[]).
adj(tempestiuus,tempestiu,1,std,n:no,[tempestiu,tempestiuissim],[]).
adj(tener,tener,1,std,n:no,[tener,tenerrim],[]).
adj(tenuis,tenu,2,std,n:no,[tenu,tenuissim],[]).
adj(tepidus,tepid,1,std,n:no,[tepid,tepidissim],[]).
adj(tertius,terti,1,std,n:no,[xxx,xxx],[]).
adj(timidus,timid,1,std,n:hpl,[timid,timidissim],[]).
adj(totus,tot,a1,std,n:no,[xxx,xxx],[]).
adj(tranquillus,tranquill,1,std,n:no,[tranquill,tranquillissim],[]).
adj(trepidus,trepid,1,std,n:hpl,[xxx,xxx],[]).
adj(tristis,trist,2,std,n:no,[trist,tristissim],[]).
adj(turbidus,turbid,1,std,n:no,[turbid,turbidissim],[]).
adj(turpis,turp,2,std,n:hpl,[turp,turpissim],[]).
adj(tutus,tut,1,std,n:no,[tut,tutissim],[]).
adj(tuus,tu,1,poss,n:no,[xxx,xxx],[]).
adj(uacuus,uacu,1,std,n:no,[xxx,uacuissim],[]).
adj(uagus,uag,1,std,n:no,[xxx,xxx],[]).
adj(ualidus,ualid,1,std,n:no,[ualid,ualidissim],[]).
adj(uanus,uan,1,std,n:no,[uan,uanissim],[]).
adj(uarius,uari,1,std,n:hpl,[xxx,xxx],[]).
adj(uastus,uast,1,std,n:no,[uast,uastissim],[]).
adj(udo,ud,1,std,n:no,[xxx,xxx],[]).
adj(uehemens,uehement,a2,std,n:no,[uehement,uehementissim],[]).
adj(uelox,ueloc,a2,std,n:no,[ueloc,uelocissim],[]).
adj(uenalis,uenal,2,std,n:no,[uenal,uenalissim],[]).
adj(uenustus,uenust,1,std,n:no,[uenust,uenustissim],[]).
adj(uerecundus,uerecund,1,std,n:hpl,[uerecund,uerecundissim],[]).
adj(uerus,uer,1,std,n:n,[uer,uerissim],[]).
adj(uester,uestr,1,poss,n:no,[xxx,xxx],[]).
adj(uetus,ueter,b2,std,n:no,[uetust,ueterrim],[]).
adj(uetustus,uetust,1,std,n:no,[uetust,uetustissim],[]).
adj(uicinus,uicin,1,std,n:no,[xxx,xxx],[]).
adj(uictrix,uictric,a2,std,n:yes,[xxx,xxx],[]).
adj(uiduus,uidu,1,std,n:hpl,[xxx,xxx],[]).
adj(uilis,uil,2,std,n:no,[uil,uilissim],[]).
adj(uiolentus,uiolent,1,std,n:no,[uiolent,uiolentissim],[]).
adj(uiridis,uirid,2,std,n:no,[uirid,uiridissim],[]).
adj(uitellianus,uitellian,1,std,n:hpl,[xxx,xxx],[]).
adj(uitiosus,uitios,1,std,n:no,[uitios,uitiosissim],[]).
adj(uiuus,uiu,1,std,n:hpl,[xxx,xxx],[]).
adj(ullus,ull,a1,tool,n:no,[xxx,xxx],[]).
adj(ultimus,ultim,1,std,n:yes,[xxx,xxx],[]).
adj(unicus,unic,1,std,n:no,[xxx,xxx],[]).
adj(unus,un,a1,tool,n:yes,[xxx,xxx],[]).
adj(uolucer,uolucr,b2,std,n:no,[uolucr,uolucrissim],[]).
adj(uotiuus,uotiu,1,std,n:no,[xxx,xxx],[]).
adj(urbanus,urban,1,std,n:no,[urban,urbanissim],[]).
adj(uter,utr,a1,tool,n:yes,[xxx,xxx],[]).
adj(utilis,util,2,std,n:no,[util,utilissim],[]).
adj(uuidus,uuid,1,std,n:no,[uuid,uuidissim],[]).



noun(1,fem,adulescentia,adulescenti,class:common,ab:no,sem:[time],[]).
noun(1,fem,africa,afric,class:common, ab:no, sem:[country],[]).
noun(1,fem,agrippina,agrippin,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,ala,al,class:common, ab:no, sem:[thing,hum],[]).
noun(1,fem,alexandria,alexandri,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,amica,amic,class:common, ab:no, sem:[hum],[]).
noun(1,fem,amicitia,amiciti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,ancilla,ancill,class:common, ab:no, sem:[hum],[]).
noun(1,fem,anglia,angli,class:common, ab:no, sem:[country],[]).                      % ALP 196
noun(1,fem,angustiae,angusti,class:common, ab:no, sem:[thing,abstract],[nb:pl]).  % pluralia tantum
noun(1,fem,anima,anim,class:common, ab:no, sem:[hum,thing,abstract],[]).
noun(1,fem,aqua,aqu,class:common, ab:no, sem:[thing],[]).
noun(1,fem,aquila,aquil,class:common, ab:no, sem:[thing],[]).
noun(1,fem,ara,ar,class:common, ab:no, sem:[loc],[]).
noun(1,fem,arria,arri,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,asia,asi,class:common, ab:no, sem:[country],[]).
noun(1,fem,auaritia,auariti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,audacia,audaci,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,auia,aui,class:common, ab:no, sem:[female],[]).
noun(1,fem,aula,aul,class:common, ab:no, sem:[loc],[]).
noun(1,fem,aura,aur,class:common, ab:no, sem:[loc],[]).
noun(1,fem,barba,barb,class:common, ab:no, sem:[thing],[]).
noun(1,fem,bestia,besti,class:common, ab:no, sem:[animal],[]).
noun(1,fem,cannae,cann,class:common, ab:no, sem:[city],[nb:pl]). % pluralia tantum
noun(1,fem,capua,capu,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,catena,caten,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,causa,caus,class:common, ab:no, sem:[thing, abstract],[]).
noun(1,fem,cena,cen,class:common, ab:no, sem:[thing,time],[]).
noun(1,fem,charta,chart,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,clemens,clementi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,clementia,clementi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,colonia,coloni,class:common, ab:no, sem:[loc],[]).
noun(1,fem,coma,com,class:common, ab:no, sem:[thing],[]).
noun(1,fem,concordia,concordi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,concordia,concordi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,constantia,constanti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,constantia,constanti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,contumelia,contumeli,class:common, ab:mm, sem:[thing, abstract],[]).
noun(1,fem,copia,copi,class:common, ab:mm, sem:[quality],[nb:sg]).
noun(1,fem,copiae,copi,class:common, ab:mm, sem:[hum],[nb:pl]). % pluralia tantum
noun(1,fem,copula,copul,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,corona,coron,class:common, ab:no, sem:[thing],[]).
noun(1,fem,creatura,creatur,class:common, ab:no, sem:[thing],[]).
noun(1,fem,culpa,culp,class:common, ab:no, sem:[quality],[]).
noun(1,fem,cura,cur,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,cura,cur,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,curia,curi,class:common, ab:no, sem:[loc],[]).
noun(1,fem,custodia,custodi,class:common, ab:no, sem:[loc,abstract],[]).
noun(1,fem,dea,de,class:common, ab:no, sem:[divinity],[]).
noun(1,fem,diligentia,diligenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,diligentia,diligenti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,dirae,dir,class:common, ab:mm, sem:[thing],[nb:pl]). % pluralia tantum
noun(1,fem,disciplina,disciplin,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,discordia,discordi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,diuitiae,diuiti,class:common, ab:no, sem:[thing],[nb:pl]).  % pluralia tantum
noun(1,fem,doctrina,doctrin,class:common,ab:mm,sem:[abstract],[]).
noun(1,fem,domina,domin,class:common, ab:no, sem:[hum],[]).
noun(1,fem,ecclesia,ecclesi,class:common, ab:no, sem:[hum, loc],[]).
noun(1,fem,eloquentia,eloquenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,epistola,epistol,class:common, ab:mm, sem:[thing, abstract],[]).
noun(1,fem,epistula,epistul,class:common, ab:mm, sem:[letter],[]).
noun(1,fem,epulae,epul,class:common, ab:no, sem:[loc],[nb:pl]).  % pluralia tantum
noun(1,fem,fabula,fabul,class:common, ab:mm, sem:[loc,quality],[]).
noun(1,fem,fama,fam,class:common, ab:mm, sem:[quality,hum],[]).
noun(1,fem,familia,famili,class:common, ab:no, sem:[hum],[]).
noun(1,fem,femina,femin,class:common, ab:no, sem:[hum],[]).
noun(1,fem,figura,figur,class:common, ab:no, sem:[thing],[]).
noun(1,fem,filia,fili,class:common, ab:no, sem:[hum],[]).
noun(1,fem,flamma,flamm,class:common, ab:no, sem:[thing],[]).
noun(1,fem,forma,form,class:common, ab:mm, sem:[thing, abstract],[]).
noun(1,fem,fortuna,fortun,class:common, ab:mm, sem:[abstract,hum],[]).
noun(1,fem,fossa,foss,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,fuga,fug,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,gaia,gai,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,galea,gale,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,gallia,galli,class:common, ab:no, sem:[country],[]).
noun(1,fem,gemma,gemm,class:common, ab:no, sem:[thing],[]).
noun(1,fem,germania,germani,class:common, ab:no, sem:[country],[]).
noun(1,fem,gloria,glori,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,grammatica,grammatic,class:common, ab:no, sem:[abstract],[]).
noun(1,fem,gratia,grati,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,hasta,hast,class:common, ab:mm, sem:[weapon],[]).
noun(1,fem,hedera,heder,class:common, ab:no, sem:[thing],[]).
noun(1,fem,heluetia,helueti,class:common, ab:no, sem:[country],[]). 
noun(1,fem,hispania,hispani,class:common, ab:no, sem:[country],[]).
noun(1,fem,historia,histori,class:common, ab:no, sem:[abstract],[]).
noun(1,fem,hora,hor,class:common, ab:no, sem:[time],[]).
noun(1,fem,ianua,ianu,class:common, ab:no, sem:[loc],[]).
noun(1,fem,ianua,ianu,class:common,ab:no,sem:[thing],[]).
noun(1,fem,ignauia,ignaui,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,impudentia,impudenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,industria,industri,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,infantia,infanti,class:common, ab:no, sem:[time],[]).
noun(1,fem,iniuria,iniuri,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,inopia,inopi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,inopia,inopi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,insidiae,insidi,class:common, ab:mm, sem:[abstract],[nb:pl]). % pluralia tantum
noun(1,fem,insula,insul,class:common, ab:no, sem:[loc],[]).
noun(1,fem,inuidia,inuidi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,ira,ir,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,irreuerentia,irreuerenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,italia,itali,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,ithaca,ithac,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,iulia,iuli,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,iustitia,iustiti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,iuuenca,iuuenc,class:common, ab:no, sem:[animal],[]).
noun(1,fem,lacrima,lacrim,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,laetitia,laetiti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,latebrae,latebr,class:common, ab:loc, sem:[loc],[nb:pl]). % pluralia tantum
noun(1,fem,lesbia,lesbi,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,lingua,lingu,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,litterae,litter,class:common, ab:mm, sem:[thing, abstract],[nb:pl]). % pluralia tantum
noun(1,fem,lollia,lolli,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,luna,lun,class:common, ab:no, sem:[loc],[]).
noun(1,fem,lutetia,luteti,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,luxuria,luxuri,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,machina,machin,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,macula,macul,class:common, ab:no, sem:[thing],[]).
noun(1,fem,materia,materi,class:common, ab:no, sem:[quality],[]).
noun(1,fem,medulla,medull,class:common, ab:no, sem:[thing],[]).
noun(1,fem,memoria,memori,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,mensa,mens,class:common, ab:no, sem:[loc],[]).
noun(1,fem,mensura,mensur,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,meta,met,class:common, ab:no, sem:[loc],[]).
noun(1,fem,militia,militi,class:common,ab:no,sem:[institution,abstract],[]).
noun(1,fem,minae,min,class:common, ab:mm, sem:[thing, abstract],[nb:pl]). % pluralia tantum
noun(1,fem,minerua,mineru,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,minerva,mineru,class:proper, ab:no, sem:[divinity],[nb:sg]).
noun(1,fem,misericordia,misericordi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,mollitia,molliti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,mora,mor,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,morae,mor,class:common,ab:mm,sem:[abstract],[nb:pl]).
noun(1,fem,natura,natur,class:common, ab:no, sem:[abstract, thing],[]).
noun(1,fem,nota,not,class:common, ab:mm, sem:[thing,abstract],[]).
noun(1,fem,nuptiae,nupti,class:common, ab:no, sem:[thing, abstract],[nb:pl]). % pluralia tantum
noun(1,fem,nympha,nymph,class:common, ab:no, sem:[divinity,female],[]).
noun(1,fem,opera,oper,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,ora,or,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,pagina,pagin,class:common, ab:no, sem:[loc],[]).
noun(1,fem,palma,palm,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,parsimonia,parsimoni,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,patientia,patienti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,patria,patri,class:common, ab:no, sem:[thing, abstract],[]).
noun(1,fem,paulina,paulin,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,pecunia,pecuni,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,penna,penn,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,perfidia,perfidi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,philosophia,philosophi,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,plaga,plag,class:common, ab:no, sem:[loc],[]).
noun(1,fem,poena,poen,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,porta,port,class:common, ab:no, sem:[loc],[]).
noun(1,fem,potentia,potenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,praeda,praed,class:common, ab:no, sem:[thing],[]).
noun(1,fem,praesentia,praesenti,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,praetura,praetur,class:common, ab:no, sem:[institution],[]).
noun(1,fem,prouidentia,prouidenti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,prouincia,prouinci,class:common, ab:no, sem:[loc, abstract],[]).
noun(1,fem,prudentia,prudenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,puella,puell,class:common, ab:no, sem:[hum],[]).
noun(1,fem,pugna,pugn,class:common, ab:no, sem:[abstract],[]).
noun(1,fem,pyrrha,pyrrh,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,quaestura,quaestur,class:common, ab:no, sem:[thing, institution],[]).
noun(1,fem,querela,querel,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,rapina,rapin,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,regia,regi,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,regina,regin,class:common, ab:no, sem:[hum],[]).
noun(1,fem,reliquiae,reliqui,class:common, ab:no, sem:[thing],[nb:pl]). % pluralia tantum
noun(1,fem,ripa,rip,class:common, ab:no, sem:[loc],[]).
noun(1,fem,roma,rom,class:common, ab:no, sem:[city, hum],[nb:sg]).
noun(1,fem,rosa,ros,class:common, ab:no, sem:[thing],[]).
noun(1,fem,rota,rot,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,ruina,ruin,class:common, ab:mm, sem:[thing,abstract],[]).
noun(1,fem,sagitta,sagitt,class:common, ab:mm, sem:[weapon],[]).
noun(1,fem,sapientia,sapienti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,sardinia,sardini,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,scena,scen,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,schola,schol,class:common, ab:loc, sem:[loc,institution],[]).
noun(1,fem,scientia,scienti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,sella,sell,class:common, ab:no, sem:[thing],[]).
noun(1,fem,sententia,sententi,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,serua,seru,class:common, ab:no, sem:[hum, thing],[]).
noun(1,fem,sicilia,sicili,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,silua,silu,class:common, ab:no, sem:[loc],[]).
noun(1,fem,spina,spin,class:common, ab:no, sem:[thing],[]).
noun(1,fem,statua,statu,class:common, ab:no, sem:[thing],[]).
noun(1,fem,stella,stell,class:common, ab:no, sem:[loc],[]).
noun(1,fem,summa,summ,class:common, ab:no, sem:[abstract],[]).
noun(1,fem,superbia,superbi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,taberna,tabern,class:common, ab:no, sem:[loc],[]).
noun(1,fem,tabula,tabul,class:common, ab:no, sem:[thing],[]).
noun(1,fem,taeda,taed,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,tenebrae,tenebr,class:common, ab:no, sem:[loc],[nb:pl]).
noun(1,fem,terra,terr,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,thessalia,thessali,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,toga,tog,class:common, ab:no, sem:[thing],[]).
noun(1,fem,troia,troi,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,tuba,tub,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,tunica,tunic,class:common, ab:no, sem:[thing],[]).
noun(1,fem,turba,turb,class:common, ab:no, sem:[hum],[]).
noun(1,fem,uacca,uacc,class:common, ab:no, sem:[animal],[]).
noun(1,fem,uena,uen,class:common, ab:no, sem:[thing],[]).
noun(1,fem,uenia,ueni,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,uia,ui,class:common, ab:mm, sem:[abstract, loc],[]).
noun(1,fem,uictoria,uictori,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,uigilia,uigili,class:common, ab:time, sem:[time,abstract],[]).
noun(1,fem,uilla,uill,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,uindicta,uindict,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,uiolentia,uiolenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,uirga,uirg,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,uita,uit,class:common, ab:no, sem:[thing, abstract,time],[]).
noun(1,fem,umbra,umbr,class:common, ab:no, sem:[loc],[]).
noun(1,fem,umbria,umbri,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,unda,und,class:common, ab:no, sem:[loc],[]).
noun(1,masc,aduena,aduen,class:common, ab:no, sem:[hum],[]).
noun(1,masc,agricola,agricol,class:common, ab:no, sem:[hum],[]).
noun(1,masc,auriga,aurig,class:common, ab:no, sem:[hum],[]).
noun(1,masc,belga,belg,class:common, ab:no, sem:[hum],[]).
noun(1,masc,caecina,caecin,class:proper,ab:no, sem:[male],[nb:sg]).
noun(1,masc,catilina,catilin,class:proper,ab:no, sem:[male],[nb:sg]).
noun(1,masc,collega,colleg,class:common, ab:no, sem:[hum],[]).
noun(1,masc,conuiua,conuiu,class:common, ab:no, sem:[hum],[]).
noun(1,masc,dolabella,dolabell,class:proper,ab:no, sem:[male],[nb:sg]).
noun(1,masc,galba,galb,class:proper,ab:no, sem:[male],[nb:sg]).
noun(1,masc,incola,incol,class:common, ab:no, sem:[hum],[]).
noun(1,masc,iugurtha,iugurth,class:proper,ab:no, sem:[male],[nb:sg]).
noun(1,masc,murena,muren,class:proper,ab:no, sem:[male],[nb:sg]).
noun(1,masc,nauta,naut,class:common, ab:no, sem:[hum],[]).
noun(1,masc,numida,numid,class:proper,ab:no, sem:[male],[nb:pl]).
noun(1,masc,parricida,parricid,class:common, ab:no, sem:[hum],[]).
noun(1,masc,perfuga,perfug,class:common, ab:no, sem:[hum],[]).
noun(1,masc,pirata,pirat,class:common, ab:no, sem:[hum],[]).
noun(1,masc,poeta,poet,class:common, ab:no, sem:[hum],[]).
noun(1,masc,scriba,scrib,class:common, ab:no, sem:[hum],[]).
noun(1,masc,thrasea,thrase,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2, fem, aegyptus,aegypt,class:common, ab:no, sem:[country],[nb:sing]).
noun(2, fem, fagus, fag,class:common, ab:no,  sem:[vegetal],[]).
noun(2, fem, laurus, laur, class:common, ab:no, sem:[vegetal],[]).
noun(2, fem, populus, popul, class:common, ab:no, sem:[vegetal],[]).
noun(2, masc, alumnus, alumn,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, amicus, amic,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, angulus, angul, class:common, ab:no, sem:[loc],[]).
noun(2, masc, animus, anim, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2, masc, annus, ann,class:common, ab:time,  sem:[time, abstract],[]).
noun(2, masc, campus, camp,class:common, ab:no,  sem:[loc],[]).
noun(2, masc, cauus, cau,class:common, ab:loc,  sem:[loc],[]).
noun(2, masc, cibus, cib, class:common, ab:no, sem:[thing],[]).
noun(2, masc, cliuus, cliu, class:common, ab:no, sem:[loc],[]).
noun(2, masc, coniuratus, coniurat,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, danaus, dana,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, deus, de,class:common, ab:no,  sem:[divinity],[]).
noun(2, masc, discipulus, discipul,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, dolus, dol, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2, masc, dominus, domin,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, episcopus, episcop,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, equus, equ,class:common, ab:mm,  sem:[animal, hum],[]).
noun(2, masc, filius, fili,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, gallus, gall,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, germanus, german,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, gladius, gladi, class:common, ab:mm, sem:[thing],[]).
noun(2, masc, graecus, graec,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, hortus, hort, class:common, ab:no, sem:[loc],[]).
noun(2, masc, humus, hum, class:common, ab:no, sem:[loc],[]).
noun(2, masc, inimicus, inimic,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, lectus, lect, class:common, ab:no, sem:[loc],[]).
noun(2, masc, legatus, legat,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, libellus, libell, class:common, ab:no, sem:[abstract, thing],[]).
noun(2, masc, locus, loc, class:common, ab:loc, sem:[loc, abstract],[]).
noun(2, masc, maritus, marit,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, mathematicus, mathematic,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, modus, mod, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2, masc, morbus, morb, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2, masc, mundus, mund, class:common, ab:no, sem:[loc],[]).
noun(2, masc, murus, mur, class:common, ab:no, sem:[loc],[]).
noun(2, masc, nasus, nas,class:common, ab:no,  sem:[thing],[]).
noun(2, masc, natus, nat,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, numerus, numer,class:common, ab:no,  sem:[abstract],[]).
noun(2, masc, nuntius, nunti,class:common, ab:mm,  sem:[abstract],[]).     % nuntius meaning message
noun(2, masc, oculus, ocul, class:common, ab:no, sem:[abstract, thing],[]).
noun(2, masc, pagus, pag, class:common, ab:no, sem:[loc],[]).
noun(2, masc, patronus, patron,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, pessimus, pessim,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, pontus, pont, class:common, ab:no, sem:[loc],[]).
noun(2, masc, populus, popul,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, praefectus, praefect,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, proximus, proxim,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, reus, re, class:common, ab:no, sem:[hum],[]).
noun(2, masc, riuus, riu, class:common, ab:no, sem:[loc],[]).
noun(2, masc, romanus, roman,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, seruus, seru,class:common, ab:no,  sem:[hum, thing],[]).
noun(2, masc, socius, soci,class:common, ab:no,  sem:[hum],[]).
noun(2, masc, somnus, somn,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2, masc, tresuir, tresuir,class:common, ab:no,  sem:[male],[]).
noun(2, masc, triumuir, triumuir,class:common, ab:no,  sem:[male],[]).
noun(2, masc, troianus, troian,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, masc, uentus, uent,class:common, ab:mm,  sem:[thing],[]).
noun(2, masc, uir, uir,class:common, ab:no,  sem:[male],[]).
noun(2, masc, ursus, urs,class:common, ab:no,  sem:[animal],[]).
noun(2, masc, uulgus, uulg, class:common, ab:no, sem:[hum],[]).
noun(2, neuter, aeternum, aetern,class:common, ab:no,  sem:[abstract, time],[nb:sg]).
noun(2, neuter, aeuum, aeu,class:common, ab:no,  sem:[time,loc],[]).
noun(2, neuter, antrum, antr,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, arbitrium, arbitri,class:common, ab:mm,  sem:[abstract, thing],[]).
noun(2, neuter, argentum, argent,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, arma, arm,class:common, ab:mm,  sem:[weapon],[nb:pl]).  % pluralia tantum
noun(2, neuter, artificium, artifici,class:common, ab:mm,  sem:[abstract, thing],[]).
noun(2, neuter, aruum, aru,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, astrum, astr,class:common, ab:no,  sem:[loc, abstract],[]).
noun(2, neuter, aurum, aur,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, auxilium, auxili,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, bellum, bell,class:common, ab:time,  sem:[thing],[]).
noun(2, neuter, beneficium, benefici,class:common, ab:mm,  sem:[abstract, thing],[]).
noun(2, neuter, bonum, bon,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2, neuter, caelum, cael,class:common, ab:loc,  sem:[loc],[]).
noun(2, neuter, castellum, castell,class:common, ab:loc,  sem:[loc],[]).
noun(2, neuter, castra, castr,class:common, ab:loc,  sem:[loc],[nb:pl]).  % pluralia tantum
noun(2, neuter, consilium, consili,class:common, ab:mm,  sem:[abstract,hum],[]).
noun(2, neuter, conuiuium, conuiui,class:common, ab:mm,  sem:[loc,abstract],[]).
noun(2, neuter, damnum, damn,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, decretum, decret,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, desertum, desert,class:common, ab:loc,  sem:[loc],[nb:pl]).
noun(2, neuter, desiderium, desideri,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, documentum, document,class:common, ab:no,  sem:[thing,abstract],[]).
noun(2, neuter, donum, don,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, edictum, edict,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, exemplum, exempl,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, exilium, exili,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, exilium, exili,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2, neuter, exitium, exiti,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, factum, fact,class:common, ab:no,  sem:[abstract],[]).
noun(2, neuter, fatum, fat,class:common, ab:no,  sem:[abstract,divinity],[]).
noun(2, neuter, ferrum, ferr,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, forum, for,class:common, ab:loc,  sem:[loc],[]).
noun(2, neuter, frumentum, frument,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, gaudium, gaudi,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, gremium, gremi,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, imperium, imperi,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2, neuter, incentiuum, incentiu,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, incitamentum, incitament,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, incommodum, incommod,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, ingenium, ingeni,class:common, ab:mm,  sem:[quality],[]).
noun(2, neuter, initium, initi,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, iudicium, iudici,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, iugum, iug,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, lugdunum, lugdun,class:common, ab:no,  sem:[city, abstract],[nb:sg]). % only sing
noun(2, neuter, malum, mal,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, medium, medi,class:common, ab:no,  sem:[abstract,loc],[]).
noun(2, neuter, membrum, membr,class:common, ab:no,  sem:[thing],[]).
noun(2, neuter, milia, mili,class:common, ab:no,  sem:[top],[nb:pl]).  % pluralia tantum
noun(2, neuter, munimentum, muniment,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, negotium, negoti,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, nubilum, nubil,class:common, ab:no,  sem:[thing,abstract],[]).
noun(2, neuter, odium, odi,class:common, ab:mm,  sem:[quality],[]).
noun(2, neuter, officium, offici,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, oppidum, oppid,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, otium, oti,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, peccatum, peccat,class:common, ab:no,  sem:[abstract],[]).
noun(2, neuter, periculum, pericul,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, praeceptum, praecept,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, praemium, praemi,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, praesidium, praesidi,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, praetorium, praetori,class:common, ab:no,  sem:[hum, abstract, loc],[]).
noun(2, neuter, pretium, preti,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, primordia, primordi,class:common, ab:no,  sem:[abstract],[nb:pl]).		 % pluralia tantum
noun(2, neuter, principium, principi,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, probrum, probr,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, proelium, proeli,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, promissum, promiss,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, regnum, regn,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2, neuter, remedium, remedi,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, rostra, rostr,class:common, ab:no,  sem:[loc],[nb:pl]).  % pluralia tantum
noun(2, neuter, sacramentum, sacrament,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, saeculum, saecul,class:common, ab:no,  sem:[time,abstract,loc],[]).
noun(2, neuter, saxum, sax,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, scrinium, scrini,class:common, ab:loc,  sem:[loc],[]).
noun(2, neuter, scriptum, script,class:common, ab:mm,  sem:[thing, abstract],[]).     % ALP 196
noun(2, neuter, scutum, scut,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, senatusconsultum, senatusconsult,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, sepulcrum, sepulcr,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, seruitium, seruiti,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, signum, sign,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2, neuter, silentium, silenti,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, solacium, solaci,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, spatium, spati,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, spectaculum, spectacul,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, speculum, specul,class:common, ab:mm,  sem:[hum, loc],[]). % hum metaphorically cf. Ovid
noun(2, neuter, studium, studi,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, subsidium, subsidi,class:common, ab:no,  sem:[abstract],[]).
noun(2, neuter, supplicium, supplici,class:common, ab:no,  sem:[thing],[]).
noun(2, neuter, tectum, tect,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, telum,tel,class:common, ab:mm,  sem:[weapon],[]).
noun(2, neuter, templum, templ,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, tergum, terg,class:common, ab:no,  sem:[loc],[]).
noun(2, neuter, uelum,uel,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, uenenum,uenen,class:common, ab:mm,  sem:[thing],[]).
noun(2, neuter, uerbum, uerb,class:common, ab:mm,  sem:[abstract],[]).
noun(2, neuter, uestigium,uestigi,class:common, ab:no,  sem:[thing],[]).
noun(2, neuter, uestimentum,uestiment,class:common, ab:no,  sem:[thing],[]).
noun(2, neuter, uinculum, uincul,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2, neuter, uinum, uin,class:common, ab:no,  sem:[thing],[]).
noun(2, neuter, uitium, uiti,class:common, ab:mm,  sem:[quality],[]).
noun(2, neuter, uotum, uot,class:common, ab:mm,  sem:[abstract],[]).
noun(2,fem,corinthus,corinth,class:common, ab:loc, sem:[city],[nb:sg]).
noun(2,fem,cupressus,cupress,class:common, ab:no, sem:[vegetal],[]).
noun(2,fem,pinus,pin,class:common, ab:no, sem:[vegetal],[]).
noun(2,fem,ulmus,ulm,class:common, ab:no, sem:[vegetal],[]).
noun(2,masc,aceruus,aceru,class:common, ab:no, sem:[thing],[]).
noun(2,masc,agnus,agn,class:common, ab:no, sem:[animal],[]).
noun(2,masc,alexander,alexandr,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,antonius,antoni,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,ariouistus,ariouist,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,augustinus,augustin,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,auus,au,class:common, ab:no, sem:[male],[]).
noun(2,masc,britannicus,britannic,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,callistus,callist,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,capillus,capill,class:common, ab:no, sem:[thing],[]).
noun(2,masc,captiuus,captiu,class:common, ab:no, sem:[hum],[]).
noun(2,masc,carrus,carr,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,catullus,catull,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,ceruus,ceru,class:common, ab:no, sem:[animal],[]).
noun(2,masc,chorus,chor,class:common, ab:no, sem:[hum],[]).
noun(2,masc,circus,circ,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,classicus,classic,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,claudius,claudi,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,colonus,colon,class:common, ab:no, sem:[hum],[]).
noun(2,masc,colonus,colon,class:common,ab:no,sem:[hum],[]).
noun(2,masc,cumulus,cumul,class:common, ab:no, sem:[thing],[]).
noun(2,masc,digitus,digit,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,dionysius,dionysi,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,fabullus,fabull,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,famulus,famul,class:common, ab:no, sem:[hum],[]).
noun(2,masc,famulus,famul,class:common,ab:no,sem:[hum],[]).
noun(2,masc,fluuius,fluui,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,fluuius,fluui,class:common,ab:loc,sem:[loc],[]).
noun(2,masc,focus,foc,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,focus,foc,class:common,ab:no,sem:[thing],[]).
noun(2,masc,fumus,fum,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,fundus,fund,class:common, ab:loc, sem:[loc,agricultural_land],[]).
noun(2,masc,gladiolus,gladiol,class:common, ab:mm, sem:[weapon],[]).
noun(2,masc,globus,glob,class:common, ab:no, sem:[thing,hum],[]).
noun(2,masc,hesperus,hesper,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,homerus,homer,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,humerus,humer,class:common, ab:no, sem:[thing],[]).
noun(2,masc,iocus,ioc,class:common, ab:mm, sem:[abstract],[]).
noun(2,masc,iuuencus,iuuenc,class:common, ab:no, sem:[animal],[]).
noun(2,masc,laqueus,laque,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,libertus,libert,class:common, ab:no, sem:[hum],[]).
noun(2,masc,libertus,libert,class:common,ab:no,sem:[hum],[]).
noun(2,masc,ludus,lud,class:common, ab:no, sem:[abstract,loc],[]).
noun(2,masc,lupus,lup,class:common, ab:no, sem:[animal],[]).
noun(2,masc,marcus,marc,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,medicus,medic,class:common, ab:no, sem:[hum],[]).
noun(2,masc,meliboeus,meliboe,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,narcissus,narciss,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,neruus,neru,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,nodus,nod,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,nummus,numm,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,nummus,numm,class:common,ab:no,sem:[thing],[]).
noun(2,masc,oceanus,ocean,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,peritus,perit,class:common,ab:no,sem:[hum],[]).
noun(2,masc,petrus,petr,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,pilus,pil,class:common, ab:no, sem:[thing],[]).
noun(2,masc,polus,pol,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,pontifex,pontific,class:common, ab:no, sem:[hum],[]).
noun(2,masc,porcus,porc,class:common, ab:no, sem:[animal],[]).
noun(2,masc,pugnus,pugn,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,quintianus,quintian,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,radius,radi,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,ramus,ram,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,rogus,rog,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,romulus,romul,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,saccus,sacc,class:common, ab:no, sem:[thing],[]).
noun(2,masc,scopulus,scopul,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,silanus,silan,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,stimulus,stimul,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,masc,sulcus,sulc,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,taurus,taur,class:common, ab:no, sem:[animal],[]).
noun(2,masc,terminus,termin,class:common, ab:no, sem:[loc],[]).
noun(2,masc,theofilus,theofil,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,thesaurus,thesaur,class:common, ab:no, sem:[thing],[]).
noun(2,masc,titulus,titul,class:common, ab:no, sem:[thing,abstract],[]).
noun(2,masc,tityrus,tityr,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,torquatus,torquat,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,torus,tor,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,tribunus,tribun,class:common, ab:no, sem:[hum],[]).
noun(2,masc,triumphus,triumph,class:common, ab:mm, sem:[abstract],[]).
noun(2,masc,truncus,trunc,class:common, ab:no, sem:[thing],[]).
noun(2,masc,tumultus,tumult,class:common, ab:mm, sem:[abstract],[]).
noun(2,masc,tumulus,tumul,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,tyrannus,tyrann,class:common, ab:no, sem:[hum],[]).
noun(2,masc,tyrannus,tyrann,class:common,ab:no,sem:[hum],[]).
noun(2,masc,uespasianus,uespasian,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,uicus,uic,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,uicus,uic,class:common,ab:loc,sem:[loc],[]).
noun(2,masc,uinius,uini,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,uitellius,uitelli,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,umerus,umer,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,aedificium,aedifici,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,altaria,altari,class:common, ab:loc, sem:[loc],[nb:pl]). % pluralia tantum
noun(2,neuter,armentum,arment,class:common, ab:no, sem:[animal],[]).
noun(2,neuter,atrium,atri,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,augurium,auguri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,auspicium,auspici,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,balneum,balne,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,bracchium,bracchi,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,bustum,bust,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,cingulum,cingul,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,claustrum,claustr,class:common, ab:no, sem:[thing,loc],[]).
noun(2,neuter,collegium,collegi,class:common, ab:no, sem:[institution,hum],[]).
noun(2,neuter,colloquium,colloqui,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,comitium,comiti,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,commodum,commod,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,commodum,commod,class:common,ab:mm,sem:[abstract],[]).
noun(2,neuter,connubium,connubi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,contagium,contagi,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,cubiculum,cubicul,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,delubrum,delubr,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,detrimentum,detriment,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,diuortium,diuorti,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,domicilium,domicili,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,dubium,dubi,class:common,ab:mm,sem:[abstract],[]).
noun(2,neuter,elementum,element,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,exitum,exit,class:common,ab:mm,sem:[abstract],[]).
noun(2,neuter,exordium,exordi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,fanum,fan,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,fastigium,fastigi,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,ferculum,fercul,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,flagitium,flagiti,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,folium,foli,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,frenum,fren,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,furtum,furt,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,hiberna,hibern,class:common, ab:loc, sem:[loc],[nb:pl]). % pluralia tantum
noun(2,neuter,horreum,horre,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,hospitium,hospiti,class:common, ab:loc, sem:[loc,abstract],[]).
noun(2,neuter,idolum,idol,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,impedimentum,impediment,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,neuter,impedimentum,impediment,class:common,ab:mm,sem:[abstract,thing],[]).
noun(2,neuter,incendium,incendi,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,neuter,indicium,indici,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,infinitum,infinit,class:common, ab:no, sem:[abstract],[nb:sg]).
noun(2,neuter,institutum,institut,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,instrumentum,instrument,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,instrumentum,instrument,class:common,ab:mm,sem:[thing],[]).
noun(2,neuter,interuallum,interuall,class:common, ab:no, sem:[loc,time],[]).
noun(2,neuter,iurgium,iurgi,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,iussum,iuss,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,lamentum,lament,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,latrocinium,latrocini,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,lignum,lign,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,linum,lin,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,lucrum,lucr,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,ludibrium,ludibri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,lustrum,lustr,class:common, ab:time, sem:[time,abstract],[]).
noun(2,neuter,mancipium,mancipi,class:common, ab:no, sem:[hum,thing],[]).
noun(2,neuter,mandatum,mandat,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,matrimonium,matrimoni,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,mendacium,mendaci,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,metallum,metall,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,ministerium,ministeri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,miraculum,miracul,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,miraculum,miracul,class:common,ab:mm,sem:[thing,abstract],[]).
noun(2,neuter,momentum,moment,class:common,ab:no,sem:[time],[]).
noun(2,neuter,monstrum,monstr,class:common, ab:no, sem:[thing,abstract],[]).
noun(2,neuter,monumentum,monument,class:common, ab:no, sem:[thing,loc],[]).
noun(2,neuter,municipium,municipi,class:common, ab:loc, sem:[city],[]).
noun(2,neuter,naufragium,naufragi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,obsequium,obsequi,class:common, ab:mm, sem:[quality],[]).
noun(2,neuter,opprobrium,opprobri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,oraculum,oracul,class:common, ab:mm, sem:[abstract,loc],[]).
noun(2,neuter,ornamentum,ornament,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,ornamentum,ornament,class:common,ab:mm,sem:[thing],[]).
noun(2,neuter,ostium,osti,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,ouum,ou,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,pabulum,pabul,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,pactum,pact,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,palatium,palati,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,pallium,palli,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,patrocinium,patrocini,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,pilum,pil,class:common, ab:mm, sem:[weapon],[]).
noun(2,neuter,plaustrum,plaustr,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,poculum,pocul,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,pomum,pom,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,portentum,portent,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,praedium,praedi,class:common, ab:loc, sem:[agricultural_land],[]).
noun(2,neuter,pratum,prat,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,prodigium,prodigi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,punctum,punct,class:common, ab:no, sem:[thing,time],[]).
noun(2,neuter,remigium,remigi,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,responsum,respons,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,robur,robor,class:common, ab:mm, sem:[thing,quality],[]).
noun(2,neuter,sacrificium,sacrifici,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,saeculum,saecul,class:common, ab:time, sem:[time],[]).
noun(2,neuter,salum,sal,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,scamnum,scamn,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,sceptrum,sceptr,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,seminarium,seminari,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,seruium,serui,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,simulacrum,simulacr,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,solium,soli,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,somnium,somni,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,spolium,spoli,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,stabulum,stabul,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,stagnum,stagn,class:common,ab:no,sem:[loc],[]).
noun(2,neuter,stipendium,stipendi,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,neuter,stratum,strat,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,suffragium,suffragi,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,supercilium,supercili,class:common, ab:no, sem:[thing,quality],[]).
noun(2,neuter,tabernaculum,tabernacul,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,taedium,taedi,class:common, ab:mm, sem:[quality],[]).
noun(2,neuter,talentum,talent,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,testamentum,testament,class:common,ab:mm,sem:[thing,abstract],[]).
noun(2,neuter,testimonium,testimoni,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,theatrum,theatr,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,tormentum,torment,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,neuter,tributum,tribut,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,triclinium,triclini,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,tropaeum,tropae,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,uacuum,uacu,class:common, ab:loc, sem:[loc],[nb:sg]).
noun(2,neuter,uadum,uad,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,uallum,uall,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,uestibulum,uestibul,class:common,ab:loc,sem:[loc],[]).
noun(2,neuter,uexillum,uexill,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,uiaticum,uiatic,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,uocabulum,uocabul,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,actio,action,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,adoptio,adoption,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,aedes,aed,ium,class:common, ab:no, sem:[loc],[]).
noun(3,fem,aegritudo,aegritudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,aequitas,aequitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,aestas,aestat,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,aetas,aetat,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,alpes,alp,ium,class:common, ab:no, sem:[loc],[nb:pl]). % pluralia tantum
noun(3,fem,ambitio,ambition,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,ambitio,ambition,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,anxietas,anxietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,arbor,arbor,um,class:common, ab:no, sem:[loc],[]).
noun(3,fem,ars,art,ium,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,arx,arc,um,class:common, ab:no, sem:[loc],[]).
noun(3,fem,atrocitas,atrocitat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,auctoritas,auctoritat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,auiditas,auiditat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,auis,au,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,auris,aur,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,breuitas,breuitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,caedes,caed,ium,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,calamitas,calamitat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,caritas,caritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,caritas,caritat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,carthago,carthagin,um,class:common, ab:loc,  sem:[city, abstract],[nb:sg]).
noun(3,fem,celebritas,celebritat,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,ceres,cerer,um,class:proper,ab:no, sem:[divinity],[nb:sg]).
noun(3,fem,ceruix,ceruic,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,ciuitas,ciuitat,um,class:common, ab:no, sem:[hum,loc],[]).
noun(3,fem,clades,clad,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,classis,class,ium,class:common, ab:no, sem:[thing,abstract],[]).
noun(3,fem,cognitio,cognition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,cohors,cohort,ium,class:common, ab:no, sem:[hum],[]).
noun(3,fem,comparatio,comparation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,concessio,concession,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,condicio,condicion,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,confessio,confession,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,coniuratio,coniuration,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,conscientia,conscienti,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,constitutio,constitution,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,consuetudo,consuetudin,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,contentio,contention,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,contio,contion,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,crudelitas,crudelitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,crudelitas,crudelitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,cupiditas,cupiditat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,cupido,cupidin,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,deditio,dedition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,defectio,defection,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,defensio,defension,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,delectatio,delectation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,deliberatio,deliberation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,demonstratio,demonstration,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,desperatio,desperation,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,difficultas,difficultat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,difficultas,difficultat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,dignitas,dignitat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dimicatio,dimication,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,discessio,discession,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dissensio,dissension,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,diuersitas,diuersitat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dominatio,domination,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,donatio,donation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dos,dot,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,dubitatio,dubitation,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,ebrietas,ebrietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,eruptio,eruption,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,excusatio,excusation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,exercitatio,exercitation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,expectatio,expectation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,expugnatio,expugnation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,factio,faction,um,class:common, ab:no, sem:[hum,institution],[]).
noun(3,fem,facultas,facultat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,falsitas,falsitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,fames,fam,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,fauces,fauc,ium,class:common, ab:loc, sem:[loc,thing],[nb:pl]). % pluralia tantum
noun(3,fem,fax,fac,um,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,felicitas,felicitat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,felicitas,felicitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,feritas,feritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,festinatio,festination,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,fidelitas,fidelitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,firmitas,firmitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,formido,formidin,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,fraus,fraud,ium,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,frons,front,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,gens,gent,ium,class:common, ab:no, sem:[hum],[]).
noun(3,fem,grauitas,grauitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,grauitas,grauitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,hereditas,heredit,um,class:common, ab:mm, sem:[abstract,thing],[]).
noun(3,fem,hiems,hiem,um,class:common, ab:time, sem:[abstract,time],[]).
noun(3,fem,honestas,honestat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,humanitas,humanitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,humilitas,humilitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,illuminatio,illumination,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,imago,imagin,um,class:common, ab:no, sem:[thing,quality],[]).
noun(3,fem,imitatio,imitation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,immortalitas,immortalitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,impietas,impietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,inclinatio,inclination,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,indignitas,indignitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,infirmitas,infirmitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,infirmitas,infirmitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,iniquitas,iniquitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,iniquitas,iniquitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,integritas,integritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,integritas,integritat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,intermissio,intermission,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,inuentio,inuention,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,iucunditas,iucunditat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,iurisdictio,iurisdiction,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,iuuentus,iuuentut,um,class:common, ab:no, sem:[hum,abstract,time],[]).
noun(3,fem,karthago,karthagin,um,class:common, ab:no,  sem:[city, abstract],[nb:sg]).
noun(3,fem,largitio,largition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,latitudo,latitudin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,laus,laud,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,legio,legion,um,class:common, ab:no, sem:[hum, thing],[]).
noun(3,fem,lenitas,lenitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,leuitas,leuitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,leuitas,leuitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,lex,leg,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,liberalitas,liberalitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,libertas,libertat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,libido,libidin,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,longitudo,longitudin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,longitudo,longitudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,lux,luc,um,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,magnitudo,magnitudin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,maiestas,maiestat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,mansuetudo,mansuetudin,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,mater,matr,um,class:common, ab:no, sem:[hum],[]).
noun(3,fem,mens,ment,ium,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,mentio,mention,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,merces,merced,um,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,moderatio,moderation,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,moles,mol,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,mors,mort,ium,class:common, ab:mm, sem:[abstract, thing, hum],[]). 
noun(3,fem,mulier,mulier,um,class:common, ab:no, sem:[female],[]).
noun(3,fem,multitudo,multitudin,um,class:common, ab:no, sem:[hum, quality],[]).
noun(3,fem,munitio,munition,um,class:common, ab:mm, sem:[thing,abstract],[]).
noun(3,fem,mutatio,mutation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,narratio,narration,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,natio,nation,um,class:common, ab:no, sem:[hum],[]).
noun(3,fem,nauis,nau,ium,class:common, ab:no, sem:[loc],[]).
noun(3,fem,necessitas,necessitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,neglegentia,neglegenti,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,nix,niu,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,nobilitas,nobilitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,nouitas,nouitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,nox,noct,um,class:common, ab:time, sem:[abstract, time],[]).
noun(3,fem,nubes,nub,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,nux,nuc,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,obliuio,obliuion,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,obsidio,obsidion,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,occasio,occasion,um,class:common, ab:mm, sem:[abstract,time],[]).
noun(3,fem,occasio,occasion,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,offensio,offension,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,opinio,opinion,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,oppugnatio,oppugnation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,ops,op,um,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,oratio,oration,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,origo,origin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,ouis,ou,ium,class:common, ab:no, sem:[animal],[]).
noun(3,fem,palus,palud,um,class:common, ab:loc, sem:[loc],[]).
noun(3,fem,pars,part,ium,class:common, ab:no, sem:[abstract, hum, loc],[]).
noun(3,fem,paupertas,paupertat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,pax,pac,um,class:common, ab:mm, sem:[quality],[nb:sg]).
noun(3,fem,pecus,pecud,um,class:common, ab:no, sem:[animal],[]).
noun(3,fem,pernicies,pernici,class:common, ab:mm, sem:[abstract],[nb:sg]).
noun(3,fem,persuasio,persuasion,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,pestis,pest,ium,class:common, ab:no, sem:[abstract,thing],[]).
noun(3,fem,petitio,petition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,pietas,pietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,plebs,pleb,um,class:common, ab:no, sem:[hum,abstract],[nb:sg]).
noun(3,fem,portio,portion,um,class:common, ab:no, sem:[abstract,thing,hum],[]).
noun(3,fem,possessio,possession,um,class:common, ab:no, sem:[thing,loc],[]).
noun(3,fem,posteritas,posteritat,um,class:common,ab:no,sem:[hum,abstract],[]).
noun(3,fem,potestas,potestat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,praefectura,praefectur,class:common, ab:no, sem:[institution,loc],[]).
noun(3,fem,prex,prec,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,proditio,prodition,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,profectio,profection,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,propinquitas,propinquitat,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,puppis,pupp,ium,class:common, ab:loc, sem:[loc,thing],[]).
noun(3,fem,quaestio,quaestion,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,quies,quiet,um,class:common, ab:mm, sem:[abstract],[nb:sg]).
noun(3,fem,radix,radic,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,ratio,ration,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,ratis,rat,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,rebellio,rebellion,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,recordatio,recordation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,regio,region,um,class:common, ab:no, sem:[loc],[]).
noun(3,fem,religio,religion,um,class:common, ab:mm, sem:[abstract,quality],[]).
noun(3,fem,reprehensio,reprehension,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,requies,requiet,um,class:common, ab:mm, sem:[abstract],[nb:sg]).
noun(3,fem,rupes,rup,ium,class:common, ab:loc, sem:[loc],[]).
noun(3,fem,salus,salut,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,sanctitas,sanctitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,sedes,sed,um,class:common, ab:no, sem:[loc, abstract],[]).
noun(3,fem,seditio,sedition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,senectus,senectut,um,class:common, ab:time, sem:[time,abstract],[nb:sg]).
noun(3,fem,senectus,senectut,um,class:common,ab:mm,sem:[abstract,time],[]).
noun(3,fem,senectus,senectut,um,class:common,ab:mm,sem:[time,abstract],[]).
noun(3,fem,seruitus,seruitut,um,class:common, ab:no, sem:[abstract],[nb:sg]).
noun(3,fem,seueritas,seueritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,significatio,signification,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,similitudo,similitudin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,similitudo,similitudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,societas,societat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,solitudo,solitudin,um,class:common, ab:loc, sem:[loc,abstract],[]).
noun(3,fem,solitudo,solitudin,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,sollemnitas,sollemnitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,soror,soror,um,class:common, ab:no, sem:[female],[]).
noun(3,fem,sors,sort,ium,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,statio,station,um,class:common, ab:loc, sem:[loc,abstract],[]).
noun(3,fem,suspicio,suspicion,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,tellus,tellur,um,class:common, ab:no, sem:[loc],[]).
noun(3,fem,temeritas,temeritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,tempestas,tempestat,um,class:common, ab:no, sem:[loc, quality],[]).
noun(3,fem,tranquillitas,tranquillitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,trepidatio,trepidation,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,turris,turr,ium,class:common, ab:loc, sem:[loc],[]).
noun(3,fem,uallis,uall,ium,class:common, ab:loc, sem:[loc],[]).
noun(3,fem,uarietas,uarietat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,uastitas,uastitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,uenatio,uenation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,uenus,uener,um,class:proper,ab:no, sem:[divinity],[nb:sg]).
noun(3,fem,ueritas,ueritat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,uestis,uest,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,uexatio,uexation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,uicinitas,uicinitat,um,class:common, ab:loc, sem:[loc,hum],[]).
noun(3,fem,uires,uir,ium,class:common, ab:no, sem:[thing,abstract],[nb:pl]). % pluralia tantum
noun(3,fem,uirgo,uirgin,um,class:common, ab:no, sem:[hum],[]).
noun(3,fem,uirtus,uirtut,um,class:common, ab:mm, sem:[quality, hum],[]). % hum : metaphorical assignment
noun(3,fem,uis,uir,ium,class:common, ab:mm, sem:[quality,abstract],[]).
noun(3,fem,uitis,uit,ium,class:common, ab:no, sem:[vegetal],[]).
noun(3,fem,ulceratio,ulceration,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,uociferatio,uociferation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,uoluntas,uoluntat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,uoluptas,uoluptat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,uox,uoc,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,urbs,urb,ium,class:common, ab:loc, sem:[hum, loc],[]).
noun(3,fem,utilitas,utilitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,uxor,uxor,um,class:common, ab:no, sem:[female],[]).
noun(3,masc,accusator,accusator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,adiutor,adiutor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,adulescens,adulescent,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,aedilis,aedil,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,aer,aer,um,class:common, ab:no, sem:[loc],[]).
noun(3,masc,agamemnon,agamemnon,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,agger,agger,um,class:common, ab:loc, sem:[loc],[]).
noun(3,masc,amnis,amn,ium,class:common, ab:no, sem:[loc],[]).
noun(3,masc,amor,amor,um,class:common, ab:mm, sem:[abstract,hum],[]).
noun(3,masc,anser,anser,um,class:common, ab:no, sem:[animal],[]).
noun(3,masc,apollo,apollon,um,class:proper,ab:no, sem:[divinity],[nb:sg]).
noun(3,masc,ardor,ardor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,artifex,artific,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,auctor,auctor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,augur,augur,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,bos,bou,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,caesar,caesar,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,calor,calor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,canis,can,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,carcer,carcer,um,class:common, ab:loc, sem:[loc],[]).
noun(3,masc,cardines,cardin,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,cato,caton,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,censor,censor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,centurio,centurion,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,cicero,ciceron,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,cinis,ciner,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,ciuilis,ciuil,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,ciuis,ciu,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,clamor,clamor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,cliens,client,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,collis,coll,ium,class:common, ab:loc, sem:[loc],[]).
noun(3,masc,color,color,um,class:common, ab:no, sem:[abstract,thing],[]).
noun(3,masc,conditor,conditor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,coniurator,coniurator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,consul,consul,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,crinis,crin,ium,class:common, ab:no, sem:[thing],[]).
noun(3,masc,cruor,cruor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,cultor,cultor,um,class:common,ab:no,sem:[hum],[]).
noun(3,masc,curator,curator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,cursor,cursor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,custos,custod,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,defensor,defensor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,delator,delator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,dens,dent,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,dictator,dictator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,dolor,dolor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,draco,dracon,um,class:common, ab:no, sem:[animal],[]).
noun(3,masc,dux,duc,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,emptor,emptor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,ensis,ens,ium,class:common, ab:mm, sem:[weapon],[]).
noun(3,masc,eques,equit,um,class:common, ab:mm, sem:[hum],[]).
noun(3,masc,error,error,um,class:common, ab:no, sem:[abstract],[]).
noun(3,masc,explorator,explorator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,fascis,fasc,ium,class:common, ab:no, sem:[thing],[]).
noun(3,masc,fauor,fauor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,fautor,fautor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,finis,fin,ium,class:common, ab:no, sem:[loc],[]).
noun(3,masc,flos,flor,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,fons,font,um,class:common, ab:no, sem:[loc],[]).
noun(3,masc,frater,fratr,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,funis,fun,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,fur,fur,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,fur,fur,um,class:common,ab:no,sem:[hum],[]).
noun(3,masc,furor,furor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,genitor,genitor,um,class:common, ab:no, sem:[male],[]).
noun(3,masc,gladiator,gladiator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,grex,greg,um,class:common, ab:no, sem:[animal,hum],[]).
noun(3,masc,grex,greg,um,class:common,ab:no,sem:[hum,animal],[]).
noun(3,masc,gubernator,gubernator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,hamilcar,hamilcar,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,hannibal,hannibal,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,homo,homin,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,honor,honor,um,class:common, ab:no, sem:[abstract],[]).
noun(3,masc,hospes,hospit,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,hostis,host,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,ignis,ign,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,imber,imbr,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,imperator,imperator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,index,indic,um,class:common, ab:no, sem:[hum,thing],[]).
noun(3,masc,infans,infant,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,insidiator,insidiator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,iudex,iudic,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,iuuenis,iuuen,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,labor,labor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,laco,lacon,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,lapis,lapid,um,class:common, ab:mm, sem:[thing],[]).  
noun(3,masc,latro,latron,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,lector,lector,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,leo,leon,um,class:common, ab:no, sem:[thing, hum],[]).
noun(3,masc,lictor,lictor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,liquor,liquor,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,liquor,liquor,um,class:common,ab:no,sem:[thing],[]).
noun(3,masc,macro,macron,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,maiores,maior,um,class:common, ab:no, sem:[hum],[nb:pl]).    % pluralia tantum
noun(3,masc,manes,man,ium,class:common, ab:no, sem:[divinity],[nb:pl]). % pluralia tantum
noun(3,masc,mensis,mens,ium,class:common, ab:time, sem:[time],[]).
noun(3,masc,mercator,mercator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,miles,milit,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,mons,mont,ium,class:common, ab:no, sem:[loc],[]).
noun(3,masc,mos,mor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,mucro,mucron,um,class:common, ab:mm, sem:[weapon],[]).
noun(3,masc,mus,mur,ium,class:common, ab:no, sem:[thing,hum],[]).
noun(3,masc,nepos,nepot,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,nero,neron,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,obses,obsid,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,occisor,occisor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,odor,odor,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,opifex,opific,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,orator,orator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,orbis,orb,ium,class:common, ab:no, sem:[loc],[]).
noun(3,masc,ordo,ordin,um,class:common, ab:no, sem:[thing,abstract],[]).
noun(3,masc,oriens,orient,um,class:common, ab:no, sem:[loc],[nb:sg]).
noun(3,masc,otho,othon,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,pallas,pallant,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,paries,pariet,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,pastor,pastor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,pastor,pastor,um,class:common,ab:no,sem:[hum],[]).
noun(3,masc,pater,patr,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,pauor,pauor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,pauor,pauor,um,class:common,ab:mm,sem:[abstract],[]).
noun(3,masc,pedes,pedit,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,penates,penat,ium,class:common, ab:no, sem:[divinity],[nb:pl]). % pluralia tantum
noun(3,masc,pes,ped,um,class:common, ab:no, sem:[thing, abstract],[]).
noun(3,masc,piscis,pisc,ium,class:common, ab:no, sem:[thing],[]).     
noun(3,masc,possessor,possessor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,praedo,praedon,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,praetor,praetor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,princeps,princip,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,proconsul,proconsul,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,pudor,pudor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,pudor,pudor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,puluis,puluer,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,quaestor,quaestor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,raptor,raptor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,rector,rector,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,rex,reg,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,rigor,rigor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,rigor,rigor,um,class:common,ab:mm,sem:[quality],[]).
noun(3,masc,rubor,rubor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,rumor,rumor,um,class:common, ab:mm, sem:[abstract,thing],[]).
noun(3,masc,sacerdos,sacerdot,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,saltator,saltator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,sanguis,sangu,ium,class:common, ab:no, sem:[thing],[]).                                 
noun(3,masc,scriptor,scriptor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,senator,senator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,senex,sen,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,senior,senior,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,sermo,sermon,um,class:common, ab:mm, sem:[thing, abstract],[]).
noun(3,masc,silex,silic,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,sol,sol,um,class:common, ab:no, sem:[thing, abstract],[nb:sg]).
noun(3,masc,spectator,spectator,um,class:common, ab:mm, sem:[hum],[]).
noun(3,masc,splendor,splendor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,splendor,splendor,um,class:common,ab:mm,sem:[quality],[]).
noun(3,masc,squalor,squalor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,stupor,stupor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,sudor,sudor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,tacfarinas,tacfarinat,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,terror,terror,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,terror,terror,um,class:common,ab:mm,sem:[abstract],[]).
noun(3,masc,testis,test,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,timor,timor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,torpor,torpor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,traditor,traditor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,trimalchio,trimalchion,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,tumor,tumor,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,turbo,turbin,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,tutor,tutor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,uapor,uapor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,uates,uat,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,uenator,uenator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,uenter,uentr,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,uermis,uerm,ium,class:common, ab:no, sem:[animal],[]).
noun(3,masc,uertex,uertic,um,class:common, ab:loc, sem:[loc,thing],[]).
noun(3,masc,uiator,uiator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,uictor,uictor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,uigilis,uigil,um,class:common, ab:no, sem:[hum],[nb:pl]).
noun(3,masc,uigor,uigor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,uindex,uindic,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,ultor,ultor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,unguis,ungu,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,uolucris,uolucr,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,aequor,aequor,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,aes,aer,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,aether,aether,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,agmen,agmin,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,animal,animal,ium,class:common, ab:no, sem:[animal,hum],[]).
noun(3,neuter,cacumen,cacumin,um,class:common, ab:loc, sem:[loc],[]).
noun(3,neuter,cadauer,cadauer,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,caput,capit,um,class:common, ab:no, sem:[thing,hum,abstract],[]).
noun(3,neuter,carmen,carmin,um,class:common, ab:mm, sem:[thing,abstract],[]).
noun(3,neuter,certamen,certamin,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,cor,cord,um,class:common, ab:no, sem:[thing,abstract],[]).
noun(3,neuter,corpus,corpor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,crimen,crimin,um,class:common, ab:mm, sem:[thing,quality],[]).
noun(3,neuter,decus,decor,um,class:common, ab:no, sem:[quality],[]).
noun(3,neuter,dedecus,dedecor,um,class:common, ab:mm, sem:[quality,thing],[]).
noun(3,neuter,discrimen,discrimin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,neuter,ebur,ebor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,examen,examin,um,class:common, ab:no, sem:[animal,abstract],[]).
noun(3,neuter,examen,examin,um,class:common,ab:no,sem:[thing,abstract],[]).
noun(3,neuter,facinus,facinor,um,class:common, ab:no, sem:[abstract],[]).
noun(3,neuter,femur,femor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,flumen,flumin,um,class:common, ab:loc, sem:[loc],[]).
noun(3,neuter,foedus,foeder,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,foramen,foramin,um,class:common, ab:loc, sem:[loc],[]).
noun(3,neuter,frigus,frigor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,fulgur,fulgur,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,fulmen,fulmin,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,funus,funer,um,class:common, ab:no, sem:[thing,abstract],[]).
noun(3,neuter,genus,gener,um,class:common, ab:no, sem:[abstract],[]).
noun(3,neuter,germen,germin,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,germen,germin,um,class:common,ab:no,sem:[thing],[]).
noun(3,neuter,gramen,gramin,um,class:common, ab:loc, sem:[loc,vegetal],[]).
noun(3,neuter,iecur,iecor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,iter,itiner,um,class:common, ab:no, sem:[abstract, loc],[]).
noun(3,neuter,ius,iur,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,lac,lact,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,latus,later,um,class:common, ab:loc, sem:[loc],[]).
noun(3,neuter,latus,later,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,limen,limin,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,litus,litor,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,lumen,lumin,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,mare,mar,um,class:common, ab:no, sem:[loc],[nb:sg]).
noun(3,neuter,marmor,marmor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,mel,mell,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,moenia,moeni,um,class:common, ab:no, sem:[loc],[nb:pl]).
noun(3,neuter,munus,muner,um,class:common, ab:no, sem:[abstract,thing],[]).
noun(3,neuter,murmur,murmur,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,nemus,nemor,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,nomen,nomin,um,class:common, ab:mm, sem:[thing,abstract],[]).
noun(3,neuter,numen,numin,um,class:common, ab:mm, sem:[thing,quality],[]).
noun(3,neuter,omen,omin,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,onus,oner,um,class:common, ab:mm, sem:[thing,abstract],[]).
noun(3,neuter,opus,oper,um,class:common, ab:mm, sem:[abstract,thing],[]).
noun(3,neuter,os,or,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,os,oss,ium,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,papauer,papauer,um,class:common, ab:no, sem:[vegetal],[]).
noun(3,neuter,pectus,pector,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,pecus,pecor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,pignus,pignor,um,class:common, ab:mm, sem:[thing,abstract],[]).
noun(3,neuter,poema,poemat,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,pondus,ponder,um,class:common, ab:mm, sem:[thing,abstract],[]).
noun(3,neuter,rete,ret,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,robur,robor,um,class:common, ab:mm, sem:[thing,quality],[]).
noun(3,neuter,rus,rur,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,scelus,sceler,um,class:common, ab:no, sem:[abstract],[]).
noun(3,neuter,semen,semin,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,semen,semin,um,class:common,ab:no,sem:[thing],[]).
noun(3,neuter,sidus,sider,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,stamen,stamin,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,stercus,stercor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,subtemen,subtemin,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,sulfur,sulfur,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,tegmen,tegmin,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,tempora,tempor,um,class:common, ab:no, sem:[thing],[nb:pl]).
noun(3,neuter,tempus,tempor,um,class:common, ab:no, sem:[abstract,time],[]).
noun(3,neuter,tergus,tergor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,tuber,tuber,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,ubera,uber,um,class:common, ab:no, sem:[thing],[nb:pl]).
noun(3,neuter,uectigal,uectigal,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,uellus,ueller,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,uer,uer,um,class:common, ab:time, sem:[time],[nb:sg]).
noun(3,neuter,uerber,uerber,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,uiscera,uiscer,um,class:common, ab:no, sem:[thing],[nb:pl]).
noun(3,neuter,uolumen,uolumin,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,uulnus,uulner,um,class:common, ab:no, sem:[thing,abstract],[]).
noun(3,or([masc,fem]),ales,alit,um,class:common, ab:no, sem:[animal],[]).
noun(3,or([masc,fem]),angues,angu,ium,class:common, ab:no, sem:[animal],[]).
noun(3,or([masc,fem]),antistes,antistit,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),artifex,artific,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),bos,bou,um,class:common, ab:no, sem:[animal],[]).
noun(3,or([masc,fem]),canis,can,um,class:common, ab:no, sem:[animal],[]).
noun(3,or([masc,fem]),ciuis,ciu,ium,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),comes,comit,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),coniunx,coniung,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),coniux,coniug,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),dux,duc,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),exul,exul,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),heres,hered,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),hospes,hospit,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),hostis,host,ium,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),index,indic,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),infans,infant,ium,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),interpres,interpret,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),iuuenis,iuuen,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),miles,milit,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),municeps,municip,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),obses,obsid,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),parens,parent,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),princeps,princip,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),sacerdos,sacerdot,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),satelles,satellit,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),serpens,serpent,ium,class:common, ab:no, sem:[animal],[]).
noun(3,or([masc,fem]),sus,su,um,class:common, ab:no, sem:[animal],[]).
noun(3,or([masc,fem]),testis,test,ium,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),uates,uat,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),uindex,uindic,um,class:common, ab:no, sem:[hum],[]).
noun(4,fem,acus,ac,class:common, ab:mm, sem:[thing],[]).
noun(4,fem,anus,an,class:common, ab:no, sem:[female],[]).
noun(4,fem,domus,dom,class:common, ab:loc, sem:[loc],[]).
noun(4,fem,idus,id,class:common, ab:time, sem:[time],[nb:pl]). % pluralia tantum
noun(4,fem,manus,man,class:common, ab:mm, sem:[thing],[]).
noun(4,fem,nurus,nur,class:common, ab:no, sem:[female],[]).
noun(4,fem,porticus,portic,class:common, ab:loc, sem:[loc],[]).
noun(4,fem,quercus,querc,class:common, ab:no, sem:[vegetal],[]).
noun(4,fem,socrus,socr,class:common, ab:no, sem:[female],[]).
noun(4,fem,tribus,trib,class:common, ab:no, sem:[hum],[]).
noun(4,masc,aditus,adit,class:common, ab:loc, sem:[loc,abstract],[]).
noun(4,masc,aduentus,aduent,class:common, ab:time, sem:[abstract,time],[]).
noun(4,masc,aduentus,aduent,class:common,ab:no,sem:[abstract,time],[]).
noun(4,masc,aestus,aest,class:common, ab:mm, sem:[abstract,thing],[]).
noun(4,masc,affectus,affect,class:common, ab:mm, sem:[quality],[]).
noun(4,masc,ambitus,ambit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,anfractus,anfract,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,apparatus,apparat,class:common, ab:mm, sem:[thing,abstract],[]).
noun(4,masc,arcus,arc,class:common, ab:mm, sem:[weapon],[]).
noun(4,masc,artus,art,class:common, ab:no, sem:[thing],[nb:pl]).
noun(4,masc,aspectus,aspect,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,cantus,cant,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,casus,cas,class:common, ab:mm, sem:[thing,abstract],[]).
noun(4,masc,census,cens,class:common, ab:no, sem:[abstract,institution],[]).
noun(4,masc,coetus,coet,class:common, ab:no, sem:[hum],[]).
noun(4,masc,comitatus,comitat,class:common, ab:mm, sem:[hum],[]).
noun(4,masc,conatus,conat,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,consensus,consens,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,conspectus,conspect,class:common, ab:loc, sem:[loc,abstract],[]).
noun(4,masc,consulatus,consulat,class:common, ab:no, sem:[institution,time],[]).
noun(4,masc,conuentus,conuent,class:common, ab:no, sem:[hum,institution],[]).
noun(4,masc,cultus,cult,class:common, ab:mm, sem:[abstract,thing],[]).
noun(4,masc,currus,curr,class:common, ab:mm, sem:[thing],[]).
noun(4,masc,cursus,curs,class:common, ab:no, sem:[thing,abstract],[]).
noun(4,masc,delectus,delect,class:common, ab:no, sem:[abstract,time],[]).
noun(4,masc,dilectus,dilect,class:common, ab:no, sem:[abstract,time],[]).
noun(4,masc,discessus,discess,class:common, ab:time, sem:[abstract],[]).
noun(4,masc,equitatus,equitat,class:common, ab:mm, sem:[hum],[]).
noun(4,masc,euentus,euent,class:common, ab:no, sem:[thing,abstract],[]).
noun(4,masc,exercitus,exercit,class:common, ab:no, sem:[hum, loc],[]).
noun(4,masc,exitus,exit,class:common, ab:loc, sem:[loc,abstract],[]).
noun(4,masc,exitus,exit,class:common,ab:no,sem:[abstract],[]).
noun(4,masc,fletus,flet,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,fluctus,fluct,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,fructus,fruct,class:common, ab:no, sem:[thing,abstract],[]).
noun(4,masc,gemitus,gemit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,gestus,gest,class:common,ab:mm,sem:[thing,abstract],[]).
noun(4,masc,gradus,grad,class:common, ab:no, sem:[thing,abstract],[]).
noun(4,masc,habitus,habit,class:common, ab:mm, sem:[quality,thing],[]).
noun(4,masc,haustus,haust,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,ictus,ict,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,impetus,impet,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,introitus,introit,class:common, ab:loc, sem:[loc,abstract],[]).
noun(4,masc,lacus,lac,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,luctus,luct,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,magistratus,magistrat,class:common, ab:no, sem:[hum,institution],[]).
noun(4,masc,meatus,meat,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,metus,met,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,motus,mot,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,nexus,nex,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,nutus,nut,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,occasus,occas,class:common, ab:time, sem:[time,loc],[]).
noun(4,masc,ortus,ort,class:common, ab:time, sem:[time,abstract],[]).
noun(4,masc,passus,pass,class:common, ab:no, sem:[thing],[]).
noun(4,masc,peditatus,peditat,class:common, ab:mm, sem:[hum],[]).
noun(4,masc,planctus,planct,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,portus,port,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,portus,port,class:common,ab:loc,sem:[loc],[]).
noun(4,masc,principatus,principat,class:common, ab:no, sem:[institution,abstract],[]).
noun(4,masc,progressus,progress,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,quaestus,quaest,class:common, ab:no, sem:[abstract],[]).
noun(4,masc,reditus,redit,class:common, ab:time, sem:[abstract],[]).
noun(4,masc,reditus,redit,class:common,ab:no,sem:[abstract,time],[]).
noun(4,masc,risus,ris,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,saltus,salt,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,senatus,senat,class:common, ab:no, sem:[hum,institution],[]).
noun(4,masc,sensus,sens,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,sexus,sex,class:common, ab:no, sem:[abstract],[]).
noun(4,masc,sinus,sin,class:common, ab:mm, sem:[loc, abstract],[]).
noun(4,masc,sonitus,sonit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,spiritus,spirit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,status,stat,class:common, ab:no, sem:[abstract],[]).
noun(4,masc,status,stat,class:common,ab:mm,sem:[abstract],[]).
noun(4,masc,strepitus,strepit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,successus,success,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,successus,success,class:common,ab:no,sem:[abstract],[]).
noun(4,masc,sumptus,sumpt,class:common, ab:no, sem:[thing,abstract],[]).
noun(4,masc,tactus,tact,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,tractus,tract,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,transitus,transit,class:common, ab:loc, sem:[loc,abstract],[]).
noun(4,masc,uictus,uict,class:common, ab:no, sem:[thing,abstract],[]).
noun(4,masc,usus,us,class:common, ab:mm, sem:[thing,abstract],[]).
noun(4,masc,uultus,uult,class:common, ab:no, sem:[thing,abstract],[]).
noun(4,neuter,cornu,corn,class:common, ab:mm, sem:[thing,loc],[]).
noun(4,neuter,gelu,gel,class:common, ab:mm, sem:[thing],[nb:sg]).
noun(4,neuter,genu,gen,class:common, ab:no, sem:[thing],[]).
noun(5,fem,acies,aci,class:common, ab:no, sem:[loc],[]).
noun(5,fem,caesaries,caesari,class:common, ab:no, sem:[thing],[nb:sg]).
noun(5,fem,effigies,effigi,class:common, ab:no, sem:[thing],[]).
noun(5,fem,facies,faci,class:common, ab:no, sem:[thing],[]).
noun(5,fem,fides,fid,class:common, ab:mm, sem:[quality],[nb:sg]).
noun(5,fem,glacies,glaci,class:common, ab:no, sem:[thing],[nb:sg]).
noun(5,fem,macies,maci,class:common, ab:mm, sem:[quality],[nb:sg]).
noun(5,fem,materia,materi,class:common, ab:no, sem:[thing],[nb:sg]).
noun(5,fem,materies,materi,class:common,ab:no,sem:[thing],[]).
noun(5,fem,meridies,meridi,class:common, ab:time, sem:[time],[nb:sg]).
noun(5,fem,planities,planiti,class:common, ab:loc, sem:[loc],[]).
noun(5,fem,progenies,progeni,class:common, ab:no, sem:[hum],[nb:sg]).
noun(5,fem,rabies,rabi,class:common, ab:mm, sem:[quality],[nb:sg]).
noun(5,fem,res,r,class:common, ab:no, sem:[thing, abstract],[]).
noun(5,fem,series,seri,class:common, ab:no, sem:[abstract],[]).
noun(5,fem,species,speci,class:common, ab:mm, sem:[abstract],[]).
noun(5,fem,spes,sp,class:common, ab:no, sem:[quality],[]).
noun(5,fem,superficies,superfici,class:common, ab:loc, sem:[loc],[]).
noun(5,or([masc,fem]),dies,di,class:common, ab:time, sem:[time, thing, abstract],[]).
noun(er2,masc, minister, ministr,class:common, ab:no,  sem:[hum],[]).
noun(er2,masc,ager,agr,class:common,ab:no,sem:[agricultural_land],[]).
noun(er2,masc,aper,apr,class:common, ab:no, sem:[animal],[]).
noun(er2,masc,arbiter,arbitr,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,caper,capr,class:common, ab:no, sem:[animal],[]).
noun(er2,masc,culter,cultr,class:common, ab:mm, sem:[thing],[]).
noun(er2,masc,faber,fabr,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,gener,gener,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,liber,libr,class:common,ab:no,sem:[thing],[]).
noun(er2,masc,liberi,liber,class:common,ab:no,sem:[hum],[nb:pl]).
noun(er2,masc,magister,magistr,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,puer,puer,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,signifer,signifer,class:common, ab:no, sem:[hum],[]).
noun(er2,masc,socer,socer,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,uesper,uesper,class:common,ab:no,sem:[time],[]).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%