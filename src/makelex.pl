
% MAKELEX: building vocabulary file for ALP, A Latin Parser				
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% GENERATES 210 000 wordforms
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% Latest Update : December 2026

% � Archibald Michiels
% amichiels@uliege.be

% a SWI-Prolog program 
% https://www.swi-prolog.org/

% companion to ALP 221

% Directions for use
%
% To start the program running type "go." when it has finished loading.
% Do not type in the quotes but make sure you do type in the dot (: go.)

% If you get the message 'true', press Enter and then type 'halt.' 






% DECLARATIONS


:- set_prolog_flag(double_quotes, codes). % only necessary if home-made 'getsentence' is used (equivalent of readln)
				          % 'getsentence' IS made use of in the present version !!!!!!!!!!!!!!!!!!!

:- style_check(-singleton).
:- style_check(-discontiguous).

:- dynamic(lex/3).

% the 'lex' predicate is partly fed by macro-expansion clauses executed at run-time
% and must therefore be declared dynamic


ifthen(Condition,Goal) :- Condition -> Goal ; true.
ifthenelse(Condition, ThenGoal, ElseGoal) :- Condition -> ThenGoal ; ElseGoal.


% GO STEP


go :- nl,
     write('MAKELEX, building vocabulary file for ALP' ),nl,
     write('------------------------------------------'),
     nl,nl,
     write('A.Michiels, amichiels@uliege.be'),nl,nl,
     write('Expanding the lexical macros...'),nl,nl,
     mkthem,mkmore,					% generating the morphological variants
     
     % writing a file WORDFORMS containing the vocabulary in expanded format:
                                      open(wordforms,write,Voc),
                                      tell(Voc),
                                      listing(lex/3),
                                      told,
                                      tell(user),
                                      % to be used for debugging purposes after sorting with 'sort' (e.g. sort wordforms > alplex.pl)
                                      % the file should never sport a variable as
                                      % first arg of a lex/3 clause - trouble on the way...
     
     write('Done').
  




%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% xxx : indicates unavailability

% Verbs
%%%%%%%


% Catered for as impersonals:


%      verb([v(pertinere,2,pertine,pertinu,xxx)],intr,std).
%      verb([v(posse,3,xxx,potu,xxx)],tr_inf,std).
%      verb([v(constare,1,const,constau,constat)],intr,std).
%      verb([v(licere,2,lice,licu,licitum)],intr,std).
%      verb([v(iuuare,1,iuu,iuu,iut)],tr_cod,std).
%      verb([v(paenitere,2,paenite,paenitu,xxx)],tr_cod,std).
%      verb([v(oportere,2,oporte,oportu,xxx)],tr_inf,std).
%      verb([v(interesse,3,xxx,interfu,xxx)],intr,std).
%      verb([v(nolle,3,xxx,nolu,xxx)],tr_inf,std).
%      verb([v(malle,3,xxx,malu,xxx)],tr_inf,std).
%      verb([v(fieri,5,xxx,fact)],intr,dep).
%      verb([v(uelle,3,xxx,uolu,xxx)],tr_inf,std).



verb([v(abdicare,1,abdic,abdicau,abdicat)],tr_cod,std).
verb([v(abducere,3,abduc,abdux,abduct)],tr_cod,std).
verb([v(abesse,3,xxx,abfu,xxx)],intr,std). 
verb([v(abhorrere,2,abhorre,abhorru,xxx)],intr,std).
verb([v(abire,4,xxx,abi,abit)],intr,std).
verb([v(abrogare,1,abrog,abrogau,abrogat)],tr_cod,std).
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
% verb([v(addere,3,add,addid,addit)],tr_cod_coi,std).
verb([v(addere,3,add,addid,addit)],tr_cod,std).
verb([v(adducere,3,adduc,addux,adduct)],tr_cod,std).
verb([v(adesse,3,xxx,adfu,xxx)],intr,std). 
verb([v(adfingere,3,adfing,adfinx,adfict)],tr_cod,std).
verb([v(adhibere,2,adhibe,adhibu,adhibit)],tr_cod,std).          
verb([v(adicere,5,adic,adiec,adiect)],tr_cod,std).
verb([v(adimere,3,adim,adem,adempt)],tr_cod,std).
verb([v(adipisci,3,adipisc,adept)],tr_cod,dep).
% verb([v(adire,4,xxx,adi,adit)],intr,std).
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
verb([v(adulare,1,adul,adulau,adulat)],tr_cod,std).
verb([v(aduocare,1,aduoc,aduocau,aduocat)],tr_cod,std).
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

verb([v(appellare,1,appell,appellau,appellat)],tr_cod,std).
verb([v(appetere,3,appet,appetiu,appetit)],tr_cod,std).
verb([v(approbare,1,approb,approbau,approbat)],tr_cod,std).
verb([v(appropinquare,1,appropinqu,appropinquau,appropinquat)],intr,std).
% verb([v(arbitrari,1,arbitr,arbitrat)],intr,dep).
verb([v(arbitrari,1,arbitr,arbitrat)],tr_inf,dep).
verb([v(arcere,2,arce,arcu,xxx)],tr_cod,std).
verb([v(arcessere,3,arcess,arcessiu,arcessit)],tr_cod,std).
% verb([v(ardere,2,arde,ars,ars)],intr,std).
verb([v(ardere,2,arde,ars,ars)],tr_cod,std).
verb([v(arguere,3,argu,argu,argut)],tr_cod,std).
verb([v(armare,1,arm,armau,armat)],tr_cod,std).
verb([v(ascendere,3,ascend,ascend,ascens)],tr_cod,std).
verb([v(aspernari,1,aspern,aspernat)],tr_cod,dep).
verb([v(aspicere,5,aspic,aspex,aspect)],tr_cod,std).
verb([v(assentire,4,assenti,assens,assens)],intr,std).
verb([v(assentiri,4,assenti,assens)],intr,dep).
verb([v(assequi,3,assequ,assecut)],tr_cod,dep).
verb([v(asseuerare,1,asseuer,asseuerau,asseuerat)],tr_inf,std).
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
verb([v(auspicari,1,auspic,auspicat)],tr_cod,dep).
verb([v(auxiliari,1,auxili,auxiliat)],intr,dep).
verb([v(bellare,1,bell,bellau,bellat)],intr,std).
verb([v(benedicere,3,benedic,benedix,benedict)],tr_coi,std).
verb([v(bibere,3,bib,bib,bibit)],tr_cod,std).
verb([v(blandiri,4,blandi,blandit)],intr,dep).
verb([v(cadere,3,cad,cecid,cas)],intr,std).
verb([v(caedere,3,caed,cecid,caes)],tr_cod,std).
verb([v(calcare,1,calc,calcau,calcat)],tr_cod,std).
verb([v(calumniari,1,calumni,calumniat)],tr_cod,dep).
verb([v(canere,3,can,cecin,cant)],tr_cod,std).
verb([v(cantare,1,cant,cantau,cantat)],tr_cod,std).
verb([v(capere,5,cap,cep,capt)],tr_cod,std).
verb([v(carere,2,care,caru,carit)],intr,std).
verb([v(carpere,3,carp,carps,carpt)],tr_cod,std).
verb([v(castigare,1,castig,castigau,castigat)],tr_cod,std).
verb([v(cauere,2,caue,cau,caut)],tr_cod,std).
verb([v(cauillari,1,cauill,cauillat)],intr,dep).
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
% verb([v(cogitare,1,cogit,cogitau,cogitat)],tr_inf,std).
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
% verb([v(concedere,3,conced,concess,concess)],tr_cod_coi,std).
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
verb([v(coniectare,1,coniect,coniectau,coniectat)],tr_cod,std).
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
verb([v(consternare,1,constern,consternau,consternat)],tr_cod,std).
verb([v(constituere,3,constitu,constitu,constitut)],tr_cod,std).
verb([v(consulere,3,consul,consulu,consult)],intr,std).
verb([v(consultare,1,consult,consultau,consultat)],intr,std).
verb([v(consumere,3,consum,consumps,consumpt)],tr_cod,std).
verb([v(contaminare,1,contamin,contaminau,contaminat)],tr_cod,std).
verb([v(contemnere,3,contemn,contemps,contempt)],tr_cod,std).
verb([v(contendere,3,contend,contend,content)],intr,std).
verb([v(continere,2,contine,continu,content)],tr_cod,std).
% verb([v(contingere,3,conting,contig,contact)],intr,std).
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
verb([v(debilitare,1,debilit,debilitau,debilitat)],tr_cod,std).
verb([v(decedere,3,deced,decess,decess)],intr,std).
verb([v(decernere,3,decern,decreu,decret)],tr_cod,std).
verb([v(decidere,3,decid,decid,xxx)],intr,std).
verb([v(decipere,5,decip,decep,decept)],tr_cod,std).
verb([v(declamare,1,declam,declamau,declamat)],intr,std).
verb([v(declarare,1,declar,declarau,declarat)],tr_cod,std).
verb([v(dedere,3,ded,dedid,dedit)],tr_cod_coi,std).
verb([v(dediscere,3,dedisc,dedidic,xxx)],tr_cod,std).
verb([v(deducere,3,deduc,dedux,deduct)],tr_cod,std).
verb([v(deesse,3,xxx,defu,xxx)],intr,std). 
verb([v(defendere,3,defend,defend,defens)],tr_cod,std).
verb([v(defendere,3,defend,defens,defens)],tr_cod,std).
verb([v(deferre,3,xxx,detul,delat)],tr_cod,std).
% verb([v(deficere,5,defic,defec,defect)],intr,std).
verb([v(deficere,5,defic,defec,defect)],tr_cod,std).
verb([v(degenerare,1,degener,degenerau,degenerat)],intr,std).
verb([v(dehonestare,1,dehonest,dehonestau,dehonestat)],tr_cod,std).
verb([v(deicere,5,deic,deiec,deiect)],tr_cod,std).
verb([v(delectare,1,delect,delectau,delectat)],tr_cod,std).
verb([v(delere,2,dele,deleu,delet)],tr_cod,std).
% verb([v(deliberare,1,deliber,deliberau,deliberat)],intr,std).
verb([v(deliberare,1,deliber,deliberau,deliberat)],tr_cod,std).
verb([v(deligere,3,delig,deleg,delect)],tr_cod,std).
verb([v(delitescere,3,delitesc,delitu,xxx)],intr,std).
verb([v(dementare,1,dement,dementau,dementat)],tr_cod,std).
verb([v(demonstrare,1,demonstr,demonstrau,demonstrat)],tr_inf,std).
verb([v(denuntiare,1,denunti,denuntiau,denuntiat)],tr_cod_coi,std).
verb([v(deplorare,1,deplor,deplorau,deplorat)],tr_cod,std).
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
verb([v(detestari,1,detest,detestat)],tr_cod,dep).
verb([v(detinere,2,detine,detinu,detent)],tr_cod,std).
verb([v(detrahere,3,detrah,detrax,detract)],tr_cod,std).
verb([v(deuenire,4,deueni,deuen,deuent)],intr,std).
verb([v(deuincere,3,deuinc,deuic,deuict)],tr_cod,std).
verb([v(deuorare,1,deuor,deuorau,deuorat)],tr_cod,std).
verb([v(deuouere,2,deuoue,deuou,deuot)],tr_cod,std).
verb([v(dicere,3,dic,dix,dict)],tr_inf,std).
verb([v(diffamare,1,diffam,diffamau,diffamat)],tr_cod,std).
verb([v(differre,3,xxx,distul,dilat)],tr_cod,std).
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
verb([v(diuulgare,1,diuulg,diuulgau,diuulgat)],tr_cod,std).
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
verb([v(effrenare,1,effren,effrenau,effrenat)],tr_cod,std).
verb([v(effringere,3,effring,effreg,effract)],tr_cod,std).
verb([v(effugere,5,effug,effug,xxx)],tr_cod,std).
verb([v(effundere,3,effund,effud,effus)],tr_cod,std).
verb([v(egredi,5,egred,egress)],intr,dep).
verb([v(eiicere,5,eiic,eiec,eiect)],tr_cod,std).  
verb([v(eiulare,1,eiul,eiulau,eiulat)],intr,std).
verb([v(eligere,3,elig,eleg,elect)],tr_cod,std).
verb([v(emendare,1,emend,emendau,emendat)],tr_cod,std).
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
verb([v(exaggerare,1,exagger,exaggerau,exaggerat)],tr_cod,std).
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
verb([v(expellere,3,expell,expul,expuls)],tr_cod,std).
verb([v(experiri,4,experi,expert)],tr_cod,dep).
verb([v(explere,2,exple,expleu,explet)],tr_cod,std).
verb([v(explicare,1,explic,explicau,explicat)],tr_cod,std).
verb([v(explorare,1,explor,explorau,explorat)],tr_cod,std).
verb([v(exponere,3,expon,exposu,exposit)],tr_cod,std).
verb([v(exprimere,3,exprim,express,express)],tr_cod,std).
verb([v(exprobrare,1,exprobr,exprobrau,exprobrat)],tr_cod,std).
verb([v(expugnare,1,expugn,expugnau,expugnat)],tr_cod,std).
verb([v(exsecrari,1,exsecr,exsecrat)],tr_cod,dep).
verb([v(exsequi,3,exsequ,exsecut)],tr_cod,dep).
verb([v(exsistere,3,exsist,exstit,exstit)],intr,std).
verb([v(exspectare,1,exspect,exspectau,exspectat)],tr_cod,std).
verb([v(exstinguere,3,exstingu,exstinx,exstinct)],tr_cod,std).
verb([v(exstruere,3,exstru,exstrux,exstruct)],tr_cod,std).
verb([v(exsulare,1,exsul,exsulau,exsulat)],intr,std).
verb([v(extendere,3,extend,extend,extens)],tr_cod,std).
verb([v(extrahere,3,extrah,extrax,extract)],tr_cod,std).
verb([v(exultare,1,exult,exultau,exultat)],intr,std).
verb([v(fabricare,1,fabric,fabricau,fabricat)],tr_cod,std).
verb([v(facere,5,fac,fec,fact)],tr_cod,std).
verb([v(fallere,3,fall,fefell,fals)],tr_cod,std).
% verb([v(fateri,2,fate,fass)],intr,dep).
verb([v(fateri,2,fate,fass)],tr_cod,dep).
verb([v(fatigare,1,fatig,fatigau,fatigat)],tr_cod,std).
verb([v(fauere,2,faue,fau,faut)],tr_cod_dat,std).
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
verb([v(flagrare,1,flagr,flagrau,flagrat)],intr,std).
% verb([v(flere,2,fle,fleu,flet)],intr,std).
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
verb([v(frustrari,1,frustr,frustrat)],tr_cod,dep).
verb([v(fugare,1,fug,fugau,fugat)],tr_cod,std).
verb([v(fugere,5,fug,fug,fugit)],intr,std).
verb([v(fulgere,2,fulge,fuls,xxx)],intr,std).
verb([v(fundare,1,fund,fundau,fundat)],tr_cod,std).
verb([v(fundere,3,fund,fud,fus)],tr_cod,std).
verb([v(fungi,3,fung,funct)],tr_cod,dep).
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
% verb([v(horrere,2,horre,horru,xxx)],intr,std).
verb([v(horrere,2,horre,horru,xxx)],tr_cod,std).
verb([v(hortari,1,hort,hortat)],tr_cod,dep).
verb([v(iacere,2,iace,iacu,xxx)],intr,std).
% verb([v(iacere,5,iac,iec,iact)],intr,std).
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
% verb([v(imperare,1,imper,imperau,imperat)],intr,std).
verb([v(imperare,1,imper,imperau,imperat)],tr_cod,std).
verb([v(impetrare,1,impetr,impetrau,impetrat)],tr_cod,std).
verb([v(implere,2,imple,impleu,implet)],tr_cod,std).
verb([v(implicare,1,implic,implicau,implicat)],tr_cod,std).
verb([v(imponere,3,impon,imposu,imposit)],tr_cod,std).
verb([v(imprimere,3,imprim,impress,impress)],tr_cod,std).
verb([v(incedere,3,inced,incess,incess)],intr,std).
verb([v(incendere,3,incend,incend,incens)],tr_cod,std).
verb([v(inchoare,1,incho,inchoau,inchoat)],tr_cod,std).
verb([v(incidere,3,incid,incid,incas)],intr,std).
% verb([v(incidere,3,incid,incid,xxx)],intr,std).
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
% verb([v(inferre,3,xxx,intul,illat)],tr_cod_coi,std).
verb([v(inferre,3,xxx,intul,illat)],tr_cod,std).
verb([v(inficere,5,infic,infec,infect)],tr_cod,std).
verb([v(infigere,3,infig,infix,infict)],tr_cod,std).
verb([v(ingemiscere,3,ingemisc,ingemu,xxx)],intr,std).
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
verb([v(interdicere,3,interdic,interdix,interdict)],tr_cod,std).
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
verb([v(inuidiare,1,inuidi,inuidiau,inuidiat)],intr,std).
verb([v(inuitare,1,inuit,inuitau,inuitat)],tr_cod,std).
verb([v(inuoluere,3,inuolu,inuolu,inuolut)],tr_cod,std).
verb([v(irasci,3,irasc,irat)],intr,dep).
verb([v(ire,4,xxx,i,it)],intr,std).
verb([v(ire,4,xxx,iu,it)],intr,std).                               
verb([v(irritare,1,irrit,irritau,irritat)],tr_cod,std).
verb([v(irrumpere,3,irrump,irrup,irrupt)],intr,std).
verb([v(iubere,2,iube,iuss,iuss)],tr_inf,std).
verb([v(iudicare,1,iudic,iudicau,iudicat)],tr_cod,std).
% verb([v(iudicare,1,iudic,iudicau,iudicat)],tr_inf,std).
verb([v(iungere,3,iung,iunx,iunct)],tr_cod,std).
% verb([v(iurare,1,iur,iurau,iurat)],intr,std).
verb([v(iurare,1,iur,iurau,iurat)],tr_cod,std).
verb([v(labi,3,lab,laps)],intr,dep).
verb([v(laborare,1,labor,laborau,laborat)],intr,std).
verb([v(lacessere,3,lacess,lacessiu,lacessit)],tr_cod,std).
verb([v(lacrimare,1,lacrim,lacrimau,lacrimat)],intr,std).
verb([v(laedere,3,laed,laes,laes)],tr_cod,std).
verb([v(laetari,1,laet,laetat)],intr,dep).
verb([v(laetificare,1,laetific,laetificau,laetificat)],tr_cod,std).
verb([v(largiri,4,largi,largit)],tr_cod,dep).
verb([v(latere,2,late,latu,xxx)],intr,std).
verb([v(lauare,1,lau,lau,laut)],tr_cod,std).
verb([v(laudare,1,laud,laudau,laudat)],tr_cod,std).
verb([v(legare,1,leg,legau,xxx)],tr_cod,std).     % due to the presence of legatus as noun we exclude legatum
verb([v(legere,3,leg,leg,lect)],tr_cod,std).
verb([v(lenire,4,leni,leniu,lenit)],tr_cod,std).
verb([v(leuare,1,leu,leuau,leuat)],tr_cod,std).
verb([v(liberare,1,liber,liberau,liberat)],tr_cod,std).
verb([v(ligare,1,lig,ligau,ligat)],tr_cod,std).
verb([v(linquere,3,linqu,liqu,lict)],tr_cod,std).
verb([v(litare,1,lit,litau,litat)],intr,std).
verb([v(locare,1,loc,locau,locat)],tr_cod,std).
% verb([v(loqui,3,loqu,locut)],intr,dep).
verb([v(loqui,3,loqu,locut)],tr_cod,dep).
verb([v(lucere,2,luce,lux,xxx)],intr,std).
verb([v(luctari,1,luct,luctat)],intr,dep).
% verb([v(ludere,3,lud,lus,lus)],intr,std).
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
% verb([v(mirari,1,mir,mirat)],intr,dep).
verb([v(mirari,1,mir,mirat)],tr_cod,dep).
verb([v(miscere,2,misce,miscu,mixt)],tr_cod,std).
verb([v(misereri,2,misere,miserit)],intr,dep).
% verb([v(mittere,3,mitt,mis,miss)],tr_cod_coi,std).
verb([v(mittere,3,mitt,mis,miss)],tr_cod,std).
verb([v(moderari,1,moder,moderat)],tr_cod,dep).
verb([v(moliri,4,moli,molit)],tr_cod,dep).
verb([v(mollire,4,molli,molliui,mollit)],tr_cod,std).
verb([v(monere,2,mone,monu,monit)],tr_cod,std).
verb([v(monstrare,1,monstr,monstrau,monstrat)],tr_cod_coi,std).
% verb([v(morari,1,mor,morat)],intr,dep).
verb([v(morari,1,mor,morat)],tr_cod,dep).
verb([v(mori,5,mor,mortu)],intr,dep).
verb([v(mouere,2,moue,mou,mot)],tr_cod,std).
verb([v(mulcere,2,mulce,muls,muls)],tr_cod,std).
verb([v(munire,4,muni,muniu,munit)],tr_cod,std).
verb([v(mutare,1,mut,mutau,mutat)],tr_cod,std).
verb([v(nancisci,3,nancisc,nact)],tr_cod,dep).
% verb([v(narrare,1,narr,narrau,narrat)],tr_cod_coi,std).
verb([v(narrare,1,narr,narrau,narrat)],tr_cod,std).
verb([v(nasci,3,nasc,nat)],intr,dep).
verb([v(natare,1,nat,natau,natat)],intr,std).
verb([v(nauigare,1,nauig,nauigau,nauigat)],intr,std).
verb([v(necare,1,nec,necau,necat)],tr_cod,std).
verb([v(negare,1,neg,negau,negat)],tr_inf,std).
verb([v(neglegere,3,negleg,neglex,neglect)],tr_cod,std).
verb([v(nescire,4,nesci,nesciu,nescit)],tr_cod,std).
% verb([v(nescire,4,nesci,nesciu,nescit)],tr_inf,std).
verb([v(niti,3,nit,nis)],intr,dep).
verb([v(niti,3,nit,nix)],intr,dep).
verb([v(nocere,2,noce,nocu,nocit)],tr_cod_dat,std).
% verb([v(nocere,2,noce,nocu,xxx)],intr,std).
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
verb([v(obmutescere,3,obmutesc,obmutu,xxx)],intr,std).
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
% verb([v(offerre,3,xxx,obtul,oblat)],tr_cod_coi,std).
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
% verb([v(ostendere,3,ostend,ostend,ostent)],tr_cod_coi,std).
verb([v(ostendere,3,ostend,ostend,ostent)],tr_cod,std).
verb([v(ostentare,1,ostent,ostentau,ostentat)],tr_cod,std).
verb([v(pacare,1,pac,pacau,pacat)],tr_cod,std).
verb([v(pallere,2,palle,pallu,xxx)],intr,std).
verb([v(pandere,3,pand,pand,pans)],tr_cod,std).
verb([v(parare,1,par,parau,parat)],tr_cod,std).
% verb([v(parcere,3,parc,peperc,pars)],intr,std).
verb([v(parcere,3,parc,peperc,pars)],tr_cod_dat,std).
verb([v(parere_1,2,pare,paru,parit)],intr,std).
verb([v(parere_2,5,par,peper,part)],tr_cod,std).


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
% verb([v(placere,2,place,placu,placit)],intr,std).
verb([v(placere,2,place,placu,placit)],tr_coi,std).
verb([v(plaudere,3,plaud,plaus,plaus)],intr,std).
% verb([v(polliceri,2,pollice,pollicit)],tr_cod_coi,dep).
verb([v(polliceri,2,pollice,pollicit)],tr_cod,dep).
verb([v(ponere,3,pon,posu,posit)],tr_cod,std).
verb([v(populari,1,popul,populat)],tr_cod,dep).
verb([v(porrigere,3,porrig,porrex,porrect)],tr_cod,std).
verb([v(portare,1,port,portau,portat)],tr_cod,std).
verb([v(poscere,3,posc,poposc,xxx)],tr_cod,std).
verb([v(possidere,2,posside,possed,possess)],tr_cod,std).
verb([v(postulare,1,postul,postulau,postulat)],tr_cod,std).
verb([v(potiri,4,poti,potit)],tr_cod,dep).

% verb([v(praebere,2,praebe,praebu,praebit)],tr_cod_coi,std).
verb([v(praebere,2,praebe,praebu,praebit)],tr_cod,std).
verb([v(praecedere,3,praeced,praecess,praecess)],tr_cod,std).
verb([v(praecipere,5,praecip,praecep,xxx)],tr_cod_coi,std).  % praecept momentarily left out
verb([v(praedicare,1,praedic,praedicau,praedicat)],tr_cod,std).
verb([v(praedicere,3,praedic,praedix,praedict)],tr_inf,std).
verb([v(praeesse,3,xxx,praefu,xxx)],intr,std).
verb([v(praeferre,3,xxx,praetul,praelat)],tr_cod_coi,std).
verb([v(praeficere,5,praefic,praefec,praefect)],tr_cod_coi,std).
verb([v(praemittere,3,praemitt,praemis,praemiss)],tr_cod,std).
verb([v(praescribere,3,praescrib,praescrips,praescript)],tr_cod_coi,std).
% verb([v(praestare,1,praest,praestit,praestat)],intr,std).
verb([v(praestare,1,praest,praestit,praestat)],tr_cod,std).
verb([v(praeterire,4,xxx,praeteri,praeterit)],tr_cod,std).
% verb([v(precari,1,prec,precat)],intr,dep).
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
% verb([v(promittere,3,promitt,promis,promiss)],tr_cod_coi,std).
verb([v(promittere,3,promitt,promis,promiss)],tr_cod,std).
verb([v(pronuntiare,1,pronunti,pronuntiau,pronuntiat)],tr_cod,std).
verb([v(properare,1,proper,properau,properat)],intr,std).
% verb([v(proponere,3,propon,proposu,proposit)],tr_cod_coi,std).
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

verb([v(reddere,3,redd,reddid,reddit)],tr_cod,std).
verb([v(redigere,3,redig,redeg,redact)],tr_cod,std).
verb([v(redimere,3,redim,redem,redempt)],tr_cod,std).
verb([v(redire,4,xxx,redi,redit)],intr,std).
verb([v(reducere,3,reduc,redux,reduct)],tr_cod,std).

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
verb([v(resipiscere,3,resipisc,resipu,xxx)],intr,std).
% verb([v(resistere,3,resist,restit,xxx)],intr,std).
verb([v(resistere,3,resist,restit,xxx)],tr_coi,std).
verb([v(respicere,5,respic,respex,respect)],tr_cod,std).
verb([v(respondere,2,responde,respond,respons)],tr_cod,std).
% verb([v(respondere,2,responde,respond,respons)],tr_inf,std).
% verb([v(restituere,3,restitu,restitu,restitut)],tr_cod_coi,std).
verb([v(restituere,3,restitu,restitu,restitut)],tr_cod,std).
verb([v(retinere,2,retine,retinu,retent)],tr_cod,std).
verb([v(reuertere,3,reuert,reuert,reuers)],tr_cod,std).
verb([v(reuerti,3,reuert,reuers)],intr,dep).
verb([v(reuocare,1,reuoc,reuocau,reuocat)],tr_cod,std).
% verb([v(ridere,2,ride,ris,ris)],intr,std).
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
% verb([v(satisfacere,5,satisfac,satisfec,satisfact)],intr,std).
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
% verb([v(sentire,4,senti,sens,sens)],tr_inf,std).
verb([v(sepelire,4,sepeli,sepeliu,sepult)],tr_cod,std).
verb([v(sequi_1,3,sequ,secut)],intr,dep).
verb([v(sequi_2,3,sequ,secut)],tr_cod,dep).
% verb([v(sequi,3,sequ,secut)],tr_cod,dep).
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
% verb([v(solere,2,sole,xxx,xxx)],tr_inf,std).
verb([v(solere,2,xxx,solit)],tr_cod,dep).
% verb([v(solere,2,xxx,solit)],tr_inf,dep).
verb([v(sollicitare,1,sollicit,sollicitau,sollicitat)],tr_cod,std).
verb([v(soluere,3,solu,solu,solut)],tr_cod,std).
verb([v(sonare,1,son,sonau,sonat)],tr_cod,std).
verb([v(spargere,3,sparg,spars,spars)],tr_cod,std).
verb([v(spectare,1,spect,spectau,spectat)],tr_cod,std).
verb([v(sperare,1,sper,sperau,sperat)],tr_cod,std).
% verb([v(sperare,1,sper,sperau,sperat)],tr_inf,std).
verb([v(spernere,3,spern,spreu,spret)],tr_cod,std).
verb([v(spirare,1,spir,spirau,spirat)],intr,std).
verb([v(spoliare,1,spoli,spoliau,spoliat)],tr_cod,std).
verb([v(spondere,2,sponde,spopond,spons)],tr_cod,std).
verb([v(stare,1,st,stet,stat)],intr,std).
verb([v(statuere,3,statu,statu,statut)],tr_cod,std).
verb([v(sternere,3,stern,strau,strat)],tr_cod,std).
verb([v(stringere,3,string,strinx,strict)],tr_cod,std).
% verb([v(studere,2,stude,studu,xxx)],intr,std).
verb([v(studere,2,stude,studu,xxx)],tr_cod_dat,std).
verb([v(suadere,2,suade,suas,suas)],tr_cod_coi,std).
verb([v(subducere,3,subduc,subdux,subduct)],tr_cod,std).
verb([v(subicere,5,subic,subiec,subiect)],tr_cod_coi,std).
verb([v(subigere,3,subig,subeg,subact)],tr_cod,std).
% verb([v(subire,4,xxx,subi,subit)],intr,std).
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
% verb([v(tardare,1,tard,tardau,tardat)],intr,std).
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
% verb([v(tradere,3,trad,tradid,tradit)],tr_inf,std).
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
% verb([v(ualere,2,uale,ualu,xxx)],intr,std).
verb([v(uallare,1,uall,uallau,uallat)],tr_cod,std).
verb([v(uastare,1,uast,uastau,uastat)],tr_cod,std).
verb([v(uehere,3,ueh,uex,uect)],tr_cod,std).
verb([v(uendere,3,uend,uendid,uendit)],tr_cod_coi,std).
% verb([v(uenerari,1,uener,uenerat)],intr,dep).
verb([v(uenerari,1,uener,uenerat)],tr_cod,dep).
verb([v(uenire,4,ueni,uen,uent)],intr,std).
verb([v(uereri,2,uere,uerit)],tr_cod,dep).
verb([v(uersari,1,uers,uersat)],intr,dep).
verb([v(uertere,3,uert,uert,uers)],tr_cod,std).
verb([v(uesci,3,uesc,xxx)],tr_cod,dep).
verb([v(uesperascere,3,uesperasc,uesperau,xxx)],intr,std).
verb([v(uestire,4,uesti,uestiu,uestit)],tr_cod,std).
verb([v(uetare,1,uet,uetu,uetit)],tr_cod,std).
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









%%%%%
% ADJ
%%%%%

% The n:Value feature is meant to capture the availability of the adj as a noun
% n:no - cannot be read as a noun  e.g. aureus
% n:yes - can always be read as noun e.g. clarus 
% n:n  - only neuter gender readable as noun: uerum / uera
% n:hpl - readable as a noun if both plural and with human reference : boni


% 1


/* % unus, unius, uni
declension_endings(adj,a1,
                 [_NIL,um,ius,i,o,
                  a,am,ius,i,a,
                  um,um,ius,i,o,
                  i,os,orum,is,is,
                 ae,as,arum,is,is,
                 a,a,orum,is,is]).
*/

%-----------------------------------------------------------
% Semantic constraints on adjectives
%
% The last slot of an adj entry contains the list of semantic
% features required of the modified element, i.e. the head
% noun of the noun phrase.
%
% The list may be empty, in which case no semantic constraint
% is imposed.
%
% If the list is not empty, at least one required feature
% must be matched against a semantic feature of the head noun.
%
% Matching proceeds as follows:
%
% 1. Strict match:
%       the required feature is explicitly present in the
%       semantic feature list of the head noun.
%
% 2. Hierarchical match:
%       a feature of the head noun is repeatedly generalized
%       by moving upward in the AKO hierarchy until a strict
%       match is obtained.
%
% Walking upward in the hierarchy means following the second
% argument of ako/2:
%
%       ako(Child,Parent)
%
% Example:
%
%       adj(..., [animal])
%       noun(..., sem:[dog])
%
% succeeds if:
%
%       ako(dog,canine),
%       ako(canine,animal).
%
% Thus an adjective requiring [animal] can modify a noun
% whose semantic feature is [dog].
%-----------------------------------------------------------






% adj(bellus,bell,1,std,n:no,[bell,bellissim],[]).             % OK but too expensive because of noun bellum
% adj(omnis,omn,2,std,n:yes,[xxx,xxx],[]).                % catered for as lex clauses further down in this file...

adj(absurdus,absurd,1,std,n:n,[absurd,absurdissim],[]).
adj(acer,acr,b2,std,n:no,[acr,acerrim],[]).
adj(acerbus,acerb,1,std,n:no,[acerb,acerbissim],[]).
adj(acutus,acut,1,std,n:no,[acut,acutissim],[]).
adj(admirabilis,admirabil,2,std,n:no,[admirabil,xxx],[]).
adj(aduersus,aduers,1,std,n:yes,[aduers,aduersissim],[]).
adj(adulans,adulant,a2,std,n:hpl,[adulant,adulantissim],[]).
adj(aeger,aegr,1,std,n:no,[aegr,aegrissim],[]).
adj(aegrotus,aegrot,1,std,n:hpl,[xxx,xxx],[hum]).
adj(aequalis,aequal,2,std,n:hpl,[aequal,aequalissim],[]).
adj(aequanimus,aequanim,1,std,n:hpl,[xxx,xxx],[]).
adj(aequus,aequ,1,std,n:no,[aequ,aequissim],[]).
adj(aestiuus,aestiu,1,std,n:no,[xxx,xxx],[time]).
adj(aeternus,aetern,1,std,n:no,[xxx,xxx],[]).
adj(agrestis,agrest,2,std,n:no,[xxx,xxx],[]).
adj(alacer,alacr,b2,std,n:hpl,[alacr,xxx],[]).
adj(albidus,albid,1,std,n:no,[xxx,xxx],[]).
adj(albus,alb,1,std,n:no,[xxx,xxx],[]).
adj(alienus,alien,1,std,n:no,[alien,alienissim],[]).
adj(alius,ali,a1,tool,n:no,[xxx,xxx],[]).
adj(almus,alm,1,std,n:no,[xxx,xxx],[]).
adj(alter,alter,a1,tool,n:yes,[xxx,xxx],[]).
adj(altus,alt,1,std,n:no,[alt,altissim],[]).
adj(amabilis,amabil,2,std,n:no,[amabil,amabilissim],[]).
adj(amarus,amar,1,std,n:no,[amar,amarissim],[]).
adj(ambiguus,ambigu,1,std,n:n,[xxx,xxx],[]).
adj(amoenus,amoen,1,std,n:no,[amoen,amoenissim],[]).
adj(amplus,ampl,1,std,n:no,[ampl,amplissim],[]).
adj(anceps,ancipit,a2,std,n:no,[xxx,xxx],[]).
adj(angustus,angust,1,std,n:no,[angust,angustissim],[]).
adj(annuus,annu,1,std,n:no,[xxx,xxx],[time]).
adj(antiquus,antiqu,1,std,n:hpl,[antiqu,antiquissim],[]).
adj(anxius,anxi,1,std,n:hpl,[anxi,anxissim],[]).
adj(apertus,apert,1,std,n:no,[apert,apertissim],[]).
adj(aptus,apt,1,std,n:no,[apt,aptissim],[]).
adj(arduus,ardu,1,std,n:no,[ardu,arduissim],[]).
adj(argenteus,argente,1,std,n:no,[xxx,xxx],[thing]).
adj(argiletanus,argiletan,1,std,n:no,[xxx,xxx],[]).
adj(aridus,arid,1,std,n:no,[arid,aridissim],[]).
adj(armatus,armat,1,std,n:no,[armat,armatissim],[]).
adj(arrogans,arrogant,a2,std,n:hpl,[arrogant,arrogantissim],[hum]).
adj(asper,asper,1,std,n:no,[asper,asperrim],[]).
adj(assiduus,assidu,1,std,n:no,[assidu,assiduissim],[]).
adj(assus,ass,1,std,n:no,[xxx,xxx],[]).
adj(astutus,astut,1,std,n:hpl,[astut,astutissim],[]).
adj(ater,atr,1,std,n:no,[atr,aterrim],[]).
adj(atrox,atroc,a2,std,n:no,[atroc,atrocissim],[]).
adj(attentus,attent,1,std,n:no,[attent,attentissim],[]).
adj(attonitus,attonit,1,std,n:hpl,[xxx,xxx],[]).
adj(auarus,auar,1,std,n:hpl,[auar,auarissim],[]).
adj(auctus,auct,1,std,n:no,[auct,auctissim],[]).
adj(audax,audac,a2,std,n:hpl,[audac,audacissim],[]).
adj(auidus,auid,1,std,n:no,[auid,auidissim],[]).
adj(aureus,aure,1,std,n:no,[xxx,xxx],[]).
adj(auspicatus,auspicat,1,std,n:no,[auspicat,auspicatissim],[]).
adj(barbarus,barbar,1,std,n:hpl,[barbar,barbarissim],[]).
adj(barbatus,barbat,1,std,n:hpl,[xxx,xxx],[male]).
adj(beatus,beat,1,std,n:hpl,[beat,beatissim],[]).
adj(bellicosus,bellicos,1,std,n:hpl,[bellicos,bellicosissim],[]).
adj(benignus,benign,1,std,n:hpl,[benign,benignissim],[]).
adj(blandus,bland,1,std,n:no,[bland,blandissim],[]).
adj(bonus,bon,1,std,n:hpl,[mel,optim],[]).
adj(breuis,breu,2,std,n:no,[breu,breuissim],[]).
adj(britannicus,britannic,1,std,n:no,[xxx,xxx],[]).
adj(caducus,caduc,1,std,n:no,[xxx,xxx],[]).
adj(caecus,caec,1,std,n:hpl,[caec,caecissim],[]).
adj(caelestis,caelest,2,std,n:no,[caelest,caelestissim],[]).
adj(calidus,calid,1,std,n:no,[calid,calidissim],[]).
adj(callidus,callid,1,std,n:hpl,[callid,callidissim],[]).
adj(caluus,calu,1,std,n:hpl,[xxx,xxx],[hum]).
adj(campester,campestr,b2,std,n:no,[xxx,xxx],[loc]).
adj(candidus,candid,1,std,n:no,[candid,xxx],[]).
adj(canorus,canor,1,std,n:no,[xxx,xxx],[]).
adj(canus,can,1,std,n:hpl,[xxx,xxx],[]).
adj(capillosus,capillos,1,std,n:no,[xxx,xxx],[]).
adj(capitolinus,capitolin,1,std,n:no,[xxx,xxx],[]).
adj(captiuus,captiu,1,std,n:hpl,[xxx,xxx],[hum]).
adj(carus,car,1,std,n:hpl,[car,carissim],[]).
adj(castus,cast,1,std,n:hpl,[cast,castissim],[]).
adj(cautus,caut,1,std,n:hpl,[caut,cautissim],[hum]).
adj(cauus,cau,1,std,n:no,[xxx,xxx],[]).
adj(celeber,celebr,b2,std,n:no,[celebr,celeberrim],[]).
adj(celer,celer,a2,std,n:no,[celer,celerrim],[]).
adj(celsus,cels,1,std,n:no,[cels,celsissim],[]).
adj(certus,cert,1,std,n:no,[cert,certissim],[]).
adj(ceterus,ceter,1,std,n:hpl,[xxx,xxx],[]).
adj(circumspectus,circumspect,1,std,n:hpl,[circumspect,circumspectissim],[]).
adj(citus,cit,1,std,n:no,[cit,xxx],[]).
adj(ciuilis,ciuil,2,std,n:no,[xxx,xxx],[]).
adj(clarus,clar,1,std,n:yes,[clar,clarissim],[]).
adj(claudus,claud,1,std,n:hpl,[xxx,xxx],[]).
adj(clemens,clement,a2,std,n:hpl,[clement,clementissim],[]).
adj(cliuosus,cliuos,1,std,n:no,[xxx,xxx],[loc]).
adj(comatus,comat,1,std,n:hpl,[xxx,xxx],[hum]).
adj(commodus,commod,1,std,n:n,[commod,commodissim],[]).
adj(communis,commun,2,std,n:no,[commun,communissim],[]).
adj(concors,concord,a2,std,n:hpl,[concord,concordissim],[]).
adj(congruens,congruent,a2,std,n:no,[xxx,xxx],[]).
adj(congruus,congru,1,std,n:no,[xxx,xxx],[]).
adj(conscius,consci,1,std,n:hpl,[xxx,xxx],[hum]).
adj(conscriptus,conscript,1,std,n:hpl,[xxx,xxx],[hum]).
adj(conspicuus,conspicu,1,std,n:no,[xxx,xxx],[]).
adj(constans,constant,a2,std,n:no,[constant,constantissim],[]).
adj(consultus,consult,1,std,n:hpl,[consult,consultissim],[hum]).
adj(contemptus,contempt,1,std,n:hpl,[contempt,contemptissim],[]).
adj(contentus,content,1,std,n:no,[content,contentissim],[]).
adj(continuus,continu,1,std,n:no,[xxx,xxx],[]).
adj(contrarius,contrari,1,std,n:no,[xxx,xxx],[]).
adj(contumax,contumac,a2,std,n:hpl,[contumac,contumacissim],[hum]).
adj(copiosus,copios,1,std,n:no,[copios,copiosissim],[]).
adj(corruptus,corrupt,1,std,n:hpl,[corrupt,corruptissim],[]).
adj(cotidianus,cotidian,1,std,n:no,[xxx,xxx],[time]).
adj(crassus,crass,1,std,n:no,[crass,crassissim],[]).
adj(creber,crebr,1,std,n:no,[crebr,creberrim],[]).
adj(credulus,credul,1,std,n:hpl,[xxx,xxx],[hum]).
adj(crudelis,crudel,2,std,n:no,[crudel,crudelissim],[]).
adj(cruentus,cruent,1,std,n:no,[cruent,cruentissim],[]).
adj(cunctus,cunct,1,std,n:yes,[xxx,xxx],[]).
adj(cupidus,cupid,1,std,n:hpl,[cupid,cupidissim],[hum]).
adj(curuus,curu,1,std,n:no,[xxx,xxx],[]).
adj(decorus,decor,1,std,n:no,[decor,decorissim],[]).
adj(degener,degener,a2,std,n:hpl,[xxx,xxx],[]).
adj(delicatus,delicat,1,std,n:no,[delicat,delicatissim],[]).
adj(densus,dens,1,std,n:no,[dens,densissim],[]).
adj(desertus,desert,1,std,n:no,[desert,desertissim],[]).
adj(designatus,designat,1,std,n:hpl,[xxx,xxx],[hum]).
adj(deuotus,deuot,1,std,n:hpl,[deuot,deuotissim],[hum]).
adj(dexter,dextr,1,std,n:no,[xxx,xxx],[]).
adj(difficilis,difficil,2,std,n:no,[difficil,difficillim],[]).
adj(dignus,dign,1,std,n:hpl,[dign,dignissim],[]).
adj(diligens,diligent,a2,std,n:hpl,[diligent,diligentissim],[]).
adj(dirus,dir,1,std,n:no,[dir,dirissim],[]).
adj(disertus,disert,1,std,n:hpl,[disert,disertissim],[hum]).
adj(dissimilis,dissimil,2,std,n:no,[dissimil,dissimillim],[]).
adj(dissolutus,dissolut,1,std,n:hpl,[dissolut,dissolutissim],[]).
adj(diuersus,diuers,1,std,n:yes,[xxx,xxx],[]).
adj(diues,diuit,b2,std,n:hpl,[diuit,diuitissim],[]).
adj(diuinus,diuin,1,std,n:no,[xxx,xxx],[]).
adj(diurnus,diurn,1,std,n:no,[xxx,xxx],[time]).
adj(diuturnus,diuturn,1,std,n:no,[diuturn,diuturnissim],[]).
adj(doctus,doct,1,std,n:yes,[doct,doctissim],[]).
adj(domesticus,domestic,1,std,n:no,[xxx,xxx],[]).
adj(dubius,dubi,1,std,n:no,[xxx,xxx],[]).
adj(dulcis,dulc,2,std,n:no,[dulc,dulcissim],[]).
adj(durus,dur,1,std,n:no,[dur,durissim],[]).
adj(ebrius,ebri,1,std,n:hpl,[xxx,xxx],[]).
adj(efficax,efficac,a2,std,n:no,[efficac,efficacissim],[]).
adj(effrenatus,effrenat,1,std,n:no,[effrenat,effrenatissim],[]).
adj(egens,egent,a2,std,n:hpl,[egent,egentissim],[hum]).
adj(egregius,egregi,1,std,n:no,[egregi,egregissim],[]).
adj(elatus,elat,1,std,n:hpl,[elat,elatissim],[]).
adj(elegans,elegant,a2,std,n:no,[elegant,elegantissim],[]).
adj(equester,equestr,b2,std,n:no,[xxx,xxx],[]).
adj(eruditus,erudit,1,std,n:hpl,[erudit,eruditissim],[hum]).
adj(euangelicus,euangelic,1,std,n:no,[xxx,xxx],[]).   % ALP 196
adj(exiguus,exigu,1,std,n:no,[exigu,exiguissim],[]).
adj(exilis,exil,2,std,n:no,[exil,exilissim],[]).
adj(eximius,eximi,1,std,n:no,[xxx,xxx],[]).
adj(exosus,exos,1,std,n:hpl,[xxx,xxx],[]).
adj(expers,expert,2,std,n:no,[xxx,xxx],[]).
adj(externus,extern,1,std,n:yes,[xxx,xxx],[]).
adj(extremus,extrem,1,std,n:yes,[xxx,xxx],[]).
adj(facetus,facet,1,std,n:hpl,[facet,facetissim],[]).
adj(facilis,facil,2,std,n:no,[facil,facillim],[]).
adj(facundus,facund,1,std,n:hpl,[facund,facundissim],[hum]).
adj(falsus,fals,1,std,n:no,[xxx,xxx],[]).
adj(familiaris,familiar,2,std,n:no,[familiar,familiarissim],[]).
adj(famosus,famos,1,std,n:no,[famos,famosissim],[]).
adj(fastidiosus,fastidios,1,std,n:hpl,[fastidios,fastidiosissim],[]).
adj(fatalis,fatal,2,std,n:no,[xxx,xxx],[]).
adj(felix,felic,a2,std,n:yes,[felic,felicissim],[]).
adj(ferox,feroc,a2,std,n:hpl,[feroc,ferocissim],[]).
adj(ferreus,ferre,1,std,n:no,[xxx,xxx],[thing]).
adj(ferus,fer,1,std,n:no,[feroc,ferocissim],[]).
adj(fessus,fess,1,std,n:hpl,[xxx,xxx],[]).
adj(festus,fest,1,std,n:no,[xxx,xxx],[]).
adj(fidelis,fidel,2,std,n:hpl,[fidel,fidelissim],[]).
adj(fidus,fid,1,std,n:hpl,[fid,fidissim],[]).
adj(finitimus,finitim,1,std,n:hpl,[xxx,xxx],[]).
adj(firmus,firm,1,std,n:no,[firm,firmissim],[]).
adj(flauus,flau,1,std,n:no,[xxx,xxx],[]).
adj(florens,florent,a2,std,n:no,[florent,florentissim],[]).
adj(fluxus,flux,1,std,n:no,[xxx,xxx],[]).
adj(foedus,foed,1,std,n:no,[foed,foedissim],[]).
adj(formosus,formos,1,std,n:no,[formos,formosissim],[]).
adj(fortis,fort,2,std,n:no,[fort,fortissim],[]).
adj(fortunatus,fortunat,1,std,n:yes,[fortunat,fortunatissim],[]).
adj(fragilis,fragil,2,std,n:no,[fragil,fragilissim],[]).
adj(frequens,frequent,a2,std,n:no,[frequent,frequentissim],[]).
adj(frigidus,frigid,1,std,n:no,[frigid,frigidissim],[]).
adj(frugifer,frugifer,1,std,n:no,[xxx,xxx],[loc]).
adj(fuluus,fulu,1,std,n:no,[xxx,xxx],[]).
adj(funestus,funest,1,std,n:no,[funest,funestissim],[]).
adj(futilis,futil,2,std,n:no,[xxx,xxx],[]).
adj(geminus,gemin,1,std,n:hpl,[xxx,xxx],[]).
adj(generosus,generos,1,std,n:hpl,[generos,generosissim],[]).
adj(germanicus,germanic,1,std,n:no,[xxx,xxx],[]).
adj(gloriosus,glorios,1,std,n:no,[glorios,gloriosissim],[]).
adj(gracilis,gracil,2,std,n:no,[gracil,gracillim],[]).
adj(graecus,graec,1,std,n:no,[xxx,xxx],[]).
adj(grandis,grand,2,std,n:no,[grand,grandissim],[]).
adj(gratus,grat,1,std,n:hpl,[grat,gratissim],[]).
adj(grauis,grau,2,std,n:no,[grau,grauissim],[]).
adj(hebes,hebet,a2,std,n:no,[hebet,hebetissim],[]).
adj(hibernus,hibern,1,std,n:no,[xxx,xxx],[time]).
adj(hodiernus,hodiern,1,std,n:no,[xxx,xxx],[time]).
adj(honestus,honest,1,std,n:hpl,[honest,honestissim],[]).
adj(horridus,horrid,1,std,n:no,[horrid,horridissim],[]).
adj(humanus,human,1,std,n:no,[human,humanissim],[]).
adj(humilis,humil,2,std,n:hpl,[humil,humillim],[]).
adj(idoneus,idone,1,std,n:no,[xxx,xxx],[]).
adj(ignarus,ignar,1,std,n:hpl,[xxx,xxx],[]).
adj(ignauus,ignau,1,std,n:hpl,[ignau,ignauissim],[]).
adj(ignotus,ignot,1,std,n:hpl,[ignot,ignotissim],[]).
adj(immanis,imman,2,std,n:no,[imman,immanissim],[]).
adj(immodicus,immodic,1,std,n:no,[xxx,xxx],[]).
adj(immortalis,immortal,2,std,n:hpl,[xxx,xxx],[]).
adj(immotus,immot,1,std,n:no,[xxx,xxx],[]).
adj(impar,impar,a2,std,n:no,[xxx,xxx],[]).
adj(impius,impi,1,std,n:hpl,[xxx,xxx],[]).
adj(impotens,impotent,a2,std,n:hpl,[impotent,impotentissim],[]).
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
adj(iners,inert,a2,std,n:no,[inert,inertissim],[]).
adj(inexorabilis,inexorabil,2,std,n:no,[xxx,xxx],[]).
adj(infamis,infam,2,std,n:no,[infam,infamissim],[]).
adj(infensus,infens,1,std,n:hpl,[infens,infensissim],[hum]).
adj(inferus,infer,1,std,n:no,[infer,xxx],[]).
adj(infirmus,infirm,1,std,n:hpl,[infirm,infirmissim],[]).
adj(ingens,ingent,a2,std,n:no,[ingent,ingentissim],[]).
adj(ingenuus,ingenu,1,std,n:hpl,[xxx,xxx],[]).
adj(ingratus,ingrat,1,std,n:hpl,[ingrat,ingratissim],[]).
adj(inimicus,inimic,1,std,n:hpl,[inimic,inimicissim],[]).
adj(iniquus,iniqu,1,std,n:hpl,[iniqu,iniquissim],[]).
adj(iniustus,iniust,1,std,n:hpl,[iniust,iniustissim],[]).
adj(innocens,innocent,a2,std,n:hpl,[innocent,innocentissim],[]).
adj(innoxius,innoxi,1,std,n:no,[xxx,xxx],[]).
adj(insanus,insan,1,std,n:no,[insan,insanissim],[]).           
adj(insignis,insign,2,std,n:no,[insign,insignissim],[]).
adj(insolens,insolent,a2,std,n:hpl,[insolent,insolentissim],[hum]).
adj(intactus,intact,1,std,n:no,[xxx,xxx],[]).
adj(integer,integr,1,std,n:no,[integr,integerrim],[]).
adj(intentus,intent,1,std,n:no,[intent,intentissim],[]).
adj(inuictus,inuict,1,std,n:hpl,[xxx,xxx],[]).
adj(inuidus,inuid,1,std,n:hpl,[inuid,inuidissim],[]).
adj(inuisus,inuis,1,std,n:hpl,[inuis,inuisissim],[]).
adj(inuitus,inuit,1,std,n:hpl,[xxx,xxx],[]).
adj(iocundus,iocund,1,std,n:hpl,[iocund,iocundissim],[]).
adj(iratus,irat,1,std,n:hpl,[irat,iratissim],[]).
adj(irritabilis,irritabil,2,std,n:no,[irritabil,irritabilissim],[]).
adj(irritus,irrit,1,std,n:no,[irrit,irritissim],[]).
adj(iucundus,iucund,1,std,n:hpl,[iucund,iucundissim],[]).
adj(iustus,iust,1,std,n:hpl,[iust,iustissim],[]).
adj(iuuenis,iuuen,2,std,n:hpl,[iun,iuuenissim],[]).
adj(laetus,laet,1,std,n:hpl,[laet,laetissim],[]).
adj(languidus,languid,1,std,n:no,[languid,languidissim],[]).
adj(largus,larg,1,std,n:no,[larg,largissim],[]).
adj(lassus,lass,1,std,n:hpl,[xxx,xxx],[]).
adj(latus,lat,1,std,n:no,[lat,latissim],[]).
adj(lenis,len,2,std,n:no,[len,lenissim],[]).
adj(lentus,lent,1,std,n:no,[lent,lentissim],[]).
adj(leuis,leu,2,std,n:no,[leu,leuissim],[]).
adj(liber,liber,1,std,n:no,[liber,liberrim],[]).
adj(libidinosus,libidinos,1,std,n:hpl,[libidinos,libidinosissim],[]).
adj(ligneus,ligne,1,std,n:no,[xxx,xxx],[thing]).
adj(liquidus,liquid,1,std,n:no,[liquid,liquidissim],[]).
adj(locuples,locuplet,a2,std,n:hpl,[locuplet,locupletissim],[]).
adj(longus,long,1,std,n:no,[long,longissim],[]).
adj(lubricus,lubric,1,std,n:no,[xxx,xxx],[]).
adj(lucidus,lucid,1,std,n:no,[lucid,lucidissim],[]).
adj(maestus,maest,1,std,n:hpl,[maest,maestissim],[]).
adj(magnus,magn,1,std,n:n,[ma,maxim],[]).
adj(malignus,malign,1,std,n:hpl,[malign,malignissim],[]).
adj(malus,mal,1,std,n:n,[pe,pessim],[]).
adj(manifestus,manifest,1,std,n:no,[manifest,manifestissim],[]).
adj(maritimus,maritim,1,std,n:no,[xxx,xxx],[loc]).
adj(maturus,matur,1,std,n:no,[matur,maturissim],[]).
adj(medius,medi,1,std,n:yes,[xxx,xxx],[]).
adj(memor,memor,a2,std,n:hpl,[xxx,xxx],[]).
adj(meus,me,1,poss,n:no,[xxx,xxx],[]).
adj(militaris,militar,2,std,n:no,[xxx,xxx],[]).
adj(mirus,mir,1,std,n:no,[mir,mirissim],[]).
adj(miser,miser,1,std,n:hpl,[miser,miserrim],[]).
adj(mitis,mit,2,std,n:no,[mit,mitissim],[]).
adj(modestus,modest,1,std,n:hpl,[modest,modestissim],[]).
adj(molestus,molest,1,std,n:no,[molest,molestissim],[]).
adj(mollis,moll,2,std,n:no,[moll,mollissim],[]).
adj(morosus,moros,1,std,n:hpl,[moros,morosissim],[]).
adj(mortalis,mortal,2,std,n:hpl,[xxx,xxx],[]).
adj(mortuus,mortu,1,std,n:hpl,[xxx,xxx],[]).
adj(multus,mult,1,std,n:yes,[xxx,xxx],[]).
adj(mundus,mund,1,std,n:no,[mund,mundissim],[]).
adj(mutus,mut,1,std,n:hpl,[xxx,xxx],[]).
adj(necessarius,necessari,1,std,n:hpl,[xxx,xxx],[]).
adj(nefarius,nefari,1,std,n:no,[nefari,nefariissim],[]).
adj(neuter,neutr,a1,tool,n:yes,[xxx,xxx],[]).
adj(niger,nigr,1,std,n:hpl,[nigr,nigrissim],[]).
adj(nimius,nimi,1,std,n:no,[xxx,xxx],[]).
adj(nobilis,nobil,2,std,n:hpl,[nobil,nobilissim],[]).
adj(nocturnus,nocturn,1,std,n:no,[xxx,xxx],[]).
adj(nonnullus,nonnull,a1,tool,n:no,[xxx,xxx],[]).
adj(noster,nostr,1,poss,n:no,[xxx,xxx],[]).
adj(notus,not,1,std,n:no,[xxx,xxx],[]).
adj(nouus,nou,1,std,n:hpl,[recent,recentissim],[]).
adj(noxius,noxi,1,std,n:no,[xxx,xxx],[]).
adj(nudus,nud,1,std,n:hpl,[xxx,nudissim],[]).
adj(nullus,null,a1,tool,n:no,[xxx,xxx],[]).
adj(obnoxius,obnoxi,1,std,n:no,[xxx,xxx],[]).
adj(obscurus,obscur,1,std,n:no,[obscur,obscurissim],[]).
adj(obsequiosus,obsequios,1,std,n:hpl,[obsequios,obsequiosissim],[]).
adj(onerosus,oneros,1,std,n:no,[oneros,onerosissim],[]).
adj(opportunus,opportun,1,std,n:no,[opportun,opportunissim],[]).
adj(opulentus,opulent,1,std,n:hpl,[opulent,opulentissim],[]).
adj(otiosus,otios,1,std,n:hpl,[otios,otiosissim],[]).
adj(pallidus,pallid,1,std,n:no,[pallid,pallidissim],[]).
adj(par,par,a2,std,n:no,[xxx,xxx],[]).
adj(paratus,parat,1,std,n:no,[parat,paratissim],[]).
adj(parcus,parc,1,std,n:hpl,[parc,parcissim],[]).
adj(paruulus,paruul,1,std,n:hpl,[xxx,xxx],[]).
adj(paruus,paru,1,std,n:hpl,[min,minim],[]).
adj(patiens,patient,a2,std,n:hpl,[patient,patientissim],[]).
adj(patulus,patul,1,std,n:no,[patul,patulissim],[]).
adj(paucus,pauc,1,std,n:no,[pauc,paucissim],[]).             % n catered for in lex clauses : indefinite pronoun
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
adj(potens,potent,a2,std,n:no,[potent,potentissim],[]).
adj(potis, pot, 2, std, n:no, [xxx, xxx], []).
adj(praeceps,praecipit,a2,std,n:no,[xxx,xxx],[]).
adj(praecipuus,praecipu,1,std,n:no,[xxx,xxx],[]).
adj(praeditus,praedit,1,std,n:no,[xxx,xxx],[]).
adj(praeruptus,praerupt,1,std,n:no,[praerupt,praeruptissim],[]).
adj(praesens,praesent,a2,std,n:hpl,[praesent,praesentissim],[]).
adj(praestans,praestant,a2,std,n:no,[praestant,praestantissim],[]).
adj(praeteritus,praeterit,1,std,n:no,[xxx,xxx],[]).
adj(prauus,prau,1,std,n:n,[prau,prauissim],[]).
adj(primus,prim,1,std,n:yes,[xxx,xxx],[]).
adj(princeps,princip,a2,std,n:no,[xxx,xxx],[]).
adj(priuatus,priuat,1,std,n:no,[priuat,priuatissim],[]).
adj(probrosus,probros,1,std,n:no,[probros,probrosissim],[]).
adj(probus,prob,1,std,n:hpl,[prob,probissim],[]).
adj(procax,procac,a2,std,n:hpl,[procac,procacissim],[]).
adj(profundus,profund,1,std,n:no,[profund,profundissim],[]).
adj(profusus,profus,1,std,n:hpl,[profus,profusissim],[]).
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
adj(quantus,quant,1,int,n:no,[xxx,xxx],[]).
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
adj(sagax,sagac,a2,std,n:hpl,[sagac,sagacissim],[]).
adj(saluber,salubr,b2,std,n:no,[salubr,saluberrim],[]).
adj(salutaris,salutar,2,std,n:no,[salutar,salutarissim],[]).
adj(saluus,salu,1,std,n:hpl,[xxx,xxx],[]).
adj(sanctus,sanct,1,std,n:hpl,[sanct,sanctissim],[]).
adj(sanus,san,1,std,n:no,[san,sanissim],[]).
adj(sapiens,sapient,a2,std,n:yes,[sapient,sapientissim],[]).
adj(saucius,sauci,1,std,n:hpl,[xxx,xxx],[]).
adj(scelestus,scelest,1,std,n:hpl,[scelest,scelestissim],[]).
adj(secundus,secund,1,std,n:no,[xxx,xxx],[]).
adj(securus,secur,1,std,n:no,[secur,securissim],[]).
adj(segnis,segn,2,std,n:hpl,[segn,segnissim],[]).
adj(senatorius,senatori,1,std,n:hpl,[xxx,xxx],[]).
adj(septimus,septim,1,std,n:no,[xxx,xxx],[]).
adj(serenus,seren,1,std,n:no,[seren,serenissim],[]).
adj(serius,seri,1,std,n:no,[xxx,xxx],[]).
adj(seuerus,seuer,1,std,n:hpl,[seuer,seuerissim],[]).
adj(siccus,sicc,1,std,n:no,[sicc,siccissim],[]).
adj(silianus,silian,1,std,n:no,[xxx,xxx],[]).
adj(similis,simil,2,std,n:no,[simil,simillim],[]).
adj(simplex,simplic,a2,std,n:hpl,[simplic,simplicissim],[]).
adj(singularis,singular,2,std,n:no,[singular,singularissim],[]).
adj(singulus, singul, 1, std, n:yes, [xxx, xxx], []).
adj(sinister,sinistr,1,std,n:no,[xxx,xxx],[]).
adj(sobrius,sobri,1,std,n:hpl,[xxx,xxx],[]).
adj(sollemnis,sollemn,2,std,n:n,[xxx,xxx],[]).
adj(sollicitus,sollicit,1,std,n:hpl,[sollicit,sollicitissim],[]).
adj(solus,sol,a1,std,n:no,[xxx,xxx],[]).   
adj(sordidus,sordid,1,std,n:no,[sordid,sordidissim],[]).
adj(sospes,sospit,a2,std,n:no,[xxx,xxx],[]).
adj(splendidus,splendid,1,std,n:no,[splendid,splendidissim],[]).
adj(strenuus,strenu,1,std,n:hpl,[strenu,strenuissim],[]).
adj(stultus,stult,1,std,n:hpl,[stult,stultissim],[]).
adj(suauis,suau,2,std,n:no,[suau,suauissim],[]).
adj(subdolus,subdol,1,std,n:hpl,[xxx,xxx],[]).
adj(subitus,subit,1,std,n:no,[xxx,xxx],[]).
adj(sublimis,sublim,2,std,n:no,[sublim,sublimissim],[]).
adj(summus,summ,1,std,n:n,[xxx,xxx],[]).
adj(superbus,superb,1,std,n:hpl,[superb,superbissim],[]).
adj(superstitiosus,superstitios,1,std,n:hpl,[superstitios,superstitiosissim],[]).
adj(superuacuus,superuacu,1,std,n:no,[xxx,xxx],[]).
adj(superus,super,1,std,n:yes,[xxx,xxx],[]).
adj(supremus,suprem,1,std,n:hpl,[xxx,xxx],[]).
adj(surdus,surd,1,std,n:hpl,[xxx,xxx],[]).
adj(suus,su,1,poss,n:no,[xxx,xxx],[]).
adj(tacitus,tacit,1,std,n:no,[tacit,tacitissim],[]).
adj(taeter,taetr,1,std,n:no,[taetr,taeterrim],[]).
adj(talis,tal,2,std,n:no,[xxx,xxx],[]).
adj(tantus,tant,1,std,n:no,[xxx,xxx],[]).
adj(tardus,tard,1,std,n:no,[tard,tardissim],[]).
adj(temerarius,temerari,1,std,n:hpl,[temerari,temerarissim],[]).
adj(tempestiuus,tempestiu,1,std,n:no,[tempestiu,tempestiuissim],[]).
adj(tener,tener,1,std,n:no,[tener,tenerrim],[]).
adj(tenuis,tenu,2,std,n:no,[tenu,tenuissim],[]).
adj(tepidus,tepid,1,std,n:no,[tepid,tepidissim],[]).
adj(tertius,terti,1,std,n:no,[xxx,xxx],[]).
adj(tetricus,tetric,1,std,n:hpl,[xxx,xxx],[]).
adj(timidus,timid,1,std,n:hpl,[timid,timidissim],[]).
adj(toruus,toru,1,std,n:no,[xxx,xxx],[]).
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
adj(udus,ud,1,std,n:no,[xxx,xxx],[]).
adj(uecors,uecord,a2,std,n:hpl,[uecord,uecordissim],[]).
adj(uehemens,uehement,a2,std,n:no,[uehement,uehementissim],[]).
adj(uelox,ueloc,a2,std,n:no,[ueloc,uelocissim],[]).
adj(uenalis,uenal,2,std,n:no,[uenal,uenalissim],[]).
adj(uenustus,uenust,1,std,n:no,[uenust,uenustissim],[]).
adj(uerecundus,uerecund,1,std,n:hpl,[uerecund,uerecundissim],[]).
adj(uersutus,uersut,1,std,n:hpl,[uersut,uersutissim],[]).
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







%%%%%%%
% NOUNS
%%%%%%%

% the ab:Value feature registers whether the noun in the ablative can function as head of an adjunct
% ab:no - cannot have such function
% ab:mm - potential head of a manner-means adjunct
% ab:loc and ab:time - idem with appropriate semantic values

%-----------------------------------------------------------
% Semantic features of nouns
%
% The sem slot of a noun entry always contains a non-empty
% list of semantic features.
%
% The feature 'top' is used whenever no more specific
% semantic classification is available.
%
% When a noun serves as the head of an argument of a
% predicate, the predicate attempts to satisfy the semantic
% requirements associated with that argument position.
%
% Satisfaction succeeds if at least one semantic feature
% required by the predicate is:
%
% 1. explicitly present in the noun semantic feature list
%    (strict match), or
%
% 2. reachable by moving upward in the AKO hierarchy from
%    one of the noun semantic features.
%
% Walking upward in the hierarchy means following the second
% argument of ako/2:
%
%       ako(Child,Parent)
%
% Example:
%
%       sem:[dog]
%
% satisfies a requirement:
%
%       [animal]
%
% if:
%
%       ako(dog,canine),
%       ako(canine,animal).
%
% Thus semantic matching is based on either strict identity 
% or inheritance within the AKO hierarchy 
% rather than on strict identity alone.
%-----------------------------------------------------------





% noun(2, masc, bonus, bon,class:common, ab:no,  sem:[hum],[nb:pl]).
% noun(2, masc, inuidus, inuid,class:common, ab:no,  sem:[hum],[]).
% noun(3,fem,fines,fin,ium,class:common, ab:no, sem:[thing, loc],[nb:pl]). % pluralia tantum
% noun(3,fem,fors,fort,um,class:common, ab:no, sem:[quality],[]). % awful mix with fortis adj
% noun(3,or([masc,fem]),sapiens,sapient,um,class:common, ab:no, sem:[hum],[]).

% noun(2, fem, populus, popul, class:common, ab:no, sem:[vegetal],[]).  % OK but too expensive because of masc populus
% noun(3,or([masc,fem]),sus,su,um,class:common, ab:no, sem:[animal],[]).         % OUT to speed things up....
% noun(4,fem,domus,dom,class:common, ab:loc, sem:[loc],[]).    % generated directly as lex clauses



% LIST
%%%%%%


noun(1,fem,abundantia,abundanti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,adulescentia,adulescenti,class:common,ab:no,sem:[time],[]).
noun(1,fem,africa,afric,class:common, ab:no, sem:[country],[]).
noun(1,fem,agrippina,agrippin,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,ala,al,class:common, ab:no, sem:[thing,hum],[]).
noun(1,fem,alauda,alaud,class:common,ab:no,sem:[bird],[]).
noun(1,fem,alexandria,alexandri,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,amica,amic,class:common, ab:no, sem:[hum],[]).
noun(1,fem,amicitia,amiciti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,ancilla,ancill,class:common, ab:no, sem:[hum],[]).
noun(1,fem,ancora,ancor,class:common,ab:mm,sem:[artefact],[]).
noun(1,fem,anglia,angli,class:common, ab:no, sem:[country],[]).                      % ALP 196
noun(1,fem,angustiae,angusti,class:common, ab:no, sem:[thing,abstract],[nb:pl]).  % pluralia tantum
noun(1,fem,anima,anim,class:common, ab:no, sem:[hum,thing],[]).
noun(1,fem,aqua,aqu,class:common, ab:no, sem:[thing],[]).
noun(1,fem,aquila,aquil,class:common, ab:no, sem:[thing],[]).
noun(1,fem,ara,ar,class:common, ab:no, sem:[loc],[]).
noun(1,fem,arena,aren,class:common,ab:loc,sem:[natural_place],[]).
noun(1,fem,arria,arri,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,arrogantia,arroganti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,asia,asi,class:common, ab:no, sem:[country],[]).
noun(1,fem,auaritia,auariti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,audacia,audaci,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,auia,aui,class:common, ab:no, sem:[female],[]).
noun(1,fem,aula,aul,class:common, ab:no, sem:[loc],[]).
noun(1,fem,aura,aur,class:common, ab:no, sem:[loc],[]).
noun(1,fem,ballista,ballist,class:common,ab:mm,sem:[weapon],[]).
noun(1,fem,barba,barb,class:common, ab:no, sem:[thing],[]).
noun(1,fem,beneuolentia,beneuolenti,class:common,ab:mm,sem:[emotion,quality],[]).
noun(1,fem,bestia,besti,class:common, ab:no, sem:[animal],[]).
noun(1,fem,cannae,cann,class:common, ab:no, sem:[city],[nb:pl]). % pluralia tantum
noun(1,fem,capra,capr,class:common,ab:no,sem:[goat],[]).
noun(1,fem,capua,capu,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,carina,carin,class:common,ab:loc,sem:[ship],[]).
noun(1,fem,casa,cas,class:common,ab:loc,sem:[house],[]).
noun(1,fem,catapulta,catapult,class:common,ab:mm,sem:[weapon],[]).
noun(1,fem,catena,caten,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,causa,caus,class:common, ab:no, sem:[thing, abstract],[]).
noun(1,fem,cena,cen,class:common, ab:no, sem:[thing,time],[]).
noun(1,fem,charta,chart,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,clementia,clementi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,colonia,coloni,class:common, ab:no, sem:[loc],[]).
noun(1,fem,columba,columb,class:common,ab:no,sem:[bird],[]).
noun(1,fem,coma,com,class:common, ab:no, sem:[thing],[]).
noun(1,fem,concordia,concordi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,coniectura,coniectur,class:common,ab:mm,sem:[opinion,mental_object],[]).
noun(1,fem,conscientia,conscienti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,constantia,constanti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,continentia,continenti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,contumacia,contumaci,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,contumelia,contumeli,class:common, ab:mm, sem:[thing, abstract],[]).
noun(1,fem,copia,copi,class:common, ab:mm, sem:[quality],[nb:sg]).
noun(1,fem,copiae,copi,class:common, ab:mm, sem:[hum],[nb:pl]). % pluralia tantum
noun(1,fem,copula,copul,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,corona,coron,class:common, ab:no, sem:[thing],[]).
noun(1,fem,creatura,creatur,class:common, ab:no, sem:[thing],[]).
noun(1,fem,culpa,culp,class:common, ab:no, sem:[quality],[]).
noun(1,fem,cura,cur,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,curia,curi,class:common, ab:no, sem:[loc],[]).
noun(1,fem,custodia,custodi,class:common, ab:no, sem:[loc,abstract],[]).
noun(1,fem,cymba,cymb,class:common,ab:loc,sem:[ship],[]).
noun(1,fem,dea,de,class:common, ab:no, sem:[divinity],[]).
noun(1,fem,dementia,dementi,class:common,ab:mm,sem:[mental_object,quality],[]).
noun(1,fem,desidia,desidi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,diffidentia,diffidenti,class:common,ab:mm,sem:[fear,emotion],[]).
noun(1,fem,diligentia,diligenti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,dirae,dir,class:common, ab:mm, sem:[thing],[nb:pl]). % pluralia tantum
noun(1,fem,disciplina,disciplin,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,discordia,discordi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,diuitiae,diuiti,class:common, ab:no, sem:[thing],[nb:pl]).  % pluralia tantum
noun(1,fem,doctrina,doctrin,class:common,ab:mm,sem:[abstract],[]).
noun(1,fem,domina,domin,class:common, ab:no, sem:[hum],[]).
noun(1,fem,drachma,drachm,class:common,ab:mm,sem:[money],[]).
noun(1,fem,ecclesia,ecclesi,class:common, ab:no, sem:[hum, loc],[]).
noun(1,fem,elegantia,eleganti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,eloquentia,eloquenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,epistola,epistol,class:common, ab:mm, sem:[thing, abstract],[]).
noun(1,fem,epistula,epistul,class:common, ab:mm, sem:[letter],[]).
noun(1,fem,epulae,epul,class:common, ab:no, sem:[loc],[nb:pl]).  % pluralia tantum
noun(1,fem,equa,equ,class:common,ab:no,sem:[horse],[]).
noun(1,fem,excandescentia,excandescenti,class:common,ab:mm,sem:[anger,emotion],[]).
noun(1,fem,excubiae,excubi,class:common,ab:no,sem:[army],[nb:pl]).
noun(1,fem,fabula,fabul,class:common, ab:mm, sem:[loc,quality],[]).
noun(1,fem,fallacia,fallaci,class:common,ab:mm,sem:[plan,abstract],[]).
noun(1,fem,fama,fam,class:common, ab:mm, sem:[quality,hum],[]).
noun(1,fem,familia,famili,class:common, ab:no, sem:[hum],[]).
noun(1,fem,femina,femin,class:common, ab:no, sem:[hum],[]).
noun(1,fem,feriae,feri,class:common,ab:time,sem:[time,ritual],[nb:pl]).
noun(1,fem,fiducia,fiduci,class:common,ab:mm,sem:[mental_object,quality],[]).
noun(1,fem,figura,figur,class:common, ab:no, sem:[thing],[]).
noun(1,fem,filia,fili,class:common, ab:no, sem:[hum],[]).
noun(1,fem,flamma,flamm,class:common, ab:no, sem:[thing],[]).
noun(1,fem,forma,form,class:common, ab:mm, sem:[thing, abstract],[]).
noun(1,fem,fortuna,fortun,class:common, ab:mm, sem:[abstract,hum],[]).
noun(1,fem,fossa,foss,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,fuga,fug,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,funda,fund,class:common,ab:mm,sem:[weapon],[]).
noun(1,fem,gaia,gai,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,galea,gale,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,gallia,galli,class:common, ab:no, sem:[country],[]).
noun(1,fem,gallina,gallin,class:common,ab:no,sem:[bird],[]).
noun(1,fem,gaza,gaz,class:common,ab:no,sem:[treasure],[]).
noun(1,fem,gemma,gemm,class:common, ab:no, sem:[thing],[]).
noun(1,fem,germania,germani,class:common, ab:no, sem:[country],[]).
noun(1,fem,gloria,glori,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,grammatica,grammatic,class:common, ab:no, sem:[abstract],[]).
noun(1,fem,gratia,grati,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,habena,haben,class:common,ab:mm,sem:[artefact],[]).
noun(1,fem,hasta,hast,class:common, ab:mm, sem:[weapon],[]).
noun(1,fem,hedera,heder,class:common, ab:no, sem:[thing],[]).
noun(1,fem,heluetia,helueti,class:common, ab:no, sem:[country],[]). 
noun(1,fem,herba,herb,class:common,ab:no,sem:[vegetal],[]).
noun(1,fem,hispania,hispani,class:common, ab:no, sem:[country],[]).
noun(1,fem,historia,histori,class:common, ab:no, sem:[abstract],[]).
noun(1,fem,hora,hor,class:common, ab:no, sem:[time],[]).
noun(1,fem,hostia,hosti,class:common,ab:mm,sem:[sacrifice],[]).
noun(1,fem,ianua,ianu,class:common, ab:no, sem:[loc, thing],[]).
noun(1,fem,ignauia,ignaui,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,impudentia,impudenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,industria,industri,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,inertia,inerti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,infantia,infanti,class:common, ab:no, sem:[time],[]).
noun(1,fem,iniuria,iniuri,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,inopia,inopi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,insania,insani,class:common,ab:mm,sem:[emotion,quality],[]).
noun(1,fem,insidiae,insidi,class:common, ab:mm, sem:[abstract],[nb:pl]). % pluralia tantum
noun(1,fem,insula,insul,class:common, ab:no, sem:[loc],[]).
noun(1,fem,intellegentia,intellegenti,class:common,ab:mm,sem:[knowledge,mental_object],[]).
noun(1,fem,inuidia,inuidi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,ira,ir,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,iracundia,iracundi,class:common,ab:mm,sem:[anger,emotion],[]).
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
noun(1,fem,liburna,liburn,class:common,ab:loc,sem:[warship],[]).
noun(1,fem,licentia,licenti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,lingua,lingu,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,litterae,litter,class:common, ab:mm, sem:[thing, abstract],[nb:pl]). % pluralia tantum
noun(1,fem,lollia,lolli,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,lorica,loric,class:common,ab:mm,sem:[armour],[]).
noun(1,fem,luna,lun,class:common, ab:no, sem:[loc],[]).
noun(1,fem,lutetia,luteti,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,luxuria,luxuri,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,machina,machin,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,macula,macul,class:common, ab:no, sem:[thing],[]).
noun(1,fem,magnificentia,magnificenti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,maleuolentia,maleuolenti,class:common,ab:mm,sem:[anger,emotion],[]).
noun(1,fem,materia,materi,class:common, ab:no, sem:[quality],[]).
noun(1,fem,medulla,medull,class:common, ab:no, sem:[thing],[]).
noun(1,fem,memoria,memori,class:common, ab:mm, sem:[quality,loc],[]).
noun(1,fem,mensa,mens,class:common, ab:no, sem:[loc],[]).
noun(1,fem,mensura,mensur,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,meta,met,class:common, ab:no, sem:[loc],[]).
noun(1,fem,militia,militi,class:common,ab:no,sem:[institution,abstract],[]).
noun(1,fem,minae,min,class:common, ab:mm, sem:[thing, abstract],[nb:pl]). % pluralia tantum
noun(1,fem,minerva,mineru,class:proper,ab:no, sem:[divinity],[nb:sg]).
noun(1,fem,miseria,miseri,class:common,ab:mm,sem:[grief,emotion],[]).
noun(1,fem,misericordia,misericordi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,modestia,modesti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,molestia,molesti,class:common,ab:mm,sem:[grief,emotion],[]).
noun(1,fem,mollitia,molliti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,moneta,monet,class:common,ab:mm,sem:[money],[]).
noun(1,fem,mora,mor,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,morae,mor,class:common,ab:mm,sem:[abstract],[nb:pl]).
noun(1,fem,natura,natur,class:common, ab:no, sem:[abstract, thing],[]).
noun(1,fem,neglegentia,neglegenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,nota,not,class:common, ab:mm, sem:[thing,abstract],[]).
noun(1,fem,nuptiae,nupti,class:common, ab:no, sem:[thing, abstract],[nb:pl]). % pluralia tantum
noun(1,fem,nympha,nymph,class:common, ab:no, sem:[divinity,female],[]).
noun(1,fem,oliua,oliu,class:common,ab:no,sem:[olive_tree],[]).
noun(1,fem,opera,oper,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,ora,or,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,pagina,pagin,class:common, ab:no, sem:[loc],[]).
noun(1,fem,palma,palm,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,parma,parm,class:common,ab:mm,sem:[shield],[]).
noun(1,fem,parsimonia,parsimoni,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,patientia,patienti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,patria,patri,class:common, ab:no, sem:[thing, abstract],[]).
noun(1,fem,paulina,paulin,class:proper,ab:no, sem:[female],[nb:sg]).
noun(1,fem,pecunia,pecuni,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,pelta,pelt,class:common,ab:mm,sem:[shield],[]).
noun(1,fem,penna,penn,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,perfidia,perfidi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,pertinacia,pertinaci,class:common,ab:mm,sem:[intention,quality],[]).
noun(1,fem,petulantia,petulanti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,philosophia,philosophi,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,piscina,piscin,class:common,ab:loc,sem:[building],[]).
noun(1,fem,plaga,plag,class:common, ab:no, sem:[loc],[]).
noun(1,fem,poena,poen,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,porta,port,class:common, ab:no, sem:[loc],[]).
noun(1,fem,potentia,potenti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,praeda,praed,class:common, ab:no, sem:[thing],[]).
noun(1,fem,praefectura,praefectur,class:common, ab:no, sem:[institution,loc],[]).
noun(1,fem,praesentia,praesenti,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,praetura,praetur,class:common, ab:no, sem:[institution],[]).
noun(1,fem,prora,pror,class:common,ab:loc,sem:[ship],[]).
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
noun(1,fem,reuerentia,reuerenti,class:common,ab:mm,sem:[emotion,quality],[]).
noun(1,fem,ripa,rip,class:common, ab:no, sem:[loc],[]).
noun(1,fem,roma,rom,class:common, ab:no, sem:[city,hum],[nb:sg]). % Roma is hum : subject of dicere ...
noun(1,fem,rosa,ros,class:common, ab:no, sem:[thing],[]).
noun(1,fem,rota,rot,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,ruina,ruin,class:common, ab:mm, sem:[thing,abstract],[]).
noun(1,fem,sagitta,sagitt,class:common, ab:mm, sem:[weapon],[]).
noun(1,fem,sapientia,sapienti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,sardinia,sardini,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,scapha,scaph,class:common,ab:loc,sem:[ship],[]).
noun(1,fem,scena,scen,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,schola,schol,class:common, ab:loc, sem:[loc,institution],[]).
noun(1,fem,scientia,scienti,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,sella,sell,class:common, ab:no, sem:[thing],[]).
noun(1,fem,semita,semit,class:common,ab:loc,sem:[natural_place],[]).
noun(1,fem,sententia,sententi,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,serua,seru,class:common, ab:no, sem:[hum, thing],[]).
noun(1,fem,sicilia,sicili,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,silua,silu,class:common, ab:no, sem:[loc],[]).
noun(1,fem,specula,specul,class:common,ab:loc,sem:[fortification],[]).
noun(1,fem,spina,spin,class:common, ab:no, sem:[thing],[]).
noun(1,fem,statua,statu,class:common, ab:no, sem:[thing],[]).
noun(1,fem,stella,stell,class:common, ab:no, sem:[loc],[]).
noun(1,fem,stultitia,stultiti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,summa,summ,class:common, ab:no, sem:[abstract],[]).
noun(1,fem,superbia,superbi,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,tabella,tabell,class:common, ab:no, sem:[thing],[]).
noun(1,fem,taberna,tabern,class:common, ab:no, sem:[loc],[]).
noun(1,fem,tabula,tabul,class:common, ab:no, sem:[thing],[]).
noun(1,fem,taeda,taed,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,temperantia,temperanti,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,tenebrae,tenebr,class:common, ab:no, sem:[loc],[nb:pl]).
noun(1,fem,terra,terr,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,thessalia,thessali,class:common, ab:no, sem:[country],[nb:sg]).
noun(1,fem,toga,tog,class:common, ab:no, sem:[thing],[]).
noun(1,fem,troia,troi,class:common, ab:no, sem:[city],[nb:sg]).
noun(1,fem,tuba,tub,class:common, ab:mm, sem:[thing],[]).
noun(1,fem,tunica,tunic,class:common, ab:no, sem:[thing],[]).
noun(1,fem,turba,turb,class:common, ab:no, sem:[hum],[]).
noun(1,fem,uacca,uacc,class:common, ab:no, sem:[animal],[]).
noun(1,fem,uehementia,uehementi,class:common,ab:mm,sem:[quality],[]).
noun(1,fem,uena,uen,class:common, ab:no, sem:[thing],[]).
noun(1,fem,uenia,ueni,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,uerecundia,uerecundi,class:common,ab:mm,sem:[fear,quality],[]).
noun(1,fem,uia,ui,class:common, ab:mm, sem:[abstract, loc],[]).
noun(1,fem,uictima,uictim,class:common,ab:mm,sem:[sacrifice],[]).
noun(1,fem,uictoria,uictori,class:common, ab:mm, sem:[quality],[]).
noun(1,fem,uigilia,uigili,class:common, ab:time, sem:[time,abstract],[]).
noun(1,fem,uilla,uill,class:common, ab:loc, sem:[loc],[]).
noun(1,fem,uindicta,uindict,class:common, ab:mm, sem:[abstract],[]).
noun(1,fem,uinea,uine,class:common,ab:loc,sem:[vineyard],[]).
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
noun(1,masc,sodomita,sodomit,class:common, ab:no, sem:[hum],[]).
noun(1,masc,thrasea,thrase,class:proper,ab:no, sem:[male],[nb:sg]).


noun(2,fem,aegyptus,aegypt,class:common, ab:no, sem:[country],[nb:sing]).
noun(2,fem,corinthus,corinth,class:common, ab:loc, sem:[city],[nb:sg]).
noun(2,fem,cupressus,cupress,class:common, ab:no, sem:[vegetal],[]).
noun(2,fem,fagus, fag,class:common, ab:no,  sem:[vegetal],[]).
noun(2,fem,laurus, laur, class:common, ab:no, sem:[vegetal],[]).
noun(2,fem,pinus,pin,class:common, ab:no, sem:[vegetal],[]).
noun(2,fem,ulmus,ulm,class:common, ab:no, sem:[vegetal],[]).

noun(2,masc,aceruus,aceru,class:common, ab:no, sem:[thing],[]).
noun(2,masc,agnus,agn,class:common, ab:no, sem:[animal],[]).
noun(2,masc,alexander,alexandr,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,alumnus, alumn,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,amicus, amic,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,angulus, angul, class:common, ab:no, sem:[loc],[]).
noun(2,masc,animus, anim, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2,masc,annus, ann,class:common, ab:time,  sem:[time, abstract],[]).
noun(2,masc,antonius,antoni,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,ariouistus,ariouist,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,asellus,asell,class:common,ab:no,sem:[pack_animal],[]).
noun(2,masc,asinus,asin,class:common,ab:no,sem:[pack_animal],[]).
noun(2,masc,augustinus,augustin,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,aureus,aure,class:common,ab:mm,sem:[money],[]).
noun(2,masc,auus,au,class:common, ab:no, sem:[male],[]).
noun(2,masc,britannicus,britannic,class:proper,ab:no,sem:[male],[nb:sg]).
noun(2,masc,brutus,brut,class:proper,ab:no,sem:[male],[nb:sg]).
noun(2,masc,caballus,caball,class:common,ab:no,sem:[horse],[]).
noun(2,masc,callistus,callist,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,campus, camp,class:common, ab:no,  sem:[loc],[]).
noun(2,masc,capillus,capill,class:common, ab:no, sem:[thing],[]).
noun(2,masc,captiuus,captiu,class:common, ab:no, sem:[hum],[]).
noun(2,masc,carrus,carr,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,catullus,catull,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,cauus, cau,class:common, ab:loc,  sem:[loc],[]).
noun(2,masc,ceruus,ceru,class:common, ab:no, sem:[animal],[]).
noun(2,masc,chorus,chor,class:common, ab:no, sem:[hum],[]).
noun(2,masc,cibus, cib, class:common, ab:no, sem:[thing],[]).
noun(2,masc,circus,circ,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,classicus,classic,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,claudius,claudi,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,clipeus,clipe,class:common,ab:mm,sem:[shield],[]).
noun(2,masc,cliuus, cliu, class:common, ab:no, sem:[loc],[]).
noun(2,masc,colonus,colon,class:common,ab:no,sem:[hum],[]).
noun(2,masc,coniuratus, coniurat,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,coquus,coqu,class:common,ab:no,sem:[servant],[]).
noun(2,masc,cumulus,cumul,class:common, ab:no, sem:[thing],[]).
noun(2,masc,danaus, dana,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,delphinus,delphin,class:common,ab:no,sem:[fish],[]).
noun(2,masc,denarius,denari,class:common,ab:mm,sem:[money],[]).
noun(2,masc,deus, de,class:common, ab:no,  sem:[divinity],[]).
noun(2,masc,digitus,digit,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,dionysius,dionysi,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,discipulus, discipul,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,dolus, dol, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2,masc,dominus, domin,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,episcopus, episcop,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,equus, equ,class:common, ab:mm,  sem:[animal, hum],[]).
noun(2,masc,fabullus,fabull,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,famulus,famul,class:common,ab:no,sem:[hum],[]).
noun(2,masc,filius, fili,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,fiscus,fisc,class:common,ab:no,sem:[treasure,institution],[]).
noun(2,masc,fluuius,fluui,class:common,ab:loc,sem:[loc],[]).
noun(2,masc,focus,foc,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,fumus,fum,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,fundus,fund,class:common, ab:loc, sem:[loc,agricultural_land],[]).
noun(2,masc,gallus, gall,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,germanus, german,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,gladiolus,gladiol,class:common, ab:mm, sem:[weapon],[]).
noun(2,masc,gladius, gladi, class:common, ab:mm, sem:[thing],[]).
noun(2,masc,globus,glob,class:common, ab:no, sem:[thing,hum],[]).
noun(2,masc,graecus, graec,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,haedus,haed,class:common,ab:no,sem:[goat],[]).
noun(2,masc,hesperus,hesper,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,hircus,hirc,class:common,ab:no,sem:[goat],[]).
noun(2,masc,homerus,homer,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,hortus, hort, class:common, ab:no, sem:[loc],[]).
noun(2,masc,humerus,humer,class:common, ab:no, sem:[thing],[]).
noun(2,masc,humus, hum, class:common, ab:no, sem:[loc],[]).
noun(2,masc,inimicus, inimic,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,iocus,ioc,class:common, ab:mm, sem:[abstract],[]).
noun(2,masc,iuuencus,iuuenc,class:common, ab:no, sem:[animal],[]).
noun(2,masc,laqueus,laque,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,lectus, lect, class:common, ab:no, sem:[loc],[]).
noun(2,masc,legatus, legat,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,libellus, libell, class:common, ab:no, sem:[abstract, thing],[]).
noun(2,masc,libertus,libert,class:common,ab:no,sem:[hum],[]).
noun(2,masc,locus, loc, class:common, ab:loc, sem:[loc, abstract],[]).
noun(2,masc,ludus,lud,class:common, ab:no, sem:[abstract,loc],[]).
noun(2,masc,lupus,lup,class:common, ab:no, sem:[animal],[]).
noun(2,masc,marcus,marc,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,maritus, marit,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,mathematicus, mathematic,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,medicus,medic,class:common, ab:no, sem:[hum],[]).
noun(2,masc,meliboeus,meliboe,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,modus, mod, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2,masc,morbus, morb, class:common, ab:mm, sem:[abstract, thing],[]).
noun(2,masc,mullus,mull,class:common,ab:no,sem:[fish],[]).
noun(2,masc,mulus,mul,class:common,ab:no,sem:[pack_animal],[]).
noun(2,masc,mundus, mund, class:common, ab:no, sem:[loc],[]).
noun(2,masc,murus, mur, class:common, ab:no, sem:[loc],[]).
noun(2,masc,narcissus,narciss,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,nasus, nas,class:common, ab:no,  sem:[thing],[]).
noun(2,masc,natus, nat,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,neruus,neru,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,nidus,nid,class:common,ab:loc,sem:[natural_place],[]).
noun(2,masc,nodus,nod,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,numerus, numer,class:common, ab:no,  sem:[abstract],[]).
noun(2,masc,nummus,numm,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,nuntius, nunti,class:common, ab:mm,  sem:[abstract],[]).     % nuntius meaning message
noun(2,masc,oceanus,ocean,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,oculus, ocul, class:common, ab:no, sem:[abstract, thing],[]).
noun(2,masc,pagus, pag, class:common, ab:no, sem:[loc],[]).
noun(2,masc,patronus, patron,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,peritus,perit,class:common,ab:no,sem:[hum],[]).
noun(2,masc,pessimus, pessim,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,petrus,petr,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,phaselus,phasel,class:common,ab:loc,sem:[ship],[]).
noun(2,masc,pilus,pil,class:common, ab:no, sem:[thing],[]).
noun(2,masc,polus,pol,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,pontus, pont, class:common, ab:no, sem:[loc],[]).
noun(2,masc,populus, popul,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,porcus,porc,class:common, ab:no, sem:[animal],[]).
noun(2,masc,praefectus, praefect,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,proximus, proxim,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,pugnus,pugn,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,puteus,pute,class:common,ab:loc,sem:[building],[]).
noun(2,masc,quintianus,quintian,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,radius,radi,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,ramus,ram,class:common, ab:mm, sem:[thing],[]).
noun(2,masc,remus,rem,class:common,ab:mm,sem:[artefact],[]).
noun(2,masc,reus, re, class:common, ab:no, sem:[hum],[]).
noun(2,masc,riuus, riu, class:common, ab:no, sem:[loc],[]).
noun(2,masc,rogus,rog,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,romanus, roman,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,romulus,romul,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,saccus,sacc,class:common, ab:no, sem:[thing],[]).
noun(2,masc,scopulus,scopul,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,seruus, seru,class:common, ab:no,  sem:[hum, thing],[]).
noun(2,masc,sestertius,sesterti,class:common,ab:mm,sem:[money],[]).
noun(2,masc,silanus,silan,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,socius, soci,class:common, ab:no,  sem:[hum],[]).
noun(2,masc,somnus, somn,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2,masc,stimulus,stimul,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,masc,sulcus,sulc,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,tabellarius,tabellari,class:common,ab:no,sem:[messenger],[]).
noun(2,masc,taurus,taur,class:common, ab:no, sem:[animal],[]).
noun(2,masc,terminus,termin,class:common, ab:no, sem:[loc],[]).
noun(2,masc,thalamus,thalam,class:common,ab:loc,sem:[house],[]).
noun(2,masc,theofilus,theofil,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,thesaurus,thesaur,class:common, ab:no, sem:[thing],[]).
noun(2,masc,titulus,titul,class:common, ab:no, sem:[thing,abstract],[]).
noun(2,masc,tityrus,tityr,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,torquatus,torquat,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,torus,tor,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,tresuir, tresuir,class:common, ab:no,  sem:[male],[]).
noun(2,masc,tribunus,tribun,class:common, ab:no, sem:[hum],[]).
noun(2,masc,triumphus,triumph,class:common, ab:mm, sem:[abstract],[]).
noun(2,masc,triumuir, triumuir,class:common, ab:no,  sem:[male],[]).
noun(2,masc,troianus, troian,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,masc,truncus,trunc,class:common, ab:no, sem:[thing],[]).
noun(2,masc,tumultus,tumult,class:common, ab:mm, sem:[abstract],[]).
noun(2,masc,tumulus,tumul,class:common, ab:loc, sem:[loc],[]).
noun(2,masc,tyrannus,tyrann,class:common,ab:no,sem:[hum],[]).
noun(2,masc,uentus, uent,class:common, ab:mm,  sem:[thing],[]).
noun(2,masc,uespasianus,uespasian,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,uicus,uic,class:common,ab:loc,sem:[loc],[]).
noun(2,masc,uinius,uini,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,uir, uir,class:common, ab:no,  sem:[male],[]).
noun(2,masc,uitellius,uitelli,class:proper,ab:no, sem:[male],[nb:sg]).
noun(2,masc,uitulus,uitul,class:common,ab:no,sem:[ox],[]).
noun(2,masc,umerus,umer,class:common, ab:no, sem:[thing],[]).
noun(2,masc,ursus, urs,class:common, ab:no,  sem:[animal],[]).
noun(2,masc,uulgus, uulg, class:common, ab:no, sem:[hum],[]).


noun(2,neuter,aedificium,aedifici,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,aerarium,aerari,class:common,ab:loc,sem:[treasure,building],[]).
noun(2,neuter,aeternum, aetern,class:common, ab:no,  sem:[abstract, time],[nb:sg]).
noun(2,neuter,aeuum, aeu,class:common, ab:no,  sem:[time,loc],[]).
noun(2,neuter,altaria,altari,class:common, ab:loc, sem:[loc],[nb:pl]). % pluralia tantum
noun(2,neuter,antrum, antr,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,aratrum,aratr,class:common,ab:mm,sem:[artefact],[]).
noun(2,neuter,arbitrium, arbitri,class:common, ab:mm,  sem:[abstract, thing],[]).
noun(2,neuter,argentum, argent,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,arma, arm,class:common, ab:mm,  sem:[weapon],[nb:pl]).  % pluralia tantum
noun(2,neuter,armentum,arment,class:common, ab:no, sem:[animal],[]).
noun(2,neuter,artificium, artifici,class:common, ab:mm,  sem:[abstract, thing],[]).
noun(2,neuter,aruum, aru,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,astrum, astr,class:common, ab:no,  sem:[loc, abstract],[]).
noun(2,neuter,atrium,atri,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,augurium,auguri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,aurum, aur,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,auspicium,auspici,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,auxilium, auxili,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,balneum,balne,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,bellum, bell,class:common, ab:time,  sem:[thing],[]).
noun(2,neuter,beneficium, benefici,class:common, ab:mm,  sem:[abstract, thing],[]).
noun(2,neuter,bonum, bon,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2,neuter,bracchium,bracchi,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,bustum,bust,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,caelum, cael,class:common, ab:loc,  sem:[loc],[]).
noun(2,neuter,carpentum,carpent,class:common,ab:mm,sem:[cart],[]).
noun(2,neuter,castellum, castell,class:common, ab:loc,  sem:[loc],[]).
noun(2,neuter,castra, castr,class:common, ab:loc,  sem:[loc],[nb:pl]).  % pluralia tantum
noun(2,neuter,cingulum,cingul,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,claustrum,claustr,class:common, ab:no, sem:[thing,loc],[]).
noun(2,neuter,cogitatum,cogitat,class:common,ab:mm,sem:[plan,mental_object],[]).
noun(2,neuter,collegium,collegi,class:common, ab:no, sem:[institution,hum],[]).
noun(2,neuter,colloquium,colloqui,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,comitium,comiti,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,commodum,commod,class:common,ab:mm,sem:[abstract],[]).
noun(2,neuter,connubium,connubi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,consilium, consili,class:common, ab:mm,  sem:[abstract,hum],[]).
noun(2,neuter,contagium,contagi,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,conuiuium, conuiui,class:common, ab:mm,  sem:[loc,abstract],[]).
noun(2,neuter,cubiculum,cubicul,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,damnum, damn,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,decretum, decret,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,deliramentum,delirament,class:common,ab:mm,sem:[opinion,speech],[]).
noun(2,neuter,delubrum,delubr,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,desertum, desert,class:common, ab:loc,  sem:[loc],[nb:pl]).
noun(2,neuter,desiderium, desideri,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,detrimentum,detriment,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,diuortium,diuorti,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,documentum, document,class:common, ab:no,  sem:[thing,abstract],[]).
noun(2,neuter,domicilium,domicili,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,donum, don,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,dubium,dubi,class:common,ab:mm,sem:[abstract],[]).
noun(2,neuter,edictum, edict,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,elementum,element,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,essedum,essed,class:common,ab:mm,sem:[chariot],[]).
noun(2,neuter,exemplum, exempl,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,exilium, exili,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,exilium, exili,class:common, ab:no,  sem:[hum],[nb:pl]).
noun(2,neuter,exitium, exiti,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,exitum,exit,class:common,ab:mm,sem:[abstract],[]).
noun(2,neuter,exordium,exordi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,factum, fact,class:common, ab:no,  sem:[abstract],[]).
noun(2,neuter,fanum,fan,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,fastigium,fastigi,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,fatum, fat,class:common, ab:no,  sem:[abstract,divinity],[]).
noun(2,neuter,ferculum,fercul,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,ferrum, ferr,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,flagitium,flagiti,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,folium,foli,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,forum, for,class:common, ab:loc,  sem:[loc],[]).
noun(2,neuter,frenum,fren,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,frumentum, frument,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,furtum,furt,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,gaudium, gaudi,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,gremium, gremi,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,hiberna,hibern,class:common, ab:loc, sem:[loc],[nb:pl]). % pluralia tantum
noun(2,neuter,hordeum,horde,class:common,ab:no,sem:[grain],[nb:sg]).
noun(2,neuter,horreum,horre,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,hospitium,hospiti,class:common, ab:loc, sem:[loc,abstract],[]).
noun(2,neuter,iaculum,iacul,class:common,ab:mm,sem:[projectile],[]).
noun(2,neuter,idolum,idol,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,impedimentum,impediment,class:common,ab:mm,sem:[abstract,thing],[]).
noun(2,neuter,imperium, imperi,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2,neuter,incendium,incendi,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,neuter,incentiuum, incentiu,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,incitamentum, incitament,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,incommodum, incommod,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,indicium,indici,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,infinitum,infinit,class:common, ab:no, sem:[abstract],[nb:sg]).
noun(2,neuter,ingenium, ingeni,class:common, ab:mm,  sem:[quality],[]).
noun(2,neuter,initium, initi,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,institutum,institut,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,instrumentum,instrument,class:common,ab:mm,sem:[thing],[]).
noun(2,neuter,interuallum,interuall,class:common, ab:no, sem:[loc,time],[]).
noun(2,neuter,iudicium, iudici,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,iugum, iug,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,iurgium,iurgi,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,iussum,iuss,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,lamentum,lament,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,latrocinium,latrocini,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,lignum,lign,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,linum,lin,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,lucrum,lucr,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,ludibrium,ludibri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,lugdunum, lugdun,class:common, ab:no,  sem:[city],[nb:sg]). % only sing
noun(2,neuter,lustrum,lustr,class:common, ab:time, sem:[time,abstract],[]).
noun(2,neuter,malum, mal,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,mancipium,mancipi,class:common, ab:no, sem:[hum,thing],[]).
noun(2,neuter,mandatum,mandat,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,matrimonium,matrimoni,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,medium, medi,class:common, ab:no,  sem:[abstract,loc],[]).
noun(2,neuter,membrum, membr,class:common, ab:no,  sem:[thing],[]).
noun(2,neuter,mendacium,mendaci,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,metallum,metall,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,milia, mili,class:common, ab:no,  sem:[top],[nb:pl]).  % pluralia tantum
noun(2,neuter,milium,mili,class:common,ab:no,sem:[grain],[nb:sg]).
noun(2,neuter,ministerium,ministeri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,miraculum,miracul,class:common,ab:mm,sem:[thing,abstract],[]).
noun(2,neuter,momentum,moment,class:common,ab:no,sem:[time],[]).
noun(2,neuter,monstrum,monstr,class:common, ab:no, sem:[thing,abstract],[]).
noun(2,neuter,monumentum,monument,class:common, ab:no, sem:[thing,loc],[]).
noun(2,neuter,municipium,municipi,class:common, ab:loc, sem:[city],[]).
noun(2,neuter,munimentum, muniment,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,naufragium,naufragi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,negotium, negoti,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,nubilum, nubil,class:common, ab:no,  sem:[thing,abstract],[]).
noun(2,neuter,obsequium,obsequi,class:common, ab:mm, sem:[quality],[]).
noun(2,neuter,odium, odi,class:common, ab:mm,  sem:[quality],[]).
noun(2,neuter,officium, offici,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,oppidum, oppid,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,opprobrium,opprobri,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,oraculum,oracul,class:common, ab:mm, sem:[abstract,loc],[]).
noun(2,neuter,ornamentum,ornament,class:common,ab:mm,sem:[thing],[]).
noun(2,neuter,ostium,osti,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,otium, oti,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,ouum,ou,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,pabulum,pabul,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,pactum,pact,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,palatium,palati,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,pallium,palli,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,patrimonium,patrimoni,class:common,ab:no,sem:[inheritance],[]).
noun(2,neuter,patrocinium,patrocini,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,peccatum, peccat,class:common, ab:no,  sem:[abstract],[]).
noun(2,neuter,peculium,peculi,class:common,ab:no,sem:[property],[]).
noun(2,neuter,periculum, pericul,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,pilum,pil,class:common, ab:mm, sem:[weapon],[]).
noun(2,neuter,placitum,placit,class:common,ab:mm,sem:[opinion,mental_object],[]).
noun(2,neuter,plaustrum,plaustr,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,poculum,pocul,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,pomum,pom,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,portentum,portent,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,praeceptum, praecept,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,praedium,praedi,class:common, ab:loc, sem:[agricultural_land],[]).
noun(2,neuter,praemium, praemi,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,praesidium, praesidi,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,praetorium, praetori,class:common, ab:no,  sem:[hum, abstract, loc],[]).
noun(2,neuter,pratum,prat,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,pretium, preti,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,primordia, primordi,class:common, ab:no,  sem:[abstract],[nb:pl]).		 % pluralia tantum
noun(2,neuter,principium, principi,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,probrum, probr,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,prodigium,prodigi,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,proelium, proeli,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,promissum, promiss,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,propositum,proposit,class:common,ab:mm,sem:[intention,plan],[]).
noun(2,neuter,propugnaculum,propugnacul,class:common,ab:loc,sem:[fortification],[]).
noun(2,neuter,punctum,punct,class:common, ab:no, sem:[thing,time],[]).
noun(2,neuter,regnum, regn,class:common, ab:no,  sem:[thing, abstract],[]).
noun(2,neuter,remedium, remedi,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,remigium,remigi,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,responsum,respons,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,rostra, rostr,class:common, ab:no,  sem:[loc],[nb:pl]).  % pluralia tantum
noun(2,neuter,sacramentum, sacrament,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,sacrificium,sacrifici,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,saeculum, saecul,class:common, ab:time,  sem:[time,abstract,loc],[]).
noun(2,neuter,salum,sal,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,saxum, sax,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,scamnum,scamn,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,sceptrum,sceptr,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,scrinium, scrini,class:common, ab:loc,  sem:[loc],[]).
noun(2,neuter,scriptum, script,class:common, ab:mm,  sem:[thing, abstract],[]).     % ALP 196
noun(2,neuter,scutum, scut,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,seminarium,seminari,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,senatusconsultum, senatusconsult,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,sepulcrum, sepulcr,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,seruitium, seruiti,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,signum, sign,class:common, ab:mm,  sem:[thing, abstract],[]).
noun(2,neuter,silentium, silenti,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,simulacrum,simulacr,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,solacium, solaci,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,solium,soli,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,somnium,somni,class:common, ab:no, sem:[abstract],[]).
noun(2,neuter,spatium, spati,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,spectaculum, spectacul,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,speculum, specul,class:common, ab:mm,  sem:[hum, loc],[]). % hum metaphorically cf. Ovid
noun(2,neuter,spiculum,spicul,class:common,ab:mm,sem:[projectile],[]).
noun(2,neuter,spolium,spoli,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,stabulum,stabul,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,stagnum,stagn,class:common,ab:no,sem:[loc],[]).
noun(2,neuter,stipendium,stipendi,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,neuter,stratum,strat,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,studium, studi,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,subsidium, subsidi,class:common, ab:no,  sem:[abstract],[]).
noun(2,neuter,suffragium,suffragi,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,supercilium,supercili,class:common, ab:no, sem:[thing,quality],[]).
noun(2,neuter,supplicium, supplici,class:common, ab:no,  sem:[thing],[]).
noun(2,neuter,tabernaculum,tabernacul,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,taedium,taedi,class:common, ab:mm, sem:[quality],[]).
noun(2,neuter,talentum,talent,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,tectum, tect,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,telum,tel,class:common, ab:mm,  sem:[weapon],[]).
noun(2,neuter,templum, templ,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,tergum, terg,class:common, ab:no,  sem:[loc],[]).
noun(2,neuter,testamentum,testament,class:common,ab:mm,sem:[thing,abstract],[]).
noun(2,neuter,testimonium,testimoni,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,theatrum,theatr,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,tormentum,torment,class:common, ab:mm, sem:[thing,abstract],[]).
noun(2,neuter,tributum,tribut,class:common, ab:mm, sem:[thing],[]).
noun(2,neuter,triclinium,triclini,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,triticum,tritic,class:common,ab:no,sem:[grain],[nb:sg]).
noun(2,neuter,tropaeum,tropae,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,uacuum,uacu,class:common, ab:loc, sem:[loc],[nb:sg]).
noun(2,neuter,uadum,uad,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,uallum,uall,class:common, ab:loc, sem:[loc],[]).
noun(2,neuter,uaticinium,uaticini,class:common,ab:mm,sem:[prophecy],[]).
noun(2,neuter,uelum,uel,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,uenenum,uenen,class:common, ab:mm,  sem:[thing],[]).
noun(2,neuter,uerbum, uerb,class:common, ab:mm,  sem:[abstract],[]).
noun(2,neuter,uestibulum,uestibul,class:common,ab:loc,sem:[loc],[]).
noun(2,neuter,uestigium,uestigi,class:common, ab:no,  sem:[thing],[]).
noun(2,neuter,uestimentum,uestiment,class:common, ab:no,  sem:[thing],[]).
noun(2,neuter,uexillum,uexill,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,uiaticum,uiatic,class:common, ab:no, sem:[thing],[]).
noun(2,neuter,uinculum, uincul,class:common, ab:mm,  sem:[thing,abstract],[]).
noun(2,neuter,uinum, uin,class:common, ab:no,  sem:[thing],[]).
noun(2,neuter,uitium, uiti,class:common, ab:mm,  sem:[quality],[]).
noun(2,neuter,uocabulum,uocabul,class:common, ab:mm, sem:[abstract],[]).
noun(2,neuter,uotum, uot,class:common, ab:mm,  sem:[abstract],[]).

noun(3,fem,actio,action,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,adoptio,adoption,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,adulatio,adulation,um,class:common,ab:mm,sem:[speech,quality],[]).
noun(3,fem,aedes,aed,ium,class:common, ab:no, sem:[loc],[]).
noun(3,fem,aegritudo,aegritudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,aequitas,aequitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,aestas,aestat,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,aetas,aetat,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,alpes,alp,ium,class:common, ab:no, sem:[loc],[nb:pl]). % pluralia tantum
noun(3,fem,ambitio,ambition,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,anxietas,anxietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,apis,ap,ium,class:common,ab:no,sem:[animal],[]).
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
noun(3,fem,calamitas,calamitat,um,class:common, ab:mm,sem:[abstract],[]).
noun(3,fem,caritas,caritat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,carthago,carthagin,um,class:common, ab:loc,  sem:[city, abstract],[nb:sg]).
noun(3,fem,cautes,caut,ium,class:common,ab:loc,sem:[natural_place],[]).
noun(3,fem,celebritas,celebritat,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,ceres,cerer,um,class:proper,ab:no, sem:[divinity],[nb:sg]).
noun(3,fem,ceruix,ceruic,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,ciuitas,ciuitat,um,class:common, ab:no, sem:[hum,loc],[]).
noun(3,fem,clades,clad,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,classis,class,ium,class:common, ab:no, sem:[thing,abstract],[]).
noun(3,fem,cogitatio,cogitation,um,class:common,ab:mm,sem:[mental_object,plan],[]).
noun(3,fem,cognitio,cognition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,cohors,cohort,ium,class:common, ab:no, sem:[hum],[]).
noun(3,fem,commiseratio,commiseration,um,class:common,ab:mm,sem:[speech,emotion],[]).
noun(3,fem,comparatio,comparation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,concessio,concession,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,condicio,condicion,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,confessio,confession,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,coniuratio,coniuration,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,consolatio,consolation,um,class:common,ab:mm,sem:[speech,abstract],[]).
noun(3,fem,constitutio,constitution,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,consuetudo,consuetudin,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,contemplatio,contemplation,um,class:common,ab:mm,sem:[mental_object,knowledge],[]).
noun(3,fem,contentio,contention,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,contio,contion,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,cornix,cornic,um,class:common,ab:no,sem:[bird],[]).
noun(3,fem,coturnix,coturnic,um,class:common,ab:no,sem:[bird],[]).
noun(3,fem,crudelitas,crudelitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,cupiditas,cupiditat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,cupido,cupidin,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,deditio,dedition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,defectio,defection,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,defensio,defension,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,definitio,definition,um,class:common,ab:mm,sem:[knowledge,speech],[]).
noun(3,fem,delectatio,delectation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,deliberatio,deliberation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,demonstratio,demonstration,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,desperatio,desperation,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,difficultas,difficultat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,dignatio,dignation,um,class:common,ab:mm,sem:[opinion,quality],[]).
noun(3,fem,dignitas,dignitat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dimicatio,dimication,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,discessio,discession,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dissensio,dissension,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dissimulatio,dissimulation,um,class:common,ab:mm,sem:[plan,quality],[]).
noun(3,fem,diuersitas,diuersitat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dominatio,domination,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,donatio,donation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,dos,dot,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,dubitatio,dubitation,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,ebrietas,ebrietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,eruptio,eruption,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,excusatio,excusation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,exercitatio,exercitation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,exhortatio,exhortation,um,class:common,ab:mm,sem:[speech,order],[]).
noun(3,fem,expectatio,expectation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,expugnatio,expugnation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,factio,faction,um,class:common, ab:no, sem:[hum,institution],[]).
noun(3,fem,facultas,facultat,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,falsitas,falsitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,falx,falc,ium,class:common,ab:mm,sem:[weapon],[]).
noun(3,fem,fames,fam,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,fauces,fauc,ium,class:common, ab:loc, sem:[loc,thing],[nb:pl]). % pluralia tantum
noun(3,fem,fax,fac,um,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,felicitas,felicitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,feritas,feritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,festinatio,festination,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,fidelitas,fidelitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,firmitas,firmitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,formido,formidin,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,fortitudo,fortitudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,fraus,fraud,ium,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,frons,front,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,gens,gent,ium,class:common, ab:no, sem:[hum],[]).
noun(3,fem,grauitas,grauitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,hereditas,hereditat,um,class:common, ab:mm, sem:[abstract,thing],[]).
noun(3,fem,hiems,hiem,um,class:common, ab:time, sem:[abstract,time],[]).
noun(3,fem,hirundo,hirundin,um,class:common,ab:no,sem:[bird],[]).
noun(3,fem,honestas,honestat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,humanitas,humanitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,humilitas,humilitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,illuminatio,illumination,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,imago,imagin,um,class:common, ab:no, sem:[thing,quality],[]).
noun(3,fem,imitatio,imitation,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,immolatio,immolation,um,class:common,ab:mm,sem:[sacrifice],[]).
noun(3,fem,immortalitas,immortalitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,impietas,impietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,inclinatio,inclination,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,indignatio,indignation,um,class:common,ab:mm,sem:[anger,emotion],[]).
noun(3,fem,indignitas,indignitat,um,class:common, ab:mm,sem:[quality],[]).
noun(3,fem,infirmitas,infirmitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,iniquitas,iniquitat,um,class:common,ab:mm,sem:[quality],[]).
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
noun(3,fem,leuitas,leuitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,lex,leg,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,libatio,libation,um,class:common,ab:mm,sem:[sacrifice],[]).
noun(3,fem,liberalitas,liberalitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,libertas,libertat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,libido,libidin,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,longitudo,longitudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,lux,luc,um,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,magnanimitas,magnanimitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,magnitudo,magnitudin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,maiestas,maiestat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,mansuetudo,mansuetudin,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,mater,matr,um,class:common, ab:no, sem:[hum],[]).
noun(3,fem,meditatio,meditation,um,class:common,ab:mm,sem:[mental_object,plan],[]).
noun(3,fem,mens,ment,ium,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,mentio,mention,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,merces,merced,um,class:common, ab:mm, sem:[thing],[]).
noun(3,fem,merx,merc,ium,class:common,ab:no,sem:[goods],[]).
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
noun(3,fem,nix,niu,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,nobilitas,nobilitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,nouitas,nouitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,nox,noct,um,class:common, ab:time, sem:[abstract, time],[]).
noun(3,fem,nubes,nub,ium,class:common, ab:no, sem:[thing],[]).
noun(3,fem,nux,nuc,um,class:common, ab:no, sem:[thing],[]).
noun(3,fem,obliuio,obliuion,um,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,obsecratio,obsecration,um,class:common,ab:mm,sem:[prayer],[]).
noun(3,fem,obsidio,obsidion,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,occasio,occasion,um,class:common, ab:mm, sem:[abstract,time],[]).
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
noun(3,fem,perturbatio,perturbation,um,class:common,ab:mm,sem:[emotion,mental_object],[]).
noun(3,fem,pestis,pest,ium,class:common, ab:no, sem:[abstract,thing],[]).
noun(3,fem,petitio,petition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,pietas,pietat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,plebs,pleb,um,class:common, ab:no, sem:[hum,abstract],[nb:sg]).
noun(3,fem,portio,portion,um,class:common, ab:no, sem:[abstract,thing,hum],[]).
noun(3,fem,possessio,possession,um,class:common, ab:no, sem:[thing,loc],[]).
noun(3,fem,posteritas,posteritat,um,class:common,ab:no,sem:[hum,abstract],[]).
noun(3,fem,potestas,potestat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,praedictio,praediction,um,class:common,ab:mm,sem:[prophecy],[]).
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
noun(3,fem,renuntiatio,renuntiation,um,class:common,ab:mm,sem:[report],[]).
noun(3,fem,reprehensio,reprehension,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,requies,requiet,um,class:common, ab:mm, sem:[abstract],[nb:sg]).
noun(3,fem,rupes,rup,ium,class:common, ab:loc, sem:[loc],[]).
noun(3,fem,salus,salut,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,sanctitas,sanctitat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,securis,secur,ium,class:common,ab:mm,sem:[weapon],[]).
noun(3,fem,sedes,sed,um,class:common, ab:no, sem:[loc, abstract],[]).
noun(3,fem,seditio,sedition,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,seges,seget,um,class:common,ab:loc,sem:[crop,field],[]).
noun(3,fem,senectus,senectut,um,class:common, ab:time, sem:[time,abstract],[nb:sg]).
noun(3,fem,seruitus,seruitut,um,class:common, ab:no, sem:[abstract],[nb:sg]).
noun(3,fem,seueritas,seueritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,significatio,signification,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,similitudo,similitudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,simulatio,simulation,um,class:common,ab:mm,sem:[plan,quality],[]).
noun(3,fem,societas,societat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,solitudo,solitudin,um,class:common, ab:loc, sem:[loc,abstract],[]).
noun(3,fem,sollemnitas,sollemnitat,um,class:common, ab:no, sem:[quality],[]).
noun(3,fem,soror,soror,um,class:common, ab:no, sem:[female],[]).
noun(3,fem,sors,sort,ium,class:common, ab:no, sem:[abstract],[]).
noun(3,fem,statio,station,um,class:common, ab:loc, sem:[loc,abstract],[]).
noun(3,fem,supplicatio,supplication,um,class:common,ab:mm,sem:[prayer,ritual],[]).
noun(3,fem,suspicio,suspicion,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,fem,tellus,tellur,um,class:common, ab:no, sem:[loc],[]).
noun(3,fem,temeritas,temeritat,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,tempestas,tempestat,um,class:common, ab:no, sem:[loc, quality],[]).
noun(3,fem,trabs,trab,ium,class:common,ab:mm,sem:[artefact],[]).
noun(3,fem,tranquillitas,tranquillitat,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,trepidatio,trepidation,um,class:common, ab:mm, sem:[quality],[]).
noun(3,fem,triremis,trirem,ium,class:common,ab:loc,sem:[warship],[]).
noun(3,fem,turpitudo,turpitudin,um,class:common,ab:mm,sem:[quality],[]).
noun(3,fem,turris,turr,ium,class:common, ab:loc, sem:[loc],[]).
noun(3,fem,ualetudo,ualetudin,um,class:common,ab:mm,sem:[quality],[]).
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


noun(3,masc,accipiter,accipitr,um,class:common,ab:no,sem:[bird,predator],[]).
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
noun(3,masc,aries,ariet,um,class:common,ab:no,sem:[sheep,weapon],[]).
noun(3,masc,artifex,artific,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,auctor,auctor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,augur,augur,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,bos,bou,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,caesar,caesar,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,calor,calor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,canis,can,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,carcer,carcer,um,class:common, ab:loc, sem:[loc],[]).
noun(3,masc,cardo,cardin,um,class:common, ab:no, sem:[thing],[]).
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
noun(3,masc,fur,fur,um,class:common,ab:no,sem:[hum],[]).
noun(3,masc,furor,furor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,fustis,fust,ium,class:common,ab:mm,sem:[weapon],[]).
noun(3,masc,genitor,genitor,um,class:common, ab:no, sem:[male],[]).
noun(3,masc,gladiator,gladiator,um,class:common, ab:no, sem:[hum],[]).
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
noun(3,masc,liberator,liberator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,lictor,lictor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,liquor,liquor,um,class:common,ab:no,sem:[thing],[]).
noun(3,masc,macro,macron,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,maecenas,maecenat,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,maeror,maeror,um,class:common,ab:mm,sem:[grief,emotion],[]).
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
noun(3,masc,panis,pan,um,class:common,ab:no, sem:[thing],[]).
noun(3,masc,paries,pariet,um,class:common,ab:no, sem:[thing],[]).
noun(3,masc,pastor,pastor,um,class:common,ab:no,sem:[hum],[]).
noun(3,masc,pater,patr,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,pauor,pauor,um,class:common,ab:mm,sem:[abstract],[]).
noun(3,masc,pedes,pedit,um,class:common,ab:no, sem:[hum],[]).
noun(3,masc,penates,penat,ium,class:common,ab:no, sem:[divinity],[nb:pl]). % pluralia tantum
noun(3,masc,pes,ped,um,class:common, ab:no, sem:[thing, abstract],[]).
noun(3,masc,piscis,pisc,ium,class:common, ab:no, sem:[thing],[]).   
noun(3,masc,pons,pont,ium,class:common,ab:loc,sem:[building],[]).
noun(3,masc,pontifex,pontific,class:common, ab:no, sem:[hum],[]).  
noun(3,masc,possessor,possessor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,praedo,praedon,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,praetor,praetor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,princeps,princip,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,proconsul,proconsul,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,pudor,pudor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,puluis,puluer,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,quaestor,quaestor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,raptor,raptor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,rector,rector,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,rex,reg,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,rigor,rigor,um,class:common,ab:mm,sem:[quality],[]).
noun(3,masc,rubor,rubor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,rumor,rumor,um,class:common, ab:mm, sem:[abstract,thing],[]).
noun(3,masc,sacerdos,sacerdot,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,saltator,saltator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,sanguis,sanguin,um,class:common, ab:no, sem:[thing],[]).                                 
noun(3,masc,scriptor,scriptor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,senator,senator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,senex,sen,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,senior,senior,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,sermo,sermon,um,class:common, ab:mm, sem:[thing, abstract],[]).
noun(3,masc,silex,silic,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,sol,sol,um,class:common, ab:no, sem:[thing, abstract],[nb:sg]).
noun(3,masc,spectator,spectator,um,class:common, ab:mm, sem:[hum],[]).
noun(3,masc,splendor,splendor,um,class:common,ab:mm,sem:[quality],[]).
noun(3,masc,squalor,squalor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,stupor,stupor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,sudor,sudor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,tacfarinas,tacfarinat,um,class:proper,ab:no, sem:[male],[nb:sg]).
noun(3,masc,terror,terror,um,class:common,ab:mm,sem:[abstract],[]).
noun(3,masc,testis,test,ium,class:common, ab:no, sem:[hum],[]).
noun(3,masc,thorax,thorac,um,class:common,ab:mm,sem:[armour],[]).
noun(3,masc,timor,timor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,masc,torpor,torpor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,torrens,torrent,ium,class:common,ab:loc,sem:[river],[]).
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
noun(3,masc,ueruex,ueruec,um,class:common,ab:no,sem:[sheep],[]).
noun(3,masc,uiator,uiator,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,uictor,uictor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,uigil,uigil,um,class:common, ab:no, sem:[hum],[nb:pl]).
noun(3,masc,uigor,uigor,um,class:common, ab:mm, sem:[quality],[]).
noun(3,masc,uindex,uindic,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,ultor,ultor,um,class:common, ab:no, sem:[hum],[]).
noun(3,masc,unguis,ungu,ium,class:common, ab:mm, sem:[thing],[]).
noun(3,masc,uolucris,uolucr,um,class:common, ab:no, sem:[thing],[]).
noun(3,masc,uultur,uultur,um,class:common,ab:no,sem:[bird,predator],[]).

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
noun(3,neuter,crus,crur,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,decus,decor,um,class:common, ab:no, sem:[quality],[]).
noun(3,neuter,dedecus,dedecor,um,class:common, ab:mm, sem:[quality,thing],[]).
noun(3,neuter,discrimen,discrimin,um,class:common, ab:no, sem:[abstract],[]).
noun(3,neuter,ebur,ebor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,examen,examin,um,class:common,ab:no,sem:[thing,abstract],[]).
noun(3,neuter,facinus,facinor,um,class:common, ab:no, sem:[abstract],[]).
noun(3,neuter,far,farr,um,class:common,ab:no,sem:[grain],[nb:sg]).
noun(3,neuter,femur,femor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,flumen,flumin,um,class:common, ab:loc, sem:[loc],[]).
noun(3,neuter,foedus,foeder,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,foramen,foramin,um,class:common, ab:loc, sem:[loc],[]).
noun(3,neuter,frigus,frigor,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,fulgur,fulgur,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,fulmen,fulmin,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,funus,funer,um,class:common, ab:no, sem:[thing,abstract],[]).
noun(3,neuter,genus,gener,um,class:common, ab:no, sem:[abstract],[]).
noun(3,neuter,germen,germin,um,class:common,ab:no,sem:[thing],[]).
noun(3,neuter,gramen,gramin,um,class:common, ab:loc, sem:[loc,vegetal],[]).
noun(3,neuter,iecur,iecor,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,iter,itiner,um,class:common, ab:no, sem:[abstract, loc],[]).
noun(3,neuter,ius,iur,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,lac,lact,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,latus,later,um,class:common, ab:loc, sem:[loc],[]).
noun(3,neuter,limen,limin,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,litus,litor,um,class:common, ab:no, sem:[loc],[]).
noun(3,neuter,lumen,lumin,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,mare,mar,um,class:common, ab:no, sem:[loc],[nb:sg]).
noun(3,neuter,marmor,marmor,um,class:common, ab:mm, sem:[thing],[]).
noun(3,neuter,mel,mell,um,class:common, ab:no, sem:[thing],[]).
noun(3,neuter,moenia,moeni,um,class:common, ab:no, sem:[loc],[nb:pl]).
noun(3,neuter,munus,muner,um,class:common, ab:no, sem:[abstract,thing],[]).
noun(3,neuter,murmur,murmur,um,class:common, ab:mm, sem:[abstract],[]).
noun(3,neuter,naualia,naual,ium,class:common,ab:loc,sem:[shipyard],[nb:pl]).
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
noun(3,neuter,tribunal,tribunal,ium,class:common, ab:loc, sem:[thing, loc],[]).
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
noun(3,or([masc,fem]),comes,comit,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),coniunx,coniug,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),exul,exul,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),heres,hered,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),interpres,interpret,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),municeps,municip,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),parens,parent,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),satelles,satellit,um,class:common, ab:no, sem:[hum],[]).
noun(3,or([masc,fem]),serpens,serpent,ium,class:common, ab:no, sem:[animal],[]).

noun(4,fem,acus,ac,class:common, ab:mm, sem:[thing],[]).
noun(4,fem,anus,an,class:common, ab:no, sem:[female],[]).
noun(4,fem,idus,id,class:common, ab:time, sem:[time],[nb:pl]). % pluralia tantum
noun(4,fem,manus,man,class:common, ab:mm, sem:[thing],[]).
noun(4,fem,nurus,nur,class:common, ab:no, sem:[female],[]).
noun(4,fem,porticus,portic,class:common, ab:loc, sem:[loc],[]).
noun(4,fem,quercus,querc,class:common, ab:no, sem:[vegetal],[]).
noun(4,fem,socrus,socr,class:common, ab:no, sem:[female],[]).
noun(4,fem,tribus,trib,class:common, ab:no, sem:[hum],[]).

noun(4,masc,aditus,adit,class:common, ab:loc, sem:[loc,abstract],[]).
noun(4,masc,aduentus,aduent,class:common, ab:time, sem:[abstract,time],[]).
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
noun(4,masc,iussus,iuss,class:common,ab:mm,sem:[order],[nb:sg]).
noun(4,masc,lacus,lac,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,luctus,luct,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,magistratus,magistrat,class:common, ab:no, sem:[hum,institution],[]).
noun(4,masc,meatus,meat,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,metus,met,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,monitus,monit,class:common,ab:mm,sem:[order,message],[]).
noun(4,masc,motus,mot,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,nexus,nex,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,nutus,nut,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,occasus,occas,class:common, ab:time, sem:[time,loc],[]).
noun(4,masc,ortus,ort,class:common, ab:time, sem:[time,abstract],[]).
noun(4,masc,passus,pass,class:common, ab:no, sem:[thing],[]).
noun(4,masc,peditatus,peditat,class:common, ab:mm, sem:[hum],[]).
noun(4,masc,planctus,planct,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,portus,port,class:common,ab:loc,sem:[loc],[]).
noun(4,masc,principatus,principat,class:common, ab:no, sem:[institution,abstract],[]).
noun(4,masc,progressus,progress,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,quaestus,quaest,class:common, ab:no, sem:[abstract],[]).
noun(4,masc,reditus,redit,class:common, ab:time, sem:[abstract],[]).
noun(4,masc,risus,ris,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,saltus,salt,class:common, ab:loc, sem:[loc],[]).
noun(4,masc,senatus,senat,class:common, ab:no, sem:[hum,institution],[]).
noun(4,masc,sensus,sens,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,sexus,sex,class:common, ab:no, sem:[abstract],[]).
noun(4,masc,sinus,sin,class:common, ab:mm, sem:[loc, abstract],[]).
noun(4,masc,sonitus,sonit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,spiritus,spirit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,status,stat,class:common,ab:mm,sem:[abstract],[]).
noun(4,masc,strepitus,strepit,class:common, ab:mm, sem:[abstract],[]).
noun(4,masc,successus,success,class:common, ab:mm, sem:[abstract],[]).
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
noun(4,neuter,ueru,uer,class:common,ab:mm,sem:[weapon],[]).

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
noun(er2,masc,minister, ministr,class:common, ab:no,  sem:[hum],[]).
noun(er2,masc,puer,puer,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,signifer,signifer,class:common, ab:no, sem:[hum],[]).
noun(er2,masc,socer,socer,class:common,ab:no,sem:[hum],[]).
noun(er2,masc,uesper,uesper,class:common,ab:no,sem:[time],[]).







%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% GENERATION
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%



% An awful amount of morphological generation is involved here.
% It should be realised that while a parser is being developped, tested and debugged,
% it is far better to have an EXACT account of the information associated with each morphological variant
% and to be able to modify at will the information carried by each variant.

% The vocabulary file (called 'wordforms'),
% once sorted, gives us a very simple way of inspecting that information
% for any wordform the parser works with.

% Overgeneration is a ***sin***, comparable to allowing the grammar to parse ungrammatical strings,
% leads to spurious ambiguities and increases the cost of the parsing procedure.

% A morphological analyser is better left aside until the parsing procedures 
% are felt to be accurate and robust.
% That time is, I'm afraid, not around the corner.

% Sorting the vocfile is achieved by a call to a unix-like 'sort' procedure :
% e.g. 'sort wordforms > alplex.pl'
% alplex, being a Prolog file, can then be examined by Prolog calls 
% as well as inspected as the text file it is by any textual inspector program.


% pattern:

% lex(Textual_form,Record_Box_in_db,Feature_List)

%
% macro expansion
%

% These are the procedures responsible for wordform generation


% repeat-fail loop through the fail in the macroprocedures

mkthem :-
 repeat,
 macro_verb,            % 'standard' verbs
 macro_dep,		% deponent verbs
 macro_aux,             % auxiliaries
 macro_imp,             % impersonal verbs
 macro_adj_1,		% bonus
 macro_adj_1a,          % unus    (unius,uni...)
 macro_adj_2,		% fortis
 macro_adj_2a,		% ingens
 macro_adj_b2,          % uetus  
 macro_adj_all,         % comparatives and superlatives
 macro_noun_1,		% regina
 macro_noun_2_masc,		% dominus
 macro_noun_2_masc_er,          % ager, puer
 macro_noun_2_fem,      % fagus 
 macro_noun_2_n,	% templum
 macro_noun_3_mf,	% miles
 macro_noun_3_n,	% nomen
 macro_noun_4_mf,	% exercitus
 macro_noun_5.		% res
 

%

% five verb types
%

% standard (std)
%

% amo, amas, amat
verb_endings(1, o,as,at,amus,atis,ant, are,                % indicative present macro+adj+2/ infinitive present
                em,es,et,emus,etis,ent,                    % subjunctive present
                er,eris,etur,emur,emini,entur,             % subjunctive present passive
                a,ate,                                     % imperative active
                ato,ato,atote,anto,			   % imperative future 2nd and 3rd person, sg and pl
                abam,abas,abat,abamus,abatis,abant,        % imperfect indicative
                abar,abaris,abatur,abamur,abamini,abantur, % imperfect indicative passive
                abo,abis,abit,abimus,abitis,abunt,         % future indicative
                abor,aberis,abitur,abimur,abimini,abuntur, % future indicative passive
                arem,ares,aret,aremus,aretis,arent,        % subj imperfect active
                arer,areris,aretur,aremur,aremini,arentur, % subjunctive imperfect passive
                i, isti, it, imus, istis, erunt,ere,       % perfect indicative
                isse,and,ans,ant,                          % perfect infinitive / gerund root / present participle nom / pr part root
                or,aris,atur,amur,amini,antur,ari,         % present indicative passive
                eram, eras,erat,eramus,eratis,erant,       % pluperfect indicative
                ero,eris,erit,erimus,eritis,erint,         % future perfect indicative
                erim,eris,erit,erimus,eritis,erint,        % future perfect subjunctive
                issem,isses,isset,issemus,issetis,issent). % pluperfect subjunctive

% habeo, habes, habet
verb_endings(2, o,s,t,mus,tis,nt, re,
                am,as,at,amus,atis,ant,
                ar,aris,atur,amur,amini,antur,
                '',te,
                to,to,tote,nto,
                bam,bas,bat,bamus,batis,bant,
                bar,baris,batur,bamur,bamini,bantur,
                bo,bis,bit,bimus,bitis,bunt,
                bor,beris,bitur,bimur,bimini,buntur,
                rem,res,ret,remus,retis,rent,
                rer,reris,retur,remur,remini,rentur,
                i, isti, it, imus, istis, erunt,ere,
                isse,nd,ns,nt,
                or,ris,tur,mur,mini,ntur,ri,
                eram, eras,erat,eramus,eratis,erant,
                ero,eris,erit,erimus,eritis,erint,
                erim,eris,erit,erimus,eritis,erint,
                issem,isses,isset,issemus,issetis,issent).

% mitto, mittis, mittit
verb_endings(3, o, is, it, imus, itis, unt, ere,
                am,as,at,amus,atis,ant,
                ar,aris,atur,amur,amini,antur,
                e,ite,
                ito,ito,itote,unto,
                ebam,ebas,ebat,ebamus,ebatis,ebant,
                ebar,ebaris,ebatur,ebamur,ebamini,ebantur,
                am,es,et,emus,etis,ent,
                ar,eris,etur,emur,emini,entur,
                erem,eres,eret,eremus,eretis,erent,
                erer,ereris,eretur,eremur,eremini,erentur,
                i, isti, it, imus,istis, erunt,ere,
                isse,end,ens,ent,
                or,eris,itur,imur,imini,untur,i,
                eram, eras,erat,eramus,eratis,erant,
                ero,eris,erit,erimus,eritis,erint,
                erim,eris,erit,erimus,eritis,erint,
                issem,isses,isset,issemus,issetis,issent).

% insanio, insanis, insanit
verb_endings(4, o,s,t,mus,tis,unt,re,
                am,as,at,amus,atis,ant,
                 ar,aris,atur,amur,amini,antur,
                '',te,
                 to,to,tote,unto,
                ebam,ebas,ebat,ebamus,ebatis,ebant,
                ebar,ebaris,ebatur,ebamur,ebamini,ebantur,
                am,es,et,emus,etis,ent,
                ar,eris,etur,emur,emini,entur,
                rem,res,ret,remus,retis,rent,
                rer,reris,retur,remur,remini,rentur,
                i,isti,it,imus,istis,erunt,ere,
                isse,end,ens,ent,
                or,ris,tur,mur,mini,untur,ri,
                eram, eras,erat,eramus,eratis,erant,
                ero,eris,erit,erimus,eritis,erint,
                erim,eris,erit,erimus,eritis,erint,
                issem,isses,isset,issemus,issetis,issent).

% capio, capis, capit
verb_endings(5, io,is,it,imus,itis,iunt,ere,
                iam,ias,iat,iamus,iatis,iant,
                iar,iaris,iatur,iamur,iamini,iantur,
                e,ite,
                ito,ito,itote,iunto,
                iebam,iebas,iebat,iebamus,iebatis,iebant,
                iebar,iebaris,iebatur,iebamur,iebamini,iebantur,
                iam,ies,iet,iemus,ietis,ient,
                iar,ieris,ietur,iemur,iemini,ientur,
                erem,eres,eret,eremus,eretis,erent,
                erer,ereris,eretur,eremur,eremini,erentur,
                i,isti,it,imus,istis,erunt,ere,
                isse,iend,iens,ient,
                ior,eris,itur,imur,imini,iuntur,i,
                eram, eras,erat,eramus,eratis,erant,
                ero,eris,erit,erimus,eritis,erint,
                erim,eris,erit,erimus,eritis,erint,
                issem,isses,isset,issemus,issetis,issent).

% deponent (dep)
%

% hortor
verb_endings_d(1, or,aris,atur,amur,amini,antur,                  % present indicative
                  er,eris,etur,emur,emini,entur,                  % present subjunctive
                  abar,abaris,abatur,abamur,abamini,abantur,      % imperfect indicative
                  abor,aberis,abitur,abimur,abimini,abuntur,      % future indicative
                  arer,areris,aretur,aremur,aremini,arentur,      % subjunctive imperfect
                  ari,and,ans,ant,                                % infinitive / gerund root / present part nom / pr part root
                  are,amini).					  % imperative

% uereor
verb_endings_d(2, or,ris,tur,mur,mini,ntur,
                  ar,aris,atur,amur,amini,antur,
                  bar,baris,batur,bamur,bamini,bantur,
                  bor,beris,bitur,bimur,bimini,buntur,
                  rer,reris,retur,remur,remini,rentur,
                  ri,nd,ns,nt,
                  re,mini).

% sequor
verb_endings_d(3, or,eris,itur,imur,imini,untur,
                  ar,aris,atur,amur,amini,antur,
                  ebar,ebaris,ebatur,ebamur,ebamini,ebantur,
                  ar,eris,etur,emur,emini,entur,
                  erer,ereris,eretur,eremur,eremini,erentur,
                  i,end,ens,ent,
                  ere,imini).

% largior
verb_endings_d(4, or,ris,tur,mur,mini,untur,
                  ar,aris,atur,amur,amini,antur,
                  ebar,ebaris,ebatur,ebamur,ebamini,ebantur,
                  ar,eris,etur,emur,emini,entur,
                  rer,reris,retur,remur,remini,rentur,
                  ri,end,ens,ent,
                  re,mini).

% patior
verb_endings_d(5,ior,eris,itur,imur,imini,iuntur,
                 iar,iaris,iatur,iamur,iamini,iantur,
                 iebar,iebaris,iebatur,iebamur,iebamini,iebantur,
                 iar,ieris,ietur,iemur,iemini,ientur,
                 erer,ereris,eretur,eremur,eremini,erentur,
                 i,iend,iens,ient,
                 ere,imini).

% auxiliaries and impersonal
%

% most of their conjugated forms are entered as such in the verb entry fed to lex

% fui, fuisti, fuit, etc
verb_endings(aux,
             i,isti,it,imus,istis,erunt,ere,      % perfect indicative
             isse,				  % perfect infinitive
             eram, eras,erat,eramus,eratis,erant,       % pluperfect indicative
             ero,eris,erit,erimus,eritis,erint,         % future perfect indicative
             erim,eris,erit,erimus,eritis,erint,        % future perfect subjunctive
             issem,isses,isset,issemus,issetis,issent). % pluperfect subjunctive

% decuit, decuisse, etc.
verb_endings(imp,
             it,isse,erat,erit,isset). % impersonal verbs

%
% MACROS
%

macro_verb :-

verb([v(Lex,Conj,RootPr,RootPft,RootSup)],Class,std),

verb_endings(Conj,
               Pr1sg,Pr2sg,Pr3sg,Pr1pl,Pr2pl,Pr3pl,
               PrInf,
               Pr1sgsubj,Pr2sgsubj,Pr3sgsubj,Pr1plsubj,Pr2plsubj,Pr3plsubj,
               PPr1sgsubj,PPr2sgsubj,PPr3sgsubj,PPr1plsubj,PPr2plsubj,PPr3plsubj,
               Imp2sg,Imp2pl,
               Imp2sgfut,Imp3sgfut,Imp2plfut,Imp3plfut,
               Pr1sgimpft,Pr2sgimpft,Pr3sgimpft,Pr1plimpft,Pr2plimpft,Pr3plimpft,
               PPr1sgimpft,PPr2sgimpft,PPr3sgimpft,PPr1plimpft,PPr2plimpft,PPr3plimpft,
               Pr1sgfut,Pr2sgfut,Pr3sgfut,Pr1plfut,Pr2plfut,Pr3plfut,
               PPr1sgfut,PPr2sgfut,PPr3sgfut,PPr1plfut,PPr2plfut,PPr3plfut,
               Pr1sgimpfts,Pr2sgimpfts,Pr3sgimpfts,Pr1plimpfts,Pr2plimpfts,Pr3plimpfts,
               Pr1sgimpftsp,Pr2sgimpftsp,Pr3sgimpftsp,Pr1plimpftsp,Pr2plimpftsp,Pr3plimpftsp,
               Pft1sg,Pft2sg,Pft3sg,Pft1pl,Pft2pl,Pft3pl,Pft3plbis,
               PftInf,Ger,PrParts,PrPart,
               Prp1sg,Prp2sg,Prp3sg,Prp1pl,Prp2pl,Prp3pl,
               PrPInf,
               PluPft1sg,PluPft2sg,PluPft3sg,PluPft1pl,PluPft2pl,PluPft3pl,
               FPft1sg,FPft2sg,FPft3sg,FPft1pl,FPft2pl,FPft3pl,
               Pft1sgs,Pft2sgs,Pft3sgs,Pft1pls,Pft2pls,Pft3pls,
               PluPft1sgs,PluPft2sgs,PluPft3sgs,PluPft1pls,PluPft2pls,PluPft3pls),


% first declension adj endings used for past participles and gerundives

declension_endings(adj,1,[_,Acmsg,Genmsg,Datmsg,Ablmsg,
                  Nfsg,Acfsg,Genfsg,Datfsg,Ablfsg,
                  Nnsg,Acnsg,Gennsg,Datnsg,Ablnsg,
                  Nmpl,Acmpl,Genmpl,Datmpl,Ablmpl,
                  Nfpl,Acfpl,Genfpl,Datfpl,Ablfpl,
                  Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),

% for present participles

declension_endings(partpr,[Accmfsg2,Geng3sg2,Datg3sg2,Abl1g3sg2,Abl2g3sg2,
                           Nommfpl2,Accmfpl2,Nomnpl2,Accnpl2,
                           Geng3pl2, Datg3pl2,Ablg3pl2]),


ifthen(RootPr \= xxx,                                        % the verb does have the required root
							     % we use xxx throughout to indicate absence of a root

% present participles

(atom_concat(RootPr,PrParts,PrPartB),  % am+ans -> amans, etc
atom_concat(RootPr,PrPart,PrPartA),  % am+ant- -> amant-, etc

% PrPartB (amans, etc) : Nominative masc fem neuter sg + acc neuter sg

atom_concat(PrPartA,Accmfsg2,PrPAccmfsg),      % acc masc fem sg
atom_concat(PrPartA,Geng3sg2,PrPGeng3sg),    % gen 3 genders sg
atom_concat(PrPartA,Datg3sg2,PrPDatg3sg),    % dat 3 genders sg
atom_concat(PrPartA,Abl1g3sg2,PrPAbl1g3sg),     % i-abl 3 genders sg
atom_concat(PrPartA,Abl2g3sg2,PrPAbl2g3sg),           % e-abl 3 genders sg

atom_concat(PrPartA,Nommfpl2,PrPNommfpl),
atom_concat(PrPartA,Accmfpl2,PrPAccmfpl),
atom_concat(PrPartA,Nomnpl2,PrPNomnpl),
atom_concat(PrPartA,Accnpl2,PrPAccnpl),
atom_concat(PrPartA,Geng3pl2,PrPGeng3pl),
atom_concat(PrPartA,Datg3pl2,PrPDatg3pl),
atom_concat(PrPartA,Ablg3pl2,PrPAblg3pl),

% indicative present active

atom_concat(RootPr,Pr1sg,V1sg),
atom_concat(RootPr,Pr2sg,V2sg),
atom_concat(RootPr,Pr3sg,V3sg),
atom_concat(RootPr,Pr1pl,V1pl),
atom_concat(RootPr,Pr2pl,V2pl),
atom_concat(RootPr,Pr3pl,V3pl),

% infinitive present active

atom_concat(RootPr,PrInf,Inf),

% subjunctive present active

atom_concat(RootPr,Pr1sgsubj,V1sgsubj),
atom_concat(RootPr,Pr2sgsubj,V2sgsubj),
atom_concat(RootPr,Pr3sgsubj,V3sgsubj),
atom_concat(RootPr,Pr1plsubj,V1plsubj),
atom_concat(RootPr,Pr2plsubj,V2plsubj),
atom_concat(RootPr,Pr3plsubj,V3plsubj),

% indicative imperfect active

atom_concat(RootPr,Pr1sgimpft,V1sgimpft),
atom_concat(RootPr,Pr2sgimpft,V2sgimpft),
atom_concat(RootPr,Pr3sgimpft,V3sgimpft),
atom_concat(RootPr,Pr1plimpft,V1plimpft),
atom_concat(RootPr,Pr2plimpft,V2plimpft),
atom_concat(RootPr,Pr3plimpft,V3plimpft),

% subjunctive imperfect active

atom_concat(RootPr,Pr1sgimpfts,V1sgimpfts),
atom_concat(RootPr,Pr2sgimpfts,V2sgimpfts),
atom_concat(RootPr,Pr3sgimpfts,V3sgimpfts),
atom_concat(RootPr,Pr1plimpfts,V1plimpfts),
atom_concat(RootPr,Pr2plimpfts,V2plimpfts),
atom_concat(RootPr,Pr3plimpfts,V3plimpfts),

% indicative futur active

atom_concat(RootPr,Pr1sgfut,V1sgfut),
atom_concat(RootPr,Pr2sgfut,V2sgfut),
atom_concat(RootPr,Pr3sgfut,V3sgfut),
atom_concat(RootPr,Pr1plfut,V1plfut),
atom_concat(RootPr,Pr2plfut,V2plfut),
atom_concat(RootPr,Pr3plfut,V3plfut),

% imperative present active

atom_concat(RootPr,Imp2sg,V2sgimp),
atom_concat(RootPr,Imp2pl,V2plimp),

% imperative future

atom_concat(RootPr,Imp2sgfut,V2sgimpfut),
atom_concat(RootPr,Imp2plfut,V2plimpfut),
atom_concat(RootPr,Imp3sgfut,V3sgimpfut),
atom_concat(RootPr,Imp3plfut,V3plimpfut),

% gerunds

atom_concat(RootPr,Ger,Gerbase),
atom_concat(Gerbase,um,Gerundum),
atom_concat(Gerbase,i,Gerundum_gen),
atom_concat(Gerbase,o,Gerundum_abl),

% third person impersonal or passive : monetur, insanitur, etc.
%

atom_concat(RootPr,Prp3sg,V3Psg),			% insanitur
atom_concat(RootPr,PPr3sgsubj,PV3sgsubj),		% insaniatur
atom_concat(RootPr,PPr3sgimpft,PV3sgimpft),		% insaniebatur
atom_concat(RootPr,PPr3sgfut,PV3sgfut))),                 % insanietur


% infinitive present passive
%

atom_concat(RootPr,PrPInf,PInf),        % amari true passive but also impersonal : pugnari (coeptum est)



ifthen(RootPft \= xxx,   				% we do have a 'perfect' root
							% remember that xxx is used when the corresponding root is missing 
							% or shouldn't be used - study the case of coepi

% perfect active

(atom_concat(RootPft,Pft1sg,V1sgpft),
atom_concat(RootPft,Pft2sg,V2sgpft),
atom_concat(RootPft,Pft3sg,V3sgpft),
atom_concat(RootPft,Pft1pl,V1plpft),
atom_concat(RootPft,Pft2pl,V2plpft),
atom_concat(RootPft,Pft3pl,V3plpft),
atom_concat(RootPft,Pft3plbis,V3plpftbis),

atom_concat(RootPft,PftInf,Infp),

% indicative pluperfect active

atom_concat(RootPft,PluPft1sg,PluV1sgpft),
atom_concat(RootPft,PluPft2sg,PluV2sgpft),
atom_concat(RootPft,PluPft3sg,PluV3sgpft),
atom_concat(RootPft,PluPft1pl,PluV1plpft),
atom_concat(RootPft,PluPft2pl,PluV2plpft),
atom_concat(RootPft,PluPft3pl,PluV3plpft),

% future perfect active

atom_concat(RootPft,FPft1sg,FV1sgpft),
atom_concat(RootPft,FPft2sg,FV2sgpft),
atom_concat(RootPft,FPft3sg,FV3sgpft),
atom_concat(RootPft,FPft1pl,FV1plpft),
atom_concat(RootPft,FPft2pl,FV2plpft),
atom_concat(RootPft,FPft3pl,FV3plpft),

% subjunctive perfect active

atom_concat(RootPft,Pft1sgs,V1sgpfts),
atom_concat(RootPft,Pft2sgs,V2sgpfts),
atom_concat(RootPft,Pft3sgs,V3sgpfts),
atom_concat(RootPft,Pft1pls,V1plpfts),
atom_concat(RootPft,Pft2pls,V2plpfts),
atom_concat(RootPft,Pft3pls,V3plpfts),

% subjunctive pluperfect active

atom_concat(RootPft,PluPft1sgs,PluV1sgpfts),
atom_concat(RootPft,PluPft2sgs,PluV2sgpfts),
atom_concat(RootPft,PluPft3sgs,PluV3sgpfts),
atom_concat(RootPft,PluPft1pls,PluV1plpfts),
atom_concat(RootPft,PluPft2pls,PluV2plpfts),
atom_concat(RootPft,PluPft3pls,PluV3plpfts)  )),

ifthen(RootSup \= xxx,					% we have a supine
(atom_concat(RootSup,um,Supin),
 atom_concat(RootSup,ur,PartFut),

% future participle

atom_concat(PartFut,us,PFFNmsg),
atom_concat(PartFut,Acmsg,PFFAcmsg),
atom_concat(PartFut,Genmsg,PFFGenmsg),
atom_concat(PartFut,Datmsg,PFFDatmsg),
atom_concat(PartFut,Ablmsg,PFFAblmsg),
atom_concat(PartFut,Nfsg,PFFNfsg),
atom_concat(PartFut,Acfsg,PFFAcfsg),
atom_concat(PartFut,Genfsg,PFFGenfsg),
atom_concat(PartFut,Datfsg,PFFDatfsg),
atom_concat(PartFut,Ablfsg,PFFAblfsg),
atom_concat(PartFut,Nnsg,PFFNnsg),
atom_concat(PartFut,Acnsg,PFFAcnsg),
atom_concat(PartFut,Gennsg,PFFGennsg),
atom_concat(PartFut,Datnsg,PFFDatnsg),
atom_concat(PartFut,Ablnsg,PFFAblnsg),
atom_concat(PartFut,Nmpl,PFFNmpl),
atom_concat(PartFut,Acmpl,PFFAcmpl),
atom_concat(PartFut,Genmpl,PFFGenmpl),
atom_concat(PartFut,Datmpl,PFFDatmpl),
atom_concat(PartFut,Ablmpl,PFFAblmpl),
atom_concat(PartFut,Nfpl,PFFNfpl),
atom_concat(PartFut,Acfpl,PFFAcfpl),
atom_concat(PartFut,Genfpl,PFFGenfpl),
atom_concat(PartFut,Datfpl,PFFDatfpl),
atom_concat(PartFut,Ablfpl,PFFAblfpl),
atom_concat(PartFut,Nnpl,PFFNnpl),
atom_concat(PartFut,Acnpl,PFFAcnpl),
atom_concat(PartFut,Gennpl,PFFGennpl),
atom_concat(PartFut,Datnpl,PFFDatnpl),
atom_concat(PartFut,Ablnpl,PFFAblnpl) )),

%
ifthen( (Class=tr_cod;Class=tr_cod_coi;Class=tr_cod_cplt;
         Class=tr_cod_prep_cplt;Class=tr_inf),
                                          % transitive verbs, the only ones to sport gerundives
					% not to be included : tr_cod_dat (studere)

% GERUNDIVES
                                          % listing of transitive classes to be revised regularly !!!!!!
% THEN-CLAUSE
(  ifthen(RootPr \= xxx,
(atom_concat(Gerbase,us,FNmsg),
atom_concat(Gerbase,Acmsg,FAcmsg),
atom_concat(Gerbase,Genmsg,FGenmsg),
atom_concat(Gerbase,Datmsg,FDatmsg),
atom_concat(Gerbase,Ablmsg,FAblmsg),
atom_concat(Gerbase,Nfsg,FNfsg),
atom_concat(Gerbase,Acfsg,FAcfsg),
atom_concat(Gerbase,Genfsg,FGenfsg),
atom_concat(Gerbase,Datfsg,FDatfsg),
atom_concat(Gerbase,Ablfsg,FAblfsg),
atom_concat(Gerbase,Nnsg,FNnsg),
atom_concat(Gerbase,Acnsg,FAcnsg),
atom_concat(Gerbase,Gennsg,FGennsg),
atom_concat(Gerbase,Datnsg,FDatnsg),
atom_concat(Gerbase,Ablnsg,FAblnsg),
atom_concat(Gerbase,Nmpl,FNmpl),
atom_concat(Gerbase,Acmpl,FAcmpl),
atom_concat(Gerbase,Genmpl,FGenmpl),
atom_concat(Gerbase,Datmpl,FDatmpl),
atom_concat(Gerbase,Ablmpl,FAblmpl),
atom_concat(Gerbase,Nfpl,FNfpl),
atom_concat(Gerbase,Acfpl,FAcfpl),
atom_concat(Gerbase,Genfpl,FGenfpl),
atom_concat(Gerbase,Datfpl,FDatfpl),
atom_concat(Gerbase,Ablfpl,FAblfpl),
atom_concat(Gerbase,Nnpl,FNnpl),
atom_concat(Gerbase,Acnpl,FAcnpl),
atom_concat(Gerbase,Gennpl,FGennpl),
atom_concat(Gerbase,Datnpl,FDatnpl),
atom_concat(Gerbase,Ablnpl,FAblnpl),

% SING

% nominative masc sing
asserta(lex(FNmsg,gdiv,[pos:gdiv,txt:FNmsg ,case:nom, gender:masc, number:sing,lex:Lex,
            class:Class,type:gdiv,kind:std,mood:gerund,person:3])),

% accusative masc sing
asserta(lex(FAcmsg,gdiv,[pos:gdiv,txt:FAcmsg , case:acc, gender:masc, number:sing,lex:Lex,
            class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% genitive masc sing
asserta(lex(FGenmsg,gdiv,[pos:gdiv,txt:FGenmsg , case:gen, gender:masc, number:sing,lex:Lex,
           class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% dative masc sing
asserta(lex(FDatmsg,gdiv,[pos:gdiv,txt:FDatmsg , case:dat, gender:masc, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% ablative masc sing
asserta(lex(FAblmsg,gdiv,[pos:gdiv,txt:FAblmsg , case:abl, gender:masc, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),

% nominative fem sing
asserta(lex(FNfsg,gdiv,[pos:gdiv,txt:FNfsg , case:nom, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% accusative fem sing
asserta(lex(FAcfsg,gdiv,[pos:gdiv,txt:FAcfsg , case:acc, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% genitive fem sing
asserta(lex(FGenfsg,gdiv,[pos:gdiv,txt:FGenfsg , case:gen, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% dative fem sing
asserta(lex(FDatfsg,gdiv,[pos:gdiv,txt:FDatfsg , case:dat, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% ablative fem sing
asserta(lex(FAblfsg,gdiv,[pos:gdiv,txt:FAblfsg , case:abl, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),

% nominative n sing
asserta(lex(FNnsg,gdiv,[pos:gdiv,txt:FNnsg , case:nom, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% accusative n sing
asserta(lex(FAcnsg,gdiv,[pos:gdiv,txt:FAcnsg , case:acc, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% genitive n sing
asserta(lex(FGennsg,gdiv,[pos:gdiv,txt:FGennsg , case:gen, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% dative n sing
asserta(lex(FDatnsg,gdiv,[pos:gdiv,txt:FDatnsg , case:dat, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% ablative n sing
asserta(lex(FAblnsg,gdiv,[pos:gdiv,txt:FAblnsg , case:abl, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),

% PLURAL

% nominative masc pl
asserta(lex(FNmpl,gdiv,[pos:gdiv,txt:FNmpl , case:nom, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% accusative masc pl
asserta(lex(FAcmpl,gdiv,[pos:gdiv,txt:FAcmpl , case:acc, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% genitive masc pl
asserta(lex(FGenmpl,gdiv,[pos:gdiv,txt:FGenmpl , case:gen, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% dative masc pl
asserta(lex(FDatmpl,gdiv,[pos:gdiv,txt:FDatmpl , case:dat, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% ablative masc pl
asserta(lex(FAblmpl,gdiv,[pos:gdiv,txt:FAblmpl , case:abl, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),

% nominative fem pl
asserta(lex(FNfpl,gdiv,[pos:gdiv,txt:FNfpl , case:nom, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% accusative fem pl
asserta(lex(FAcfpl,gdiv,[pos:gdiv,txt:FAcfpl , case:acc, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% genitive fem pl
asserta(lex(FGenfpl,gdiv,[pos:gdiv,txt:FGenfpl , case:gen, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% dative fem pl
asserta(lex(FDatfpl,gdiv,[pos:gdiv,txt:FDatfpl , case:dat, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% ablative fem pl
asserta(lex(FAblfpl,gdiv,[pos:gdiv,txt:FAblfpl , case:abl, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),

% nominative n pl
asserta(lex(FNnpl,gdiv,[pos:gdiv,txt:FNnpl , case:nom, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% accusative n pl
asserta(lex(FAcnpl,gdiv,[pos:gdiv,txt:FAcnpl , case:acc, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% genitive n pl
asserta(lex(FGennpl,gdiv,[pos:gdiv,txt:FGennpl , case:gen, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% dative n pl
asserta(lex(FDatnpl,gdiv,[pos:gdiv,txt:FDatnpl , case:dat, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),
% ablative n pl
asserta(lex(FAblnpl,gdiv,[pos:gdiv,txt:FAblnpl , case:abl, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:std,mood:gerund,person:3])),


% indicative present passive
%
atom_concat(RootPr,Prp1sg,V1Psg),
atom_concat(RootPr,Prp2sg,V2Psg),

% third person : see above (also necessary for intransitives on account of impersonal voice)

atom_concat(RootPr,Prp1pl,V1Ppl),
atom_concat(RootPr,Prp2pl,V2Ppl),
atom_concat(RootPr,Prp3pl,V3Ppl),

% indicative present passive voice
%

% third person singular present tense
asserta(lex(V3Psg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:V3Psg ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl present tense
asserta(lex(V3Ppl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:V3Ppl ,tense:present,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular present tense
asserta(lex(V1Psg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:V1Psg ,tense:present,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular present tense
asserta(lex(V2Psg,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:V2Psg ,tense:present,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural present tense
asserta(lex(V1Ppl,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:V1Ppl ,tense:present,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural present tense
asserta(lex(V2Ppl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:V2Ppl ,tense:present,kind:std,mood:indicative,
                   number:pl,person:2])),


% subjunctive present passive

atom_concat(RootPr,PPr1sgsubj,PV1sgsubj),
atom_concat(RootPr,PPr2sgsubj,PV2sgsubj),

% third person : see above - also necessary for intransitives because of impersonal voice

atom_concat(RootPr,PPr1plsubj,PV1plsubj),
atom_concat(RootPr,PPr2plsubj,PV2plsubj),
atom_concat(RootPr,PPr3plsubj,PV3plsubj),

% subjunctive present passive
%

% third person singular present tense subj pass
asserta(lex(PV3sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV3sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3])),

% third person pl present tense subj pass
asserta(lex(PV3plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV3plsubj ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular present tense subj pass
asserta(lex(PV1sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV1sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:1])),

% second person singular present tense subj pass
asserta(lex(PV2sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV2sgsubj ,tense:present,kind:std,mood:subjunctive,
                   number:sing,person:2])),

% first person plural present tense subj pass
asserta(lex(PV1plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV1plsubj ,tense:present,kind:std,mood:subjunctive,
                  number:pl,person:1])),

% second person plural present tense subj pass
asserta(lex(PV2plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV2plsubj ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:2])),




% subjunctive imperfect passive

atom_concat(RootPr,Pr1sgimpftsp,V1sgimpftsp),
atom_concat(RootPr,Pr2sgimpftsp,V2sgimpftsp),
atom_concat(RootPr,Pr3sgimpftsp,V3sgimpftsp),
atom_concat(RootPr,Pr1plimpftsp,V1plimpftsp),
atom_concat(RootPr,Pr2plimpftsp,V2plimpftsp),
atom_concat(RootPr,Pr3plimpftsp,V3plimpftsp),

% indicative imperfect passive

atom_concat(RootPr,PPr1sgimpft,PV1sgimpft),
atom_concat(RootPr,PPr2sgimpft,PV2sgimpft),

% third person sg see above - necessary for impersonal

atom_concat(RootPr,PPr1plimpft,PV1plimpft),
atom_concat(RootPr,PPr2plimpft,PV2plimpft),
atom_concat(RootPr,PPr3plimpft,PV3plimpft),


% indicative imperfect passive voice
%


% third person singular  impft
asserta(lex(PV3sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV3sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl impft
asserta(lex(PV3plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV3plimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular impft
asserta(lex(PV1sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV1sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular  impft
asserta(lex(PV2sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV2sgimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural  impft
asserta(lex(PV1plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV1plimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural impft
asserta(lex(PV2plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV2plimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:2])),


% subjunctive imperfect passive
%

% third person singular  impft
asserta(lex(V3sgimpftsp,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:V3sgimpftsp ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3])),

% third person pl impft
asserta(lex(V3plimpftsp,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:V3plimpftsp ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular impft
asserta(lex(V1sgimpftsp,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:V1sgimpftsp ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1])),

% second person singular  impft
asserta(lex(V2sgimpftsp,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:V2sgimpftsp ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2])),

% first person plural  impft
asserta(lex(V1plimpftsp,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:V1plimpftsp ,tense:imperfect,kind:std,mood:subjunctive,
                  number:pl,person:1])),

% second person plural impft
asserta(lex(V2plimpftsp,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:V2plimpftsp ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:2])),

% indicative futur passive

atom_concat(RootPr,PPr1sgfut,PV1sgfut),
atom_concat(RootPr,PPr2sgfut,PV2sgfut),

% third person - see above

atom_concat(RootPr,PPr1plfut,PV1plfut),
atom_concat(RootPr,PPr2plfut,PV2plfut),
atom_concat(RootPr,PPr3plfut,PV3plfut),

% infinitive present passive
asserta(lex(PInf,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:pass,txt:PInf ,tense:present,kind:std,mood:infinitive,
                   number:Nb,person:P])),


% indicative future passive
%

% third person singular  fut pass
asserta(lex(PV3sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV3sgfut ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl fut pass
asserta(lex(PV3plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV3plfut ,tense:future,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular fut pass
asserta(lex(PV1sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV1sgfut ,tense:future,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular  fut pass
asserta(lex(PV2sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV2sgfut ,tense:future,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural  fut pass
asserta(lex(PV1plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:pass,txt:PV1plfut ,tense:future,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural fut pass
asserta(lex(PV2plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:pass,txt:PV2plfut ,tense:future,kind:std,mood:indicative,
                   number:pl,person:2])) )),

% PAST PARTICIPLES
%
ifthen(RootSup \= xxx,

(atom_concat(RootSup,us,PPFNmsg),
atom_concat(RootSup,Acmsg,PPFAcmsg),
atom_concat(RootSup,Genmsg,PPFGenmsg),
atom_concat(RootSup,Datmsg,PPFDatmsg),
atom_concat(RootSup,Ablmsg,PPFAblmsg),
atom_concat(RootSup,Nfsg,PPFNfsg),
atom_concat(RootSup,Acfsg,PPFAcfsg),
atom_concat(RootSup,Genfsg,PPFGenfsg),
atom_concat(RootSup,Datfsg,PPFDatfsg),
atom_concat(RootSup,Ablfsg,PPFAblfsg),
atom_concat(RootSup,Nnsg,PPFNnsg),
atom_concat(RootSup,Acnsg,PPFAcnsg),
atom_concat(RootSup,Gennsg,PPFGennsg),
atom_concat(RootSup,Datnsg,PPFDatnsg),
atom_concat(RootSup,Ablnsg,PPFAblnsg),
atom_concat(RootSup,Nmpl,PPFNmpl),
atom_concat(RootSup,Acmpl,PPFAcmpl),
atom_concat(RootSup,Genmpl,PPFGenmpl),
atom_concat(RootSup,Datmpl,PPFDatmpl),
atom_concat(RootSup,Ablmpl,PPFAblmpl),
atom_concat(RootSup,Nfpl,PPFNfpl),
atom_concat(RootSup,Acfpl,PPFAcfpl),
atom_concat(RootSup,Genfpl,PPFGenfpl),
atom_concat(RootSup,Datfpl,PPFDatfpl),
atom_concat(RootSup,Ablfpl,PPFAblfpl),
atom_concat(RootSup,Nnpl,PPFNnpl),
atom_concat(RootSup,Acnpl,PPFAcnpl),
atom_concat(RootSup,Gennpl,PPFGennpl),
atom_concat(RootSup,Datnpl,PPFDatnpl),
atom_concat(RootSup,Ablnpl,PPFAblnpl),

% SING

% nominative masc sing
asserta(lex(PPFNmsg,p_p,[pos:p_p,txt:PPFNmsg ,case:nom, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_p,kind:std,mood:participle,person:3])),

% accusative masc sing
asserta(lex(PPFAcmsg,p_p,[pos:p_p,txt:PPFAcmsg , case:acc, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_p,kind:std,mood:participle,person:3])),
% genitive masc sing
asserta(lex(PPFGenmsg,p_p,[pos:p_p,txt:PPFGenmsg , case:gen, gender:masc, number:sing,lex:Lex,
           class:Class,type:p_p,kind:std,mood:participle,person:3])),
% dative masc sing
asserta(lex(PPFDatmsg,p_p,[pos:p_p,txt:PPFDatmsg , case:dat, gender:masc, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% ablative masc sing
asserta(lex(PPFAblmsg,p_p,[pos:p_p,txt:PPFAblmsg , case:abl, gender:masc, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),

% nominative fem sing
asserta(lex(PPFNfsg,p_p,[pos:p_p,txt:PPFNfsg , case:nom, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% accusative fem sing
asserta(lex(PPFAcfsg,p_p,[pos:p_p,txt:PPFAcfsg , case:acc, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% genitive fem sing
asserta(lex(PPFGenfsg,p_p,[pos:p_p,txt:PPFGenfsg , case:gen, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% dative fem sing
asserta(lex(PPFDatfsg,p_p,[pos:p_p,txt:PPFDatfsg , case:dat, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% ablative fem sing
asserta(lex(PPFAblfsg,p_p,[pos:p_p,txt:PPFAblfsg , case:abl, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),


% nominative n sing
asserta(lex(PPFNnsg,p_p,[pos:p_p,txt:PPFNnsg , case:nom, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% accusative n sing
asserta(lex(PPFAcnsg,p_p,[pos:p_p,txt:PPFAcnsg , case:acc, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% genitive n sing
asserta(lex(PPFGennsg,p_p,[pos:p_p,txt:PPFGennsg , case:gen, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% dative n sing
asserta(lex(PPFDatnsg,p_p,[pos:p_p,txt:PPFDatnsg , case:dat, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% ablative n sing
asserta(lex(PPFAblnsg,p_p,[pos:p_p,txt:PPFAblnsg , case:abl, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),

% PLURAL


% Dat/Abl plural (-is): preserves [hum] for masc/fem vs [thing] for neuter (6 -> 2 clauses)

asserta(lex(PPFDatmpl,p_p,[pos:p_p,txt:PPFDatmpl, case:or([dat,abl]), gender:or([masc,fem]), number:pl, lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
asserta(lex(PPFDatnpl,p_p,[pos:p_p,txt:PPFDatnpl, case:or([dat,abl]), gender:neuter, number:pl, lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),


% nominative masc pl
asserta(lex(PPFNmpl,p_p,[pos:p_p,txt:PPFNmpl , case:nom, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% accusative masc pl
asserta(lex(PPFAcmpl,p_p,[pos:p_p,txt:PPFAcmpl , case:acc, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% genitive masc pl
asserta(lex(PPFGenmpl,p_p,[pos:p_p,txt:PPFGenmpl , case:gen, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),

/*
% dative masc pl
asserta(lex(PPFDatmpl,p_p,[pos:p_p,txt:PPFDatmpl , case:dat, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% ablative masc pl
asserta(lex(PPFAblmpl,p_p,[pos:p_p,txt:PPFAblmpl , case:abl, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
*/

% nominative fem pl
asserta(lex(PPFNfpl,p_p,[pos:p_p,txt:PPFNfpl , case:nom, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% accusative fem pl
asserta(lex(PPFAcfpl,p_p,[pos:p_p,txt:PPFAcfpl , case:acc, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% genitive fem pl
asserta(lex(PPFGenfpl,p_p,[pos:p_p,txt:PPFGenfpl , case:gen, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
/*
% dative fem pl
asserta(lex(PPFDatfpl,p_p,[pos:p_p,txt:PPFDatfpl , case:dat, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% ablative fem pl
asserta(lex(PPFAblfpl,p_p,[pos:p_p,txt:PPFAblfpl , case:abl, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
*/


% nominative n pl
asserta(lex(PPFNnpl,p_p,[pos:p_p,txt:PPFNnpl , case:nom, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% accusative n pl
asserta(lex(PPFAcnpl,p_p,[pos:p_p,txt:PPFAcnpl , case:acc, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% genitive n pl
asserta(lex(PPFGennpl,p_p,[pos:p_p,txt:PPFGennpl , case:gen, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3]))
		
%	,
/*
% dative n pl
asserta(lex(PPFDatnpl,p_p,[pos:p_p,txt:PPFDatnpl , case:dat, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3])),
% ablative n pl
asserta(lex(PPFAblnpl,p_p,[pos:p_p,txt:PPFAblnpl , case:abl, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_p,kind:std,mood:participle,person:3]))
		
*/		
		 ))

 )), % END THEN-CLAUSE

% END OF TREATMENT OF TRANSITIVE VERBS ALONE

%

ifthen(RootPr \= xxx,


% third person impersonal
%

% third person singular present tense
(asserta(lex(V3Psg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:impersonal,txt:V3Psg ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person singular present tense subj
asserta(lex(PV3sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:impersonal,txt:PV3sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3])),

% third person singular future tense
asserta(lex(PV3sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:impersonal,txt:PV3sgfut ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3])),


% third person singular imperfect
asserta(lex(PV3sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:impersonal,txt:PV3sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3])),

% present infinitive impersonal (also intrans : pugnari (coeptum est)

% asserta(lex(PInf,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
 %                voice:impersonal,txt:PInf ,tense:present,kind:std,mood:infinitive,
 %                   number:Nb,person:P])),

% must be revised - leads to spurious analyses (cogita minui studia amicorum in eos quos ... / quos ends up as separate object of minui


atom_concat(Gerbase,um,Gerundum),         % amandum
atom_concat(Gerbase,i,Gerundum_gen),      % amandi
atom_concat(Gerbase,o,Gerundum_abl),      % amando

% gerund -UM
asserta(lex(Gerundum,v,[pos:v,class:Class,type:gerund,lex:Lex,
                  txt:Gerundum, kind:std,mood:gerund,
                  person:3,case:acc])),

% genitive gerund -I
asserta(lex(Gerundum_gen,v,[pos:v,class:Class,type:gerund,lex:Lex,
                  txt:Gerundum_gen ,kind:std,mood:gerund,
                  person:3,case:gen])),
% dative abl -O
asserta(lex(Gerundum_abl,v,[pos:v,class:Class,type:gerund,lex:Lex,
                  txt:Gerundum_abl ,kind:std,mood:gerund,
                  person:3,case:abl])),


% indicative present tense active
%

% third person singular present tense
asserta(lex(V3sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sg ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl present tense
asserta(lex(V3pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3pl ,tense:present,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular present tense
asserta(lex(V1sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sg ,tense:present,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular present tense
asserta(lex(V2sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sg ,tense:present,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural present tense
asserta(lex(V1pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1pl ,tense:present,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural present tense
asserta(lex(V2pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2pl ,tense:present,kind:std,mood:indicative,
                   number:pl,person:2])),

% subjunctive present active
%

% third person singular present tense subj
asserta(lex(V3sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3])),

% third person pl present tense subj
asserta(lex(V3plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plsubj ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular present tense subj
asserta(lex(V1sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:1])),

% second person singular present tense subj
asserta(lex(V2sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgsubj ,tense:present,kind:std,mood:subjunctive,
                   number:sing,person:2])),

% first person plural present tense subj
asserta(lex(V1plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plsubj ,tense:present,kind:std,mood:subjunctive,
                  number:pl,person:1])),

% second person plural present tense subj
asserta(lex(V2plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plsubj ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:2])),

% indicative imperfect active
%

% third person singular  impft
asserta(lex(V3sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl impft
asserta(lex(V3plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular impft
asserta(lex(V1sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular  impft
asserta(lex(V2sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural  impft
asserta(lex(V1plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural impft
asserta(lex(V2plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:2])),


% subjunctive imperfect active
%

% third person singular  impft
asserta(lex(V3sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3])),

% third person pl impft
asserta(lex(V3plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular impft
asserta(lex(V1sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1])),

% second person singular  impft
asserta(lex(V2sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2])),

% first person plural  impft
asserta(lex(V1plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                  number:pl,person:1])),

% second person plural impft
asserta(lex(V2plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:2])),




% indicative future active
%

% third person singular  fut
asserta(lex(V3sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgfut ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl fut
asserta(lex(V3plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plfut ,tense:future,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular fut
asserta(lex(V1sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgfut ,tense:future,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular  fut
asserta(lex(V2sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgfut ,tense:future,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural  fut
asserta(lex(V1plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plfut ,tense:future,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural fut
asserta(lex(V2plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plfut ,tense:future,kind:std,mood:indicative,
                   number:pl,person:2])),


% imperative present active
%

% second person singular present tense imp
asserta(lex(V2sgimp,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimp ,tense:present,kind:std,mood:imperative,
                   number:sing,person:2])),

% second person plural present tense imp
asserta(lex(V2plimp,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimp ,tense:present,kind:std,mood:imperative,
                   number:pl,person:2])),

% imperative future
%

% second person singular future tense imp
asserta(lex(V2sgimpfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpfut ,tense:future,kind:std,mood:imperative,
                   number:sing,person:2])),

% second person plural future tense imp
asserta(lex(V2plimpfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimpfut ,tense:future,kind:std,mood:imperative,
                   number:pl,person:2])),


% third person singular future tense imp
asserta(lex(V3sgimpfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3sgimpfut ,tense:future,kind:std,mood:imperative,
                   number:sing,person:3])),

% third person plural future tense imp
asserta(lex(V3plimpfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plimpfut ,tense:future,kind:std,mood:imperative,
                   number:pl,person:3])),


% Present Participles
%

% SING

% nominative masc fem neuter sing
asserta(lex(PrPartB,p_pr,[pos:p_pr,txt:PrPartB ,case:nom, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_pr,kind:std,mood:participle,person:3])),
asserta(lex(PrPartB,p_pr,[pos:p_pr,txt:PrPartB ,case:nom, gender:fem, number:sing,lex:Lex,
            class:Class,type:p_pr,kind:std,mood:participle,person:3])),
asserta(lex(PrPartB,p_pr,[pos:p_pr,txt:PrPartB ,case:nom, gender:neuter, number:sing,lex:Lex,
            class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% accusative neuter sg
asserta(lex(PrPartB,p_pr,[pos:p_pr,txt:PrPartB ,case:acc, gender:neuter, number:sing,lex:Lex,
            class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% accusative masc fem sing
asserta(lex(PrPAccmfsg,p_pr,[pos:p_pr,txt:PrPAccmfsg , case:acc, gender:or([masc,fem]), number:sing,lex:Lex,
            class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% genitive g3 sg
asserta(lex(PrPGeng3sg,p_pr,[pos:p_pr,txt:PrPGeng3sg, case:gen, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% dative g3 sg
asserta(lex(PrPDatg3sg,p_pr,[pos:p_pr,txt:PrPDatg3sg, case:dat, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% ablative g3 sg ending in -i
asserta(lex(PrPAbl1g3sg,p_pr,[pos:p_pr,txt:PrPAbl1g3sg, case:abl, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3,typeabl:i])),
% ablative g3 sg ending in -e
asserta(lex(PrPAbl2g3sg,p_pr,[pos:p_pr,txt:PrPAbl2g3sg, case:abl, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3,typeabl:e])),

% PLURAL

% nominative masc fem pl
asserta(lex(PrPNommfpl,p_pr,[pos:p_pr,txt:PrPNommfpl, case:nom, gender:masc, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
asserta(lex(PrPNommfpl,p_pr,[pos:p_pr,txt:PrPNommfpl, case:nom, gender:fem, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% accusative masc fem pl
asserta(lex(PrPAccmfpl,p_pr,[pos:p_pr,txt:PrPAccmfpl, case:acc, gender:or([masc,fem]), number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% nominative neuter pl
asserta(lex(PrPNomnpl,p_pr,[pos:p_pr,txt:PrPNomnpl, case:nom, gender:neuter, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% accusative neuter pl
asserta(lex(PrPAccnpl,p_pr,[pos:p_pr,txt:PrPAccnpl, case:acc, gender:neuter, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% genitive g3 pl
asserta(lex(PrPGeng3pl,p_pr,[pos:p_pr,txt:PrPGeng3pl, case:gen, gender:_, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% dative g3 pl
asserta(lex(PrPDatg3pl,p_pr,[pos:p_pr,txt:PrPDatg3pl, case:dat, gender:_, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),
% ablative g3 pl
asserta(lex(PrPAblg3pl,p_pr,[pos:p_pr,txt:PrPAblg3pl, case:abl, gender:_, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:std,mood:participle,person:3])),

% infinitive present active
%

% present infinitive active
asserta(lex(Inf,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:act,txt:Inf ,tense:present,kind:std,mood:infinitive,
                   number:Nb,person:P])))),


% supine                                  % amatum
%
ifthen(RootSup \= xxx,
        asserta(lex(Supin,v,[pos:v,class:Class,type:supine,lex:Lex,
                  txt:Supin ,kind:std,mood:supine,
                  person:3,case:_]))
       ),

ifthen(RootPft \= xxx,   

% perfect indicative active
%

% third person singular pft tense
(asserta(lex(V3sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgpft ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:3])),
% third person pl pft tense
asserta(lex(V3plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plpft ,tense:perfect,kind:std,mood:indicative,
                   number:pl,person:3])),
% third person pl pft tense second form
asserta(lex(V3plpftbis,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plpftbis ,tense:perfect,kind:std,mood:indicative,
                   number:pl,person:3])),
% first person singular pft tense
asserta(lex(V1sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgpft ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:1])),
% second person singular pft tense
asserta(lex(V2sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgpft ,tense:perfect,kind:std,mood:indicative,
                   number:sing,person:2])),
% first person plural pft tense
asserta(lex(V1plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plpft ,tense:perfect,kind:std,mood:indicative,
                  number:pl,person:1])),
% second person plural pft tense
asserta(lex(V2plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plpft ,tense:perfect,kind:std,mood:indicative,
                    number:pl,person:2])),


% pluperfect indicative active
%

% third person singular plupft tense
asserta(lex(PluV3sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV3sgpft ,tense:pluperfect,kind:std,mood:indicative,
                  number:sing,person:3])),
% third person pl plupft tense
asserta(lex(PluV3plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV3plpft ,tense:pluperfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular plupft tense
asserta(lex(PluV1sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1sgpft ,tense:pluperfect,kind:std,mood:indicative,
                  number:sing,person:1])),
% second person singular plupft tense
asserta(lex(PluV2sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,kind:std,mood:indicative,
                   voice:act,txt:PluV2sgpft ,tense:pluperfect,
                   number:sing,person:2])),
% first person plural plupft tense
asserta(lex(PluV1plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1plpft ,tense:pluperfect,kind:std,mood:indicative,
                  number:pl,person:1])),
% second person plural plupft tense
asserta(lex(PluV2plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV2plpft ,tense:pluperfect,kind:std,mood:indicative,
                    number:pl,person:2])),


%  future perfect indicative active
%

% third person singular future perfect tense
asserta(lex(FV3sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:FV3sgpft ,tense:future_perfect,kind:std,mood:indicative,
                  number:sing,person:3])),
% third person pl future perfect tense
asserta(lex(FV3plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:FV3plpft ,tense:future_perfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular future perfect tense
asserta(lex(FV1sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:FV1sgpft ,tense:future_perfect,kind:std,mood:indicative,
                  number:sing,person:1])),
% second person singular future perfect tense
asserta(lex(FV2sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:FV2sgpft ,tense:future_perfect,kind:std,mood:indicative,
                   number:sing,person:2])),
% first person plural future perfect tense
asserta(lex(FV1plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:FV1plpft ,tense:future_perfect,kind:std,mood:indicative,
                  number:pl,person:1])),
% second person plural future perfect tense
asserta(lex(FV2plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:FV2plpft ,tense:future_perfect,kind:std,mood:indicative,
                    number:pl,person:2])),


% subjunctive perfect active
%

% third person singular pft tense subjunctive
asserta(lex(V3sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgpfts ,tense:perfect,kind:std,mood:subjunctive,
                  number:sing,person:3])),
% third person pl pft tense subjunctive
asserta(lex(V3plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plpfts ,tense:perfect,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular pft tense subjunctive
asserta(lex(V1sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgpfts ,tense:perfect,kind:std,mood:subjunctive,
                  number:sing,person:1])),
% second person singular pft tense subjunctive
asserta(lex(V2sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgpfts ,tense:perfect,kind:std,mood:subjunctive,
                   number:sing,person:2])),
% first person plural pft tense subjunctive
asserta(lex(V1plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plpfts ,tense:perfect,kind:std,mood:subjunctive,
                  number:pl,person:1])),
% second person plural pft tense subjunctive
asserta(lex(V2plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plpfts ,tense:perfect,kind:std,mood:subjunctive,
                    number:pl,person:2])),

% subjunctive pluperfect active
%

% third person singular plupft tense subjunctive
asserta(lex(PluV3sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV3sgpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                  number:sing,person:3])),
% third person pl plupft tense subjunctive
asserta(lex(PluV3plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV3plpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular plupft tense subjunctive
asserta(lex(PluV1sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1sgpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                  number:sing,person:1])),
% second person singular plupft tense subjunctive
asserta(lex(PluV2sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,kind:std,mood:subjunctive,
                   voice:act,txt:PluV2sgpfts ,tense:pluperfect,
                   number:sing,person:2])),
% first person plural plupft tense subjunctive
asserta(lex(PluV1plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1plpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                  number:pl,person:1])),
% second person plural plupft tense subjunctive
asserta(lex(PluV2plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV2plpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                    number:pl,person:2])), 
% past infinitive active
%

asserta(lex(Infp,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:act,txt:Infp ,tense:past,kind:std,mood:infinitive,
                   number:Nb,person:P])) )),

% Future Participles
%

% SING
ifthen(RootSup \= xxx,
% nominative masc sing
(asserta(lex(PFFNmsg,p_f,[pos:p_f,txt:PFFNmsg ,case:nom, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_f,kind:std,mood:participle,person:3])),

% accusative masc sing
asserta(lex(PFFAcmsg,p_f,[pos:p_f,txt:PFFAcmsg , case:acc, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_f,kind:std,mood:participle,person:3])),
% genitive masc sing
asserta(lex(PFFGenmsg,p_f,[pos:p_f,txt:PFFGenmsg , case:gen, gender:masc, number:sing,lex:Lex,
           class:Class,type:p_f,kind:std,mood:participle,person:3])),
% dative masc sing
asserta(lex(PFFDatmsg,p_f,[pos:p_f,txt:PFFDatmsg , case:dat, gender:masc, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% ablative masc sing
asserta(lex(PFFAblmsg,p_f,[pos:p_f,txt:PFFAblmsg , case:abl, gender:masc, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),

% nominative fem sing
asserta(lex(PFFNfsg,p_f,[pos:p_f,txt:PFFNfsg , case:nom, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% accusative fem sing
asserta(lex(PFFAcfsg,p_f,[pos:p_f,txt:PFFAcfsg , case:acc, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% genitive fem sing
asserta(lex(PFFGenfsg,p_f,[pos:p_f,txt:PFFGenfsg , case:gen, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% dative fem sing
asserta(lex(PFFDatfsg,p_f,[pos:p_f,txt:PFFDatfsg , case:dat, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% ablative fem sing
asserta(lex(PFFAblfsg,p_f,[pos:p_f,txt:PFFAblfsg , case:abl, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),


% nominative n sing
asserta(lex(PFFNnsg,p_f,[pos:p_f,txt:PFFNnsg , case:nom, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% accusative n sing
asserta(lex(PFFAcnsg,p_f,[pos:p_f,txt:PFFAcnsg , case:acc, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% genitive n sing
asserta(lex(PFFGennsg,p_f,[pos:p_f,txt:PFFGennsg , case:gen, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% dative n sing
asserta(lex(PFFDatnsg,p_f,[pos:p_f,txt:PFFDatnsg , case:dat, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% ablative n sing
asserta(lex(PFFAblnsg,p_f,[pos:p_f,txt:PFFAblnsg , case:abl, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),

% PLURAL

% nominative masc pl
asserta(lex(PFFNmpl,p_f,[pos:p_f,txt:PFFNmpl , case:nom, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% accusative masc pl
asserta(lex(PFFAcmpl,p_f,[pos:p_f,txt:PFFAcmpl , case:acc, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% genitive masc pl
asserta(lex(PFFGenmpl,p_f,[pos:p_f,txt:PFFGenmpl , case:gen, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% dative masc pl
asserta(lex(PFFDatmpl,p_f,[pos:p_f,txt:PFFDatmpl , case:dat, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% ablative masc pl
asserta(lex(PFFAblmpl,p_f,[pos:p_f,txt:PFFAblmpl , case:abl, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),

% nominative fem pl
asserta(lex(PFFNfpl,p_f,[pos:p_f,txt:PFFNfpl , case:nom, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% accusative fem pl
asserta(lex(PFFAcfpl,p_f,[pos:p_f,txt:PFFAcfpl , case:acc, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% genitive fem pl
asserta(lex(PFFGenfpl,p_f,[pos:p_f,txt:PFFGenfpl , case:gen, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% dative fem pl
asserta(lex(PFFDatfpl,p_f,[pos:p_f,txt:PFFDatfpl , case:dat, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% ablative fem pl
asserta(lex(PFFAblfpl,p_f,[pos:p_f,txt:PFFAblfpl , case:abl, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),

% nominative n pl
asserta(lex(PFFNnpl,p_f,[pos:p_f,txt:PFFNnpl , case:nom, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% accusative n pl
asserta(lex(PFFAcnpl,p_f,[pos:p_f,txt:PFFAcnpl , case:acc, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% genitive n pl
asserta(lex(PFFGennpl,p_f,[pos:p_f,txt:PFFGennpl , case:gen, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% dative n pl
asserta(lex(PFFDatnpl,p_f,[pos:p_f,txt:PFFDatnpl , case:dat, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])),
% ablative n pl
asserta(lex(PFFAblnpl,p_f,[pos:p_f,txt:PFFAblnpl , case:abl, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:std,mood:participle,person:3])) )),

fail.

macro_verb.
% allows the fail boundary to be crossed

%
% DEPONENTS
%

macro_dep :-

verb([v(Lex,Conj,RootPr,RootSup)],Class,dep),

verb_endings_d(Conj,Pr1sg,Pr2sg,Pr3sg,Pr1pl,Pr2pl,Pr3pl,
                    Pr1sgsubj,Pr2sgsubj,Pr3sgsubj,Pr1plsubj,Pr2plsubj,Pr3plsubj,
                    Pr1sgimpft,Pr2sgimpft,Pr3sgimpft,Pr1plimpft,Pr2plimpft,Pr3plimpft,
                    Pr1sgfut,Pr2sgfut,Pr3sgfut,Pr1plfut,Pr2plfut,Pr3plfut,
                    Pr1sgimpfts,Pr2sgimpfts,Pr3sgimpfts,Pr1plimpfts,Pr2plimpfts,Pr3plimpfts,
                    PrInf,Ger,PrParts,PrPart,
                    Imp2sg,Imp2pl),

declension_endings(adj,1,[_,Acmsg,Genmsg,Datmsg,Ablmsg,
                  Nfsg,Acfsg,Genfsg,Datfsg,Ablfsg,
                  Nnsg,Acnsg,Gennsg,Datnsg,Ablnsg,
                  Nmpl,Acmpl,Genmpl,Datmpl,Ablmpl,
                  Nfpl,Acfpl,Genfpl,Datfpl,Ablfpl,
                  Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),


declension_endings(partpr,[Accmfsg2,Geng3sg2,Datg3sg2,Abl1g3sg2,Abl2g3sg2,
                           Nommfpl2,Accmfpl2,Nomnpl2,Accnpl2,
                           Geng3pl2, Datg3pl2,Ablg3pl2]),


ifthen(RootPr \= xxx,
% indicative present active

(atom_concat(RootPr,Pr1sg,V1sg),
atom_concat(RootPr,Pr2sg,V2sg),
atom_concat(RootPr,Pr3sg,V3sg),
atom_concat(RootPr,Pr1pl,V1pl),
atom_concat(RootPr,Pr2pl,V2pl),
atom_concat(RootPr,Pr3pl,V3pl),

% subjunctive present active

atom_concat(RootPr,Pr1sgsubj,V1sgsubj),
atom_concat(RootPr,Pr2sgsubj,V2sgsubj),
atom_concat(RootPr,Pr3sgsubj,V3sgsubj),
atom_concat(RootPr,Pr1plsubj,V1plsubj),
atom_concat(RootPr,Pr2plsubj,V2plsubj),
atom_concat(RootPr,Pr3plsubj,V3plsubj),

% indicative imperfect active

atom_concat(RootPr,Pr1sgimpft,V1sgimpft),
atom_concat(RootPr,Pr2sgimpft,V2sgimpft),
atom_concat(RootPr,bare,V2sgimpft2),
atom_concat(RootPr,Pr3sgimpft,V3sgimpft),
atom_concat(RootPr,Pr1plimpft,V1plimpft),
atom_concat(RootPr,Pr2plimpft,V2plimpft),
atom_concat(RootPr,Pr3plimpft,V3plimpft),

% indicative futur active

atom_concat(RootPr,Pr1sgfut,V1sgfut),
atom_concat(RootPr,Pr2sgfut,V2sgfut),
atom_concat(RootPr,Pr3sgfut,V3sgfut),
atom_concat(RootPr,Pr1plfut,V1plfut),
atom_concat(RootPr,Pr2plfut,V2plfut),
atom_concat(RootPr,Pr3plfut,V3plfut),

% subjunctive imperfect active

atom_concat(RootPr,Pr1sgimpfts,V1sgimpfts),
atom_concat(RootPr,Pr2sgimpfts,V2sgimpfts),
atom_concat(RootPr,Pr3sgimpfts,V3sgimpfts),
atom_concat(RootPr,Pr1plimpfts,V1plimpfts),
atom_concat(RootPr,Pr2plimpfts,V2plimpfts),
atom_concat(RootPr,Pr3plimpfts,V3plimpfts),

% imperative present active

atom_concat(RootPr,Imp2sg,VImp2sg),
atom_concat(RootPr,Imp2pl,VImp2pl),


% infinitive present active

atom_concat(RootPr,PrInf,Inf),

% present participles

atom_concat(RootPr,PrParts,PrPartB),  % hort+ans -> hortans, etc
atom_concat(RootPr,PrPart,PrPartA),  % hort+ant- -> hortant-, etc

% PrPartB (hortans, etc) : Nominative masc fem neuter sg + acc neuter sg

atom_concat(PrPartA,Accmfsg2,PrPAccmfsg),      % acc masc fem sg
atom_concat(PrPartA,Geng3sg2,PrPGeng3sg),    % gen 3 genders sg
atom_concat(PrPartA,Datg3sg2,PrPDatg3sg),    % dat 3 genders sg
atom_concat(PrPartA,Abl1g3sg2,PrPAbl1g3sg),     % i-abl 3 genders sg
atom_concat(PrPartA,Abl2g3sg2,PrPAbl2g3sg),           % e-abl 3 genders sg

atom_concat(PrPartA,Nommfpl2,PrPNommfpl),
atom_concat(PrPartA,Accmfpl2,PrPAccmfpl),
atom_concat(PrPartA,Nomnpl2,PrPNomnpl),
atom_concat(PrPartA,Accnpl2,PrPAccnpl),
atom_concat(PrPartA,Geng3pl2,PrPGeng3pl),
atom_concat(PrPartA,Datg3pl2,PrPDatg3pl),
atom_concat(PrPartA,Ablg3pl2,PrPAblg3pl),

% gerunds

atom_concat(RootPr,Ger,Gerbase),
atom_concat(Gerbase,um,Gerundum),
atom_concat(Gerbase,i,Gerundum_gen),
atom_concat(Gerbase,o,Gerundum_abl),

% gerund -UM
asserta(lex(Gerundum,v,[pos:v,class:Class,type:gerund,lex:Lex,
                  txt:Gerundum, kind:std,mood:gerund,
                  person:3,case:acc])),

% genitive gerund -I
asserta(lex(Gerundum_gen,v,[pos:v,class:Class,type:gerund,lex:Lex,
                  txt:Gerundum_gen ,kind:std,mood:gerund,
                  person:3,case:gen])),
% dative abl -O
asserta(lex(Gerundum_abl,v,[pos:v,class:Class,type:gerund,lex:Lex,
                  txt:Gerundum_abl ,kind:std,mood:gerund,
                  person:3,case:abl])),





ifthen( (Class=tr_cod;Class=tr_cod_coi;Class=tr_cod_cplt;
         Class=tr_cod_prep_cplt;Class=tr_inf),
                                          % transitive verbs, the only ones to sport gerundives
					

% gerundives

(atom_concat(Gerbase,us,FNmsg),
atom_concat(Gerbase,Acmsg,FAcmsg),
atom_concat(Gerbase,Genmsg,FGenmsg),
atom_concat(Gerbase,Datmsg,FDatmsg),
atom_concat(Gerbase,Ablmsg,FAblmsg),
atom_concat(Gerbase,Nfsg,FNfsg),
atom_concat(Gerbase,Acfsg,FAcfsg),
atom_concat(Gerbase,Genfsg,FGenfsg),
atom_concat(Gerbase,Datfsg,FDatfsg),
atom_concat(Gerbase,Ablfsg,FAblfsg),
atom_concat(Gerbase,Nnsg,FNnsg),
atom_concat(Gerbase,Acnsg,FAcnsg),
atom_concat(Gerbase,Gennsg,FGennsg),
atom_concat(Gerbase,Datnsg,FDatnsg),
atom_concat(Gerbase,Ablnsg,FAblnsg),
atom_concat(Gerbase,Nmpl,FNmpl),
atom_concat(Gerbase,Acmpl,FAcmpl),
atom_concat(Gerbase,Genmpl,FGenmpl),
atom_concat(Gerbase,Datmpl,FDatmpl),
atom_concat(Gerbase,Ablmpl,FAblmpl),
atom_concat(Gerbase,Nfpl,FNfpl),
atom_concat(Gerbase,Acfpl,FAcfpl),
atom_concat(Gerbase,Genfpl,FGenfpl),
atom_concat(Gerbase,Datfpl,FDatfpl),
atom_concat(Gerbase,Ablfpl,FAblfpl),
atom_concat(Gerbase,Nnpl,FNnpl),
atom_concat(Gerbase,Acnpl,FAcnpl),
atom_concat(Gerbase,Gennpl,FGennpl),
atom_concat(Gerbase,Datnpl,FDatnpl),
atom_concat(Gerbase,Ablnpl,FAblnpl),


% SING

% nominative masc sing
asserta(lex(FNmsg,gdiv,[pos:gdiv,txt:FNmsg ,case:nom, gender:masc, number:sing,lex:Lex,
            class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),

% accusative masc sing
asserta(lex(FAcmsg,gdiv,[pos:gdiv,txt:FAcmsg , case:acc, gender:masc, number:sing,lex:Lex,
            class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% genitive masc sing
asserta(lex(FGenmsg,gdiv,[pos:gdiv,txt:FGenmsg , case:gen, gender:masc, number:sing,lex:Lex,
           class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% dative masc sing
asserta(lex(FDatmsg,gdiv,[pos:gdiv,txt:FDatmsg , case:dat, gender:masc, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% ablative masc sing
asserta(lex(FAblmsg,gdiv,[pos:gdiv,txt:FAblmsg , case:abl, gender:masc, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),

% nominative fem sing
asserta(lex(FNfsg,gdiv,[pos:gdiv,txt:FNfsg , case:nom, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% accusative fem sing
asserta(lex(FAcfsg,gdiv,[pos:gdiv,txt:FAcfsg , case:acc, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% genitive fem sing
asserta(lex(FGenfsg,gdiv,[pos:gdiv,txt:FGenfsg , case:gen, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% dative fem sing
asserta(lex(FDatfsg,gdiv,[pos:gdiv,txt:FDatfsg , case:dat, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% ablative fem sing
asserta(lex(FAblfsg,gdiv,[pos:gdiv,txt:FAblfsg , case:abl, gender:fem, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),


% nominative n sing
asserta(lex(FNnsg,gdiv,[pos:gdiv,txt:FNnsg , case:nom, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% accusative n sing
asserta(lex(FAcnsg,gdiv,[pos:gdiv,txt:FAcnsg , case:acc, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% genitive n sing
asserta(lex(FGennsg,gdiv,[pos:gdiv,txt:FGennsg , case:gen, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% dative n sing
asserta(lex(FDatnsg,gdiv,[pos:gdiv,txt:FDatnsg , case:dat, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% ablative n sing
asserta(lex(FAblnsg,gdiv,[pos:gdiv,txt:FAblnsg , case:abl, gender:neuter, number:sing,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),

% PLURAL

% nominative masc pl
asserta(lex(FNmpl,gdiv,[pos:gdiv,txt:FNmpl , case:nom, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% accusative masc pl
asserta(lex(FAcmpl,gdiv,[pos:gdiv,txt:FAcmpl , case:acc, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% genitive masc pl
asserta(lex(FGenmpl,gdiv,[pos:gdiv,txt:FGenmpl , case:gen, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% dative masc pl
asserta(lex(FDatmpl,gdiv,[pos:gdiv,txt:FDatmpl , case:dat, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% ablative masc pl
asserta(lex(FAblmpl,gdiv,[pos:gdiv,txt:FAblmpl , case:abl, gender:masc, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),

% nominative fem pl
asserta(lex(FNfpl,gdiv,[pos:gdiv,txt:FNfpl , case:nom, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% accusative fem pl
asserta(lex(FAcfpl,gdiv,[pos:gdiv,txt:FAcfpl , case:acc, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% genitive fem pl
asserta(lex(FGenfpl,gdiv,[pos:gdiv,txt:FGenfpl , case:gen, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% dative fem pl
asserta(lex(FDatfpl,gdiv,[pos:gdiv,txt:FDatfpl , case:dat, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% ablative fem pl
asserta(lex(FAblfpl,gdiv,[pos:gdiv,txt:FAblfpl , case:abl, gender:fem, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),

% nominative n pl
asserta(lex(FNnpl,gdiv,[pos:gdiv,txt:FNnpl , case:nom, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% accusative n pl
asserta(lex(FAcnpl,gdiv,[pos:gdiv,txt:FAcnpl , case:acc, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% genitive n pl
asserta(lex(FGennpl,gdiv,[pos:gdiv,txt:FGennpl , case:gen, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% dative n pl
asserta(lex(FDatnpl,gdiv,[pos:gdiv,txt:FDatnpl , case:dat, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3])),
% ablative n pl
asserta(lex(FAblnpl,gdiv,[pos:gdiv,txt:FAblnpl , case:abl, gender:neuter, number:pl,lex:Lex,
        class:Class,type:gdiv,kind:dep,mood:gerund,person:3]))
)),


% imperative present active
%

% second person singular present tense imp
asserta(lex(VImp2sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:VImp2sg ,tense:present,kind:dep,mood:imperative,
                   number:sing,person:2])),

% second person plural present tense imp
asserta(lex(VImp2pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:VImp2pl ,tense:present,kind:dep,mood:imperative,
                   number:pl,person:2])),

% indicative present tense active
%

% third person singular present tense
asserta(lex(V3sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sg ,tense:present,kind:dep,mood:indicative,
                  number:sing,person:3])),

% third person pl present tense
asserta(lex(V3pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3pl ,tense:present,kind:dep,mood:indicative,
                   number:pl,person:3])),

% first person singular present tense
asserta(lex(V1sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sg ,tense:present,kind:dep,mood:indicative,
                  number:sing,person:1])),

% second person singular present tense
asserta(lex(V2sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sg ,tense:present,kind:dep,mood:indicative,
                   number:sing,person:2])),

% first person plural present tense
asserta(lex(V1pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1pl ,tense:present,kind:dep,mood:indicative,
                  number:pl,person:1])),

% second person plural present tense
asserta(lex(V2pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2pl ,tense:present,kind:dep,mood:indicative,
                   number:pl,person:2])),


% subjunctive present active
%

% third person singular present tense subj
asserta(lex(V3sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgsubj ,tense:present,kind:dep,mood:subjunctive,
                  number:sing,person:3])),

% third person pl present tense subj
asserta(lex(V3plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plsubj ,tense:present,kind:dep,mood:subjunctive,
                   number:pl,person:3])),

% first person singular present tense subj
asserta(lex(V1sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgsubj ,tense:present,kind:dep,mood:subjunctive,
                  number:sing,person:1])),

% second person singular present tense subj
asserta(lex(V2sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgsubj ,tense:present,kind:dep,mood:subjunctive,
                   number:sing,person:2])),

% first person plural present tense subj
asserta(lex(V1plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plsubj ,tense:present,kind:dep,mood:subjunctive,
                  number:pl,person:1])),

% second person plural present tense subj
asserta(lex(V2plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plsubj ,tense:present,kind:dep,mood:subjunctive,
                   number:pl,person:2])),

% indicative imperfect active
%

% third person singular  impft
asserta(lex(V3sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpft ,tense:imperfect,kind:dep,mood:indicative,
                  number:sing,person:3])),

% third person pl impft
asserta(lex(V3plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plimpft ,tense:imperfect,kind:dep,mood:indicative,
                   number:pl,person:3])),

% first person singular impft
asserta(lex(V1sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgimpft ,tense:imperfect,kind:dep,mood:indicative,
                  number:sing,person:1])),

% second person singular  impft
asserta(lex(V2sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpft ,tense:imperfect,kind:dep,mood:indicative,
                   number:sing,person:2])),

asserta(lex(V2sgimpft2,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpft2 ,tense:imperfect,kind:dep,mood:indicative,
                   number:sing,person:2])),



% first person plural  impft
asserta(lex(V1plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plimpft ,tense:imperfect,kind:dep,mood:indicative,
                  number:pl,person:1])),

% second person plural impft
asserta(lex(V2plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimpft ,tense:imperfect,kind:dep,mood:indicative,
                   number:pl,person:2])),

% subjunctive imperfect active
%

% third person singular  impft
asserta(lex(V3sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpfts ,tense:imperfect,kind:dep,mood:subjunctive,
                  number:sing,person:3])),

% third person pl impft
asserta(lex(V3plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plimpfts ,tense:imperfect,kind:dep,mood:subjunctive,
                   number:pl,person:3])),

% first person singular impft
asserta(lex(V1sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgimpfts ,tense:imperfect,kind:dep,mood:subjunctive,
                  number:sing,person:1])),

% second person singular  impft
asserta(lex(V2sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpfts ,tense:imperfect,kind:dep,mood:subjunctive,
                   number:sing,person:2])),

% first person plural  impft
asserta(lex(V1plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plimpfts ,tense:imperfect,kind:dep,mood:subjunctive,
                  number:pl,person:1])),

% second person plural impft
asserta(lex(V2plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimpfts ,tense:imperfect,kind:dep,mood:subjunctive,
                   number:pl,person:2])),


% indicative future active
%

% third person singular  fut
asserta(lex(V3sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgfut ,tense:future,kind:dep,mood:indicative,
                  number:sing,person:3])),

% third person pl fut
asserta(lex(V3plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plfut ,tense:future,kind:dep,mood:indicative,
                   number:pl,person:3])),

% first person singular fut
asserta(lex(V1sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgfut ,tense:future,kind:dep,mood:indicative,
                  number:sing,person:1])),

% second person singular  fut
asserta(lex(V2sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgfut ,tense:future,kind:dep,mood:indicative,
                   number:sing,person:2])),

% first person plural  fut
asserta(lex(V1plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plfut ,tense:future,kind:dep,mood:indicative,
                  number:pl,person:1])),

% second person plural fut
asserta(lex(V2plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plfut ,tense:future,kind:dep,mood:indicative,
                   number:pl,person:2])),


% infinitive present active
%

% present infinitive active
asserta(lex(Inf,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:act,txt:Inf ,tense:present,kind:dep,mood:infinitive,
                   number:Nb,person:P])),

% Present Participles
%

% SING

% nominative masc fem neuter sing
asserta(lex(PrPartB,p_pr,[pos:p_pr,txt:PrPartB ,case:nom, gender:_, number:sing,lex:Lex,
            class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% accusative neuter sg
asserta(lex(PrPartB,p_pr,[pos:p_pr,txt:PrPartB ,case:acc, gender:neuter, number:sing,lex:Lex,
            class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% accusative masc fem sing
asserta(lex(PrPAccmfsg,p_pr,[pos:p_pr,txt:PrPAccmfsg , case:acc, gender:or([masc,fem]), number:sing,lex:Lex,
            class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% genitive g3 sg
asserta(lex(PrPGeng3sg,p_pr,[pos:p_pr,txt:PrPGeng3sg, case:gen, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% dative g3 sg
asserta(lex(PrPDatg3sg,p_pr,[pos:p_pr,txt:PrPDatg3sg, case:dat, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% ablative g3 sg ending in -i
asserta(lex(PrPAbl1g3sg,p_pr,[pos:p_pr,txt:PrPAbl1g3sg, case:abl, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3,typeabl:i])),
% ablative g3 sg ending in -e
asserta(lex(PrPAbl2g3sg,p_pr,[pos:p_pr,txt:PrPAbl2g3sg, case:abl, gender:_, number:sing,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3,typeabl:e])),

% PLURAL

% nominative masc fem pl
asserta(lex(PrPNommfpl,p_pr,[pos:p_pr,txt:PrPNommfpl, case:nom, gender:or([masc,fem]), number:pl,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% accusative masc fem pl
asserta(lex(PrPAccmfpl,p_pr,[pos:p_pr,txt:PrPAccmfpl, case:acc, gender:or([masc,fem]), number:pl,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% nominative neuter pl
asserta(lex(PrPNomnpl,p_pr,[pos:p_pr,txt:PrPNomnpl, case:nom, gender:neuter, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% accusative neuter pl
asserta(lex(PrPAccnpl,p_pr,[pos:p_pr,txt:PrPAccnpl, case:acc, gender:neuter, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% genitive g3 pl
asserta(lex(PrPGeng3pl,p_pr,[pos:p_pr,txt:PrPGeng3pl, case:gen, gender:_, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% dative g3 pl
asserta(lex(PrPDatg3pl,p_pr,[pos:p_pr,txt:PrPDatg3pl, case:dat, gender:_, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])),
% ablative g3 pl
asserta(lex(PrPAblg3pl,p_pr,[pos:p_pr,txt:PrPAblg3pl, case:abl, gender:_, number:pl,lex:Lex,
           class:Class,type:p_pr,kind:dep,mood:participle,person:3])) )),


% -US,A,UM PARTICIPLES
%

% nom and acc only :
% hortatus,hortatum,hortati, hortatos [sum,es,est,...sunt,esse]
% hortata,hortatam,hortatae,hortatas
% hortatum,hortata

ifthen(RootSup \= xxx,
(atom_concat(RootSup,um,Supin),

atom_concat(RootSup,us,PPFNmsg),
atom_concat(RootSup,Acmsg,PPFAcmsg),
atom_concat(RootSup,Nfsg,PPFNfsg),
atom_concat(RootSup,Acfsg,PPFAcfsg),
atom_concat(RootSup,Nnsg,PPFNnsg),
atom_concat(RootSup,Acnsg,PPFAcnsg),
atom_concat(RootSup,Nmpl,PPFNmpl),
atom_concat(RootSup,Acmpl,PPFAcmpl),
atom_concat(RootSup,Nfpl,PPFNfpl),
atom_concat(RootSup,Acfpl,PPFAcfpl),
atom_concat(RootSup,Nnpl,PPFNnpl),
atom_concat(RootSup,Acnpl,PPFAcnpl),


asserta(lex(Supin,v,[pos:v,class:Class,type:supine,lex:Lex,
                  txt:Supin ,kind:dep,mood:supine,
                  person:3,case:_])),
       

% SING

% nominative masc sing
asserta(lex(PPFNmsg,p_p,[pos:p_p,txt:PPFNmsg ,case:nom, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% accusative masc sing
asserta(lex(PPFAcmsg,p_p,[pos:p_p,txt:PPFAcmsg , case:acc, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% nominative fem sing
asserta(lex(PPFNfsg,p_p,[pos:p_p,txt:PPFNfsg , case:nom, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% accusative fem sing
asserta(lex(PPFAcfsg,p_p,[pos:p_p,txt:PPFAcfsg , case:acc, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% nominative n sing
asserta(lex(PPFNnsg,p_p,[pos:p_p,txt:PPFNnsg , case:nom, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% accusative n sing
asserta(lex(PPFAcnsg,p_p,[pos:p_p,txt:PPFAcnsg , case:acc, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),

% PLURAL

% nominative masc pl
asserta(lex(PPFNmpl,p_p,[pos:p_p,txt:PPFNmpl , case:nom, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% accusative masc pl
asserta(lex(PPFAcmpl,p_p,[pos:p_p,txt:PPFAcmpl , case:acc, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% nominative fem pl
asserta(lex(PPFNfpl,p_p,[pos:p_p,txt:PPFNfpl , case:nom, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% accusative fem pl
asserta(lex(PPFAcfpl,p_p,[pos:p_p,txt:PPFAcfpl , case:acc, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% nominative n pl
asserta(lex(PPFNnpl,p_p,[pos:p_p,txt:PPFNnpl , case:nom, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),
% accusative n pl
asserta(lex(PPFAcnpl,p_p,[pos:p_p,txt:PPFAcnpl , case:acc, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_p,kind:dep,mood:participle,person:3])),

ifthen( (RootSup \= mortu),
(atom_concat(RootSup,ur,PartFut),

% future participle

atom_concat(PartFut,us,PFFNmsg),
atom_concat(PartFut,Acmsg,PFFAcmsg),
atom_concat(PartFut,Genmsg,PFFGenmsg),
atom_concat(PartFut,Datmsg,PFFDatmsg),
atom_concat(PartFut,Ablmsg,PFFAblmsg),
atom_concat(PartFut,Nfsg,PFFNfsg),
atom_concat(PartFut,Acfsg,PFFAcfsg),
atom_concat(PartFut,Genfsg,PFFGenfsg),
atom_concat(PartFut,Datfsg,PFFDatfsg),
atom_concat(PartFut,Ablfsg,PFFAblfsg),
atom_concat(PartFut,Nnsg,PFFNnsg),
atom_concat(PartFut,Acnsg,PFFAcnsg),
atom_concat(PartFut,Gennsg,PFFGennsg),
atom_concat(PartFut,Datnsg,PFFDatnsg),
atom_concat(PartFut,Ablnsg,PFFAblnsg),
atom_concat(PartFut,Nmpl,PFFNmpl),
atom_concat(PartFut,Acmpl,PFFAcmpl),
atom_concat(PartFut,Genmpl,PFFGenmpl),
atom_concat(PartFut,Datmpl,PFFDatmpl),
atom_concat(PartFut,Ablmpl,PFFAblmpl),
atom_concat(PartFut,Nfpl,PFFNfpl),
atom_concat(PartFut,Acfpl,PFFAcfpl),
atom_concat(PartFut,Genfpl,PFFGenfpl),
atom_concat(PartFut,Datfpl,PFFDatfpl),
atom_concat(PartFut,Ablfpl,PFFAblfpl),
atom_concat(PartFut,Nnpl,PFFNnpl),
atom_concat(PartFut,Acnpl,PFFAcnpl),
atom_concat(PartFut,Gennpl,PFFGennpl),
atom_concat(PartFut,Datnpl,PFFDatnpl),
atom_concat(PartFut,Ablnpl,PFFAblnpl), 

asserta(lex(PFFNmsg,p_f,[pos:p_f,txt:PFFNmsg ,case:nom, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_f,kind:dep,mood:participle,person:3])),

% accusative masc sing
asserta(lex(PFFAcmsg,p_f,[pos:p_f,txt:PFFAcmsg , case:acc, gender:masc, number:sing,lex:Lex,
            class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% genitive masc sing
asserta(lex(PFFGenmsg,p_f,[pos:p_f,txt:PFFGenmsg , case:gen, gender:masc, number:sing,lex:Lex,
           class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% dative masc sing
asserta(lex(PFFDatmsg,p_f,[pos:p_f,txt:PFFDatmsg , case:dat, gender:masc, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% ablative masc sing
asserta(lex(PFFAblmsg,p_f,[pos:p_f,txt:PFFAblmsg , case:abl, gender:masc, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),

% nominative fem sing
asserta(lex(PFFNfsg,p_f,[pos:p_f,txt:PFFNfsg , case:nom, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% accusative fem sing
asserta(lex(PFFAcfsg,p_f,[pos:p_f,txt:PFFAcfsg , case:acc, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% genitive fem sing
asserta(lex(PFFGenfsg,p_f,[pos:p_f,txt:PFFGenfsg , case:gen, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% dative fem sing
asserta(lex(PFFDatfsg,p_f,[pos:p_f,txt:PFFDatfsg , case:dat, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% ablative fem sing
asserta(lex(PFFAblfsg,p_f,[pos:p_f,txt:PFFAblfsg , case:abl, gender:fem, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),


% nominative n sing
asserta(lex(PFFNnsg,p_f,[pos:p_f,txt:PFFNnsg , case:nom, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% accusative n sing
asserta(lex(PFFAcnsg,p_f,[pos:p_f,txt:PFFAcnsg , case:acc, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% genitive n sing
asserta(lex(PFFGennsg,p_f,[pos:p_f,txt:PFFGennsg , case:gen, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% dative n sing
asserta(lex(PFFDatnsg,p_f,[pos:p_f,txt:PFFDatnsg , case:dat, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% ablative n sing
asserta(lex(PFFAblnsg,p_f,[pos:p_f,txt:PFFAblnsg , case:abl, gender:neuter, number:sing,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),

% PLURAL

% nominative masc pl
asserta(lex(PFFNmpl,p_f,[pos:p_f,txt:PFFNmpl , case:nom, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% accusative masc pl
asserta(lex(PFFAcmpl,p_f,[pos:p_f,txt:PFFAcmpl , case:acc, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% genitive masc pl
asserta(lex(PFFGenmpl,p_f,[pos:p_f,txt:PFFGenmpl , case:gen, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% dative masc pl
asserta(lex(PFFDatmpl,p_f,[pos:p_f,txt:PFFDatmpl , case:dat, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% ablative masc pl
asserta(lex(PFFAblmpl,p_f,[pos:p_f,txt:PFFAblmpl , case:abl, gender:masc, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),

% nominative fem pl
asserta(lex(PFFNfpl,p_f,[pos:p_f,txt:PFFNfpl , case:nom, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% accusative fem pl
asserta(lex(PFFAcfpl,p_f,[pos:p_f,txt:PFFAcfpl , case:acc, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% genitive fem pl
asserta(lex(PFFGenfpl,p_f,[pos:p_f,txt:PFFGenfpl , case:gen, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% dative fem pl
asserta(lex(PFFDatfpl,p_f,[pos:p_f,txt:PFFDatfpl , case:dat, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% ablative fem pl
asserta(lex(PFFAblfpl,p_f,[pos:p_f,txt:PFFAblfpl , case:abl, gender:fem, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),

% nominative n pl
asserta(lex(PFFNnpl,p_f,[pos:p_f,txt:PFFNnpl , case:nom, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% accusative n pl
asserta(lex(PFFAcnpl,p_f,[pos:p_f,txt:PFFAcnpl , case:acc, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% genitive n pl
asserta(lex(PFFGennpl,p_f,[pos:p_f,txt:PFFGennpl , case:gen, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% dative n pl
asserta(lex(PFFDatnpl,p_f,[pos:p_f,txt:PFFDatnpl , case:dat, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])),
% ablative n pl
asserta(lex(PFFAblnpl,p_f,[pos:p_f,txt:PFFAblnpl , case:abl, gender:neuter, number:pl,lex:Lex,
        class:Class,type:p_f,kind:dep,mood:participle,person:3])) ))


 )),

fail.

macro_dep.
% allows the fail boundary to be crossed










% Auxiliaries - only POSSE/VELLE/NOLLE/MALLE and FIERI for the time being....
%

macro_aux :-

verb([v(aux,Lex,V1sg,V2sg,V3sg,V1pl,V2pl,V3pl,
            V1sgsubj,V2sgsubj,V3sgsubj,V1plsubj,V2plsubj,V3plsubj,
            V1sgimpft,V2sgimpft,V3sgimpft,V1plimpft,V2plimpft,V3plimpft,
            V1sgfut,V2sgfut,V3sgfut,V1plfut,V2plfut,V3plfut,
            V1sgimpfts,V2sgimpfts,V3sgimpfts,V1plimpfts,V2plimpfts,V3plimpfts,
            Inf,RootPft)],
            Class,Kind),

verb_endings(aux,Pft1sg,Pft2sg,Pft3sg,Pft1pl,Pft2pl,Pft3pl,Pft3plbis,PftInf,
                 PluPft1sg,PluPft2sg,PluPft3sg,PluPft1pl,PluPft2pl,PluPft3pl,
                 FPft1sg,FPft2sg,FPft3sg,FPft1pl,FPft2pl,FPft3pl,
                 Pft1sgs,Pft2sgs,Pft3sgs,Pft1pls,Pft2pls,Pft3pls,
                 PluPft1sgs,PluPft2sgs,PluPft3sgs,PluPft1pls,PluPft2pls,PluPft3pls),

atom_concat(RootPft,Pft1sg,V1sgpft),
atom_concat(RootPft,Pft2sg,V2sgpft),
atom_concat(RootPft,Pft3sg,V3sgpft),
atom_concat(RootPft,Pft1pl,V1plpft),
atom_concat(RootPft,Pft2pl,V2plpft),
atom_concat(RootPft,Pft3pl,V3plpft),
atom_concat(RootPft,Pft3plbis,V3plpftbis),
atom_concat(RootPft,PftInf,Infp),

% indicative pluperfect active

atom_concat(RootPft,PluPft1sg,PluV1sgpft),
atom_concat(RootPft,PluPft2sg,PluV2sgpft),
atom_concat(RootPft,PluPft3sg,PluV3sgpft),
atom_concat(RootPft,PluPft1pl,PluV1plpft),
atom_concat(RootPft,PluPft2pl,PluV2plpft),
atom_concat(RootPft,PluPft3pl,PluV3plpft),

% future perfect active

atom_concat(RootPft,FPft1sg,FV1sgpft),
atom_concat(RootPft,FPft2sg,FV2sgpft),
atom_concat(RootPft,FPft3sg,FV3sgpft),
atom_concat(RootPft,FPft1pl,FV1plpft),
atom_concat(RootPft,FPft2pl,FV2plpft),
atom_concat(RootPft,FPft3pl,FV3plpft),

% subjunctive perfect active

atom_concat(RootPft,Pft1sgs,V1sgpfts),
atom_concat(RootPft,Pft2sgs,V2sgpfts),
atom_concat(RootPft,Pft3sgs,V3sgpfts),
atom_concat(RootPft,Pft1pls,V1plpfts),
atom_concat(RootPft,Pft2pls,V2plpfts),
atom_concat(RootPft,Pft3pls,V3plpfts),

% subjunctive pluperfect active

atom_concat(RootPft,PluPft1sgs,PluV1sgpfts),
atom_concat(RootPft,PluPft2sgs,PluV2sgpfts),
atom_concat(RootPft,PluPft3sgs,PluV3sgpfts),
atom_concat(RootPft,PluPft1pls,PluV1plpfts),
atom_concat(RootPft,PluPft2pls,PluV2plpfts),
atom_concat(RootPft,PluPft3pls,PluV3plpfts), 



% indicative present
%

ifthen(Lex\=nolle,
% third person singular present tense
asserta(lex(V3sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sg ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3])) ),

% third person pl present tense
asserta(lex(V3pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3pl ,tense:present,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular present tense
asserta(lex(V1sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sg ,tense:present,kind:std,mood:indicative,
                  number:sing,person:1])),

ifthen(Lex\=nolle,
% second person singular present tense
asserta(lex(V2sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sg ,tense:present,kind:std,mood:indicative,
                   number:sing,person:2])) ),

% first person plural present tense
asserta(lex(V1pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1pl ,tense:present,kind:std,mood:indicative,
                  number:pl,person:1])),

ifthen(Lex\=nolle,
% second person plural present tense
asserta(lex(V2pl,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2pl ,tense:present,kind:std,mood:indicative,
                   number:pl,person:2])) ),

% subjunctive present
%

% third person singular present tense subj
asserta(lex(V3sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3])),

% third person pl present tense subj
asserta(lex(V3plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plsubj ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular present tense subj
asserta(lex(V1sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:1])),

% second person singular present tense subj
asserta(lex(V2sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgsubj ,tense:present,kind:std,mood:subjunctive,
                   number:sing,person:2])),

% first person plural present tense subj
asserta(lex(V1plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plsubj ,tense:present,kind:std,mood:subjunctive,
                  number:pl,person:1])),

% second person plural present tense subj
asserta(lex(V2plsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plsubj ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:2])),

% indicative imperfect
%

% third person singular  impft
asserta(lex(V3sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl impft
asserta(lex(V3plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular impft
asserta(lex(V1sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular  impft
asserta(lex(V2sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural  impft
asserta(lex(V1plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural impft
asserta(lex(V2plimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimpft ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:2])),


% indicative future
%
ifthen( (Lex\=nolle,Lex\=malle),

% third person singular  indic fut
(asserta(lex(V3sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgfut ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl indic fut
asserta(lex(V3plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plfut ,tense:future,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular indic fut
asserta(lex(V1sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgfut ,tense:future,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular indic fut
asserta(lex(V2sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgfut ,tense:future,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural  indic fut
asserta(lex(V1plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plfut ,tense:future,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural indic fut
asserta(lex(V2plfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plfut ,tense:future,kind:std,mood:indicative,
                   number:pl,person:2])) )),


% subjunctive imperfect
%

% third person singular  impft subj
asserta(lex(V3sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3])),

% third person pl impft subj
asserta(lex(V3plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular impft subj
asserta(lex(V1sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1])),

% second person singular  impft subj
asserta(lex(V2sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2])),

% first person plural  impft subj
asserta(lex(V1plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                  number:pl,person:1])),

% second person plural impft subj
asserta(lex(V2plimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:2])),


% infinitive present
%

% present infinitive
asserta(lex(Inf,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:act,txt:Inf ,tense:present,kind:std,mood:infinitive,
                   number:Nb,person:P])),

ifthen(RootPft \= xxx,

% indicative perfect
%

% third person singular pft tense
(asserta(lex(V3sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgpft ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:3])),

% third person pl pft tense
asserta(lex(V3plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plpft ,tense:perfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% third person pl pft tense second form
asserta(lex(V3plpftbis,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plpftbis ,tense:perfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular present tense
asserta(lex(V1sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgpft ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:1])),

% second person singular present tense
asserta(lex(V2sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgpft ,tense:perfect,kind:std,mood:indicative,
                   number:sing,person:2])),

% first person plural present tense
asserta(lex(V1plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plpft ,tense:perfect,kind:std,mood:indicative,
                  number:pl,person:1])),

% second person plural present tense
asserta(lex(V2plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plpft ,tense:perfect,kind:std,mood:indicative,
                    number:pl,person:2])),

% perfect infinitive
asserta(lex(Infp,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:act,txt:Inf,tense:past,kind:std,mood:infinitive,
                   number:Nb,person:P])),

% pluperfect indicative active
%

% third person singular plupft tense
asserta(lex(PluV3sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV3sgpft ,tense:pluperfect,kind:std,mood:indicative,
                  number:sing,person:3])),
% third person pl plupft tense
asserta(lex(PluV3plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV3plpft ,tense:pluperfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular plupft tense
asserta(lex(PluV1sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1sgpft ,tense:pluperfect,kind:std,mood:indicative,
                  number:sing,person:1])),
% second person singular plupft tense
asserta(lex(PluV2sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,kind:std,mood:indicative,
                   voice:act,txt:PluV2sgpft ,tense:pluperfect,
                   number:sing,person:2])),
% first person plural plupft tense
asserta(lex(PluV1plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1plpft ,tense:pluperfect,kind:std,mood:indicative,
                  number:pl,person:1])),
% second person plural plupft tense
asserta(lex(PluV2plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV2plpft ,tense:pluperfect,kind:std,mood:indicative,
                    number:pl,person:2])),


%  future perfect indicative active
%

% third person singular future perfect tense
asserta(lex(FV3sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:FV3sgpft ,tense:future_perfect,kind:std,mood:indicative,
                  number:sing,person:3])),
% third person pl future perfect tense
asserta(lex(FV3plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:FV3plpft ,tense:future_perfect,kind:std,mood:indicative,
                   number:pl,person:3])),

% first person singular future perfect tense
asserta(lex(FV1sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:FV1sgpft ,tense:future_perfect,kind:std,mood:indicative,
                  number:sing,person:1])),
% second person singular future perfect tense
asserta(lex(FV2sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:FV2sgpft ,tense:future_perfect,kind:std,mood:indicative,
                   number:sing,person:2])),
% first person plural future perfect tense
asserta(lex(FV1plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:FV1plpft ,tense:future_perfect,kind:std,mood:indicative,
                  number:pl,person:1])),
% second person plural future perfect tense
asserta(lex(FV2plpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:FV2plpft ,tense:future_perfect,kind:std,mood:indicative,
                    number:pl,person:2])),


% subjunctive perfect active
%

% third person singular pft tense subjunctive
asserta(lex(V3sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgpfts ,tense:perfect,kind:std,mood:subjunctive,
                  number:sing,person:3])),
% third person pl pft tense subjunctive
asserta(lex(V3plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V3plpfts ,tense:perfect,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular pft tense subjunctive
asserta(lex(V1sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1sgpfts ,tense:perfect,kind:std,mood:subjunctive,
                  number:sing,person:1])),
% second person singular pft tense subjunctive
asserta(lex(V2sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2sgpfts ,tense:perfect,kind:std,mood:subjunctive,
                   number:sing,person:2])),
% first person plural pft tense subjunctive
asserta(lex(V1plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V1plpfts ,tense:perfect,kind:std,mood:subjunctive,
                  number:pl,person:1])),
% second person plural pft tense subjunctive
asserta(lex(V2plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:V2plpfts ,tense:perfect,kind:std,mood:subjunctive,
                    number:pl,person:2])),

% subjunctive pluperfect active
%

% third person singular plupft tense subjunctive
asserta(lex(PluV3sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV3sgpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                  number:sing,person:3])),
% third person pl plupft tense subjunctive
asserta(lex(PluV3plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV3plpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                   number:pl,person:3])),

% first person singular plupft tense subjunctive
asserta(lex(PluV1sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1sgpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                  number:sing,person:1])),
% second person singular plupft tense subjunctive
asserta(lex(PluV2sgpfts,v,[pos:v,class:Class,type:finite,lex:Lex,kind:std,mood:subjunctive,
                   voice:act,txt:PluV2sgpfts ,tense:pluperfect,
                   number:sing,person:2])),
% first person plural plupft tense subjunctive
asserta(lex(PluV1plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:PluV1plpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                  number:pl,person:1])),
% second person plural plupft tense subjunctive
asserta(lex(PluV2plpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                   voice:act,txt:PluV2plpfts ,tense:pluperfect,kind:std,mood:subjunctive,
                    number:pl,person:2]))  )),

fail.

macro_aux.

% NOLLE imperative
%

% present

% second person singular pr tense imp
lex(noli,v,[pos:v,class:v_nolle,type:finite,lex:nolle,
                   voice:act,txt:noli ,tense:present,kind:std,mood:imperative,
                   number:sing,person:2]).

% second person plural pr tense imp
lex(nolite,v,[pos:v,class:v_nolle,type:finite,lex:nolle,
                   voice:act,txt:nolite,tense:present,kind:std,mood:imperative,
                   number:pl,person:2]).

% future

% second person singular future tense imp
lex(nolito,v,[pos:v,class:v_nolle,type:finite,lex:nolle,
                   voice:act,txt:nolito ,tense:future,kind:std,mood:imperative,
                   number:sing,person:2]).

% second person plural future tense imp
lex(nolitote,v,[pos:v,class:v_nolle,type:finite,lex:nolle,
                   voice:act,txt:nolitote,tense:future,kind:std,mood:imperative,
                   number:pl,person:2]).


% third person singular future tense imp
lex(nolito,v,[pos:v,class:v_nolle,type:finite,lex:nolle,
                   voice:act,txt:nolito,tense:future,kind:std,mood:imperative,
                   number:sing,person:3]).

% third person plural future tense imp
lex(nolunto,v,[pos:v,class:v_nolle,type:finite,lex:nolle,
                   voice:act,txt:nolunto,tense:future,kind:std,mood:imperative,
                   number:pl,person:3]).







%
% ESSE %
%

% indicative present
%

% third person singular present tense
lex(est,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:est ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl present tense
lex(sunt,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:sunt ,tense:present,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular present tense
lex(sum,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:sum ,tense:present,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular present tense
lex(es,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:es ,tense:present,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural present tense
lex(sumus,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:sumus ,tense:present,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural present tense
lex(estis,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:estis ,tense:present,kind:std,mood:indicative,
                   number:pl,person:2]).

% subjunctive present
%

% third person singular present tense
lex(sit,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:sit ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person pl present tense
lex(sint,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:sint ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% first person singular present tense
lex(sim,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:sim,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% second person singular present tense
lex(sis,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:sis ,tense:present,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% first person plural present tense
lex(simus,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:simus ,tense:present,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural present tense
lex(sitis,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:sitis ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:2]).

% indicative future
%

% third person singular 
lex(erit,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:erit ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(erunt,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:erunt ,tense:future,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(ero,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:ero,tense:future,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(eris,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:eris ,tense:future,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(erimus,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:erimus ,tense:future,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(eritis,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:eritis ,tense:future,kind:std,mood:indicative,
                   number:pl,person:2]).


% indicative imperfect
%

% third person singular 
lex(erat,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:erat ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(erant,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:erant ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(eram,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:eram,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(eras,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:eras ,tense:imperfect,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(eramus,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:eramus ,tense:imperfect,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(eratis,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:eratis ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:2]).

% subjunctive imperfect
%

% third person singular 
lex(esset,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:esset ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person singular 
lex(foret,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:foret ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3]).

% third person pl 
lex(essent,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:essent ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% third person pl 
lex(forent,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:forent ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3]).

% first person singular 
lex(essem,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:essem,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% first person singular 
lex(forem,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:forem,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1]).

% second person singular 
lex(esses,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:esses ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% second person singular 
lex(fores,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:fores ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2]).

% first person plural 
lex(essemus,v,[pos:v,class:v_esse,type:finite,lex:esse,
                  voice:act,txt:essemus ,tense:imperfect,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural 
lex(essetis,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:essetis ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:2]).

% future participle esse
%

% SING

% nominative masc sing
lex(futurus,p_f,[pos:p_f,txt:futurus ,case:nom, gender:masc, number:sing,lex:esse,
            type:p_f,kind:std,mood:participle,person:3]).

% accusative masc sing
lex(futurum,p_f,[pos:p_f,txt:futurum , case:acc, gender:masc, number:sing,lex:esse,
            type:p_f,kind:std,mood:participle,person:3]).
% genitive masc sing
lex(futuri,p_f,[pos:p_f,txt:futuri , case:gen, gender:masc, number:sing,lex:esse,
           type:p_f,kind:std,mood:participle,person:3]).
% dative masc sing
lex(futuro,p_f,[pos:p_f,txt:futuro , case:dat, gender:masc, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% ablative masc sing
lex(futuro,p_f,[pos:p_f,txt:futuro , case:abl, gender:masc, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).

% nominative fem sing
lex(futura,p_f,[pos:p_f,txt:futura , case:nom, gender:fem, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% accusative fem sing
lex(futuram,p_f,[pos:p_f,txt:futuram, case:acc, gender:fem, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% genitive fem sing
lex(futurae,p_f,[pos:p_f,txt:futurae, case:gen, gender:fem, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% dative fem sing
lex(futurae,p_f,[pos:p_f,txt:futurae , case:dat, gender:fem, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% ablative fem sing
lex(futura,p_f,[pos:p_f,txt:futura, case:abl, gender:fem, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).

% nominative n sing
lex(futurum,p_f,[pos:p_f,txt:futurum , case:nom, gender:neuter, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% accusative n sing
lex(futurum,p_f,[pos:p_f,txt:futurum , case:acc, gender:neuter, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% genitive n sing
lex(futuri,p_f,[pos:p_f,txt:futuri , case:gen, gender:neuter, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% dative n sing
lex(futuro,p_f,[pos:p_f,txt:futuro , case:dat, gender:neuter, number:sing,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% ablative n sing
lex(futuro,p_f,[pos:p_f,txt:futuro , case:abl, gender:neuter, number:sing,lex:esse,
       type:p_f,kind:std,mood:participle,person:3]).

% PLURAL

% nominative masc pl
lex(futuri,p_f,[pos:p_f,txt:futuri , case:nom, gender:masc, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% accusative masc pl
lex(futuros,p_f,[pos:p_f,txt:futuros , case:acc, gender:masc, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% genitive masc pl
lex(futurorum,p_f,[pos:p_f,txt:futurorum , case:gen, gender:masc, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% dative masc pl
lex(futuris,p_f,[pos:p_f,txt:futuris , case:dat, gender:masc, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% ablative masc pl
lex(futuris,p_f,[pos:p_f,txt:futuris , case:abl, gender:masc, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).

% nominative fem pl
lex(futurae,p_f,[pos:p_f,txt:futurae , case:nom, gender:fem, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% accusative fem pl
lex(futuras,p_f,[pos:p_f,txt:futuras , case:acc, gender:fem, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% genitive fem pl
lex(futurarum,p_f,[pos:p_f,txt:futurarum , case:gen, gender:fem, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% dative fem pl
lex(futuris,p_f,[pos:p_f,txt:futuris , case:dat, gender:fem, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% ablative fem pl
lex(futuris,p_f,[pos:p_f,txt:futuris , case:abl, gender:fem, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).

% nominative n pl
lex(futura,p_f,[pos:p_f,txt:futura , case:nom, gender:neuter, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% accusative n pl
lex(futura,p_f,[pos:p_f,txt:futura , case:acc, gender:neuter, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% genitive n pl
lex(futurorum,p_f,[pos:p_f,txt:futurorum , case:gen, gender:neuter, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% dative n pl
lex(futuris,p_f,[pos:p_f,txt:futuris , case:dat, gender:neuter, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).
% ablative n pl
lex(futuris,p_f,[pos:p_f,txt:futuris , case:abl, gender:neuter, number:pl,lex:esse,
        type:p_f,kind:std,mood:participle,person:3]).




% esse et fore
%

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



% iri
%

lex(iri, v, 
      [pos:v, class:v_ire, type:nonfinite, lex:ire, voice:pass, txt:iri, 
       tense:future, kind:std, mood:infinitive, number:_, person:_]).



% imperative
%

% present

% second person singular pr tense imp
lex(es,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:es ,tense:present,kind:std,mood:imperative,
                   number:sing,person:2]).

% second person plural pr tense imp
lex(este,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:este,tense:present,kind:std,mood:imperative,
                   number:pl,person:2]).

% future

% second person singular future tense imp
lex(esto,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:esto ,tense:future,kind:std,mood:imperative,
                   number:sing,person:2]).

% second person plural future tense imp
lex(estote,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:estote,tense:future,kind:std,mood:imperative,
                   number:pl,person:2]).


% third person singular future tense imp
lex(esto,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:esto,tense:future,kind:std,mood:imperative,
                   number:sing,person:3]).

% third person plural future tense imp
lex(sunto,v,[pos:v,class:v_esse,type:finite,lex:esse,
                   voice:act,txt:sunto,tense:future,kind:std,mood:imperative,
                   number:pl,person:3]).








% IMPERSONAL VERBS
%

macro_imp :-

verb([v(imp,Lex,V3sg,V3sgsubj,V3sgimpft,V3sgfut,V3sgimpfts,Inf,RootPft)],Class,Kind),

verb_endings(imp,Pft,PftInf,Ppfi,Fpfis,Ppfs),

atom_concat(RootPft,Pft,V3sgpft),
atom_concat(RootPft,PftInf,Infp),
atom_concat(RootPft,Ppfi,V3sgppfti),
atom_concat(RootPft,Fpfis,V3sgFpfis),
atom_concat(RootPft,Ppfs,V3sgppfts),

% indicative present
%
asserta(lex(V3sg,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sg ,tense:present,kind:std,mood:indicative,
                  number:_,person:_])),
% subjunctive present
%
asserta(lex(V3sgsubj,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgsubj ,tense:present,kind:std,mood:subjunctive,
                  number:_,person:_])),
% indicative imperfect
%
asserta(lex(V3sgimpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpft ,tense:imperfect,kind:std,mood:indicative,
                  number:_,person:_])),
% indicative future
%
asserta(lex(V3sgfut,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgfut ,tense:future,kind:std,mood:indicative,
                  number:_,person:_])),
% subjunctive imperfect
%
asserta(lex(V3sgimpfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgimpfts ,tense:imperfect,kind:std,mood:subjunctive,
                  number:_,person:_])),
% infinitive present
%
asserta(lex(Inf,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:act,txt:Inf ,tense:present,kind:std,mood:infinitive,
                   number:_,person:_])),
% indicative perfect
%
asserta(lex(V3sgpft,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgpft ,tense:perfect,kind:std,mood:indicative,
                  number:_,person:_])),
% perfect infinitive
%
asserta(lex(Infp,v,[pos:v,class:Class,type:nonfinite,lex:Lex,
                   voice:act,txt:Infp,tense:past,kind:std,mood:infinitive,
                   number:_,person:_])),
% subjunctive perfect active
%
asserta(lex(V3sgFpfis,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgFpfis ,tense:perfect,kind:std,mood:subjunctive,
                  number:_,person:_])),
% future perfect indicative active
%
asserta(lex(V3sgFpfis,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgFpfis ,tense:future_perfect,kind:std,mood:indicative,
                  number:_,person:_])),
% subjunctive pluperfect active
%
asserta(lex(V3sgppfts,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgppfts ,tense:pluperfect,kind:std,mood:subjunctive,
                  number:_,person:_])),
% pluperfect indicative active
%
asserta(lex(V3sgppfti,v,[pos:v,class:Class,type:finite,lex:Lex,
                  voice:act,txt:V3sgppfti ,tense:pluperfect,kind:std,mood:indicative,
                  number:_,person:_])),



fail.

macro_imp.






%
% IRREGULAR VERBS (VERY SKETCHY)
%


%
% FERRE
%

% indicative present
%

% third person singular present tense
lex(fert,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:fert ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl present tense
lex(ferunt,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferunt ,tense:present,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular present tense
lex(fero,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:fero ,tense:present,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular present tense
lex(fers,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:fers ,tense:present,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural present tense
lex(ferimus,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferimus ,tense:present,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural present tense
lex(fertis,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:fertis ,tense:present,kind:std,mood:indicative,
                   number:pl,person:2]).

% subjunctive present
%

% third person singular present tense
lex(ferat,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferat ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person pl present tense
lex(ferant,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferant ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% first person singular present tense
lex(feram,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:feram,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% second person singular present tense
lex(feras,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:feras ,tense:present,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% first person plural present tense
lex(feramus,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:feramus ,tense:present,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural present tense
lex(feratis,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:feratis ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:2]).

% subjunctive present passive
%

% third person singular present tense
lex(feratur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:feratur ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person pl present tense
lex(ferantur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferantur ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% first person singular present tense
lex(ferar,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferar,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% second person singular present tense
lex(feraris,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:feraris ,tense:present,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% first person plural present tense
lex(feramur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:feramur,tense:present,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural present tense
lex(feramini,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:feramini,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:2]).

% indicative future
%

% third person singular 
lex(feret,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:feret ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(ferent,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferent ,tense:future,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(feram,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:feram,tense:future,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(feres,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:feres ,tense:future,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(feremus,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:feremus ,tense:future,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(feretis,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:feretis ,tense:future,kind:std,mood:indicative,
                   number:pl,person:2]).

% indicative future passive
%

% third person singular 
lex(feretur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:feretur ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(ferentur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferentur ,tense:future,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(ferar,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferar,tense:future,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(fereris,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:fereris ,tense:future,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(feremur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:feremur ,tense:future,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(feremini,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:feremini ,tense:future,kind:std,mood:indicative,
                   number:pl,person:2]).

% indicative imperfect
%

% third person singular 
lex(ferebat,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferebat ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(ferebant,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferebant ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(ferebam,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferebam,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(ferebas,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferebas ,tense:imperfect,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(ferebamus,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferebamus ,tense:imperfect,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(ferebatis,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferebatis ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:2]).

% indicative imperfect passive
%

% third person singular 
lex(ferebatur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferebatur ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(ferebantur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferebantur ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(ferebar,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferebar,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(ferebaris,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferebaris ,tense:imperfect,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(ferebamur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferebamur ,tense:imperfect,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(ferebamini,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferebamini ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:2]).


% subjunctive imperfect
%

% third person singular 
lex(ferret,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferret ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person pl 
lex(ferrent,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferrent ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% first person singular 
lex(ferrem,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferrem,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% second person singular 
lex(ferres,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferres ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% first person plural 
lex(ferremus,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:act,txt:ferremus ,tense:imperfect,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural 
lex(ferretis,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferretis ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:2]).

% subjunctive imperfect passive
%

% third person singular 
lex(ferretur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferretur ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person pl 
lex(ferrentur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferrentur ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% first person singular 
lex(ferrer,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferrer,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% second person singular 
lex(ferreris,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferreris ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% first person plural 
lex(ferremur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferremur ,tense:imperfect,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural 
lex(ferremini,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferremini ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:2]).

% indicative present passive 
%

% third person singular present tense passive
lex(fertur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:fertur ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl present tense
lex(feruntur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:feruntur ,tense:present,kind:std,mood:indicative,
                   number:pl,person:3]).
% second person singular present tense passive
lex(ferris,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:ferris ,tense:present,kind:std,mood:indicative,
                  number:sing,person:2]).
% second person pl present tense
lex(ferimini,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferimini ,tense:present,kind:std,mood:indicative,
                   number:pl,person:2]).
% first person singular present tense passive
lex(feror,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:pass,txt:feror ,tense:present,kind:std,mood:indicative,
                  number:sing,person:1]).
% first person pl present tense
lex(ferimur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:pass,txt:ferimur ,tense:present,kind:std,mood:indicative,
                   number:pl,person:1]).

% impersonal
%

% third person singular present tense impersonal
lex(fertur,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                  voice:impersonal,txt:fertur ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3]).

% infinitive
%

lex(ferre,v,[pos:v,class:v_ferre,type:nonfinite,lex:ferre,
                   voice:act,txt:ferre,tense:present,kind:std,mood:infinitive,
                   number:Nb,person:P]).
lex(ferri,v,[pos:v,class:v_ferre,type:nonfinite,lex:ferre,
                   voice:pass,txt:ferri,tense:present,kind:std,mood:infinitive,
                   number:Nb,person:P]).

% gerunds
%

% gerund -UM
lex(ferendum,v,[pos:v,class:v_ferre,type:gerund,lex:ferre,
                  txt:ferendum, kind:std,mood:gerund,
                  person:3,case:acc]).
% gerund -I
lex(ferendi,v,[pos:v,class:v_ferre,type:gerund,lex:ferre,
                  txt:ferendi, kind:std,mood:gerund,
                  person:3,case:gen]).

% gerund -O
lex(ferendo,v,[pos:v,class:v_ferre,type:gerund,lex:ferre,
                  txt:ferendo, kind:std,mood:gerund,
                  person:3,case:abl]).

% gerundives

% nominative masc sing
lex(ferendus,gdiv,[pos:gdiv,txt:ferendus ,case:nom, gender:masc, number:sing,lex:ferre,
            class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).

% accusative masc sing
lex(ferendum,gdiv,[pos:gdiv,txt:ferendum , case:acc, gender:masc, number:sing,lex:ferre,
            class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% genitive masc sing
lex(ferendi,gdiv,[pos:gdiv,txt:ferendi , case:gen, gender:masc, number:sing,lex:ferre,
           class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% dative masc sing
lex(ferendo,gdiv,[pos:gdiv,txt:ferendo , case:dat, gender:masc, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% ablative masc sing
lex(ferendo,gdiv,[pos:gdiv,txt:ferendo , case:abl, gender:masc, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).

% nominative fem sing
lex(ferenda,gdiv,[pos:gdiv,txt:ferenda , case:nom, gender:fem, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% accusative fem sing
lex(ferendam,gdiv,[pos:gdiv,txt:ferendam , case:acc, gender:fem, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% genitive fem sing
lex(ferendae,gdiv,[pos:gdiv,txt:ferendae , case:gen, gender:fem, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% dative fem sing
lex(ferendae,gdiv,[pos:gdiv,txt:ferendae, case:dat, gender:fem, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% ablative fem sing
lex(ferenda,gdiv,[pos:gdiv,txt:ferenda , case:abl, gender:fem, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).

% nominative n sing
lex(ferendum,gdiv,[pos:gdiv,txt:ferendum, case:nom, gender:neuter, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% accusative n sing
lex(ferendum,gdiv,[pos:gdiv,txt:ferendum , case:acc, gender:neuter, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% genitive n sing
lex(ferendi,gdiv,[pos:gdiv,txt:ferendi , case:gen, gender:neuter, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% dative n sing
lex(ferendo,gdiv,[pos:gdiv,txt:ferendo , case:dat, gender:neuter, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% ablative n sing
lex(ferendo,gdiv,[pos:gdiv,txt:ferendo , case:abl, gender:neuter, number:sing,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).

% PLURAL

% nominative masc pl
lex(ferendi,gdiv,[pos:gdiv,txt:ferendi , case:nom, gender:masc, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% accusative masc pl
lex(ferendos,gdiv,[pos:gdiv,txt:ferendos , case:acc, gender:masc, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% genitive masc pl
lex(ferendorum,gdiv,[pos:gdiv,txt:ferendorum , case:gen, gender:masc, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% dative masc pl
lex(ferendis,gdiv,[pos:gdiv,txt:ferendis , case:dat, gender:masc, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% ablative masc pl
lex(ferendis,gdiv,[pos:gdiv,txt:ferendis , case:abl, gender:masc, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).

% nominative fem pl
lex(ferendae,gdiv,[pos:gdiv,txt:ferendae , case:nom, gender:fem, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% accusative fem pl
lex(ferendas,gdiv,[pos:gdiv,txt:ferendas , case:acc, gender:fem, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% genitive fem pl
lex(ferendarum,gdiv,[pos:gdiv,txt:ferendarum , case:gen, gender:fem, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% dative fem pl
lex(ferendis,gdiv,[pos:gdiv,txt:ferendis , case:dat, gender:fem, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% ablative fem pl
lex(ferendis,gdiv,[pos:gdiv,txt:ferendis , case:abl, gender:fem, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).

% nominative n pl
lex(ferenda,gdiv,[pos:gdiv,txt:ferenda , case:nom, gender:neuter, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% accusative n pl
lex(ferenda,gdiv,[pos:gdiv,txt:ferenda, case:acc, gender:neuter, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% genitive n pl
lex(ferendorum,gdiv,[pos:gdiv,txt:ferendorum, case:gen, gender:neuter, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% dative n pl
lex(ferendis,gdiv,[pos:gdiv,txt:ferendis , case:dat, gender:neuter, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).
% ablative n pl
lex(ferendis,gdiv,[pos:gdiv,txt:ferendis , case:abl, gender:neuter, number:pl,lex:ferre,
        class:v_ferre,type:gdiv,kind:std,mood:gerund,person:3]).




% imperative
%

% present

% second person singular pr tense imp
lex(fer,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:fer ,tense:present,kind:std,mood:imperative,
                   number:sing,person:2]).
% second person plural pr tense imp
lex(ferte,v,[pos:v,class:v_ferre,type:finite,lex:ferre,
                   voice:act,txt:ferte,tense:present,kind:std,mood:imperative,
                   number:pl,person:2]).

% present participle
%

% SING

% nominative masc fem neuter sing
lex(ferens,p_pr,[pos:p_pr,txt:ferens ,case:nom, gender:_, number:sing,lex:ferre,
            class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% accusative neuter sg
lex(ferens,p_pr,[pos:p_pr,txt:ferens ,case:acc, gender:neuter, number:sing,lex:ferre,
            class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% accusative masc fem sing
lex(ferentem,p_pr,[pos:p_pr,txt:ferentem , case:acc, gender:or([masc,fem]), number:sing,lex:ferre,
            class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% genitive g3 sg
lex(ferentis,p_pr,[pos:p_pr,txt:ferentis, case:gen, gender:_, number:sing,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% dative g3 sg
lex(ferenti,p_pr,[pos:p_pr,txt:ferenti, case:dat, gender:_, number:sing,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% ablative g3 sg ending in -i
lex(ferenti,p_pr,[pos:p_pr,txt:ferenti, case:abl, gender:_, number:sing,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3,typeabl:i]).
% ablative g3 sg ending in -e
lex(ferente,p_pr,[pos:p_pr,txt:ferente, case:abl, gender:_, number:sing,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3,typeabl:e]).

% PLURAL

% nominative masc fem pl
lex(ferentes,p_pr,[pos:p_pr,txt:ferentes, case:nom, gender:or([masc,fem]), number:pl,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% accusative masc fem pl
lex(ferentes,p_pr,[pos:p_pr,txt:ferentes, case:acc, gender:or([masc,fem]), number:pl,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% nominative neuter pl
lex(ferentia,p_pr,[pos:p_pr,txt:ferentia, case:nom, gender:neuter, number:pl,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% accusative neuter pl
lex(ferentia,p_pr,[pos:p_pr,txt:ferentia, case:acc, gender:neuter, number:pl,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% genitive g3 pl
lex(ferentium,p_pr,[pos:p_pr,txt:ferentium, case:gen, gender:_, number:pl,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% dative g3 pl
lex(ferentibus,p_pr,[pos:p_pr,txt:ferentibus, case:dat, gender:_, number:pl,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).
% ablative g3 pl
lex(ferentibus,p_pr,[pos:p_pr,txt:ferentibus, case:abl, gender:_, number:pl,lex:ferre,
           class:v_ferre,type:p_pr,kind:std,mood:participle,person:3]).







%
% IRE
%

% indicative present
%

% third person singular present tense
lex(it,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:it ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl present tense
lex(eunt,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:eunt ,tense:present,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular present tense
lex(eo,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:eo ,tense:present,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular present tense
lex(is,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:is ,tense:present,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural present tense
lex(imus,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:imus ,tense:present,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural present tense
lex(itis,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:itis ,tense:present,kind:std,mood:indicative,
                   number:pl,person:2]).


% subjunctive present
%

% third person singular present tense
lex(eat,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:eat ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person pl present tense
lex(eant,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:eant ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% first person singular present tense
lex(eam,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:eam ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% second person singular present tense
lex(eas,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:eas ,tense:present,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% first person plural present tense
lex(eamus,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:eamus ,tense:present,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural present tense
lex(eatis,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:eatis ,tense:present,kind:std,mood:subjunctive,
                   number:pl,person:2]).


% indicative imperfect
%

% third person singular 
lex(ibat,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:ibat ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(ibant,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ibant ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(ibam,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:ibam ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(ibas,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ibas ,tense:imperfect,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(ibamus,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:ibamus ,tense:imperfect,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(ibatis,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ibatis ,tense:imperfect,kind:std,mood:indicative,
                   number:pl,person:2]).


% indicative future
%

% third person singular 
lex(ibit,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:ibit ,tense:future,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl 
lex(ibunt,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ibunt ,tense:future,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular 
lex(ibo,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:ibo ,tense:future,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular 
lex(ibis,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ibis ,tense:future,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural 
lex(ibimus,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:ibimus ,tense:future,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural 
lex(ibitis,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ibitis ,tense:future,kind:std,mood:indicative,
                   number:pl,person:2]).

% subjunctive imperfect
%

% third person singular 
lex(iret,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:iret ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% third person pl 
lex(irent,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:irent ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:3]).
% first person singular 
lex(irem,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:irem ,tense:imperfect,kind:std,mood:subjunctive,
                  number:sing,person:1]).
% second person singular 
lex(ires,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ires ,tense:imperfect,kind:std,mood:subjunctive,
                   number:sing,person:2]).
% first person plural 
lex(iremus,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:act,txt:iremus ,tense:imperfect,kind:std,mood:subjunctive,
                  number:pl,person:1]).
% second person plural 
lex(iretis,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:iretis ,tense:imperfect,kind:std,mood:subjunctive,
                   number:pl,person:2]).

% impersonal third person
%

% third person singular present tense impersonal
lex(itur,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:impersonal,txt:itur ,tense:present,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person singular imperfect tense impersonal
lex(ibatur,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:impersonal,txt:ibatur ,tense:imperfect,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person singular present tense impersonal subjunctive
lex(eatur,v,[pos:v,class:v_ire,type:finite,lex:ire,
                  voice:impersonal,txt:eatur ,tense:present,kind:std,mood:subjunctive,
                  number:sing,person:3]).
% supine                                  % amatum
lex(itum,v,[pos:v,class:v_ire,type:supine,lex:ire,
                  txt:itum ,kind:std,mood:supine,
                  person:3,case:_]).
% gerund -UM
lex(eundum,v,[pos:v,class:v_ire,type:gerund,lex:ire,
                  txt:eundum, kind:std,mood:gerund,
                  person:3,case:acc]).
% gerund -I
lex(eundi,v,[pos:v,class:v_ire,type:gerund,lex:ire,
                  txt:eundi, kind:std,mood:gerund,
                  person:3,case:gen]).

% gerund -O
lex(eundo,v,[pos:v,class:v_ire,type:gerund,lex:ire,
                  txt:eundo, kind:std,mood:gerund,
                  person:3,case:abl]).


% infinitive
%

lex(ire,v,[pos:v,class:v_ire,type:nonfinite,lex:ire,
                   voice:act,txt:ire,tense:present,kind:std,mood:infinitive,
                   number:Nb,person:P]).

% imperative
%

% present

% second person singular pr tense imp
lex(i,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:i ,tense:present,kind:std,mood:imperative,
                   number:sing,person:2]).
% second person plural pr tense imp
lex(ite,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:ite,tense:present,kind:std,mood:imperative,
                   number:pl,person:2]).

% present participle
%

% SING

% nominative masc fem neuter sing
lex(iens,p_pr,[pos:p_pr,txt:iens ,case:nom, gender:_, number:sing,lex:ire,
            class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% accusative neuter sg
lex(iens,p_pr,[pos:p_pr,txt:iens ,case:acc, gender:neuter, number:sing,lex:ire,
            class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% accusative masc fem sing
lex(euntem,p_pr,[pos:p_pr,txt:euntem , case:acc, gender:or([masc,fem]), number:sing,lex:ire,
            class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% genitive g3 sg
lex(euntis,p_pr,[pos:p_pr,txt:euntis, case:gen, gender:_, number:sing,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% dative g3 sg
lex(eunti,p_pr,[pos:p_pr,txt:eunti, case:dat, gender:_, number:sing,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% ablative g3 sg ending in -i
lex(eunti,p_pr,[pos:p_pr,txt:eunti, case:abl, gender:_, number:sing,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3,typeabl:i]).
% ablative g3 sg ending in -e
lex(eunte,p_pr,[pos:p_pr,txt:eunte, case:abl, gender:_, number:sing,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3,typeabl:e]).

% PLURAL

% nominative masc fem pl
lex(euntes,p_pr,[pos:p_pr,txt:euntes, case:nom, gender:or([masc,fem]), number:pl,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% accusative masc fem pl
lex(euntes,p_pr,[pos:p_pr,txt:euntes, case:acc, gender:or([masc,fem]), number:pl,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% nominative neuter pl
lex(euntia,p_pr,[pos:p_pr,txt:euntia, case:nom, gender:neuter, number:pl,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% accusative neuter pl
lex(euntia,p_pr,[pos:p_pr,txt:euntia, case:acc, gender:neuter, number:pl,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% genitive g3 pl
lex(euntium,p_pr,[pos:p_pr,txt:euntium, case:gen, gender:_, number:pl,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% dative g3 pl
lex(euntibus,p_pr,[pos:p_pr,txt:euntibus, case:dat, gender:_, number:pl,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).
% ablative g3 pl
lex(euntibus,p_pr,[pos:p_pr,txt:euntibus, case:abl, gender:_, number:pl,lex:ire,
           class:v_ire,type:p_pr,kind:std,mood:participle,person:3]).


% special forms second person perfect
%

% second person singular pft tense
lex(isti,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:isti ,tense:perfect,kind:std,mood:indicative,
                   number:sing,person:2]).

% second person plural pft tense
lex(istis,v,[pos:v,class:v_ire,type:finite,lex:ire,
                   voice:act,txt:istis ,tense:perfect,kind:std,mood:indicative,
                    number:pl,person:2]).








%
% MEMINI
%

% perfect indicative active
%

% third person singular pft tense
lex(meminit,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                  voice:act,txt:meminit ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:3]).
% third person pl pft tense
lex(meminerunt,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                   voice:act,txt:meminerunt ,tense:perfect,kind:std,mood:indicative,
                   number:pl,person:3]).
% third person pl pft tense second form
lex(meminere,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                   voice:act,txt:meminere ,tense:perfect,kind:std,mood:indicative,
                   number:pl,person:3]).
% first person singular pft tense
lex(memini,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                  voice:act,txt:memini,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:1]).
% second person singular pft tense
lex(meministi,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                   voice:act,txt:meministi ,tense:perfect,kind:std,mood:indicative,
                   number:sing,person:2]).
% first person plural pft tense
lex(meminimus,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                  voice:act,txt:meminimus ,tense:perfect,kind:std,mood:indicative,
                  number:pl,person:1]).
% second person plural pft tense
lex(meministis,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                   voice:act,txt:meministis,tense:perfect,kind:std,mood:indicative,
                    number:pl,person:2]).

% infinitive
%

lex(meminisse,v,[pos:v,class:tr_cod,type:nonfinite,lex:memini,
                  voice:act,txt:meminisse ,tense:perfect,kind:std,mood:infinitive,
                  number:_,person:_]).

% imperative
%

% future

% second person singular future tense imp
lex(memento,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                   voice:act,txt:memento ,tense:future,kind:std,mood:imperative,
                   number:sing,person:2]).
% second person plural future tense imp
lex(mementote,v,[pos:v,class:tr_cod,type:finite,lex:memini,
                   voice:act,txt:mementote,tense:future,kind:std,mood:imperative,
                   number:pl,person:2]).





%%%%%%%%%%%%%
% ADJECTIVES
%%%%%%%%%%%%%



% bonus, bona, bonum
declension_endings(adj,1,
                 [_NIL,um,i,o,o,
                  a,am,ae,ae,a,
                  um,um,i,o,o,
                  i,os,orum,is,is,
                 ae,as,arum,is,is,
                 a,a,orum,is,is]).

% superlatives:
declension_endings(adj,sup,
                 [us,um,i,o,o,
                  a,am,ae,ae,a,
                  um,um,i,o,o,
                  i,os,orum,is,is,
                 ae,as,arum,is,is,
                 a,a,orum,is,is,e]).

% comparatives:
declension_endings(adj,comp,
                  [ior,iorem,ioris,iori,iore,
                   ius,ius,ioris,iori,iori,
                  iores,iores,iorum,ioribus,ioribus,
                  iora,iora,iorum,ioribus,ioribus]).

% unus, unius, uni
declension_endings(adj,a1,
                 [_NIL,um,ius,i,o,
                  a,am,ius,i,a,
                  um,um,ius,i,o,
                  i,os,orum,is,is,
                 ae,as,arum,is,is,
                 a,a,orum,is,is]).

% fortis, fortis, forte
declension_endings(adj,2,
                  [_NIL,em,is,i,i,
                   e,e,is,i,i,
                  es,es,is,ium,ibus,ibus,
                  ia,ia,ium,ibus,ibus]).

% vetus
declension_endings(adj,b2,
                  [_NIL,em,is,i,e,
                   NIL,NIL,is,i,e,
                  es,es,um,ibus,ibus,
                  a,a,um,ibus,ibus]).

% ingens, ingens, ingens
declension_endings(adj,a2,
                  [_NIL,em,is,i,i,
                   _NIL,_NIL,is,i,i,
                  es,es,ium,ibus,ibus,
                  ia,ia,ium,ibus,ibus]).

% present participle
declension_endings(partpr,[em,is,i,i,e,es,es,ia,ia,ium,ibus,ibus]).

% NOUNS
%

% regina
declension_endings(n,1,fem,[a,am,ae,ae,a,
                     ae,as,arum,is,is]).

% dominus
declension_endings(n,2,masc,[us,um,i,o,o,
                     i,os,orum,is,is]).

% templum
declension_endings(n,2,neuter,[um,um,i,o,o,
                       a,a,orum,is,is]).


% ratio
declension_endings(n,3,mf,[_NIL,em,is,i,e,
                  es,es,ibus,ibus]).

% flumen
declension_endings(n,3,neuter,[_NIL,_NIL,is,i,e,
                       a,a,ibus,ibus]).

% exercitus
declension_endings(n,4,mf,[_NIL,um,us,ui,u,
                  us,us,uum,ibus,ibus]).

% res
declension_endings(n,5,mf,[es,em,ei,ei,e,
                   es,es,erum,ebus,ebus]).

%

% COMPARATIVES AND SUPERLATIVES
%

macro_adj_all :-
adj(FNmsg,Root,_,Type,N,[Comp,Sup],Sem),

% superlatives:
declension_endings(adj,sup,
                 [Nmsgs,Acmsgs,Genmsgs,Datmsgs,Ablmsgs,
                  Nfsgs,Acfsgs,Genfsgs,Datfsgs,Ablfsgs,
                  Nnsgs,Acnsgs,Gennsgs,Datnsgs,Ablnsgs,
                  Nmpls,Acmpls,Genmpls,Datmpls,Ablmpls,
                  Nfpls,Acfpls,Genfpls,Datfpls,Ablfpls,
                  Nnpls,Acnpls,Gennpls,Datnpls,Ablnpls,Adverb]),

% comparatives:
declension_endings(adj,comp,
                  [Nmfsgc,Acmfsgc,Genmfsgc,Datmfsgc,Ablmfsgc,
                    Nnsgc,Acnsgc,Gennsgc,Datnsgc,Ablnsgc,
                  Nmfplc,Acmfplc,Genmfplc,Datmfplc,Ablmfplc,
                  Nnplc,Acnplc,Gennplc,Datnplc,Ablnplc]),


ifthen(Sup \= xxx,

(atom_concat(Sup,Nmsgs,FNmsgs),
atom_concat(Sup,e,FVmsgs),
atom_concat(Sup,Acmsgs,FAcmsgs),
atom_concat(Sup,Genmsgs,FGenmsgs),
atom_concat(Sup,Datmsgs,FDatmsgs),
atom_concat(Sup,Ablmsgs,FAblmsgs),
atom_concat(Sup,Nfsgs,FNfsgs),
atom_concat(Sup,Acfsgs,FAcfsgs),
atom_concat(Sup,Genfsgs,FGenfsgs),
atom_concat(Sup,Datfsgs,FDatfsgs),
atom_concat(Sup,Ablfsgs,FAblfsgs),
atom_concat(Sup,Nnsgs,FNnsgs),
atom_concat(Sup,Acnsgs,FAcnsgs),
atom_concat(Sup,Gennsgs,FGennsgs),
atom_concat(Sup,Datnsgs,FDatnsgs),
atom_concat(Sup,Ablnsgs,FAblnsgs),
atom_concat(Sup,Nmpls,FNmpls),
atom_concat(Sup,Acmpls,FAcmpls),
atom_concat(Sup,Genmpls,FGenmpls),
atom_concat(Sup,Datmpls,FDatmpls),
atom_concat(Sup,Ablmpls,FAblmpls),
atom_concat(Sup,Nfpls,FNfpls),
atom_concat(Sup,Acfpls,FAcfpls),
atom_concat(Sup,Genfpls,FGenfpls),
atom_concat(Sup,Datfpls,FDatfpls),
atom_concat(Sup,Ablfpls,FAblfpls),
atom_concat(Sup,Nnpls,FNnpls),
atom_concat(Sup,Acnpls,FAcnpls),
atom_concat(Sup,Gennpls,FGennpls),
atom_concat(Sup,Datnpls,FDatnpls),
atom_concat(Sup,Ablnpls,FAblnpls),
atom_concat(Sup,Adverb,FAdverb),

% SUPERLATIVES

% SING

% nominative masc sing
asserta(lex(FNmsgs,adj,[pos:adj,txt:FNmsgs,lex:FNmsg, type:Type,N, case:nom, gender:masc, number:sing, degree:sup,sem:Sem])),
% vocative masc sing
asserta(lex(FVmsgs,adj,[pos:adj,txt:FVmsgs,lex:FNmsg, type:Type,N, case:voc, gender:masc, number:sing, degree:sup,sem:Sem])),
% accusative masc sing
asserta(lex(FAcmsgs,adj,[pos:adj,txt:FAcmsgs,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:sing, degree:sup,sem:Sem])),
% genitive masc sing
asserta(lex(FGenmsgs,adj,[pos:adj,txt:FGenmsgs,lex:FNmsg,type:Type,N, case:gen, gender:masc, number:sing, degree:sup,sem:Sem])),
% dative masc sing
asserta(lex(FDatmsgs,adj,[pos:adj,txt:FDatmsgs,lex:FNmsg,type:Type,N, case:dat, gender:masc, number:sing, degree:sup,sem:Sem])),
% ablative masc sing
asserta(lex(FAblmsgs,adj,[pos:adj,txt:FAblmsgs,lex:FNmsg,type:Type,N, case:abl, gender:masc, number:sing, degree:sup,sem:Sem])),
% nominative fem sing
asserta(lex(FNfsgs,adj,[pos:adj,txt:FNfsgs,lex:FNmsg,type:Type,N, case:nom, gender:fem, number:sing, degree:sup,sem:Sem])),
% accusative fem sing
asserta(lex(FAcfsgs,adj,[pos:adj,txt:FAcfsgs,lex:FNmsg,type:Type,N, case:acc, gender:fem, number:sing, degree:sup,sem:Sem])),
% genitive fem sing
asserta(lex(FGenfsgs,adj,[pos:adj,txt:FGenfsgs,lex:FNmsg, type:Type,N,case:gen, gender:fem, number:sing, degree:sup,sem:Sem])),
% dative fem sing
asserta(lex(FDatfsgs,adj,[pos:adj,txt:FDatfsgs,lex:FNmsg, type:Type,N,case:dat, gender:fem, number:sing, degree:sup,sem:Sem])),
% ablative fem sing
asserta(lex(FAblfsgs,adj,[pos:adj,txt:FAblfsgs,lex:FNmsg, type:Type,N,case:abl, gender:fem, number:sing, degree:sup,sem:Sem])),
% nominative n sing
asserta(lex(FNnsgs,adj,[pos:adj,txt:FNnsgs,lex:FNmsg, type:Type,N,case:nom, gender:neuter, number:sing, degree:sup,sem:Sem])),
% accusative n sing
asserta(lex(FAcnsgs,adj,[pos:adj,txt:FAcnsgs,lex:FNmsg, type:Type,N,case:acc, gender:neuter, number:sing, degree:sup,sem:Sem])),
% genitive n sing
asserta(lex(FGennsgs,adj,[pos:adj,txt:FGennsgs,lex:FNmsg,type:Type,N, case:gen, gender:neuter, number:sing, degree:sup,sem:Sem])),
% dative n sing
asserta(lex(FDatnsgs,adj,[pos:adj,txt:FDatnsgs,lex:FNmsg,type:Type,N, case:dat, gender:neuter, number:sing, degree:sup,sem:Sem])),
% ablative n sing
asserta(lex(FAblnsgs,adj,[pos:adj,txt:FAblnsgs,lex:FNmsg,type:Type,N, case:abl, gender:neuter, number:sing, degree:sup,sem:Sem])),


% PLURAL

% nominative masc pl
asserta(lex(FNmpls,adj,[pos:adj,txt:FNmpls,lex:FNmsg,type:Type,N, case:nom, gender:masc, number:pl, degree:sup,sem:Sem])),
% accusative masc pl
asserta(lex(FAcmpls,adj,[pos:adj,txt:FAcmpls,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:pl, degree:sup,sem:Sem])),
% genitive masc pl
asserta(lex(FGenmpls,adj,[pos:adj,txt:FGenmpls,lex:FNmsg, type:Type,N, case:gen, gender:masc, number:pl, degree:sup,sem:Sem])),
% dative masc pl
asserta(lex(FDatmpls,adj,[pos:adj,txt:FDatmpls,lex:FNmsg, type:Type,N, case:dat, gender:masc, number:pl, degree:sup,sem:Sem])),
% ablative masc pl
asserta(lex(FAblmpls,adj,[pos:adj,txt:FAblmpls,lex:FNmsg, type:Type,N, case:abl, gender:masc, number:pl, degree:sup,sem:Sem])),
% nominative fem pl
asserta(lex(FNfpls,adj,[pos:adj,txt:FNfpls,lex:FNmsg, type:Type,N, case:nom, gender:fem, number:pl, degree:sup,sem:Sem])),
% accusative fem pl
asserta(lex(FAcfpls,adj,[pos:adj,txt:FAcfpls,lex:FNmsg, type:Type,N, case:acc, gender:fem, number:pl, degree:sup,sem:Sem])),
% genitive fem pl
asserta(lex(FGenfpls,adj,[pos:adj,txt:FGenfpls,lex:FNmsg, type:Type,N, case:gen, gender:fem, number:pl, degree:sup,sem:Sem])),
% dative fem pl
asserta(lex(FDatfpls,adj,[pos:adj,txt:FDatfpls,lex:FNmsg, type:Type,N, case:dat, gender:fem, number:pl, degree:sup,sem:Sem])),
% ablative fem pl
asserta(lex(FAblfpls,adj,[pos:adj,txt:FAblfpls,lex:FNmsg, type:Type,N, case:abl, gender:fem, number:pl, degree:sup,sem:Sem])),
% nominative n pl
asserta(lex(FNnpls,adj,[pos:adj,txt:FNnpls,lex:FNmsg, type:Type,N, case:nom, gender:neuter, number:pl, degree:sup,sem:Sem])),
% accusative n pl
asserta(lex(FAcnpls,adj,[pos:adj,txt:FAcnpls,lex:FNmsg, type:Type,N, case:acc, gender:neuter, number:pl, degree:sup,sem:Sem])),
% genitive n pl
asserta(lex(FGennpls,adj,[pos:adj,txt:FGennpls,lex:FNmsg, type:Type,N, case:gen, gender:neuter, number:pl, degree:sup,sem:Sem])),
% dative n pl
asserta(lex(FDatnpls,adj,[pos:adj,txt:FDatnpls,lex:FNmsg, type:Type,N, case:dat, gender:neuter, number:pl, degree:sup,sem:Sem])),
% adverb
asserta(lex(FAdverb,adv,[lex:FAdverb,pos:adv,type:vpbound, degree:sup, sem:manner])),
% ablative n pl
asserta(lex(FAblnpls,adj,[pos:adj,txt:FAblnpls,lex:FNmsg, type:Type,N, case:abl, gender:neuter, number:pl, degree:sup,sem:Sem])) )),


% COMPARATIVES
%

ifthen(Comp \= xxx,

(atom_concat(Comp,Nmfsgc,FNmfsgc),
atom_concat(Comp,Acmfsgc,FAcmfsgc),
atom_concat(Comp,Genmfsgc,FGenmfsgc),
atom_concat(Comp,Datmfsgc,FDatmfsgc),
atom_concat(Comp,Ablmfsgc,FAblmfsgc),

atom_concat(Comp,Nnsgc,FNnsgc),
atom_concat(Comp,Nnsgc,FCAdverb),
atom_concat(Comp,Acnsgc,FAcnsgc),
atom_concat(Comp,Gennsgc,FGennsgc),
atom_concat(Comp,Datnsgc,FDatnsgc),
atom_concat(Comp,Ablnsgc,FAblnsgc),

atom_concat(Comp,Nmfplc,FNmfplc),
atom_concat(Comp,Acmfplc,FAcmfplc),
atom_concat(Comp,Genmfplc,FGenmfplc),
atom_concat(Comp,Datmfplc,FDatmfplc),
atom_concat(Comp,Ablmfplc,FAblmfplc),

atom_concat(Comp,Nnplc,FNnplc),
atom_concat(Comp,Acnplc,FAcnplc),
atom_concat(Comp,Gennplc,FGennplc),
atom_concat(Comp,Datnplc,FDatnplc),
atom_concat(Comp,Ablnplc,FAblnplc),


% SING

% nominative masc fem sing
asserta(lex(FNmfsgc,adj,[pos:adj,txt:FNmfsgc,lex:FNmsg, type:Type,N, case:nom, gender:masc, number:sing, degree:comp,sem:Sem])),
% accusative masc fem sing
asserta(lex(FAcmfsgc,adj,[pos:adj,txt:FAcmfsgc,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:sing, degree:comp,sem:Sem])),
% genitive masc fem sing
asserta(lex(FGenmfsgc,adj,[pos:adj,txt:FGenmfsgc,lex:FNmsg,type:Type,N, case:gen, gender:masc, number:sing, degree:comp,sem:Sem])),
% dative masc fem sing
asserta(lex(FDatmfsgc,adj,[pos:adj,txt:FDatmfsgc,lex:FNmsg,type:Type,N, case:dat, gender:masc, number:sing, degree:comp,sem:Sem])),
% ablative masc fem sing
asserta(lex(FAblmfsgc,adj,[pos:adj,txt:FAblmfsgc,lex:FNmsg,type:Type,N, case:abl, gender:masc, number:sing, degree:comp,sem:Sem])),

% nominative masc fem sing
asserta(lex(FNmfsgc,adj,[pos:adj,txt:FNmfsgc,lex:FNmsg, type:Type,N, case:nom, gender:fem, number:sing, degree:comp,sem:Sem])),
% accusative masc fem sing
asserta(lex(FAcmfsgc,adj,[pos:adj,txt:FAcmfsgc,lex:FNmsg, type:Type,N,case:acc, gender:fem, number:sing, degree:comp,sem:Sem])),
% genitive masc fem sing
asserta(lex(FGenmfsgc,adj,[pos:adj,txt:FGenmfsgc,lex:FNmsg,type:Type,N, case:gen, gender:fem, number:sing, degree:comp,sem:Sem])),
% dative masc fem sing
asserta(lex(FDatmfsgc,adj,[pos:adj,txt:FDatmfsgc,lex:FNmsg,type:Type,N, case:dat, gender:fem, number:sing, degree:comp,sem:Sem])),
% ablative masc fem sing
asserta(lex(FAblmfsgc,adj,[pos:adj,txt:FAblmfsgc,lex:FNmsg,type:Type,N, case:abl, gender:fem, number:sing, degree:comp,sem:Sem])),


% nominative n sing
asserta(lex(FNnsgc,adj,[pos:adj,txt:FNnsgc,lex:FNmsg, type:Type,N,case:nom, gender:neuter, number:sing, degree:comp,sem:Sem])),
% adverb
asserta(lex(FCAdverb,adv,[lex:FCAdverb,pos:adv,type:vpbound,degree:comp,sem:_])),
% accusative n sing
asserta(lex(FAcnsgc,adj,[pos:adj,txt:FAcnsgc,lex:FNmsg, type:Type,N,case:acc, gender:neuter, number:sing, degree:comp,sem:Sem])),
% genitive n sing
asserta(lex(FGennsgc,adj,[pos:adj,txt:FGennsgc,lex:FNmsg,type:Type,N, case:gen, gender:neuter, number:sing, degree:comp,sem:Sem])),
% dative n sing
asserta(lex(FDatnsgc,adj,[pos:adj,txt:FDatnsgc,lex:FNmsg,type:Type,N, case:dat, gender:neuter, number:sing, degree:comp,sem:Sem])),
% ablative n sing
asserta(lex(FAblnsgc,adj,[pos:adj,txt:FAblnsgc,lex:FNmsg,type:Type,N, case:abl, gender:neuter, number:sing, degree:comp,sem:Sem])),


% PLURAL

% nominative masc fem pl
asserta(lex(FNmfplc,adj,[pos:adj,txt:FNmfplc,lex:FNmsg,type:Type,N, case:nom, gender:masc, number:pl, degree:comp,sem:Sem])),
% accusative masc fem pl
asserta(lex(FAcmfplc,adj,[pos:adj,txt:FAcmfplc,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:pl, degree:comp,sem:Sem])),
% genitive masc fem pl
asserta(lex(FGenmfplc,adj,[pos:adj,txt:FGenmfplc,lex:FNmsg, type:Type,N, case:gen, gender:masc, number:pl, degree:comp,sem:Sem])),
% dative masc fem pl
asserta(lex(FDatmfplc,adj,[pos:adj,txt:FDatmfplc,lex:FNmsg, type:Type,N, case:dat, gender:masc, number:pl, degree:comp,sem:Sem])),
% ablative masc fem pl
asserta(lex(FAblmfplc,adj,[pos:adj,txt:FAblmfplc,lex:FNmsg, type:Type,N, case:abl, gender:masc, number:pl, degree:comp,sem:Sem])),

% nominative masc fem pl
asserta(lex(FNmfplc,adj,[pos:adj,txt:FNmfplc,lex:FNmsg,type:Type,N, case:nom, gender:fem, number:pl, degree:comp,sem:Sem])),
% accusative masc fem pl
asserta(lex(FAcmfplc,adj,[pos:adj,txt:FAcmfplc,lex:FNmsg, type:Type,N,case:acc, gender:fem, number:pl, degree:comp,sem:Sem])),
% genitive masc fem pl
asserta(lex(FGenmfplc,adj,[pos:adj,txt:FGenmfplc,lex:FNmsg, type:Type,N, case:gen, gender:fem, number:pl, degree:comp,sem:Sem])),
% dative masc fem pl
asserta(lex(FDatmfplc,adj,[pos:adj,txt:FDatmfplc,lex:FNmsg, type:Type,N, case:dat, gender:fem, number:pl, degree:comp,sem:Sem])),
% ablative masc fem pl
asserta(lex(FAblmfplc,adj,[pos:adj,txt:FAblmfplc,lex:FNmsg, type:Type,N, case:abl, gender:fem, number:pl, degree:comp,sem:Sem])),



% nominative n pl
asserta(lex(FNnplc,adj,[pos:adj,txt:FNnplc,lex:FNmsg, type:Type,N, case:nom, gender:neuter, number:pl, degree:comp,sem:Sem])),
% accusative n pl
asserta(lex(FAcnplc,adj,[pos:adj,txt:FAcnplc,lex:FNmsg, type:Type,N, case:acc, gender:neuter, number:pl, degree:comp,sem:Sem])),
% genitive n pl
asserta(lex(FGennplc,adj,[pos:adj,txt:FGennplc,lex:FNmsg, type:Type,N, case:gen, gender:neuter, number:pl, degree:comp,sem:Sem])),
% dative n pl
asserta(lex(FDatnplc,adj,[pos:adj,txt:FDatnplc,lex:FNmsg, type:Type,N, case:dat, gender:neuter, number:pl, degree:comp,sem:Sem])),
% ablative n pl
asserta(lex(FAblnplc,adj,[pos:adj,txt:FAblnplc,lex:FNmsg, type:Type,N, case:abl, gender:neuter, number:pl, degree:comp,sem:Sem])) )),

fail.

macro_adj_all.

%

macro_adj_1 :-
adj(FNmsg,Root,1,Type,N,[Comp,Sup],Sem),
declension_endings(adj,1,[_,Acmsg,Genmsg,Datmsg,Ablmsg,
                  Nfsg,Acfsg,Genfsg,Datfsg,Ablfsg,
                  Nnsg,Acnsg,Gennsg,Datnsg,Ablnsg,
                  Nmpl,Acmpl,Genmpl,Datmpl,Ablmpl,
                  Nfpl,Acfpl,Genfpl,Datfpl,Ablfpl,
                  Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),


atom_concat(Root,Acmsg,FAcmsg),
ifthen(atom_concat(Part1,us,FNmsg),atom_concat(Root,e,FVocmsg)),
atom_concat(Root,Genmsg,FGenmsg),
atom_concat(Root,Datmsg,FDatmsg),
atom_concat(Root,Ablmsg,FAblmsg),
atom_concat(Root,Nfsg,FNfsg),
atom_concat(Root,Acfsg,FAcfsg),
atom_concat(Root,Genfsg,FGenfsg),
atom_concat(Root,Datfsg,FDatfsg),
atom_concat(Root,Ablfsg,FAblfsg),
atom_concat(Root,Nnsg,FNnsg),
atom_concat(Root,Acnsg,FAcnsg),
atom_concat(Root,Gennsg,FGennsg),
atom_concat(Root,Datnsg,FDatnsg),
atom_concat(Root,Ablnsg,FAblnsg),
atom_concat(Root,Nmpl,FNmpl),
atom_concat(Root,Acmpl,FAcmpl),
atom_concat(Root,Genmpl,FGenmpl),
atom_concat(Root,Datmpl,FDatmpl),
atom_concat(Root,Ablmpl,FAblmpl),
atom_concat(Root,Nfpl,FNfpl),
atom_concat(Root,Acfpl,FAcfpl),
atom_concat(Root,Genfpl,FGenfpl),
atom_concat(Root,Datfpl,FDatfpl),
atom_concat(Root,Ablfpl,FAblfpl),
atom_concat(Root,Nnpl,FNnpl),
atom_concat(Root,Acnpl,FAcnpl),
atom_concat(Root,Gennpl,FGennpl),
atom_concat(Root,Datnpl,FDatnpl),
atom_concat(Root,Ablnpl,FAblnpl),


% SING

% nominative masc sing
asserta(lex(FNmsg,adj,[pos:adj,txt:FNmsg,lex:FNmsg, type:Type,N, case:nom, gender:masc, number:sing, degree:pos,sem:Sem])),
% vocative masc sing
ifthen(atom_concat(Part1,us,FNmsg),
       asserta(lex(FVocmsg,adj,[pos:adj,txt:FVocmsg,lex:FNmsg, type:Type,N, case:voc, gender:masc, number:sing, degree:pos,sem:Sem]))),
% accusative masc sing
asserta(lex(FAcmsg,adj,[pos:adj,txt:FAcmsg,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:sing, degree:pos,sem:Sem])),
% genitive masc sing
asserta(lex(FGenmsg,adj,[pos:adj,txt:FGenmsg,lex:FNmsg,type:Type,N, case:gen, gender:masc, number:sing, degree:pos,sem:Sem])),
% dative masc sing
asserta(lex(FDatmsg,adj,[pos:adj,txt:FDatmsg,lex:FNmsg,type:Type,N, case:dat, gender:masc, number:sing, degree:pos,sem:Sem])),
% ablative masc sing
asserta(lex(FAblmsg,adj,[pos:adj,txt:FAblmsg,lex:FNmsg,type:Type,N, case:abl, gender:masc, number:sing, degree:pos,sem:Sem])),
% nominative fem sing
asserta(lex(FNfsg,adj,[pos:adj,txt:FNfsg,lex:FNmsg,type:Type,N, case:nom, gender:fem, number:sing, degree:pos,sem:Sem])),
% accusative fem sing
asserta(lex(FAcfsg,adj,[pos:adj,txt:FAcfsg,lex:FNmsg,type:Type,N, case:acc, gender:fem, number:sing, degree:pos,sem:Sem])),
% genitive fem sing
asserta(lex(FGenfsg,adj,[pos:adj,txt:FGenfsg,lex:FNmsg, type:Type,N,case:gen, gender:fem, number:sing, degree:pos,sem:Sem])),
% dative fem sing
asserta(lex(FDatfsg,adj,[pos:adj,txt:FDatfsg,lex:FNmsg, type:Type,N,case:dat, gender:fem, number:sing, degree:pos,sem:Sem])),
% ablative fem sing
asserta(lex(FAblfsg,adj,[pos:adj,txt:FAblfsg,lex:FNmsg, type:Type,N,case:abl, gender:fem, number:sing, degree:pos,sem:Sem])),
% nominative n sing
asserta(lex(FNnsg,adj,[pos:adj,txt:FNnsg,lex:FNmsg, type:Type,N,case:nom, gender:neuter, number:sing, degree:pos,sem:Sem])),
% accusative n sing
asserta(lex(FAcnsg,adj,[pos:adj,txt:FAcnsg,lex:FNmsg, type:Type,N,case:acc, gender:neuter, number:sing, degree:pos,sem:Sem])),
% genitive n sing
asserta(lex(FGennsg,adj,[pos:adj,txt:FGennsg,lex:FNmsg,type:Type,N, case:gen, gender:neuter, number:sing, degree:pos,sem:Sem])),
% dative n sing
asserta(lex(FDatnsg,adj,[pos:adj,txt:FDatnsg,lex:FNmsg,type:Type,N, case:dat, gender:neuter, number:sing, degree:pos,sem:Sem])),
% ablative n sing
asserta(lex(FAblnsg,adj,[pos:adj,txt:FAblnsg,lex:FNmsg,type:Type,N, case:abl, gender:neuter, number:sing, degree:pos,sem:Sem])),


% PLURAL

% nominative masc pl
asserta(lex(FNmpl,adj,[pos:adj,txt:FNmpl,lex:FNmsg,type:Type,N, case:nom, gender:masc, number:pl, degree:pos,sem:Sem])),
% accusative masc pl
asserta(lex(FAcmpl,adj,[pos:adj,txt:FAcmpl,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:pl, degree:pos,sem:Sem])),
% genitive masc pl
asserta(lex(FGenmpl,adj,[pos:adj,txt:FGenmpl,lex:FNmsg, type:Type,N, case:gen, gender:masc, number:pl, degree:pos,sem:Sem])),
% dative masc pl
asserta(lex(FDatmpl,adj,[pos:adj,txt:FDatmpl,lex:FNmsg, type:Type,N, case:dat, gender:masc, number:pl, degree:pos,sem:Sem])),
% ablative masc pl
asserta(lex(FAblmpl,adj,[pos:adj,txt:FAblmpl,lex:FNmsg, type:Type,N, case:abl, gender:masc, number:pl, degree:pos,sem:Sem])),
% nominative fem pl
asserta(lex(FNfpl,adj,[pos:adj,txt:FNfpl,lex:FNmsg, type:Type,N, case:nom, gender:fem, number:pl, degree:pos,sem:Sem])),
% accusative fem pl
asserta(lex(FAcfpl,adj,[pos:adj,txt:FAcfpl,lex:FNmsg, type:Type,N, case:acc, gender:fem, number:pl, degree:pos,sem:Sem])),
% genitive fem pl
asserta(lex(FGenfpl,adj,[pos:adj,txt:FGenfpl,lex:FNmsg, type:Type,N, case:gen, gender:fem, number:pl, degree:pos,sem:Sem])),
% dative fem pl
asserta(lex(FDatfpl,adj,[pos:adj,txt:FDatfpl,lex:FNmsg, type:Type,N, case:dat, gender:fem, number:pl, degree:pos,sem:Sem])),
% ablative fem pl
asserta(lex(FAblfpl,adj,[pos:adj,txt:FAblfpl,lex:FNmsg, type:Type,N, case:abl, gender:fem, number:pl, degree:pos,sem:Sem])),
% nominative n pl
asserta(lex(FNnpl,adj,[pos:adj,txt:FNnpl,lex:FNmsg, type:Type,N, case:nom, gender:neuter, number:pl, degree:pos,sem:Sem])),
% accusative n pl
asserta(lex(FAcnpl,adj,[pos:adj,txt:FAcnpl,lex:FNmsg, type:Type,N, case:acc, gender:neuter, number:pl, degree:pos,sem:Sem])),
% genitive n pl
asserta(lex(FGennpl,adj,[pos:adj,txt:FGennpl,lex:FNmsg, type:Type,N, case:gen, gender:neuter, number:pl, degree:pos,sem:Sem])),
% dative n pl
asserta(lex(FDatnpl,adj,[pos:adj,txt:FDatnpl,lex:FNmsg, type:Type,N, case:dat, gender:neuter, number:pl, degree:pos,sem:Sem])),
% ablative n pl
asserta(lex(FAblnpl,adj,[pos:adj,txt:FAblnpl,lex:FNmsg, type:Type,N, case:abl, gender:neuter, number:pl, degree:pos,sem:Sem])),

fail.

macro_adj_1.

%
macro_adj_1a :-
adj(FNmsg,Root,a1,Type,N,[Comp,Sup],Sem),
declension_endings(adj,a1,[_,Acmsg,Genmsg,Datmsg,Ablmsg,
                  Nfsg,Acfsg,Genfsg,Datfsg,Ablfsg,
                  Nnsg,Acnsg,Gennsg,Datnsg,Ablnsg,
                  Nmpl,Acmpl,Genmpl,Datmpl,Ablmpl,
                  Nfpl,Acfpl,Genfpl,Datfpl,Ablfpl,
                  Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),


atom_concat(Root,Acmsg,FAcmsg),
atom_concat(Root,Genmsg,FGenmsg),
atom_concat(Root,Datmsg,FDatmsg),
atom_concat(Root,Ablmsg,FAblmsg),
atom_concat(Root,Nfsg,FNfsg),
atom_concat(Root,Acfsg,FAcfsg),
atom_concat(Root,Genfsg,FGenfsg),
atom_concat(Root,Datfsg,FDatfsg),
atom_concat(Root,Ablfsg,FAblfsg),
atom_concat(Root,Nnsg,FNnsg),
atom_concat(Root,Acnsg,FAcnsg),
atom_concat(Root,Gennsg,FGennsg),
atom_concat(Root,Datnsg,FDatnsg),
atom_concat(Root,Ablnsg,FAblnsg),
atom_concat(Root,Nmpl,FNmpl),
atom_concat(Root,Acmpl,FAcmpl),
atom_concat(Root,Genmpl,FGenmpl),
atom_concat(Root,Datmpl,FDatmpl),
atom_concat(Root,Ablmpl,FAblmpl),
atom_concat(Root,Nfpl,FNfpl),
atom_concat(Root,Acfpl,FAcfpl),
atom_concat(Root,Genfpl,FGenfpl),
atom_concat(Root,Datfpl,FDatfpl),
atom_concat(Root,Ablfpl,FAblfpl),
atom_concat(Root,Nnpl,FNnpl),
atom_concat(Root,Acnpl,FAcnpl),
atom_concat(Root,Gennpl,FGennpl),
atom_concat(Root,Datnpl,FDatnpl),
atom_concat(Root,Ablnpl,FAblnpl),


% SING

% nominative masc sing
asserta(lex(FNmsg,adj,[pos:adj,txt:FNmsg,lex:FNmsg, type:Type,N, case:nom, gender:masc, number:sing, degree:pos,sem:Sem])),
% accusative masc sing
asserta(lex(FAcmsg,adj,[pos:adj,txt:FAcmsg,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:sing, degree:pos,sem:Sem])),
% genitive masc sing
asserta(lex(FGenmsg,adj,[pos:adj,txt:FGenmsg,lex:FNmsg,type:Type,N, case:gen, gender:masc, number:sing, degree:pos,sem:Sem])),
% dative masc sing
asserta(lex(FDatmsg,adj,[pos:adj,txt:FDatmsg,lex:FNmsg,type:Type,N, case:dat, gender:masc, number:sing, degree:pos,sem:Sem])),
% ablative masc sing
asserta(lex(FAblmsg,adj,[pos:adj,txt:FAblmsg,lex:FNmsg,type:Type,N, case:abl, gender:masc, number:sing, degree:pos,sem:Sem])),
% nominative fem sing
asserta(lex(FNfsg,adj,[pos:adj,txt:FNfsg,lex:FNmsg,type:Type,N, case:nom, gender:fem, number:sing, degree:pos,sem:Sem])),
% accusative fem sing
asserta(lex(FAcfsg,adj,[pos:adj,txt:FAcfsg,lex:FNmsg,type:Type,N, case:acc, gender:fem, number:sing, degree:pos,sem:Sem])),
% genitive fem sing
asserta(lex(FGenfsg,adj,[pos:adj,txt:FGenfsg,lex:FNmsg, type:Type,N,case:gen, gender:fem, number:sing, degree:pos,sem:Sem])),
% dative fem sing
asserta(lex(FDatfsg,adj,[pos:adj,txt:FDatfsg,lex:FNmsg, type:Type,N,case:dat, gender:fem, number:sing, degree:pos,sem:Sem])),
% ablative fem sing
asserta(lex(FAblfsg,adj,[pos:adj,txt:FAblfsg,lex:FNmsg, type:Type,N,case:abl, gender:fem, number:sing, degree:pos,sem:Sem])),
% nominative n sing
asserta(lex(FNnsg,adj,[pos:adj,txt:FNnsg,lex:FNmsg, type:Type,N,case:nom, gender:neuter, number:sing, degree:pos,sem:Sem])),
% accusative n sing
asserta(lex(FAcnsg,adj,[pos:adj,txt:FAcnsg,lex:FNmsg, type:Type,N,case:acc, gender:neuter, number:sing, degree:pos,sem:Sem])),
% genitive n sing
asserta(lex(FGennsg,adj,[pos:adj,txt:FGennsg,lex:FNmsg,type:Type,N, case:gen, gender:neuter, number:sing, degree:pos,sem:Sem])),
% dative n sing
asserta(lex(FDatnsg,adj,[pos:adj,txt:FDatnsg,lex:FNmsg,type:Type,N, case:dat, gender:neuter, number:sing, degree:pos,sem:Sem])),
% ablative n sing
asserta(lex(FAblnsg,adj,[pos:adj,txt:FAblnsg,lex:FNmsg,type:Type,N, case:abl, gender:neuter, number:sing, degree:pos,sem:Sem])),


% PLURAL

% nominative masc pl
asserta(lex(FNmpl,adj,[pos:adj,txt:FNmpl,lex:FNmsg,type:Type,N, case:nom, gender:masc, number:pl, degree:pos,sem:Sem])),
% accusative masc pl
asserta(lex(FAcmpl,adj,[pos:adj,txt:FAcmpl,lex:FNmsg, type:Type,N,case:acc, gender:masc, number:pl, degree:pos,sem:Sem])),
% genitive masc pl
asserta(lex(FGenmpl,adj,[pos:adj,txt:FGenmpl,lex:FNmsg, type:Type,N, case:gen, gender:masc, number:pl, degree:pos,sem:Sem])),
% dative masc pl
asserta(lex(FDatmpl,adj,[pos:adj,txt:FDatmpl,lex:FNmsg, type:Type,N, case:dat, gender:masc, number:pl, degree:pos,sem:Sem])),
% ablative masc pl
asserta(lex(FAblmpl,adj,[pos:adj,txt:FAblmpl,lex:FNmsg, type:Type,N, case:abl, gender:masc, number:pl, degree:pos,sem:Sem])),
% nominative fem pl
asserta(lex(FNfpl,adj,[pos:adj,txt:FNfpl,lex:FNmsg, type:Type,N, case:nom, gender:fem, number:pl, degree:pos,sem:Sem])),
% accusative fem pl
asserta(lex(FAcfpl,adj,[pos:adj,txt:FAcfpl,lex:FNmsg, type:Type,N, case:acc, gender:fem, number:pl, degree:pos,sem:Sem])),
% genitive fem pl
asserta(lex(FGenfpl,adj,[pos:adj,txt:FGenfpl,lex:FNmsg, type:Type,N, case:gen, gender:fem, number:pl, degree:pos,sem:Sem])),
% dative fem pl
asserta(lex(FDatfpl,adj,[pos:adj,txt:FDatfpl,lex:FNmsg, type:Type,N, case:dat, gender:fem, number:pl, degree:pos,sem:Sem])),
% ablative fem pl
asserta(lex(FAblfpl,adj,[pos:adj,txt:FAblfpl,lex:FNmsg, type:Type,N, case:abl, gender:fem, number:pl, degree:pos,sem:Sem])),
% nominative n pl
asserta(lex(FNnpl,adj,[pos:adj,txt:FNnpl,lex:FNmsg, type:Type,N, case:nom, gender:neuter, number:pl, degree:pos,sem:Sem])),
% accusative n pl
asserta(lex(FAcnpl,adj,[pos:adj,txt:FAcnpl,lex:FNmsg, type:Type,N, case:acc, gender:neuter, number:pl, degree:pos,sem:Sem])),
% genitive n pl
asserta(lex(FGennpl,adj,[pos:adj,txt:FGennpl,lex:FNmsg, type:Type,N, case:gen, gender:neuter, number:pl, degree:pos,sem:Sem])),
% dative n pl
asserta(lex(FDatnpl,adj,[pos:adj,txt:FDatnpl,lex:FNmsg, type:Type,N, case:dat, gender:neuter, number:pl, degree:pos,sem:Sem])),
% ablative n pl
asserta(lex(FAblnpl,adj,[pos:adj,txt:FAblnpl,lex:FNmsg, type:Type,N, case:abl, gender:neuter, number:pl, degree:pos,sem:Sem])),

fail.

macro_adj_1a.

%

% declension_endings(adj,2,
  %                [_NIL,em,is,i,i,
  %                 e,e,is,i,i,
  %                es,es,is,ium,ibus,ibus,
  %                ia,ia,ium,ibus,ibus]).


macro_adj_2 :-
adj(FNmfsg,Root,2,Type,N,[Comp,Sup],Sem),
declension_endings(adj,2,[_,Acmfsg,Genmfsg,Datmfsg,Ablmfsg,
                  Nnsg,Acnsg,Gennsg,Datnsg,Ablnsg,
                  Nmfpl,Acmfpl,Acmfpl2,Genmfpl,Datmfpl,Ablmfpl,
                  Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),


atom_concat(Root,Acmfsg,FAcmfsg),
atom_concat(Root,Genmfsg,FGenmfsg),
atom_concat(Root,Datmfsg,FDatmfsg),
atom_concat(Root,Ablmfsg,FAblmfsg),
atom_concat(Root,Nnsg,FNnsg),
atom_concat(Root,Acnsg,FAcnsg),
atom_concat(Root,Gennsg,FGennsg),
atom_concat(Root,Datnsg,FDatnsg),
atom_concat(Root,Ablnsg,FAblnsg),
atom_concat(Root,Nmfpl,FNmfpl),
atom_concat(Root,Acmfpl,FAcmfpl),
atom_concat(Root,Acmfpl2,FAcmfpl2),
atom_concat(Root,Genmfpl,FGenmfpl),
atom_concat(Root,Datmfpl,FDatmfpl),
atom_concat(Root,Ablmfpl,FAblmfpl),
atom_concat(Root,Nnpl,FNnpl),
atom_concat(Root,Acnpl,FAcnpl),
atom_concat(Root,Gennpl,FGennpl),
atom_concat(Root,Datnpl,FDatnpl),
atom_concat(Root,Ablnpl,FAblnpl),


% SING

% nominative m
asserta(lex(FNmfsg,adj,[pos:adj,txt:FNmfsg,lex:FNmfsg, type:Type,N, case:nom, gender:masc, number:sing, degree:pos,sem:Sem])),
% accusative m
asserta(lex(FAcmfsg,adj,[pos:adj,txt:FAcmfsg,lex:FNmfsg, type:Type,N, case:acc, gender:masc, number:sing, degree:pos,sem:Sem])),
% genitive m
asserta(lex(FGenmfsg,adj,[pos:adj,txt:FGenmfsg,lex:FNmfsg, type:Type,N, case:gen, gender:masc, number:sing, degree:pos,sem:Sem])),
% dative m
asserta(lex(FDatmfsg,adj,[pos:adj,txt:FDatmfsg,lex:FNmfsg, type:Type,N, case:dat, gender:masc, number:sing, degree:pos,sem:Sem])),
% ablative m
asserta(lex(FAblmfsg,adj,[pos:adj,txt:FAblmfsg,lex:FNmfsg, type:Type,N, case:abl, gender:masc, number:sing, degree:pos,sem:Sem])),
% nominative f
asserta(lex(FNmfsg,adj,[pos:adj,txt:FNmfsg,lex:FNmfsg, type:Type,N, case:nom, gender:fem, number:sing, degree:pos,sem:Sem])),
% accusative f
asserta(lex(FAcmfsg,adj,[pos:adj,txt:FAcmfsg,lex:FNmfsg, type:Type,N, case:acc, gender:fem, number:sing, degree:pos,sem:Sem])),
% genitive f
asserta(lex(FGenmfsg,adj,[pos:adj,txt:FGenmfsg,lex:FNmfsg, type:Type,N, case:gen, gender:fem, number:sing, degree:pos,sem:Sem])),
% dative f
asserta(lex(FDatmfsg,adj,[pos:adj,txt:FDatmfsg,lex:FNmfsg, type:Type,N, case:dat, gender:fem, number:sing, degree:pos,sem:Sem])),
% ablative f
asserta(lex(FAblmfsg,adj,[pos:adj,txt:FAblmfsg,lex:FNmfsg, type:Type,N, case:abl, gender:fem, number:sing, degree:pos,sem:Sem])),
% nominative n
asserta(lex(FNnsg,adj,[pos:adj,txt:FNnsg,lex:FNmfsg, type:Type,N, case:nom, gender:neuter, number:sing, degree:pos,sem:Sem])),
% accusative n
asserta(lex(FAcnsg,adj,[pos:adj,txt:FAcnsg,lex:FNmfsg, type:Type,N, case:acc, gender:neuter, number:sing, degree:pos,sem:Sem])),
% genitive n
asserta(lex(FGennsg,adj,[pos:adj,txt:FGennsg,lex:FNmfsg, type:Type,N, case:gen, gender:neuter, number:sing, degree:pos,sem:Sem])),
% dative n
asserta(lex(FDatnsg,adj,[pos:adj,txt:FDatnsg,lex:FNmfsg, type:Type,N, case:dat, gender:neuter, number:sing, degree:pos,sem:Sem])),
% ablative n
asserta(lex(FAblnsg,adj,[pos:adj,txt:FAblnsg,lex:FNmfsg, type:Type,N, case:abl, gender:neuter, number:sing, degree:pos,sem:Sem])),

% PLURAL

% nominative masc pl
asserta(lex(FNmfpl,adj,[pos:adj,txt:FNmfpl,lex:FNmfsg, type:Type,N, case:nom, gender:masc, number:pl, degree:pos,sem:Sem])),
% accusative masc pl
asserta(lex(FAcmfpl,adj,[pos:adj,txt:FAcmfpl,lex:FNmfsg, type:Type,N, case:acc, gender:masc, number:pl, degree:pos,sem:Sem])),
asserta(lex(FAcmfpl2,adj,[pos:adj,txt:FAcmfpl2,lex:FNmfsg, type:Type,N, case:acc, gender:masc, number:pl, degree:pos,sem:Sem])),
% genitive masc pl
asserta(lex(FGenmfpl,adj,[pos:adj,txt:FGenmfpl,lex:FNmfsg, type:Type,N, case:gen, gender:masc, number:pl, degree:pos,sem:Sem])),
% dative masc pl
asserta(lex(FDatmfpl,adj,[pos:adj,txt:FDatmfpl,lex:FNmfsg, type:Type,N, case:dat, gender:masc, number:pl, degree:pos,sem:Sem])),
% ablative masc pl
asserta(lex(FAblmfpl,adj,[pos:adj,txt:FAblmfpl,lex:FNmfsg, type:Type,N, case:abl, gender:masc, number:pl, degree:pos,sem:Sem])),
% nominative fem pl
asserta(lex(FNmfpl,adj,[pos:adj,txt:FNmfpl,lex:FNmfsg, type:Type,N, case:nom, gender:fem, number:pl, degree:pos,sem:Sem])),
% accusative fem pl
asserta(lex(FAcmfpl,adj,[pos:adj,txt:FAcmfpl,lex:FNmfsg, type:Type,N, case:acc, gender:fem, number:pl, degree:pos,sem:Sem])),
asserta(lex(FAcmfpl2,adj,[pos:adj,txt:FAcmfpl2,lex:FNmfsg, type:Type,N, case:acc, gender:fem, number:pl, degree:pos,sem:Sem])),
% genitive fem pl
asserta(lex(FGenmfpl,adj,[pos:adj,txt:FGenmfpl,lex:FNmfsg, type:Type,N, case:gen, gender:fem, number:pl, degree:pos,sem:Sem])),
% dative fem pl
asserta(lex(FDatmfpl,adj,[pos:adj,txt:FDatmfpl,lex:FNmfsg, type:Type,N, case:dat, gender:fem, number:pl, degree:pos,sem:Sem])),
% ablative fem pl
asserta(lex(FAblmfpl,adj,[pos:adj,txt:FAblmfpl,lex:FNmfsg, type:Type,N, case:abl, gender:fem, number:pl, degree:pos,sem:Sem])),
% nominative n pl
asserta(lex(FNnpl,adj,[pos:adj,txt:FNnpl,lex:FNmfsg, type:Type,N, case:nom, gender:neuter, number:pl, degree:pos,sem:Sem])),
% accusative n pl
asserta(lex(FAcnpl,adj,[pos:adj,txt:FAcnpl,lex:FNmfsg, type:Type,N, case:acc, gender:neuter, number:pl, degree:pos,sem:Sem])),
% genitive n pl
asserta(lex(FGennpl,adj,[pos:adj,txt:FGennpl,lex:FNmfsg, type:Type,N, case:gen, gender:neuter, number:pl, degree:pos,sem:Sem])),
% dative n pl
asserta(lex(FDatnpl,adj,[pos:adj,txt:FDatnpl,lex:FNmfsg, type:Type,N, case:dat, gender:neuter, number:pl, degree:pos,sem:Sem])),
% ablative n pl
asserta(lex(FAblnpl,adj,[pos:adj,txt:FAblnpl,lex:FNmfsg, type:Type,N, case:abl, gender:neuter, number:pl, degree:pos,sem:Sem])),

fail.

macro_adj_2.

%

macro_adj_b2 :-
adj(FNmfnsg,Root,b2,Type,N,[Comp,Sup],Sem),
declension_endings(adj,b2,
                  [_,Acmfsg,Genmfsg,Datmfsg,Ablmfsg,
                  _,_,Gennsg,Datnsg,Ablnsg,
                  Nmfpl,Acmfpl,Genmfpl,Datmfpl,Ablmfpl,
                  Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),

atom_concat(Root,Acmfsg,FAcmfsg),
atom_concat(Root,Genmfsg,FGenmfsg),
atom_concat(Root,Datmfsg,FDatmfsg),
atom_concat(Root,Ablmfsg,FAblmfsg),
atom_concat(Root,Gennsg,FGennsg),
atom_concat(Root,Datnsg,FDatnsg),
atom_concat(Root,Ablnsg,FAblnsg),
atom_concat(Root,Nmfpl,FNmfpl),
atom_concat(Root,Acmfpl,FAcmfpl),
atom_concat(Root,Genmfpl,FGenmfpl),
atom_concat(Root,Datmfpl,FDatmfpl),
atom_concat(Root,Ablmfpl,FAblmfpl),
atom_concat(Root,Nnpl,FNnpl),
atom_concat(Root,Acnpl,FAcnpl),
atom_concat(Root,Gennpl,FGennpl),
atom_concat(Root,Datnpl,FDatnpl),
atom_concat(Root,Ablnpl,FAblnpl),

% SING

% nominative m f n
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:nom, gender:masc, number:sing, degree:pos,sem:Sem])),
% accusative m
asserta(lex(FAcmfsg,adj,[pos:adj,txt:FAcmfsg,lex:FNmfnsg, type:Type,N, case:acc, gender:masc, number:sing, degree:pos,sem:Sem])),
% genitive m
asserta(lex(FGenmfsg,adj,[pos:adj,txt:FGenmfsg,lex:FNmfnsg, type:Type,N, case:gen, gender:masc, number:sing, degree:pos,sem:Sem])),
% dative m
asserta(lex(FDatmfsg,adj,[pos:adj,txt:FDatmfsg,lex:FNmfnsg, type:Type,N, case:dat, gender:masc, number:sing, degree:pos,sem:Sem])),
% ablative m
asserta(lex(FAblmfsg,adj,[pos:adj,txt:FAblmfsg,lex:FNmfnsg, type:Type,N, case:abl, gender:masc, number:sing, degree:pos,sem:Sem])),
% nominative f
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:nom, gender:fem, number:sing, degree:pos,sem:Sem])),
% accusative f
asserta(lex(FAcmfsg,adj,[pos:adj,txt:FAcmfsg,lex:FNmfnsg, type:Type,N, case:acc, gender:fem, number:sing, degree:pos,sem:Sem])),
% genitive f
asserta(lex(FGenmfsg,adj,[pos:adj,txt:FGenmfsg,lex:FNmfnsg, type:Type,N, case:gen, gender:fem, number:sing, degree:pos,sem:Sem])),
% dative f
asserta(lex(FDatmfsg,adj,[pos:adj,txt:FDatmfsg,lex:FNmfnsg, type:Type,N, case:dat, gender:fem, number:sing, degree:pos,sem:Sem])),
% ablative f
asserta(lex(FAblmfsg,adj,[pos:adj,txt:FAblmfsg,lex:FNmfnsg, type:Type,N, case:abl, gender:fem, number:sing, degree:pos,sem:Sem])),
% nominative n
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:nom, gender:neuter, number:sing, degree:pos,sem:Sem])),
% accusative n
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:acc, gender:neuter, number:sing, degree:pos,sem:Sem])),
% genitive n
asserta(lex(FGennsg,adj,[pos:adj,txt:FGennsg,lex:FNmfnsg, type:Type,N, case:gen, gender:neuter, number:sing, degree:pos,sem:Sem])),
% dative n
asserta(lex(FDatnsg,adj,[pos:adj,txt:FDatnsg,lex:FNmfnsg, type:Type,N, case:dat, gender:neuter, number:sing, degree:pos,sem:Sem])),
% ablative n
asserta(lex(FAblnsg,adj,[pos:adj,txt:FAblnsg,lex:FNmfnsg, type:Type,N, case:abl, gender:neuter, number:sing, degree:pos,sem:Sem])),

% PLURAL

% nominative masc pl
asserta(lex(FNmfpl,adj,[pos:adj,txt:FNmfpl,lex:FNmfnsg, type:Type,N, case:nom, gender:masc, number:pl, degree:pos,sem:Sem])),
% accusative masc pl
asserta(lex(FAcmfpl,adj,[pos:adj,txt:FAcmfpl,lex:FNmfnsg, type:Type,N, case:acc, gender:masc, number:pl, degree:pos,sem:Sem])),
% genitive masc pl
asserta(lex(FGenmfpl,adj,[pos:adj,txt:FGenmfpl,lex:FNmfnsg, type:Type,N, case:gen, gender:masc, number:pl, degree:pos,sem:Sem])),
% dative masc pl
asserta(lex(FDatmfpl,adj,[pos:adj,txt:FDatmfpl,lex:FNmfnsg, type:Type,N, case:dat, gender:masc, number:pl, degree:pos,sem:Sem])),
% ablative masc pl
asserta(lex(FAblmfpl,adj,[pos:adj,txt:FAblmfpl,lex:FNmfnsg, type:Type,N, case:abl, gender:masc, number:pl, degree:pos,sem:Sem])),
% nominative fem pl
asserta(lex(FNmfpl,adj,[pos:adj,txt:FNmfpl,lex:FNmfnsg, type:Type,N, case:nom, gender:fem, number:pl, degree:pos,sem:Sem])),
% accusative fem pl
asserta(lex(FAcmfpl,adj,[pos:adj,txt:FAcmfpl,lex:FNmfnsg, type:Type,N, case:acc, gender:fem, number:pl, degree:pos,sem:Sem])),
% genitive fem pl
asserta(lex(FGenmfpl,adj,[pos:adj,txt:FGenmfpl,lex:FNmfnsg, type:Type,N, case:gen, gender:fem, number:pl, degree:pos,sem:Sem])),
% dative fem pl
asserta(lex(FDatmfpl,adj,[pos:adj,txt:FDatmfpl,lex:FNmfnsg, type:Type,N, case:dat, gender:fem, number:pl, degree:pos,sem:Sem])),
% ablative fem pl
asserta(lex(FAblmfpl,adj,[pos:adj,txt:FAblmfpl,lex:FNmfnsg, type:Type,N, case:abl, gender:fem, number:pl, degree:pos,sem:Sem])),
% nominative n pl
asserta(lex(FNnpl,adj,[pos:adj,txt:FNnpl,lex:FNmfnsg, type:Type,N, case:nom, gender:neuter, number:pl, degree:pos,sem:Sem])),
% accusative n pl
asserta(lex(FAcnpl,adj,[pos:adj,txt:FAcnpl,lex:FNmfnsg, type:Type,N, case:acc, gender:neuter, number:pl, degree:pos,sem:Sem])),
% genitive n pl
asserta(lex(FGennpl,adj,[pos:adj,txt:FGennpl,lex:FNmfnsg, type:Type,N, case:gen, gender:neuter, number:pl, degree:pos,sem:Sem])),
% dative n pl
asserta(lex(FDatnpl,adj,[pos:adj,txt:FDatnpl,lex:FNmfnsg, type:Type,N, case:dat, gender:neuter, number:pl, degree:pos,sem:Sem])),
% ablative n pl
asserta(lex(FAblnpl,adj,[pos:adj,txt:FAblnpl,lex:FNmfnsg, type:Type,N, case:abl, gender:neuter, number:pl, degree:pos,sem:Sem])),

fail.

macro_adj_b2.




macro_adj_2a :-
adj(FNmfnsg,Root,a2,Type,N,[Comp,Sup],Sem),
declension_endings(adj,a2,[_,Acmfsg,Genmfsg,Datmfsg,Ablmfsg,
                  _,_,Gennsg,Datnsg,Ablnsg,
                  Nmfpl,Acmfpl,Genmfpl,Datmfpl,Ablmfpl,
                  Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),

atom_concat(Root,Acmfsg,FAcmfsg),
atom_concat(Root,Genmfsg,FGenmfsg),
atom_concat(Root,Datmfsg,FDatmfsg),
atom_concat(Root,Ablmfsg,FAblmfsg),
atom_concat(Root,Gennsg,FGennsg),
atom_concat(Root,Datnsg,FDatnsg),
atom_concat(Root,Ablnsg,FAblnsg),
atom_concat(Root,Nmfpl,FNmfpl),
atom_concat(Root,Acmfpl,FAcmfpl),
atom_concat(Root,Genmfpl,FGenmfpl),
atom_concat(Root,Datmfpl,FDatmfpl),
atom_concat(Root,Ablmfpl,FAblmfpl),
atom_concat(Root,Nnpl,FNnpl),
atom_concat(Root,Acnpl,FAcnpl),
atom_concat(Root,Gennpl,FGennpl),
atom_concat(Root,Datnpl,FDatnpl),
atom_concat(Root,Ablnpl,FAblnpl),

% SING

% nominative m f n
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:nom, gender:masc, number:sing, degree:pos,sem:Sem])),
% accusative m
asserta(lex(FAcmfsg,adj,[pos:adj,txt:FAcmfsg,lex:FNmfnsg, type:Type,N, case:acc, gender:masc, number:sing, degree:pos,sem:Sem])),
% genitive m
asserta(lex(FGenmfsg,adj,[pos:adj,txt:FGenmfsg,lex:FNmfnsg, type:Type,N, case:gen, gender:masc, number:sing, degree:pos,sem:Sem])),
% dative m
asserta(lex(FDatmfsg,adj,[pos:adj,txt:FDatmfsg,lex:FNmfnsg, type:Type,N, case:dat, gender:masc, number:sing, degree:pos,sem:Sem])),
% ablative m
asserta(lex(FAblmfsg,adj,[pos:adj,txt:FAblmfsg,lex:FNmfnsg, type:Type,N, case:abl, gender:masc, number:sing, degree:pos,sem:Sem])),
% nominative f
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:nom, gender:fem, number:sing, degree:pos,sem:Sem])),
% accusative f
asserta(lex(FAcmfsg,adj,[pos:adj,txt:FAcmfsg,lex:FNmfnsg, type:Type,N, case:acc, gender:fem, number:sing, degree:pos,sem:Sem])),
% genitive f
asserta(lex(FGenmfsg,adj,[pos:adj,txt:FGenmfsg,lex:FNmfnsg, type:Type,N, case:gen, gender:fem, number:sing, degree:pos,sem:Sem])),
% dative f
asserta(lex(FDatmfsg,adj,[pos:adj,txt:FDatmfsg,lex:FNmfnsg, type:Type,N, case:dat, gender:fem, number:sing, degree:pos,sem:Sem])),
% ablative f
asserta(lex(FAblmfsg,adj,[pos:adj,txt:FAblmfsg,lex:FNmfnsg, type:Type,N, case:abl, gender:fem, number:sing, degree:pos,sem:Sem])),
% nominative n
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:nom, gender:neuter, number:sing, degree:pos,sem:Sem])),
% accusative n
asserta(lex(FNmfnsg,adj,[pos:adj,txt:FNmfnsg,lex:FNmfnsg, type:Type,N, case:acc, gender:neuter, number:sing, degree:pos,sem:Sem])),
% genitive n
asserta(lex(FGennsg,adj,[pos:adj,txt:FGennsg,lex:FNmfnsg, type:Type,N, case:gen, gender:neuter, number:sing, degree:pos,sem:Sem])),
% dative n
asserta(lex(FDatnsg,adj,[pos:adj,txt:FDatnsg,lex:FNmfnsg, type:Type,N, case:dat, gender:neuter, number:sing, degree:pos,sem:Sem])),
% ablative n
asserta(lex(FAblnsg,adj,[pos:adj,txt:FAblnsg,lex:FNmfnsg, type:Type,N, case:abl, gender:neuter, number:sing, degree:pos,sem:Sem])),

% PLURAL

% nominative masc pl
asserta(lex(FNmfpl,adj,[pos:adj,txt:FNmfpl,lex:FNmfnsg, type:Type,N, case:nom, gender:masc, number:pl, degree:pos,sem:Sem])),
% accusative masc pl
asserta(lex(FAcmfpl,adj,[pos:adj,txt:FAcmfpl,lex:FNmfnsg, type:Type,N, case:acc, gender:masc, number:pl, degree:pos,sem:Sem])),
% genitive masc pl
asserta(lex(FGenmfpl,adj,[pos:adj,txt:FGenmfpl,lex:FNmfnsg, type:Type,N, case:gen, gender:masc, number:pl, degree:pos,sem:Sem])),
% dative masc pl
asserta(lex(FDatmfpl,adj,[pos:adj,txt:FDatmfpl,lex:FNmfnsg, type:Type,N, case:dat, gender:masc, number:pl, degree:pos,sem:Sem])),
% ablative masc pl
asserta(lex(FAblmfpl,adj,[pos:adj,txt:FAblmfpl,lex:FNmfnsg, type:Type,N, case:abl, gender:masc, number:pl, degree:pos,sem:Sem])),
% nominative fem pl
asserta(lex(FNmfpl,adj,[pos:adj,txt:FNmfpl,lex:FNmfnsg, type:Type,N, case:nom, gender:fem, number:pl, degree:pos,sem:Sem])),
% accusative fem pl
asserta(lex(FAcmfpl,adj,[pos:adj,txt:FAcmfpl,lex:FNmfnsg, type:Type,N, case:acc, gender:fem, number:pl, degree:pos,sem:Sem])),
% genitive fem pl
asserta(lex(FGenmfpl,adj,[pos:adj,txt:FGenmfpl,lex:FNmfnsg, type:Type,N, case:gen, gender:fem, number:pl, degree:pos,sem:Sem])),
% dative fem pl
asserta(lex(FDatmfpl,adj,[pos:adj,txt:FDatmfpl,lex:FNmfnsg, type:Type,N, case:dat, gender:fem, number:pl, degree:pos,sem:Sem])),
% ablative fem pl
asserta(lex(FAblmfpl,adj,[pos:adj,txt:FAblmfpl,lex:FNmfnsg, type:Type,N, case:abl, gender:fem, number:pl, degree:pos,sem:Sem])),
% nominative n pl
asserta(lex(FNnpl,adj,[pos:adj,txt:FNnpl,lex:FNmfnsg, type:Type,N, case:nom, gender:neuter, number:pl, degree:pos,sem:Sem])),
% accusative n pl
asserta(lex(FAcnpl,adj,[pos:adj,txt:FAcnpl,lex:FNmfnsg, type:Type,N, case:acc, gender:neuter, number:pl, degree:pos,sem:Sem])),
% genitive n pl
asserta(lex(FGennpl,adj,[pos:adj,txt:FGennpl,lex:FNmfnsg, type:Type,N, case:gen, gender:neuter, number:pl, degree:pos,sem:Sem])),
% dative n pl
asserta(lex(FDatnpl,adj,[pos:adj,txt:FDatnpl,lex:FNmfnsg, type:Type,N, case:dat, gender:neuter, number:pl, degree:pos,sem:Sem])),
% ablative n pl
asserta(lex(FAblnpl,adj,[pos:adj,txt:FAblnpl,lex:FNmfnsg, type:Type,N, case:abl, gender:neuter, number:pl, degree:pos,sem:Sem])),

fail.

macro_adj_2a.





%%%%%%%%
% NOUNS
%%%%%%%%

macro_noun_1 :-

noun(1,Gender,Lex,Root,class:Class,Ab,Sem,Box),
declension_endings(n,1,fem,[Nfsg,Acfsg,Genfsg,Datfsg,Ablfsg,
                    Nfpl,Acfpl,Genfpl,Datfpl,Ablfpl]),


atom_concat(Root,Nfsg,FNfsg),
atom_concat(Root,Acfsg,FAcfsg),
atom_concat(Root,Genfsg,FGenfsg),
atom_concat(Root,Datfsg,FDatfsg),
atom_concat(Root,Ablfsg,FAblfsg),
atom_concat(Root,Nfpl,FNfpl),
atom_concat(Root,Acfpl,FAcfpl),
atom_concat(Root,Genfpl,FGenfpl),
atom_concat(Root,Datfpl,FDatfpl),
atom_concat(Root,Ablfpl,FAblfpl),

ifthenelse(constraint([nb:pl],Box),true, 
% nominative fem sing
(asserta(lex(FNfsg,noun,[pos:noun,txt:FNfsg,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:sing,Sem])),
% accusative fem sing
asserta(lex(FAcfsg,noun,[pos:noun,txt:FAcfsg,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:sing,Sem])),
% genitive fem sing
asserta(lex(FGenfsg,noun,[pos:noun,txt:FGenfsg,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:sing,Sem])),
% dative fem sing
asserta(lex(FDatfsg,noun,[pos:noun,txt:FDatfsg,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:sing,Sem])),
% ablative fem sing
asserta(lex(FAblfsg,noun,[pos:noun,txt:FAblfsg,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 
% nominative fem pl
(asserta(lex(FNfpl,noun,[pos:noun,txt:FNfpl,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:pl,Sem])),
% accusative fem pl
asserta(lex(FAcfpl,noun,[pos:noun,txt:FAcfpl,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:pl,Sem])),
% genitive fem pl
asserta(lex(FGenfpl,noun,[pos:noun,txt:FGenfpl,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:pl,Sem])),
% dative fem pl
asserta(lex(FDatfpl,noun,[pos:noun,txt:FDatfpl,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:pl,Sem])),
% ablative fem pl
asserta(lex(FAblfpl,noun,[pos:noun,txt:FAblfpl,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_1.

%

% declension_endings(n,3,mf,[nil,em,is,i,e,
%                  es,es,ibus,ibus]).

macro_noun_3_mf :-

noun(3,Gender,Lex,Root,Genmfpl,class:Class,Ab,Sem,Box),
(Gender=masc; Gender=fem ; Gender=or([masc,fem])),
declension_endings(n,3,mf,[ _,  Acmfsg,Genmfsg,Datmfsg,Ablmfsg,
                  Nmfpl,Acmfpl,Datmfpl,Ablmfpl]),


atom_concat(Root,Acmfsg,FAcmfsg),
atom_concat(Root,Genmfsg,FGenmfsg),
atom_concat(Root,Datmfsg,FDatmfsg),
atom_concat(Root,Ablmfsg,FAblmfsg),
atom_concat(Root,Nmfpl,FNmfpl),
atom_concat(Root,Acmfpl,FAcmfpl),
atom_concat(Root,Genmfpl,FGenmfpl),
atom_concat(Root,Datmfpl,FDatmfpl),
atom_concat(Root,Ablmfpl,FAblmfpl),

ifthenelse(constraint([nb:pl],Box),true, 
% nominative mf sing
(asserta(lex(Lex,noun,[pos:noun,txt:Lex,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:sing,Sem])),
% accusative mf sing
asserta(lex(FAcmfsg,noun,[pos:noun,txt:FAcmfsg,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:sing,Sem])),
% genitive mf sing
asserta(lex(FGenmfsg,noun,[pos:noun,txt:FGenmfsg,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:sing,Sem])),
% dative mf sing
asserta(lex(FDatmfsg,noun,[pos:noun,txt:FDatmfsg,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:sing,Sem])),
% ablative mf sing
asserta(lex(FAblmfsg,noun,[pos:noun,txt:FAblmfsg,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 
% nominative mf pl
(asserta(lex(FNmfpl,noun,[pos:noun,txt:FNmfpl,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:pl,Sem])),
% accusative mf pl
asserta(lex(FAcmfpl,noun,[pos:noun,txt:FAcmfpl,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:pl,Sem])),
% genitive mf pl
asserta(lex(FGenmfpl,noun,[pos:noun,txt:FGenmfpl,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:pl,Sem])),
% dative mf pl
asserta(lex(FDatmfpl,noun,[pos:noun,txt:FDatmfpl,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:pl,Sem])),
% ablative mf pl
asserta(lex(FAblmfpl,noun,[pos:noun,txt:FAblmfpl,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_3_mf.

lex(uis,noun,[pos:noun,txt:uis,lex:uis, case:nom, gender:fem, class:common, ab:mm, number:sing,sem:[abstract]]).
lex(uim,noun,[pos:noun,txt:uim,lex:uis, case:acc, gender:fem, class:common, ab:mm, number:sing,sem:[abstract]]).
lex(uis,noun,[pos:noun,txt:uis,lex:uis, case:gen, gender:fem, class:common, ab:mm, number:sing,sem:[abstract]]).
lex(ui,noun,[pos:noun,txt:ui,lex:uis, case:dat, gender:fem, class:common, ab:mm, number:sing,sem:[abstract]]).
lex(ui,noun, [pos:noun,txt:ui,lex:uis, case:abl, gender:fem, class:common, ab:mm, number:sing,sem:[abstract]]).

%

macro_noun_3_n :-

noun(3,neuter,Lex,Root,Gennpl,class:Class,Ab,Sem,Box),
declension_endings(n,3,neuter, [ _,_     ,Gennsg,Datnsg,Ablnsg,
                       Nnpl,Acnpl,Datnpl,Ablnpl]),


atom_concat(Root,Gennsg,FGennsg),
atom_concat(Root,Datnsg,FDatnsg),
atom_concat(Root,Ablnsg,FAblnsg),
atom_concat(Root,Nnpl,FNnpl),
atom_concat(Root,Acnpl,FAcnpl),
atom_concat(Root,Gennpl,FGennpl),
atom_concat(Root,Datnpl,FDatnpl),
atom_concat(Root,Ablnpl,FAblnpl),

ifthenelse(constraint([nb:pl],Box),true, 

% nominative neuter sing
(asserta(lex(Lex,noun,[pos:noun,txt:Lex,lex:Lex, case:nom, gender:neuter, class:Class,Ab,number:sing,Sem])),
% accusative neuter sing
asserta(lex(Lex,noun,[pos:noun,txt:Lex,lex:Lex, case:acc, gender:neuter, class:Class,Ab,number:sing,Sem])),
% genitive neuter sing
asserta(lex(FGennsg,noun,[pos:noun,txt:FGennsg,lex:Lex, case:gen, gender:neuter, class:Class,Ab,number:sing,Sem])),
% dative neuter sing
asserta(lex(FDatnsg,noun,[pos:noun,txt:FDatnsg,lex:Lex, case:dat, gender:neuter, class:Class,Ab,number:sing,Sem])),
% ablative neuter sing
asserta(lex(FAblnsg,noun,[pos:noun,txt:FAblnsg,lex:Lex, case:abl, gender:neuter, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 
% nominative neuter pl
(asserta(lex(FNnpl,noun,[pos:noun,txt:FNnpl,lex:Lex, case:nom, gender:neuter, class:Class,Ab,number:pl,Sem])),
% accusative neuter pl
asserta(lex(FAcnpl,noun,[pos:noun,txt:FAcnpl,lex:Lex, case:acc, gender:neuter, class:Class,Ab,number:pl,Sem])),
% genitive  neuter pl
asserta(lex(FGennpl,noun,[pos:noun,txt:FGennpl,lex:Lex, case:gen, gender:neuter, class:Class,Ab,number:pl,Sem])),
% dative neuter pl
asserta(lex(FDatnpl,noun,[pos:noun,txt:FDatnpl,lex:Lex, case:dat, gender:neuter, class:Class,Ab,number:pl,Sem])),
% ablative neuter pl
asserta(lex(FAblnpl,noun,[pos:noun,txt:FAblnpl,lex:Lex, case:abl, gender:neuter, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_3_n.

%

macro_noun_4_mf :-

noun(4,Gender,Lex,Root,class:Class,Ab,Sem,Box),
declension_endings(n,4,mf,[ _,  Acmfsg,Genmfsg,Datmfsg,Ablmfsg,
                  Nmfpl,Acmfpl,Genmfpl,Datmfpl,Ablmfpl]),


atom_concat(Root,Acmfsg,FAcmfsg),
atom_concat(Root,Genmfsg,FGenmfsg),
atom_concat(Root,Datmfsg,FDatmfsg),
atom_concat(Root,Ablmfsg,FAblmfsg),
atom_concat(Root,Nmfpl,FNmfpl),
atom_concat(Root,Acmfpl,FAcmfpl),
atom_concat(Root,Genmfpl,FGenmfpl),
atom_concat(Root,Datmfpl,FDatmfpl),
atom_concat(Root,Ablmfpl,FAblmfpl),

ifthenelse(constraint([nb:pl],Box),true, 

% nominative mf sing
(asserta(lex(Lex,noun,[pos:noun,txt:Lex,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:sing,Sem])),
% accusative mf sing
asserta(lex(FAcmfsg,noun,[pos:noun,txt:FAcmfsg,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:sing,Sem])),
% genitive mf sing
asserta(lex(FGenmfsg,noun,[pos:noun,txt:FGenmfsg,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:sing,Sem])),
% dative mf sing
asserta(lex(FDatmfsg,noun,[pos:noun,txt:FDatmfsg,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:sing,Sem])),
% ablative mf sing
asserta(lex(FAblmfsg,noun,[pos:noun,txt:FAblmfsg,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 

% nominative mf pl
(asserta(lex(FNmfpl,noun,[pos:noun,txt:FNmfpl,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:pl,Sem])),
% accusative mf pl
asserta(lex(FAcmfpl,noun,[pos:noun,txt:FAcmfpl,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:pl,Sem])),
% genitive mf pl
asserta(lex(FGenmfpl,noun,[pos:noun,txt:FGenmfpl,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:pl,Sem])),
% dative mf pl
asserta(lex(FDatmfpl,noun,[pos:noun,txt:FDatmfpl,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:pl,Sem])),
% ablative mf pl
asserta(lex(FAblmfpl,noun,[pos:noun,txt:FAblmfpl,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_4_mf.




% special wordforms for MARE

lex(mari,noun,[pos:noun,txt:mari,lex:mare, case:abl, gender:neuter, class:common, ab:no, number:sing,sem:[thing, loc]]).
lex(maria,noun,[pos:noun,txt:maria,lex:mare, case:nom, gender:neuter, class:common, ab:no, number:pl,sem:[thing, loc]]).
lex(maria,noun,[pos:noun,txt:maria,lex:mare, case:acc, gender:neuter, class:common, ab:no, number:pl,sem:[thing, loc]]).




%
% DOMUS VULGUS
%

% The lex forms are entered here, not generated

lex(domus,noun,[pos:noun,txt:domus,lex:domus, case:nom, gender:fem, class:common, ab:no, number:sing,sem:[abstract, thing,loc]]).
lex(domus,noun,[pos:noun,txt:domus,lex:domus, case:gen, gender:fem, class:common, ab:no, number:sing,sem:[abstract, thing,loc]]).

lex(domus,noun, [pos:noun,txt:domus,lex:domus, case:nom, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).
lex(domus,noun, [pos:noun,txt:domus,lex:domus, case:acc, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).

lex(domum,noun,[pos:noun,txt:domum,lex:domus, case:acc, gender:fem, class:common, ab:no, number:sing,sem:[abstract, thing, loc]]).

lex(domui,noun,[pos:noun,txt:domui,lex:domus, case:dat, gender:fem, class:common, ab:no, number:sing,sem:[abstract, thing,loc]]).
lex(domo,noun, [pos:noun,txt:domo,lex:domus, case:abl, gender:fem, class:common, ab:no, number:sing,sem:[abstract, thing,loc]]).


lex(domos,noun, [pos:noun,txt:domos,lex:domus, case:acc, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).

lex(domuum,noun,[pos:noun,txt:domuum,lex:domus, case:gen, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).
lex(domum,noun, [pos:noun,txt:domum,lex:domus, case:gen, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).
lex(domorum,noun,[pos:noun,txt:domorum,lex:domus, case:gen, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).

lex(domibus,noun,[pos:noun,txt:domibus,lex:domus, case:dat, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).
lex(domibus,noun,[pos:noun,txt:domibus,lex:domus, case:abl, gender:fem, class:common, ab:no, number:pl,sem:[abstract, thing,loc]]).


lex(uulgus,noun,[pos:noun,txt:uulgus,lex:uulgus, case:nom, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).
lex(uulgus,noun,[pos:noun,txt:uulgus,lex:uulgus, case:acc, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).

lex(uolgus,noun,[pos:noun,txt:uolgus,lex:uulgus, case:nom, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).
lex(uolgus,noun,[pos:noun,txt:uolgus,lex:uulgus, case:acc, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).


lex(uulgi,noun,[pos:noun,txt:uulgi,lex:uulgus, case:gen, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).
lex(uolgi,noun,[pos:noun,txt:uolgi,lex:uulgus, case:gen, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).

lex(uulgo,noun,[pos:noun,txt:uulgo,lex:uulgus, case:dat, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).
lex(uolgo,noun,[pos:noun,txt:uolgo,lex:uulgus, case:dat, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).

lex(uulgo,noun,[pos:noun,txt:uulgo,lex:uulgus, case:abl, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).
lex(uolgo,noun,[pos:noun,txt:uolgo,lex:uulgus, case:abl, gender:neuter, class:common, ab:mm, number:sing,sem:[hum, thing]]).


% deus
%%%%%%


lex(diui,noun,[pos:noun,txt:diui,lex:deus, case:gen, gender:masc, class:common, ab:no, number:sing,sem:[divinity]]).
lex(diuo,noun,[pos:noun,txt:diuo,lex:deus, case:dat, gender:masc, class:common, ab:no, number:sing,sem:[divinity]]).
lex(diuo,noun,[pos:noun,txt:diuo,lex:deus, case:abl, gender:masc, class:common, ab:no, number:sing,sem:[divinity]]).

lex(diuos,noun,[pos:noun,txt:diuos,lex:deus, case:acc, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).

lex(dii,noun,[pos:noun,txt:dii,lex:deus, case:nom, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).
lex(di,noun,[pos:noun,txt:di,lex:deus, case:nom, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).

lex(deum,noun,[pos:noun,txt:deum,lex:deus, case:gen, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).

lex(deus,noun,[pos:noun,txt:deus,lex:deus, case:voc, gender:masc, class:common, ab:no, number:sing,sem:[divinity]]).

lex(diis,noun,[pos:noun,txt:diis,lex:deus, case:dat, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).
lex(dis,noun,[pos:noun,txt:dis,lex:deus, case:dat, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).

lex(diis,noun,[pos:noun,txt:diis,lex:deus, case:abl, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).
lex(dis,noun,[pos:noun,txt:dis,lex:deus, case:abl, gender:masc, class:common, ab:no, number:pl,sem:[divinity]]).


% odd vocatives
%%%%%%%%%%%%%%%

% names in -ius

lex(uergili,noun,[pos:noun,txt:uergili,lex:uergilius, case:voc, gender:masc, class:proper, ab:no, number:sing,sem:[hum]]).
lex(uini,noun,[pos:noun,txt:uini,lex:uinius, case:voc, gender:masc, class:proper, ab:no, number:sing,sem:[hum]]).
lex(antoni,noun,[pos:noun,txt:antoni,lex:antonius, case:voc, gender:masc, class:proper, ab:no, number:sing,sem:[hum]]).


% animalia
%%%%%%%%%%

% noun(3,neuter,animal,animal,ium,class:common, ab:no, sem:[thing,hum],[]).

lex(animalia,noun,[pos:noun,txt:animalia,lex:animal, case:acc, gender:neuter, class:common, ab:no, number:pl,sem:[thing, hum]]).
lex(animalia,noun,[pos:noun,txt:animalia,lex:animal, case:nom, gender:neuter, class:common, ab:no, number:pl,sem:[thing, hum]]).

% requiem
%%%%%%%%%

lex(requiem, noun, [pos:noun, txt:requiem, lex:requies, case:acc, gender:fem, class:common, ab:mm, number:sing, sem:[abstract]]).



macro_noun_5 :-

noun(5,Gender,Lex,Root,class:Class,Ab,Sem,Box),
declension_endings(n,5,mf,[Nmfsg,  Acmfsg,Genmfsg,Datmfsg,Ablmfsg,
                  Nmfpl,Acmfpl,Genmfpl,Datmfpl,Ablmfpl]),

atom_concat(Root,Nmfsg,FNmfsg),
atom_concat(Root,Acmfsg,FAcmfsg),
atom_concat(Root,Genmfsg,FGenmfsg),
atom_concat(Root,Datmfsg,FDatmfsg),
atom_concat(Root,Ablmfsg,FAblmfsg),
atom_concat(Root,Nmfpl,FNmfpl),
atom_concat(Root,Acmfpl,FAcmfpl),
atom_concat(Root,Genmfpl,FGenmfpl),
atom_concat(Root,Datmfpl,FDatmfpl),
atom_concat(Root,Ablmfpl,FAblmfpl),

ifthenelse(constraint([nb:pl],Box),true, 
% nominative mf sing
(asserta(lex(FNmfsg,noun,[pos:noun,txt:FNmfsg,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:sing,Sem])),
% accusative mf sing
asserta(lex(FAcmfsg,noun,[pos:noun,txt:FAcmfsg,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:sing,Sem])),
% genitive mf sing
asserta(lex(FGenmfsg,noun,[pos:noun,txt:FGenmfsg,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:sing,Sem])),
% dative mf sing
asserta(lex(FDatmfsg,noun,[pos:noun,txt:FDatmfsg,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:sing,Sem])),
% ablative mf sing
asserta(lex(FAblmfsg,noun,[pos:noun,txt:FAblmfsg,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 
% nominative mf pl
(asserta(lex(FNmfpl,noun,[pos:noun,txt:FNmfpl,lex:Lex, case:nom, gender:Gender, class:Class,Ab,number:pl,Sem])),
% accusative mf pl
asserta(lex(FAcmfpl,noun,[pos:noun,txt:FAcmfpl,lex:Lex, case:acc, gender:Gender, class:Class,Ab,number:pl,Sem])),
% genitive mf pl
asserta(lex(FGenmfpl,noun,[pos:noun,txt:FGenmfpl,lex:Lex, case:gen, gender:Gender, class:Class,Ab,number:pl,Sem])),
% dative mf pl
asserta(lex(FDatmfpl,noun,[pos:noun,txt:FDatmfpl,lex:Lex, case:dat, gender:Gender, class:Class,Ab,number:pl,Sem])),
% ablative mf pl
asserta(lex(FAblmfpl,noun,[pos:noun,txt:FAblmfpl,lex:Lex, case:abl, gender:Gender, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_5.

%




macro_noun_2_masc :-

noun(2,masc,Lex,Root,class:Class,Ab,Sem,Box),
declension_endings(n,2,masc,[_Nmsg,Acmsg,Genmsg,Datmsg,Ablmsg,
                     Nmpl,Acmpl,Genmpl,Datmpl,Ablmpl]),

ifthen(atom_concat(Part1,us,Lex), atom_concat(Root,e,FVocmsg)),
atom_concat(Root,Acmsg,FAcmsg),
atom_concat(Root,Genmsg,FGenmsg),
atom_concat(Root,Datmsg,FDatmsg),
atom_concat(Root,Ablmsg,FAblmsg),
atom_concat(Root,Nmpl,FNmpl),
atom_concat(Root,Acmpl,FAcmpl),
atom_concat(Root,Genmpl,FGenmpl),
atom_concat(Root,Datmpl,FDatmpl),
atom_concat(Root,Ablmpl,FAblmpl),

ifthenelse(constraint([nb:pl],Box),true, 
% nominative masc sing
(asserta(lex(Lex,noun,[pos:noun,txt:Lex,lex:Lex, case:nom, gender:masc, class:Class,Ab,number:sing,Sem])),
ifthen(atom_concat(Part1,us,Lex), 
 asserta(lex(FVocmsg,noun,[pos:noun,txt:FVocmsg,lex:Lex, case:voc, gender:masc, class:Class,Ab,number:sing,Sem]))),
% accusative masc sing
asserta(lex(FAcmsg,noun,[pos:noun,txt:FAcmsg,lex:Lex, case:acc, gender:masc, class:Class,Ab,number:sing,Sem])),
% genitive masc sing
asserta(lex(FGenmsg,noun,[pos:noun,txt:FGenmsg,lex:Lex, case:gen, gender:masc, class:Class,Ab,number:sing,Sem])),
% dative masc sing
asserta(lex(FDatmsg,noun,[pos:noun,txt:FDatmsg,lex:Lex, case:dat, gender:masc, class:Class,Ab,number:sing,Sem])),
% ablative masc sing
asserta(lex(FAblmsg,noun,[pos:noun,txt:FAblmsg,lex:Lex, case:abl, gender:masc, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 

% nominative masc pl
(asserta(lex(FNmpl,noun,[pos:noun,txt:FNmpl,lex:Lex, case:nom, gender:masc, class:Class,Ab,number:pl,Sem])),
% accusative masc pl
asserta(lex(FAcmpl,noun,[pos:noun,txt:FAcmpl,lex:Lex, case:acc, gender:masc, class:Class,Ab,number:pl,Sem])),
% genitive  masc pl
asserta(lex(FGenmpl,noun,[pos:noun,txt:FGenmpl,lex:Lex, case:gen, gender:masc, class:Class,Ab,number:pl,Sem])),
% dative masc pl
asserta(lex(FDatmpl,noun,[pos:noun,txt:FDatmpl,lex:Lex, case:dat, gender:masc, class:Class,Ab,number:pl,Sem])),
% ablative masc pl
asserta(lex(FAblmpl,noun,[pos:noun,txt:FAblmpl,lex:Lex, case:abl, gender:masc, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_2_masc.





/*
noun(er2,masc,ager,agr,class:common,ab:no,sem:[thing,loc],[]).
noun(er2,masc,liber,libr,class:common,ab:no,sem:[thing],[]).
noun(er2,masc,puer,puer,class:common,ab:no,sem:[hum],[]).
*/

macro_noun_2_masc_er :-

noun(er2,masc,Lex,Root,class:Class,Ab,Sem,Box),
declension_endings(n,2,masc,[_Nmsg,Acmsg,Genmsg,Datmsg,Ablmsg,
                     Nmpl,Acmpl,Genmpl,Datmpl,Ablmpl]),


atom_concat(Root,Acmsg,FAcmsg),
atom_concat(Root,Genmsg,FGenmsg),
atom_concat(Root,Datmsg,FDatmsg),
atom_concat(Root,Ablmsg,FAblmsg),
atom_concat(Root,Nmpl,FNmpl),
atom_concat(Root,Acmpl,FAcmpl),
atom_concat(Root,Genmpl,FGenmpl),
atom_concat(Root,Datmpl,FDatmpl),
atom_concat(Root,Ablmpl,FAblmpl),

ifthenelse(constraint([nb:pl],Box),true, 
% nominative masc sing
(asserta(lex(Lex,noun,[pos:noun,txt:Lex,lex:Lex, case:nom, gender:masc, class:Class,Ab,number:sing,Sem])),
% accusative masc sing
asserta(lex(FAcmsg,noun,[pos:noun,txt:FAcmsg,lex:Lex, case:acc, gender:masc, class:Class,Ab,number:sing,Sem])),
% genitive masc sing
asserta(lex(FGenmsg,noun,[pos:noun,txt:FGenmsg,lex:Lex, case:gen, gender:masc, class:Class,Ab,number:sing,Sem])),
% dative masc sing
asserta(lex(FDatmsg,noun,[pos:noun,txt:FDatmsg,lex:Lex, case:dat, gender:masc, class:Class,Ab,number:sing,Sem])),
% ablative masc sing
asserta(lex(FAblmsg,noun,[pos:noun,txt:FAblmsg,lex:Lex, case:abl, gender:masc, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 

% nominative masc pl
(asserta(lex(FNmpl,noun,[pos:noun,txt:FNmpl,lex:Lex, case:nom, gender:masc, class:Class,Ab,number:pl,Sem])),
% accusative masc pl
asserta(lex(FAcmpl,noun,[pos:noun,txt:FAcmpl,lex:Lex, case:acc, gender:masc, class:Class,Ab,number:pl,Sem])),
% genitive  masc pl
asserta(lex(FGenmpl,noun,[pos:noun,txt:FGenmpl,lex:Lex, case:gen, gender:masc, class:Class,Ab,number:pl,Sem])),
% dative masc pl
asserta(lex(FDatmpl,noun,[pos:noun,txt:FDatmpl,lex:Lex, case:dat, gender:masc, class:Class,Ab,number:pl,Sem])),
% ablative masc pl
asserta(lex(FAblmpl,noun,[pos:noun,txt:FAblmpl,lex:Lex, case:abl, gender:masc, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_2_masc_er.








macro_noun_2_fem :-

noun(2,fem,Lex,Root,class:Class,Ab,Sem,Box),
declension_endings(n,2,masc,[_Nmsg,Acmsg,Genmsg,Datmsg,Ablmsg,
                     Nmpl,Acmpl,Genmpl,Datmpl,Ablmpl]),

atom_concat(Root,Acmsg,FAcmsg),
atom_concat(Root,Genmsg,FGenmsg),
atom_concat(Root,Datmsg,FDatmsg),
atom_concat(Root,Ablmsg,FAblmsg),
atom_concat(Root,Nmpl,FNmpl),
atom_concat(Root,Acmpl,FAcmpl),
atom_concat(Root,Genmpl,FGenmpl),
atom_concat(Root,Datmpl,FDatmpl),
atom_concat(Root,Ablmpl,FAblmpl),

ifthenelse(constraint([nb:pl],Box),true, 
% nominative masc sing
(asserta(lex(Lex,noun,[pos:noun,txt:Lex,lex:Lex, case:nom, gender:fem, class:Class,Ab,number:sing,Sem])),
% accusative masc sing
asserta(lex(FAcmsg,noun,[pos:noun,txt:FAcmsg,lex:Lex, case:acc, gender:fem, class:Class,Ab,number:sing,Sem])),
% genitive masc sing
asserta(lex(FGenmsg,noun,[pos:noun,txt:FGenmsg,lex:Lex, case:gen, gender:fem, class:Class,Ab,number:sing,Sem])),
% dative masc sing
asserta(lex(FDatmsg,noun,[pos:noun,txt:FDatmsg,lex:Lex, case:dat, gender:fem, class:Class,Ab,number:sing,Sem])),
% ablative masc sing
asserta(lex(FAblmsg,noun,[pos:noun,txt:FAblmsg,lex:Lex, case:abl, gender:fem, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 

% nominative masc pl
(asserta(lex(FNmpl,noun,[pos:noun,txt:FNmpl,lex:Lex, case:nom, gender:fem, class:Class,Ab,number:pl,Sem])),
% accusative masc pl
asserta(lex(FAcmpl,noun,[pos:noun,txt:FAcmpl,lex:Lex, case:acc, gender:fem, class:Class,Ab,number:pl,Sem])),
% genitive  masc pl
asserta(lex(FGenmpl,noun,[pos:noun,txt:FGenmpl,lex:Lex, case:gen, gender:fem, class:Class,Ab,number:pl,Sem])),
% dative masc pl
asserta(lex(FDatmpl,noun,[pos:noun,txt:FDatmpl,lex:Lex, case:dat, gender:fem, class:Class,Ab,number:pl,Sem])),
% ablative masc pl
asserta(lex(FAblmpl,noun,[pos:noun,txt:FAblmpl,lex:Lex, case:abl, gender:fem, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_2_fem.

%




macro_noun_2_n :-

noun(2,neuter,Lex,Root,class:Class,Ab,Sem,Box),
declension_endings(n,2,neuter,[Nnsg,Acnsg,Gennsg,Datnsg,Ablnsg,
                       Nnpl,Acnpl,Gennpl,Datnpl,Ablnpl]),



atom_concat(Root,Nnsg,FNnsg),
atom_concat(Root,Acnsg,FAcnsg),
atom_concat(Root,Gennsg,FGennsg),
atom_concat(Root,Datnsg,FDatnsg),
atom_concat(Root,Ablnsg,FAblnsg),
atom_concat(Root,Nnpl,FNnpl),
atom_concat(Root,Acnpl,FAcnpl),
atom_concat(Root,Gennpl,FGennpl),
atom_concat(Root,Datnpl,FDatnpl),
atom_concat(Root,Ablnpl,FAblnpl),

ifthenelse(constraint([nb:pl],Box),true, 
% nominative neuter sing
(asserta(lex(FNnsg,noun,[pos:noun,txt:FNnsg,lex:Lex, case:nom, gender:neuter, class:Class,Ab,number:sing,Sem])),
% accusative neuter sing
asserta(lex(FAcnsg,noun,[pos:noun,txt:FAcnsg,lex:Lex, case:acc, gender:neuter, class:Class,Ab,number:sing,Sem])),
% genitive neuter sing
asserta(lex(FGennsg,noun,[pos:noun,txt:FGennsg,lex:Lex, case:gen, gender:neuter, class:Class,Ab,number:sing,Sem])),
% dative neuter sing
asserta(lex(FDatnsg,noun,[pos:noun,txt:FDatnsg,lex:Lex, case:dat, gender:neuter, class:Class,Ab,number:sing,Sem])),
% ablative neuter sing
asserta(lex(FAblnsg,noun,[pos:noun,txt:FAblnsg,lex:Lex, case:abl, gender:neuter, class:Class,Ab,number:sing,Sem])) )),

ifthenelse(constraint([nb:sg],Box),true, 
% nominative neuter pl
(asserta(lex(FNnpl,noun,[pos:noun,txt:FNnpl,lex:Lex, case:nom, gender:neuter, class:Class,Ab,number:pl,Sem])),
% accusative neuter pl
asserta(lex(FAcnpl,noun,[pos:noun,txt:FAcnpl,lex:Lex, case:acc, gender:neuter, class:Class,Ab,number:pl,Sem])),
% genitive  neuter pl
asserta(lex(FGennpl,noun,[pos:noun,txt:FGennpl,lex:Lex, case:gen, gender:neuter, class:Class,Ab,number:pl,Sem])),
% dative neuter pl
asserta(lex(FDatnpl,noun,[pos:noun,txt:FDatnpl,lex:Lex, case:dat, gender:neuter, class:Class,Ab,number:pl,Sem])),
% ablative neuter pl
asserta(lex(FAblnpl,noun,[pos:noun,txt:FAblnpl,lex:Lex, case:abl, gender:neuter, class:Class,Ab,number:pl,Sem])) )),

fail.

macro_noun_2_n.






% SECOND PASS FOR COMPOUND IRREGULAR VERBS
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


% ensures that we get all the forms we need for a verb such as abire, where ire is recognized
% and lends the necessary forms

mkmore :-

verb([v(Full_Lex,Conj,xxx,RootPft,RootSup)],Class,Kind), % The xxx as value for RootPr tags an irregular verb
lex(Form,v,FS),                                          % we have a form of the root verb (e.g. ferret...)
                                                         % all word forms will be recalled because of the fail
							 % building up a loop
                                                         % note that we do not know it is the right verb
							 % until atom_concat has managed to find out 
							 % on the basis of producing string divisions
                                                         % until the right one is found
							 % nil+abire,a+bire, *** ab+ire ***, abi+re, abir+e, abire+nil
constraint([lex:Lex],FS),
Lex \= Full_Lex,                   % the process should not apply to its own product (with an empty Pre)
atom_concat(Pre,Lex,Full_Lex),     % the verb we are looking at results from the concatenation 
                                   % of a prefix and an irregular verb (redire, praeferre,...)
pick(lex:Lex,FS,FS1),              % getting rid of the values for the core irregular verb
pick(txt:Form,FS1,FS2),
atom_concat(Pre,Form,Full_Form),
append([lex:Full_Lex],FS2,FS3),      % substituting the new ones
append([txt:Full_Form],FS3,FS_New),
asserta(lex(Full_Form,v,FS_New)),    % asserting the result
fail.

mkmore.


% propterea, necesse

lex(propterea,dummy,[]).
lex(necesse,dummy,[]).



% prodesse


lex(prosunto, v, [txt:prosunto, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:imperative, number:pl, person:3]).
lex(prodesto, v, [txt:prodesto, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:imperative, number:sing, person:3]).
lex(prodestote, v, [txt:prodestote, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:imperative, number:pl, person:2]).
lex(prodesto, v, [txt:prodesto, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:imperative, number:sing, person:2]).
lex(prodeste, v, [txt:prodeste, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:imperative, number:pl, person:2]).
lex(prodes, v, [txt:prodes, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:imperative, number:sing, person:2]).
lex(prodesse, v, [txt:prodesse, lex:prodesse, pos:v, class:v_esse, type:nonfinite, voice:act, tense:present, kind:std, mood:infinitive, number:_, person:_]).
lex(profore, v, [txt:profore, lex:prodesse, pos:v, class:v_esse, type:nonfinite, voice:act, tense:future, kind:std, mood:infinitive, number:_, person:_]).
lex(prodessetis, v, [txt:prodessetis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:pl, person:2]).
lex(prodessemus, v, [txt:prodessemus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:pl, person:1]).
lex(profores, v, [txt:profores, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:2]).
lex(prodesses, v, [txt:prodesses, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:2]).
lex(proforem, v, [txt:proforem, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:1]).
lex(prodessem, v, [txt:prodessem, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:1]).
lex(proforent, v, [txt:proforent, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:pl, person:3]).
lex(prodessent, v, [txt:prodessent, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:pl, person:3]).
lex(proforet, v, [txt:proforet, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:3]).
lex(prodesset, v, [txt:prodesset, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:subjunctive, number:sing, person:3]).
lex(proderatis, v, [txt:proderatis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:indicative, number:pl, person:2]).
lex(proderamus, v, [txt:proderamus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:indicative, number:pl, person:1]).
lex(proderas, v, [txt:proderas, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:indicative, number:sing, person:2]).
lex(proderam, v, [txt:proderam, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:indicative, number:sing, person:1]).
lex(proderant, v, [txt:proderant, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:indicative, number:pl, person:3]).
lex(proderat, v, [txt:proderat, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:imperfect, kind:std, mood:indicative, number:sing, person:3]).
lex(proderitis, v, [txt:proderitis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:indicative, number:pl, person:2]).
lex(proderimus, v, [txt:proderimus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:indicative, number:pl, person:1]).
lex(proderis, v, [txt:proderis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:indicative, number:sing, person:2]).
lex(prodero, v, [txt:prodero, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:indicative, number:sing, person:1]).
lex(proderunt, v, [txt:proderunt, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:indicative, number:pl, person:3]).
lex(proderit, v, [txt:proderit, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future, kind:std, mood:indicative, number:sing, person:3]).
lex(prositis, v, [txt:prositis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:subjunctive, number:pl, person:2]).
lex(prosimus, v, [txt:prosimus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:subjunctive, number:pl, person:1]).
lex(prosis, v, [txt:prosis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:subjunctive, number:sing, person:2]).
lex(prosim, v, [txt:prosim, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:subjunctive, number:sing, person:1]).
lex(prosint, v, [txt:prosint, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:subjunctive, number:pl, person:3]).
lex(prosit, v, [txt:prosit, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:subjunctive, number:sing, person:3]).
lex(prodestis, v, [txt:prodestis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:indicative, number:pl, person:2]).
lex(prosumus, v, [txt:prosumus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:indicative, number:pl, person:1]).
lex(prodes, v, [txt:prodes, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:indicative, number:sing, person:2]).
lex(prosum, v, [txt:prosum, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:indicative, number:sing, person:1]).
lex(prosunt, v, [txt:prosunt, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:indicative, number:pl, person:3]).
lex(prodest, v, [txt:prodest, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:present, kind:std, mood:indicative, number:sing, person:3]).
lex(profuit, v, [txt:profuit, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:indicative, number:sing, person:3]).
lex(profuerunt, v, [txt:profuerunt, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:indicative, number:pl, person:3]).
lex(profuere, v, [txt:profuere, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:indicative, number:pl, person:3]).
lex(profui, v, [txt:profui, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:indicative, number:sing, person:1]).
lex(profuisti, v, [txt:profuisti, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:indicative, number:sing, person:2]).
lex(profuimus, v, [txt:profuimus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:indicative, number:pl, person:1]).
lex(profuistis, v, [txt:profuistis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:indicative, number:pl, person:2]).
lex(profuerat, v, [txt:profuerat, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:indicative, number:sing, person:3]).
lex(profuerant, v, [txt:profuerant, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:indicative, number:pl, person:3]).
lex(profueram, v, [txt:profueram, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:indicative, number:sing, person:1]).
lex(profueras, v, [txt:profueras, lex:prodesse, pos:v, class:v_esse, type:finite, kind:_, mood:indicative, voice:act, tense:pluperfect, number:sing, person:2]).
lex(profueramus, v, [txt:profueramus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:indicative, number:pl, person:1]).
lex(profueratis, v, [txt:profueratis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:indicative, number:pl, person:2]).
lex(profuerit, v, [txt:profuerit, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future_perfect, kind:_, mood:indicative, number:sing, person:3]).
lex(profuerint, v, [txt:profuerint, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future_perfect, kind:_, mood:indicative, number:pl, person:3]).
lex(profuero, v, [txt:profuero, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future_perfect, kind:_, mood:indicative, number:sing, person:1]).
lex(profueris, v, [txt:profueris, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future_perfect, kind:_, mood:indicative, number:sing, person:2]).
lex(profuerimus, v, [txt:profuerimus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future_perfect, kind:_, mood:indicative, number:pl, person:1]).
lex(profueritis, v, [txt:profueritis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:future_perfect, kind:_, mood:indicative, number:pl, person:2]).
lex(profuerit, v, [txt:profuerit, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:subjunctive, number:sing, person:3]).
lex(profuerint, v, [txt:profuerint, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:subjunctive, number:pl, person:3]).
lex(profuerim, v, [txt:profuerim, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:subjunctive, number:sing, person:1]).
lex(profueris, v, [txt:profueris, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:subjunctive, number:sing, person:2]).
lex(profuerimus, v, [txt:profuerimus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:subjunctive, number:pl, person:1]).
lex(profueritis, v, [txt:profueritis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:perfect, kind:_, mood:subjunctive, number:pl, person:2]).
lex(profuisset, v, [txt:profuisset, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:subjunctive, number:sing, person:3]).
lex(profuissent, v, [txt:profuissent, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:subjunctive, number:pl, person:3]).
lex(profuissem, v, [txt:profuissem, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:subjunctive, number:sing, person:1]).
lex(profuisses, v, [txt:profuisses, lex:prodesse, pos:v, class:v_esse, type:finite, kind:_, mood:subjunctive, voice:act, tense:pluperfect, number:sing, person:2]).
lex(profuissemus, v, [txt:profuissemus, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:subjunctive, number:pl, person:1]).
lex(profuissetis, v, [txt:profuissetis, lex:prodesse, pos:v, class:v_esse, type:finite, voice:act, tense:pluperfect, kind:_, mood:subjunctive, number:pl, person:2]).
lex(profuisse, v, [txt:profuisse, lex:prodesse, pos:v, class:v_esse, type:nonfinite, voice:act, tense:past, kind:_, mood:infinitive, number:_, person:_]).

% ppf MORI

lex(moritura, p_f, [pos:p_f, txt:moritura, case:abl, gender:fem, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moritura, p_f, [pos:p_f, txt:moritura, case:acc, gender:neuter, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moritura, p_f, [pos:p_f, txt:moritura, case:nom, gender:fem, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moritura, p_f, [pos:p_f, txt:moritura, case:nom, gender:neuter, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturae, p_f, [pos:p_f, txt:moriturae, case:dat, gender:fem, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturae, p_f, [pos:p_f, txt:moriturae, case:gen, gender:fem, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturae, p_f, [pos:p_f, txt:moriturae, case:nom, gender:fem, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituram, p_f, [pos:p_f, txt:morituram, case:acc, gender:fem, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturarum, p_f, [pos:p_f, txt:moriturarum, case:gen, gender:fem, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituras, p_f, [pos:p_f, txt:morituras, case:acc, gender:fem, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituri, p_f, [pos:p_f, txt:morituri, case:gen, gender:masc, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituri, p_f, [pos:p_f, txt:morituri, case:gen, gender:neuter, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituri, p_f, [pos:p_f, txt:morituri, case:nom, gender:masc, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituris, p_f, [pos:p_f, txt:morituris, case:abl, gender:fem, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituris, p_f, [pos:p_f, txt:morituris, case:abl, gender:masc, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituris, p_f, [pos:p_f, txt:morituris, case:abl, gender:neuter, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituris, p_f, [pos:p_f, txt:morituris, case:dat, gender:fem, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituris, p_f, [pos:p_f, txt:morituris, case:dat, gender:masc, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituris, p_f, [pos:p_f, txt:morituris, case:dat, gender:neuter, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituro, p_f, [pos:p_f, txt:morituro, case:abl, gender:masc, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituro, p_f, [pos:p_f, txt:morituro, case:abl, gender:neuter, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituro, p_f, [pos:p_f, txt:morituro, case:dat, gender:masc, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituro, p_f, [pos:p_f, txt:morituro, case:dat, gender:neuter, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturorum, p_f, [pos:p_f, txt:moriturorum, case:gen, gender:masc, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturorum, p_f, [pos:p_f, txt:moriturorum, case:gen, gender:neuter, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(morituros, p_f, [pos:p_f, txt:morituros, case:acc, gender:masc, number:pl, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturum, p_f, [pos:p_f, txt:moriturum, case:acc, gender:masc, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturum, p_f, [pos:p_f, txt:moriturum, case:acc, gender:neuter, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturum, p_f, [pos:p_f, txt:moriturum, case:nom, gender:neuter, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).
lex(moriturus, p_f, [pos:p_f, txt:moriturus, case:nom, gender:masc, number:sing, lex:mori, class:intr, type:p_f, kind:dep, mood:participle, person:3]).

% PLACITUM

lex(placitum,v,[pos:v,class:vimp,type:supine,lex:placet,
                  voice:act,txt:placitum ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:3]).

lex(placitum,v,[pos:v,class:vimp,type:finite,lex:placet,
                  voice:act,txt:placitum ,tense:perfect,kind:std,mood:indicative,
                  number:sing,person:3]).

% SALVERE

lex(saluere, v, [pos:v, class:intr, type:nonfinite, lex:saluere, voice:act, txt:saluere, tense:present, kind:std, mood:infinitive, number:_, person:_]).
lex(salue, v, [pos:v, class:intr, type:finite, lex:saluere, voice:act, txt:salue, tense:present, kind:std, mood:imperative, number:sing, person:2]).
lex(salueto, v, [pos:v, class:intr, type:finite, lex:saluere, voice:act, txt:salueto, tense:future, kind:std, mood:imperative, number:sing, person:2]).
lex(salueto, v, [pos:v, class:intr, type:finite, lex:saluere, voice:act, txt:salueto, tense:future, kind:std, mood:imperative, number:sing, person:3]).
lex(saluetote, v, [pos:v, class:intr, type:finite, lex:saluere, voice:act, txt:saluetote, tense:future, kind:std, mood:imperative, number:pl, person:2]).
lex(saluete, v, [pos:v, class:intr, type:finite, lex:saluere, voice:act, txt:saluete, tense:present, kind:std, mood:imperative, number:pl, person:2]).


% EST (EDERE)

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


%
%
%  END OF MORPHOLOGICAL GENERATION PROCEDURES
%

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%



%
% PERSONAL PRONOUNS
%

lex(ego, prpers,[pos:prpers,txt:ego,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:nom, sem:[hum]]).
lex(ipse, prpers,[pos:prpers,txt:ipse,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:nom, sem:[hum]]).
lex(egomet, prpers,[pos:prpers,txt:ego,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:nom, sem:[hum]]).
lex(me, prpers,[pos:prpers,txt:me,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).
lex(memet, prpers,[pos:prpers,txt:me,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).
lex(mei, prpers,[pos:prpers,txt:mei,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:gen, sem:[hum]]).
lex(mihi, prpers,[pos:prpers,txt:mihi,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:dat, sem:[hum]]).
lex(me, prpers,[pos:prpers,txt:me,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).
lex(memet, prpers,[pos:prpers,txt:me,lex:pp1sg,
                 number:sing, person:1, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).
lex(tu, prpers,[pos:prpers,txt:tu,lex:pp2sg,
                 number:sing, person:2, gender:or([masc,fem]),
                 case:nom, sem:[hum]]).
lex(ipse, prpers,[pos:prpers,txt:ipse,lex:pp2sg,
                 number:sing, person:2, gender:or([masc,fem]),
                 case:nom, sem:[hum]]).
lex(te, prpers,[pos:prpers,txt:te,lex:pp2sg,
                 number:sing, person:2, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).
lex(tui, prpers,[pos:prpers,txt:tui,lex:pp2sg,                           % overgeneration with poss tui !!!!
               number:sing, person:2, gender:or([masc,fem]),
               case:gen, sem:[hum]]).
lex(tibi, prpers,[pos:prpers,txt:tibi,lex:pp2sg,
                 number:sing, person:2, gender:or([masc,fem]),
                 case:dat, sem:[hum]]).
lex(te, prpers,[pos:prpers,txt:te,lex:pp2sg,
                 number:sing, person:2, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).
lex(nos, prpers,[pos:prpers,txt:nos,lex:pp1pl,
                 number:pl, person:1, gender:or([masc,fem]),
                 case:nom, sem:[hum]]).
lex(ipsi, prpers,[pos:prpers,txt:ipsi,lex:pp1pl,
                 number:pl, person:1, gender:masc,
                 case:nom, sem:[hum]]).
lex(ipsae, prpers,[pos:prpers,txt:ipsae,lex:pp1pl,
                 number:pl, person:1, gender:fem,
                 case:nom, sem:[hum]]).
lex(nos, prpers,[pos:prpers,txt:nos,lex:pp1pl,
                 number:pl, person:1, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).
lex(nostri, prpers,[pos:prpers,txt:nostri,lex:pp1pl,
                 number:pl, person:1, gender:or([masc,fem]),
                 case:gen, sem:[hum]]).
lex(nostrum, prpers,[pos:prpers,txt:nostrum,lex:pp1pl,
                 number:pl, person:1, gender:or([masc,fem]),
                 case:gen, sem:[hum]]).
lex(nobis, prpers,[pos:prpers,txt:nobis,lex:pp1pl,
                 number:pl, person:1, gender:or([masc,fem]),
                 case:dat, sem:[hum]]).
lex(nobis, prpers,[pos:prpers,txt:nobis,lex:pp1pl,
                 number:pl, person:1, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).
lex(uos, prpers,[pos:prpers,txt:uos,lex:pp2pl,
                 number:pl, person:2, gender:or([masc,fem]),
                 case:nom, sem:[hum]]).
lex(ipsi, prpers,[pos:prpers,txt:ipsi,lex:pp2pl,
                 number:pl, person:2, gender:masc,
                 case:nom, sem:[hum]]).
lex(ipsae, prpers,[pos:prpers,txt:ipsae,lex:pp2pl,
                 number:pl, person:2, gender:fem,
                 case:nom, sem:[hum]]).
lex(uos, prpers,[pos:prpers,txt:uos,lex:pp2pl,
                 number:pl, person:2, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).
lex(uestri, prpers,[pos:prpers,txt:uestri,lex:pp2pl,
                 number:pl, person:2, gender:or([masc,fem]),
                 case:gen, sem:[hum]]).
lex(uestrum, prpers,[pos:prpers,txt:uestrum,lex:pp2pl,
                 number:pl, person:2, gender:or([masc,fem]),
                 case:gen, sem:[hum]]).
lex(uobis, prpers,[pos:prpers,txt:uobis,lex:pp2pl,
                 number:pl, person:2, gender:or([masc,fem]),
                 case:dat, sem:[hum]]).
lex(uobis, prpers,[pos:prpers,txt:uobis,lex:pp2pl,
                 number:pl, person:2, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).

% the reflexive pronouns need to be segregated (see the lex value)
% they need to be accessed by the parser for the double interpretation 
% of SE in subordinate clauses : rex dixit se reginam amasse


lex(se, prpers,[pos:prpers,txt:se,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).

lex(sese, prpers,[pos:prpers,txt:sese,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).

lex(semet, prpers,[pos:prpers,txt:semet,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:acc, sem:[hum]]).


%%%%%

lex(sui, prpers,[pos:prpers,txt:sui,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:gen, sem:[hum]]).
lex(sibi, prpers,[pos:prpers,txt:sibi,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:dat, sem:[hum]]).
lex(se, prpers,[pos:prpers,txt:se,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).
lex(sese, prpers,[pos:prpers,txt:sese,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).
lex(semet, prpers,[pos:prpers,txt:semet,lex:pp3refl,
                 number:or([sing,pl]), person:3, gender:or([masc,fem]),
                 case:abl, sem:[hum]]).






% RELATIVE PRONOUNS
%

lex(qui, relative, [pos:relative, txt:qui, lex:relnommascsing,gender:masc,
                    case:nom, number:sing, function:[subject]]).
lex(qui, relative, [pos:relative, txt:qui, lex:relnommascsing,gender:masc,
                    case:nom, number:pl, function:[subject]]).
lex(quisquis, relative, [pos:relative, txt:quisquis, lex:relnommascsing,gender:masc,
                    case:nom, number:sing, function:[subject]]).

		% acc rel pros must also bear the 'subject' function on account 
                % of their use as subjects in nonfinite clauses :
                     % quem puto epistulam scripsisse

lex(quem, relative, [pos:relative, txt:quem, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[object]]).
lex(quem, relative, [pos:relative, txt:quem, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[object_i]]).
lex(quem, relative, [pos:relative, txt:quem, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[prep_cplt]]).
lex(quem, relative, [pos:relative, txt:quem, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[subject]]).

	% it should be kept in mind that object_i is like a direct object in that it requires an accusative
	% and like an indirect object as far as its semantic role is concerned

lex(cuius, relative, [pos:relative, txt:cuius, lex:relgen3gsing,gender:masc,
                    case:gen, number:sing, function:[noun_cplt]]).
					
lex(cuius, relative, [pos:relative, txt:cuius, lex:relgen3gsing,gender:masc,
                    case:gen, number:sing, function:[object_i]]).					
					
lex(cuius, relative, [pos:relative, txt:cuius, lex:relgen3gsing,gender:masc,
                   case:gen, number:sing, function:[arg]]).		                  % think of 'interest' !!!!!
  			
lex(cuius, relative, [pos:relative, txt:cuius, lex:relgen3gsing,gender:fem,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(cuius, relative, [pos:relative, txt:cuius, lex:relgen3gsing,gender:fem,
                    case:gen, number:sing, function:[object_i]]).		
								
lex(cuius, relative, [pos:relative, txt:cuius, lex:relgen3gsing,gender:neuter,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(cuius, relative, [pos:relative, txt:cuius, lex:relgen3gsing,gender:neuter,
                    case:gen, number:sing, function:[object_i]]).



lex(cui, relative, [pos:relative, txt:cui, lex:reldat3gsing,gender:or([masc,fem,neuter]),
                    case:dat, number:sing, function:[i_object]]).

lex(quo, relative, [pos:relative, txt:quo, lex:relablmascneutersing,gender:or([masc,neuter]),
                    case:abl, number:sing, function:[prep_cplt]]).
lex(quo, relative, [pos:relative, txt:quo, lex:relablmascneutersing,gender:or([masc,neuter]),
                    case:abl, number:sing, function:[object_i]]).
lex(quo, relative, [pos:relative, txt:quo, lex:relablmascneutersing,gender:or([masc,neuter]),
                    case:abl, number:sing, function:[agent]]).
lex(quo, relative, [pos:relative, txt:quo, lex:relablmascneutersing,gender:or([masc,neuter]),
                    case:abl, number:sing, function:[adjunct]]).
lex(quoquo, relative, [pos:relative, txt:quoquo, lex:relablmascneutersing,gender:or([masc,neuter]),
                    case:abl, number:sing, function:[prep_cplt]]).

  % QUAE, an overloaded relative pronoun:

lex(quae, relative, [pos:relative, txt:quae, lex:relnomfemsing,gender:fem,
                    case:nom, number:sing, function:[subject]]).

lex(quae, relative, [pos:relative, txt:quae, lex:relnomfempl,gender:fem,
                    case:nom, number:pl, function:[subject]]).
lex(quae, relative, [pos:relative, txt:quae, lex:relnomneuterpl,gender:neuter,
                    case:nom, number:pl, function:[subject]]).
lex(quae, relative, [pos:relative, txt:quae, lex:relaccneuterpl,gender:neuter,
                    case:acc, number:pl, function:[object]]).
lex(quae, relative, [pos:relative, txt:quae, lex:relaccneuterpl,gender:neuter,
                    case:acc, number:pl, function:[subject]]).

lex(quam, relative, [pos:relative, txt:quam, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[object]]).
lex(quam, relative, [pos:relative, txt:quam, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[object_i]]).
lex(quam, relative, [pos:relative, txt:quam, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[prep_cplt]]).
lex(quam, relative, [pos:relative, txt:quam, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[subject]]).

lex(qua, relative, [pos:relative, txt:qua, lex:relablfemsing,gender:fem,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(qua, relative, [pos:relative, txt:qua, lex:relablfemsing,gender:fem,
                    case:abl, number:sing, function:[agent]]).
lex(qua, relative, [pos:relative, txt:qua, lex:relablfemsing,gender:fem,
                    case:abl, number:sing, function:[object_i]]).
lex(qua, relative, [pos:relative, txt:qua, lex:relablfemsing,gender:fem,
                    case:abl, number:sing, function:[adjunct]]).

lex(quod, relative, [pos:relative, txt:quod, lex:relneutersing,gender:neuter,
                    case:nom, number:sing, function:[subject]]).
lex(quod, relative, [pos:relative, txt:quod, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[subject]]).
lex(quod, relative, [pos:relative, txt:quod, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[object]]).
lex(quod, relative, [pos:relative, txt:quod, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[prep_cplt]]).

lex(quidquid, relative, [pos:relative, txt:quidquid, lex:relneutersing,gender:neuter,
                    case:nom, number:sing, function:[subject]]).
lex(quidquid, relative, [pos:relative, txt:quidquid, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[subject]]).
lex(quidquid, relative, [pos:relative, txt:quidquid, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[object]]).
lex(quidquid, relative, [pos:relative, txt:quidquid, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[prep_cplt]]).

lex(quos, relative, [pos:relative, txt:quos, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[object]]).
lex(quos, relative, [pos:relative, txt:quos, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[object_i]]).
lex(quos, relative, [pos:relative, txt:quos, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[prep_cplt]]).
lex(quos, relative, [pos:relative, txt:quos, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[subject]]).

lex(quorum, relative, [pos:relative, txt:quorum, lex:relgenmascneuterpl,gender:masc,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(quorum, relative, [pos:relative, txt:quorum, lex:relgenmascneuterpl,gender:neuter,
                    case:gen, number:pl, function:[noun_cplt]]).
					
lex(quorum, relative, [pos:relative, txt:quorum, lex:relgenmascneuterpl,gender:masc,
                    case:gen, number:pl, function:[object_i]]).
lex(quorum, relative, [pos:relative, txt:quorum, lex:relgenmascneuterpl,gender:neuter,
                    case:gen, number:pl, function:[object_i]]).					

lex(quibus, relative, [pos:relative, txt:quibus, lex:reldatabl3gpl,gender:or([masc,fem,neuter]),
                    case:dat, number:pl, function:[i_object]]).
lex(quibus, relative, [pos:relative, txt:quibus, lex:relabl3gpl,gender:or([masc,fem,neuter]),
                    case:abl, number:pl, function:[prep_cplt]]).
lex(quibus, relative, [pos:relative, txt:quibus, lex:relabl3gpl,gender:or([masc,fem,neuter]),
                    case:abl, number:pl, function:[agent]]).
lex(quibus, relative, [pos:relative, txt:quibus, lex:relabl3gpl,gender:or([masc,fem,neuter]),
                    case:abl, number:pl, function:[object_i]]).
lex(quibus, relative, [pos:relative, txt:quibus, lex:relabl3gpl,gender:or([masc,fem,neuter]),
                    case:abl, number:pl, function:[adjunct]]).


lex(quas, relative, [pos:relative, txt:quas, lex:relaccfempl,gender:fem,
                    case:acc, number:pl, function:[object]]).
lex(quas, relative, [pos:relative, txt:quas, lex:relaccfempl,gender:fem,
                    case:acc, number:pl, function:[prep_cplt]]).
lex(quas, relative, [pos:relative, txt:quas, lex:relaccfempl,gender:fem,
                    case:acc, number:pl, function:[subject]]).
lex(quarum, relative, [pos:relative, txt:quarum, lex:relgenfempl,gender:fem,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(quarum, relative, [pos:relative, txt:quarum, lex:relgenfempl,gender:fem,
                    case:gen, number:pl, function:[object_i]]).








lex(quicumque, relative, [pos:relative, txt:quicumque, lex:relnommascsing,gender:masc,
                    case:nom, number:or([sing,pl]), function:[subject]]).
lex(quemcumque, relative, [pos:relative, txt:quemcumque, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[object]]).
lex(quemcumque, relative, [pos:relative, txt:quemcumque, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[object_i]]).
lex(quemcumque, relative, [pos:relative, txt:quemcumque, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[prep_cplt]]).
lex(quemcumque, relative, [pos:relative, txt:quemcumque, lex:relaccmascsing,gender:masc,
                    case:acc, number:sing, function:[subject]]).
lex(cuiuscumque, relative, [pos:relative, txt:cuiuscumque, lex:relgen3gsing,gender:or([masc,fem,neuter]),
                    case:gen, number:sing, function:[noun_cplt]]).
lex(cuicumque, relative, [pos:relative, txt:cuicumque, lex:reldat3gsing,gender:or([masc,fem,neuter]),
                    case:dat, number:sing, function:[i_object]]).
lex(quocumque, relative, [pos:relative, txt:quocumque, lex:relablmascneutersing,gender:or([masc,neuter]),
                    case:abl, number:sing, function:[prep_cplt]]).
lex(quaecumque, relative, [pos:relative, txt:quaecumque, lex:relnomfemsing,gender:fem,
                    case:nom, number:sing, function:[subject]]).
lex(quaecumque, relative, [pos:relative, txt:quaecumque, lex:relnomfempl,gender:fem,
                    case:nom, number:pl, function:[subject]]).
lex(quaecumque, relative, [pos:relative, txt:quaecumque, lex:relnomneuterpl,gender:neuter,
                    case:nom, number:pl, function:[subject]]).
lex(quaecumque, relative, [pos:relative, txt:quaecumque, lex:relaccneuterpl,gender:neuter,
                    case:acc, number:pl, function:[object]]).
lex(quaecumque, relative, [pos:relative, txt:quaecumque, lex:relaccneuterpl,gender:neuter,
                    case:acc, number:pl, function:[subject]]).
lex(quamcumque, relative, [pos:relative, txt:quamcumque, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[object]]).
lex(quamcumque, relative, [pos:relative, txt:quamcumque, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[object_i]]).
lex(quamcumque, relative, [pos:relative, txt:quamcumque, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[prep_cplt]]).
lex(quamcumque, relative, [pos:relative, txt:quamcumque, lex:relaccfemsing,gender:fem,
                    case:acc, number:sing, function:[subject]]).
lex(quacumque, relative, [pos:relative, txt:quacumque, lex:relablfemsing,gender:fem,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(quodcumque, relative, [pos:relative, txt:quodcumque, lex:relneutersing,gender:neuter,
                    case:nom, number:sing, function:[subject]]).
lex(quodcumque, relative, [pos:relative, txt:quodcumque, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[subject]]).

lex(quodcumque, relative, [pos:relative, txt:quodcumque, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[object]]).
lex(quodcumque, relative, [pos:relative, txt:quodcumque, lex:relneutersing,gender:neuter,
                    case:acc, number:sing, function:[prep_cplt]]).
lex(quoscumque, relative, [pos:relative, txt:quoscumque, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[object]]).
lex(quoscumque, relative, [pos:relative, txt:quoscumque, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[object_i]]).
lex(quoscumque, relative, [pos:relative, txt:quoscumque, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[prep_cplt]]).
lex(quoscumque, relative, [pos:relative, txt:quoscumque, lex:relaccmascpl,gender:masc,
                    case:acc, number:pl, function:[subject]]).
lex(quorumcumque, relative, [pos:relative, txt:quorumcumque, lex:relgenmascneuterpl,gender:or([masc,neuter]),
                    case:gen, number:pl, function:[noun_cplt]]).
lex(quibuscumque, relative, [pos:relative, txt:quibuscumque, lex:reldatabl3gpl,gender:or([masc,fem,neuter]),
                    case:dat, number:pl, function:[i_object]]).
lex(quibuscumque, relative, [pos:relative, txt:quibuscumque, lex:reldatabl3gpl,gender:or([masc,fem,neuter]),
                    case:abl, number:pl, function:[prep_cplt]]).
lex(quascumque, relative, [pos:relative, txt:quascumque, lex:relaccfempl,gender:fem,
                    case:acc, number:pl, function:[object]]).
lex(quascumque, relative, [pos:relative, txt:quascumque, lex:relaccfempl,gender:fem,
                    case:acc, number:pl, function:[prep_cplt]]).
lex(quascumque, relative, [pos:relative, txt:quascumque, lex:relaccfempl,gender:fem,
                    case:acc, number:pl, function:[subject]]).
lex(quarumcumque, relative, [pos:relative, txt:quarumcumque, lex:relgenfempl,gender:fem,
                    case:gen, number:pl, function:[noun_cplt]]).





% PERSONAL PRONOUNS THIRD PERSON NON-REFLEXIVE
%

lex(is, prpers, [pos:prpers, txt:is, lex:prpersnommascsing,gender:masc,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(ea, prpers, [pos:prpers, txt:ea, lex:prpersnomfemsing,gender:fem,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(id, prpers, [pos:prpers, txt:id, lex:prpersnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(id, prpers, [pos:prpers, txt:id, lex:prpersnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[subject]]).
lex(id, prpers, [pos:prpers, txt:id, lex:prpersnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[object]]).


% acc  pros must also bear the 'subject' function on account of their use as subjects in nonfinite clauses :
                     %  puto eum epistulam scripsisse
lex(eum, prpers, [pos:prpers, txt:eum, lex:prpersaccmascsing,gender:masc,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(eam, prpers, [pos:prpers, txt:eam, lex:prpersaccfemsing,gender:fem,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(eius, prpers, [pos:prpers, txt:eius, lex:prpersgen3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(ei, prpers, [pos:prpers, txt:ei, lex:prpersdat3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
					
% lex(eo, prpers, [pos:prpers, txt:eo, lex:prpersablmascneutersing,gender:or([masc,neuter]),person:3,sem:_,
  %                  case:abl, number:sing, function:[prep_cplt]]).
  % qui sim ex eo quem ad te misi cognosces : quem enables the parser to project masc as gender of eo
  % if we use an OR-structure the projection succeeds but does not discriminate between the two genders
  % this is valid across the board : the or-structures save place and time but the parse featuring them carries less information
  
lex(eo, prpers, [pos:prpers, txt:eo, lex:prpersablmascneutersing,gender:masc,person:3,sem:_,
					                    case:abl, number:sing, function:[prep_cplt]]).	
lex(eo, prpers, [pos:prpers, txt:eo, lex:prpersablmascneutersing,gender:neuter,person:3,sem:_,
										                    case:abl, number:sing, function:[prep_cplt]]).														
lex(ea, prpers, [pos:prpers, txt:ea, lex:prpersablfemsing,gender:fem,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).

% PLURAL
%

lex(ii, prpers, [pos:prpers, txt:ii, lex:prpersnommascpl,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ei, prpers, [pos:prpers, txt:ei, lex:prpersnommascpl,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(eae, prpers, [pos:prpers, txt:eae, lex:prpersnomfempl,gender:fem,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ea, prpers, [pos:prpers, txt:ea, lex:prpersnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ea, prpers, [pos:prpers, txt:ea, lex:prpersnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[subject]]).
lex(ea, prpers, [pos:prpers, txt:ea, lex:prpersnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[object]]).
lex(eos, prpers, [pos:prpers, txt:eos, lex:prpersaccmascpl,gender:masc,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(eas, prpers, [pos:prpers, txt:eas, lex:prpersaccfempl,gender:fem,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(eorum, prpers, [pos:prpers, txt:eorum, lex:prpersgenmascpl,gender:masc,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).

lex(earum, prpers, [pos:prpers, txt:earum, lex:prpersgenfempl,gender:fem,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).

lex(eis, prpers, [pos:prpers, txt:eis, lex:prpersdatabl3gpl,gender:masc,person:3,sem:_,
                    case:dat, number:pl, function:[i_object, prep_cplt]]).
lex(iis, prpers, [pos:prpers, txt:iis, lex:prpersdatabl3gpl,gender:masc,person:3,sem:_,
                    case:dat, number:pl, function:[i_object, prep_cplt]]).

lex(eis, prpers, [pos:prpers, txt:eis, lex:prpersdatabl3gpl,gender:masc,person:3,sem:_,
                    case:abl, number:pl, function:[i_object, prep_cplt]]).
lex(iis, prpers, [pos:prpers, txt:iis, lex:prpersdatabl3gpl,gender:masc,person:3,sem:_,
                    case:abl, number:pl, function:[i_object, prep_cplt]]).

lex(eis, prpers, [pos:prpers, txt:eis, lex:prpersdatabl3gpl,gender:fem,person:3,sem:_,
                    case:dat, number:pl, function:[i_object, prep_cplt]]).
lex(iis, prpers, [pos:prpers, txt:iis, lex:prpersdatabl3gpl,gender:fem,person:3,sem:_,
                    case:dat, number:pl, function:[i_object, prep_cplt]]).

lex(eis, prpers, [pos:prpers, txt:eis, lex:prpersdatabl3gpl,gender:fem,person:3,sem:_,
                    case:abl, number:pl, function:[i_object, prep_cplt]]).
lex(iis, prpers, [pos:prpers, txt:iis, lex:prpersdatabl3gpl,gender:fem,person:3,sem:_,
                    case:abl, number:pl, function:[i_object, prep_cplt]]).

lex(eis, prpers, [pos:prpers, txt:eis, lex:prpersdatabl3gpl,gender:neuter,person:3,sem:_,
                    case:dat, number:pl, function:[i_object, prep_cplt]]).
lex(iis, prpers, [pos:prpers, txt:iis, lex:prpersdatabl3gpl,gender:neuter,person:3,sem:_,
                    case:dat, number:pl, function:[i_object, prep_cplt]]).

lex(eis, prpers, [pos:prpers, txt:eis, lex:prpersdatabl3gpl,gender:neuter,person:3,sem:_,
                    case:abl, number:pl, function:[i_object, prep_cplt]]).
lex(iis, prpers, [pos:prpers, txt:iis, lex:prpersdatabl3gpl,gender:neuter,person:3,sem:_,
                    case:abl, number:pl, function:[i_object, prep_cplt]]).



% ADJ IS/EA/ID
%

lex(is, adj, [pos:adj, txt:is, lex:is,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(ea, adj, [pos:adj, txt:ea, lex:is,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(id, adj, [pos:adj, txt:id, lex:is,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(id, adj, [pos:adj, txt:id, lex:is,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(eum, adj, [pos:adj, txt:eum, lex:is,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(eam, adj, [pos:adj, txt:eam, lex:is,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(eius, adj, [pos:adj, txt:eius, lex:is,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:sing]).
lex(ei, adj, [pos:adj, txt:ei, lex:is,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:sing]).
lex(eo, adj, [pos:adj, txt:eo, lex:is,gender:or([masc,neuter]),type:tool,
                    case:abl, number:sing]).
lex(ea, adj, [pos:adj, txt:ea, lex:is,gender:fem,type:tool,
                    case:abl, number:sing]).

% PLURAL
%

lex(ii, adj, [pos:adj, txt:ii, lex:is,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(ei, adj, [pos:adj, txt:ei, lex:is,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(eae, adj, [pos:adj, txt:eae, lex:is,gender:fem,type:tool,
                    case:nom, number:pl]).
lex(ea, adj, [pos:adj, txt:ea, lex:is,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(ea, adj, [pos:adj, txt:ea, lex:is,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(eos, adj, [pos:adj, txt:eos, lex:is,gender:masc,type:tool,
                    case:acc, number:pl]).
lex(eas, adj, [pos:adj, txt:eas, lex:is,gender:fem,type:tool,
                    case:acc, number:pl]).
lex(eorum, adj, [pos:adj, txt:eorum, lex:is,gender:or([masc,neuter]),type:tool,
                    case:gen, number:pl]).
lex(earum, adj, [pos:adj, txt:earum, lex:is,gender:fem,type:tool,
                    case:gen, number:pl]).
lex(eis, adj, [pos:adj, txt:eis, lex:is,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).
lex(iis, adj, [pos:adj, txt:iis, lex:is,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).
lex(eis, adj, [pos:adj, txt:eis, lex:is,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).
lex(iis, adj, [pos:adj, txt:iis, lex:is,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).





% IDEM EADEM IDEM
%

lex(idem, prpers, [pos:prpers, txt:idem, lex:prpersnommascsing,gender:masc,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(eadem, prpers, [pos:prpers, txt:eadem, lex:prpersnomfemsing,gender:fem,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(idem, prpers, [pos:prpers, txt:idem, lex:prpersnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(idem, prpers, [pos:prpers, txt:idem, lex:prpersnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[subject]]).
lex(idem, prpers, [pos:prpers, txt:idem, lex:prpersnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[object]]).

% acc  pros must also bear the 'subject' function on account of their use as subjects in nonfinite clauses :
                     %  puto eundem epistulam scripsisse
lex(eundem, prpers, [pos:prpers, txt:eundem, lex:prpersaccmascsing,gender:masc,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(eandem, prpers, [pos:prpers, txt:eandem, lex:prpersaccfemsing,gender:fem,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(eiusdem, prpers, [pos:prpers, txt:eiusdem, lex:prpersgen3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(eidem, prpers, [pos:prpers, txt:eidem, lex:prpersdat3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(eodem, prpers, [pos:prpers, txt:eodem, lex:prpersablmascneutersing,gender:or([masc,neuter]),person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(eadem, prpers, [pos:prpers, txt:eadem, lex:prpersablfemsing,gender:fem,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).

% PLURAL
%

lex(iidem, prpers, [pos:prpers, txt:iidem, lex:prpersnommascpl,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(eidem, prpers, [pos:prpers, txt:eidem, lex:prpersnommascpl,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(eaedem, prpers, [pos:prpers, txt:eaedem, lex:prpersnomfempl,gender:fem,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(eadem, prpers, [pos:prpers, txt:eadem, lex:prpersnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(eadem, prpers, [pos:prpers, txt:eadem, lex:prpersnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[subject]]).
lex(eadem, prpers, [pos:prpers, txt:eadem, lex:prpersnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[object]]).

lex(eosdem, prpers, [pos:prpers, txt:eosdem, lex:prpersaccmascpl,gender:masc,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(easdem, prpers, [pos:prpers, txt:easdem, lex:prpersaccfemspl,gender:fem,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(eorundem, prpers, [pos:prpers, txt:eorundem, lex:prpersgenmascneuterpl,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(earundem, prpers, [pos:prpers, txt:earundem, lex:prpersgenfempl,gender:fem,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(eisdem, prpers, [pos:prpers, txt:eisdem, lex:prpersdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(iisdem, prpers, [pos:prpers, txt:iisdem, lex:prpersdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(eisdem, prpers, [pos:prpers, txt:eisdem, lex:prpersdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).
lex(iisdem, prpers, [pos:prpers, txt:iisdem, lex:prpersdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).



% ADJ IDEM EADEM IDEM
%

lex(idem, adj, [pos:adj, txt:idem, lex:idem,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(eadem, adj, [pos:adj, txt:eadem, lex:idem,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(idem, adj, [pos:adj, txt:idem, lex:idem,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(idem, adj, [pos:adj, txt:idem, lex:idem,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(eundem, adj, [pos:adj, txt:eundem, lex:idem,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(eandem, adj, [pos:adj, txt:eandem, lex:idem,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(eiusdem, adj, [pos:adj, txt:eiusdem, lex:idem,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:sing]).
lex(eidem, adj, [pos:adj, txt:eidem, lex:idem,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:sing]).
lex(eodem, adj, [pos:adj, txt:eodem, lex:idem,gender:or([masc,neuter]),type:tool,
                    case:abl, number:sing]).
lex(eadem, adj, [pos:adj, txt:eadem, lex:idem,gender:fem,type:tool,
                    case:abl, number:sing]).

% PLURAL
%

lex(iidem, adj, [pos:adj, txt:iidem, lex:idem,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(eidem, adj, [pos:adj, txt:eidem, lex:idem,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(eaedem, adj, [pos:adj, txt:eaedem, lex:idem,gender:fem,type:tool,
                    case:nom, number:pl]).
lex(eadem, adj, [pos:adj, txt:eadem, lex:idem,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(eadem, adj, [pos:adj, txt:eadem, lex:idem,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(eosdem, adj, [pos:adj, txt:eosdem, lex:idem,gender:masc,type:tool,
                    case:acc, number:pl]).
lex(easdem, adj, [pos:adj, txt:easdem, lex:idem,gender:fem,type:tool,
                    case:acc, number:pl]).
lex(eorundem, adj, [pos:adj, txt:eorundem, lex:idem,gender:or([masc,neuter]),type:tool,
                    case:gen, number:pl]).
lex(earundem, adj, [pos:adj, txt:earundem, lex:idem,gender:fem,type:tool,
                    case:gen, number:pl]).
lex(eisdem, adj, [pos:adj, txt:eisdem, lex:idem,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).
lex(iisdem, adj, [pos:adj, txt:iisdem, lex:idem,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).
lex(eisdem, adj, [pos:adj, txt:eisdem, lex:idem,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).
lex(iisdem, adj, [pos:adj, txt:iisdem, lex:idem,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).







% HIC HAEC HOC
%

lex(hic, prdem, [pos:prdem, txt:hic, lex:prdemnommascsing,gender:masc,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(haec, prdem, [pos:prdem, txt:haec, lex:prdemnomfemsing,gender:fem,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(hoc, prdem, [pos:prdem, txt:hoc, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(hoc, prdem, [pos:prdem, txt:hoc, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[subject]]).
lex(hoc, prdem, [pos:prdem, txt:hoc, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[object]]).


lex(hunc, prdem, [pos:prdem, txt:hunc, lex:prdemaccmascsing,gender:masc,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(hanc, prdem, [pos:prdem, txt:hanc, lex:prdemaccfemsing,gender:fem,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(huius, prdem, [pos:prdem, txt:huius, lex:prdemgen3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(huic, prdem, [pos:prdem, txt:huic, lex:prdemdat3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(hoc, prdem, [pos:prdem, txt:hoc, lex:prdemablmascneutersing,gender:or([masc,neuter]),person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(hac, prdem, [pos:prdem, txt:hac, lex:prdemablfemsing,gender:fem,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).

% PLURAL
%

lex(hi, prdem, [pos:prdem, txt:hi, lex:prdemnommascpl,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(hae, prdem, [pos:prdem, txt:hae, lex:prdemnomfempl,gender:fem,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(haec, prdem, [pos:prdem, txt:haec, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(haec, prdem, [pos:prdem, txt:haec, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[subject]]).
lex(haec, prdem, [pos:prdem, txt:haec, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[object]]).
lex(hos, prdem, [pos:prdem, txt:hos, lex:prdemaccmascpl,gender:masc,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(has, prdem, [pos:prdem, txt:has, lex:prdemaccfemspl,gender:fem,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(horum, prdem, [pos:prdem, txt:horum, lex:prdemgenmascneuterpl,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(harum, prdem, [pos:prdem, txt:harum, lex:prdemgenfempl,gender:fem,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(his, prdem, [pos:prdem, txt:his, lex:prdemdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(his, prdem, [pos:prdem, txt:his, lex:prdemdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).



% ADJ hic haec hoc
%

lex(hic, adj, [pos:adj, txt:hic, lex:hic,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(haec, adj, [pos:adj, txt:haec, lex:hic,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(hoc, adj, [pos:adj, txt:hoc, lex:hic,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(hoc, adj, [pos:adj, txt:hoc, lex:hic,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(hunc, adj, [pos:adj, txt:hunc, lex:hic,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(hanc, adj, [pos:adj, txt:hanc, lex:hic,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(huius, adj, [pos:adj, txt:huius, lex:hic,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:sing]).
lex(huic, adj, [pos:adj, txt:huic, lex:hic,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:sing]).
lex(hoc, adj, [pos:adj, txt:hoc, lex:hic,gender:or([masc,neuter]),type:tool,
                    case:abl, number:sing]).
lex(hac, adj, [pos:adj, txt:hac, lex:hic,gender:fem,type:tool,
                    case:abl, number:sing]).

% PLURAL
%

lex(hi, adj, [pos:adj, txt:hi, lex:hic,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(hae, adj, [pos:adj, txt:hae, lex:hic,gender:fem,type:tool,
                    case:nom, number:pl]).
lex(haec, adj, [pos:adj, txt:haec, lex:hic,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(haec, adj, [pos:adj, txt:haec, lex:hic,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(hos, adj, [pos:adj, txt:hos, lex:hic,gender:masc,type:tool,
                    case:acc, number:pl]).
lex(has, adj, [pos:adj, txt:has, lex:hic,gender:fem,type:tool,
                    case:acc, number:pl]).
lex(horum, adj, [pos:adj, txt:horum, lex:hic,gender:or([masc,neuter]),type:tool,
                    case:gen, number:pl]).
lex(harum, adj, [pos:adj, txt:harum, lex:hic,gender:fem,type:tool,
                    case:gen, number:pl]).
lex(his, adj, [pos:adj, txt:his, lex:hic,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).

lex(his, adj, [pos:adj, txt:his, lex:hic,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).





% ISTE ISTA ISTUD
%

lex(iste, prdem, [pos:prdem, txt:iste, lex:prdemnommascsing,gender:masc,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(ista, prdem, [pos:prdem, txt:ista, lex:prdemnomfemsing,gender:fem,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(istud, prdem, [pos:prdem, txt:istud, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(istud, prdem, [pos:prdem, txt:istud, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[subject]]).
lex(istud, prdem, [pos:prdem, txt:istud, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[object]]).

lex(istum, prdem, [pos:prdem, txt:istum, lex:prdemaccmascsing,gender:masc,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(istam, prdem, [pos:prdem, txt:istam, lex:prdemaccfemsing,gender:fem,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(istius, prdem, [pos:prdem, txt:istius, lex:prdemgen3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(isti, prdem, [pos:prdem, txt:isti, lex:prdemdat3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(isto, prdem, [pos:prdem, txt:isto, lex:prdemablmascneutersing,gender:or([masc,neuter]),person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(ista, prdem, [pos:prdem, txt:ista, lex:prdemablfemsing,gender:fem,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).

% PLURAL
%

lex(isti, prdem, [pos:prdem, txt:isti, lex:prdemnommascpl,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(istae, prdem, [pos:prdem, txt:istae, lex:prdemnomfempl,gender:fem,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ista, prdem, [pos:prdem, txt:ista, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ista, prdem, [pos:prdem, txt:ista, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[subject]]).
lex(ista, prdem, [pos:prdem, txt:ista, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[object]]).
lex(istos, prdem, [pos:prdem, txt:istos, lex:prdemaccmascpl,gender:masc,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(istas, prdem, [pos:prdem, txt:istas, lex:prdemaccfemspl,gender:fem,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(istorum, prdem, [pos:prdem, txt:istorum, lex:prdemgenmascneuterpl,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(istarum, prdem, [pos:prdem, txt:istarum, lex:prdemgenfempl,gender:fem,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(istis, prdem, [pos:prdem, txt:istis, lex:prdemdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(istis, prdem, [pos:prdem, txt:istis, lex:prdemdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).



% ADJ iste ista istud
%

lex(iste, adj, [pos:adj, txt:iste, lex:iste,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(ista, adj, [pos:adj, txt:ista, lex:iste,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(istud, adj, [pos:adj, txt:istud, lex:iste,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(istud, adj, [pos:adj, txt:istud, lex:iste,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(istum, adj, [pos:adj, txt:istum, lex:iste,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(istam, adj, [pos:adj, txt:istam, lex:iste,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(istius, adj, [pos:adj, txt:istius, lex:iste,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:sing]).
lex(isti, adj, [pos:adj, txt:isti, lex:iste,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:sing]).
lex(isto, adj, [pos:adj, txt:isto, lex:iste,gender:or([masc,neuter]),type:tool,
                    case:abl, number:sing]).
lex(ista, adj, [pos:adj, txt:ista, lex:iste,gender:fem,type:tool,
                    case:abl, number:sing]).

% PLURAL
%

lex(isti, adj, [pos:adj, txt:isti, lex:iste,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(istae, adj, [pos:adj, txt:istae, lex:iste,gender:fem,type:tool,
                    case:nom, number:pl]).
lex(ista, adj, [pos:adj, txt:ista, lex:iste,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(ista, adj, [pos:adj, txt:ista, lex:iste,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(istos, adj, [pos:adj, txt:istos, lex:iste,gender:masc,type:tool,
                    case:acc, number:pl]).
lex(istas, adj, [pos:adj, txt:istas, lex:iste,gender:fem,type:tool,
                    case:acc, number:pl]).
lex(istorum, adj, [pos:adj, txt:istorum, lex:iste,gender:or([masc,neuter]),type:tool,
                    case:gen, number:pl]).
lex(istarum, adj, [pos:adj, txt:istarum, lex:iste,gender:fem,type:tool,
                    case:gen, number:pl]).
lex(istis, adj, [pos:adj, txt:istis, lex:iste,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).
lex(istis, adj, [pos:adj, txt:istis, lex:iste,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).







% ILLE ILLA ILLUD
%

lex(ille, prdem, [pos:prdem, txt:ille, lex:prdemnommascsing,gender:masc,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(illa, prdem, [pos:prdem, txt:illa, lex:prdemnomfemsing,gender:fem,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(illud, prdem, [pos:prdem, txt:illud, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(illud, prdem, [pos:prdem, txt:illud, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[subject]]).
lex(illud, prdem, [pos:prdem, txt:illud, lex:prdemnomaccneutersing,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[object]]).
lex(illum, prdem, [pos:prdem, txt:illum, lex:prdemaccmascsing,gender:masc,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(illam, prdem, [pos:prdem, txt:illam, lex:prdemaccfemsing,gender:fem,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(illius, prdem, [pos:prdem, txt:illius, lex:prdemgen3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(illi, prdem, [pos:prdem, txt:illi, lex:prdemdat3gsing,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(illo, prdem, [pos:prdem, txt:illo, lex:prdemablmascneutersing,gender:or([masc,neuter]),person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(illa, prdem, [pos:prdem, txt:illa, lex:prdemablfemsing,gender:fem,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).

% PLURAL
%

lex(illi, prdem, [pos:prdem, txt:illi, lex:prdemnommascpl,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(illae, prdem, [pos:prdem, txt:illae, lex:prdemnomfempl,gender:fem,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(illa, prdem, [pos:prdem, txt:illa, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(illa, prdem, [pos:prdem, txt:illa, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[subject]]).
lex(illa, prdem, [pos:prdem, txt:illa, lex:prdemnomaccneuterpl,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[object]]).
lex(illos, prdem, [pos:prdem, txt:illos, lex:prdemaccmascpl,gender:masc,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(illas, prdem, [pos:prdem, txt:illas, lex:prdemaccfemspl,gender:fem,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(illorum, prdem, [pos:prdem, txt:illorum, lex:prdemgenmascneuterpl,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(illarum, prdem, [pos:prdem, txt:illarum, lex:prdemgenfempl,gender:fem,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(illis, prdem, [pos:prdem, txt:illis, lex:prdemdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(illis, prdem, [pos:prdem, txt:illis, lex:prdemdatabl3gpl,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).



% ADJ ille illa illud
%

lex(ille, adj, [pos:adj, txt:ille, lex:ille,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(illa, adj, [pos:adj, txt:illa, lex:ille,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(illud, adj, [pos:adj, txt:illud, lex:ille,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(illud, adj, [pos:adj, txt:illud, lex:ille,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(illum, adj, [pos:adj, txt:illum, lex:ille,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(illam, adj, [pos:adj, txt:illam, lex:ille,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(illius, adj, [pos:adj, txt:illius, lex:ille,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:sing]).
lex(illi, adj, [pos:adj, txt:illi, lex:ille,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:sing]).
lex(illo, adj, [pos:adj, txt:illo, lex:ille,gender:or([masc,neuter]),type:tool,
                    case:abl, number:sing]).
lex(illa, adj, [pos:adj, txt:illa, lex:ille,gender:fem,type:tool,
                    case:abl, number:sing]).

% PLURAL
%

lex(illi, adj, [pos:adj, txt:illi, lex:ille,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(illae, adj, [pos:adj, txt:illae, lex:ille,gender:fem,type:tool,
                    case:nom, number:pl]).
lex(illa, adj, [pos:adj, txt:illa, lex:ille,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(illa, adj, [pos:adj, txt:illa, lex:ille,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(illos, adj, [pos:adj, txt:illos, lex:ille,gender:masc,type:tool,
                    case:acc, number:pl]).
lex(illas, adj, [pos:adj, txt:illas, lex:ille,gender:fem,type:tool,
                    case:acc, number:pl]).
lex(illorum, adj, [pos:adj, txt:illorum, lex:ille,gender:or([masc,neuter]),type:tool,
                    case:gen, number:pl]).
lex(illarum, adj, [pos:adj, txt:illarum, lex:ille,gender:fem,type:tool,
                    case:gen, number:pl]).
lex(illis, adj, [pos:adj, txt:illis, lex:ille,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).
lex(illis, adj, [pos:adj, txt:illis, lex:ille,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).






% IPSE IPSA IPSUM
%

lex(ipse, prdem, [pos:prdem, txt:ipse, lex:pr_ipse,gender:masc,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(ipsa, prdem, [pos:prdem, txt:ipsa, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(ipsum, prdem, [pos:prdem, txt:ipsum, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(ipsum, prdem, [pos:prdem, txt:ipsum, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[subject]]).
lex(ipsum, prdem, [pos:prdem, txt:ipsum, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[object]]).
lex(ipsum, prdem, [pos:prdem, txt:ipsum, lex:pr_ipse,gender:masc,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(ipsam, prdem, [pos:prdem, txt:ipsam, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(ipsius, prdem, [pos:prdem, txt:ipsius, lex:pr_ipse,gender:masc,person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(ipsius, prdem, [pos:prdem, txt:ipsius, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(ipsius, prdem, [pos:prdem, txt:ipsius, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(ipsi, prdem, [pos:prdem, txt:ipsi, lex:pr_ipse,gender:masc,person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(ipsi, prdem, [pos:prdem, txt:ipsi, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(ipsi, prdem, [pos:prdem, txt:ipsi, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(ipso, prdem, [pos:prdem, txt:ipso, lex:pr_ipse,gender:masc,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(ipso, prdem, [pos:prdem, txt:ipso, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(ipsa, prdem, [pos:prdem, txt:ipsa, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).

% PLURAL
%

lex(ipsi, prdem, [pos:prdem, txt:ipsi, lex:pr_ipse,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ipsae, prdem, [pos:prdem, txt:ipsae, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ipsa, prdem, [pos:prdem, txt:ipsa, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(ipsa, prdem, [pos:prdem, txt:ipsa, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[subject]]).
lex(ipsa, prdem, [pos:prdem, txt:ipsa, lex:pr_ipse,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[object]]).


lex(ipsos, prdem, [pos:prdem, txt:ipsos, lex:pr_ipse,gender:masc,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(ipsas, prdem, [pos:prdem, txt:ipsas, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(ipsorum, prdem, [pos:prdem, txt:ipsorum, lex:pr_ipse,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(ipsarum, prdem, [pos:prdem, txt:ipsarum, lex:pr_ipse,gender:fem,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).

lex(ipsis, prdem, [pos:prdem, txt:ipsis, lex:pr_ipse,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(ipsis, prdem, [pos:prdem, txt:ipsis, lex:pr_ipse,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).



% ADJ ipse ipsa ipsum
%

lex(ipse, adj, [pos:adj, txt:ipse, lex:ipse,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(ipsa, adj, [pos:adj, txt:ipsa, lex:ipse,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(ipsum, adj, [pos:adj, txt:ipsum, lex:ipse,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(ipsum, adj, [pos:adj, txt:ipsum, lex:ipse,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(ipsum, adj, [pos:adj, txt:ipsum, lex:ipse,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(ipsam, adj, [pos:adj, txt:ipsam, lex:ipse,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(ipsius, adj, [pos:adj, txt:ipsius, lex:ipse,gender:masc,type:tool,
                    case:gen, number:sing]).
lex(ipsius, adj, [pos:adj, txt:ipsius, lex:ipse,gender:fem,type:tool,
                    case:gen, number:sing]).
lex(ipsius, adj, [pos:adj, txt:ipsius, lex:ipse,gender:neuter,type:tool,
                    case:gen, number:sing]).
lex(ipsi, adj, [pos:adj, txt:ipsi, lex:ipse,gender:masc,type:tool,
                    case:dat, number:sing]).
lex(ipsi, adj, [pos:adj, txt:ipsi, lex:ipse,gender:fem,type:tool,
                    case:dat, number:sing]).
lex(ipsi, adj, [pos:adj, txt:ipsi, lex:ipse,gender:neuter,type:tool,
                    case:dat, number:sing]).
lex(ipso, adj, [pos:adj, txt:ipso, lex:ipse,gender:masc,type:tool,
                    case:abl, number:sing]).
lex(ipso, adj, [pos:adj, txt:ipso, lex:ipse,gender:neuter,type:tool,
                    case:abl, number:sing]).
lex(ipsa, adj, [pos:adj, txt:ipsa, lex:ipse,gender:fem,type:tool,
                    case:abl, number:sing]).

% PLURAL
%

lex(ipsi, adj, [pos:adj, txt:ipsi, lex:ipse,gender:masc,type:tool,
                    case:nom, number:pl]).
lex(ipsae, adj, [pos:adj, txt:ipsae, lex:ipse,gender:fem,type:tool,
                    case:nom, number:pl]).
lex(ipsa, adj, [pos:adj, txt:ipsa, lex:ipse,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(ipsa, adj, [pos:adj, txt:ipsa, lex:ipse,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(ipsos, adj, [pos:adj, txt:ipsos, lex:ipse,gender:masc,type:tool,
                    case:acc, number:pl]).
lex(ipsas, adj, [pos:adj, txt:ipsas, lex:ipse,gender:fem,type:tool,
                    case:acc, number:pl]).
lex(ipsorum, adj, [pos:adj, txt:ipsorum, lex:ipse,gender:masc,type:tool,
                    case:gen, number:pl]).
lex(ipsorum, adj, [pos:adj, txt:ipsorum, lex:ipse,gender:neuter,type:tool,
                    case:gen, number:pl]).
lex(ipsarum, adj, [pos:adj, txt:ipsarum, lex:ipse,gender:fem,type:tool,
                    case:gen, number:pl]).
lex(ipsis, adj, [pos:adj, txt:ipsis, lex:ipse,gender:masc,type:tool,
                    case:dat, number:pl]).
lex(ipsis, adj, [pos:adj, txt:ipsis, lex:ipse,gender:fem,type:tool,
                    case:dat, number:pl]).
lex(ipsis, adj, [pos:adj, txt:ipsis, lex:ipse,gender:neuter,type:tool,
                    case:dat, number:pl]).
lex(ipsis, adj, [pos:adj, txt:ipsis, lex:ipse,gender:masc,type:tool,
                    case:abl, number:pl]).
lex(ipsis, adj, [pos:adj, txt:ipsis, lex:ipse,gender:fem,type:tool,
                    case:abl, number:pl]).
lex(ipsis, adj, [pos:adj, txt:ipsis, lex:ipse,gender:neuter,type:tool,
                    case:abl, number:pl]).


% UTER

lex(uter, adj, [pos:adj, txt:uter, lex:uter,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(utra, adj, [pos:adj, txt:utra, lex:uter,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(utrum, adj, [pos:adj, txt:utrum, lex:uter,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(utrum, adj, [pos:adj, txt:utrum, lex:uter,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(utrum, adj, [pos:adj, txt:utrum, lex:uter,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(utram, adj, [pos:adj, txt:utram, lex:uter,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(utrius, adj, [pos:adj, txt:utrius, lex:uter,gender:masc,type:tool,
                    case:gen, number:sing]).
lex(utrius, adj, [pos:adj, txt:utrius, lex:uter,gender:fem,type:tool,
                    case:gen, number:sing]).
lex(utrius, adj, [pos:adj, txt:utrius, lex:uter,gender:neuter,type:tool,
                    case:gen, number:sing]).
lex(utri, adj, [pos:adj, txt:utri, lex:uter,gender:masc,type:tool,
                    case:dat, number:sing]).
lex(utri, adj, [pos:adj, txt:utri, lex:uter,gender:fem,type:tool,
                    case:dat, number:sing]).
lex(utri, adj, [pos:adj, txt:utri, lex:uter,gender:neuter,type:tool,
                    case:dat, number:sing]).
lex(utro, adj, [pos:adj, txt:utro, lex:uter,gender:masc,type:tool,
                    case:abl, number:sing]).
lex(utro, adj, [pos:adj, txt:utro, lex:uter,gender:neuter,type:tool,
                    case:abl, number:sing]).
lex(utra, adj, [pos:adj, txt:utra, lex:uter,gender:fem,type:tool,
                    case:abl, number:sing]).


% UTERQUE

lex(uterque, adj, [pos:adj, txt:uterque, lex:uterque,gender:masc,type:tool,
                    case:nom, number:sing]).
lex(utraque, adj, [pos:adj, txt:utraque, lex:uterque,gender:fem,type:tool,
                    case:nom, number:sing]).
lex(utrumque, adj, [pos:adj, txt:utrumque, lex:uterque,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(utrumque, adj, [pos:adj, txt:utrumque, lex:uterque,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(utrumque, adj, [pos:adj, txt:utrumque, lex:uterque,gender:masc,type:tool,
                    case:acc, number:sing]).
lex(utramque, adj, [pos:adj, txt:utramque, lex:uterque,gender:fem,type:tool,
                    case:acc, number:sing]).
lex(utriusque, adj, [pos:adj, txt:utriusque, lex:uterque,gender:masc,type:tool,
                    case:gen, number:sing]).
lex(utriusque, adj, [pos:adj, txt:utriusque, lex:uterque,gender:fem,type:tool,
                    case:gen, number:sing]).
lex(utriusque, adj, [pos:adj, txt:utriusque, lex:uterque,gender:neuter,type:tool,
                    case:gen, number:sing]).
lex(utrique, adj, [pos:adj, txt:utrique, lex:uterque,gender:masc,type:tool,
                    case:dat, number:sing]).
lex(utrique, adj, [pos:adj, txt:utrique, lex:uterque,gender:fem,type:tool,
                    case:dat, number:sing]).
lex(utrique, adj, [pos:adj, txt:utrique, lex:uterque,gender:neuter,type:tool,
                    case:dat, number:sing]).
lex(utroque, adj, [pos:adj, txt:utroque, lex:uterque,gender:masc,type:tool,
                    case:abl, number:sing]).
lex(utroque, adj, [pos:adj, txt:utroque, lex:uterque,gender:neuter,type:tool,
                    case:abl, number:sing]).
lex(utraque, adj, [pos:adj, txt:utraque, lex:uterque,gender:fem,type:tool,
                    case:abl, number:sing]).

% ALIUS ALIA ALIUD
%

lex(alius, prindef, [pos:prindef, txt:alius, lex:alius,gender:masc,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(alia, prindef, [pos:prindef, txt:alia, lex:alius,gender:fem,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(aliud, prindef, [pos:prindef, txt:aliud, lex:alius,gender:neuter,person:3,sem:_,
                    case:nom, number:sing, function:[subject]]).
lex(aliud, prindef, [pos:prindef, txt:aliud, lex:alius,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[subject]]).
lex(aliud, prindef, [pos:prindef, txt:aliud, lex:alius,gender:neuter,person:3,sem:_,
                    case:acc, number:sing, function:[object]]).

lex(alium, prindef, [pos:prindef, txt:alium, lex:alius,gender:masc,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(aliam, prindef, [pos:prindef, txt:aliam, lex:alius,gender:fem,person:3,sem:_,
                    case:acc, number:sing, function:[object,prep_cplt,subject]]).
lex(alius, prindef, [pos:prindef, txt:alius, lex:alius,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:gen, number:sing, function:[noun_cplt]]).
lex(alii, prindef, [pos:prindef, txt:alii, lex:alius,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:sing, function:[i_object]]).
lex(alio, prindef, [pos:prindef, txt:alio, lex:alius,gender:or([masc,neuter]),person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).
lex(alia, prindef, [pos:prindef, txt:alia, lex:alius,gender:fem,person:3,sem:_,
                    case:abl, number:sing, function:[prep_cplt]]).

% PLURAL
%

lex(alii, prindef, [pos:prindef, txt:alii, lex:alius,gender:masc,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(aliae, prindef, [pos:prindef, txt:aliae, lex:alius,gender:fem,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(alia, prindef, [pos:prindef, txt:alia, lex:alius,gender:neuter,person:3,sem:_,
                    case:nom, number:pl, function:[subject]]).
lex(alia, prindef, [pos:prindef, txt:alia, lex:alius,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[subject]]).
lex(alia, prindef, [pos:prindef, txt:alia, lex:alius,gender:neuter,person:3,sem:_,
                    case:acc, number:pl, function:[object]]).


lex(alios, prindef, [pos:prindef, txt:alios, lex:alius,gender:masc,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(alias, prindef, [pos:prindef, txt:alias, lex:alius,gender:fem,person:3,sem:_,
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(aliorum, prindef, [pos:prindef, txt:aliorum, lex:alius,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(aliarum, prindef, [pos:prindef, txt:aliarum, lex:alius,gender:fem,person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(aliis, prindef, [pos:prindef, txt:aliis, lex:alius,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).

lex(aliis, prindef, [pos:prindef, txt:aliis, lex:alius,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).

% PLERIQUE

lex(plerique, prindef, [pos:prindef, txt:plerique, lex:plerique,gender:masc,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(pleraeque, prindef, [pos:prindef, txt:pleraeque, lex:plerique,gender:fem,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(pleraque, prindef, [pos:prindef, txt:pleraque, lex:plerique,gender:neuter,person:3,sem:[thing],
                    case:nom, number:pl, function:[subject]]).
lex(pleraque, prindef, [pos:prindef, txt:pleraque, lex:plerique,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[subject]]).
lex(pleraque, prindef, [pos:prindef, txt:pleraque, lex:plerique,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[object]]).

lex(plerosque, prindef, [pos:prindef, txt:plerosque, lex:plerique,gender:masc,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(plerasque, prindef, [pos:prindef, txt:plerasque, lex:plerique,gender:fem,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(plerorumque, prindef, [pos:prindef, txt:plerorumque, lex:plerique,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(plerarumque, prindef, [pos:prindef, txt:plerarumque, lex:plerique,gender:fem,person:3,sem:[hum],
                    case:gen, number:pl, function:[noun_cplt]]).
lex(plerisque, prindef, [pos:prindef, txt:plerique, lex:plerique,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(plerisque, prindef, [pos:prindef, txt:plerique, lex:plerique,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).

% MULTI

lex(multi, prindef, [pos:prindef, txt:multi, lex:multi,gender:masc,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(multae, prindef, [pos:prindef, txt:multae, lex:multi,gender:fem,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(multa, prindef, [pos:prindef, txt:multa, lex:multi,gender:neuter,person:3,sem:[thing],
                    case:nom, number:pl, function:[subject]]).
lex(multa, prindef, [pos:prindef, txt:multa, lex:multi,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[subject]]).
lex(multa, prindef, [pos:prindef, txt:multa, lex:multi,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[object]]).

lex(multos, prindef, [pos:prindef, txt:multos, lex:multi,gender:masc,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(multas, prindef, [pos:prindef, txt:multas, lex:multi,gender:fem,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(multorum, prindef, [pos:prindef, txt:multorum, lex:multi,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(multarum, prindef, [pos:prindef, txt:multarum, lex:multi,gender:fem,person:3,sem:[hum],
                    case:gen, number:pl, function:[noun_cplt]]).
lex(multis, prindef, [pos:prindef, txt:multis, lex:multi,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(multis, prindef, [pos:prindef, txt:multis, lex:multi,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).





% NONNULLI

lex(nonnulli, prindef, [pos:prindef, txt:nonnulli, lex:nonnulli,gender:masc,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(nonnullae, prindef, [pos:prindef, txt:nonnullae, lex:nonnulli,gender:fem,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(nonnulla, prindef, [pos:prindef, txt:nonnulla, lex:nonnulli,gender:neuter,person:3,sem:[thing],
                    case:nom, number:pl, function:[subject]]).
lex(nonnulla, prindef, [pos:prindef, txt:nonnulla, lex:nonnulli,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[subject]]).
lex(nonnulla, prindef, [pos:prindef, txt:nonnulla, lex:nonnulli,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[object]]).

lex(nonnullos, prindef, [pos:prindef, txt:nonnullos, lex:nonnulli,gender:masc,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(nonnullas, prindef, [pos:prindef, txt:nonnullas, lex:nonnulli,gender:fem,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
/*
 lex(nonnullorum, prindef, [pos:prindef, txt:nonnullorum, lex:nonnulli,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(nonnullarum, prindef, [pos:prindef, txt:nonnullarum, lex:nonnulli,gender:fem,person:3,sem:[hum],
                    case:gen, number:pl, function:[noun_cplt]]).
*/ 

lex(nonnullis, prindef, [pos:prindef, txt:nonnullis, lex:nonnulli,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(nonnullis, prindef, [pos:prindef, txt:nonnullis, lex:nonnulli,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).




% PAUCI

lex(pauci, prindef, [pos:prindef, txt:pauci, lex:pauci,gender:masc,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(paucae, prindef, [pos:prindef, txt:paucae, lex:pauci,gender:fem,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(pauca, prindef, [pos:prindef, txt:pauca, lex:pauci,gender:neuter,person:3,sem:[thing],
                    case:nom, number:pl, function:[subject]]).
lex(pauca, prindef, [pos:prindef, txt:pauca, lex:pauci,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[subject]]).

lex(pauca, prindef, [pos:prindef, txt:pauca, lex:pauci,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[object]]).


lex(paucos, prindef, [pos:prindef, txt:paucos, lex:pauci,gender:masc,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(paucas, prindef, [pos:prindef, txt:paucas, lex:pauci,gender:fem,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(paucorum, prindef, [pos:prindef, txt:paucorum, lex:pauci,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(paucarum, prindef, [pos:prindef, txt:paucarum, lex:pauci,gender:fem,person:3,sem:[hum],
                    case:gen, number:pl, function:[noun_cplt]]).
lex(paucis, prindef, [pos:prindef, txt:paucis, lex:pauci,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(paucis, prindef, [pos:prindef, txt:paucis, lex:pauci,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).

% PLURIMI

lex(plurimi, prindef, [pos:prindef, txt:plurimi, lex:plurimi,gender:masc,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(plurimae, prindef, [pos:prindef, txt:plurimae, lex:plurimi,gender:fem,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(plurima, prindef, [pos:prindef, txt:plurima, lex:plurimi,gender:neuter,person:3,sem:[thing],
                    case:nom, number:pl, function:[subject]]).
lex(plurima, prindef, [pos:prindef, txt:plurima, lex:plurimi,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[subject]]).
lex(plurima, prindef, [pos:prindef, txt:plurima, lex:plurimi,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[object]]).




lex(plurimos, prindef, [pos:prindef, txt:plurimos, lex:plurimi,gender:masc,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(plurimas, prindef, [pos:prindef, txt:plurimas, lex:plurimi,gender:fem,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(plurimorum, prindef, [pos:prindef, txt:plurimorum, lex:plurimi,gender:or([masc,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).
lex(plurimarum, prindef, [pos:prindef, txt:plurimarum, lex:plurimi,gender:fem,person:3,sem:[hum],
                    case:gen, number:pl, function:[noun_cplt]]).
lex(plurimis, prindef, [pos:prindef, txt:plurimis, lex:plurimi,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(plurimis, prindef, [pos:prindef, txt:plurimis, lex:plurimi,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).



% PLURES

lex(plures, prindef, [pos:prindef, txt:plures, lex:plures,gender:masc,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).
lex(plures, prindef, [pos:prindef, txt:plures, lex:plures,gender:fem,person:3,sem:[hum],
                    case:nom, number:pl, function:[subject]]).

lex(plures, prindef, [pos:prindef, txt:plures, lex:plures,gender:masc,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).
lex(plures, prindef, [pos:prindef, txt:plures, lex:plures,gender:fem,person:3,sem:[hum],
                    case:acc, number:pl, function:[object,prep_cplt,subject]]).

lex(pluria, prindef, [pos:prindef, txt:pluria, lex:plures,gender:neuter,person:3,sem:[thing],
                    case:nom, number:pl, function:[subject]]).
lex(pluria, prindef, [pos:prindef, txt:pluria, lex:plures,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[subject]]).
lex(pluria, prindef, [pos:prindef, txt:pluria, lex:plures,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[object]]).

lex(plura, prindef, [pos:prindef, txt:plura, lex:plures,gender:neuter,person:3,sem:[thing],
                    case:nom, number:pl, function:[subject]]).
lex(plura, prindef, [pos:prindef, txt:plura, lex:plures,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[subject]]).
lex(plura, prindef, [pos:prindef, txt:plura, lex:plures,gender:neuter,person:3,sem:[thing],
                    case:acc, number:pl, function:[object]]).




lex(plurium, prindef, [pos:prindef, txt:plurium, lex:plures,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:gen, number:pl, function:[noun_cplt]]).


lex(pluribus, prindef, [pos:prindef, txt:pluribus, lex:plures,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:dat, number:pl, function:[i_object]]).
lex(pluribus, prindef, [pos:prindef, txt:pluribus, lex:plures,gender:or([masc,fem,neuter]),person:3,sem:_,
                    case:abl, number:pl, function:[prep_cplt]]).



% ADJ aliud
%

lex(aliud, adj, [pos:adj, txt:aliud, lex:alius,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(aliud, adj, [pos:adj, txt:aliud, lex:alius,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(alius, adj, [pos:adj, txt:alius, lex:alius,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:sing]).





% OMNIS
%

lex(omnis, adj, [pos:adj, txt:omnis, lex:omnis,gender:or([masc,fem]),type:tool,
                    case:nom, number:sing]).
lex(omne, adj, [pos:adj, txt:omne, lex:omnis,gender:neuter,type:tool,
                    case:nom, number:sing]).
lex(omne, adj, [pos:adj, txt:omne, lex:omnis,gender:neuter,type:tool,
                    case:acc, number:sing]).
lex(omnem, adj, [pos:adj, txt:omnem, lex:omnis,gender:or([masc,fem]),type:tool,
                    case:acc, number:sing]).
lex(omnis, adj, [pos:adj, txt:omnis, lex:omnis,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:sing]).
lex(omnis, adj, [pos:adj, txt:omnis, lex:omnis,gender:or([masc,fem]),type:tool,
                    case:acc, number:pl]).
lex(omni, adj, [pos:adj, txt:omni, lex:omnis,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:sing]).
lex(omni, adj, [pos:adj, txt:omni, lex:omnis,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:sing]).



lex(omnes, adj, [pos:adj, txt:omnes, lex:omnis,gender:or([masc,fem]),type:tool,
                    case:nom, number:pl]).
lex(omnes, adj, [pos:adj, txt:omnes, lex:omnis,gender:or([masc,fem]),type:tool,
                    case:acc, number:pl]).
lex(omnia, adj, [pos:adj, txt:omnia, lex:omnis,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(omnia, adj, [pos:adj, txt:omnia, lex:omnis,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(omnium, adj, [pos:adj, txt:omnium, lex:omnis,gender:or([masc,fem,neuter]),type:tool,
                    case:gen, number:pl]).
lex(omnibus, adj, [pos:adj, txt:omnibus, lex:omnis,gender:or([masc,fem,neuter]),type:tool,
                    case:dat, number:pl]).
lex(omnibus, adj, [pos:adj, txt:omnibus, lex:omnis,gender:or([masc,fem,neuter]),type:tool,
                    case:abl, number:pl]).

% Pronoun (only in the plural)
%

lex(omnes, prindef, [pos:prindef, txt:omnes, lex:omnis,gender:masc,
                    case:nom, number:pl,person:3,sem:[hum],
                    function:[subject]]).
lex(omnes, prindef, [pos:prindef, txt:omnes, lex:omnis,gender:masc,
                    case:acc, number:pl,person:3,sem:[hum],
                    function:[subject]]).
lex(omnes, prindef, [pos:prindef, txt:omnes, lex:omnis,gender:masc,
                    case:acc, number:pl,person:3,sem:[hum],
                    function:[object]]).

lex(omnia, prindef, [pos:prindef, txt:omnia, lex:omnis,gender:neuter,
                    case:acc, number:pl,person:3,sem:[thing, abstract],
                    function:[object]]).
lex(omnia, prindef, [pos:prindef, txt:omnia, lex:omnis,gender:neuter,
                    case:nom, number:pl,person:3,sem:[thing, abstract],
                    function:[subject]]).
lex(omnium, prindef, [pos:prindef, txt:omnium, lex:omnis,gender:or([masc,fem,neuter]),
                    case:gen, number:pl,person:3,sem:[hum,thing, abstract],
                    function:[noun_cplt]]).
lex(omnibus, prindef, [pos:prindef, txt:omnibus, lex:omnis,gender:or([masc,fem,neuter]),
                    case:dat, number:pl,person:3,sem:[hum,thing, abstract],
                    function:[i_object]]).
lex(omnibus, prindef, [pos:prindef, txt:omnibus, lex:omnis,gender:or([masc,fem,neuter]),
                    case:abl, number:pl,person:3,sem:[hum,thing, abstract],
                    function:[prep_cplt]]).




% NEMO
%

lex(nemo, prindef, [pos:prindef, txt:nemo, lex:nemo,gender:masc,
                    case:nom, number:sing,person:3,sem:[hum],
                    function:[subject]]).
lex(neminem, prindef, [pos:prindef, txt:neminem, lex:nemo,gender:masc,
                    case:acc, number:sing,person:3,sem:[hum],
                    function:[subject,object]]).
lex(nullius, prindef, [pos:prindef, txt:nullius, lex:nemo,gender:masc,
                    case:gen, number:sing,person:3,sem:[hum],
                    function:[noun_cplt]]).
lex(nemini, prindef, [pos:prindef, txt:nemini, lex:nemo,gender:masc,
                    case:dat, number:sing,person:3,sem:[hum],
                    function:[i_object]]).
lex(nullo, prindef, [pos:prindef, txt:nullo, lex:nemo,gender:masc,
                    case:abl, number:sing,person:3,sem:[hum],
                    function:[prep_cplt]]).



% NIHIL
%

lex(nihil,prindef, [pos:prindef, txt:nihil, lex:nihil,gender:neuter,
                    case:nom, number:sing,person:3,sem:[thing,abstract],
                    function:[subject]]).

lex(nihil,prindef, [pos:prindef, txt:nihil, lex:nihil,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing,abstract],
                    function:[subject,object]]).

lex(nil,prindef, [pos:prindef, txt:nihil, lex:nihil,gender:neuter,
                    case:nom, number:sing,person:3,sem:[thing,abstract],
                    function:[subject]]).

lex(nil,prindef, [pos:prindef, txt:nihil, lex:nihil,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing,abstract],
                    function:[subject,object]]).




% DUO
%

lex(duo, adj, [pos:adj, txt:duo, lex:duo,gender:or([masc,neuter]),type:tool,
                    case:nom, number:pl]).
lex(duo, adj, [pos:adj, txt:duo, lex:duo,gender:or([masc,neuter]),type:tool,
                    case:acc, number:pl]).
lex(duae, adj, [pos:adj, txt:duae, lex:duo,gender:fem,type:tool,
                    case:nom, number:pl]).
lex(duos, adj, [pos:adj, txt:duos, lex:duo,gender:masc,type:tool,
                    case:acc, number:pl]).
lex(duas, adj, [pos:adj, txt:duas, lex:duo,gender:fem,type:tool,
                    case:acc, number:pl]).
lex(duorum, adj, [pos:adj, txt:duorum, lex:duo,gender:or([masc,neuter]),type:tool,
                    case:gen, number:pl]).
lex(duarum, adj, [pos:adj, txt:duarum, lex:duo,gender:fem,type:tool,
                    case:gen, number:pl]).
lex(duobus, adj, [pos:adj, txt:duobus, lex:duo,gender:or([masc,neuter]),type:tool,
                    case:dat, number:pl]).
lex(duabus, adj, [pos:adj, txt:duabus, lex:duo,gender:fem,type:tool,
                    case:dat, number:pl]).
lex(duobus, adj, [pos:adj, txt:duobus, lex:duo,gender:or([masc,neuter]),type:tool,
                    case:abl, number:pl]).
lex(duabus, adj, [pos:adj, txt:duabus, lex:duo,gender:fem,type:tool,
                    case:abl, number:pl]).

% TRES
%

lex(tres, adj, [pos:adj, txt:tres, lex:tres,gender:or([masc,fem]),type:tool,
                    case:nom, number:pl]).
lex(tres, adj, [pos:adj, txt:tres, lex:tres,gender:or([masc,fem]),type:tool,
                    case:acc, number:pl]).
lex(tria, adj, [pos:adj, txt:tria, lex:tres,gender:neuter,type:tool,
                    case:nom, number:pl]).
lex(tria, adj, [pos:adj, txt:tria, lex:tres,gender:neuter,type:tool,
                    case:acc, number:pl]).
lex(trium, adj, [pos:adj, txt:trium, lex:tres,gender:_,type:tool,
                    case:gen, number:pl]).
lex(tribus, adj, [pos:adj, txt:tribus, lex:tres,gender:_,type:tool,
                    case:dat, number:pl]).
lex(tribus, adj, [pos:adj, txt:tribus, lex:tres,gender:_,type:tool,
                    case:abl, number:pl]).
% QUATTUOR etc.
%

lex(quattuor, adj, [pos:adj, txt:quattuor, lex:quattuor,gender:_,type:tool,
                    case:_, number:pl]).
lex(quinque, adj, [pos:adj, txt:quinque, lex:quinque,gender:_,type:tool,
                    case:_, number:pl]).
lex(sex, adj, [pos:adj, txt:sex, lex:sex,gender:_,type:tool,
                    case:_, number:pl]).
lex(septem, adj, [pos:adj, txt:septem, lex:septem,gender:_,type:tool,
                    case:_, number:pl]).
lex(octo, adj, [pos:adj, txt:octo, lex:octo,gender:_,type:tool,
                    case:_, number:pl]).
lex(nouem, adj, [pos:adj, txt:nouem, lex:nouem,gender:_,type:tool,
                    case:_, number:pl]).
lex(decem, adj, [pos:adj, txt:decem, lex:decem,gender:_,type:tool,
                    case:_, number:pl]).
lex(undecim, adj, [pos:adj, txt:undecim, lex:undecim,gender:_,type:tool,
                    case:_, number:pl]).
lex(duodecim, adj, [pos:adj, txt:duodecim, lex:duodecim,gender:_,type:tool,
                    case:_, number:pl]).
lex(tredecim, adj, [pos:adj, txt:tredecim, lex:tredecim,gender:_,type:tool,
                    case:_, number:pl]).
lex(centum, adj, [pos:adj, txt:centum, lex:centum,gender:_,type:tool,
                    case:_, number:pl]).
lex(mille, adj, [pos:adj, txt:mille, lex:mille,gender:_,type:tool,
                    case:_, number:pl]).


% TOT ALIQUOT

lex(tot, adj, [pos:adj, txt:tot, lex:tot,gender:_,type:tool,
                    case:_, number:pl]).

lex(aliquot, adj, [pos:adj, txt:aliquot, lex:aliquot,gender:_,type:tool,
                    case:_, number:pl]).


% QUIS QUID
%

% indefinite pronouns
%

lex(quis, prindef, [pos:prindef, txt:quis, lex:quis,gender:masc,
                    case:nom, number:sing,person:3,sem:[hum],
                    function:[subject]]).

lex(quid, prindef, [pos:prindef, txt:quid, lex:quis,gender:neuter,
                    case:nom, number:sing,person:3,sem:[thing, abstract],
                    function:[subject]]).

lex(quid, prindef, [pos:prindef, txt:quid, lex:quis,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing, abstract],
                    function:[subject]]).
lex(quid, prindef, [pos:prindef, txt:quid, lex:quis,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing, abstract],
                    function:[object]]).



lex(aliquis, prindef, [pos:prindef, txt:aliquis, lex:aliquis,gender:masc,
                    case:nom, number:sing,person:3,sem:[hum],
                    function:[subject]]).
lex(aliqua, prindef, [pos:prindef, txt:aliqua, lex:aliquis,gender:fem,
                    case:nom, number:sing,person:3,sem:[hum],
                    function:[subject]]).

lex(aliquid, prindef, [pos:prindef, txt:aliquid, lex:aliquis,gender:neuter,
                    case:nom, number:sing,person:3,sem:[thing, abstract],
                    function:[subject]]).
lex(aliquid, prindef, [pos:prindef, txt:aliquid, lex:aliquis,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing, abstract],
                    function:[subject]]).
lex(aliquid, prindef, [pos:prindef, txt:aliquid, lex:aliquis,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing, abstract],
                    function:[object]]).


lex(alicuius, prindef, [pos:prindef, txt:alicuius, lex:aliquis,gender:or([masc,fem]),
                    case:gen, number:sing,person:3,sem:[hum],
                    function:[noun_cplt]]).



lex(alicui, prindef, [pos:prindef, txt:alicui, lex:aliquis,gender:or([masc,fem]),
                    case:dat, number:sing,person:3,sem:[hum],
                    function:[i_object]]).




% quis quid interrogative
%

lex(quis, print, [pos:print, txt:quis, lex:quis,gender:or([masc,fem]),
                    case:nom, number:sing,person:3,sem:[hum],
                    function:[subject]]).

lex(quid, print, [pos:print, txt:quid, lex:quis,gender:neuter,
                    case:nom, number:sing,person:3,sem:[thing, abstract],
                    function:[subject]]).
lex(quid, print, [pos:print, txt:quid, lex:quis,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing, abstract],
                    function:[subject]]).
lex(quid, print, [pos:print, txt:quid, lex:quis,gender:neuter,
                    case:acc, number:sing,person:3,sem:[thing, abstract],
                    function:[object]]).






% OTHER INTERROGATIVE PRONOUNS
%

% acc int pros must also bear the 'subject' function on account of their use as subjects in nonfinite clauses :
                     % rogo quem putas epistulam scripsisse

lex(quem, print, [pos:print, txt:quem, lex:quis,gender:masc,
                    case:acc, number:sing,person:3,sem:[hum], 
                    function:[object,object_i,prep_cplt,subject]]).

% it should be kept in mind that object_i is like a direct object in that it requires an accusative
% and like an indirect object as far as its semantic role is concerned

lex(cuius, print, [pos:print, txt:cuius, lex:quis,gender:or([masc,fem,neuter]),
                    case:gen, number:sing,person:3,sem:_, function:[noun_cplt]]).
					
% lex(cuius, print, [pos:print, txt:cuius, lex:quis,gender:or([masc,fem,neuter]),
  %                  case:gen, number:sing,person:3,sem:_, function:[arg]]).		
								
lex(cui, print, [pos:print, txt:cui, lex:quis,gender:or([masc,fem]),
                    case:dat, number:sing,person:3,sem:[hum], function:[i_object]]).
lex(quo, print, [pos:print, txt:quo, lex:quis,gender:or([masc,neuter]),
                    case:abl, number:sing,person:3,sem:_, function:[prep_cplt]]).

lex(quae, print, [pos:print, txt:quae, lex:quis,gender:neuter,
                    case:nom, number:pl,person:3,sem:[abstract, thing], 
                    function:[subject]]).
lex(quae, print, [pos:print, txt:quae, lex:quis,gender:neuter,
                    case:acc, number:pl,person:3,sem:[abstract, thing], 
                    function:[subject]]).
lex(quae, print, [pos:print, txt:quae, lex:quis,gender:neuter,
                    case:acc, number:pl,person:3,sem:[abstract, thing], 
                    function:[object]]).

lex(quam,print, [pos:print, txt:quam, lex:quis,gender:fem,
                    case:acc, number:sing,person:3,sem:[hum], 
                    function:[object,object_i,prep_cplt,subject]]).
lex(qua, print, [pos:print, txt:qua, lex:quis,gender:fem,
                    case:abl, number:sing,person:3,sem:[hum], 
                    function:[prep_cplt]]).
lex(quos, print, [pos:print, txt:quos, lex:quis,gender:masc,
                    case:acc, number:pl,person:3,sem:[hum], 
                    function:[object,object_i,prep_cplt,subject]]).
lex(quorum, print, [pos:print, txt:quorum, lex:quis,gender:or([masc,neuter]),
                    case:gen, number:pl,person:3,sem:_, 
                    function:[noun_cplt]]).
lex(quibus, print, [pos:print, txt:quibus, lex:quis,gender:or([masc,fem,neuter]),
                    case:dat, number:pl,person:3,sem:_, 
                    function:[i_object]]).
lex(quibus, print, [pos:print, txt:quibus, lex:quis,gender:or([masc,fem,neuter]),
                    case:abl, number:pl,person:3,sem:_, 
                    function:[prep_cplt]]).


lex(quas, print, [pos:print, txt:quas, lex:quis,gender:fem,
                    case:acc, number:pl, person:3,sem:[hum],
                    function:[object,prep_cplt,subject]]).
lex(quarum, print, [pos:print, txt:quarum, lex:quis,gender:fem,
                    case:gen, number:pl,person:3,sem:[hum], 
                    function:[noun_cplt]]).




% INTERROGATIVE ADJECTIVES
%

lex(quis,  adj, [pos:adj, type:int, txt:quis, lex:quis,gender:masc,case:nom, number:sing]).
lex(qui,   adj, [pos:adj, type:int,txt:qui, lex:quis,gender:masc,case:nom, number:sing]).
lex(quae,  adj, [pos:adj, type:int,txt:quae, lex:quis,gender:fem,case:nom, number:sing]).
lex(quod,  adj, [pos:adj, type:int,txt:quod, lex:quis,gender:neuter,case:nom, number:sing]). 
lex(quod,  adj, [pos:adj, type:int,txt:quod, lex:quis,gender:neuter,case:acc, number:sing]). 
lex(quem,  adj, [pos:adj, type:int,txt:quem, lex:quis,gender:masc,case:acc, number:sing]).
lex(cuius, adj, [pos:adj, type:int,txt:cuius, lex:quis,gender:or([masc,fem,neuter]),case:gen, number:sing]).
lex(cui,   adj, [pos:adj, type:int,txt:cui, lex:quis,gender:_,case:dat, number:sing]).
lex(quo,   adj, [pos:adj, type:int,txt:quo, lex:quis,gender:or([masc,neuter]),case:abl, number:sing]).
lex(quae,  adj, [pos:adj, type:int,txt:quae, lex:quis,gender:neuter,case:nom, number:pl]).
lex(quae,  adj, [pos:adj, type:int,txt:quae, lex:quis,gender:neuter,case:acc, number:pl]).
lex(quam,  adj, [pos:adj, type:int,txt:quam, lex:quis,gender:fem,case:acc, number:sing]).
lex(qua,   adj, [pos:adj, type:int,txt:qua, lex:quis,gender:fem,case:abl, number:sing]).
lex(quos,  adj, [pos:adj, type:int,txt:quos, lex:quis,gender:masc,case:acc, number:pl]).
lex(quorum,adj, [pos:adj, type:int,txt:quorum, lex:quis,gender:or([masc,neuter]),case:gen, number:pl]).
lex(quibus,adj, [pos:adj, type:int,txt:quibus, lex:quis,gender:or([masc,fem,neuter]),case:dat, number:pl]).
lex(quibus,adj, [pos:adj, type:int,txt:quibus, lex:quis,gender:or([masc,fem,neuter]),case:abl, number:pl]).
lex(quas,  adj, [pos:adj, type:int,txt:quas, lex:quis,gender:fem,case:acc, number:pl]).
lex(quarum,adj, [pos:adj, type:int,txt:quarum, lex:quis,gender:fem,case:gen, number:pl]).


% ALIQUI adj

lex(aliqui,   adj, [pos:adj, type:tool,txt:aliqui, lex:aliqui,gender:masc,case:nom, number:sing]).
lex(aliquem,  adj, [pos:adj, type:tool,txt:aliquem, lex:aliqui,gender:masc,case:acc, number:sing]).
lex(alicuius,  adj, [pos:adj, type:tool,txt:alicuius, lex:aliqui,gender:masc,case:gen, number:sing]). 
lex(alicui,   adj, [pos:adj, type:tool,txt:alicui, lex:aliqui,gender:masc,case:dat, number:sing]).
lex(aliquo,  adj, [pos:adj, type:tool,txt:aliquo, lex:aliqui,gender:masc,case:abl, number:sing]).


lex(aliqua,   adj, [pos:adj, type:tool,txt:aliqua, lex:aliqui,gender:fem,case:nom, number:sing]).
lex(aliquam,  adj, [pos:adj, type:tool,txt:aliquam, lex:aliqui,gender:fem,case:acc, number:sing]).
lex(alicuius,  adj, [pos:adj, type:tool,txt:alicuius, lex:aliqui,gender:fem,case:gen, number:sing]). 
lex(alicui,   adj, [pos:adj, type:tool,txt:alicui, lex:aliqui,gender:fem,case:dat, number:sing]).
lex(aliqua,  adj, [pos:adj, type:tool,txt:aliqua, lex:aliqui,gender:fem,case:abl, number:sing]).

lex(aliquod,   adj, [pos:adj, type:tool,txt:aliquod, lex:aliqui,gender:neuter,case:nom, number:sing]).
lex(aliquod,  adj, [pos:adj, type:tool,txt:aliquod, lex:aliqui,gender:neuter,case:acc, number:sing]).
lex(alicuius,  adj, [pos:adj, type:tool,txt:alicuius, lex:aliqui,gender:neuter,case:gen, number:sing]). 
lex(alicui,   adj, [pos:adj, type:tool,txt:alicui, lex:aliqui,gender:neuter,case:dat, number:sing]).
lex(aliquo,  adj, [pos:adj, type:tool,txt:aliquo, lex:aliqui,gender:neuter,case:abl, number:sing]).



lex(aliqui,   adj, [pos:adj, type:tool,txt:aliqui, lex:aliqui,gender:masc,case:nom, number:pl]).
lex(aliquos,  adj, [pos:adj, type:tool,txt:aliquos, lex:aliqui,gender:masc,case:acc, number:pl]).
lex(aliquorum,  adj, [pos:adj, type:tool,txt:aliquorum, lex:aliqui,gender:masc,case:gen, number:pl]). 
lex(aliquibus,   adj, [pos:adj, type:tool,txt:aliquibus, lex:aliqui,gender:masc,case:dat, number:pl]).
lex(aliquibus,  adj, [pos:adj, type:tool,txt:aliquibus, lex:aliqui,gender:masc,case:abl, number:pl]).


lex(aliquae,   adj, [pos:adj, type:tool,txt:aliquae, lex:aliqui,gender:fem,case:nom, number:pl]).
lex(aliquas,  adj, [pos:adj, type:tool,txt:aliquas, lex:aliqui,gender:fem,case:acc, number:pl]).
lex(aliquarum,  adj, [pos:adj, type:tool,txt:aliquarum, lex:aliqui,gender:fem,case:gen, number:pl]). 
lex(aliquibus,   adj, [pos:adj, type:tool,txt:aliquibus, lex:aliqui,gender:fem,case:dat, number:pl]).
lex(aliquibus,  adj, [pos:adj, type:tool,txt:aliquibus, lex:aliqui,gender:fem,case:abl, number:pl]).


lex(aliqua,   adj, [pos:adj, type:tool,txt:aliqua, lex:aliqui,gender:neuter,case:nom, number:pl]).
lex(aliqua,  adj, [pos:adj, type:tool,txt:aliqua, lex:aliqui,gender:neuter,case:acc, number:pl]).
lex(aliquorum,  adj, [pos:adj, type:tool,txt:aliquorum, lex:aliqui,gender:neuter,case:gen, number:pl]). 
lex(aliquibus,   adj, [pos:adj, type:tool,txt:aliquibus, lex:aliqui,gender:neuter,case:dat, number:pl]).
lex(aliquibus,  adj, [pos:adj, type:tool,txt:aliquibus, lex:aliqui,gender:neuter,case:abl, number:pl]).

% QUIDAM adj

lex(quidam,   adj, [pos:adj, type:tool, txt:quidam, lex:quidam,gender:masc,case:nom, number:sing]).
lex(quaedam,  adj, [pos:adj, type:tool,txt:quaedam, lex:quidam,gender:fem,case:nom, number:sing]).
lex(quoddam,  adj, [pos:adj, type:tool,txt:quoddam, lex:quidam,gender:neuter,case:nom, number:sing]). 
lex(quoddam,  adj, [pos:adj, type:tool,txt:quoddam, lex:quidam,gender:neuter,case:acc, number:sing]). 
lex(quendam,  adj, [pos:adj, type:tool,txt:quendam, lex:quidam,gender:masc,case:acc, number:sing]).
lex(cuiusdam, adj, [pos:adj, type:tool,txt:cuiusdam, lex:quidam,gender:or([masc,fem,neuter]),case:gen, number:sing]).
lex(cuidam,   adj, [pos:adj, type:tool,txt:cuidam, lex:quidam,gender:_,case:dat, number:sing]).
lex(quodam,   adj, [pos:adj, type:tool,txt:quodam, lex:quidam,gender:or([masc,neuter]),case:abl, number:sing]).
lex(quaedam,  adj, [pos:adj, type:tool,txt:quaedam, lex:quidam,gender:neuter,case:nom, number:pl]).
lex(quaedam,  adj, [pos:adj, type:tool,txt:quaedam, lex:quidam,gender:neuter,case:acc, number:pl]).
lex(quandam,  adj, [pos:adj, type:tool,txt:quandam, lex:quidam,gender:fem,case:acc, number:sing]).
lex(quadam,   adj, [pos:adj, type:tool,txt:quadam, lex:quidam,gender:fem,case:abl, number:sing]).
lex(quosdam,  adj, [pos:adj, type:tool,txt:quosdam, lex:quidam,gender:masc,case:acc, number:pl]).
lex(quorundam,adj, [pos:adj, type:tool,txt:quorundam, lex:quidam,gender:or([masc,neuter]),case:gen, number:pl]).
lex(quibusdam,adj, [pos:adj, type:tool,txt:quibusdam, lex:quidam,gender:or([masc,fem,neuter]),case:dat, number:pl]).
lex(quibusdam,adj, [pos:adj, type:tool,txt:quibusdam, lex:quidam,gender:or([masc,fem,neuter]),case:abl, number:pl]).
lex(quasdam,  adj, [pos:adj, type:tool,txt:quasdam, lex:quidam,gender:fem,case:acc, number:pl]).
lex(quarundam,adj, [pos:adj, type:tool,txt:quarundam, lex:quidam,gender:fem,case:gen, number:pl]).






% QUISQUAM
%

lex(quisquam, prindef, [pos:prindef, txt:quisquam, lex:quisquam,gender:masc,
                    case:nom, number:sing,person:3,sem:[hum],
                    function:[subject]]).
lex(quicquam, prindef, [pos:prindef, txt:quicquam, lex:quisquam,gender:neuter,
                    case:nom, number:sing,person:3,sem:[abstract, thing],
                    function:[subject]]).
lex(quicquam, prindef, [pos:prindef, txt:quicquam, lex:quisquam,gender:neuter,
                    case:acc, number:sing,person:3,sem:[abstract, thing],
                    function:[subject]]).
lex(quicquam, prindef, [pos:prindef, txt:quicquam, lex:quisquam,gender:neuter,
                    case:acc, number:sing,person:3,sem:[abstract, thing],
                    function:[object]]).

lex(quidquam, prindef, [pos:prindef, txt:quidquam, lex:quisquam,gender:neuter,
                    case:nom, number:sing,person:3,sem:[abstract, thing],
                    function:[subject]]).
lex(quidquam, prindef, [pos:prindef, txt:quidquam, lex:quisquam,gender:neuter,
                    case:acc, number:sing,person:3,sem:[abstract, thing],
                    function:[subject]]).
lex(quidquam, prindef, [pos:prindef, txt:quidquam, lex:quisquam,gender:neuter,
                    case:acc, number:sing,person:3,sem:[abstract, thing],
                    function:[object]]).

lex(quemquam, prindef, [pos:prindef, txt:quemquam, lex:quisquam,gender:masc,
                    case:acc, number:sing,person:3,sem:[hum],
                    function:[subject,object]]).
lex(cuiusquam, prindef, [pos:prindef, txt:cuiusquam, lex:quisquam,gender:or([masc,neuter]),
                    case:gen, number:sing,person:3,sem:_,
                    function:[noun_cplt]]).
lex(cuiquam, prindef, [pos:prindef, txt:cuiquam, lex:quisquam,gender:or([masc,neuter]),
                    case:dat, number:sing,person:3,sem:_,
                    function:[i_object]]).
lex(nullo, prindef, [pos:prindef, txt:nullo, lex:nemo,gender:masc,
                    case:abl, number:sing,person:3,sem:[hum],
                    function:[prep_cplt]]).






%
% PREP
%

% ad+acc, in+abl, propter+acc, sub+abl, causa+gen (special!)
% the gerund flag records the property -or lack of- of gerund bearing
% ad urbem capiendam, in urbe capienda, urbis capiendae causa

% most preps, as their name indicates, come before the np they govern
% some are pre and post, such as causa, which can appear both before and after the np
% (of course, causa is not really a prep, but behaves as one)

lex(a,         prep,[lex:ab,      pos:prep, requires:abl,           gerund:no, type:pre]).
lex(ab,        prep,[lex:ab,      pos:prep, requires:abl,           gerund:no, type:pre]).
lex(abs,       prep,[lex:ab,      pos:prep, requires:abl,           gerund:no, type:pre]).
lex(ad,        prep,[lex:ad,      pos:prep, requires:acc,           gerund:yes,type:pre]).
lex(aduersus,        prep,[lex:aduersus,      pos:prep, requires:acc,           gerund:no,type:pre]).
lex(ante,      prep,[lex:ante,    pos:prep, requires:acc,           gerund:no, type:pre]).
lex(apud,      prep,[lex:apud,    pos:prep, requires:acc,           gerund:no, type:pre]).
lex(circa,      prep,[lex:circa,    pos:prep, requires:acc,           gerund:no, type:pre]).
lex(circum,      prep,[lex:circum,    pos:prep, requires:acc,           gerund:no, type:or([pre,post])]).
lex(contra,    prep,[lex:contra,  pos:prep, requires:acc,           gerund:no, type:pre]).
lex(cum,       prep,[lex:cum,     pos:prep, requires:abl,           gerund:no, type:pre]).
lex(cum_p,       prep,[lex:cum,     pos:prep, requires:abl,           gerund:no, type:pre]).
lex(de,        prep,[lex:de,      pos:prep, requires:abl,           gerund:yes,type:pre]).
lex(e,         prep,[lex:ex,      pos:prep, requires:abl,           gerund:no, type:pre]).
lex(ex,        prep,[lex:ex,      pos:prep, requires:abl,           gerund:no, type:pre]).
lex(in,        prep,[lex:in,      pos:prep, requires:abl,           gerund:yes,type:pre]).
lex(in,        prep,[lex:in,      pos:prep, requires:acc,           gerund:no, type:pre]).
lex(inter,     prep,[lex:inter,   pos:prep, requires:acc,           gerund:no, type:or([pre,post])]).
lex(intra,     prep,[lex:intra,   pos:prep, requires:acc,           gerund:no, type:pre]).
lex(iniussu,      prep,[lex:iniussu,    pos:prep, requires:gen,           gerund:no, type:or([pre,post])]).
lex(iussu,      prep,[lex:iussu,    pos:prep, requires:gen,           gerund:no, type:or([pre,post])]).
lex(loco,      prep,[lex:loco,    pos:prep, requires:gen,           gerund:no, type:or([pre,post])]).
lex(ob,        prep,[lex:ob,      pos:prep, requires:acc,           gerund:no, type:pre]).
lex(obuiam,        prep,[lex:obuiam,      pos:prep, requires:dat,           gerund:no, type:or([pre,post])]).
lex(per,       prep,[lex:per,     pos:prep, requires:acc,           gerund:no, type:pre]).
lex(post,       prep,[lex:post,     pos:prep, requires:acc,           gerund:no, type:pre]).
lex(praeter,   prep,[lex:praeter, pos:prep, requires:acc,           gerund:no, type:pre]).
lex(pro,       prep,[lex:pro,     pos:prep, requires:abl,           gerund:no, type:pre]).
lex(propter,   prep,[lex:propter, pos:prep, requires:acc,           gerund:no, type:pre]).
lex(sine,      prep,[lex:sine,    pos:prep, requires:abl,           gerund:no, type:pre]).
lex(specie,      prep,[lex:specie,    pos:prep, requires:gen,           gerund:yes, type:pre]).
lex(sub,       prep,[lex:sub,     pos:prep, requires:or([abl,acc]), gerund:no, type:pre]).
lex(supra,       prep,[lex:supra,     pos:prep, requires:acc,        gerund:no, type:pre]).
lex(trans,     prep,[lex:trans,   pos:prep, requires:acc,           gerund:no, type:pre]).
lex(ultra,       prep,[lex:ultra,     pos:prep, requires:acc,        gerund:no, type:pre]).


% CAUSA

lex(causa,     prep,[lex:causa,   pos:prep,requires:gen,            gerund:yes,type:or([pre,post])]).


% INT and REL : ubi
%

% the rel value needs not be registered
% where needed in relative clauses, the lex feature is used

lex(ubi,adv,[lex:ubi,pos:adv,type:int,sem:position]).


% REL only : cum
%

% lex(cum,adv,[lex:cum,pos:adv,type:rel,sem:when]).
% better to just read the ***form*** CUM - it can be retrieved as if it were a prep 


% INT only : quo, unde, quando, quamdiu, quare, cur, quid, quomodo
%

lex(quo,         adv,[lex:quo,      pos:adv, type:int, sem:or([reason,direction_to])]).
lex(unde,        adv,[lex:unde,     pos:adv, type:int, sem:direction_from]).
lex(quando,      adv,[lex:quando,   pos:adv, type:int, sem:when]).
lex(quamdiu,     adv,[lex:quamdiu,  pos:adv, type:int, sem:duration]).
lex(quantum,     adv,[lex:quantum,  pos:adv, type:int, sem:quantity]).
lex(quemadmodum, adv,[lex:quemadmodum, pos:adv, type:int, sem:manner_means]).
lex(quamobrem, adv, [lex:quamobrem, pos:adv, type:int, sem:reason]).
lex(cur,         adv,[lex:cur,      pos:adv, type:int, sem:reason]).
lex(quare,       adv,[lex:quare,    pos:adv, type:int, sem:reason]).
% lex(quid,        adv,[lex:quid,     pos:adv, type:int, sem:reason]).
lex(quomodo,     adv,[lex:quomodo,  pos:adv, type:int, sem:manner_means]).



% STANDARD ADVERBS

lex(adeo,      adv,[lex:adeo,        pos:adv,type:clausal, sem:discourse]).
lex(adhuc,      adv,[lex:adhuc,        pos:adv,type:vpbound, sem:time]).
lex(aegre,      adv,[lex:aegre,       pos:adv, type:vpbound, sem:eval]).
lex(aeque,      adv,[lex:aeque,       pos:adv, type:vpbound, sem:eval]).
lex(aliquando,      adv,[lex:aliquando,        pos:adv,type:vpbound, sem:time]).
lex(aliter,    adv,[lex:aliter,      pos:adv,type:clausal, sem:discourse]).
lex(aperte,    adv,[lex:aperte,      pos:adv,type:clausal, sem:discourse]).
lex(apertius, adv, [lex:apertius, pos:adv, type:clausal, degree:comp, sem:discourse]).
lex(at,    adv,[lex:at,      pos:adv,type:clausal, sem:discourse]).
lex(autem,    adv,[lex:autem,      pos:adv,type:clausal, sem:discourse]).
lex(bene,     adv,[lex:bene,       pos:adv,type:vpbound, sem:eval]).
lex(bis,    adv,[lex:bis,      pos:adv,type:vpbound, sem:time]).
lex(breuiter,    adv,[lex:breuiter,      pos:adv,type:vpbound, sem:time]).
lex(celeriter,    adv,[lex:celeriter,      pos:adv,type:vpbound, sem:time]).
lex(certe,    adv,[lex:certe,      pos:adv,type:clausal, sem:discourse]).
lex(ceterum,    adv,[lex:ceterum,      pos:adv,type:clausal, sem:discourse]).
lex(cotidie,   adv,[lex:cotidie,     pos:adv,type:vpbound, sem:time]).
lex(cras,   adv,[lex:cras,     pos:adv,type:vpbound, sem:time]).
lex(crebrius,     adv,[lex:crebrius,       pos:adv,type:vpbound, sem:time]).
lex(dehinc,     adv,[lex:dehinc,       pos:adv,type:vpbound, sem:time]).
lex(dein,     adv,[lex:dein,       pos:adv,type:vpbound, sem:time]).
lex(deinde,   adv,[lex:deinde,     pos:adv,type:vpbound, sem:time]).
lex(demum,   adv,[lex:demum,     pos:adv,type:vpbound, sem:time]).
lex(denique,    adv,[lex:denique,      pos:adv,type:clausal, sem:discourse]).
lex(diligenter, adv,[lex:diligenter,   pos:adv,type:vpbound,  sem:eval]).
lex(diu,    adv,[lex:diu,      pos:adv,type:vpbound, sem:time]).
lex(diutissime,    adv,[lex:diutissime,      pos:adv,type:vpbound, sem:time]).
lex(dulce, adv,[lex:dulce,   pos:adv,type:vpbound,  sem:eval]).
lex(eo,      adv,[lex:eo,        pos:adv,type:vpbound, sem:place]).
lex(enim,     adv,[lex:enim,       pos:adv,type:clausal, sem:discourse]).
lex(ergo,     adv,[lex:ergo,       pos:adv,type:clausal, sem:discourse]).
lex(etiam,    adv,[lex:etiam,      pos:adv,type:clausal, sem:discourse]).
lex(facile,    adv,[lex:facile,      pos:adv,type:clausal, sem:discourse]).
lex(feliciter, adv,[lex:feliciter,   pos:adv,type:vpbound,  sem:eval]).
lex(fere,    adv,[lex:fere,      pos:adv,type:clausal, sem:discourse]).
lex(forsitan,    adv,[lex:forsitan,      pos:adv,type:clausal, sem:discourse]).
lex(fortasse,    adv,[lex:fortasse,      pos:adv,type:clausal, sem:discourse]).
lex(forte,    adv,[lex:forte,      pos:adv,type:clausal, sem:discourse]).
lex(frustra, adv,[lex:frustra,   pos:adv,type:vpbound,  sem:eval]).
lex(grauiter, adv,[lex:grauiter,   pos:adv,type:vpbound,  sem:eval]).
lex(hic,      adv,[lex:hic,        pos:adv,type:vpbound, sem:place]).
lex(hinc,      adv,[lex:hinc,        pos:adv,type:vpbound, sem:place]).
lex(hodie,   adv,[lex:hodie,     pos:adv,type:vpbound, sem:time]).
lex(huc,      adv,[lex:huc,        pos:adv,type:vpbound, sem:place]).
lex(iam,      adv,[lex:iam,        pos:adv,type:vpbound, sem:time]).
lex(iampridem,      adv,[lex:iampridem,        pos:adv,type:vpbound, sem:time]).
lex(ibi,      adv,[lex:ibi,        pos:adv,type:vpbound, sem:place]).
lex(ideo,      adv,[lex:ideo,        pos:adv,type:clausal, sem:discourse]).
lex(igitur,      adv,[lex:igitur,        pos:adv,type:clausal, sem:discourse]).
lex(illic,      adv,[lex:illic,        pos:adv,type:vpbound, sem:place]).
lex(illinc,      adv,[lex:illinc,        pos:adv,type:vpbound, sem:place]).
lex(illuc,      adv,[lex:illuc,        pos:adv,type:vpbound, sem:place]).
lex(inde,      adv,[lex:inde,        pos:adv,type:vpbound, sem:place]).
lex(interdiu,      adv,[lex:interdiu,        pos:adv,type:vpbound, sem:time]).
lex(interdum,      adv,[lex:interdum,        pos:adv,type:vpbound, sem:time]).
lex(interea,      adv,[lex:interea,        pos:adv,type:vpbound, sem:time]).
lex(interim,      adv,[lex:interim,        pos:adv,type:vpbound, sem:time]).
lex(ita,      adv,[lex:ita,        pos:adv,type:clausal, sem:discourse]).
lex(itaque,      adv,[lex:itaque,        pos:adv,type:clausal, sem:discourse]).
lex(item,      adv,[lex:item,        pos:adv,type:clausal, sem:discourse]).
lex(iterum,      adv,[lex:iterum,        pos:adv,type:vpbound, sem:time]).
lex(longe,   adv,[lex:longe,     pos:adv,type:vpbound, sem:eval]).
lex(magis,      adv,[lex:magis,        pos:adv,type:clausal, sem:discourse]).
lex(male,   adv,[lex:male,     pos:adv,type:vpbound, sem:eval]).
lex(mane,   adv,[lex:mane,     pos:adv,type:vpbound, sem:time]).
lex(mature,   adv,[lex:mature,     pos:adv,type:vpbound, sem:time]).
lex(maxime,   adv,[lex:maxime,     pos:adv,type:clausal, sem:eval]).
lex(meridie,   adv,[lex:meridie,     pos:adv,type:vpbound, sem:time]).
lex(minus,      adv,[lex:minus,        pos:adv,type:clausal, sem:discourse]).
lex(modo,     adv,[lex:modo,       pos:adv,type:vpbound, sem:time]).
lex(mox,      adv,[lex:mox,        pos:adv,type:vpbound, sem:time]).
lex(nam,      adv,[lex:nam,        pos:adv,type:clausal, sem:discourse]).
lex(namque,   adv,[lex:namque,     pos:adv,type:clausal, sem:discourse]).
lex(nimirum, adv,[lex:nimirum,   pos:adv,type:clausal, sem:discourse]).
lex(nimis,     adv,[lex:nimis,       pos:adv,type:adjbound, sem:eval]).
lex(nimium,     adv,[lex:nimium,       pos:adv,type:adjbound, sem:eval]).
lex(nondum,      adv,[lex:nondum,        pos:adv,type:vpbound, sem:time]).
lex(nonnumquam,     adv,[lex:nonnumquam,       pos:adv,type:vpbound, sem:time]).
lex(numquam,     adv,[lex:numquam,       pos:adv,type:vpbound, sem:time]).
lex(nunquam,     adv,[lex:nunquam,       pos:adv,type:vpbound, sem:time]).
lex(nusquam,     adv,[lex:nusquam,       pos:adv,type:vpbound, sem:place]).
lex(nusquam_nisi,     adv,[lex:nusquam_nisi,       pos:adv,type:vpbound, sem:place]).   % purely ad hoc 'nusquam ... nisi in angulo cum libro'
lex(nunc,     adv,[lex:nunc,       pos:adv,type:vpbound, sem:time]).
lex(olim,     adv,[lex:olim,       pos:adv,type:vpbound, sem:time]).
lex(optime,     adv,[lex:optime,       pos:adv,type:vpbound, sem:eval]).
lex(paene,   adv,[lex:paene,     pos:adv,type:clausal, sem:eval]).
lex(parum,   adv,[lex:parum,     pos:adv,type:clausal, sem:eval]).
lex(paulo,   adv,[lex:paulo,     pos:adv,type:clausal, sem:eval]).
lex(paulum,   adv,[lex:paulum,     pos:adv,type:clausal, sem:eval]).
lex(plane,     adv,[lex:plane,       pos:adv,type:vpbound, sem:eval]).
lex(plerumque,adv,[lex:plerumque,  pos:adv,type:vpbound, sem:time]).
lex(porro, adv,[lex:porro,   pos:adv,type:clausal, sem:discourse]).
lex(postea,   adv,[lex:postea,     pos:adv,type:vpbound, sem:time]).
lex(praecipue,     adv,[lex:praecipue,       pos:adv,type:vpbound, sem:eval]).
lex(praeterea, adv,[lex:praeterea,   pos:adv,type:clausal, sem:discourse]).
lex(primum,adv,[lex:primum,  pos:adv,type:vpbound, sem:time]).
lex(prius,adv,[lex:prius,  pos:adv,type:vpbound, sem:time]).
lex(procul,      adv,[lex:procul,        pos:adv,type:vpbound, sem:place]).
lex(profecto, adv,[lex:profecto,   pos:adv,type:clausal, sem:discourse]).
lex(prope,    adv,[lex:prope,      pos:adv,type:adjbound, sem:eval]).
lex(propere,    adv,[lex:propere,      pos:adv,type:adjbound, sem:time]).
lex(protinus,    adv,[lex:protinus,      pos:adv,type:adjbound, sem:time]).
lex(quidem,   adv,[lex:quidem,     pos:adv,type:clausal, sem:discourse]).
lex(quin,   adv,[lex:quin,     pos:adv,type:clausal, sem:discourse]).
lex(quippe,   adv,[lex:quippe,     pos:adv,type:clausal, sem:discourse]).
lex(quocirca,   adv,[lex:quocirca,     pos:adv,type:clausal, sem:discourse]).
lex(quondam,    adv,[lex:quondam,      pos:adv,type:vpbound, sem:time]).
lex(quoque,   adv,[lex:quoque,     pos:adv,type:clausal, sem:eval]).
lex(recte,     adv,[lex:recte,       pos:adv,type:vpbound, sem:eval]).
lex(rursus,    adv,[lex:rursus,      pos:adv,type:vpbound, sem:time]).
lex(saepe,    adv,[lex:saepe,      pos:adv,type:vpbound, sem:time]).
lex(sane,     adv,[lex:sane,       pos:adv,type:vpbound, sem:eval]).
lex(sat,   adv,[lex:sat,     pos:adv,type:clausal, sem:eval]).
lex(satis,   adv,[lex:satis,     pos:adv,type:clausal, sem:eval]).
lex(scilicet,    adv,[lex:scilicet,      pos:adv,type:clausal, sem:discourse]).
lex(sed,    adv,[lex:sed,      pos:adv,type:clausal, sem:discourse]).
lex(semel,    adv,[lex:semel,      pos:adv,type:vpbound, sem:time]).
lex(semper,   adv,[lex:semper,     pos:adv,type:vpbound, sem:time]).
lex(sic,      adv,[lex:sic,        pos:adv,type:clausal, sem:discourse]).
lex(simul,      adv,[lex:simul,        pos:adv,type:clausal, sem:discourse]).
lex(solum,    adv,[lex:solum,      pos:adv,type:clausal, sem:discourse]).
lex(sponte,   adv,[lex:sponte,     pos:adv,type:clausal, sem:manner_means]).
lex(statim,    adv,[lex:statim,      pos:adv,type:vpbound, sem:time]).
lex(tam,   adv,[lex:tam,     pos:adv,type:adjbound, sem:eval]).
lex(tamen,    adv,[lex:tamen,      pos:adv,type:clausal, sem:discourse]).
lex(tandem,    adv,[lex:tandem,      pos:adv,type:vpbound, sem:time]).
lex(tantum,    adv,[lex:tantum,      pos:adv,type:clausal, sem:discourse]).
lex(tantummodo,    adv,[lex:tantummodo,      pos:adv,type:clausal, sem:discourse]).
lex(temere,    adv,[lex:temere,      pos:adv,type:vpbound, sem:manner_means]).
% lex(tot,   adv,[lex:tot,     pos:adv,type:clausal, sem:discourse]).
lex(tum,      adv,[lex:tum,        pos:adv,type:vpbound, sem:time]).
lex(tunc,     adv,[lex:tunc,       pos:adv,type:vpbound, sem:time]).
lex(uel,     adv,[lex:uel,       pos:adv,type:adjbound, sem:eval]).
lex(uelut,    adv,[lex:uelut,      pos:adv,type:clausal, sem:discourse]).
lex(uere,   adv,[lex:uere,     pos:adv,type:clausal, sem:discourse]).
lex(uero,    adv,[lex:uero,      pos:adv,type:clausal, sem:discourse]).
lex(uix,    adv,[lex:uix,      pos:adv,type:vpbound, sem:time]).
lex(ultro,    adv,[lex:ultro,      pos:adv,type:vpbound, sem:manner_means]).
lex(umquam,    adv,[lex:umquam,      pos:adv,type:vpbound, sem:time]).
lex(unde,      adv,[lex:unde,        pos:adv,type:vpbound, sem:place]).
lex(undique,      adv,[lex:undique,        pos:adv,type:vpbound, sem:place]).
lex(usque,      adv,[lex:usque,        pos:adv,type:vpbound, sem:place]).
lex(uolgo,    adv,[lex:uolgo,      pos:adv,type:vpbound, sem:manner_means]).
lex(uulgo,    adv,[lex:uulgo,      pos:adv,type:vpbound, sem:manner_means]).

% lex(et,adv,[lex:et,pos:adv,type:vpbound,sem:discourse]).
  % timeo Danaos et dona ferentes
% too expensive !!!! ET conjunction is a nightmare on its own, no need to add adverb ET !!


%
% COORDINATORS
%

lex(que,   coord,   [lex:que,   pos:coord]).
lex(uel,   coord,   [lex:uel,   pos:coord]).
lex(ue,   coord,    [lex:ue,    pos:coord]).
lex(et,    coord,   [lex:et,    pos:coord]).
lex(aut,   coord,   [lex:aut,   pos:coord]).
lex(sed,   coord,   [lex:sed,   pos:coord]).
lex(atque, coord,   [lex:atque, pos:coord]).
lex(neque, coord,   [lex:neque, pos:coord]).
lex(ac,    coord,   [lex:ac,    pos:coord]).
lex(at,    coord,   [lex:at,    pos:coord]).
lex(an,    coord,   [lex:an,    pos:coord]).            % de facto restricted to interrogative clauses

lex(tam_quam,    coord,   [lex:tam_quam,    pos:coord]).    
lex(magis_quam,    coord,   [lex:magis_quam,    pos:coord]). 



%
% SUBORDINATORS
%

lex(antequam,   sub,[lex:antequam,  pos:sub, argbound:no,   mood:_,           value:time]).
lex(priusquam,   sub,[lex:priusquam,  pos:sub, argbound:no,   mood:_,           value:time]).

lex(postquam,   sub,[lex:postquam,  pos:sub, argbound:no,   mood:indicative,           value:time]).
lex(posquam,   sub,[lex:postquam,  pos:sub, argbound:no,   mood:indicative,           value:time]).
lex(posteaquam,   sub,[lex:postquam,  pos:sub, argbound:no,   mood:indicative,           value:time]).


lex(quodsi,        sub,[lex:si,       pos:sub, argbound:no,   mood:_]).
lex(si,        sub,[lex:si,       pos:sub, argbound:no,   mood:_]).
lex(nisi,      sub,[lex:nisi,     pos:sub, argbound:no,   mood:_]).
lex(ni,        sub,[lex:nisi,     pos:sub, argbound:no,   mood:_]).

lex(cum,       sub,[lex:cum,      pos:sub, argbound:no,   mood:_]).
lex(dum,       sub,[lex:dum,      pos:sub, argbound:no,   mood:_]).
lex(dummodo,       sub,[lex:dummodo,      pos:sub, argbound:no,   mood:subjunctive]).
lex(modo,       sub,[lex:modo,      pos:sub, argbound:no,   mood:subjunctive]).
lex(nedum,       sub,[lex:nedum,      pos:sub, argbound:no,   mood:subjunctive]).

lex(donec,       sub,[lex:donec,      pos:sub, argbound:no,   mood:_]).
lex(quoad,       sub,[lex:quoad,      pos:sub, argbound:no,   mood:_]).

lex(ubi,       sub,[lex:ubi,          pos:sub, argbound:no,   mood:indicative, value:time]).

lex(ut,        sub,[lex:ut,       pos:sub, argbound:no,   mood:subjunctive, value:or([purpose,consequence])]).
lex(uti,       sub,[lex:ut,       pos:sub, argbound:no,   mood:subjunctive, value:or([purpose,consequence])]).
lex(ut,        sub,[lex:ut,       pos:sub, argbound:no,   mood:indicative, value:comparison]).
lex(sicut,        sub,[lex:sicut,       pos:sub, argbound:no,   mood:indicative, value:comparison]).
lex(uti,       sub,[lex:uti,       pos:sub, argbound:no,   mood:indicative, value:comparison]).

lex(ita_ut,        sub,[lex:ut,       pos:sub, argbound:no,   mood:_, value:comparison]).
lex(magis_quam,        sub,[lex:magis_quam,       pos:sub, argbound:no,   mood:_, value:comparison]).

lex(ne,        sub,[lex:ne,       pos:sub, argbound:no,   mood:subjunctive, value:purpose]).

lex(quasi,   sub,[lex:quasi,  pos:sub, argbound:no,   mood:subjunctive,           value:reason]).

lex(uelut,   sub,[lex:uelut,  pos:sub, argbound:no,   mood:subjunctive,           value:reason]).



lex(quoniam,   sub,[lex:quoniam,  pos:sub, argbound:no,   mood:_,           value:reason]).
lex(quia,      sub,[lex:quia,     pos:sub, argbound:no,   mood:_,           value:reason]).
lex(quod,      sub,[lex:quod,     pos:sub, argbound:no,   mood:_,           value:reason]).
lex(quando,      sub,[lex:quando,     pos:sub, argbound:no,   mood:_,           value:reason]).

lex(tamquam,   sub,[lex:tamquam,  pos:sub, argbound:no,   mood:subjunctive,           value:reason]).
lex(tanquam,   sub,[lex:tamquam,  pos:sub, argbound:no,   mood:subjunctive,           value:reason]).

lex(quia,      sub,[lex:quia,     pos:sub, argbound:yes,   mood:_]).
lex(quod,      sub,[lex:quod,     pos:sub, argbound:yes,   mood:_]).
lex(quoniam,   sub,[lex:quoniam,  pos:sub, argbound:yes,   mood:_]).

lex(quin,      sub,[lex:quin,     pos:sub, argbound:yes,   mood:subjunctive]).
lex(quominus,      sub,[lex:quominus,     pos:sub, argbound:yes,   mood:subjunctive]).

lex(licet,   sub,[lex:licet,  pos:sub, argbound:no,   mood:subjunctive, value:concession]).
lex(quamuis,   sub,[lex:quamuis,  pos:sub, argbound:no,   mood:subjunctive, value:concession]).
lex(quamquam,  sub,[lex:quamquam, pos:sub, argbound:no,   mood:indicative,  value:concession]).
lex(etsi,      sub,[lex:etsi,     pos:sub, argbound:no,   mood:indicative,  value:concession]).
lex(tametsi,      sub,[lex:tametsi,     pos:sub, argbound:no,   mood:indicative,  value:concession]).

lex(ut,        sub,[lex:ut,       pos:sub, argbound:yes,  mood:subjunctive]).
lex(ut,        sub,[lex:ut,       pos:sub, argbound:yes,  mood:indicative]).
lex(ne,        sub,[lex:ne,       pos:sub, argbound:yes,  mood:subjunctive]).


%
% NEGATION
%

lex(nec, neg, [lex:nec, pos:neg, type:decl]).
lex(non, neg, [lex:non, pos:neg, type:decl]).
lex(haud, neg, [lex:haud, pos:neg, type:decl]).
lex(ne,  neg, [lex:ne,  pos:neg, type:imp]).

%
% PARTICLES
%


lex(ne_int, part,   [lex:ne_int,  type:int, value:open_orientation,     clausetype:_]).
lex(num,    part,   [lex:num,     type:int, value:open_orientation,     clausetype:sub]). % in indirect questions
lex(num,    part,   [lex:num,     type:int, value:negative_orientation, clausetype:main]). % in direct questions
lex(an,     part,    [lex:an,     type:int, value:negative_orientation, clausetype:main]). % in direct questions   % ALP 196
lex(nonne,  part,   [lex:num,     type:int, value:positive_orientation, clausetype:_]). % in direct questions

lex(utinam, part,   [lex:utinam]).
               
 
% ADDRESS

% lex(o, address,[lex:o]).

%
% PUNCTUATION
%

lex(',',punct,[lex:comma]).
lex(':',punct,[lex:colon]).
lex('?',punct,[lex:question_mark]).









% ADDITIONS


lex(nefas, noun, [pos:noun, txt:nefas, lex:nefas,
                  case:nom, gender:neuter, class:common, ab:no,
                  number:sing, sem:[abstract]]).
lex(nefas, noun, [pos:noun, txt:nefas, lex:nefas,
                  case:acc, gender:neuter, class:common, ab:no,
                  number:sing, sem:[abstract]]).


%
% QUISQUE QUAEQUE QUIDQUE (pronoun, prindef)
%

lex(quisque, prindef, [pos:prindef, txt:quisque, lex:quisque, gender:masc,
                       case:nom, number:sing, person:3, sem:[hum],
                       function:[subject]]).
lex(quaeque, prindef, [pos:prindef, txt:quaeque, lex:quisque, gender:fem,
                       case:nom, number:sing, person:3, sem:[hum],
                       function:[subject]]).
lex(quidque, prindef, [pos:prindef, txt:quidque, lex:quisque, gender:neuter,
                       case:nom, number:sing, person:3, sem:[abstract, thing],
                       function:[subject]]).
lex(quidque, prindef, [pos:prindef, txt:quidque, lex:quisque, gender:neuter,
                       case:acc, number:sing, person:3, sem:[abstract, thing],
                       function:[subject]]).
lex(quidque, prindef, [pos:prindef, txt:quidque, lex:quisque, gender:neuter,
                       case:acc, number:sing, person:3, sem:[abstract, thing],
                       function:[object]]).
lex(quicque, prindef, [pos:prindef, txt:quicque, lex:quisque, gender:neuter,
                       case:nom, number:sing, person:3, sem:[abstract, thing],
                       function:[subject]]).
lex(quicque, prindef, [pos:prindef, txt:quicque, lex:quisque, gender:neuter,
                       case:acc, number:sing, person:3, sem:[abstract, thing],
                       function:[subject]]).
lex(quicque, prindef, [pos:prindef, txt:quicque, lex:quisque, gender:neuter,
                       case:acc, number:sing, person:3, sem:[abstract, thing],
                       function:[object]]).
lex(quemque, prindef, [pos:prindef, txt:quemque, lex:quisque, gender:masc,
                       case:acc, number:sing, person:3, sem:[hum],
                       function:[object, prep_cplt, subject]]).
lex(quamque, prindef, [pos:prindef, txt:quamque, lex:quisque, gender:fem,
                       case:acc, number:sing, person:3, sem:[hum],
                       function:[object, prep_cplt, subject]]).
lex(cuiusque, prindef, [pos:prindef, txt:cuiusque, lex:quisque, gender:or([masc, fem, neuter]),
                        case:gen, number:sing, person:3, sem:_,
                        function:[noun_cplt]]).
lex(cuique, prindef, [pos:prindef, txt:cuique, lex:quisque, gender:or([masc, fem, neuter]),
                      case:dat, number:sing, person:3, sem:_,
                      function:[i_object]]).
lex(quoque, prindef, [pos:prindef, txt:quoque, lex:quisque, gender:or([masc, neuter]),
                      case:abl, number:sing, person:3, sem:_,
                      function:[prep_cplt]]).
lex(quaque, prindef, [pos:prindef, txt:quaque, lex:quisque, gender:fem,
                      case:abl, number:sing, person:3, sem:_,
                      function:[prep_cplt]]).

% QUISQUE adjectival (quodque)
lex(quodque, adj, [pos:adj, type:tool, txt:quodque, lex:quisque, gender:neuter,
                   case:nom, number:sing]).
lex(quodque, adj, [pos:adj, type:tool, txt:quodque, lex:quisque, gender:neuter,
                   case:acc, number:sing]).


%
% SEU / SIUE
%

lex(seu,  coord, [lex:siue, pos:coord]).
lex(siue, coord, [lex:siue, pos:coord]).


%
% QUAM
%

lex(quam, adv, [lex:quam, pos:adv, type:adjbound, sem:eval]).


%
% SUPER
%

lex(super, prep, [lex:super, pos:prep, requires:or([abl, acc]), gerund:no, type:pre]).
lex(super, adv,  [lex:super, pos:adv, type:vpbound, sem:place]).


%
% ECCE
%

lex(ecce, adv, [lex:ecce, pos:adv, type:clausal, sem:discourse]).


%
% UTRUM
%

lex(utrum, part, [lex:utrum, type:int, value:open_orientation, clausetype:_]).


%
% QUOTIENS
%

lex(quotiens, adv, [lex:quotiens, pos:adv, type:int, sem:quantity]).




% Direct lex/3 entries for defective/comparative paradigms that don't fit standard macro_adj

% PRIOR, PRIUS (comparative adjective, 3rd declension consonant stem)
lex(prior,   adj, [pos:adj, txt:prior,   lex:prior, gender:or([masc, fem]), type:std, case:nom, number:sing]).
lex(prius,   adj, [pos:adj, txt:prius,   lex:prior, gender:neuter,           type:std, case:nom, number:sing]).
lex(prius,   adj, [pos:adj, txt:prius,   lex:prior, gender:neuter,           type:std, case:acc, number:sing]).
lex(priorem, adj, [pos:adj, txt:priorem, lex:prior, gender:or([masc, fem]), type:std, case:acc, number:sing]).
lex(prioris, adj, [pos:adj, txt:prioris, lex:prior, gender:or([masc, fem, neuter]), type:std, case:gen, number:sing]).
lex(priori,  adj, [pos:adj, txt:priori,  lex:prior, gender:or([masc, fem, neuter]), type:std, case:dat, number:sing]).
lex(priore,  adj, [pos:adj, txt:priore,  lex:prior, gender:or([masc, fem, neuter]), type:std, case:abl, number:sing]).
lex(priores, adj, [pos:adj, txt:priores, lex:prior, gender:or([masc, fem]), type:std, case:nom, number:pl]).
lex(priores, adj, [pos:adj, txt:priores, lex:prior, gender:or([masc, fem]), type:std, case:acc, number:pl]).
lex(priora,  adj, [pos:adj, txt:priora,  lex:prior, gender:neuter,           type:std, case:nom, number:pl]).
lex(priora,  adj, [pos:adj, txt:priora,  lex:prior, gender:neuter,           type:std, case:acc, number:pl]).
lex(priorum, adj, [pos:adj, txt:priorum, lex:prior, gender:or([masc, fem, neuter]), type:std, case:gen, number:pl]).
lex(prioribus, adj, [pos:adj, txt:prioribus, lex:prior, gender:or([masc, fem, neuter]), type:std, case:or([dat, abl]), number:pl]).

% PLERUSQUE, PLERAQUE, PLERUMQUE (attributive adjective; prindef plerique is already loaded)
lex(plerusque,  adj, [pos:adj, txt:plerusque,  lex:plerusque, gender:masc,   type:tool, case:nom, number:sing]).
lex(pleraque,   adj, [pos:adj, txt:pleraque,   lex:plerusque, gender:fem,    type:tool, case:nom, number:sing]).
lex(plerumque,  adj, [pos:adj, txt:plerumque,  lex:plerusque, gender:neuter, type:tool, case:nom, number:sing]).
lex(plerumque,  adj, [pos:adj, txt:plerumque,  lex:plerusque, gender:neuter, type:tool, case:acc, number:sing]).
lex(plerique,   adj, [pos:adj, txt:plerique,   lex:plerusque, gender:masc,   type:tool, case:nom, number:pl]).
lex(pleraeque,  adj, [pos:adj, txt:pleraeque,  lex:plerusque, gender:fem,    type:tool, case:nom, number:pl]).
lex(pleraque,   adj, [pos:adj, txt:pleraque,   lex:plerusque, gender:neuter, type:tool, case:nom, number:pl]).
lex(pleraque,   adj, [pos:adj, txt:pleraque,   lex:plerusque, gender:neuter, type:tool, case:acc, number:pl]).
lex(plerosque,  adj, [pos:adj, txt:plerosque,  lex:plerusque, gender:masc,   type:tool, case:acc, number:pl]).
lex(plerasque,  adj, [pos:adj, txt:plerasque,  lex:plerusque, gender:fem,    type:tool, case:acc, number:pl]).
lex(plerorumque, adj, [pos:adj, txt:plerorumque, lex:plerusque, gender:or([masc, neuter]), type:tool, case:gen, number:pl]).
lex(plerarumque, adj, [pos:adj, txt:plerarumque, lex:plerusque, gender:fem, type:tool, case:gen, number:pl]).
lex(plerisque,  adj, [pos:adj, txt:plerisque,  lex:plerusque, gender:or([masc, fem, neuter]), type:tool, case:or([dat, abl]), number:pl]).


% FARI (defective 1st-conj. deponent — direct lex/3 to avoid *for/*faris and fatum collisions)
lex(fatur,  v, [pos:v, class:tr_cod, type:finite,    lex:fari, voice:act, txt:fatur,  tense:present, kind:dep, mood:indicative, number:sing, person:3]).
lex(fantur, v, [pos:v, class:tr_cod, type:finite,    lex:fari, voice:act, txt:fantur, tense:present, kind:dep, mood:indicative, number:pl,   person:3]).
lex(fabitur,v, [pos:v, class:tr_cod, type:finite,    lex:fari, voice:act, txt:fabitur,tense:future,  kind:dep, mood:indicative, number:sing, person:3]).
lex(fare,   v, [pos:v, class:tr_cod, type:finite,    lex:fari, voice:act, txt:fare,   tense:present, kind:dep, mood:imperative, number:sing, person:2]).
lex(fari,   v, [pos:v, class:tr_cod, type:nonfinite, lex:fari, voice:act, txt:fari,   tense:present, kind:dep, mood:infinitive, number:Nb,   person:P]).

% Gerund (gen. and dat./abl.)
lex(fandi,  v, [pos:v, class:tr_cod, type:gerund, lex:fari, txt:fandi, kind:dep, mood:gerund, person:3, case:gen]).
lex(fando,  v, [pos:v, class:tr_cod, type:gerund, lex:fari, txt:fando, kind:dep, mood:gerund, person:3, case:abl]).

% Oblique present participle (fantis, fanti, fante)
lex(fantis, p_pr, [pos:p_pr, txt:fantis, case:gen, gender:_, number:sing, lex:fari, class:tr_cod, type:p_pr, kind:dep, mood:participle, person:3]).
lex(fanti,  p_pr, [pos:p_pr, txt:fanti,  case:dat, gender:_, number:sing, lex:fari, class:tr_cod, type:p_pr, kind:dep, mood:participle, person:3]).
lex(fante,  p_pr, [pos:p_pr, txt:fante,  case:abl, gender:_, number:sing, lex:fari, class:tr_cod, type:p_pr, kind:dep, mood:participle, person:3, typeabl:e]).

% Perfect participle (nom./acc. only, matching macro_dep's deponent pattern)
lex(fatus,  p_p, [pos:p_p, txt:fatus, case:nom, gender:masc,   number:sing, lex:fari, class:tr_cod, type:p_p, kind:dep, mood:participle, person:3]).
lex(fata,   p_p, [pos:p_p, txt:fata,  case:nom, gender:fem,    number:sing, lex:fari, class:tr_cod, type:p_p, kind:dep, mood:participle, person:3]).
lex(fata,   p_p, [pos:p_p, txt:fata,  case:or([nom, acc]), gender:neuter, number:pl, lex:fari, class:tr_cod, type:p_p, kind:dep, mood:participle, person:3]).
lex(fatum,  p_p, [pos:p_p, txt:fatum, case:or([nom, acc]), gender:neuter, number:sing, lex:fari, class:tr_cod, type:p_p, kind:dep, mood:participle, person:3]).
lex(fati,   p_p, [pos:p_p, txt:fati,  case:nom, gender:masc,   number:pl,   lex:fari, class:tr_cod, type:p_p, kind:dep, mood:participle, person:3]).
lex(fatae,  p_p, [pos:p_p, txt:fatae, case:nom, gender:fem,    number:pl,   lex:fari, class:tr_cod, type:p_p, kind:dep, mood:participle, person:3]).

% POTIUNDUS (gerundive of potiri)
lex(potiundus,   gdiv, [pos:gdiv, txt:potiundus,   case:nom,             gender:masc,               number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiunda,    gdiv, [pos:gdiv, txt:potiunda,    case:nom,             gender:fem,                number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundum,   gdiv, [pos:gdiv, txt:potiundum,   case:or([nom,acc]),   gender:neuter,             number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundum,   gdiv, [pos:gdiv, txt:potiundum,   case:acc,             gender:masc,               number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundam,   gdiv, [pos:gdiv, txt:potiundam,   case:acc,             gender:fem,                number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundi,    gdiv, [pos:gdiv, txt:potiundi,    case:gen,             gender:or([masc,neuter]),  number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundae,   gdiv, [pos:gdiv, txt:potiundae,   case:or([gen,dat]),   gender:fem,                number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundo,    gdiv, [pos:gdiv, txt:potiundo,    case:or([dat,abl]),   gender:or([masc,neuter]),  number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiunda,    gdiv, [pos:gdiv, txt:potiunda,    case:abl,             gender:fem,                number:sing, lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundi,    gdiv, [pos:gdiv, txt:potiundi,    case:nom,             gender:masc,               number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundae,   gdiv, [pos:gdiv, txt:potiundae,   case:nom,             gender:fem,                number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiunda,    gdiv, [pos:gdiv, txt:potiunda,    case:or([nom,acc]),   gender:neuter,             number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundos,   gdiv, [pos:gdiv, txt:potiundos,   case:acc,             gender:masc,               number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundas,   gdiv, [pos:gdiv, txt:potiundas,   case:acc,             gender:fem,                number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundorum, gdiv, [pos:gdiv, txt:potiundorum, case:gen,             gender:or([masc,neuter]),  number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundarum, gdiv, [pos:gdiv, txt:potiundarum, case:gen,             gender:fem,                number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundis,   gdiv, [pos:gdiv, txt:potiundis,   case:or([dat,abl]),   gender:or([masc,fem]),     number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(potiundis,   gdiv, [pos:gdiv, txt:potiundis,   case:or([dat,abl]),   gender:neuter,             number:pl,   lex:potiri, class:tr_cod, type:gdiv, kind:dep, mood:gerundive, person:3]).

% FACIUNDUS (gerundive of facere)
lex(faciundus,   gdiv, [pos:gdiv, txt:faciundus,   case:nom,             gender:masc,               number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciunda,    gdiv, [pos:gdiv, txt:faciunda,    case:nom,             gender:fem,                number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundum,   gdiv, [pos:gdiv, txt:faciundum,   case:or([nom,acc]),   gender:neuter,             number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundum,   gdiv, [pos:gdiv, txt:faciundum,   case:acc,             gender:masc,               number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundam,   gdiv, [pos:gdiv, txt:faciundam,   case:acc,             gender:fem,                number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundi,    gdiv, [pos:gdiv, txt:faciundi,    case:gen,             gender:or([masc,neuter]),  number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundae,   gdiv, [pos:gdiv, txt:faciundae,   case:or([gen,dat]),   gender:fem,                number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundo,    gdiv, [pos:gdiv, txt:faciundo,    case:or([dat,abl]),   gender:or([masc,neuter]),  number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciunda,    gdiv, [pos:gdiv, txt:faciunda,    case:abl,             gender:fem,                number:sing, lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundi,    gdiv, [pos:gdiv, txt:faciundi,    case:nom,             gender:masc,               number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundae,   gdiv, [pos:gdiv, txt:faciundae,   case:nom,             gender:fem,                number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciunda,    gdiv, [pos:gdiv, txt:faciunda,    case:or([nom,acc]),   gender:neuter,             number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundos,   gdiv, [pos:gdiv, txt:faciundos,   case:acc,             gender:masc,               number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundas,   gdiv, [pos:gdiv, txt:faciundas,   case:acc,             gender:fem,                number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundorum, gdiv, [pos:gdiv, txt:faciundorum, case:gen,             gender:or([masc,neuter]),  number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundarum, gdiv, [pos:gdiv, txt:faciundarum, case:gen,             gender:fem,                number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundis,   gdiv, [pos:gdiv, txt:faciundis,   case:or([dat,abl]),   gender:or([masc,fem]),     number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).
lex(faciundis,   gdiv, [pos:gdiv, txt:faciundis,   case:or([dat,abl]),   gender:neuter,             number:pl,   lex:facere, class:tr_cod, type:gdiv, kind:std, mood:gerundive, person:3]).

% ORIUNDUS (gerundive of oriri)
lex(oriundus,    gdiv, [pos:gdiv, txt:oriundus,    case:nom,             gender:masc,               number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriunda,     gdiv, [pos:gdiv, txt:oriunda,     case:nom,             gender:fem,                number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundum,    gdiv, [pos:gdiv, txt:oriundum,    case:or([nom,acc]),   gender:neuter,             number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundum,    gdiv, [pos:gdiv, txt:oriundum,    case:acc,             gender:masc,               number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundam,    gdiv, [pos:gdiv, txt:oriundam,    case:acc,             gender:fem,                number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundi,     gdiv, [pos:gdiv, txt:oriundi,     case:gen,             gender:or([masc,neuter]),  number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundae,    gdiv, [pos:gdiv, txt:oriundae,    case:or([gen,dat]),   gender:fem,                number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundo,     gdiv, [pos:gdiv, txt:oriundo,     case:or([dat,abl]),   gender:or([masc,neuter]),  number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriunda,     gdiv, [pos:gdiv, txt:oriunda,     case:abl,             gender:fem,                number:sing, lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundi,     gdiv, [pos:gdiv, txt:oriundi,     case:nom,             gender:masc,               number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundae,    gdiv, [pos:gdiv, txt:oriundae,    case:nom,             gender:fem,                number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriunda,     gdiv, [pos:gdiv, txt:oriunda,     case:or([nom,acc]),   gender:neuter,             number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundos,    gdiv, [pos:gdiv, txt:oriundos,    case:acc,             gender:masc,               number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundas,    gdiv, [pos:gdiv, txt:oriundas,    case:acc,             gender:fem,                number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundorum,  gdiv, [pos:gdiv, txt:oriundorum,  case:gen,             gender:or([masc,neuter]),  number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundarum,  gdiv, [pos:gdiv, txt:oriundarum,  case:gen,             gender:fem,                number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundis,    gdiv, [pos:gdiv, txt:oriundis,    case:or([dat,abl]),   gender:or([masc,fem]),     number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).
lex(oriundis,    gdiv, [pos:gdiv, txt:oriundis,    case:or([dat,abl]),   gender:neuter,             number:pl,   lex:oriri,  class:intr,   type:gdiv, kind:dep, mood:gerundive, person:3]).




%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


% HIERARCHY
%%%%%%%%%%%%%



% TOP
%%%%%

% top is NOT to be used anywhere !!!!  except when checking hierarchy coherence
% specifying top as sem feature would have no discriminatory power at all !!!!


ako(abstract, top).
ako(hum,top).
ako(thing,top).



% abstract hum loc thing


% ABSTRACT
ako(quality,abstract).
ako(institution,abstract).
ako(message,abstract).
ako(mental_object,abstract).
ako(emotion,abstract).
ako(ritual,abstract).
ako(time,abstract).

% HUM
ako(male, hum).
ako(female,hum).
ako(divinity, hum).

ako(political_body,hum).

% LOC
ako(city,loc).
ako(country,loc).
ako(settlement,loc).

ako(building,loc).

% THING
ako(artefact, thing).
ako(loc,thing).
ako(vegetal,thing).
ako(animal,thing).
ako(property,thing).
ako(message,thing).



% CATEGORIES
%%%%%%%%%%%%


% HUM 

ako(slave,hum).
ako(servant,hum).
ako(messenger,hum).
ako(relative,hum).
ako(friend,hum).
ako(enemy,hum).
ako(citizen,hum).
ako(orator,hum).
ako(priest,hum).
ako(poet,hum).
ako(farmer,hum).
ako(sailor,hum).
ako(artisan,hum).

% reminder:
% ako(male, hum).

ako(ruler,male).
ako(magistrate,male).
ako(soldier,male).


% DIVINE

ako(god,divinity).
ako(goddess,divinity).
ako(minor_divinity,divinity).
ako(hero_divinized,divinity).
ako(spirit,divinity).
ako(fate,divinity).



% POLITICAL

ako(political_body,institution).

ako(army,institution).

% reminder
% ako(institution, abstract).
% ako(political_body,hum).
% double link for political_body !!!!

ako(state,political_body).
ako(city_state,political_body).
ako(empire,political_body).
ako(senate,political_body).
ako(assembly,political_body).


% SETTLEMENTS

% reminder:
% ako(settlement,loc).

ako(city,settlement).
ako(town,settlement).
ako(village,settlement).
ako(colony,settlement).
ako(camp,settlement).
ako(port,settlement).

% BUILDINGS

% reminder:
% ako(artefact,thing).

ako(building,artefact).

ako(house,building).
ako(temple,building).
ako(palace,building).
ako(fortification,building).
ako(theatre,building).
ako(tomb,building).
ako(shipyard,building).

% GEOGRAPHY

ako(natural_place,loc).



ako(sea,natural_place).
ako(river,natural_place).
ako(lake,natural_place).
ako(mountain,natural_place).
ako(forest,natural_place).
ako(island,natural_place).
ako(coast,natural_place).
ako(region,natural_place).

% TRANSPORT

% reminder:
% ako(artefact,thing).

ako(vehicle,artefact).

ako(warship,ship).

ako(ship,vehicle).
ako(cart,vehicle).
ako(chariot,vehicle).

% WAR

ako(military_object,artefact).

ako(weapon,military_object).
ako(projectile,military_object).
ako(armour,military_object).
ako(shield,military_object).
ako(standard,military_object).

% AGRICULTURE

ako(agricultural_land,loc).

ako(field,agricultural_land).
ako(pasture,agricultural_land).
ako(vineyard,agricultural_land).
ako(garden,agricultural_land).

% reminder:
% ako(vegetal, thing).

ako(crop,vegetal).
ako(tree,vegetal).

ako(grain,crop).
ako(vine,crop).
ako(olive_tree,tree).

% ANIMALS

% reminder:
% ako(animal, thing).

ako(domestic_animal,animal).

ako(work_animal,domestic_animal).
ako(pack_animal,work_animal).

ako(horse,work_animal).
ako(ox,work_animal).
ako(sheep,domestic_animal).
ako(goat,domestic_animal).

ako(wild_animal,animal).
ako(predator,wild_animal).

ako(bird,animal).
ako(fish,animal).

% KINSHIP

% reminder:
% ako(relative,hum).

ako(parent,relative).
ako(child,relative).
ako(spouse,relative).
ako(brother,relative).
ako(sister,relative).

% ECONOMIC

% reminder:
% ako(property, thing).

ako(money,property).
ako(landed_property,property).
ako(goods,property).
ako(treasure,property).
ako(inheritance,property).

% COMMUNICATION

% reminders:
% ako(message,abstract).
% ako(message,thing).

ako(speech,message).
ako(letter,message).
ako(order,message).
ako(report,message).
ako(rumour,message).

% MENTAL

% reminder:
% ako(mental_object,abstract).

ako(plan,mental_object).
ako(opinion,mental_object).
ako(memory,mental_object).
ako(knowledge,mental_object).
ako(intention,mental_object).

% EMOTIONS

% reminder:
% ako(emotion,abstract).

ako(love,emotion).
ako(fear,emotion).
ako(anger,emotion).
ako(grief,emotion).
ako(desire,emotion).

% RELIGION

% reminder:
% ako(ritual,abstract).


ako(sacrifice,ritual).
ako(prayer,ritual).
ako(omen,ritual).
ako(prophecy,ritual).









% FEATURE LIST UNIFICATION
%

%
% feature unification in verification mode : CONSTRAINT
%

% adapted from GAL et al. "Prolog for NLP" Appendix 12 p.244-245

/* note that 'constraint' should not be called
   with a feature whose ***name*** is uninstantiated:

  !!!! constraint([Featurename:Featurevalue,sem:[thing]],
       [sem:[hum], gender:masc,Cat:N])

will succeed, instantiating Featurename to sem, and Featurevalue to [hum];
sem:[thing] will match Cat:N, and the whole predicate call will succeed,
in spite of the incompatibility between the two sem features */





% constraint : 2 args
%

constraint(F,F1) :- nonvar(F1),F=F1,!.
% identity of the two sets to be unified

constraint([],_) :-!.
% first set is empty - end of recursion clause

constraint([F:V|Tail1],[F:V|Second]) :-
    !, constraint(Tail1,Second).

% identical feature-value pair
% we still have to constraint the tails


constraint([sem:Set1|Tail1],[sem:Set2|Second]) :-
is_list(Set1),
is_list(Set2),
sset(Set1,Set2),
constraint(Tail1,Second),!.

% semantic features : the values are instantiated lists;
% the first must be a subset of the second
% the first arg should house the restrictions
% the second the sem values of the object meant to satisfy these restrictions

constraint([F:or(Set1)|Tail1],[F:or(Set2)|Second]) :-
is_list(Set1),
is_list(Set2),
checkinter(Set1,Set2),
constraint(Tail1,Second),!.

% OR-lists : the values are instantiated OR-lists;
% they must have a non-empty intersection

constraint([F:or(Set)|Tail1],[F:V|Second]) :-
is_list(Set),
atomic(V),
member(V,Set),
constraint(Tail1,Second),!.

constraint([F:V|Tail1],[F:or(Set)|Second]) :-
is_list(Set),
atomic(V),
member(V,Set),
constraint(Tail1,Second),!.

% OR-lists against atomic value : the atomic value is a member of the OR-list

% BEGIN EXCEPT BLOCK
%

constraint([F:except(Set)|Tail1],[F:V|Second]) :-
is_list(Set),
atomic(V),
\+ member(V,Set),
constraint(Tail1,Second),!.

constraint([F:V|Tail1],[F:except(Set)|Second]) :-
atomic(V),
is_list(Set),
\+ member(V,Set),
constraint(Tail1,Second),!.

constraint([F:or(Or_Set)|Tail1],[F:except(Except_Set)|Second]) :-
is_list(Or_Set),
is_list(Except_Set),
member(M,Or_Set),
\+ member(M,Except_Set),
constraint(Tail1,Second),!.

constraint([F:except(Except_Set)|Tail1],[F:or(Or_Set)|Second]) :-
is_list(Or_Set),
is_list(Except_Set),
member(M,Or_Set),
\+ member(M,Except_Set),
constraint(Tail1,Second),!.

% END EXCEPT BLOCK
%

constraint([F:Set1|Tail1],[F:Set2|Second]) :-
not(atomic(Set1)),
not(atomic(Set2)),
constraint(Set1,Set2),
constraint(Tail1,Second),!.

% set-valued features : we unify the values with constraint

constraint([F:V|_],[F:V2|_]) :-
   V\=V2,                        % test  not necessary because of all the cuts here above but included for the sake of logic
   !,
   fail.

% we have the same feature name, but a different value: we have to fail...


constraint([F1:V1|Tail1],[F2:V2|Tail2]) :-
   constraint([F1:V1],Tail2),
   constraint(Tail1,[F2:V2|Tail2]),!.

%
% in construction mode : FUNIFY : 3 args
%

% FUNIFY IS ARITY-3 CONSTRAINT !!!

% in construction mode we are building in arg3 the result of joining the conditions set by arg1 and arg2
% construction mode is used only in very specific cases, where we must wait before we can check the conditions set
% in the first two args
% whenever possible, we use constraint with arity 2

funify(F,F,F) :- !.

% identity of the two sets to be unified

funify(X,[],X) :-!.
funify([],X,X) :-!.

% either set is empty - end of recursion clause

funify([F:V|Tail1],[F:V|Second],[F:V|NewTail]) :-
    !, funify(Tail1,Second,NewTail).

% identical feature-value pair is just copied over
% we still have to funify the tails

funify([sem:Set1|Tail1],[sem:Set2|Second],[sem:ResF|NewTail]) :-
is_list(Set1),
is_list(Set2),
union(Set1,Set2,ResF),
funify(Tail1,Second,NewTail),!.

% semantic features: we return the union of the two lists

funify([F:or(Set1)|Tail1],[F:or(Set2)|Second],[F:ResF|NewTail]) :-
is_list(Set1),
is_list(Set2),
intersec(Set1,Set2,ResF),
funify(Tail1,Second,NewTail),!.

% OR-lists: we return the intersection of the two lists

funify([F:or(Set)|Tail1],[F:V|Second],[F:V|NewTail]) :-
is_list(Set),
atomic(V),
member(V,Set),
funify(Tail1,Second,NewTail),!.

funify([F:V|Tail1],[F:or(Set)|Second],[F:V|NewTail]) :-
is_list(Set),
atomic(V),
member(V,Set),
funify(Tail1,Second,NewTail),!.

% OR-lists and atomic value: we return the atomic value

% BEGIN EXCEPT CASES
%

% OR-SET // EXCEPT-SET
%---------------------

funify([F:or(Or_Set)|Tail1],[F:except(Except_Set)|Second],[F:or(NSet)|NewTail]) :-
is_list(Or_Set),
is_list(Except_Set),
exclude(Except_Set,Or_Set,NSet),
NSet \= [],
funify(Tail1,Second,NewTail),!.

funify([F:except(Except_Set)|Tail1],[F:or(Or_Set)|Second],[F:or(NSet)|NewTail]) :-
is_list(Or_Set),
is_list(Except_Set),
exclude(Except_Set,Or_Set,NSet),
NSet \= [],
funify(Tail1,Second,NewTail),!.

% ATOM // EXCEPT-SET
%--------------------

funify([F:V|Tail1],[F:except(Except_Set)|Second],[F:V|NewTail]) :-
atomic(V),
is_list(Except_Set),
\+ member(V,Except_Set),
funify(Tail1,Second,NewTail),!.

funify([F:except(Except_Set)|Tail1],[F:V|Second],[F:V|NewTail]) :-
atomic(V),
is_list(Except_Set),
\+ member(V,Except_Set),
funify(Tail1,Second,NewTail),!.

% EXCEPT-SET // EXCEPT-SET
%--------------------------

funify([F:except(Except_Set1)|Tail1],[F:except(Except_Set2)|Second],[F:except(UnionSet)|NewTail]) :-
is_list(Except_Set1),
is_list(Except_Set2),
union(Except_Set1,Except_Set2,UnionSet),
funify(Tail1,Second,NewTail),!.

% END EXCEPT CASES
%

funify([F:Set1|Tail1],[F:Set2|Second],[F:ResF|NewTail]) :-
not(atomic(Set1)),
not(atomic(Set2)),
funify(Set1,Set2,ResF),
funify(Tail1,Second,NewTail),!.

% set-valued features : we unify the values with funify

funify([F:V|_],[F:V2|_],_) :-
   V \=V2,
   !,
   fail.

% we have the same feature name, but a different value: we have to fail...

funify([F1:V1|Tail1],[F2:V2|Tail2],Result) :-
   funify([F1:V1],Tail2,NewTail2),
   funify(Tail1,[F2:V2|NewTail2],Result),!.

% different features:
% we funify the first with the remainder of the second feature set
% and then we funify the remainder of the first set
% with the result of the first unification
% tacked on to the second feature

%

exclude([H|T],V,T1) :- \+ member(H,V),!, exclude(T,V,T1).
exclude([H|T],V,T1) :- pick(H,V,V1), exclude(T,V1,T1).
exclude([],X,X).

% exclude eliminates a certain set from a Set
% case of : funify([one:except([a,b]), two:b],[one:or([b,c,a,d]), two:b],S).
% S = [one:or([c,d]), two:b]

%
% pick : non-deterministic selection in a list
%

% often called 'select'

pick(A,[A|B],B).
pick(A,[B|C],[B|D]) :- pick(A,C,D).

%
% sets : subset and union
%

% for semantic features
% we extend set membership to include inheritance

% the left semantic set expresses the restriction,
% the right semantic set the values the restriction is matched against

sset([First|Others],Set) :- sfok(First,Set), sset(Others,Set).
sset([],_).

sfok(Sem,Semlist) :- inlist(Sem,Semlist),!.

sfok(Sem,Semlist) :- subclass(Hypo,Sem), inlist(Hypo,Semlist),!.

% we have sth more specific than what we are looking for
% we are looking for an animal and we've got a poodle
% recall that the left arg houses sem restrictions
% the right arg the sem potential of the object meant to satisfy
% these restrictions

inlist(Sem,[Sem|_]) :- !.
inlist(Sem,[_|Remainder]) :- inlist(Sem,Remainder).

subclass(X,Y) :- ako(X,Y).
subclass(X,Y) :- ako(X,Z) , subclass(Z,Y).


% checkinter(+L1,+L2)
% checks that the intersection of the two sets is not empty

checkinter(L1,L2) :- member(Member,L1),member(Member,L2).

% intersec(tion)(+L1,+L2,-Inter)
% returns the intersection of two sets
% fails if the intersection is empty

intersec(L1,L2,Inter) :-
    setof(Member,(member(Member,L1),member(Member,L2)),Inter).

% set union : PREDEFINED in SWI Prolog

% union(+L1,+L2,-Union)
% union(L1,L2,Union) :-
%        setof(Member,(member(Member,L1);member(Member,L2)),Union).



%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

/*==========================================================
  SEMANTIC HIERARCHY AUDIT
==========================================================*/

semclass(X) :- ako(X,_).
semclass(X) :- ako(_,X).

known_semclass(top).
known_semclass(X) :- semclass(X).


/*----------------------------------------------------------
  Reachability of top
----------------------------------------------------------*/

reaches_top(top).

reaches_top(X) :-
    ako(X,Y),
    reaches_top(Y).

orphan_semclass(X) :-
    semclass(X),
    \+ reaches_top(X).


/*----------------------------------------------------------
  Cycle detection
----------------------------------------------------------*/

cycle(X) :-
    cycle(X,[X]).

cycle(X,Visited) :-
    ako(X,Y),
    (
        memberchk(Y,Visited)
    ;
        cycle(Y,[Y|Visited])
    ).


/*----------------------------------------------------------
  Multiple inheritance
----------------------------------------------------------*/

multiple_parent(C,Parents) :-
    setof(P,ako(C,P),Parents),
    length(Parents,N),
    N > 1.


/*----------------------------------------------------------
  Semantic classes used in lexicon
----------------------------------------------------------*/

used_semclass(C) :-
    noun(_,_,_,_,_,_,sem:L,_),
    member(C,L).

used_semclass(C) :-
    adj(_,_,_,_,_,_,L),
    member(C,L).


/*----------------------------------------------------------
  Unknown semantic classes
----------------------------------------------------------*/

unknown_semclass(C) :-
    used_semclass(C),
    \+ known_semclass(C).


/*----------------------------------------------------------
  Unused semantic classes
----------------------------------------------------------*/

unused_semclass(C) :-
    semclass(C),
    C \= top,
    \+ used_semclass(C).


/*----------------------------------------------------------
  Reports
----------------------------------------------------------*/

audit_top :-
    forall(
        orphan_semclass(X),
        format('NO PATH TO TOP: ~w~n',[X])
    ).

audit_cycles :-
    setof(X,cycle(X),L),
    !,
    (
        writeln('CYCLES FOUND'),
        forall(
            member(E,L),
            format('  ~w~n',[E])
        )
    ).

audit_cycles :-
    writeln('NO CYCLES').

audit_unknown :-
    setof(C,unknown_semclass(C),L),
    !,
    (
        writeln('UNKNOWN SEMCLASSES'),
        forall(
            member(X,L),
            format('  ~w~n',[X])
        )
    ).

audit_unknown :-
    writeln('NO UNKNOWN SEMCLASSES').

audit_unused :-
    setof(C,unused_semclass(C),L),
    !,
    (
        writeln('UNUSED SEMCLASSES'),
        forall(
            member(X,L),
            format('  ~w~n',[X])
        )
    ).

audit_unused :-
    writeln('NO UNUSED SEMCLASSES').

audit_multiple :-
    forall(
        multiple_parent(C,Parents),
        format('MULTIPLE PARENTS: ~w -> ~w~n',
               [C,Parents])
    ).

audit_stats :-

    setof(C,semclass(C),Classes),
    length(Classes,NClasses),

    findall(1,ako(_,_),Links),
    length(Links,NLinks),

    setof(C,used_semclass(C),Used),
    length(Used,NUsed),

    nl,
    writeln('STATISTICS'),
    format('  classes         : ~d~n',[NClasses]),
    format('  ako links       : ~d~n',[NLinks]),
    format('  used semclasses : ~d~n',[NUsed]).


/*----------------------------------------------------------
  Main entry point
----------------------------------------------------------*/

semaudit :-

    nl,
    writeln('================================'),
    writeln('SEMANTIC HIERARCHY AUDIT'),
    writeln('================================'),
    nl,

    writeln('--- TOP CHECK ---'),
    audit_top,
    nl,

    writeln('--- CYCLE CHECK ---'),
    audit_cycles,
    nl,

    writeln('--- UNKNOWN SEMCLASSES ---'),
    audit_unknown,
    nl,

    writeln('--- MULTIPLE INHERITANCE ---'),
    audit_multiple,
    nl,

    writeln('--- UNUSED SEMCLASSES ---'),
    audit_unused,
    nl,

    writeln('--- STATISTICS ---'),
    audit_stats,
    nl.
	
	%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
	