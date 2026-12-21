/* ==================================================================== */
/* SCRIPT EXTRACTION PMSI MCO - ATIH                                    */
/* COHORTE CANCER DU SEIN INCIDENT & RT ADJUVANTE EN 2024               */
/* ==================================================================== */


/* Compression  */
options compress=yes;

/* ==================================================================== */
/* Liste des patientes avec une RT pour un cancer du sein				*/
/* et une chirurgie d'exérèse la même année avec la table FIXE et ACTE  */
/* ==================================================================== */


/*Estimation de l'incidence des cancer du sein entre 2018 et 2024 et le premier semestre de 2025
avec des effet de bord contrôllé grâce à 2016 et 2017*/

PROC SQL;/* Unification des tables Fixe avec filtrage sur le cancer du sein*/
    
    CREATE view work.incidence_filtre AS

	SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree, date_entree , date_sortie, annee, mois
	FROM mco25bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%') or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' )) and input(mois,best.)<7

    UNION ALL
    SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree, date_entree , date_sortie, annee, mois
	FROM mco24bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%') or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
    SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree, date_entree , date_sortie, annee, mois
	FROM mco23bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%' ) or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
    SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree, date_entree , date_sortie, annee, mois
	FROM mco22bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%') or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
    SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree, date_entree , date_sortie, annee, mois
	FROM mco21bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%' ) or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
    SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree, date_entree , date_sortie, annee, mois
	FROM mco20bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%') or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
    SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree, date_entree , date_sortie, annee, mois
	FROM mco19bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%' ) or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
	SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree,
mdy(input(mois, best.), 1, input(annee, best.)) as date_entree format=yymmdd10., 
mdy(input(mois, best.), 1, input(annee, best.)) + duree as date_sortie format=yymmdd10.,
annee, mois
	FROM mco18bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%' ) or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
	SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree,
mdy(input(mois, best.), 1, input(annee, best.)) as date_entree format=yymmdd10., 
mdy(input(mois, best.), 1, input(annee, best.)) + duree as date_sortie format=yymmdd10.,
annee, mois
	FROM mco17bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%' ) or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))

    UNION ALL
	SELECT ANONYME, IDENT,  dp, dr, ANO_RETOUR, duree,
mdy(input(mois, best.), 1, input(annee, best.)) as date_entree format=yymmdd10., 
mdy(input(mois, best.), 1, input(annee, best.)) + duree as date_sortie format=yymmdd10.,
annee, mois
	FROM mco16bd.fixe f
	WHERE ANO_RETOUR = '000000000' and ((f.dr LIKE 'C50%' or f.dr LIKE 'D05%' ) or
(f.dp LIKE 'C50%' or f.dp LIKE 'D05%' ))


;
quit;


proc sql;
    create table incidence as
    select distinct 
        anonyme,
        min(date_entree) as date_incidence format=yymmdd10.,
		min(annee) as annee_incidence
    from work.incidence_filtre
    group by anonyme
;
quit;
/*879 627 lignes*/


proc sql;
	create table incidence_2018_2024 as
	select  anonyme, annee_incidence, date_incidence
	from work.incidence
	where annee_incidence > "2017"
;
quit;
/*659 233 lignes*/


/*proc sql; create table checks as*/
/*select distinct anonyme from incidence_2018_2024; quit;*/
/*580 464*/




/*=============================================================================================*/

PROC SQL;/*Unification des tables Fixe avec filtrage sur le chaînage valide*/
/*et au moins un premier cancer du sein entre 2018 et juin 2025*/
    
    CREATE TABLE mco_fixe AS
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, f.date_entree , f.date_sortie, f.age,
/*f.nbsupprdth, f.annee, f.mois,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco25bd.fixe as f
		on i.anonyme = f.anonyme  WHERE ANO_RETOUR = '000000000'

	UNION ALL
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, f.date_entree , f.date_sortie, f.age,
/*f.nbsupprdth, f.annee, f.mois,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco24bd.fixe as f
		on i.anonyme = f.anonyme  WHERE ANO_RETOUR = '000000000'

	UNION ALL
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, f.date_entree , f.date_sortie, f.age,
/*f.nbsupprdth, f.annee, f.mois,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco23bd.fixe as f
		on i.anonyme = f.anonyme  WHERE ANO_RETOUR = '000000000'

	UNION ALL
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, f.date_entree , f.date_sortie, f.age,
/*f.nbsupprdth, f.annee, f.mois,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco22bd.fixe as f
		on i.anonyme = f.anonyme  WHERE ANO_RETOUR = '000000000'
	UNION ALL
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, f.date_entree , f.date_sortie, f.age,
/*f.nbsupprdth, f.annee, f.mois,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco21bd.fixe as f
		on i.anonyme = f.anonyme  WHERE ANO_RETOUR = '000000000'

	UNION ALL
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, f.date_entree , f.date_sortie, f.age,
/*f.nbsupprdth, f.annee, f.mois,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco20bd.fixe as f
		on i.anonyme = f.anonyme  WHERE ANO_RETOUR = '000000000'

	UNION ALL
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, f.date_entree , f.date_sortie, f.age,
/*f.nbsupprdth, f.annee, f.mois,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco19bd.fixe as f
		on i.anonyme = f.anonyme  WHERE ANO_RETOUR = '000000000'

	UNION ALL
    SELECT f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr, f.nbtotdiag, f.ghm2, f.ghs, f.rumdudp, 
f.ANO_RETOUR, 
mdy(input(mois, best.), 1, input(annee, best.)) as date_entree format=yymmdd10., 
mdy(input(mois, best.), 1, input(annee, best.)) + duree as date_sortie format=yymmdd10., f.age,
/*f.nbsupprdth,f.rdth_dosimetrie,f.rdth_machine, f.supp_rdthp , */
f.nbacte, f.nbseance, f.sexe, i.anonyme, i.annee_incidence, date_incidence, f.annee
	FROM work.incidence_2018_2024 i
	inner join mco18bd.fixe as f
		on i.anonyme = f.anonyme WHERE ANO_RETOUR = '000000000'

;
quit;


/*12 572 027 lignes*/




proc sql;/*On restreint la sélection des séjours à un an après l'incidence du cancer du sein*/
    create table mco_fixe_long as
    select *
    from work.mco_fixe
    where date_entree >= date_incidence 
      and date_entree <= intnx('month', date_incidence, 18, 'sameday');
quit;

/*9 818 294 lignes*/

/*proc sql; create table checks as select distinct anonyme from work.mco_fixe_long;quit; */
/*580 464 ano*/




PROC SQL;/*liste des ident pour raccourcir la liste des Actes et des Diags*/
	Create table liste_ident as
	select distinct ident, anonyme, annee
	from work.mco_fixe_long
	;
quit;





    
PROC SQL; /* Unification des tables Actes CCAM avec leur identifiant ano*/
    CREATE TABLE work.mco_acte_long AS
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco25bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2025"
    UNION ALL
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco24bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2024"
    UNION ALL
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco23bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2023"
    UNION ALL
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco22bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2022"
    UNION ALL
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco21bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2021"
    UNION ALL
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco20bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2020"
    UNION ALL
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco19bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2019"
    UNION ALL
    SELECT a.IDENT, a.ACTE, a.RUM, a.acte_nbfois, l.ident, l.anonyme
	FROM mco18bd.acte a
	inner join liste_ident as l
		on a.ident = l.ident
		where a.acte IN ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')
		and l.annee= "2019"
;
quit;
/*1 229 666*/





proc sql; /*Rajout des DAS pour repérer les C77 */
	create table mco_das_long as
	select f.*, m.diag
	from work.mco_fixe as f 
	left join (select ident, diag from mco18bd.diag where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2018" 

	UNION ALL
	select f.*, m.diag
	from work.mco_fixe as f
	left join (select ident, diag from mco19bd.diag where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2019" 

	UNION ALL
	select f.*, m.diag
	from work.mco_fixe as f 
	left join (select ident, diag from mco20bd.diag  where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2020" 

	UNION ALL
	select f.*, m.diag
	from work.mco_fixe as f 
	left join (select ident, diag from mco21bd.diag where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2021" 

	UNION ALL
	select f.*, m.diag
	from work.mco_fixe as f 
	left join (select ident, diag from mco22bd.diag where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2022" 

	UNION ALL
	select f.*, m.diag
	from work.mco_fixe as f 
	left join (select ident, diag from mco23bd.diag where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2023" 

	UNION ALL
	select f.*, m.diag
	from work.mco_fixe as f 
	left join (select ident, diag from mco24bd.diag where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2024" 

	UNION ALL
	select f.*, m.diag
	from work.mco_fixe as f 
	left join (select ident, diag from mco25bd.diag where (diag LIKE 'C%')) m
		on f.ident = m.ident
		where f.annee = "2025" 

;quit;
/*16 627 408 lignes*/




PROC SQL; /*ano pour la rt k du sein , métastase et la chir*/
    /* 1. Liste unique des patientes avec RT avec un K du sein en 2024*/
    CREATE TABLE rt_Ksein_ano_w_meta AS
    SELECT DISTINCT f.anonyme
    FROM  work.mco_fixe_long f
	where f.dp = 'Z5101' and 
		((f.dr LIKE 'C773%' or f.dr LIKE 'C50%' or f.dr LIKE 'D05%'))
	 ;
/*207 690*/

	/* 2. Liste unique des sejours des patientes avec RT et
	 des métastases en dr durant sa RT*/
    CREATE TABLE rt_Ksein_ano_meta AS
    SELECT DISTINCT f.anonyme
    FROM  work.mco_das_long f
	where (f.dp = 'Z5101' or f.dp = 'Z511')
      AND NOT (
          f.dr LIKE 'C773%' OR f.dr LIKE 'C50%'  OR f.dr LIKE 'D05%'
      )
      AND NOT (f.diag LIKE 'C773%' OR f.diag LIKE 'C50%' OR f.diag LIKE 'D05%')
/*43 749 lignes*/
;

	/* 2. Liste unique des patientes avec une chirurgie d'exérèse dans la liste des possibles */
    CREATE TABLE chir_ano AS
    SELECT DISTINCT f.anonyme /*,f.ident*/
    FROM  work.mco_acte_long f
	where f.acte in ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','QEFA0010', 'QEFA0040', 'QEFA0160')
/*		,'FCFA0210','FCFA0290', 'FCFA0180'*/
/*511 709 lignes*/
;
quit;


/*proc sql; create table  checks as*/
/*select distinct anonyme from mco_acte_long; quit;*/




PROC SQL;/*liste ident ano des patiente rt k sein avec une chir d'exérèse*/

	/*2. On enlève les ano qui ont eu des métastases pendant une RT*/
	create table rt_Ksein_ano as
	select k.*
	from rt_Ksein_ano_w_meta k
	left join rt_Ksein_ano_meta as m
		on m.anonyme = k.anonyme where m.anonyme is NULL
/*204 748 lignes*/

;
	/* 3. identifiant ano qui ont fait une rt et ont un cancer du sein et
	une chirurgie d'exérèse cette année ou celle d'avant*/
	create table rtchir_k_sein_ano as
	select distinct f.anonyme
	from chir_ano f 
	inner join work.rt_Ksein_ano as i on i.anonyme = f.anonyme
/*164 768 lignes*/
;
	
quit;

/*proc sql; create table  checks as*/
/*select distinct anonyme from rt_Ksein_ano; quit;*/



PROC SQl;/*Récupération de toutes les séances des personnes filtrées*/
	create table mco_fixe_rt_neo as 
	select *
	from work.mco_fixe_long f
	inner join rtchir_k_sein_ano r on r.anonyme = f.anonyme;
quit;
/*6 096 946 lignes */


/*On rajoute une variable qui compte le nombre de chirurgie d'éxérèse lors du même séjour*/
proc sql;
    create table nb_chir as
    select s.ident,s.anonyme, s.ghm2,s.dp,s.dr,s.annee_incidence,
        /* Si aucun acte chirurgical n'a été trouvé, on remplace NULL par 0 */
        coalesce(c.nb_chirurgies, 0) as chirurgie
    from work.mco_fixe_rt_neo s
    left join 
        (
            select ident, anonyme, count(*) as nb_chirurgies
            from work.mco_acte_long
            group by anonyme, ident
        ) c
        on s.ident = c.ident and s.anonyme = c.anonyme where s.ghm2 like '__C%';
quit;
/*5 346 855 lignes */

PROC SQl;
	create table fixe_chir as 
	select *
	from work.mco_fixe_rt_neo f
	left join nb_chir r on r.anonyme = f.anonyme and r.ident=f.ident and r.ghm2=F.ghm2;
quit;


proc sql; /* Étape 1 : Isoler la première date de chirurgie par patiente */
    
    create view v_1ere_chirurgie as
    select anonyme,
        min(date_entree) as premiere_chirurgie format=yymmdd10.
    from fixe_chir
    where chirurgie > 0
    group by anonyme;
quit;

proc sql;/* Isoler la première date de chimio par patiente */
    create view v_1ere_chimio as
    select anonyme,
        min(date_entree) as premiere_chimio format=yymmdd10.
    from fixe_chir
    where dp like 'Z511%' 
/*and (dr LIKE 'C77%' or dr LIKE 'C50%' or dr LIKE 'D05%')*/
    group by anonyme;
quit;

proc sql;
	create table ano_chimio_neo_adju as
	select base.*,
           case when chi.premiere_chimio is not null 
                    and chir.premiere_chirurgie is not null
                    and chi.premiere_chimio < chir.premiere_chirurgie
                    and chi.premiere_chimio >= intnx('month', chir.premiere_chirurgie, -9, 'sameday')
               then 1 
               else 0 
           end as top_chimio_neo_adjuvante
    from fixe_chir as base
    left join v_1ere_chirurgie as chir 
        on base.anonyme = chir.anonyme
    left join v_1ere_chimio as chi 
        on base.anonyme = chi.anonyme;
quit;




proc sql; /*Rajout des variables finess géographique et résidence patiente*/
	create table rt_adju_finessGeo as
	select f.*, geo.finessGeoDP, geo.ident
	from work.ano_chimio_neo_adju as f 
	left join mco18bd.finessgeo_umdudp geo
		on f.ident = geo.ident
		where f.annee = "2018"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.ano_chimio_neo_adju as f
	left join mco19bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		 where f.annee = "2019"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.ano_chimio_neo_adju as f 
	left join mco20bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2020"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.ano_chimio_neo_adju as f 
	left join mco21bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2021"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.ano_chimio_neo_adju as f 
	left join mco22bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2022"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.ano_chimio_neo_adju as f 
	left join mco23bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2023"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.ano_chimio_neo_adju as f 
	left join mco24bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2024"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.ano_chimio_neo_adju as f 
	left join mco25bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2025"

;quit;

/*On enlève les dupliqués de chaque année pour chaque hopital*/
proc sort data=NOM_GEN.finessgeo out=work.finessgeo nodupkey;
    by finessgeo annee;
run;


proc sql; /*Rajout des variables finess de type d'etab */
	create table rt_adju_finess_type as
	select f.*, type.categ_pmsi , type.categ_geo, type.code_reg, type.rs, code_com, categ_detail_geo
	from work.rt_adju_finessGeo as f 
	left join work.finessgeo type
		on f.finessGeoDP = type.finessgeo and f.annee = type.annee

;quit;


proc sql;/*liste  finess*/
	create table liste_finess as
	select distinct finess
	from rt_adju_finess_type where dp = "Z5101" or dp ="Z511"
;quit;



proc sql; /*Rajout de la distance patiente hopital*/
	create table rt_adju_finess_distance as
	select f.*, dist.tps_trajet, dist.distance
	from work.rt_adju_finess_type as f 
	left join NOM_GEN.FINESS_CODEGEO_DISTANCE_TPS as  dist
		on f.finessgeodp = dist.finess and f.codegeo = dist.codegeo
;quit;


/*proc sql;create table checks as select distinct anonyme,ident from work.adju_tech_RT ;quit;*/





proc sql; /*Rajout des actes ccam*/
	create table adju_ccam as
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco18bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2018"

	UNION ALL
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco19bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2019"

	UNION ALL
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco20bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2020"

	UNION ALL
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco21bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2021"

	UNION ALL
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco22bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2022"

	UNION ALL
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco23bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2023"

	UNION ALL
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco24bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2024"

	UNION ALL
	select f.*, c.acte
	from work.rt_adju_finess_distance as f 
	left join (select ident,acte from mco25bd.acte where acte IN 
		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c
		on f.ident = c.ident
		where f.annee = "2025"

;quit;

/*proc sql;create table checks as select*/
/*acte from adju_ccam where acte in ('QEFA0010', 'QEFA0040') ; quit;*/

PROC SQL; /* indicatrice de ganglions, de curage,  mastect, tumorect, carcinome in situ */
    CREATE TABLE indicatrice AS
    SELECT distinct anonyme, acte,dp,dr,
		   MAX(case when acte in ('QEFA0010', 'QEFA0030', 'QEFA0050', 'QEFA0080',
			'QEFA0100', 'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180')
			then 1 else 0 end) as curage,
		   MAX(case when acte in ('QEFA0070','QEFA0030', 'QEFA0050', 'QEFA0100',
			'QEFA0120', 'QEFA0130','QEFA0150', 'QEFA0190', 'QEFA0200')
			then 1 else 0 end) as mastectomie,
		   MAX(case when acte in ('QEFA0010', 'QEFA0170', 'QEFA0040', 'QEFA0080','QEFA0160')
			then 1 else 0 end) as tumorectomie,
		   max(case when dp like 'D05%' or dr like 'D05%' then 1 else 0 end) as insitu
	FROM adju_ccam
    GROUP BY anonyme;
QUIT;



proc sql; /*ajout des indicatrices RAJOUTER TUMOREC ET MASTEC*/
	create table full_indicatrice as
	select f.*, i.curage,i.insitu,i.mastectomie,i.tumorectomie
	from rt_adju_finess_distance f
	left join (select distinct anonyme, curage, insitu,mastectomie,tumorectomie
				from indicatrice ) i 
		on f.anonyme = i.anonyme;
quit;


proc sql; /*Rajout des DAS pour repérer les C77 */
	create table das_C77 as
	select f.*, m.diag
	from work.full_indicatrice as f 
	left join (select ident, diag from mco18bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2018" 

	UNION ALL
	select f.*, m.diag
	from work.full_indicatrice as f
	left join (select ident, diag from mco19bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2019" 

	UNION ALL
	select f.*, m.diag
	from work.full_indicatrice as f 
	left join (select ident, diag from mco20bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2020" 

	UNION ALL
	select f.*, m.diag
	from work.full_indicatrice as f 
	left join (select ident, diag from mco21bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2021" 

	UNION ALL
	select f.*, m.diag
	from work.full_indicatrice as f 
	left join (select ident, diag from mco22bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2022" 

	UNION ALL
	select f.*, m.diag
	from work.full_indicatrice as f 
	left join (select ident, diag from mco23bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2023" 

	UNION ALL
	select f.*, m.diag
	from work.full_indicatrice as f 
	left join (select ident, diag from mco24bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2024" 

	UNION ALL
	select f.*, m.diag
	from work.full_indicatrice as f 
	left join (select ident, diag from mco25bd.diag where (diag LIKE 'C773%')) m
		on f.ident = m.ident
		where f.annee = "2025" 

;quit;

proc sort data=work.das_C77 out=work.das_C77_clean nodupkey;
    by anonyme ident;
run;

PROC SQL; /* indicatrice de ganglions*/
    CREATE TABLE indicatrice_C77 AS
    SELECT distinct anonyme, ident, diag,dp,dr,
           MAX(CASE WHEN (diag LIKE 'C77%' or dr like "C77%" or dp like "C77%") THEN 1 ELSE 0 END) AS ganglions
	FROM das_C77_clean
    GROUP BY anonyme;
QUIT;

proc sql; /*ajout des indicatrices ganglion*/
	create table full_indicatrice_C77 as
	select f.* , i.ganglions
	from full_indicatrice f
	left join (select distinct anonyme, ganglions from indicatrice_C77 ) i 
		on f.anonyme = i.anonyme;
quit;


proc sql; /*Rajout de la liste en sus associé aux chimio */
	create table sus_chimio_test as
	select distinct  f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco18bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2018" and f.dp = "Z511" and m.code ne "" 

	UNION ALL
	select distinct f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco19bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2019" and f.dp = "Z511" and m.code ne "" 

	UNION ALL
	select distinct f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco20bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2020" and f.dp = "Z511" and m.code ne ""
	UNION ALL
	select distinct f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco21bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2021" and f.dp = "Z511" and m.code ne "" 

	UNION ALL
	select distinct f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco22bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2022" and f.dp = "Z511" and m.code ne "" 

	UNION ALL
	select distinct f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco23bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2023" and f.dp = "Z511" and m.code ne "" 

	UNION ALL
	select distinct f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco24bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2024" and f.dp = "Z511" and m.code ne "" 

	UNION ALL
	select distinct f.dp,f.anonyme, f.ident, m.code, m.indication, g.DCI,g.ATC
	from work.full_indicatrice_C77 as f 
	left join  mco25bd.med m
		on f.ident = m.ident
	left join nom_pmsi.all_ucd_en_sus g
		on  g.code = m.code
		where f.annee = "2025" and f.dp = "Z511" and m.code ne "" 

;quit;

/*proc sql; create table checks as select distinct m.ATC, m.DCI from sus_chimio_test f*/
/*	left join nom_pmsi.all_ucd_en_sus m on m.code = f.code where f.code ne "";*/
/*	quit;*/
/*proc freq data=sus_chimio_test order=freq;*/
/*    tables ATC DCI/ nocum;*/
/*run;*/

/* Immunothérapie (Cancer du sein) */
%let atc_immuno = ('L01XC', 'L01XC17', 'L01XC18', 'L01XC28', 'L01FF03');
/* PEMBROLIZUMAB=L01XC18  NIVOLUMAB=L01XC17*/

/*  HER+ indicateur */
%let Trastu = ('L01XC03', 'L01XC14', 'L01XY02');
/*L01XC03=(TRASTUZUMAB,Trastuzumab) L01XC14=TRASTUZUMAB EMTANSINE   L01XY02=PERTUZUMAB ET TRASTUZUMAB*/

%let Pertu = ('L01XC13');
/*L01XC13=PERTUZUMAB*/

/*Indicateur de met (ganglionnaire)*/
%let BEVACIZUMAB = ('L01XC07');

/*V03AF02,L01DB01,L01XX41=chimio normale*/


data chimio_clean;
    set sus_chimio_test;
    
    /* Création des indicateurs binaires*/
	flag_Pertu = (atc in &Pertu);
    flag_immuno  = (atc in &atc_immuno);
    flag_Trastu  = (atc in &Trastu);
    flag_BEVACIZUMAB = (atc in &BEVACIZUMAB);
run;

PROC SQL; /* indicatrice de chimio*/
    CREATE TABLE sus_chimio AS
    SELECT distinct anonyme, 
		ident, 
		max(flag_Pertu) as flag_Pertu,
		max(flag_Trastu) as flag_Trastu, 
		max(flag_BEVACIZUMAB) as flag_BEVACIZUMAB,
        MAX(flag_immuno) as flag_immuno
	FROM chimio_clean
    GROUP BY anonyme, ident;
QUIT;



proc sql; /*ajout des indicatrices immuno, HER2+ et autre méta*/
	create table full_indicatrice_sus as
	select f.* , i.flag_immuno, i.flag_Trastu, i.flag_BEVACIZUMAB, i.flag_Pertu
	from full_indicatrice_C77 f
	left join (select distinct anonyme, ident, flag_immuno,flag_Trastu, flag_BEVACIZUMAB, flag_Pertu 
	from sus_chimio) i 
		on f.anonyme = i.anonyme and f.ident=i.ident;
quit;

/*proc freq data=full_indicatrice_sus order=freq;*/
/*    tables flag_immuno flag_Trastu/ nocum;*/
/*run;*/


/*TRASTUZUMAB*/
/*262819 62.79 */
/*Trastuzumab*/
/*57617 13.76 */
/*TRASTUZUMAB EMTANSINE*/
/*52153 12.46 */
/*PEMBROLIZUMAB*/
/*19896 4.75 */
/*PERTUZUMAB*/
/*15838 3.78 */
/*PERTUZUMAB ET TRASTUZUMAB*/
/*7364 1.76 */
/*ERIBULINE*/
/*1593 0.38 */
/*BEVACIZUMAB*/
/*385 0.09 */
/*DOXORUBICINE*/
/*362 0.09 */
/*DEXRAZOXANE*/
/*134 0.03 */
/*NIVOLUMAB*/
/*76 0.02 */
/*RITUXIMAB*/
/*61 0.01 */
/*DURVALUMAB*/
/*54 0.01 */
/*IMMUNOGLOBULINE HUMAINE NORMALE*/
/*50 0.01 */
/*ATEZOLIZUMAB*/
/*43 0.01 */
/*CETUXIMAB*/
/*30 0.01 */
/*PEMETREXED*/
/*20 0.00 */
/*IPILIMUMAB*/
/*16 0.00 */
/*BORTEZOMIB*/
/*14 0.00 */
/*TRABECTEDINE*/
/*8 0.00 */
/*AVELUMAB*/
/*5 0.00 */
/*CARFILZOMIB*/
/*5 0.00 */
/*INFLIXIMAB*/
/*5 0.00 */
/*AFLIBERCEPT*/
/*4 0.00 */
/*AZACITIDINE*/
/*3 0.00 */
/*NATALIZUMAB*/
/*3 0.00 */
/*RAVULIZUMAB*/
/*3 0.00 */
/*VEDOLIZUMAB*/
/*3 0.00 */
/*FACTEUR VIII DE COAGULATION HUMAIN (FVIII) + FACTEUR VON WILLEBRAND (FVW)*/
/*2 0.00 */
/*FIDAXOMICINE*/
/*2 0.00 */
/*Immunoglobuline humaine normale*/
/*2 0.00 */
/*PANITUMUMAB*/
/*2 0.00 */
/*CABAZITAXEL*/
/*1 0.00 */
/*CASPOFUNGIN*/
/*1 0.00 */
/*CASPOFUNGINE*/
/*1 0.00 */
/*OBINUTUZUMAB*/
/*1 0.00 */
/*TOCILIZUMAB*/


/* 1. Déduplication globale */
/*proc sort data=work.adju_acte out=work.table_dedup ;*/
/*    by anonyme ident dp dr;*/
/*run;*/


/* 2. Transposition des actes seuls */
/*proc transpose data=work.table_dedup */
/*               out=work.actes_transposes(drop=_name_) */
/*               prefix=Acte_;*/
/*    by anonyme ident dp dr;*/
/*    var Acte;*/
/*run;*/

/* 3. Table des caractéristiques uniques du séjour/patient */
/*proc sort data=work.indicatrice(drop=Acte) out=work.table_infos nodupkey;*/
/*    by anonyme ident dp dr;*/
/*run;*/


/*data work.pot_adju;*/
/*    merge work.table_infos(in=a) */
/*          work.actes_transposes(in=b);*/
/*    by anonyme ident;*/
/*    if a;*/
/*run;*/




/*data adju_acte; */
/*set indicatrice;*/
/*where acte ne "";*/
/*run;*/


/* 1. Déduplication globale */
/*proc sort data=work.adju_acte out=work.table_dedup ;*/
/*    by anonyme ident dp dr;*/
/*run;*/


/* 2. Transposition des actes seuls */
/*proc transpose data=work.table_dedup */
/*               out=work.actes_transposes(drop=_name_) */
/*               prefix=Acte_;*/
/*    by anonyme ident dp dr;*/
/*    var Acte;*/
/*run;*/

/* 3. Table des caractéristiques uniques du séjour/patient */
/*proc sort data=work.indicatrice(drop=Acte) out=work.table_infos nodupkey;*/
/*    by anonyme ident dp dr;*/
/*run;*/


/*data work.pot_adju;*/
/*    merge work.table_infos(in=a) */
/*          work.actes_transposes(in=b);*/
/*    by anonyme ident;*/
/*    if a;*/
/*run;*/



/*proc sql;*/
/*	create table checks as*/
/*	select distinct anonyme*/
/*	from work.full_indicatrice_sus*/
/*	;quit;*/

  





/*EXPORT*/

proc export data=work.full_indicatrice_sus /*(where=(sex='F'))*/
   outfile='commun/Cyril_Houdaille/Analyse_de_sequence/Data/adju_incident_2018_2025_S1.csv'
/*projects/R*/
   dbms=csv replace;
   DELIMITER=';';
run;



/*Extraction d'une annéee*/
proc export data=work.full_indicatrice_sus (where=(annee_incidence='2018'))
	   outfile='commun/Cyril_Houdaille/Analyse_de_sequence/Data/adju_2018.csv'
/*projects/R*/
   dbms=csv replace;
   DELIMITER=';';
run;


proc export data=work.full_indicatrice_sus (where=(annee_incidence='2025'))
	   outfile='commun/Cyril_Houdaille/Analyse_de_sequence/Data/adju_2025.csv'
/*projects/R*/
   dbms=csv replace;
   DELIMITER=';';
run;



/* ==================================================================== */
/* Base d'une ligne par patiente avec les infos de leur 1ere RT         */
/* ==================================================================== */


PROC SQL; /* indicatrice de chimio*/
    CREATE TABLE sus_chimio2 AS
    SELECT distinct anonyme, 
		ident, 
		max(flag_Pertu) as flag_Pertu, 
		max(flag_Trastu) as flag_Trastu, 
		max(flag_BEVACIZUMAB) as flag_BEVACIZUMAB,
        MAX(flag_immuno) as flag_immuno
	FROM chimio_clean
    GROUP BY anonyme;
QUIT;



proc sql; /*ajout des indicatrices immuno, HER2+ et autre méta*/
	create table full_indicatrice_sus2 as
	select f.* , i.flag_immuno, i.flag_Trastu, i.flag_BEVACIZUMAB, i.flag_Pertu
	from full_indicatrice_C77 f
	left join (select distinct anonyme, flag_immuno,flag_Trastu, flag_BEVACIZUMAB, flag_Pertu 
	from sus_chimio2) i 
		on f.anonyme = i.anonyme ;
quit;

/*  Tri par anonyme avec filtrage amont (WHERE) pour optimiser les performances */
proc sort data=work.full_indicatrice_sus2(where=(dp = "Z5101")) out=work.hippocampe_sorted;
    by anonyme;
run;

proc sql; /*une seule séance de RT pour rpz une patiente*/
    create table totaux_ksein as
    select anonyme, finessGeoDP, finess, annee_incidence,
           codeGeo, ghm2, dp, dr, date_incidence, sexe, age, tps_trajet,distance,
		   categ_detail_geo, categ_pmsi, rs, code_reg,
		   (case when (ganglions=1 or max(flag_BEVACIZUMAB)=1) then 1 else 0 end) as ganglions, 
			curage, insitu, top_chimio_neo_adjuvante,flag_immuno as immuno, 
			flag_Trastu as Trastu, flag_Pertu as Pertu,
           sum(case when dp = 'Z5101' and prxmatch('/C50|C77|D05/', dr) > 0 
                   then max(coalesce(nbSeance, 1), 1) else 1 end) as NB_RT_Ksein
    from work.Hippocampe_sorted
    group by anonyme;
quit;



data work.Hippocampe;/*  Fusion pour réinjecter la colonne sur chaque ligne */
    merge work.Hippocampe_sorted
          work.totaux_ksein;
    by anonyme;
run;

/* 1. Tri par anonyme avec filtrage amont (WHERE) pour optimiser les performances */
proc sort data=work.Hippocampe(where=(dp = "Z5101")) out=work.hippocampe_sorted;
    by anonyme;
run;


data work.Hippo;/* 2. Sélection de la première ligne par anonyme (équivalent du summarise/first) */
    set work.hippocampe_sorted;
    by anonyme;

    /* Conservation uniquement de la première occurrence du groupe */
    if first.anonyme;

    /* Sélection des variables cibles (équivalent du select) */
    keep anonyme finessGeoDP finess annee_incidence dp dr
           codeGeo NB_RT_Ksein ghm2 date_incidence sexe age tps_trajet distance
		   categ_detail_geo categ_pmsi rs code_reg 
			ganglions curage insitu tumorectomie mastectomie top_chimio_neo_adjuvante 
			immuno Trastu Pertu;
run;

proc export data=work.Hippo 
	   outfile='commun/Cyril_Houdaille/Analyse_de_sequence/Data/Hippo.csv'
/*projects/R*/
   dbms=csv replace;
   DELIMITER=';';
run;







/* ==================================================================== */
/* Estimation de l'accès au soin du cancer du sein                      */
/* Proxy = Chirurgie d'exérèse                                          */
/* ==================================================================== */


/*proc sql; create table  checks as*/
/*select distinct anonyme from chir_ano; quit;*/


/*liste ident ano des patiente rt k sein avec une chir d'exérèse*/
PROC SQL;

	/* 2. Liste unique des sejours des patientes avec des métastases*/
    CREATE TABLE meta AS
    SELECT DISTINCT f.anonyme
    FROM  work.mco_das_long f
	where   (f.dp LIKE 'C770%' OR f.dp LIKE 'C771%' OR f.dp LIKE 'C772%' OR
          f.dp LIKE 'C774%' OR f.dp LIKE 'C775%' OR f.dp LIKE 'C777%' OR
          f.dp LIKE 'C778%' OR f.dp LIKE 'C779%' or f.dp like 'C78%' or f.dp like 'C79%' or f.dp like 'C80%')  OR 

			(f.dr LIKE 'C770%' OR f.dr LIKE 'C771%' OR f.dr LIKE 'C772%' OR
          f.dr LIKE 'C774%' OR f.dr LIKE 'C775%' OR f.dr LIKE 'C777%' OR
          f.dr LIKE 'C778%' OR f.dr LIKE 'C779%' or f.dr like 'C78%' or f.dr like 'C79%' or f.dr like 'C80%') 
OR

/*		  f.diag LIKE 'C770%' OR f.diag LIKE 'C771%' OR f.diag LIKE 'C772%' OR*/
/*          f.diag LIKE 'C774%' OR f.diag LIKE 'C775%' OR f.diag LIKE 'C777%' OR*/
/*          f.diag LIKE 'C778%' OR f.diag LIKE 'C779%' */
/*OR */
		f.diag like 'C78%' or f.diag like 'C79%' or f.diag like 'C80%'
/*)*/


/* ___ lignes*/
;

;
	/*2. On enlève les ano qui ont eu des métastases pendant une RT*/
	create table chir_wout_meta as
	select k.*
	from chir_ano k
	left join meta as m
		on m.anonyme = k.anonyme where m.anonyme is NULL
/*204 748 lignes*/

;
	
quit;

proc sql; create table  checks as
select distinct anonyme from chir_wout_meta; quit;



PROC SQl;/*Récupération de toutes les séances des personnes filtrées*/
	create table mco_chir_neo as 
	select f.ANONYME, f.IDENT, f.finess, f.codeGeo, f.dp, f.dr,  f.ghm2, f.ghs,  
 f.date_entree , f.date_sortie, f.age, f.nbacte, f.sexe, f.annee_incidence, 
f.date_incidence, f.annee
	from work.mco_fixe_long f
	inner join chir_wout_meta r on r.anonyme = f.anonyme where dp like "Z511%" or ghm2 like '__C%';
quit;
/*6 096 946 lignes */



proc sql; /*Rajout des actes ccam*/
	create table chir_ano_ccam as
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco18bd.acte c
/*		(select ident,acte from mco18bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2018"

	UNION ALL
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco19bd.acte c
/*		(select ident,acte from mco19bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2019"

	UNION ALL
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco20bd.acte c
/*		(select ident,acte from mco19bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2020"

	UNION ALL
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco21bd.acte c
/*		(select ident,acte from mco19bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2021"

	UNION ALL
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco22bd.acte c
/*		(select ident,acte from mco19bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2022"

	UNION ALL
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco23bd.acte c
/*		(select ident,acte from mco19bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2023"

	UNION ALL
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco24bd.acte c
/*		(select ident,acte from mco19bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2024"

	UNION ALL
	select f.*, c.acte
	from work.mco_chir_neo as f 
	left join mco25bd.acte c
/*		(select ident,acte from mco19bd.acte where acte IN */
/*		('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', */
/*		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',*/
/*		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) c*/
		on f.ident = c.ident
		where f.annee = "2025"

;quit;

/*proc sql; create table acte_distinct as select distinct acte from chir_ano_ccam where ghm2 like '__C%'; quit;*/



proc sql;/*On rajoute une variable qui compte le nombre de chirurgie d'éxérèse le même jour*/
    create table nb_chir_neo as
	select distinct s.ident,s.anonyme, s.acte,s.dp,s.dr,s.annee,s.annee_incidence,date_incidence,s.ghm2,date_entree,
	case when (acte in ('QEFA0030', 'QEFA0050', 'QEFA0070', 'QEFA0080', 
		'QEFA0100', 'QEFA0120', 'QEFA0130' ,'QEFA0150' ,'QEFA0170','QEFA0190',
		'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180','QEFA0010', 'QEFA0040', 'QEFA0160')) then 1
               else 0
           end as chir
	from chir_ano_ccam s;
quit;


PROC SQL; /* indicatrice de ganglions, de curage,  mastect, tumorect, carcinome in situ */
    CREATE TABLE indicatrice_proxy AS
    SELECT distinct anonyme, acte,dp,dr,
		   MAX(case when acte in ('QEFA0010', 'QEFA0030', 'QEFA0050', 'QEFA0080',
			'QEFA0100', 'QEFA0200','FCFA0210','FCFA0290', 'FCFA0180')
			then 1 else 0 end) as curage,
		   MAX(case when acte in ('QEFA0070','QEFA0030', 'QEFA0050', 'QEFA0100',
			'QEFA0120', 'QEFA0130','QEFA0150', 'QEFA0190', 'QEFA0200')
			then 1 else 0 end) as mastectomie,
		   MAX(case when acte in ('QEFA0010', 'QEFA0170', 'QEFA0040', 'QEFA0080','QEFA0160')
			then 1 else 0 end) as tumorectomie
	FROM nb_chir_neo
    GROUP BY anonyme;
QUIT;

proc sql; /*ajout des indicatrices RAJOUTER TUMOREC ET MASTEC*/
	create table full_indicatrice_proxy as
	select f.*, i.curage,i.mastectomie,i.tumorectomie
	from nb_chir_neo f
	left join (select distinct anonyme, curage,mastectomie,tumorectomie
				from indicatrice_proxy ) i 
		on f.anonyme = i.anonyme
	where chir=1;
quit;



data work.chir_distinct;
    set work.full_indicatrice_proxy;
    by anonyme;

    /* Conservation uniquement de la première occurrence du groupe */
    if first.anonyme;
run;




proc sql; /*Rajout des variables finess géographique pour la chir*/
	create table chir_proxy_incidence_geo as
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f 
	left join mco18bd.finessgeo_umdudp geo
		on f.ident = geo.ident
		where f.annee = "2018"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f
	left join mco19bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		 where f.annee = "2019"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f 
	left join mco20bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2020"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f 
	left join mco21bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2021"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f 
	left join mco22bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2022"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f 
	left join mco23bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2023"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f 
	left join mco24bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2024"

	UNION ALL
	select f.*, geo.finessGeoDP
	from work.chir_distinct as f 
	left join mco25bd.finessgeo_umdudp as geo
		on f.ident = geo.ident
		where f.annee = "2025"

;quit;


/*On enlève les dupliqués de chaque année pour chaque hopital*/
proc sort data=NOM_GEN.finessgeo out=work.finessgeo nodupkey;
    by finessgeo annee;
run;


proc sql; /*Rajout des variables finess de type d'etab */
	create table chir_proxy_incidence_finess as
	select f.*, type.categ_pmsi , type.categ_geo, type.code_reg, type.rs, code_com, categ_detail_geo
	from work.chir_proxy_incidence_geo as f 
	left join work.finessgeo type
		on f.finessGeoDP = type.finessgeo and f.annee = type.annee

;quit;





proc export data=work.chir_proxy_incidence_finess /*(where=(sex='F'))*/
	   outfile='commun/Cyril_Houdaille/Analyse_de_sequence/Data/chir_proxy_incidence.csv'
/*projects/R*/
   dbms=csv replace;
   DELIMITER=';';
run;



/*=======================================================*/
/*                           SAE                         */
/*=======================================================*/

proc sql; /* 1ere extraction SAE */
	create table SAE as 
	select CANCERO_A4,CANCERO_A2,CANCERO_A14,CANCERO_A15,CANCERO_A12,CANCERO_D19, CANCERO_E19, FI, FI_EJ,
	f.categ_pmsi , f.categ_geo, f.code_reg, f.rs, f.code_com, f.categ_detail_geo,f.annee
	from SAE24STA.CANCERO_2024R c
	left join (select * from finessgeo where annee = "2024") f 
		on c.FI = f.finessgeo 
	where  c.CANCERO_A2 = 1 & c.CANCERO_A14 > 0
	/* filtre pour les établissements qui peuvent et ont fait de la rt cette année */

;quit;


proc sql; create table  checks as
select distinct FI from SAE; quit;

proc export data=work.chir_proxy_incidence_geo 
	   outfile='commun/Cyril_Houdaille/Analyse_de_sequence/Data/SAE.csv'
/*projects/R*/
   dbms=csv replace;
   DELIMITER=';';
run;


proc sql; create table  checks as
select distinct categ_pmsi,categ_detail_geo, categ_geo from SAE; quit;
