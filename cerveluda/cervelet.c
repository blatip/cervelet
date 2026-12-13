#pragma region // -------------------------------------------------------------------------- GPL LICENCE
/*
; Copyright (C) 2024-2025 Philippe BLATIERE
;
; This program is free software: you can redistribute it and/or modiDIMENSION_X
; it under the terms of the GNU General Public License as published by
; the Free Software Foundation, either version 3 of the License, or
; (at your option) any later version.
;
; This program is distributed in the hope that it will be useful,
; but WITHOUT ANY WARRANTY; without even the implied warranty of
; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
; GNU General Public License for more details.
;
; You should have received a copy of the GNU General Public License
; along with this program. If not, see <https://www.gnu.org/licenses/>.
*/
#pragma endregion
#pragma region // -------------------------------------------------------------------------- A_FAIRE
/*
; résoudre tous les points marqués A_FAIRE
; separer les numeros d'utilisateurs et les numeros de portions dans builder
; coder les développements dendrites / axones
*/
#pragma endregion
#pragma region // -------------------------------------------------------------------------- REFERENCES
// spécifique cervelet
#include "cervelet.h"
// standard
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <time.h>
#include <stdalign.h>
#include <math.h>
// réseau
#include <winsock2.h>
#include <windows.h>
#include <iphlpapi.h>
#include <ws2tcpip.h>
#pragma comment(lib, "Ws2_32.lib") // Linker automatiquement la librairie réseau
// note : -lgdi32 est automatiquement lié par visual studio
#pragma comment(lib, "iphlpapi.lib")
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- MACROS
// extraction de donnees non signees
#define U8_FROM(table, taille, numero, offset) (((uint8_t *)table)[numero * taille + offset])
#define U16_FROM(table, taille, numero, offset) (*((uint16_t *)((uint8_t *)table + numero * taille + offset)))
#define U32_FROM(table, taille, numero, offset) (*((uint32_t *)((uint8_t *)table + numero * taille + offset)))
#define U64_FROM(table, taille, numero, offset) (*((uint64_t *)((uint8_t *)table + numero * taille + offset)))
// extraction de donnees non signees
#define S8_FROM(table, taille, numero, offset) (((int8_t *)table)[numero * taille + offset])
#define S16_FROM(table, taille, numero, offset) (*((uint16_t *)((uint8_t *)table + numero * taille + offset)))
// ecritures de donnees non signees
#define FOR_U8_TO(table, taille, numero, offset) *((uint8_t *)((uint8_t *)table + numero * taille + offset))
#define FOR_U16_TO(table, taille, numero, offset) *((uint16_t *)((uint8_t *)table + numero * taille + offset))
#define FOR_U32_TO(table, taille, numero, offset) *((uint32_t *)((uint8_t *)table + numero * taille + offset))
#define FOR_U64_TO(table, taille, numero, offset) *((uint64_t *)((uint8_t *)table + numero * taille + offset))
// ecritures de donnees signees
#define FOR_S8_TO(table, taille, numero, offset) *((int8_t *)((uint8_t *)table + numero * taille + offset))
#define FOR_S16_TO(table, taille, numero, offset) *((int16_t *)((uint8_t *)table + numero * taille + offset))
//---------- macro pour transformation
#define DO_CONVERT(ipstring, sockaddr) do { \
            if (inet_pton(AF_INET, ipstring, &(sockaddr.sin_addr)) <= 0) { \
                printf("Adresse IP invalide : %s\n", ipstring); \
                break; \
            } \
        } while(0)
#define DO_UNCONVERT(sockaddr, ipstring_buf) do { \
            if (inet_ntop(AF_INET, &(sockaddr.sin_addr), ipstring_buf, INET_ADDRSTRLEN) == NULL) { \
                perror("inet_ntop"); \
                break; \
            } \
        } while(0)
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- CONSTANTES #define
// Pour préprocesseur
    #define false 0
    #define true 1
// Pour fonctionnement
    #define LOCAL_USER 0
    #define NOT_USED 0
    #define NO_NOTES_MSG_FALSE 0
    #define NO_NOTES_MSG_TRUE 1
    #define NOT_ACTIVE ((1ULL * 65536 * 65536) - 1)
    #define DIRECT_APPLICATIONS_FREQUENCY 8
    #define NUMBER_OF_DIRECT_APPLICATIONS 1
// Pour envoi des notes
    #define MAX_NBR_USERS 65536 // max (1ULL << 32) = 2^32 = 4 Gu
// dimensions des piles
    // pile locale
    #define LCL_STACK_SIZE NBR_CRVPS
    #define LCL_PACKS_SIZE NBR_CRVPS + NBR_CRVPS // pour les en-têtes
    #define LCL_MAX_MSG_PER_DST 0xFFFFFFFF // acceptable dans OLD_NMSGS_4
    // pile toSend
    #define SND_STACK_SIZE NBR_CRVPS
    #define SND_PACKS_SIZE NBR_CRVPS + MAX_NBR_USERS // pour les en-têtes
    #define SND_MAX_MSG_PER_DST 0xFFFFFFFFFFFFFFFF // acceptable pour OSU_NMES_8
    // mettre ici la taille d'envoi et réception
    #define RCV_STACK_SIZE 4 * 1024 * 1024
    #define RCV_PACKS_SIZE 4 * 1024 * 1024 + NBR_CRVPS
// Messages (dword little endian)
    // Systeme
    #define SYS_CLNT_1      0x544E4C43  // 'CLNT' demande d'enregistrement client
    #define SYS_CLNT_1A     0x534E4C43  // 'CLNS' reponse de non serveur
    #define SYS_CLNT_1B     0x554E4C43  // 'CLNU' reponse de numero de d'utilisateur
    #define SYS_CLNT_1B1    0x4C4E4C43  // 'CLNL' demande de liste
    #define SYS_CLNT_1B1A   0x524E4C43  // 'CLNR' reponse d'identification d'un utilisateur

    #define SYS_LOOP        0x504F4F4C  // 'LOOP' demande de loop id
    #define SYS_LPID        0x4449504C  // 'LPID' réponse loop id
    // Lecteurs
    #define MSG_LEC_1       0x4C435253  // 'SRCL' Simple demande de surcharge
    // Pulseurs
    #define MSG_PUL_1       0x48435253  // 'SRCH' Simple demande de surcharge
    // Segments
    #define MSG_SEG_1       0x41435253  // 'SRCA' Demande de surcharge avec retour d'activité
    #define MSG_SEG_1A      0x54434152  // 'RACT' Retour d'activité
    // Extensions
    #define MSG_EXT_1A      0x50544341  // 'ACTP' Cas activité amont positive
    #define MSG_EXT_1B      0x53435253  // 'SRCS' Demande de surcharge simple
    #define MSG_EXT_2A      0x41545244  // 'DRTA' Demande de rétroactivité
    #define MSG_EXT_2B      0x41544552  // 'RETA' Reponse niveau d'activité
    // Mort
    #define MSG_MORT        0x54524F4D  // 'MORT' Retour : destinataire mort (etat 11) ou vide (type 0)
    // Potentiel synaptique des segments
    #define MSG_PSYN        0x4E595350  // 'PSYN' Variation de la valeur absolue du bloc d'une extension branchee (param signe) : PSYNA du segment -= param
    #define MSG_PSYZ        0x5A595350  // 'PSYZ' Retour : PSYNA du segment epuise -> masse de l'extension figee (255)


    #define MSG_ACT_1       0x56544341  // 'ACTV' Demande d'activité amont


    // Divers
    #define MSG_DACT        0x54434151  // 'QACT' Demande de retour d'activité
    #define MSG_IERR        0x49525245  // 'ERRI' Info d'erreur
// reglages portions initiales
    #define INCREMENT_PULSEURS 100
    #define PUISSANCE_SEUIL_PULSEURS 11 // maxi 16
    #define VITESSE_DECHARGE 0
    #define VALEUR_STANDARD_BLOCS_BOUTONS 127 // maxi 127
    // #define MASSE_STANDARD_BLOCS_BOUTONS 255 // maxi 255
    #define MASSE_STANDARD_BLOCS_BOUTONS 128 // masse de depart (255 = masse figee, reservee)
    #define DISTANCE_EXTENSION 6 // pas entre deux extensions axonales, dans la direction de l'orientation
    #define ALEA_POSITION_EXTENSION (DISTANCE_EXTENSION / 4) // demi-arete du cube de dispersion de la position d'une nouvelle extension (1 : cube de cote 3 = moitie de la distance)
    #define ETENDUE_RECHERCHE_DESTINATION 3 // demi-arete du cube de recherche d'un segment destination autour d'une extension
    // #define POURCENTAGE_POUSSE_DENDRITES 10 // % de chances de creer un segment amont a la reception d'une surcharge (valeur a definir)
    #define POURCENTAGE_POUSSE_DENDRITES 100 // TEST vitesse rapide : pousse tentee a chaque surcharge (remettre 10 apres le test)
    #define PSYNA_CREATION_SEGMENT 9 // potentiel synaptique (offset 2/3) d'un segment a sa creation (provisoire)
    // #define DUREE_ETAT_MORT 255 // cycles passes en etat 11 (mort) avant remise a 0 des 32 octets, maxi 255
    //   -> abandonne : une portion morte reste en etat 11 indefiniment (nettoyage general a creer plus tard)
    #define PUISSANCE_SEUIL_NEURONES 8 // maxi 15
    #define VS_BREFRC 15 // mini = durée maxi de remontée réfractaire (cumul chaine apicale de segments le plus long)
// limites
    #define CHRONO_INITIAL 0
    #define CHRONO_MAXI 65535
    #define CHARGE_INVALIDE -32768
    #define CHARGE_MINI -32767
    #define CHARGE_MAXI +32767
    #define MINI_VALBB -127
    #define MAXI_VALBB +127
    // #define MAXI_MASSEBB +255
    #define MAXI_MASSEBB +254 // masse maxi par apprentissage
    #define MASSE_FIGEE 255 // masse infinie : le bloc de boutons n'evolue plus (PSYNA de la destination epuise)
// réglages bouclages et écritures
    #define DUREE_BOUCLE_MOYENNE_MS 100
    #define DUREE_BOUCLE_LENTE_MS 1000
// types de portions (0 = non utilisé, 255 = interdit/inutilisable/réservé)
    #define TYPE_SOURCE 0b01001000 // 72 type source de données en mémoire
    #define TYPE_LECTEUR 0b10001000 // 136 type lecteur
    #define TYPE_PULSEUR 0b10010000 // 144 type pulseur
//
    #define TYPE_SEGMENT_GERME 0b11001000 // 200 type dendrite figé sans dendrite amont
    #define TYPE_SEGMENT_PARTIEL 0b11001001 // 201 type dendrite auquel il manque des dendrites
    #define TYPE_SEGMENT_COMPLET 0b11001010 // 202 type dendrite avec toutes dendrite amont
    #define TYPE_SEGMENT_MORT 0b11001011 // 203 type dendrite mort (a recycler) : repond MSG_MORT, mort definitive (reste en etat 11 indefiniment)
//
    #define TYPE_NEURONE_GERME 0b11011000 // 216 type neurone figé sans dendrite ni axone
    #define TYPE_NEURONE_PARTIEL 0b11011001 // 217 type neurone auquel il manque des dendrites et/ou l'axone
    #define TYPE_NEURONE_COMPLET 0b11011010 // 218 type neurone avec toutes dendrites et neurone
//
    #define TYPE_EXTENSION_GERME 0b11010000 // 208 type axone figé sans destination ni extension
    #define TYPE_EXTENSION_PARTIEL 0b11010001 // 209 type axone auquel il manque la destination ou l'extension
    #define TYPE_EXTENSION_COMPLET 0b11010010 // 210 type axone avec destination et extension
// position fenetre
    #define POSITION_FENETRE_X 1300
    #define POSITION_FENETRE_Y 100
// paramètres graphiques
    #define LARGEUR_GRAPHIQUE DIMENSION_X
    #define HAUTEUR_GRAPHIQUE DIMENSION_Y
    #define NOMBRE_OCTET_PAR_POINT 3
    // #define COMPLEMENT_LIGNE_DWORD (((LARGEUR_GRAPHIQUE * NOMBRE_OCTET_PAR_POINT * 8 + 7) / 8) % 4)
    // -> donnait le reste (largeur*3)%4 au lieu du complement jusqu'a 4, et etait compte en pixels (x3) au lieu d'octets :
    //    juste seulement si la largeur est multiple de 4 (sinon image en biais et ecriture hors du tampon DIB)
    #define OCTETS_PAR_LIGNE (((LARGEUR_GRAPHIQUE * NOMBRE_OCTET_PAR_POINT) + 3) & ~3) // ligne DIB arrondie au multiple de 4 octets
// offsets couleurs
    #define ROUG 2
    #define VERT 1
    #define BLEU 0
// pour console
    #define POSITION_TABLE_X 55
    #define HAUTEUR_TABLE 23
    #define LONGUEUR_LIGNES 45
    #define NOMBRE_CARS_AVANT 2
    #define NOMBRE_CARS_APRES 2
    // #define NOMBRE_DE_PAGES 11 // une page de plus : legende des couleurs du trace A (page 11)
    #define NOMBRE_DE_PAGES 12
// pour lecture de fichier
    #define NOMBRE_MAX_SEGMENTS_TEXTE 65535
    #define LARGEUR_DE_SEGMENT_DE_TEXTE 1 // Octets par segment, maxi 8
// reseau
    #define WSA_VERSION MAKEWORD(2, 2)
    #define AF_INET_IPV4 AF_INET
    #define DEFAULT_PROTOCOL 0
// #define INET_ADDRSTRLEN 16 déjà definie dans <Ws2tcpip.h>
// expédition
    #define CHOSEN_MTU 1000 // Usually 1500, with some of margin
    #define MAX_UNITS_PER_UDP_PAQUET 40 // ((CHOSEN_MTU - 20 - 8) / TAI_SND_MSG) // 40
    #define MAX_MSGS_PER_UDP_PAQUET (MAX_UNITS_PER_UDP_PAQUET - 1)
// réception
    #define INPORT 5151 // 8080
    #define SOCKET_ADDRESS_LEN sizeof(sockaddr_in_t)
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- OFFSETS #define
// ------------------------- offsets dans les portions
// offsets communs impératifs
    #define OCP_TYPESTEV_1 0
    #define OCP_NIVACTMP_1 4
    #define OCP_ACTIVITE_1 5
    #define OCP_CHARG0_2 8
// ----- offsets accès mémoire
// ! Type STEV 1 0
    #define OCP_D_LGSEG_1 4
    #define OCP_D_NBSEG_2 8
    #define OCP_D_ADDRS_8 16
// ----- offsets lecteurs
// ! Type STEV 1 0
    #define OCP_L_PERSA_1 2
    #define OCP_L_PERSB_1 3
    #define OCP_L_INDEX_2 4
    #define OCP_L_NMBIT_1 6
    #define OCP_L_BSYNV_1 7
    #define OCP_L_PAM_N_4 8
    #define OCP_L_PAM_U_4 12
    #define OCP_L_DST_N_4 16
    #define OCP_L_DST_U_4 20
// ----- offsets pulseurs
    // ! Type STEV 1 0
    #define OCP_P_ETATIT_1 1
    #define OCP_P_CHARGI_2 8
    #define OCP_P_SEUIL_1 10
    #define OCP_P_BSYNV_1 11 // pulseur : valeur du bloc de boutons, toujours positive (0 a 127), un pulseur n'est jamais inhibiteur
    #define OCP_P_DST_N_4 16
    #define OCP_P_DST_U_4 20
// ----- offsets segments dendritiques
    // ! Type STEV 1 0
    #define OCP_S_TEVOCP_1 1
    #define OCP_S_PSYNA_2 2
    // ! Niveau d'activité 1 4
    // ! Activite 1 5
    #define OCP_S_NBRCH_1 6
    // N/D_1 7
    // #define OCP_S_TDEND_1 7 // type de dendrite : 0 rayonnant, 1 planaire, 2 apical, 3 panier (= offset du potentiel du neurone - 12)
    #define OCP_S_TDEND_1 7 // bits 7-6 : type de dendrite (0 rayonnant, 1 planaire, 2 apical, 3 panier = offset du potentiel du neurone - 12)
                            // bit 5 : libre ; bits 4-0 : etendue (apical : distance entre segments ; planaire/panier : diametre de la zone autour du 1er segment)
    #define DECALAGE_S_TDEND 6 // type de dendrite = octet 7 >> 6
    #define MASQUE_S_ETEND 0x1F // etendue = octet 7 & 0x1F
    #define DENDRITE_RAYONNANT 0
    #define DENDRITE_PLANAIRE 1
    #define DENDRITE_APICAL 2
    #define DENDRITE_PANIER 3
    // ! Charge0 2 8
    #define OCP_S_CHARG1_2 10
    #define OCP_S_CHARG2_2 12
    #define OCP_S_CHARG3_2 14
    #define OCP_S_SVT_N_4 16
    #define OCP_S_SVT_U_4 20
    #define OCP_S_PRSEG_1 24
    #define OCP_S_ORIENT_1 25 // orientation (meme offset et codage que OCP_N_ORIENT_1 du neurone)
// ----- offsets neurones
    // ! Type STEV 1 0
    // ! Niveau d'activité 1 4
    // ! Activite 1 5
    #define OCP_N_CREFR_1 6
    #define OCP_N_BREFR_1 7
    #define OCP_N_SEUIL_1 10
    #define OCP_N_ETRAY_1 11 // etendue des dendrites rayonnantes (demi-arete du cube autour du neurone), valeur directe
    #define OCP_N_PRAYO_1 12
    #define OCP_N_PPLAN_1 13
    #define OCP_N_PAPIC_1 14
    #define OCP_N_PPANI_1 15
                #define OCP_N_DST_N_4 16
                #define OCP_N_DST_U_4 20
    #define OCP_N_PAXON_1 24
    #define OCP_N_ORIENT_1 25
// ----- offsets extensions axonales
    // ! Type STEV 1 0
    #define OCP_E_TEVOE_1 1
    // N/D_2 2
    #define OCP_E_CACTT_1 3
    // ! Niveau d'activité 1 4
    // ! Activite 1 5
    #define OCP_E_BSYNV_1 6
    #define OCP_E_BSYNM_1 7
    #define OCP_E_DST_N_4 8
    #define OCP_E_DST_U_4 12
                // #define OCP_E_ANT_N_4 16 // à supprimer : autre fonctionnement envisage, sans objet (meme offset que SUI)
                // #define OCP_E_ANT_U_4 20 // à supprimer : autre fonctionnement envisage, sans objet (meme offset que SUI)
                #define OCP_E_SUI_N_4 16
                #define OCP_E_SUI_U_4 20
    #define OCP_E_PREXT_1 24
    #define OCP_E_ORIENT_1 25 // orientation (meme codage que le neurone), recopiee du parent a la creation
    // N/D_7 25
// ------------------------- Tailles et offsets utilisateurs
    // taille et offsets dans liste des utilisateurs users : OSU_
    #define TAI_USR_NET 8
    #define OUN_IPAD_4 0
    #define OUN_PORT_2 4
    #define OUN_VIDE_2 6 // non utilisé
// ------------------------- Tailles et offsets pour messages locaux
    // taille et offsets dans portions destinataires dests : OLD_
    #define TAI_LOC_DST 8
    #define OLD_NMSGS_4 0
    #define OLD_POSIT_4 4
    // taille et offsets dans stack en local : OLN_
    #define TAI_LOC_NOT 16
    #define OLN_EMM_4 0
    #define OLN_DST_4 4
    #define OLN_DEMC_4 8
    #define OLN_DEMP_4 12
    // taille et offsets dans blocs en local : OG_
    #define TAI_LOC_MSG 16
    // dans les préambules
    #define OLM_P_DEST_4 0
    #define OLM_P_TAIP_4 4
    // dans les messages
    #define OLM_M_EMM_4 0
    #define OLM_M_DES_4 4
    #define OLM_M_DEMC_4 8
    #define OLM_M_DEMP_4 12
// ------------------------- Tailles et offsets pour envois messages
    // taille et offsets dans liste des utilisateurs users : OSU_
    #define TAI_SND_USR 24
    #define OSU_VIDE_6 0 // non utilisé
    #define OSU_DECM_2 6
    #define OSU_NMES_8 8
    #define OSU_ADRP_8 16
    // taille et offsets dans liste de notes toSendNotesStack : OSN_
    #define TAI_SND_NOT 24
    #define OSN_EMMP_4 0
    #define OSN_EMMU_4 4
    #define OSN_DESP_4 8
    #define OSN_DESU_4 12
    #define OSN_DEMC_4 16
    #define OSN_DEMP_4 20
    // taille et offsets dans liste de messages dans toSendMessagesPacks : OM_ + ./P/M
    #define TAI_SND_MSG 24
    // dans le préambules
    #define OSM_P_IPAD_4 0
    #define OSM_P_PORT_2 4
    #define OSM_P_TAIP_1 6
    // vide de 1
    #define OSM_P_DEST_4 8
    // vide de 4
    #define OSM_P_LOOP_8 16
    // dans les messages
    #define OSM_M_EMMP_4 0
    #define OSM_M_EMMU_4 4
    #define OSM_M_DESP_4 8
    #define OSM_M_DESU_4 12 // inutile car destinataire déjà dans en-tête -> si ? car l'entête disparait lors du traitement ?
    #define OSM_M_DEMC_4 16
    #define OSM_M_DEMP_4 20
// ------------------------- Tailles et offsets pour reception messages
    // taille et offsets dans destinations en réception : ORD_
    #define TAI_RCV_DST 8
    #define ORD_NMSGS_4 0
    #define ORD_POSIT_4 4
    // taille et offsets dans stack en réception : ORN_
    #define TAI_RCV_NOT 24
    #define ORN_EMMP_4 OSM_M_EMMP_4
    #define ORN_EMMU_4 OSM_M_EMMU_4
    #define ORN_DSTP_4 OSM_M_DESP_4
    // #define ORN_DSTU_4 OSM_M_DESU_4 inutile car forcément bon destinataire
    #define ORN_DEMC_4 OSM_M_DEMC_4
    #define ORN_DEMP_4 OSM_M_DEMP_4
    // taille et offsets dans packs en réception receiveMessagesPacks : ORM_
    #define TAI_RCV_MSG 24
    #define ORM_M_DSTP_4 0
    // #define ORM_M_DSTU_4 4 inutile
    #define ORM_M_EMMP_4 8
    #define ORM_M_EMMU_4 12
    #define ORM_M_DEMC_4 16
    #define ORM_M_DEMP_4 20
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- TEXTES ET LISTES
// noms de fichiers
#define INPUT_FILE_NAME "textealire.txt"
#define CERVELET_FILE_NAME "structure.crv"
// noms de fentres
const char* windowClassName = "GraphicWindowClass";
const char* nom_fenetre_a0 = "Types de portions";
const char* nom_fenetre_z1 = "Valeurs du bloc de boutons";
const char* nom_fenetre_e2 = "Charges et chronos";
const char* nom_fenetre_r3 = "Activite et retro-activite";
// pseudo textes
const char* ligne_de_cadre = "####################################################################################################";
const char* ligne_vide = "";
// textes menu d'aides général
const char* help_00 = "All controls with focus on gfx window";
const char* help_01 = "G/H : Console writing (rotate)";
const char* help_02 = "  - This help ";
const char* help_03 = "  - Control help";
const char* help_04 = "  - Point help";
const char* help_11 = "  - Runtime infos";
const char* help_12 = "  - Net work";
const char* help_13 = "  - Ip users";
const char* help_14 = "  - Local flow";
const char* help_15 = "  - Send flow";
const char* help_16 = "  - Receive flow";
const char* help_17 = "  - Target infos";
const char* help_19 = "  - Colors of drawing A";
const char* help_18 = "  - Silent";
// mode de fonctionnement
const char* help_20 = "Operating mode";
const char* help_21 = "  B : Step by step mode (toggle)";
const char* help_22 = "  N : Next step (on step by step mode)";
const char* help_23 = "  P : Quit";
// load and save
const char* help_30 = "Load and save (on step by step mode)";
const char* help_31 = "  I : Load from structure.crv";
const char* help_32 = "  O : Save to structure.crv";
// Flux de messages
const char* help_40 = "Message flow generation";
const char* help_41 = "  K : Local process (toggle)";
const char* help_42 = "  L : Send process (toggle)";
const char* help_43 = "  M : Receive process (toggle)";
// Ciblage portion
const char* help_50 = "Target positionning";
const char* help_51 = "  V : X plus";
const char* help_52 = "  X : X minus";
const char* help_53 = "  C : Y plus";
const char* help_54 = "  D/F : Y minus";
const char* help_55 = "  Q/S : Z plus";
const char* help_56 = "  W : Z minus";
// Traçage fenetre graphique
const char* help_60 = "Graphic drawing";
const char* help_61 = "  A : Type of portions";
const char* help_62 = "  Z : Value of synpases blocs";
const char* help_63 = "  E : Load of portions";
const char* help_64 = "  R : Retro / activity";
const char* help_65 = "  + / - (keypad) : Zoom in / out";
// Legende des couleurs du trace A (types de portions)
const char* help_70 = "Colors of drawing A (Type of portions)";
const char* help_71 = "  Black : empty";
const char* help_72 = "  Red : pulser, reader, extension";
const char* help_73 = "  Light blue : neuron";
const char* help_74 = "  Green 255 : segment radiating (rayonnant)";
const char* help_75 = "  Green 200 : segment planar (planaire)";
const char* help_76 = "  Green 145 : segment apical";
const char* help_77 = "  Green 90 : segment basket (panier)";
const char* help_78 = "  Dark grey : dead segment";
// textes de gestion
char texte_reseau_up[] =                            "Fonctionnalites reseau up (net_Okay) ..";
char texte_mode_maitre[] =                          "Mode maitre > ...............";
char texte_mode_dependant[] =                       "Mode dependant de ...............";
char texte_mode_autonome[] =                        "Mode autonome";
const char* texte_nombre_d_utilisateurs =           "Nombre d utilisateurs : ";
const char* texte_nombre_de_cibles_validees =       "Nombre de cibles validees : ";
const char* texte_nombre_de_cibles_externes =       "Nombre de cibles externes : ";
const char* texte_nombre_de_cibles_nulles =         "Nombre de cibles nulles : ";
const char* texte_nombre_de_cibles_incoherentes =   "Nombre de cibles incoherentes : ";
const char* texte_network_usage =                   "Utilisation reseau % : ";
const char* texte_udp_packet_loss =                 "Perte de paquets udp % : ";
// suivi
const char* texte_numero_de_boucle =                "Numero de boucle longue : ";
const char* texte_numero_main_loop =                "Id de boucle principale : ";
const char* texte_duree_de_boucle =                 "Duree de boucle sur portions : ";
const char* texte_duree_de_posttrait =              "Duree de post traitement : ";
const char* texte_notes_locales_en_exces =          "Cumul notes locales en exces * : ";
const char* texte_erreur_a_voir =                   "Erreur a voir : ";
const char* texte_cpu_usage =                       "Utilisation cpu % : ";
const char* texte_memory_usage =                    "Utilisation memoire % : ";
// Application directe
const char* texte_directs_actifs =                  "Applic. directes actives (do_direct) ..";
const char* texte_remplissage_local =               "Taux de remplissage local % : ";
const char* texte_nombre_de_messages_locaux =       "Nombre de messages locaux : ";
const char* texte_valeur_de_test =                  "------ Valeur de test : ";
// Expédition messages
const char* texte_envois_actifs =                   "Envois reseau actifs (do_send) ........";
const char* texte_remplissage_tosend =              "Taux de remplissage expedition % : ";
const char* texte_flux_a_sortir_sur_pile_0 =        "Flux a sortir sur pile 0 * : ";
const char* texte_flux_a_sortir_sur_pile_1 =        "Flux a sortir sur pile 1 * : ";
const char* texte_nombre_de_messages_a_emettre =    "Nombre de messages a envoyer * : ";
const char* texte_notes_destinataire_inconnu =      "Notes vers utilisateur inconnu : ";
const char* texte_notes_externes_en_exces =         "Cumul notes externes en exces * : ";
// Réception messages
const char* texte_reception_active =                "Reception reseau active (do_recv) .....";
const char* texte_flux_iocp_entrant =               "Flux entrant IOCP * : ";
const char* texte_paquets_udp_refuses =             "Paquets udp refuses : ";
const char* texte_notes_recues_ignorees =           "Notes recues hors limites : ";
const char* texte_tampons_reception_armes =         "Tampons de reception armes : ";
const char* texte_messages_inconnus =               "Messages de code inconnu : ";
const char* texte_flux_entrant_sur_pile_0 =         "Flux entrant sur pile 0 * : ";
const char* texte_flux_entrant_sur_pile_1 =         "Flux entrant sur pile 1 * : ";
const char* texte_nombre_de_messages_acceptes =     "Nombre de message acceptes * : ";
const char* texte_nombre_de_messages_detruits =     "Nombre de message detruits * : ";
const char* texte_remplissage_received =            "Taux de remplissage reception % : ";
const char* texte_socket_queue_usage =              "Utilisation file socket % : ";
// détail de portion
const char* portions_nonu_text =                    "Non utilise : ";
const char* portions_nnux_text =                    "Non utilise ........................ x ";
const char* portions_ind1_text =                    "Indefini 1 octet : ";
const char* portions_ind2_text =                    "Indefini 2 octets : ";
const char* portions_ind4_text =                    "Indefini 4 octets : ";
const char* portions_ind8_text =                    "Indefini 8 octets : ";
const char* portions_numr_text =                    "Numero de la portion : ";
const char* texte_position__x =                     "Abscisse x : ";
const char* texte_position__y =                     "Ordonnee y : ";
const char* texte_position__z =                     "Profondeur z : ";
// textes types de portions
const char* portions_type_text = "Type de portion : ";
const char* portions_typeD_text = "Type de portion / Data : ";
const char* portions_typeL_text = "Type de portion / Lecteur : ";
const char* portions_typeP_text = "Type de portion / Pulseur : ";
const char* portions_typeS_text = "Type de portion / Segment : ";
const char* portions_typeN_text = "Type de portion / Neurone : ";
const char* portions_typeE_text = "Type de portion / Extension : ";
// textes details communs
const char* portions_octt_text = "Octet simple : ";
const char* portions_actv_text = "Activite propre : ";
const char* portions_chrg_text = "Charge actuelle : ";
const char* portions_chrs_text = "Seuil charge : ";
const char* portions_cref_text = "Compteur refractaire : ";
const char* portions_bref_text = "Base refractaire : ";
const char* portions_blcv_text = "Valeur du bloc de boutons : ";
const char* portions_blcp_text = "Masse du bloc de boutons : ";
const char* portions_dstn_text = "Portion de destination : ";
const char* portions_dstu_text = "Utilisateur destination : ";
const char* portions_ctac_text = "Compteur temporel d activite : ";
const char* portions_ntac_text = "Niveau temporel d activite : ";
const char* portions_devo_text = "Decompte d evolution : ";
// specifiques portions data
const char* portions_adrs_text = "Adresse source : ";
const char* portions_tseg_text = "Taille des segments : ";
const char* portions_nseg_text = "Nombre de segments : ";
// specifiques lecteurs
const char* portions_idxl_text = "Index de lecture : ";
const char* portions_bitl_text = "Numero de bit a lire : ";
const char* portions_prsa_text = "Persistance actuelle : ";
const char* portions_prsb_text = "Persistance de base : ";
const char* portions_pamm_text = "Portion d acces memoire : ";
// specifiques pulseurs
const char* portions_chro_text = "Chrono actuel : ";
const char* portions_etat_text = "Etat interne : ";
const char* portions_chrl_text = "Limite chrono : ";
const char* portions_psyn_text = "Potentiel synaptique restant : ";
const char* portions_pseg_text = "Potentiel segments restants : ";
const char* portions_pext_text = "Potentiel extensions restantes : ";
// spécifiques neurones
const char* portions_ornt_text = "Orientation developpements : ";
const char* portions_tden_text = "Type de dendrite (0R 1Pl 2A 3Pa) : ";
const char* portions_eten_text = "Etendue dendrite : ";
const char* portions_pray_text = "Potentiel rayonnant : ";
const char* portions_ppla_text = "Potentiel planaire : ";
const char* portions_papi_text = "Potentiel apical : ";
const char* portions_ppan_text = "Potentiel panier : ";
const char* portions_etry_text = "Etendue rayonnant : ";
const char* portions_paxo_text = "Potentiel axonal : ";
// spécifiques extensions
// const char* portions_antn_text = "Antecedant numero portion : "; // remplace par portions_suin_text (OCP_E_ANT_* supprimes)
// const char* portions_antu_text = "Antecedant utilisateur : ";
const char* portions_suin_text = "Extension suivante portion : ";
const char* portions_suiu_text = "Extension suivante utilisateur : ";
/* Textes d erreurs
    ; texte d'erreurs
        texte_erreur_WsaStartup: db 'ERROR : Echec init reseau', 0
        texte_erreur_creationSocket: db 'ERROR : Echec creation socket', 0
        texte_erreur_sendTo: db 'ERROR : Echec envoi message', 0
        texte_erreur_closeSocket: db 'ERROR : Echec cloture socket', 0
    ; textes divers
        texte_chargement: db 'Chargement', 0
        texte_sauvegarde: db 'Sauvegarde', 0
        texte_erreur_longueur: db 'Erreur : longueur differente', 0
        texte_chargement_ok: db 'Ok : chargement effectue', 0
        texte_sauvegarde_ok: db 'Ok : sauvegarde effectue', 0
    ; textes de détail des portions
    */
    /* table d'exploration
        explorT0_x: db   0
        explorT1_x: db   1,  1,  0, -1, -1, -1,  0,  1
        explorT2_x: db   2,  2,  2,  1,  0, -1, -2, -2, -2, -2, -2, -1,  0,  1,  2,  2

        explorT0_y: db   0
        explorT1_y: db   0,  1,  1,  1,  0, -1, -1, -1
        explorT2_y: db   0,  1,  2,  2,  2,  2,  2,  1,  0, -1, -2, -2, -2, -2, -2, -1
        */
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- VARIABLES GLOBALES
// structures
    // portions 3d
    typedef struct {
        uint16_t x;
        uint16_t y;
        uint16_t z;
    } prt_xyz;
    // sockaddr_in
    typedef struct sockaddr_in sockaddr_in_t;
    // IOCP_UDP_PACKET
    typedef struct {
        OVERLAPPED incomeOverlapped;
        WSABUF incomeWsaBuffer;
        char incomeBuffer[2048];
        sockaddr_in_t incomeClientAddress;
        int incomeAddressLen;
        volatile LONG arme; // 1 = reception en attente (WSARecvFrom pose), 0 = tampon en traitement ou perdu
    } IOCP_UDP_PACKET;
    // tables de correspondances
    __declspec(align(8)) uint8_t transTab_u7_log_to_u8[256] = { 255 };
    static const uint8_t intensiteVertDendrite[4] = { 255, 200, 145, 90 }; // page 1 : intensite du vert selon le type de dendrite (rayonnant, planaire, apical, panier)
    __declspec(align(8)) uint8_t transTab_u15_log_to_u8[32768] = { 255 };
    __declspec(align(8)) uint8_t transTab_u16_log_to_u8[65536] = { 255 };
    // pour initialisation cerveau
    prt_xyz pxyz_null = { 0, 0, 0 };
// gestion
    uint8_t mode_pas_a_pas = 1;
    uint8_t modeTracage = 2;
    uint8_t zoomGraphique = 1; // zoom de la partie graphique : 1, 2, 4, 8 ou 16 (touches + et - du pave numerique), quart de zone contenant le point de lecture
    // uint16_t visualize_x = 435;
    // uint16_t visualize_y = 15;
    // uint16_t visualize_x = 400; // debut de la chaine de test de la retroactivite (pulseur)
    uint16_t visualize_x = 390; // debut de la chaine de test (pulseur), decalee de 10 vers la gauche
    uint16_t visualize_y = 200;
    uint16_t visualize_z = 0;
    uint8_t affichageConsole = 1;
// fenetre graphique
    HANDLE instanceHandle = NULL;
    HWND gWindowHandle = NULL;
    // BITMAPINFO bitmapInfo; // jamais lu : WM_PAINT cree son propre BITMAPINFO et sa DIB
    // uint8_t* bitmapData = NULL; // jamais lu : alloue et mis a zero pour rien
// lecture fichier texte
    uint8_t* rawData_Texte = NULL;
    uint16_t longueur_Texte = 0;
// ecritures console
    char ligneAEcrire[LONGUEUR_LIGNES + 1];
// decompte du temps et des cycles
    clock_t debut_cycle;
    clock_t fin_cycle;
    uint64_t duree_cycle;
    clock_t timer_avant_rapides;
    clock_t timer_en_fin_de_rapides;
    uint64_t duree_cumul_des_rapides;
    clock_t timer_avant_moyennes;
    clock_t timer_en_fin_de_moyennes;
    uint64_t duree_cumul_des_moyennes;
// tables moteur
    // cervelet
    __declspec(align(8)) uint8_t crvDatas[DIMENSION_Z][DIMENSION_Y][DIMENSION_X][TAI_CRVPS];
    // reseau
    __declspec(align(8)) uint8_t netUsers[MAX_NBR_USERS][TAI_USR_NET] = { 0 };
    // notes pour application locale
    int localStackToFill = 0;
    uint32_t localStackIndex[2];
    __declspec(align(8)) uint8_t localDests[2][NBR_CRVPS][TAI_LOC_DST];
    __declspec(align(8)) uint8_t localNotesStack[2][LCL_STACK_SIZE][TAI_LOC_NOT];
    __declspec(align(8)) uint8_t localMessagesPacks[LCL_PACKS_SIZE][TAI_LOC_MSG];
    // notes à envoyer vers un autre cervelet
    int toSendStackToFill = 0;
    uint32_t toSendStackIndex[2] = { 0 };
    __declspec(align(8)) uint8_t toSendUsers[2][MAX_NBR_USERS][TAI_SND_USR];
    __declspec(align(8)) uint8_t toSendNotesStack[2][SND_STACK_SIZE][TAI_SND_NOT];
    __declspec(align(8)) uint8_t toSendMessagesPacks[SND_PACKS_SIZE][TAI_SND_MSG];
    // notes reçues pour application locale
    __declspec(align(8)) uint8_t receiveDests[NBR_CRVPS][TAI_LOC_DST];
    int receiveStackToFill = 0;
    uint32_t receiveStackIndex[2] = { 0 };
    __declspec(align(8)) uint8_t receiveNotesStack[2][RCV_STACK_SIZE][TAI_RCV_NOT]; // utiliser aussi le tas ?
    __declspec(align(8)) uint8_t receiveMessagesPacks[RCV_PACKS_SIZE][TAI_RCV_MSG];
// Pour les threads
    // Boucles
    uint64_t main_loop_id = 0;
    uint64_t numero_de_boucle_lente = 0;
    uint64_t dureeDePostTraitement;
    uint64_t ciblesValidees;
    uint64_t ciblesExternes;
    uint64_t erreurCibleNulle;
    uint64_t erreurCibleIncoherente;
    // Reseau
    BOOL net_Okay;
    BOOL net_Server;
    BOOL net_Client;
    BOOL net_Linked = FALSE;
    WSADATA wsaDataStruct;
    char my_ip_string[INET_ADDRSTRLEN] = { 0 };
    uint32_t my_ip_address;
    DWORD my_if_index = 0; // numero de la carte reseau de my_ip_address (pour GetIfEntry dans rafraichir_les_stats_systeme)
    char* master_ip_string = NULL;
    uint32_t master_ip_address;
    ULONG masterIpAddr = 0; // adresse IP du maitre (format reseau), pour le recalage des numeros de boucle
    volatile LONG64 recalageLoopId = -1; // numero de boucle du maitre a reprendre (-1 = rien a faire)
    // Utilisateurs
    uint16_t nombreDUtilisateurs;
    uint32_t uid_me_0;
    uint32_t uid_mine;
    // uint32_t PackId_1;
    // uint32_t PackId_2;
// Suivi
    uint64_t valeurDeTest = 0; // pour info
    // Process thread
    HANDLE processThreadHandle;
    HANDLE startProcessEventHandle;
    HANDLE processEndedEventHandle;
    uint64_t cumulNotesATraiter;
    uint64_t cumulNotesLocalesEnExces;
    uint64_t cumulNotesExternesEnExces = 0; // notes a envoyer refusees faute de place (pile ou destinataire plein)
    uint64_t cumulNotesDestinataireInconnu = 0; // notes a envoyer vers un utilisateur >= nombreDUtilisateurs (refusees)
    uint64_t remplissagePacksLocaux = 0;
    uint64_t remplissagePacksToSend = 0;
    // pour Application directe
    BOOL do_direct;
    HANDLE directThreadHandle;
    HANDLE startDirectEventHandle;
    HANDLE directEndedEventHandle;
    // pour SendThread
    BOOL do_send;
    HANDLE sendThreadHandle;
    sockaddr_in_t toDestSockAddr = { 0 };
    SOCKET sendSocketHandle;
    HANDLE sendStartEventHandle;
    HANDLE sendEndedEventHandle;
    // pour incomeThread
    BOOL do_recv;
    HANDLE incomeIocpHandle;
    SOCKET incomeSocketHandle;
    CRITICAL_SECTION incomeCriticalSection;
    uint64_t refusedUdp = 0;
    uint64_t notesRecuesIgnorees = 0; // notes UDP avec portion ou utilisateur hors limites (ReceiveThread seul)
    uint64_t cumulMessagesInconnus = 0; // notes dont le code de demande n'est pas traite par doApplicate
    #define NBR_TAMPONS_RECEPTION 10
    IOCP_UDP_PACKET* incomePackets[NBR_TAMPONS_RECEPTION]; // tampons de reception IOCP (pour suivi de leur etat)
    // pour ReceiveThread
    HANDLE receiveThreadHandle;
    HANDLE receiveStartEventHandle;
    HANDLE receiveFinishedEventHandle;
    int udp_packet_loss_percent = 0;
    int cpu_usage_percent = 0;
    int socket_queue_usage_percent = 0;
    int memory_usage_percent = 0;
    int network_usage_percent = 0;
    uint64_t remplissagePacksReceived = 0; // taux de remplissage de la pile de réception
    uint64_t cumulFluxIOCPEntrant = 0; // pour info
    uint64_t cumulMessagesAcceptes = 0; // pour info
    uint64_t cumulMessagesDetruits = 0; // pour info
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- FONCTIONS PROTOTYPES
// fichiers et donnees
void find_first_active_ipv4();
int read_input_file();
void initialize_data();
uint32_t pgcd(uint32_t a, uint32_t b);
uint32_t ppcm(uint32_t a, uint32_t b);
// console
void ecrire_ligne_4(HANDLE consoleHandle, const char* texte, int64_t nombre, SHORT positionX, SHORT positionY);
void ecrire_messages_console();
void CleanupConsole();
// creation intiale de reseaux
void sub_creer_portion_datasource_4(prt_xyz port, uint64_t addr, uint16_t nmbr, uint8_t larg);
void sub_creer_reseau(prt_xyz port, uint8_t type, prt_xyz ante, uint32_t usuiv, prt_xyz suiv, uint32_t usucc, prt_xyz succ, uint16_t nb_x, uint16_t nb_y, uint16_t nb_z, char pas);
// pour portions
void verifier_portions();
void ajouter_note(uint32_t dmdr_usr, uint32_t dmdr_prt, uint32_t demande, uint32_t parametre, uint32_t dest_usr, uint32_t dest_prt);
// fenetre graphique
int enregistrer_classe_de_fenetre(HINSTANCE hInstance);
int creer_fenetre_graphique(HINSTANCE hInstance);
LRESULT CALLBACK WindowProc(HWND windowHandle, UINT uMsg, WPARAM wParam, LPARAM lParam);
int initialiser_le_bitmap();
void retracer_la_fenetre();
// communication reseau
DWORD WINAPI ProcessThread(LPVOID param);
DWORD WINAPI DirectThread(LPVOID param);
DWORD WINAPI SendThread(LPVOID param);
void InitIncomeIocp();
void PostIncomeRecv(IOCP_UDP_PACKET* packet);
DWORD WINAPI FillingThread(LPVOID param);
DWORD WINAPI ReceiveThread(LPVOID param);
uint32_t doApplicate(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p);
void rafraichir_les_stats_systeme(SOCKET sock);
// conversion
uint32_t xyz_to_u32(prt_xyz id);
prt_xyz u32_to_xyz(uint32_t num);
#pragma endregion
#pragma region // ------------------------------------------------------------------------- MAIN + VALEURS DE BASE
int main(int argc, char* argv[]) {

    // infos/tests gpu+cuda
    printf("=========================================\n");
    info_gpu();

    /*
    printf("=========================================\n");
    basic_test_gpu();
    printf("=========================================\n");
    init_cuda();
    printf("=========================================\n");
    run_test();
    printf("Test termine.\n");
    */

    printf("=========================================\n");
    // Informations préliminaires
    printf("Cervelet size : %zu Mo \n",
        sizeof(crvDatas) / 1024 / 1024);
    printf("Local work sizes : %zu+%zu+%zu+%zu+%zu Mo \n",
        sizeof(localDests[0]) / 1024 / 1024,
        sizeof(localDests[1]) / 1024 / 1024,
        sizeof(localNotesStack[0]) / 1024 / 1024,
        sizeof(localNotesStack[1]) / 1024 / 1024,
        sizeof(localMessagesPacks) / 1024 / 1024);
    printf("Send sizes : %zu+%zu+%zu+%zu+%zu+%zu Mo \n",
        sizeof(netUsers) / 1024 / 1024,
        sizeof(toSendUsers)[0] / 1024 / 1024,
        sizeof(toSendUsers)[1] / 1024 / 1024,
        sizeof(toSendNotesStack[0]) / 1024 / 1024,
        sizeof(toSendNotesStack[1]) / 1024 / 1024,
        sizeof(toSendMessagesPacks) / 1024 / 1024);
    printf("Receive sizes : %zu+%zu+%zu+%zu Mo \n",
        sizeof(receiveDests) / 1024 / 1024,
        sizeof(receiveNotesStack[0]) / 1024 / 1024,
        sizeof(receiveNotesStack[1]) / 1024 / 1024,
        sizeof(receiveMessagesPacks) / 1024 / 1024);
    // parametrage
    uid_me_0 = 0; // pour application locale
    uid_mine = 1; // utilisateur
    // PackId_1 = 3; // destinataire de paquets de 2 messages
    // LoopBack = 65000; // destinataire de paquets de 1 message
    // mise à 0 des données
    initialize_data(); // Initialiser la structure de portions
    // instance
    instanceHandle = GetModuleHandleA(NULL); // récupération du handle d'instance
    // #------------------------------------------------------------------------- CREATION FENETRE ET ASSOCIES
    // Creer et enregistrer la classe de fenetre
    if (!enregistrer_classe_de_fenetre(instanceHandle)) {
        printf("Echec de l'enregistrement de la classe de fenetre");
        return EXIT_FAILURE;
    }
    // Creer la fenetre graphique
    if (!creer_fenetre_graphique(instanceHandle)) {
        printf("Echec de la creation de la fenetre graphique");
        return EXIT_FAILURE;
    }
    ShowWindow(gWindowHandle, SW_SHOWNORMAL);
    if (!UpdateWindow(gWindowHandle)) {
        printf("Rafraichissement de la fenetre graphique non fonctionnel");
        return EXIT_FAILURE;
    }
    // Initialiser le bitmap pour le tracage
    if (!initialiser_le_bitmap()) {
        printf("Impossible d'initialiser le bitmap");
        return EXIT_FAILURE;
    }
    // Lire le fichier d'entrée
    if (!read_input_file()) {
        printf("Impossible d'ouvrir le fichier d'entrée texte");
        return EXIT_FAILURE;
    }
#pragma endregion
#pragma region // ------------------------------------------------------------------------- INITIALISATION DU CERVEAU
    uint32_t uid_standard = uid_me_0;
    uint32_t uid_external = uid_mine;
    uint32_t uid_not_used = -1;
    //
    uint64_t adresse;
    prt_xyz pxyz_srce; // local
    prt_xyz pxyz_port;
    prt_xyz pxyz_suiv; // local
    prt_xyz pxyz_dest;
    // ; =============================================== COUCHE 0 (Data, Lecteurs, Pulseurs)
    // ; --------------- source de données texte en 1,0,0 POSITION IMPERATIVE => pour chargement de structure.crv
    pxyz_port = (prt_xyz){ 1, 0, 0 };
    adresse = (uint64_t)(uintptr_t)rawData_Texte;
    sub_creer_portion_datasource_4(pxyz_port, adresse, longueur_Texte, 1);
    /*
    // ; --------------- réseau de lecteurs à gauche ->1
    pxyz_port = (prt_xyz){ 5, 5, 0 };
    pxyz_srce = (prt_xyz){ 1, 0, 0 };
    pxyz_dest = (prt_xyz){ 5, 5, 1 };
    sub_creer_reseau(pxyz_port, TYPE_LECTEUR, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 250, 200, 1, 1);
    // ; --------------- réseau de pulseurs à droite ->1
    pxyz_port = (prt_xyz){ 260, 45, 0 };
    pxyz_dest = (prt_xyz){ 260, 45, 1 };
    sub_creer_reseau(pxyz_port, TYPE_PULSEUR, pxyz_null, pxyz_null, uid_standard, pxyz_dest, 250, 210, 1, 1);
    */


    // ; =============================================== CHAINE DE TESTS SUR COUCHE UNIQUE - VIA INTERNE / EXTERNE
    uint16_t test_pos = 5;
    uint32_t uid_worktest = uid_standard;
    for (int key = 0; key < 2; key++) {
        // ; --------------- pulseurs
        pxyz_port = (prt_xyz){ 270, test_pos, 0 };
        pxyz_srce = (prt_xyz){ 1, 0, 0 };
        pxyz_dest = (prt_xyz){ 490, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_PULSEUR,           pxyz_srce,      uid_not_used, pxyz_null,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; --------------- lecteurs
        pxyz_port = (prt_xyz){ 290, test_pos, 0 };
        pxyz_srce = (prt_xyz){ 1, 0, 0 };
        pxyz_dest = (prt_xyz){ 310, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_LECTEUR,           pxyz_srce,      uid_not_used, pxyz_null,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; --------------- segments dendritiques
        pxyz_port = (prt_xyz){ 310, test_pos, 0 };
        pxyz_dest = (prt_xyz){ 330, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET,   pxyz_null,      uid_not_used, pxyz_null,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; ------------- neurones de réception
        pxyz_port = (prt_xyz){ 330, test_pos, 0 };
        pxyz_suiv = (prt_xyz){ 350, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET,   pxyz_null,      uid_worktest, pxyz_suiv,    uid_not_used, pxyz_null, 15, 15, 1, 1);
        // ; --------------- extensions axonales
        pxyz_port = (prt_xyz){ 350, test_pos, 0 };
        pxyz_suiv = pxyz_null;
        pxyz_dest = (prt_xyz){ 370, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_null,      uid_worktest, pxyz_suiv,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; --------------- neurones finales
        pxyz_port = (prt_xyz){ 370, test_pos, 0 };
        pxyz_suiv = (prt_xyz){ 390, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET,   pxyz_null,      uid_worktest, pxyz_suiv,    uid_not_used, pxyz_null, 15, 15, 1, 1);
        // ; --------------- extensions axonales
        pxyz_port = (prt_xyz){ 390, test_pos, 0 };
        pxyz_suiv = (prt_xyz){ 410, test_pos, 0 };
        pxyz_dest = (prt_xyz){ 430, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_null,      uid_worktest, pxyz_suiv,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; --------------- extensions axonales
        pxyz_port = (prt_xyz){ 410, test_pos, 0 };
        pxyz_suiv = pxyz_null;
        pxyz_dest = (prt_xyz){ 430, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_null,      uid_worktest, pxyz_suiv,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; --------------- segments dendritiques
        pxyz_port = (prt_xyz){ 430, test_pos, 0 };
        pxyz_dest = (prt_xyz){ 450, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET, pxyz_null,        uid_not_used, pxyz_null,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; --------------- segments dendritiques
        pxyz_port = (prt_xyz){ 450, test_pos, 0 };
        pxyz_dest = (prt_xyz){ 470, test_pos, 0 };
        sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET, pxyz_null,        uid_not_used, pxyz_null,    uid_worktest, pxyz_dest, 15, 15, 1, 1);
        // ; ------------- neurones de réception
        pxyz_port = (prt_xyz){ 470, test_pos, 0 };
        pxyz_suiv = pxyz_null;
        sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null,        uid_worktest, pxyz_suiv,    uid_not_used, pxyz_null, 15, 15, 1, 1);
        // ; ------------- neurones de réception pulseurs initiaux
        pxyz_port = (prt_xyz){ 490, test_pos, 0 };
        pxyz_suiv = pxyz_null;
        sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null, uid_worktest, pxyz_suiv, uid_not_used, pxyz_null, 15, 15, 1, 1);

        // CHANGEMENT DES PARAMETRES
        test_pos = 25;
        uid_worktest = uid_external;
    }
    // ; =============================================== CHAINE DE TEST DE LA RETROACTIVITE (y = 200, z = 0)
    // pulseur -> neurone 1 -> extension -> segment 1 -> segment 2 -> neurone 2 (reseaux d'un seul element)
#if 0 // ancienne position de la chaine de test (x = 400 a 405), decalee de 10 vers la gauche (x = 390 a 395)
    pxyz_port = (prt_xyz){ 400, 200, 0 };
    pxyz_dest = (prt_xyz){ 401, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_PULSEUR,           pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 401, 200, 0 };
    pxyz_suiv = (prt_xyz){ 402, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET,   pxyz_null, uid_standard, pxyz_suiv, uid_not_used, pxyz_null, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 402, 200, 0 };
    pxyz_dest = (prt_xyz){ 403, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_null, uid_standard, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 403, 200, 0 };
    pxyz_dest = (prt_xyz){ 404, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET,   pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 404, 200, 0 };
    pxyz_dest = (prt_xyz){ 405, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET,   pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 405, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET,   pxyz_null, uid_standard, pxyz_null, uid_not_used, pxyz_null, 1, 1, 1, 1);
    // reglages specifiques de la chaine de test
    // ATTENTION : ce n'est PAS la methode normale de creation. Ecriture directe dans crvDatas, uniquement pour ce test,
    // car sub_creer_reseau impose les reglages standard (seuil pulseur 11, seuil neurone 8, refractaire 15).
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 400, 200, 0 }), OCP_P_SEUIL_1) = 7; // 127, +100 par cycle : 1 cycle sur 2
    FOR_S8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 400, 200, 0 }), OCP_P_BSYNV_1) = 8; // surcharge 6 ou 8
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 401, 200, 0 }), OCP_N_SEUIL_1) = 4; // 15 : toutes les 2 pulsions
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 401, 200, 0 }), OCP_N_BREFR_1) = 8; // > duree de la ligne : pas de reactivation pendant l'attente de retroaction
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 402, 200, 0 }), OCP_NIVACTMP_1) = 8; // plus utile : la duree est lue dans le TAC de la destination // duree de la ligne ecrite a la main (= TAC du segment 403 + 1 = 7 + 1 ; lecture du TAC au branchement pas encore codee)
    FOR_S8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 402, 200, 0 }), OCP_E_BSYNV_1) = 110; // valeur de bloc de depart basse pour voir l'apprentissage
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_SEUIL_1) = 1; // 1 : a chaque reception
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_BREFR_1) = 1;
    // neurone 405 en developpement (etat 01) pour tester la pousse des dendrites
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_TYPESTEV_1) = TYPE_NEURONE_PARTIEL;
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_ORIENT_1) = 0x10; // dx = +1 (pousse vers x > 405), dy = dz = 0
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_ORIENT_1) = 0x04; // dy = +1 : apical vers y < 200, planaire devant (y = 201), panier derriere (y = 199), hors de la chaine en x
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PRAYO_1) = 3; // rayonnant : 3 segments voisins
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PPLAN_1) = (1 << 5) | 4; // planaire : n = 1 (potentiel 2), etendue 4
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PAPIC_1) = (3 << 5) | 4; // apical : n = 3 (potentiel 14), etendue 4 (un segment tous les 4)
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PPANI_1) = (0 << 5) | 6; // panier : n = 0 (potentiel 0), etendue 6
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PRAYO_1) = 8; // rayonnant : 8 segments voisins
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PPLAN_1) = (3 << 5) | 8; // planaire : n = 3 (potentiel 14), etendue 8 (plan y-z, rayon 4)
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PAPIC_1) = (4 << 5) | 3; // apical : n = 4 (potentiel 30), etendue 3 (un segment tous les 3, jusque vers x = 498)
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PPANI_1) = (3 << 5) | 6; // panier : n = 3 (potentiel 14), etendue 6 (cube de rayon 3)
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PRAYO_1) = 8; // rayonnant : 8 segments
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_ETRAY_1) = 3; // rayonnant : dans un cube de demi-arete 3 autour du neurone
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PPLAN_1) = (3 << 5) | 4; // planaire : n = 3 (potentiel 14), 1er segment en (405, 201), carre de demi-cote 4 (plan x-z)
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PAPIC_1) = (4 << 5) | 3; // apical : n = 4 (potentiel 30), un segment tous les 3, a l'oppose de dy = +1 (jusque vers y = 107)
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 405, 200, 0 }), OCP_N_PPANI_1) = (3 << 5) | 3; // panier : n = 3 (potentiel 14), 1er segment en (405, 199), demi-cube de demi-arete 3 vers y < 199
#endif
    pxyz_port = (prt_xyz){ 390, 200, 0 };
    pxyz_dest = (prt_xyz){ 391, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_PULSEUR,           pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 391, 200, 0 };
    pxyz_suiv = (prt_xyz){ 392, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET,   pxyz_null, uid_standard, pxyz_suiv, uid_not_used, pxyz_null, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 392, 200, 0 };
    pxyz_dest = (prt_xyz){ 393, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_null, uid_standard, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 393, 200, 0 };
    pxyz_dest = (prt_xyz){ 394, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET,   pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 394, 200, 0 };
    pxyz_dest = (prt_xyz){ 395, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET,   pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 395, 200, 0 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET,   pxyz_null, uid_standard, pxyz_null, uid_not_used, pxyz_null, 1, 1, 1, 1);
    // reglages specifiques de la chaine de test
    // ATTENTION : ce n'est PAS la methode normale de creation. Ecriture directe dans crvDatas, uniquement pour ce test,
    // car sub_creer_reseau impose les reglages standard (seuil pulseur 11, seuil neurone 8, refractaire 15).
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 390, 200, 0 }), OCP_P_SEUIL_1) = 7; // 127, +100 par cycle : 1 cycle sur 2
    FOR_S8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 390, 200, 0 }), OCP_P_BSYNV_1) = 8; // surcharge 6 ou 8
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 391, 200, 0 }), OCP_N_SEUIL_1) = 4; // 15 : toutes les 2 pulsions
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 391, 200, 0 }), OCP_N_BREFR_1) = 8; // > duree de la ligne : pas de reactivation pendant l'attente de retroaction
    FOR_S8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 392, 200, 0 }), OCP_E_BSYNV_1) = 110; // valeur de bloc de depart basse pour voir l'apprentissage
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_SEUIL_1) = 1; // 1 : a chaque reception
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_BREFR_1) = 1;
    // neurone 395 en developpement (etat 01) pour tester la pousse des dendrites
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_TYPESTEV_1) = TYPE_NEURONE_PARTIEL;
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_ORIENT_1) = 0x04; // dy = +1 : apical vers y < 200, planaire devant (y = 201), panier derriere (y = 199), hors de la chaine en x
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_PRAYO_1) = 8; // rayonnant : 8 segments
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_ETRAY_1) = 3; // rayonnant : dans un cube de demi-arete 3 autour du neurone
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_PPLAN_1) = (3 << 5) | 4; // planaire : n = 3 (potentiel 14), 1er segment en (395, 201), carre de demi-cote 4 (plan x-z)
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_PAPIC_1) = (4 << 5) | 3; // apical : n = 4 (potentiel 30), un segment tous les 3, a l'oppose de dy = +1 (jusque vers y = 107)
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 395, 200, 0 }), OCP_N_PPANI_1) = (3 << 5) | 3; // panier : n = 3 (potentiel 14), 1er segment en (395, 199), demi-cube de demi-arete 3 vers y < 199
    // extension 392 en developpement (etat 01) pour tester la pousse des extensions filles
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 392, 200, 0 }), OCP_TYPESTEV_1) = TYPE_EXTENSION_PARTIEL;
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 392, 200, 0 }), OCP_E_PREXT_1) = 4; // 4 filles, vers la droite, autour de x = 398, 404, 410, 416 (a +/- 1 pres sur chaque axe)
    // FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 392, 200, 0 }), OCP_E_ORIENT_1) = 0x0C; // dy = -1 : vers le haut de l'ecran, le long de la chaine apicale du neurone 395
    FOR_U8_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 392, 200, 0 }), OCP_E_ORIENT_1) = 0x10; // dx = +1 : vers la droite
    // petite chaine cible (segment 410 -> segment 411 -> neurone 412, en y = 202) pour tester le branchement de la 3e fille de l'extension 392
    // (en y = 202 et non 200 pour ne pas occuper la case visee par la 3e fille, autour de x = 410)
    pxyz_port = (prt_xyz){ 410, 202, 0 };
    pxyz_dest = (prt_xyz){ 411, 202, 0 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET,   pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 411, 202, 0 };
    pxyz_dest = (prt_xyz){ 412, 202, 0 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET,   pxyz_null, uid_not_used, pxyz_null, uid_standard, pxyz_dest, 1, 1, 1, 1);
    pxyz_port = (prt_xyz){ 412, 202, 0 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET,   pxyz_null, uid_standard, pxyz_null, uid_not_used, pxyz_null, 1, 1, 1, 1);
    // ATTENTION : ce n'est PAS la methode normale. Ecriture directe du PSYNA (sub_creer_reseau le met a 0),
    // pour qu'il soit >= |bloc de boutons| des filles (127) et permette le branchement
    FOR_U16_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 410, 202, 0 }), OCP_S_PSYNA_2) = 300;
    FOR_U16_TO(crvDatas, TAI_CRVPS, xyz_to_u32((prt_xyz){ 411, 202, 0 }), OCP_S_PSYNA_2) = 300;

    /*

    // ; =============================================== CREATIONS PAR RESEAUX (couches 1 à 31)
    // ; -------------------------------------------------------------------------------- Pile simple
    // ; 1 --------------- réseau de neurones
    pxyz_port = (prt_xyz){ 5, 5, 1 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_null, 505, 250, 1, 1);
    // ; 2 --------------- réseau d'extensions axonales 1-> ->3
    pxyz_port = (prt_xyz){ 5, 5, 2 };
    pxyz_srce = (prt_xyz){ 5, 5, 1 };
    pxyz_dest = (prt_xyz){ 5, 5, 3 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; 3 --------------- réseau de segments dendritiques ->4
    pxyz_port = (prt_xyz){ 5, 5, 3 };
    pxyz_dest = (prt_xyz){ 5, 5, 4 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; 4 --------------- réseau de neurones
    pxyz_port = (prt_xyz){ 5, 5, 4 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_null, 505, 250, 1, 1);
    // ; -------------------------------------------------------------------------------- Diffusion 2x2
        // ; 5 --------------- réseau d'extensions axonales 4-> ->9
    pxyz_port = (prt_xyz){ 5, 5, 5 };
    pxyz_srce = (prt_xyz){ 5, 5, 4 };
    pxyz_dest = (prt_xyz){ 5, 5, 9 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 504, 249, 1, 1);
    // ; 6 --------------- réseau d'extensions axonales 4-> ->9
    pxyz_port = (prt_xyz){ 5, 5, 6 };
    pxyz_srce = (prt_xyz){ 5, 5, 4 };
    pxyz_dest = (prt_xyz){ 5, 6, 9 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 504, 249, 1, 1);
    // ; 7 --------------- réseau d'extensions axonales 4-> ->9
    pxyz_port = (prt_xyz){ 5, 5, 7 };
    pxyz_srce = (prt_xyz){ 5, 5, 4 };
    pxyz_dest = (prt_xyz){ 6, 5, 9 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 504, 249, 1, 1);
    // ; 8 --------------- réseau d'extensions axonales 4-> ->9
    pxyz_port = (prt_xyz){ 5, 5, 8 };
    pxyz_srce = (prt_xyz){ 5, 5, 4 };
    pxyz_dest = (prt_xyz){ 6, 6, 9 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 504, 249, 1, 1);
    // ; -------------------------------------------------------------------------------- Neurones simples
        // ; 9 --------------- réseau de neurones
    pxyz_port = (prt_xyz){ 5, 5, 9 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_null, 505, 250, 1, 1);
    // ; -------------------------------------------------------------------------------- Diffusion 3x3
        // ; 10 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 10 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 5, 5, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 11 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 11 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 5, 6, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 12 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 12 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 5, 7, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 13 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 13 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 6, 5, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 14 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 14 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 6, 6, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 15 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 15 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 6, 7, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 16 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 16 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 7, 5, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 17 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 17 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 7, 6, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; 18 --------------- réseau d'extensions axonales 9-> ->19
    pxyz_port = (prt_xyz){ 5, 5, 18 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 7, 7, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 503, 248, 1, 1);
    // ; -------------------------------------------------------------------------------- Pile minimale
        // ; 19 --------------- réseau de neurones
    pxyz_port = (prt_xyz){ 5, 5, 19 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_null, 505, 250, 1, 1);
    // ; 20 --------------- réseau d'extensions axonales 19-> ->21
    pxyz_port = (prt_xyz){ 5, 5, 20 };
    pxyz_srce = (prt_xyz){ 5, 5, 19 };
    pxyz_dest = (prt_xyz){ 5, 5, 21 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; -------------------------------------------------------------------------------- Chaine dendritique
        // ; 21 --------------- réseau de segments dendritiques ->22
    pxyz_port = (prt_xyz){ 5, 5, 21 };
    pxyz_dest = (prt_xyz){ 5, 5, 22 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; 22 --------------- réseau de segments dendritiques ->23
    pxyz_port = (prt_xyz){ 5, 5, 22 };
    pxyz_dest = (prt_xyz){ 5, 5, 23 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; 23 --------------- réseau de segments dendritiques ->24
    pxyz_port = (prt_xyz){ 5, 5, 23 };
    pxyz_dest = (prt_xyz){ 5, 5, 24 };
    sub_creer_reseau(pxyz_port, TYPE_SEGMENT_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; -------------------------------------------------------------------------------- Neurones simples
        // ; 24 --------------- réseau de neurones
    pxyz_port = (prt_xyz){ 5, 5, 24 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_null, 505, 250, 1, 1);
    // ; -------------------------------------------------------------------------------- Concentration axonale
        // ; 25 --------------- réseau d'extensions axonales 4-> ->28
    pxyz_port = (prt_xyz){ 5, 5, 25 };
    pxyz_srce = (prt_xyz){ 5, 5, 4 };
    pxyz_dest = (prt_xyz){ 5, 5, 28 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; 26 --------------- réseau d'extensions axonales 9-> ->29
    pxyz_port = (prt_xyz){ 5, 5, 26 };
    pxyz_srce = (prt_xyz){ 5, 5, 9 };
    pxyz_dest = (prt_xyz){ 5, 5, 28 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; 27 --------------- réseau d'extensions axonales 19-> ->29
    pxyz_port = (prt_xyz){ 5, 5, 27 };
    pxyz_srce = (prt_xyz){ 5, 5, 19 };
    pxyz_dest = (prt_xyz){ 5, 5, 28 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 505, 250, 1, 1);
    // ; -------------------------------------------------------------------------------- Neurones simples
        // ; 28 --------------- réseau de neurones
    pxyz_port = (prt_xyz){ 5, 5, 28 };
    sub_creer_reseau(pxyz_port, TYPE_NEURONE_COMPLET, pxyz_null, pxyz_null, uid_standard, pxyz_null, 505, 250, 1, 1);
    // ; -------------------------------------------------------------------------------- Rétro-influx divers
        // ; 29 --------------- réseau d'extensions axonales 28-> ->1
    pxyz_port = (prt_xyz){ 100, 50, 29 };
    pxyz_srce = (prt_xyz){ 100, 50, 28 };
    pxyz_dest = (prt_xyz){ 100, 50, 1 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 300, 40, 1, 1);
    // ; 30 --------------- réseau d'extensions axonales 28-> ->9
    pxyz_port = (prt_xyz){ 100, 150, 30 };
    pxyz_srce = (prt_xyz){ 100, 150, 28 };
    pxyz_dest = (prt_xyz){ 100, 150, 9 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 300, 40, 1, 1);
    // ; 31 --------------- réseau d'extensions axonales 28-> ->19
    pxyz_port = (prt_xyz){ 100, 150, 31 };
    pxyz_srce = (prt_xyz){ 100, 150, 28 };
    pxyz_dest = (prt_xyz){ 100, 150, 19 };
    sub_creer_reseau(pxyz_port, TYPE_EXTENSION_COMPLET, pxyz_srce, pxyz_null, uid_standard, pxyz_dest, 300, 40, 1, 1);

    */

#pragma endregion
#pragma region // ------------------------------------------------------------------------- SOCKETS THREADS EVENEMENTS
    // -------------------- Initialisation de WinSock
    net_Okay = TRUE;
    if (WSAStartup(WSA_VERSION, &wsaDataStruct) != 0) {
        printf("Échec de l'initialisation de WinSock\n");
        net_Okay = FALSE;
    }
    // -------------------- Pour process portions
        // Creation de l'evenement de lancement du process
    startProcessEventHandle = CreateEventA(NULL, FALSE, FALSE, NULL);
    if (startProcessEventHandle == NULL) {
        printf("Échec de la creation de l'evenement startProcessEventHandle : %lu\n", GetLastError());
        return EXIT_FAILURE;
    }
    // Creation de l'evenement de fin de process
    processEndedEventHandle = CreateEventA(NULL, FALSE, FALSE, NULL);
    if (processEndedEventHandle == NULL) {
        printf("Échec de la creation de l'evenement processEndedEventHandle : %lu\n", GetLastError());
        return EXIT_FAILURE;
    }
    // creation du thread de process
    processThreadHandle = CreateThread(NULL, 0, ProcessThread, NULL, 0, NULL);
    if (processThreadHandle == NULL) {
        printf("Echec de la creation du thread processThreadHandle : %lu\n", GetLastError());
        return EXIT_FAILURE;
    }
    // -------------------- pour application directe
        // Creation de l'evenement de lancement de l'application
    startDirectEventHandle = CreateEventA(NULL, FALSE, FALSE, NULL);
    if (startDirectEventHandle == NULL) {
        printf("Échec de la creation de l'evenement startDirectEventHandle : %lu\n", GetLastError());
        return EXIT_FAILURE;
    }
    // Creation de l'evenement de fin de traitement des portions
    directEndedEventHandle = CreateEventA(NULL, FALSE, FALSE, NULL);
    if (directEndedEventHandle == NULL) {
        printf("Échec de la creation de l'evenement directEndedEventHandle : %lu\n", GetLastError());
        return EXIT_FAILURE;
    }
    // creation du thread local
    directThreadHandle = CreateThread(NULL, 0, DirectThread, NULL, 0, NULL);
    if (directThreadHandle == NULL) {
        printf("Echec de la creation du thread directThreadHandle : %lu\n", GetLastError());
        return EXIT_FAILURE;
    }
    // -------------------- Pour envoi messages
        // creation socket
    sendSocketHandle = socket(AF_INET_IPV4, SOCK_DGRAM, DEFAULT_PROTOCOL);
    if (sendSocketHandle == INVALID_SOCKET) {
        printf("Échec de la création du socket d envoi\n");
        net_Okay = FALSE;
    }
    // Creation de l'evenement de declenchement de l'envoi
    sendStartEventHandle = CreateEventA(NULL, FALSE, FALSE, NULL);
    if (sendStartEventHandle == NULL) {
        printf("Échec de la creation de sendStartEventHandle : %lu\n", GetLastError());
        net_Okay = FALSE;
    }
    // Creation de l'evenement de fin de l'envoi
    sendEndedEventHandle = CreateEventA(NULL, FALSE, FALSE, NULL);
    if (sendEndedEventHandle == NULL) {
        printf("Échec de la creation de sendEndedEventHandle : %lu\n", GetLastError());
        net_Okay = FALSE;
    }
    // creation du thread d'envoi
    sendThreadHandle = CreateThread(NULL, 0, SendThread, NULL, 0, NULL);
    if (sendThreadHandle == NULL) {
        printf("Echec de la creation du thread d envoi\n");
        closesocket(sendSocketHandle);
        net_Okay = FALSE;
    }
    // -------------------- Pour reception messages IOCP
    incomeSocketHandle = WSASocket(AF_INET, SOCK_DGRAM, 0, NULL, 0, WSA_FLAG_OVERLAPPED);
    int incomeBufferSize = 256 * 1024 * 1024; // 256 Mo de buffer
    setsockopt(incomeSocketHandle, SOL_SOCKET, SO_RCVBUF, (char*)&incomeBufferSize, sizeof(incomeBufferSize));
    sockaddr_in_t serverAddr = { 0 };
    serverAddr.sin_family = AF_INET;
    serverAddr.sin_port = htons(INPORT);
    serverAddr.sin_addr.s_addr = INADDR_ANY;
    int bindResult = bind(incomeSocketHandle, (struct sockaddr*)&serverAddr, sizeof(serverAddr));
    if (bindResult == SOCKET_ERROR) {
        printf("Erreur du bind iocp : %d\n", WSAGetLastError());
        net_Okay = FALSE;
    }
    InitIncomeIocp();
    InitializeCriticalSection(&incomeCriticalSection);
    // Lancer les threads de traitement IOCP
    for (int i = 0; i < 4; i++) {
        CreateThread(NULL, 0, FillingThread, NULL, 0, NULL);
    }
    // Poster des lectures UDP
    for (int i = 0; i < NBR_TAMPONS_RECEPTION; i++) {
        IOCP_UDP_PACKET* packet = (IOCP_UDP_PACKET*)malloc(sizeof(IOCP_UDP_PACKET));
        memset(packet, 0, sizeof(IOCP_UDP_PACKET));
        incomePackets[i] = packet;
        PostIncomeRecv(packet);
    }
    // -------------------- Pour reception messages
        // Creation de l'evenement de declenchement de la reception
    receiveStartEventHandle = CreateEventA(NULL, TRUE, FALSE, NULL);
    if (receiveStartEventHandle == NULL) {
        printf("Échec de la creation de receiveStartEventHandle : %lu\n", GetLastError());
        net_Okay = FALSE;
    }
    // Création de l'evenement de fin d'application des recus
    receiveFinishedEventHandle = CreateEventA(NULL, TRUE, FALSE, NULL);
    if (receiveFinishedEventHandle == NULL) {
        printf("Échec de la creation de receiveFinishedEventHandle : %lu\n", GetLastError());
        net_Okay = FALSE;
    }
    // creation du thread
    receiveThreadHandle = CreateThread(NULL, 0, ReceiveThread, NULL, 0, NULL);
    if (receiveThreadHandle == NULL) {
        printf("Echec de la creation de receiveThreadHandle : %lu\n", GetLastError());
        net_Okay = FALSE;
    }
#pragma endregion
#pragma region // ------------------------------------------------------------------------- PREPARATIFS RESEAU
    sockaddr_in_t work_sock_addr;
    memset(&work_sock_addr, 0, sizeof(work_sock_addr));
    // ----------------------- adresse de cet ordinateur
    find_first_active_ipv4();
    if (my_ip_string[0] == '\0') {
        net_Okay = FALSE;
        net_Server = TRUE;
        net_Client = FALSE;
    }
    else {
        // net_Okay = TRUE; // supprime : ecrasait les echecs precedents (WSAStartup, sockets, bind, evenements, threads)
        //                  // net_Okay reste TRUE (ligne "Initialisation de WinSock") seulement si tout a reussi
        if (argc > 1) {
            master_ip_address = inet_pton(AF_INET, argv[1], &(work_sock_addr.sin_addr));
            if (master_ip_address > 0) {
                net_Server = FALSE;
                net_Client = TRUE;
                master_ip_string = argv[1];
                masterIpAddr = work_sock_addr.sin_addr.s_addr; // garde avant que work_sock_addr soit reutilise
                // memcpy(texte_mode_dependant + 18, master_ip_string, 15); // lisait 15 octets meme si l'IP est plus courte
                memcpy(texte_mode_dependant + 18, master_ip_string, strnlen(master_ip_string, 15) + 1); // IP + 0 final : rien apres l'IP
            }
            else {
                net_Server = TRUE;
                net_Client = FALSE;
                memcpy(texte_mode_maitre + 14, "mon_ip........", 15);
            }
        }
        else {
            net_Server = TRUE;
            net_Client = FALSE;
            memcpy(texte_mode_maitre + 14, my_ip_string, 15);
        }
    }
    do_direct = TRUE;
    do_send = net_Okay;
    do_recv = net_Okay;
    // ----------------------- utilisateur 0 - local self utilisé pour les applications directes
    nombreDUtilisateurs = 0;
    // ----------------------- utilisateur 1 = maitre
    nombreDUtilisateurs = 1;
    DO_CONVERT("192.168.1.124", work_sock_addr); // Philippe
    FOR_U32_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_IPAD_4) = work_sock_addr.sin_addr.s_addr;
    FOR_U16_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_PORT_2) = htons(INPORT);
    // ----------------------- utilisateur 2
    nombreDUtilisateurs = 2;
    DO_CONVERT("192.168.1.21", work_sock_addr); // Dorian
    FOR_U32_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_IPAD_4) = work_sock_addr.sin_addr.s_addr;
    FOR_U16_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_PORT_2) = htons(INPORT);
    // ----------------------- utilisateur 3
    nombreDUtilisateurs = 3;
    DO_CONVERT("192.168.1.16", work_sock_addr); // Va wifi
    FOR_U32_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_IPAD_4) = work_sock_addr.sin_addr.s_addr;
    FOR_U16_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_PORT_2) = htons(INPORT);
    // ----------------------- utilisateur 4
    nombreDUtilisateurs = 4;
    DO_CONVERT("192.168.1.1", work_sock_addr); // Box
    FOR_U32_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_IPAD_4) = work_sock_addr.sin_addr.s_addr;
    FOR_U16_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_PORT_2) = htons(8080);
    // ----------------------- utilisateur 65000
    nombreDUtilisateurs = 15;
    DO_CONVERT("192.168.1.124", work_sock_addr); // Loopback
    FOR_U32_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_IPAD_4) = work_sock_addr.sin_addr.s_addr;
    FOR_U16_TO(netUsers, TAI_USR_NET, nombreDUtilisateurs, OUN_PORT_2) = htons(INPORT);
    // ----------------------- nombre total d'utilisateurs
    nombreDUtilisateurs++;
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- BOUCLE PRINCIPALE
    verifier_portions();
    numero_de_boucle_lente = 0;
    // boucle grande
    while (1) {
        timer_avant_moyennes = clock();
        // boucle moyenne
        do {
            timer_avant_rapides = clock();
            // boucle rapide
            do {
                // -------------------------------------------------------------------------------------------------
                if ((main_loop_id % DIRECT_APPLICATIONS_FREQUENCY) == 0) {
                    // Recalage sur le maitre (esclave seulement) : reprise du debut de son cycle
                    LONG64 recalage = InterlockedExchange64(&recalageLoopId, -1);
                    if (recalage >= 0) {
                        main_loop_id = ((uint64_t)recalage / DIRECT_APPLICATIONS_FREQUENCY) * DIRECT_APPLICATIONS_FREQUENCY;
                    }
                    // Valeur de début pour calcul de durées
                    debut_cycle = clock();
                    // Lancement du traitement des portions
                    if (!SetEvent(startProcessEventHandle)) {
                        printf("Erreur lors de l'activation de startProcessEventHandle. Code : %lu\n", GetLastError());
                        return EXIT_FAILURE;
                    }
                    // Attente de fin du traitement des portions -> creation des notes locales et toSend
                    WaitForSingleObject(processEndedEventHandle, INFINITE);
                    if (!ResetEvent(processEndedEventHandle)) {
                        printf("Probleme de reset de l'evenement processEndedEventHandle. Code : %lu\n", GetLastError());
                        return EXIT_FAILURE;
                    }
                    // Calcul de la durée de cycle
                    fin_cycle = clock();
                    duree_cycle = (uint64_t)(1000 * (fin_cycle - debut_cycle) / CLOCKS_PER_SEC);
                }
                // -------------------------------------------------------------------------------------------------
                // Si envoi activé
                if (do_send) {
                    // Déclenchement du thread d'expedition => traitement de la pile notesStack
                    if (!SetEvent(sendStartEventHandle)) {
                        printf("Erreur lors de l'activation de sendStartEventHandle. Code : %lu\n", GetLastError());
                        return EXIT_FAILURE;
                    }
                }
                // Sinon
                else {
                    // changement de pile
                    toSendStackToFill = 1 - toSendStackToFill;
                    // initialisation de la nouvelle pile à remplir
                    toSendStackIndex[toSendStackToFill] = 0;
                    // Reinitialiser la pile précédente comme si on l'avait utilisée
                    for (uint16_t destUtil = 0; destUtil < nombreDUtilisateurs; destUtil++) {
                        FOR_U64_TO(toSendUsers[1 - toSendStackToFill], TAI_SND_USR, destUtil, OSU_NMES_8) = 0;
                    }
                }
                // -------------------------------------------------------------------------------------------------
                // Si application directe activée
                if (do_direct) {
                    for (uint8_t iterate = 0; iterate < NUMBER_OF_DIRECT_APPLICATIONS; iterate++) {
                        // Déclenchement du thread d'application directe => traitement de la pile localsStack
                        if (!SetEvent(startDirectEventHandle)) {
                            printf("Erreur lors de l'activation de startDirectEventHandle. Code : %lu\n", GetLastError());
                            return EXIT_FAILURE;
                        }
                        // Attendre la fin de la partie application du thread direct
                        WaitForSingleObject(directEndedEventHandle, INFINITE);
                        if (!ResetEvent(directEndedEventHandle)) {
                            printf("Probleme de reset de l'evenement directEndedEventHandle. Code : %lu\n", GetLastError());
                            return EXIT_FAILURE;
                        }
                    }
                }
                // Sinon
                else {
                    // changement de pile
                    localStackToFill = 1 - localStackToFill;
                    // initialisation de la nouvelle pile à remplir
                    localStackIndex[localStackToFill] = 0;
                    // Reinitialiser la pile précédente comme si on l'avait utilisée
                    for (uint32_t destPort = 0; destPort < NBR_CRVPS; destPort++) {
                        FOR_U32_TO(localDests[1 - localStackToFill], TAI_LOC_DST, destPort, OLD_NMSGS_4) = 0;
                    }
                }
                // Trouver un moyen d'estimer s'il faut encore continuer à recevoir des messages
                //
                //
                //
                // Si envoi activé, on attend la fin de l'envoi
                if (do_send) {
                    // Attendre la fin du thread d'envoi
                    WaitForSingleObject(sendEndedEventHandle, INFINITE);
                    if (!ResetEvent(sendEndedEventHandle)) {
                        printf("Probleme de reset de l'evenement sendEndedEventHandle. Code : %lu\n", GetLastError());
                        return EXIT_FAILURE;
                    }
                }
                // -------------------------------------------------------------------------------------------------
                // Si réception activée
                if (do_recv) {
                    // Lancer l'application des messages reçus jusque-là
                    if (!SetEvent(receiveStartEventHandle)) {
                        printf("Erreur lors de l'activation de receiveStartEventHandle. Code : %lu\n", GetLastError());
                        return EXIT_FAILURE;
                    }
                    // Attendre la fin de l'application des messages recus
                    WaitForSingleObject(receiveFinishedEventHandle, INFINITE);
                    if (!ResetEvent(receiveFinishedEventHandle)) {
                        printf("Probleme de reset de l'evenement receiveFinishedEventHandle. Code : %lu\n", GetLastError());
                        return EXIT_FAILURE;
                    }
                }
                // Sinon
                else {
                    // Changer de buffer et le reinitialiser
                    EnterCriticalSection(&incomeCriticalSection);
                    receiveStackToFill = 1 - receiveStackToFill;
                    receiveStackIndex[receiveStackToFill] = 0;
                    LeaveCriticalSection(&incomeCriticalSection);
                    // Détruire les messages reçus
                    receiveStackIndex[1 - receiveStackToFill] = 0;
                }
                // -------------------------------------------------------------------------------------------------
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- BOUCLAGES
                // Pré-calcul indicateurs
                // Conversion en % deplacee a l'affichage (ecrire_messages_console) : ici, elle remplacait le max en unites par un %,
                // et le max de la boucle rapide suivante comparait alors un % a un nombre d'unites.
                // remplissagePacksLocaux = 100 * remplissagePacksLocaux * sizeof(localMessagesPacks[0]) / sizeof(localMessagesPacks);
                // remplissagePacksToSend = 100 * remplissagePacksToSend * sizeof(toSendMessagesPacks[0]) / sizeof(toSendMessagesPacks);
                // remplissagePacksReceived = 100 * remplissagePacksReceived * sizeof(receiveMessagesPacks[0]) / sizeof(receiveMessagesPacks);
                timer_en_fin_de_rapides = clock();
                dureeDePostTraitement = (uint64_t)(1000 * (timer_en_fin_de_rapides - fin_cycle) / CLOCKS_PER_SEC);
                main_loop_id++;
                //
                if (mode_pas_a_pas != 0) {
                    break;
                }
                duree_cumul_des_rapides = (uint64_t)(1000 * (timer_en_fin_de_rapides - timer_avant_rapides) / CLOCKS_PER_SEC);
            } while (duree_cumul_des_rapides < DUREE_BOUCLE_MOYENNE_MS);
            // sortie du bouclage rapide
            retracer_la_fenetre();
            // ecritures si pas a pas
            if (mode_pas_a_pas != 0) {
                verifier_portions();
                rafraichir_les_stats_systeme(incomeSocketHandle);
                ecrire_messages_console();
            }
            BOOL there_is_message;
            MSG msg = { 0 };
            // boucle sur messages fenetre
            while (1) {
                there_is_message = PeekMessageA(&msg, NULL, 0, 0, PM_NOREMOVE);
                if (!there_is_message) {
                    if (mode_pas_a_pas == 0) {
                        break; // sortie si plus de message + pas mode pas-a-pas
                    }
                }
                if (mode_pas_a_pas == 2) {
                    mode_pas_a_pas = 1;
                    break; // sortie si N appuye en mode pas-a-pas
                }
                if (there_is_message) {
                    if (mode_pas_a_pas != 0) {
                        retracer_la_fenetre();
                        verifier_portions();
                        rafraichir_les_stats_systeme(incomeSocketHandle);
                        ecrire_messages_console();
                    }
                }
                there_is_message = GetMessageA(&msg, NULL, 0, 0);
                if (there_is_message == 0) {
                    goto sortieComplete;
                }
                if (!IsDialogMessageA(gWindowHandle, &msg)) {
                    TranslateMessage(&msg);
                    DispatchMessageA(&msg);
                }
            }
            // Sortie uniquement sur un break
            // - soit pas mode pas-a-pas + tous les messages ont ete traites
            // - mode pas-a-pas + soit appui sur N
            timer_en_fin_de_moyennes = clock(); // End time measurement
            duree_cumul_des_moyennes = (uint64_t)(1000 * (timer_en_fin_de_moyennes - timer_avant_moyennes) / CLOCKS_PER_SEC);
        } while (duree_cumul_des_moyennes < DUREE_BOUCLE_LENTE_MS);
        // sortie de la boucle moyenne
        if (mode_pas_a_pas == 0) {
            verifier_portions();
            rafraichir_les_stats_systeme(incomeSocketHandle);
            ecrire_messages_console();
        }
        // indicateurs de charge
        remplissagePacksLocaux = 0;
        remplissagePacksToSend = 0;
        remplissagePacksReceived = 0;
        // Indicateurs cumulatifs
            cumulNotesATraiter = 0;
            // cumulNotesLocalesEnExces = 0;
            // cumulFluxIOCPEntrant = 0;
            // cumulMessagesDetruits = 0;
            // cumulMessagesAcceptes = 0;
        // variables fonctionnelles
        numero_de_boucle_lente++;
    }
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- SORTIE
    sortieComplete:
    // Clôture cuda
    stop_cuda();
    // Nettoyage
    closesocket(sendSocketHandle);
    closesocket(incomeSocketHandle);
    CloseHandle(incomeIocpHandle);
    WSACleanup();
    // Liberation de critical section
    DeleteCriticalSection(&incomeCriticalSection);
    // Liberation de la memoire
    // free(bitmapData); // bitmapData n'etait jamais utilise (WM_PAINT cree sa propre DIB)
    free(rawData_Texte);
    // Cleanup console
    CleanupConsole();
    return EXIT_SUCCESS;
}
#pragma endregion
#pragma region // ------------------------------------------------------------------------- OUTILS CREATIONS ET VERIFS
void verifier_portions() {
    ciblesValidees = 0;
    ciblesExternes = 0;
    erreurCibleNulle = 0;
    erreurCibleIncoherente = 0;
    for (uint32_t portion = 0; portion < DIMENSION_Z * DIMENSION_Y * DIMENSION_X; portion++) {
        uint8_t typestev = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1);
        switch (typestev) {
            case TYPE_LECTEUR: {
                uint32_t portAccesMemU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_PAM_U_4);
                if (portAccesMemU != 0) {
                    ciblesExternes++;
                }
                else {
                    uint32_t portAccesMemN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_PAM_N_4);
                    if (portAccesMemN == 0) {
                        erreurCibleNulle++;
                    }
                    else {
                        uint8_t typeSource = U8_FROM(crvDatas, TAI_CRVPS, portAccesMemN, OCP_TYPESTEV_1);
                        if (typeSource == TYPE_SOURCE) {
                            // ciblesValidees++; // A RAJOUTER !!!
                        }
                        else {
                            erreurCibleIncoherente++;
                        }

                    }
                }
                uint32_t portDestinationU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_DST_U_4);
                if (portDestinationU != 0) {
                    ciblesExternes++;
                }
                else {
                    uint32_t portDestinationN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_DST_N_4);
                    if (portDestinationN == 0) {
                        erreurCibleNulle++;
                    }
                    else {
                        uint8_t typeDestin = U8_FROM(crvDatas, TAI_CRVPS, portDestinationN, OCP_TYPESTEV_1);
                        if (typeDestin == TYPE_SEGMENT_COMPLET || typeDestin == TYPE_NEURONE_COMPLET) {
                            ciblesValidees++;
                        }
                        else {
                            erreurCibleIncoherente++;
                        }
                    }
                }
                break;
            }
            case TYPE_PULSEUR: {
                uint32_t portDestinationU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_DST_U_4);
                if (portDestinationU != 0) {
                    ciblesExternes++;
                }
                else {
                    uint32_t portDestinationN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_DST_N_4);
                    if (portDestinationN == 0) {
                        erreurCibleNulle++;
                    }
                    else {
                        uint8_t typeDestin = U8_FROM(crvDatas, TAI_CRVPS, portDestinationN, OCP_TYPESTEV_1);
                        if (typeDestin == TYPE_SEGMENT_COMPLET || typeDestin == TYPE_NEURONE_COMPLET) {
                            ciblesValidees++;
                        }
                        else {
                            erreurCibleIncoherente++;
                        }
                    }
                }
                break;
            }
            case TYPE_SEGMENT_COMPLET: {
                uint32_t portSuivantU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_U_4);
                if (portSuivantU != 0) {
                    ciblesExternes++;
                }
                else {
                    uint32_t portSuivantN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_N_4);
                    if (portSuivantN == 0) {
                        erreurCibleNulle++;
                    }
                    else {
                        uint8_t typeSuivant = U8_FROM(crvDatas, TAI_CRVPS, portSuivantN, OCP_TYPESTEV_1);
                        if (typeSuivant == TYPE_SEGMENT_COMPLET || typeSuivant == TYPE_NEURONE_COMPLET) {
                            ciblesValidees++;
                        }
                        else {
                            erreurCibleIncoherente++;
                        }
                    }
                }
                break;
            }
            case TYPE_NEURONE_COMPLET: {
                uint32_t portSuivantU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_U_4);
                if (portSuivantU != 0) {
                    ciblesExternes++;
                }
                else {
                    uint32_t portSuivantN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_N_4);
                    if (portSuivantN == 0) {
                        erreurCibleNulle++;
                    }
                    else {
                        uint8_t typeSuivant = U8_FROM(crvDatas, TAI_CRVPS, portSuivantN, OCP_TYPESTEV_1);
                        if (typeSuivant == TYPE_EXTENSION_COMPLET) {
                            ciblesValidees++;
                        }
                        else {
                            erreurCibleIncoherente++;
                        }
                    }
                }
                break;
            }
            case TYPE_EXTENSION_COMPLET: {
                uint32_t portSuivanteU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_U_4);
                if (portSuivanteU != 0) {
                    ciblesExternes++;
                }
                else {
                    uint32_t portSuivanteN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_N_4);
                    if (portSuivanteN != 0) {
                        uint8_t typeSuivante = U8_FROM(crvDatas, TAI_CRVPS, portSuivanteN, OCP_TYPESTEV_1);
                        if (typeSuivante == TYPE_EXTENSION_COMPLET) {
                            ciblesValidees++;
                        }
                        else {
                            erreurCibleIncoherente++;
                        }
                    }
                    else {
                        ciblesValidees++; // validation si la suivante est 0
                    }
                }
                uint32_t portDestinationU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_U_4);
                if (portDestinationU != 0) {
                    ciblesExternes++;
                }
                else {
                    uint32_t portDestinationN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_N_4);
                    if (portDestinationN == 0) {
                        erreurCibleNulle++;
                    }
                    else {
                        uint8_t typeDestin = U8_FROM(crvDatas, TAI_CRVPS, portDestinationN, OCP_TYPESTEV_1);
                        if (typeDestin == TYPE_SEGMENT_COMPLET || typeDestin == TYPE_NEURONE_COMPLET) {
                            ciblesValidees++;
                        }
                        else {
                            erreurCibleIncoherente++;
                        }
                    }
                }
                break;
            }
        }
    }
}
void sub_creer_portion_datasource_4(prt_xyz port, uint64_t addr, uint16_t nmbr, uint8_t larg) {
    uint32_t portion = xyz_to_u32(port);
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_SOURCE; // type de portion

    FOR_U64_TO(crvDatas, TAI_CRVPS, portion, OCP_D_ADDRS_8) = addr; // adresse memoire locale
    FOR_U16_TO(crvDatas, TAI_CRVPS, portion, OCP_D_NBSEG_2) = nmbr; // nombre de segments de donnees
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_D_LGSEG_1) = larg; // largeur du segment de donnees
}
void sub_creer_portion_lecteur(prt_xyz port, prt_xyz srce, uint32_t dest_u, prt_xyz dest, uint16_t idxlect, uint8_t bitlect, uint8_t persisb, int8_t valblocb) {
    uint32_t portion = xyz_to_u32(port);
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_LECTEUR; // type de portion

    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_L_PAM_U_4) = 0; // meme utilisateur source
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_L_PAM_N_4) = xyz_to_u32(srce); // portion source
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_L_DST_U_4) = dest_u; // destinataire
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_L_DST_N_4) = xyz_to_u32(dest); // portion destination (segment ou neurone)

    FOR_U16_TO(crvDatas, TAI_CRVPS, portion, OCP_L_INDEX_2) = idxlect; // index de lecture
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_L_NMBIT_1) = bitlect; // bit de lecture
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_L_PERSB_1) = persisb; // persistance de base
    FOR_S8_TO(crvDatas, TAI_CRVPS, portion, OCP_L_BSYNV_1) = valblocb; // valeur du bloc de boutons
}
// valblocb : 0 a 127 seulement (un pulseur n'est jamais inhibiteur)
void sub_creer_portion_pulseur(prt_xyz port, uint32_t dest_u, prt_xyz dest, uint8_t seuil, int8_t valblocb) {
    uint32_t portion = xyz_to_u32(port);
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_PULSEUR; // type de portion

    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_P_DST_U_4) = dest_u; // destinatire
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_P_DST_N_4) = xyz_to_u32(dest); // portion destination (segment ou neurone)

    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_P_SEUIL_1) = seuil; // seuil (maxi 16)
    FOR_S8_TO(crvDatas, TAI_CRVPS, portion, OCP_P_BSYNV_1) = valblocb; // valeur du bloc de boutons
}
// void sub_creer_segment_dendritique(prt_xyz port, uint8_t typeSegm, uint32_t dest_u, prt_xyz dest, uint8_t nivTempA, uint8_t potSegR, uint16_t synDispo) {
// void sub_creer_segment_dendritique(prt_xyz port, uint8_t typeSegm, uint32_t dest_u, prt_xyz dest, uint8_t nivTempA, uint8_t potSegR, uint16_t synDispo, uint8_t typeDend, uint8_t orient) {
void sub_creer_segment_dendritique(prt_xyz port, uint8_t typeSegm, uint32_t dest_u, prt_xyz dest, uint8_t nivTempA, uint8_t potSegR, uint16_t synDispo, uint8_t typeDend, uint8_t etendue, uint8_t orient) {
    uint32_t portion = xyz_to_u32(port);
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = typeSegm; // type de segment

    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_U_4) = dest_u; // meme utilisateur destinataire
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_N_4) = xyz_to_u32(dest); // destination (segment ou neurone)

    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_NIVACTMP_1) = nivTempA; // niveau temporel d'activité
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_S_PRSEG_1) = potSegR; // potentiel de segments restants
    FOR_U16_TO(crvDatas, TAI_CRVPS, portion, OCP_S_PSYNA_2) = synDispo; // nombre de synapses disponibles
    FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_CHARG0_2) = 0;
    FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG1_2) = 0;
    FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG2_2) = CHARGE_INVALIDE;
    FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG3_2) = CHARGE_INVALIDE;
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_S_NBRCH_1) = 2; // nombre de charges utilisees (CHARG0 + CHARG1) = cycles de traversee
    // FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_S_TDEND_1) = typeDend; // type de dendrite (0 rayonnant, 1 planaire, 2 apical, 3 panier)
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_S_TDEND_1) = (uint8_t)((typeDend << DECALAGE_S_TDEND) | (etendue & MASQUE_S_ETEND)); // type (bits 7-6) + etendue (bits 4-0)
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_S_ORIENT_1) = orient; // orientation (comme le neurone)
}
// void sub_creer_portion_neurone(prt_xyz port, uint8_t typeNeur, uint32_t suiv_u, prt_xyz suiv, uint8_t orient, uint8_t pRay, uint8_t pPlan, uint8_t pApi, uint8_t pPan, uint8_t pAxo, uint8_t puisSeuil, uint8_t baseRef) {
void sub_creer_portion_neurone(prt_xyz port, uint8_t typeNeur, uint32_t suiv_u, prt_xyz suiv, uint8_t orient, uint8_t pRay, uint8_t etRay, uint8_t pPlan, uint8_t pApi, uint8_t pPan, uint8_t pAxo, uint8_t puisSeuil, uint8_t baseRef) {
    uint32_t portion = xyz_to_u32(port);
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = typeNeur; // type de portion
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_N_DST_N_4) = xyz_to_u32(suiv); // suivante (extension)
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_N_DST_U_4) = suiv_u; // utilisateur suivante
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_ORIENT_1) = orient; // orientation dendritique
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_PRAYO_1) = pRay; // potentiel dendrites rayonnantes
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_PPLAN_1) = pPlan; // potentiel dendrites planes
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_PAPIC_1) = pApi; // potentiel dendrites apicales
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_PPANI_1) = pPan; // potentiel dendrites panier
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_ETRAY_1) = etRay; // etendue des dendrites rayonnantes
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_PAXON_1) = pAxo; // potentiel extension axonale
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_SEUIL_1) = puisSeuil; // puissance seuil charge
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_BREFR_1) = baseRef; // base refractaire
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_NIVACTMP_1) = 1; // niveau TAC du neurone = 1 (point de depart du calcul des TAC)
}
void sub_creer_extension_axonale(prt_xyz port, uint8_t typeExtA, uint32_t suiv_u, prt_xyz suiv, uint32_t dest_u, prt_xyz dest, uint8_t cptTempA, uint8_t potAxoR, uint8_t masBlocB, int8_t valBlocB) {
    uint32_t portion = xyz_to_u32(port);
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = typeExtA; // valeurs
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_TEVOE_1) = 0; // N/U 2
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_CACTT_1) = cptTempA; // activite 1
    FOR_S8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_BSYNV_1) = valBlocB; // valeur du bloc de boutons
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_BSYNM_1) = masBlocB; // masse du bloc de boutons
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_DST_N_4) = xyz_to_u32(dest); // destination (segment ou neurone)
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_DST_U_4) = dest_u; // utilisateur destinataire
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_N_4) = xyz_to_u32(suiv); // suivante (extension)
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_U_4) = suiv_u; // meme utilisateur suivante
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_PREXT_1) = potAxoR; // potentiel d'extension axonale
}
void sub_creer_reseau(prt_xyz port, uint8_t typP, prt_xyz ante, uint32_t suiv_u, prt_xyz suiv, uint32_t succ_u, prt_xyz succ, uint16_t nb_x, uint16_t nb_y, uint16_t nb_z, char pas) {
    prt_xyz portion = pxyz_null;
    uint32_t suivant = suiv_u;
    prt_xyz suivante = pxyz_null;
    uint32_t successeur = succ_u;
    prt_xyz successeure = pxyz_null;
    uint16_t compteur = 0;
    for (int z = 0; z < nb_z; z++) {
        portion.z = port.z + z * pas;
        suivante.z = suiv.z + z * pas;
        successeure.z = succ.z + z * pas;
        for (int y = 0; y < nb_y; y++) {
            portion.y = port.y + y * pas;
            suivante.y = suiv.y + y * pas;
            successeure.y = succ.y + y * pas;
            for (int x = 0; x < nb_x; x++) {
                portion.x = port.x + x * pas;
                suivante.x = suiv.x + x * pas;
                successeure.x = succ.x + x * pas;
                compteur++;
                if (xyz_to_u32(suiv) == xyz_to_u32(pxyz_null)) {
                    suivante = pxyz_null;
                }
                if (xyz_to_u32(succ) == xyz_to_u32(pxyz_null)) {
                    successeure = pxyz_null;
                }
                switch (typP) {
                case TYPE_LECTEUR:
                    sub_creer_portion_lecteur(portion, ante, successeur, successeure, compteur, 0, 1, VALEUR_STANDARD_BLOCS_BOUTONS);
                    break;
                case TYPE_PULSEUR:
                    sub_creer_portion_pulseur(portion, successeur, successeure, PUISSANCE_SEUIL_PULSEURS, VALEUR_STANDARD_BLOCS_BOUTONS);
                    break;
                case TYPE_SEGMENT_COMPLET:
                    // sub_creer_segment_dendritique(portion, typP, successeur, successeure, 1, 0, 0);
                    // sub_creer_segment_dendritique(portion, typP, successeur, successeure, 0, 0, 0); // TAC 0 au depart : calcule ensuite en remontant depuis le neurone
                    // sub_creer_segment_dendritique(portion, typP, successeur, successeure, 0, 0, 0, 0, 0); // TAC 0 au depart ; type de dendrite et orientation a 0 pour l'instant
                    sub_creer_segment_dendritique(portion, typP, successeur, successeure, 0, 0, 0, 0, 0, 0); // TAC 0 au depart ; type, etendue et orientation a 0 pour l'instant
                    break;
                case TYPE_NEURONE_COMPLET:
                    // sub_creer_portion_neurone(portion, typP, suivant, suivante, 0, 0, 0, 0, 0, 0, PUISSANCE_SEUIL_NEURONES, VS_BREFRC);
                    sub_creer_portion_neurone(portion, typP, suivant, suivante, 0, 0, 0, 0, 0, 0, 0, PUISSANCE_SEUIL_NEURONES, VS_BREFRC);
                    break;
                case TYPE_EXTENSION_COMPLET:
                    sub_creer_extension_axonale(portion, typP, suivant, suivante, successeur, successeure, 1, 0, MASSE_STANDARD_BLOCS_BOUTONS, VALEUR_STANDARD_BLOCS_BOUTONS);
                    break;
                }
            }
        }
    }
}
#pragma endregion
#pragma region // ------------------------------------------------------------------------- OUTILS FONCTIONNELS
uint32_t xyz_to_u32(prt_xyz id) {
    return id.x + id.y * DIMENSION_X + id.z * DIMENSION_X * DIMENSION_Y;
}
prt_xyz u32_to_xyz(uint32_t num) {
    uint16_t z = (uint16_t)(num / (DIMENSION_X * DIMENSION_Y));
    uint16_t y = (uint16_t)((num - z * DIMENSION_X * DIMENSION_Y) / DIMENSION_X);
    uint16_t x = (uint16_t)(num - z * DIMENSION_X * DIMENSION_Y - y * DIMENSION_X);
    return (prt_xyz) { x, y, z };
}
uint32_t pgcd(uint32_t a, uint32_t b) {
    while (b != 0) {
        uint32_t temp = b;
        b = a % b;
        a = temp;
    }
    return a;
}
uint32_t ppcm(uint32_t a, uint32_t b) {
    return (a / pgcd(a, b)) * b;  // Division avant multiplication pour éviter un débordement
}
void find_first_active_ipv4() {
    ULONG size = 0;
    GetAdaptersAddresses(AF_INET, GAA_FLAG_SKIP_ANYCAST | GAA_FLAG_SKIP_MULTICAST | GAA_FLAG_SKIP_DNS_SERVER, NULL, NULL, &size);
    IP_ADAPTER_ADDRESSES* adapters = (IP_ADAPTER_ADDRESSES*)malloc(size);
    if (!adapters) {
        return;
    }
    if (GetAdaptersAddresses(AF_INET, GAA_FLAG_SKIP_ANYCAST | GAA_FLAG_SKIP_MULTICAST | GAA_FLAG_SKIP_DNS_SERVER, NULL, adapters, &size) == NO_ERROR) {
        for (IP_ADAPTER_ADDRESSES* curr = adapters; curr; curr = curr->Next) {
            if (curr->OperStatus == IfOperStatusUp) {
                for (IP_ADAPTER_UNICAST_ADDRESS* addr = curr->FirstUnicastAddress; addr; addr = addr->Next) {
                    if (addr->Address.lpSockaddr->sa_family == AF_INET) {
                        sockaddr_in_t* ipv4 = (sockaddr_in_t*)addr->Address.lpSockaddr;
                        if (ipv4->sin_addr.S_un.S_addr != htonl(INADDR_LOOPBACK)) {
                            inet_ntop(AF_INET, &ipv4->sin_addr, my_ip_string, sizeof(my_ip_string));
                            my_ip_address = ipv4->sin_addr.S_un.S_addr; // adresse brute network-order
                            my_if_index = curr->IfIndex; // carte reseau de cette adresse, pour les stats reseau
                            // ou my_ip_address = ntohl(ipv4->sin_addr.S_un.S_addr); // adresse host-order
                            free(adapters);
                            return;
                        }
                    }
                }
            }
        }
    }
    free(adapters);
    my_ip_string[0] = '\0';  // Aucun IP trouvé
}
void initialize_data() {
    // main cervelet table
    for (int z = 0; z < DIMENSION_Z; z++) {
        for (int y = 0; y < DIMENSION_Y; y++) {
            for (int x = 0; x < DIMENSION_X; x++) {
                memset(crvDatas[z][y][x], 0, TAI_CRVPS); // Zero initialize each element
            }
        }
    }
    // logarithme convertion table from [00000-00127] to [000-255]
    for (uint32_t i = 0; i < 128; i++) {
        transTab_u7_log_to_u8[i] = (uint8_t)(000 + (log(i + 1) - log(00000 + 1)) * (255 - 000) / (log(00127 + 1) - log(00000 + 1)));
    }
    // logarithme convertion table from [00000-32767] to [000-255]
    for(uint32_t i = 0; i < 32768; i++) {
        transTab_u15_log_to_u8[i] = (uint8_t)(000 + (log(i + 1) - log(00000 + 1)) * (255 - 000) / (log(32767 + 1) - log(00000 + 1)));
    }
    // logarithme convertion table from [00000-65535] to [000-255]
    for(uint32_t i = 0; i < 65536; i++) {
        transTab_u16_log_to_u8[i] = (uint8_t)(000 + (log(i + 1) - log(00000 + 1)) * (255 - 000) / (log(65535 + 1) - log(00000 + 1)));
    }
}
void ajouter_note(uint32_t dmdr_usr, uint32_t dmdr_prt, uint32_t demande, uint32_t parametre, uint32_t dest_usr, uint32_t dest_prt) {
    if (dest_usr == 0) { // note locale ; émetteur & destinataire = 0
        uint32_t nbrMess = U32_FROM(localDests[localStackToFill], TAI_LOC_DST, dest_prt, OLD_NMSGS_4);
        if (localStackIndex[localStackToFill] < (LCL_STACK_SIZE - 1) && nbrMess < (LCL_MAX_MSG_PER_DST - 1)) {
            // ajouter la note
            FOR_U32_TO(localNotesStack[localStackToFill], TAI_LOC_NOT, localStackIndex[localStackToFill], OLN_EMM_4) = dmdr_prt;
            FOR_U32_TO(localNotesStack[localStackToFill], TAI_LOC_NOT, localStackIndex[localStackToFill], OLN_DEMC_4) = demande;
            FOR_U32_TO(localNotesStack[localStackToFill], TAI_LOC_NOT, localStackIndex[localStackToFill], OLN_DEMP_4) = parametre;
            FOR_U32_TO(localNotesStack[localStackToFill], TAI_LOC_NOT, localStackIndex[localStackToFill], OLN_DST_4) = dest_prt;
            // incrementation du nombre de messages pour cette portion
            FOR_U32_TO(localDests[localStackToFill], TAI_LOC_DST, dest_prt, OLD_NMSGS_4) = nbrMess + 1;
            localStackIndex[localStackToFill]++;
        }
        else {
            cumulNotesLocalesEnExces++;
        }
    }
    else if (dest_usr < nombreDUtilisateurs) { // note a envoyer (destinataire connu, sinon hors tableau ou en-tete de paquet ecrase)
        uint64_t nbrMess = U64_FROM(toSendUsers[toSendStackToFill], TAI_SND_USR, dest_usr, OSU_NMES_8);
        if (toSendStackIndex[toSendStackToFill] < (SND_STACK_SIZE - 1) && nbrMess < (SND_MAX_MSG_PER_DST - 1)) {
            // ajouter la note
            FOR_U32_TO(toSendNotesStack[toSendStackToFill], TAI_SND_NOT, toSendStackIndex[toSendStackToFill], OSN_EMMU_4) = dmdr_usr;
            FOR_U32_TO(toSendNotesStack[toSendStackToFill], TAI_SND_NOT, toSendStackIndex[toSendStackToFill], OSN_EMMP_4) = dmdr_prt;
            FOR_U32_TO(toSendNotesStack[toSendStackToFill], TAI_SND_NOT, toSendStackIndex[toSendStackToFill], OSN_DEMC_4) = demande;
            FOR_U32_TO(toSendNotesStack[toSendStackToFill], TAI_SND_NOT, toSendStackIndex[toSendStackToFill], OSN_DEMP_4) = parametre;
            FOR_U32_TO(toSendNotesStack[toSendStackToFill], TAI_SND_NOT, toSendStackIndex[toSendStackToFill], OSN_DESU_4) = dest_usr;
            FOR_U32_TO(toSendNotesStack[toSendStackToFill], TAI_SND_NOT, toSendStackIndex[toSendStackToFill], OSN_DESP_4) = dest_prt;
            // incrementation du nombre de messages pour cet utilisateur
            FOR_U64_TO(toSendUsers[toSendStackToFill], TAI_SND_USR, dest_usr, OSU_NMES_8) = nbrMess + 1;
            toSendStackIndex[toSendStackToFill]++;
        }
        else {
            cumulNotesExternesEnExces++;
        }
    }
    else { // destinataire inconnu : note refusee
        cumulNotesDestinataireInconnu++;
    }
}
// courbe de surcharge du pulseur selon l'etape, en 1/16 : 0, 3/4, 1, 7/8, 5/8, 3/8, 2/8, 1/8 (etape >= 8 : 0)
// table + decalage au lieu d'un switch : pas de saut, resultat identique pour une charge de 0 a 127
static const uint8_t coefSurcharge16[8] = { 0, 12, 16, 14, 10, 6, 4, 2 };
static inline __forceinline int8_t surchargeCalculee(int8_t charge, uint8_t etat) {
    return (etat < 8) ? (int8_t)((charge * coefSurcharge16[etat]) >> 4) : 0;
}
// ---------------------------------------------------------- pousse des dendrites (neurone ou segment en etat 01)
// generateur pseudo-aleatoire xorshift32 (les doApplicate local et reseau ne tournent jamais en meme temps)
static uint32_t aleaEtat32 = 0x9E3779B9;
static inline __forceinline uint32_t alea32(void) {
    uint32_t a = aleaEtat32;
    a ^= a << 13;
    a ^= a >> 17;
    a ^= a << 5;
    aleaEtat32 = a;
    return a;
}
#define SEUIL_POUSSE_DENDRITES ((POURCENTAGE_POUSSE_DENDRITES * 256) / 100) // seuil du tirage sur 8 bits
// orientation : 2 bits signes par axe (dx bits 5-4, dy bits 3-2, dz bits 1-0) : 00 = 0, 01 = +1, 11 = -1
#define ORIENT_DX(o) ((int32_t)((int8_t)((o) << 2) >> 6))
#define ORIENT_DY(o) ((int32_t)((int8_t)((o) << 4) >> 6))
#define ORIENT_DZ(o) ((int32_t)((int8_t)((o) << 6) >> 6))
// decalage au hasard de -r a +r a partir de 8 bits du tirage (multiplication + decalage, sans modulo)
#define DECALAGE_ALEA(octet, r) ((int32_t)((((uint32_t)(octet) & 0xFF) * (2 * (uint32_t)(r) + 1)) >> 8) - (int32_t)(r))
static void sub_pousser_dendrite(uint32_t portion, uint8_t typeCreateur8) {
    uint32_t a = alea32();
    // tirage : pas de pousse dans la plupart des cas (sortie immediate)
    if ((a & 0xFF) >= SEUIL_POUSSE_DENDRITES) return;
    // position du createur
    int32_t x = (int32_t)(portion % DIMENSION_X);
    int32_t y = (int32_t)((portion / DIMENSION_X) % DIMENSION_Y);
    int32_t z = (int32_t)(portion / (DIMENSION_X * DIMENSION_Y));
    uint8_t orient8, typeDend, etendue, potSegNouveau, pot8;
    if (typeCreateur8 == TYPE_NEURONE_PARTIEL) {
        orient8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_ORIENT_1);
        // type au hasard parmi les potentiels non nuls (offsets 12 a 15, au plus 4 lectures)
        typeDend = (uint8_t)((a >> 8) & 3);
        pot8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_PRAYO_1 + typeDend);
        for (int i = 0; i < 3 && pot8 == 0; i++) {
            typeDend = (typeDend + 1) & 3;
            pot8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_PRAYO_1 + typeDend);
        }
        if (pot8 == 0) {
            // plus aucun potentiel dendritique : neurone complet
            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_NEURONE_COMPLET;
            return;
        }
        if (typeDend == DENDRITE_RAYONNANT) {
            // rayonnant : simple compteur, segment cree sans potentiel ; etendue lue en offset 11
            // etendue = 0;
            etendue = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_ETRAY_1) & MASQUE_S_ETEND;
            potSegNouveau = 0;
        }
        else {
            // apical, planaire, panier : bits 7-5 = n -> potentiel du segment 2^(n+1)-2 (0 a 254), bits 4-0 = etendue
            etendue = pot8 & MASQUE_S_ETEND;
            potSegNouveau = (uint8_t)((2u << (pot8 >> 5)) - 2);
        }
    }
    else {
        // segment en developpement
        orient8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_ORIENT_1);
        uint8_t typeEtendue8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_TDEND_1);
        typeDend = typeEtendue8 >> DECALAGE_S_TDEND;
        etendue = typeEtendue8 & MASQUE_S_ETEND;
        pot8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_PRSEG_1);
        if (pot8 == 0) {
            // plus de potentiel : segment complet
            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_SEGMENT_COMPLET;
            return;
        }
        // apical : potentiel transmis -1 (chaine) ; planaire et panier : le nouveau a 0 (eventail)
        potSegNouveau = (typeDend == DENDRITE_APICAL) ? (uint8_t)(pot8 - 1) : 0;
    }
    // ancien choix de la case (remplace par les formes ci-dessous) :
    // // case visee (une seule tentative)
    // uint32_t b = alea32();
    // int32_t dx = ORIENT_DX(orient8);
    // int32_t dy = ORIENT_DY(orient8);
    // int32_t dz = ORIENT_DZ(orient8);
    // int32_t cx, cy, cz;
    // switch (typeDend) {
    //     case DENDRITE_APICAL: {
    //         // a "etendue" pas dans la direction de l'orientation
    //         int32_t pas = (etendue != 0) ? etendue : 1;
    //         cx = x + pas * dx;
    //         cy = y + pas * dy;
    //         cz = z + pas * dz;
    //         break;
    //     }
    //     case DENDRITE_RAYONNANT: {
    //         // une voisine au hasard
    //         cx = x + DECALAGE_ALEA(b, 1);
    //         cy = y + DECALAGE_ALEA(b >> 8, 1);
    //         cz = z + DECALAGE_ALEA(b >> 16, 1);
    //         break;
    //     }
    //     default: {
    //         // planaire et panier : au hasard dans le diametre "etendue" autour du createur
    //         int32_t r = (etendue >> 1) ? (etendue >> 1) : 1;
    //         int32_t ox = DECALAGE_ALEA(b, r);
    //         int32_t oy = DECALAGE_ALEA(b >> 8, r);
    //         int32_t oz = DECALAGE_ALEA(b >> 16, r);
    //         if (typeDend == DENDRITE_PLANAIRE) {
    //             // plan a peu pres perpendiculaire a l'orientation : composante de l'axe principal mise a 0
    //             if (dx != 0) ox = 0;
    //             else if (dy != 0) oy = 0;
    //             else oz = 0;
    //         }
    //         cx = x + ox;
    //         cy = y + oy;
    //         cz = z + oz;
    //         break;
    //     }
    // }
    // case visee (une seule tentative) ; d = orientation, axe principal = premier axe non nul de d
    uint32_t b = alea32();
    int32_t dx = ORIENT_DX(orient8);
    int32_t dy = ORIENT_DY(orient8);
    int32_t dz = ORIENT_DZ(orient8);
    int32_t r = (etendue != 0) ? etendue : 1;
    int32_t cx, cy, cz;
    if (typeDend == DENDRITE_APICAL) {
        // ligne droite a l'oppose de la direction, pas = etendue (neurone puis chaque segment)
        cx = x - r * dx;
        cy = y - r * dy;
        cz = z - r * dz;
    }
    else if (typeCreateur8 == TYPE_NEURONE_PARTIEL && typeDend != DENDRITE_RAYONNANT) {
        // premier segment planaire : 1 case vers l'avant ; premier segment panier : 1 case vers l'arriere
        int32_t sens = (typeDend == DENDRITE_PLANAIRE) ? 1 : -1;
        cx = x + sens * dx;
        cy = y + sens * dy;
        cz = z + sens * dz;
    }
    else {
        // decalage au hasard dans le cube de demi-arete etendue
        int32_t ox = DECALAGE_ALEA(b, r);
        int32_t oy = DECALAGE_ALEA(b >> 8, r);
        int32_t oz = DECALAGE_ALEA(b >> 16, r);
        if (typeDend == DENDRITE_PLANAIRE) {
            // carre perpendiculaire a la direction : composante de l'axe principal a 0
            if (dx != 0) ox = 0;
            else if (dy != 0) oy = 0;
            else oz = 0;
        }
        else if (typeDend == DENDRITE_PANIER) {
            // demi-cube vers l'arriere : composante de l'axe principal du cote oppose a la direction
            if (dx != 0) ox = (ox < 0 ? -ox : ox) * -dx;
            else if (dy != 0) oy = (oy < 0 ? -oy : oy) * -dy;
            else if (dz != 0) oz = (oz < 0 ? -oz : oz) * -dz;
        }
        // rayonnant : cube complet autour du neurone
        cx = x + ox;
        cy = y + oy;
        cz = z + oz;
    }
    // hors du cerveau : abandon
    if ((uint32_t)cx >= DIMENSION_X || (uint32_t)cy >= DIMENSION_Y || (uint32_t)cz >= DIMENSION_Z) return;
    uint32_t cible = (uint32_t)cx + (uint32_t)cy * DIMENSION_X + (uint32_t)cz * DIMENSION_X * DIMENSION_Y;
    // case non vide (y compris portion morte en etat 11) : abandon, on reessaiera a une prochaine surcharge
    if (U8_FROM(crvDatas, TAI_CRVPS, cible, OCP_TYPESTEV_1) != 0) return;
    // creation du segment amont (case remise a 0 avant : un pulseur a pu y laisser une charge)
    memset((uint8_t*)crvDatas + (size_t)cible * TAI_CRVPS, 0, TAI_CRVPS);
    prt_xyz nouveau = { (uint16_t)cx, (uint16_t)cy, (uint16_t)cz };
    prt_xyz createur = { (uint16_t)x, (uint16_t)y, (uint16_t)z };
    sub_creer_segment_dendritique(nouveau, (potSegNouveau != 0) ? TYPE_SEGMENT_PARTIEL : TYPE_SEGMENT_COMPLET, 0, createur, 0, potSegNouveau, PSYNA_CREATION_SEGMENT, typeDend, etendue, orient8);
    // mise a jour du createur
    if (typeCreateur8 == TYPE_NEURONE_PARTIEL) {
        // rayonnant : -1 ; apical, planaire, panier : potentiel entierement consomme
        FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_PRAYO_1 + typeDend) = (typeDend == DENDRITE_RAYONNANT) ? (uint8_t)(pot8 - 1) : 0;
        // les 4 potentiels dendritiques (offsets 12 a 15) a 0 : neurone complet (une seule lecture 32 bits)
        if (U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_PRAYO_1) == 0) {
            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_NEURONE_COMPLET;
        }
    }
    else {
        // apical : le sien a 0 ; planaire et panier : le sien -1
        uint8_t potRestant8 = (typeDend == DENDRITE_APICAL) ? 0 : (uint8_t)(pot8 - 1);
        FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_S_PRSEG_1) = potRestant8;
        if (potRestant8 == 0) {
            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_SEGMENT_COMPLET;
        }
    }
}
// ---------------------------------------------------------- developpement axonal
// creation d'une extension a DISTANCE_EXTENSION pas dans la direction de l'orientation, avec potentiel = potentiel du parent - 1
// le parent (neurone ou extension) est chaine sur elle (champ suivant, offset 16/20). Retour : 1 si creee, 0 sinon
static int sub_pousser_extension(uint32_t portion, uint8_t orient8, uint8_t potentielParent8) {
    if (potentielParent8 == 0) return 0;
    int32_t x = (int32_t)(portion % DIMENSION_X);
    int32_t y = (int32_t)((portion / DIMENSION_X) % DIMENSION_Y);
    int32_t z = (int32_t)(portion / (DIMENSION_X * DIMENSION_Y));
    // int32_t cx = x + DISTANCE_EXTENSION * ORIENT_DX(orient8);
    // int32_t cy = y + DISTANCE_EXTENSION * ORIENT_DY(orient8);
    // int32_t cz = z + DISTANCE_EXTENSION * ORIENT_DZ(orient8);
    // position nominale + dispersion aleatoire dans un cube de demi-arete ALEA_POSITION_EXTENSION (un seul tirage par essai)
    uint32_t b = alea32();
    int32_t cx = x + DISTANCE_EXTENSION * ORIENT_DX(orient8) + DECALAGE_ALEA(b, ALEA_POSITION_EXTENSION);
    int32_t cy = y + DISTANCE_EXTENSION * ORIENT_DY(orient8) + DECALAGE_ALEA(b >> 8, ALEA_POSITION_EXTENSION);
    int32_t cz = z + DISTANCE_EXTENSION * ORIENT_DZ(orient8) + DECALAGE_ALEA(b >> 16, ALEA_POSITION_EXTENSION);
    // hors du cerveau ou case non vide (y compris orientation nulle) : abandon, on reessaiera
    if ((uint32_t)cx >= DIMENSION_X || (uint32_t)cy >= DIMENSION_Y || (uint32_t)cz >= DIMENSION_Z) return 0;
    uint32_t cible = (uint32_t)cx + (uint32_t)cy * DIMENSION_X + (uint32_t)cz * DIMENSION_X * DIMENSION_Y;
    if (U8_FROM(crvDatas, TAI_CRVPS, cible, OCP_TYPESTEV_1) != 0) return 0;
    memset((uint8_t*)crvDatas + (size_t)cible * TAI_CRVPS, 0, TAI_CRVPS);
    uint8_t potentiel8 = (uint8_t)(potentielParent8 - 1);
    prt_xyz nouvelle = { (uint16_t)cx, (uint16_t)cy, (uint16_t)cz };
    // sans suivante ni destination ; etat 01 (recherche de fille) si potentiel restant, sinon 10
    sub_creer_extension_axonale(nouvelle, (potentiel8 != 0) ? TYPE_EXTENSION_PARTIEL : TYPE_EXTENSION_COMPLET, 0, pxyz_null, 0, pxyz_null, 0, potentiel8, MASSE_STANDARD_BLOCS_BOUTONS, VALEUR_STANDARD_BLOCS_BOUTONS);
    FOR_U8_TO(crvDatas, TAI_CRVPS, cible, OCP_E_ORIENT_1) = orient8;
    // chainage du parent sur la nouvelle extension (local)
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_N_4) = cible;
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_U_4) = 0;
    return 1;
}
// recherche d'une destination : une seule case tiree dans le cube de demi-arete ETENDUE_RECHERCHE_DESTINATION
// branchement si segment vivant, niveau TAC valable (ni 0 ni 255) et PSYNA >= |bloc de boutons|
static void sub_chercher_destination(uint32_t portion) {
    uint32_t b = alea32();
    int32_t cx = (int32_t)(portion % DIMENSION_X) + DECALAGE_ALEA(b, ETENDUE_RECHERCHE_DESTINATION);
    int32_t cy = (int32_t)((portion / DIMENSION_X) % DIMENSION_Y) + DECALAGE_ALEA(b >> 8, ETENDUE_RECHERCHE_DESTINATION);
    int32_t cz = (int32_t)(portion / (DIMENSION_X * DIMENSION_Y)) + DECALAGE_ALEA(b >> 16, ETENDUE_RECHERCHE_DESTINATION);
    if ((uint32_t)cx >= DIMENSION_X || (uint32_t)cy >= DIMENSION_Y || (uint32_t)cz >= DIMENSION_Z) return;
    uint32_t cible = (uint32_t)cx + (uint32_t)cy * DIMENSION_X + (uint32_t)cz * DIMENSION_X * DIMENSION_Y;
    // segment vivant uniquement (jamais un neurone)
    uint8_t typeCible8 = U8_FROM(crvDatas, TAI_CRVPS, cible, OCP_TYPESTEV_1);
    if (typeCible8 < TYPE_SEGMENT_GERME || typeCible8 > TYPE_SEGMENT_COMPLET) return;
    // niveau TAC : 0 = pas de neurone au bout, 255 = chaine trop longue
    uint8_t tac8 = U8_FROM(crvDatas, TAI_CRVPS, cible, OCP_NIVACTMP_1);
    if (tac8 == 0 || tac8 == 255) return;
    // potentiel synaptique suffisant pour la valeur absolue du bloc
    int8_t bloc8 = S8_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_BSYNV_1);
    uint16_t valeurAbsolue16 = (uint16_t)(bloc8 < 0 ? -bloc8 : bloc8);
    uint16_t psyna16 = U16_FROM(crvDatas, TAI_CRVPS, cible, OCP_S_PSYNA_2);
    if (psyna16 < valeurAbsolue16) return;
    // branchement
    FOR_U16_TO(crvDatas, TAI_CRVPS, cible, OCP_S_PSYNA_2) = psyna16 - valeurAbsolue16;
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_DST_N_4) = cible;
    FOR_U32_TO(crvDatas, TAI_CRVPS, portion, OCP_E_DST_U_4) = 0;
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_NIVACTMP_1) = (uint8_t)(tac8 + 1); // duree de ligne = TAC + 1
    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_CACTT_1) = 0;
}
static inline __forceinline uint32_t doApplicate_MSG_LEC_1(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // charge actuelle
        int16_t chargeD16 = S16_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2);
        // surcharge
        int32_t chargeD32 = (int32_t)(chargeD16) + param;
        // limitations
        chargeD32 = (chargeD32 > CHARGE_MINI) ? chargeD32 : CHARGE_MINI;
        chargeD32 = (chargeD32 < CHARGE_MAXI) ? chargeD32 : CHARGE_MAXI;
        // enregistrement de la nouvelle charge
        FOR_S16_TO(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2) = (int16_t)chargeD32;
        // // type de la destination (pour le developpement)
        // uint8_t typeDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1);
        // // developpement : neurone ou segment en etat 01 -> tentative de pousse d'un segment amont
        // if (typeDest8 == TYPE_NEURONE_PARTIEL || typeDest8 == TYPE_SEGMENT_PARTIEL) sub_pousser_dendrite(dst_p, typeDest8);
        // -> abandonne : le developpement ne depend plus des surcharges (pousse automatique en etat 01, dans ProcessThread)
        // sortie
        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_PUL_1(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // charge actuelle
        int16_t chargeD16 = S16_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2);
        // surcharge
        int32_t chargeD32 = (int32_t)(chargeD16)+param;
        // limitations
        chargeD32 = (chargeD32 > CHARGE_MINI) ? chargeD32 : CHARGE_MINI;
        chargeD32 = (chargeD32 < CHARGE_MAXI) ? chargeD32 : CHARGE_MAXI;
        // enregistrement de la nouvelle charge
        FOR_S16_TO(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2) = (int16_t)chargeD32;
        // // type de la destination (pour le developpement)
        // uint8_t typeDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1);
        // // developpement : neurone ou segment en etat 01 -> tentative de pousse d'un segment amont
        // if (typeDest8 == TYPE_NEURONE_PARTIEL || typeDest8 == TYPE_SEGMENT_PARTIEL) sub_pousser_dendrite(dst_p, typeDest8);
        // -> abandonne : le developpement ne depend plus des surcharges (pousse automatique en etat 01, dans ProcessThread)
        // sortie
        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_SEG_1(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // destination vide (type 0) ou morte (etat 11) : pas de surcharge, on signale la mort a l'emetteur
        uint8_t typeDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1);
        if (typeDest8 == 0 || (typeDest8 & 3) == 3) {
            ajouter_note(uid_mine, dst_p, MSG_MORT, NOT_USED, dem_u, dem_p);
            return 0;
        }
        // charge actuelle
        int16_t chargeD16 = S16_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2);
        // surcharge
        int32_t chargeD32 = (int32_t)(chargeD16) + param;
        // limitations
        chargeD32 = (chargeD32 > CHARGE_MINI) ? chargeD32 : CHARGE_MINI;
        chargeD32 = (chargeD32 < CHARGE_MAXI) ? chargeD32 : CHARGE_MAXI;
        // enregistrement de la nouvelle charge
        FOR_S16_TO(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2) = (int16_t)chargeD32;
        // // developpement : neurone ou segment en etat 01 -> tentative de pousse d'un segment amont
        // if (typeDest8 == TYPE_NEURONE_PARTIEL || typeDest8 == TYPE_SEGMENT_PARTIEL) sub_pousser_dendrite(dst_p, typeDest8);
        // -> abandonne : le developpement ne depend plus des surcharges (pousse automatique en etat 01, dans ProcessThread)
        // extraction de l'activité
        uint8_t activ = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1);
        // niveau TAC de cette portion (neurone = 1, segment = calcule, 0 = pas de neurone au bout)
        uint8_t nivTac = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1);
        // étape suivante : activite (octet bas) + niveau TAC (octet 2) renvoyes a l'amont
        // ajouter_note(uid_mine, dst_p, MSG_SEG_1A, (uint32_t)activ, dem_u, dem_p);
        ajouter_note(uid_mine, dst_p, MSG_SEG_1A, (uint32_t)activ | ((uint32_t)nivTac << 8), dem_u, dem_p);
        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_SEG_1A(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // affectation de l'activité renvoyée (octet bas)
        // FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1) = (uint8_t)param;
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1) = (uint8_t)(param & 0xFF);
        // niveau TAC de ce segment = TAC de l'aval + traversee de la charge (NbrCharges = 1 + piles valides) + 1 cycle de remontee
        // 0 = pas de neurone au bout, 255 = chaine trop longue (plafond)
        uint32_t tacAval = (param >> 8) & 0xFF;
        uint32_t tacSegment = 0;
        if (tacAval != 0) {
            tacSegment = tacAval + U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_S_NBRCH_1) + 1;
            tacSegment = (tacSegment > 255) ? 255 : tacSegment;
        }
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1) = (uint8_t)tacSegment;
        // sortie
        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_ACT_1(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
    // auto activation
    FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1) = 1;
    return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_EXT_1A(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // s'auto-activer : au cycle de traitement suivant, le ProcessThread enverra
        // MSG_EXT_1B a la destination (locale ou externe) et MSG_EXT_1A a l'extension suivante
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1) = 1;
        return 0;
        // ancien corps (bug 14 : MSG_EXT_1B renvoye a l'emetteur dem_u/dem_p au lieu de la destination,
        // et double surcharge avec le ProcessThread) :
//        // s'auto-activer
//        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1) = 1;
//        // destination locale
//        uint32_t destinU = U32_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_DST_U_4);
//        if (destinU == 0) {
//            // présence d'une destination
//            uint32_t destinN = U32_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_DST_N_4);
//            if (destinN != 0) {
//                // activer le compteur
//                FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_CACTT_1) = 1;
//                // surcharge de la destination
//                int8_t surcharge8 = S8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNV_1);
//                // demande de surcharge simple
//                ajouter_note(uid_mine, dst_p, MSG_EXT_1B, (int32_t)surcharge8, dem_u, dem_p);
//                return 0;
//            }
//            else {
//                // générer une pousse ?
//                return 0;
//            }
//        }
//        else {
//            return 0; // ???
//        }
//        // sortie
//        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_EXT_1B(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // destination vide (type 0) ou morte (etat 11) : pas de surcharge, on signale la mort a l'extension
        uint8_t typeDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1);
        if (typeDest8 == 0 || (typeDest8 & 3) == 3) {
            ajouter_note(uid_mine, dst_p, MSG_MORT, NOT_USED, dem_u, dem_p);
            return 0;
        }
        // charge actuelle
        int16_t chargeD16 = S16_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2);
        // surcharge
        int32_t chargeD32 = (int32_t)(chargeD16) + param;
        chargeD32 = (chargeD32 > CHARGE_MINI) ? chargeD32 : CHARGE_MINI;
        chargeD32 = (chargeD32 < CHARGE_MAXI) ? chargeD32 : CHARGE_MAXI;
        // enregistrement de la nouvelle charge
        FOR_S16_TO(crvDatas, TAI_CRVPS, dst_p, OCP_CHARG0_2) = (int16_t)chargeD32;
        // // developpement : neurone ou segment en etat 01 -> tentative de pousse d'un segment amont
        // if (typeDest8 == TYPE_NEURONE_PARTIEL || typeDest8 == TYPE_SEGMENT_PARTIEL) sub_pousser_dendrite(dst_p, typeDest8);
        // -> abandonne : le developpement ne depend plus des surcharges (pousse automatique en etat 01, dans ProcessThread)
        // sortie
        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_EXT_2A(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // destination vide (type 0) ou morte (etat 11) : on signale la mort au lieu du TAC
        uint8_t typeDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1);
        if (typeDest8 == 0 || (typeDest8 & 3) == 3) {
            ajouter_note(uid_mine, dst_p, MSG_MORT, NOT_USED, dem_u, dem_p);
            return 0;
        }
        // la destination repond toujours, avec son activite (retroactivite remontee depuis le neurone : 1 ou 0)
        uint8_t actDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1); // --------------------- DST
        // niveau TAC de la destination, renvoye dans l'octet 2 (pour la duree de ligne de l'extension)
        uint8_t tacDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1); // --------------------- DST
        // ajouter_note(uid_mine, dst_p, MSG_EXT_2B, (uint32_t)actDest8, dem_u, dem_p);
        ajouter_note(uid_mine, dst_p, MSG_EXT_2B, (uint32_t)actDest8 | ((uint32_t)tacDest8 << 8), dem_u, dem_p);
        return 0;
        // ancien corps : ne repondait que si la destination etait active, et renvoyait son NIVACTMP (toujours 1)
        // // activité de la destination
        // uint8_t actDest8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_ACTIVITE_1); // --------------------- DST
        // if (actDest8 != 0) {
        //     // auto-modification par rétro-action
        //     uint8_t nivActivDest = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1); // ----------- DST
        //     // demande d'activité de la destination
        //     ajouter_note(uid_mine, dst_p, MSG_EXT_2B, (uint32_t)nivActivDest, dem_u, dem_p);
        //     return 0;
        // }
        // // sortie
        // return NOT_ACTIVE;
}
static inline __forceinline uint32_t doApplicate_MSG_EXT_2B(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // param = activite de la destination (octet bas) + niveau TAC de la destination (octet 2)
        // mise a jour de la duree de ligne : TAC destination + 1 (0 si pas de neurone au bout ou chaine trop longue)
        uint8_t ancienneDuree8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1);
        uint32_t tacDest = (param >> 8) & 0xFF;
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1) = (tacDest == 0 || tacDest >= 255) ? 0 : (uint8_t)(tacDest + 1); // 255 : branchement a refuser (non code)
        if (ancienneDuree8 == 0) {
            // simple demande de TAC (duree inconnue) : pas d'apprentissage
            FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_CACTT_1) = 0;
            return 0;
        }
        // masse figee (PSYNA de la destination epuise) : le bloc n'evolue plus
        uint8_t masblocb8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNM_1);
        if (masblocb8 == MASSE_FIGEE) {
            FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_CACTT_1) = 0;
            return 0;
        }
        // modification de la valeur du bloc de boutons
        int8_t valblocb8 = S8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNV_1);
        int32_t ancienneValeurAbsolue = (valblocb8 < 0) ? -valblocb8 : valblocb8;
        // if (param != 0) {
        if ((param & 0xFF) != 0) {
            // retroactivite presente au bon moment : cette liberation a contribue au declenchement
            valblocb8 = (valblocb8 >= MAXI_VALBB ? MAXI_VALBB : valblocb8 + 1);
        }
        else {
            valblocb8 = (valblocb8 <= MINI_VALBB ? MINI_VALBB : valblocb8 - 1);
        }
        // ancien calcul : comparait CACTT au NIVACTMP de la destination (toujours 1), jamais egal
        // uint8_t comptAct8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_CACTT_1);
        // // modification de la valeur du bloc de boutons
        // int8_t valblocb8;
        // if (comptAct8 != (uint8_t)param) {
        //     valblocb8 = S8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNV_1);
        //     valblocb8 = (valblocb8 <= MINI_VALBB ? MINI_VALBB : valblocb8 - 1);
        // }
        // else {
        //     valblocb8 = S8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNV_1);
        //     valblocb8 = (valblocb8 >= MAXI_VALBB ? MAXI_VALBB : valblocb8 + 1);
        // }
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNV_1) = valblocb8;
        // variation de la valeur absolue du bloc : le PSYNA de la destination varie d'autant (message)
        int32_t variation = ((valblocb8 < 0) ? -valblocb8 : valblocb8) - ancienneValeurAbsolue;
        if (variation != 0) {
            uint32_t destinN = U32_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_DST_N_4);
            if (destinN != 0) {
                ajouter_note(uid_mine, dst_p, MSG_PSYN, (uint32_t)variation, U32_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_DST_U_4), destinN);
            }
        }
        // modification de la masse de bloc de boutons
        // uint8_t masblocb8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNM_1); (deja lue plus haut)
        masblocb8 = (masblocb8 >= MAXI_MASSEBB ? MAXI_MASSEBB : masblocb8 + 1);
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNM_1) = masblocb8;
        // neutraliser le compteur d'activité
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_CACTT_1) = 0;
        // sortie
        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_MORT(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // la destination (aval) de cette portion est morte ou vide
        uint8_t typeSoi8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1);
        switch (typeSoi8) {
            case TYPE_SEGMENT_GERME:
            case TYPE_SEGMENT_PARTIEL:
            case TYPE_SEGMENT_COMPLET: {
                // passage en etat 11 (mort) definitif : il repondra MSG_MORT a son amont
                // (l'etat 11 empeche qu'un developpement ne reutilise cet emplacement)
                FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1) = TYPE_SEGMENT_MORT;
                // piles, charge et activite laissees telles quelles : en etat 11 plus rien ne les lit
                // // offset 4 (niveau TAC, sans objet une fois mort) = compte a rebours avant remise a 0
                // FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1) = DUREE_ETAT_MORT;
                // -> abandonne : plus de remise a 0, la portion reste morte (nettoyage general a creer plus tard)
                return 0;
            }
            case TYPE_EXTENSION_GERME:
            case TYPE_EXTENSION_PARTIEL:
            case TYPE_EXTENSION_COMPLET: {
                // l'extension ne meurt pas : bloc de boutons reinitialise, plus de destination
                // (recherche d'un segment proche pour se rebrancher : non codee, voir roadmap)
                FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNV_1) = VALEUR_STANDARD_BLOCS_BOUTONS;
                FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNM_1) = MASSE_STANDARD_BLOCS_BOUTONS;
                FOR_U32_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_DST_N_4) = 0;
                FOR_U32_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_DST_U_4) = 0;
                FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_NIVACTMP_1) = 0;
                FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_CACTT_1) = 0;
                return 0;
            }
            default:
                // autres types (deja mort, vide, neurone, pulseur, lecteur) : rien
                return 0;
        }
}
static inline __forceinline uint32_t doApplicate_MSG_PSYN(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // segment vivant uniquement (sinon : ignore)
        uint8_t typeSoi8 = U8_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_TYPESTEV_1);
        if (typeSoi8 < TYPE_SEGMENT_GERME || typeSoi8 > TYPE_SEGMENT_COMPLET) return 0;
        // PSYNA -= variation (signee) de la valeur absolue du bloc de l'extension
        int32_t psyna32 = (int32_t)U16_FROM(crvDatas, TAI_CRVPS, dst_p, OCP_S_PSYNA_2) - (int32_t)param;
        if (psyna32 < 0) {
            // epuise : PSYNA a 0 et masse de l'extension figee
            FOR_U16_TO(crvDatas, TAI_CRVPS, dst_p, OCP_S_PSYNA_2) = 0;
            ajouter_note(uid_mine, dst_p, MSG_PSYZ, NOT_USED, dem_u, dem_p);
            return 0;
        }
        FOR_U16_TO(crvDatas, TAI_CRVPS, dst_p, OCP_S_PSYNA_2) = (uint16_t)(psyna32 > 65535 ? 65535 : psyna32);
        return 0;
}
static inline __forceinline uint32_t doApplicate_MSG_PSYZ(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
        // PSYNA de la destination epuise : masse infinie, le bloc de boutons n'evoluera plus
        FOR_U8_TO(crvDatas, TAI_CRVPS, dst_p, OCP_E_BSYNM_1) = MASSE_FIGEE;
        return 0;
}
static inline __forceinline uint32_t doApplicate(uint32_t dem_u, uint32_t dem_p, uint32_t dmand, uint32_t param, uint32_t dst_p) {
    // application de la demande
    switch (dmand) {
        // ----------------------------------------------------------
        // Chaine de contrôle
        case SYS_CLNT_1: { // demande de connexion au reseau neuronal
            if (!net_Server) {
                // pas serveur maitre
                // renvoyer l'adresse du serveur maitre
                // -> SYS_CLNT_1A
            }
            else {
                // verifier si l'adresse IP existe déjà dans la liste
                // si oui : renvoyer juste le numero d'utilisateur correspondant
                // si non :
                // - enregistrer le client dans la liste des utilisateurs
                // - renvoyer le numéro
                // -> SYS_CLNT_1B
            }
            return 0;
        }
        case SYS_CLNT_1A: { // retour : pas le bon serveur
            if (net_Client && !net_Linked) {
                // recuperer l'adresse du bon serveur maitre
                // renvoi de la demande
                // -> SYS_CLNT_1
            }
            return 0;
        }
        case SYS_CLNT_1B: { // retour serveur ok + numero à utiliser
            if (net_Client && !net_Linked) {
                // verifier la correspondance émetteur <-> demande ? mode net_trust ?
                // renumeroter son propre userId
                // net_Linked = TRUE;
                // demander la table des utilisateurs complète
                // -> SYS_CLNT_1B1
            }
            return 0;
        }
        case SYS_CLNT_1B1: { // demande de table d'utilisateurs
            if (net_Server) {
                // renvoyer la liste des utilisateurs n° avec ip et port
                // -> SYS_CLNT_1B1A multiples
            }
            return 0;
        }
        case SYS_CLNT_1B1A: { // retour d'une identification d'utilisateur
            if (net_Client && net_Linked) {
                // verifier la correspondance émetteur <-> maitre ? mode net_trust ?
                // enregistrer le nouvel utilisateur dans la table
            }
            return 0;
        }
        // ----------------------------------------------------------
        // Pseudo chaine de numero de boucle
        // tout envoi de pack d'un client contient son numéro de boucle (main_loop_id)
        //      pour validation par le serveur à réception
        // en cas de décalage trop grand (selon DIRECT_APPLICATIONS_FREQUENCY)
        //      le serveur (net_Server) envoie son numéro de boucle
        // le client (net_Linked) qui reçoit ça se re-cale dessus



        // ----------------------------------------------------------
        // Chaine Lecteur
        case MSG_LEC_1: return doApplicate_MSG_LEC_1(dem_u, dem_p, dmand, param, dst_p);
        // Chaine Pulseur
        case MSG_PUL_1: return doApplicate_MSG_PUL_1(dem_u, dem_p, dmand, param, dst_p);
        // Chaine Segment
        case MSG_SEG_1: return doApplicate_MSG_SEG_1(dem_u, dem_p, dmand, param, dst_p);
        case MSG_SEG_1A: return doApplicate_MSG_SEG_1A(dem_u, dem_p, dmand, param, dst_p);
        // Chaine Neurone
        case MSG_ACT_1: return doApplicate_MSG_ACT_1(dem_u, dem_p, dmand, param, dst_p);
        // Chaine Extension
        case MSG_EXT_1A: return doApplicate_MSG_EXT_1A(dem_u, dem_p, dmand, param, dst_p);
        case MSG_EXT_1B: return doApplicate_MSG_EXT_1B(dem_u, dem_p, dmand, param, dst_p);
        case MSG_EXT_2A: return doApplicate_MSG_EXT_2A(dem_u, dem_p, dmand, param, dst_p);
        case MSG_EXT_2B: return doApplicate_MSG_EXT_2B(dem_u, dem_p, dmand, param, dst_p);
        // Chaine Mort
        case MSG_MORT: return doApplicate_MSG_MORT(dem_u, dem_p, dmand, param, dst_p);
        // Chaine Potentiel synaptique
        case MSG_PSYN: return doApplicate_MSG_PSYN(dem_u, dem_p, dmand, param, dst_p);
        case MSG_PSYZ: return doApplicate_MSG_PSYZ(dem_u, dem_p, dmand, param, dst_p);
        // code inconnu ou non traite (MSG_DACT, MSG_IERR, SYS_LOOP, autre version...) : compte et ignore
        default:
            InterlockedIncrement64((volatile LONG64*)&cumulMessagesInconnus);
            return 0;
    }
}
int read_input_file() {
    HANDLE fileHandle = CreateFileA(INPUT_FILE_NAME, GENERIC_READ, 0, NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    if (fileHandle == INVALID_HANDLE_VALUE) {
        printf("Failed to open input text file");
        return 0;
    }
    LARGE_INTEGER fileSize;
    if (!GetFileSizeEx(fileHandle, &fileSize)) {
        printf("Failed to get file size");
        CloseHandle(fileHandle);
        return 0;
    }
    uint16_t maxSize = NOMBRE_MAX_SEGMENTS_TEXTE * LARGEUR_DE_SEGMENT_DE_TEXTE;
    if (fileSize.QuadPart > maxSize) {
        longueur_Texte = maxSize;
    }
    else {
        longueur_Texte = (uint16_t)fileSize.QuadPart;
    }
    // +8 : le lecteur lit 8 octets d'un coup (uint64_t), marge pour ne pas deborder en fin de texte
    rawData_Texte = (uint8_t*)malloc((size_t)longueur_Texte + 8);
    if (!rawData_Texte) {
        printf("Failed to allocate memory for text data");
        CloseHandle(fileHandle);
        return 0;
    }
    DWORD bytesRead;
    if (!ReadFile(fileHandle, rawData_Texte, (DWORD)longueur_Texte, &bytesRead, NULL) || bytesRead != longueur_Texte) {
        printf("Failed to read input file.");
        free(rawData_Texte);
        CloseHandle(fileHandle);
        return 0;
    }
    memset(rawData_Texte + longueur_Texte, 0, 8); // marge a zero
    CloseHandle(fileHandle);
    return 1;
}
int load_cervelet() {
    // Ouverture du fichier
    HANDLE Filehandle = CreateFileA(
        CERVELET_FILE_NAME, GENERIC_READ, 0, NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    if (Filehandle == INVALID_HANDLE_VALUE) {
        printf("Erreur ouverture fichier");
        return 0;
    }
    LARGE_INTEGER longueurFichier;
    if (!GetFileSizeEx(Filehandle, &longueurFichier)) {
        printf("Erreur obtention taille fichier");
        CloseHandle(Filehandle);
        return 0;
    }
    // Vérification cohérence longueur
    if (longueurFichier.QuadPart != NBR_CRVPS * TAI_CRVPS) {
        printf("Erreur: taille fichier incorrecte\n");
        CloseHandle(Filehandle);
        return 0;
    }
    // Lecture du contenu dans portions
    DWORD bytesRead;
    if (!ReadFile(Filehandle, crvDatas, (DWORD)longueurFichier.QuadPart, &bytesRead, NULL)
        || bytesRead != (DWORD)longueurFichier.QuadPart) {
        printf("Erreur lecture fichier");
        CloseHandle(Filehandle);
        return 0;
    }
    // Fermeture du fichier
    CloseHandle(Filehandle);
    // Recherche des portions sources et écriture des paramètres
    uint64_t adresse = (uint64_t)(uintptr_t)rawData_Texte;
    for (uint32_t numPort = 0; numPort < NBR_CRVPS; numPort++) {
        uint8_t TypeDePortion = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_TYPESTEV_1);
        if (TypeDePortion == TYPE_SOURCE) {
            FOR_U64_TO(crvDatas, TAI_CRVPS, numPort, OCP_D_ADDRS_8) = adresse;
        }
    }
    return 1;
}
int save_cervelet() {
    // Ouverture du fichier en mode écriture
    HANDLE Filehandle = CreateFileA(
        CERVELET_FILE_NAME, GENERIC_WRITE, 0, NULL, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
    if (Filehandle == INVALID_HANDLE_VALUE) {
        printf("Erreur ouverture fichier pour sauvegarde");
        return 0;
    }
    // Écriture du contenu des portions dans le fichier
    DWORD bytesWritten;
    if (!WriteFile(Filehandle, crvDatas, NBR_CRVPS * TAI_CRVPS, &bytesWritten, NULL)) {
        printf("Erreur écriture fichier");
        CloseHandle(Filehandle);
        return 0;
    }
    if (bytesWritten != NBR_CRVPS * TAI_CRVPS) {
        printf("Erreur: nombre d'octets écrits incorrect\n");
        CloseHandle(Filehandle);
        return 0;
    }
    // Fermeture du fichier
    CloseHandle(Filehandle);
    return 1;
}
#pragma endregion
#pragma region // ------------------------------------------------------------------------- OUTILS CONSOLE ET GRAPHIQUE
// outils console
void CleanupConsole() {
    FreeConsole();
    printf("Console released successfully.\n");
}
void ecrire_ligne_4(HANDLE consoleHandle, const char* texte, int64_t nombre, SHORT positionX, SHORT positionY) {
    // Positionnement eventuel du curseur
    if ((positionX != -1) && (positionY != -1)) {
        COORD coord;
        coord.X = positionX;
        if (positionY != -1) {
            coord.Y = positionY;
        }
        else {
            CONSOLE_SCREEN_BUFFER_INFO csbi;
            if (!GetConsoleScreenBufferInfo(consoleHandle, &csbi)) {
                printf("Erreur (%d) lors de la recuperation des informations de la console (%p).\n", GetLastError(), consoleHandle);
                return;
            }
            coord.Y = csbi.dwCursorPosition.Y;
        }
        SetConsoleCursorPosition(consoleHandle, coord);
    }
    // Initialisation de la chaine
    memset(ligneAEcrire, ' ', LONGUEUR_LIGNES);
    ligneAEcrire[LONGUEUR_LIGNES] = '\0';
    // Prefixe
    ligneAEcrire[0] = '#';
    ligneAEcrire[1] = ' ';
    // Texte
    if (texte) {
        size_t maxTexteLength = LONGUEUR_LIGNES - NOMBRE_CARS_AVANT - NOMBRE_CARS_APRES;
        size_t i = 0;
        while (i < maxTexteLength && texte[i] != '\0') {
            ligneAEcrire[i + NOMBRE_CARS_AVANT] = texte[i];
            i++;
        }
    }
    // Suffixe
    ligneAEcrire[LONGUEUR_LIGNES - 2] = ' ';
    ligneAEcrire[LONGUEUR_LIGNES - 1] = '#';
    // Ajout eventuel du nombre
    if (nombre != -1) {
        char nombreStr[21]; // Buffer for 64-bit number
        snprintf(nombreStr, sizeof(nombreStr), "%lld", nombre);
        size_t nombreLen = strlen(nombreStr);
        if (nombreLen < LONGUEUR_LIGNES - NOMBRE_CARS_AVANT - NOMBRE_CARS_APRES) {
            size_t i = 0;
            while (i < nombreLen) {
                ligneAEcrire[LONGUEUR_LIGNES - NOMBRE_CARS_APRES - nombreLen + i] = nombreStr[i];
                i++;
            }
        }
        else {
            ligneAEcrire[LONGUEUR_LIGNES - 3] = '?';
        }
    }
    // Write the line to the console
    DWORD written;
    WriteConsoleA(consoleHandle, ligneAEcrire, (DWORD)strlen(ligneAEcrire), &written, NULL);
}
void ecrire_messages_console() {
    // Console
    CONSOLE_SCREEN_BUFFER_INFO csbi;
    HANDLE hConsole = GetStdHandle(STD_OUTPUT_HANDLE);
    // Recuperation des informations de la console
    if (!GetConsoleScreenBufferInfo(hConsole, &csbi)) {
        printf("Erreur (%d) lors de la recuperation des informations de la console (%p).\n", GetLastError(), hConsole);
        return;
    }
    // Position de retour
    SHORT positionDeRetourX = csbi.dwCursorPosition.X;
    SHORT positionDeRetourY = (csbi.dwCursorPosition.Y > HAUTEUR_TABLE - 1) ? csbi.dwCursorPosition.Y : HAUTEUR_TABLE - 1;
    // Positionnement du curseur
    SHORT positionX = POSITION_TABLE_X;
    SHORT hautDeLaTable = positionDeRetourY - (HAUTEUR_TABLE - 1);
    SHORT positionY = hautDeLaTable;
    COORD newCursorPosition = { positionX, positionY };
    SetConsoleCursorPosition(hConsole, newCursorPosition);
    // Ecriture des premieres lignes
    ecrire_ligne_4(hConsole, ligne_de_cadre, -1, positionX, positionY);
    positionY++;
    ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
    switch (affichageConsole) {
        case 1: {  // affichage aide 1
            positionY++;
            ecrire_ligne_4(hConsole, help_00, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_01, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_02, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_03, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_04, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_11, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_12, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_13, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_14, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_15, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_16, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_17, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_19, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_18, -1, positionX, positionY);
            break;
        }
        case 2: { // affichage aide 2
            positionY++;
            ecrire_ligne_4(hConsole, help_20, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_21, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_22, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_23, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_30, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_31, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_32, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_40, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_41, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_42, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_43, -1, positionX, positionY);
            break;
        }
        case 3: { // affichage aide 3
            positionY++;
            ecrire_ligne_4(hConsole, help_60, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_61, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_62, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_63, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_64, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_65, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_50, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_51, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_52, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_53, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_54, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_55, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_56, -1, positionX, positionY);
            break;
        }
        case 4: { // affichage suivi general
            positionY++;
            ecrire_ligne_4(hConsole, texte_numero_de_boucle, numero_de_boucle_lente, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_numero_main_loop, main_loop_id - 1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_duree_de_boucle, duree_cycle, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_duree_de_posttrait, dureeDePostTraitement, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_de_cibles_externes, ciblesExternes, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_de_cibles_nulles, erreurCibleNulle, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_de_cibles_validees, ciblesValidees, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_de_cibles_incoherentes, erreurCibleIncoherente, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_erreur_a_voir, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_cpu_usage, cpu_usage_percent, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_memory_usage, memory_usage_percent, positionX, positionY);
            break;
        }
        case 5: { // structurel
            positionY++;
            ecrire_ligne_4(hConsole, texte_reseau_up, net_Okay, positionX, positionY);
            positionY++;
            if (net_Okay) {
                if (net_Server) {
                    // printf("Mode maitre : ip = %s\n", my_ip_string);
                    ecrire_ligne_4(hConsole, texte_mode_maitre, -1, positionX, positionY);
                }
                else {
                    // printf("Mode dependant de %s\n", master_ip_string);
                    ecrire_ligne_4(hConsole, texte_mode_dependant, -1, positionX, positionY);
                }
            }
            else {
                // printf("Mode autonome sans reseau\n");
                ecrire_ligne_4(hConsole, texte_mode_autonome, -1, positionX, positionY);
            }
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_network_usage, network_usage_percent, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_udp_packet_loss, udp_packet_loss_percent, positionX, positionY);
            break;
        }
        case 6: { // affichage utilisateurs
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_d_utilisateurs, nombreDUtilisateurs, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            char toprint_ip_text[INET_ADDRSTRLEN];
            sockaddr_in_t toprint_sock_addr;
            for (int user_num = 0; user_num < nombreDUtilisateurs; user_num++) {
                positionY++;
                toprint_sock_addr.sin_addr.s_addr = U32_FROM(netUsers, TAI_USR_NET, user_num, OUN_IPAD_4);
                DO_UNCONVERT(toprint_sock_addr, toprint_ip_text);
                ecrire_ligne_4(hConsole, toprint_ip_text, user_num, positionX, positionY);
            }
            break;
        }
        case 7: { // affichage traitement local données
            positionY++;
            ecrire_ligne_4(hConsole, texte_directs_actifs, do_direct, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_flux_entrant_sur_pile_0, localStackIndex[0], positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_flux_entrant_sur_pile_1, localStackIndex[1], positionX, positionY);
            positionY++;
            // ecrire_ligne_4(hConsole, texte_remplissage_local, remplissagePacksLocaux, positionX, positionY); // remplissagePacksLocaux est en unites
            ecrire_ligne_4(hConsole, texte_remplissage_local, (int64_t)(100 * remplissagePacksLocaux / (LCL_PACKS_SIZE)), positionX, positionY); // conversion en % ici (parentheses : macro non parenthesee)
            positionY++;
            ecrire_ligne_4(hConsole, texte_notes_locales_en_exces, cumulNotesLocalesEnExces, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_valeur_de_test, valeurDeTest, positionX, positionY);
            break;
        }
        case 8: { // affichage flux de données sortant
            positionY++;
            ecrire_ligne_4(hConsole, texte_envois_actifs, do_send, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            // ecrire_ligne_4(hConsole, texte_remplissage_tosend, remplissagePacksToSend, positionX, positionY); // remplissagePacksToSend est en unites
            ecrire_ligne_4(hConsole, texte_remplissage_tosend, (int64_t)(100 * remplissagePacksToSend / (SND_PACKS_SIZE)), positionX, positionY); // conversion en % ici (parentheses : macro non parenthesee)
            positionY++;
            ecrire_ligne_4(hConsole, texte_flux_a_sortir_sur_pile_0, toSendStackIndex[0], positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_flux_a_sortir_sur_pile_1, toSendStackIndex[1], positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_de_messages_a_emettre, cumulNotesATraiter, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_notes_destinataire_inconnu, cumulNotesDestinataireInconnu, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_notes_externes_en_exces, cumulNotesExternesEnExces, positionX, positionY);
            break;
        }
        case 9: { // affichage flux de données entrant
            positionY++;
            ecrire_ligne_4(hConsole, texte_reception_active, do_recv, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_flux_iocp_entrant, cumulFluxIOCPEntrant, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_socket_queue_usage, socket_queue_usage_percent, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_paquets_udp_refuses, refusedUdp, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_notes_recues_ignorees, notesRecuesIgnorees, positionX, positionY);
            positionY++;
            {
                int tamponsArmes = 0;
                for (int t = 0; t < NBR_TAMPONS_RECEPTION; t++) {
                    if (incomePackets[t] != NULL && incomePackets[t]->arme) tamponsArmes++;
                }
                ecrire_ligne_4(hConsole, texte_tampons_reception_armes, tamponsArmes, positionX, positionY);
            }
            positionY++;
            ecrire_ligne_4(hConsole, texte_messages_inconnus, cumulMessagesInconnus, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_flux_entrant_sur_pile_0, receiveStackIndex[0], positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_flux_entrant_sur_pile_1, receiveStackIndex[1], positionX, positionY);
            positionY++;
            // ecrire_ligne_4(hConsole, texte_remplissage_received, remplissagePacksReceived, positionX, positionY); // remplissagePacksReceived est en unites
            ecrire_ligne_4(hConsole, texte_remplissage_received, (int64_t)(100 * remplissagePacksReceived / (RCV_PACKS_SIZE)), positionX, positionY); // conversion en % ici (parentheses : macro non parenthesee)
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_de_messages_acceptes, cumulMessagesAcceptes, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_nombre_de_messages_detruits, cumulMessagesDetruits, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            break;
        }
        case 10: { // affichage éléments de la portion pointée selon son type
            // portion en analyse
            uint32_t numPort = xyz_to_u32((prt_xyz) { visualize_x, visualize_y, visualize_z });
            positionY++;
            ecrire_ligne_4(hConsole, portions_numr_text, numPort, positionX, positionY);
            // position en analyse
            positionY++;
            ecrire_ligne_4(hConsole, texte_position__x, visualize_x, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_position__y, visualize_y, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, texte_position__z, visualize_z, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            // selon type
            uint8_t typestev = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_TYPESTEV_1);
            switch (typestev) {
                case TYPE_SEGMENT_GERME:
                case TYPE_SEGMENT_PARTIEL:
                case TYPE_SEGMENT_COMPLET:
                case TYPE_SEGMENT_MORT:
                    // type
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_typeS_text, typestev, positionX, positionY);
                    // temporisation d'evolution de segment
                    positionY++;
                    uint8_t tempoEvo_1U_seg = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_TEVOCP_1);
                    ecrire_ligne_4(hConsole, portions_devo_text, tempoEvo_1U_seg, positionX, positionY);
                    // potentiel synaptique restant
                    positionY++;
                    uint16_t tempoEvo_2U_seg = U16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_PSYNA_2);
                    ecrire_ligne_4(hConsole, portions_psyn_text, tempoEvo_2U_seg, positionX, positionY);
                    // Niveau activite temporel
                    positionY++;
                    uint8_t niveauActTemp_1U_seg = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_NIVACTMP_1);
                    ecrire_ligne_4(hConsole, portions_ntac_text, niveauActTemp_1U_seg, positionX, positionY);
                    // retro activite
                    positionY++;
                    uint8_t activite_1U_seg = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_ACTIVITE_1);
                    ecrire_ligne_4(hConsole, portions_actv_text, activite_1U_seg, positionX, positionY);
                    // nombre de charges internes utilisées
                    positionY++;
                    uint8_t nombreCharg_1U_seg = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_NBRCH_1);
                    ecrire_ligne_4(hConsole, portions_ind1_text, nombreCharg_1U_seg, positionX, positionY);
                    // type de dendrite
                    positionY++;
                    uint8_t typeDend_1U_seg = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_TDEND_1);
                    // ecrire_ligne_4(hConsole, portions_tden_text, typeDend_1U_seg, positionX, positionY);
                    ecrire_ligne_4(hConsole, portions_tden_text, typeDend_1U_seg >> DECALAGE_S_TDEND, positionX, positionY);
                    // etendue
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_eten_text, typeDend_1U_seg & MASQUE_S_ETEND, positionX, positionY);
                    // charge 0
                    positionY++;
                    int16_t charge0_2S_seg = S16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_CHARG0_2);
                    ecrire_ligne_4(hConsole, portions_chrg_text, charge0_2S_seg, positionX, positionY);
                    // charge 1
                    positionY++;
                    int16_t charge1_2S_seg = S16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_CHARG1_2);
                    ecrire_ligne_4(hConsole, portions_chrg_text, charge1_2S_seg, positionX, positionY);
                    // charge 2
                    positionY++;
                    int16_t charge2_2S_seg = S16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_CHARG2_2);
                    ecrire_ligne_4(hConsole, portions_chrg_text, charge2_2S_seg, positionX, positionY);
                    // charge 3
                    positionY++;
                    int16_t charge3_2S_seg = S16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_CHARG3_2);
                    ecrire_ligne_4(hConsole, portions_chrg_text, charge3_2S_seg, positionX, positionY);
                    // numero de segment/neurone suivant / num portion
                    positionY++;
                    uint32_t destinationN_4U_seg = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_SVT_N_4);
                    ecrire_ligne_4(hConsole, portions_dstn_text, destinationN_4U_seg, positionX, positionY);
                    // numero de segment/neurone suivant / utilisateur
                    positionY++;
                    uint32_t destinationU_4U_seg = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_SVT_U_4);
                    ecrire_ligne_4(hConsole, portions_dstu_text, destinationU_4U_seg, positionX, positionY);
                    // potentiel de segments restants
                    positionY++;
                    uint8_t potSegRest_1U_seg = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_PRSEG_1);
                    ecrire_ligne_4(hConsole, portions_ind1_text, potSegRest_1U_seg, positionX, positionY);
                    // orientation des developpements
                    positionY++;
                    uint8_t orient_1U_seg = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_S_ORIENT_1);
                    ecrire_ligne_4(hConsole, portions_ornt_text, orient_1U_seg, positionX, positionY);
                    // // N/U 7o
                    // positionY++;
                    // ecrire_ligne_4(hConsole, portions_nnux_text, 7, positionX, positionY);
                    // N/U 6o (octets 26 a 31, l'octet 25 est l'orientation)
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_nnux_text, 6, positionX, positionY);
                    break;
                case TYPE_NEURONE_GERME:
                case TYPE_NEURONE_PARTIEL:
                case TYPE_NEURONE_COMPLET:
                    // type
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_typeN_text, typestev, positionX, positionY);
                    // N/U 3
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_nnux_text, 3, positionX, positionY);
                    // Niveau activite temporel
                    positionY++;
                    uint8_t niveauActTemp_1U_neu = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_NIVACTMP_1);
                    ecrire_ligne_4(hConsole, portions_ntac_text, niveauActTemp_1U_neu, positionX, positionY);
                    // activité
                    positionY++;
                    uint8_t activite_1U_neu = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_ACTIVITE_1);
                    ecrire_ligne_4(hConsole, portions_actv_text, activite_1U_neu, positionX, positionY);
                    // compteur refractaire
                    positionY++;
                    uint8_t comptRef_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_CREFR_1);
                    ecrire_ligne_4(hConsole, portions_cref_text, comptRef_1U, positionX, positionY);
                    // base decompte refractaire
                    positionY++;
                    uint8_t baseRefr_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_BREFR_1);
                    ecrire_ligne_4(hConsole, portions_bref_text, baseRefr_1U, positionX, positionY);
                    // charge
                    positionY++;
                    int16_t charge_2S_neu = S16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_CHARG0_2);
                    ecrire_ligne_4(hConsole, portions_chrg_text, charge_2S_neu, positionX, positionY);
                    // seuil
                    positionY++;
                    uint8_t puisSeuil_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_SEUIL_1);
                    ecrire_ligne_4(hConsole, portions_chrs_text, puisSeuil_1U, positionX, positionY);
                    // N/U 1
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_nnux_text, 1, positionX, positionY);
                    // puissance potentiel rayonnant
                    positionY++;
                    uint8_t potRayo_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_PRAYO_1);
                    ecrire_ligne_4(hConsole, portions_pray_text, potRayo_1U, positionX, positionY);
                    // puissance potentiel planaire
                    positionY++;
                    uint8_t potPlan_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_PPLAN_1);
                    ecrire_ligne_4(hConsole, portions_ppla_text, potPlan_1U, positionX, positionY);
                    // puissance potentiel apical
                    positionY++;
                    uint8_t potApic_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_PAPIC_1);
                    ecrire_ligne_4(hConsole, portions_papi_text, potApic_1U, positionX, positionY);
                    // puissance potentiel panier
                    positionY++;
                    uint8_t potPani_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_PPANI_1);
                    ecrire_ligne_4(hConsole, portions_ppan_text, potPani_1U, positionX, positionY);
                    // etendue rayonnant
                    positionY++;
                    uint8_t etRay_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_ETRAY_1);
                    ecrire_ligne_4(hConsole, portions_etry_text, etRay_1U, positionX, positionY);
                    // // N/U 6
                    // positionY++;
                    // ecrire_ligne_4(hConsole, portions_nnux_text, 6, positionX, positionY);
                    // -> faux : les octets 16 a 23 contiennent l'extension suivante (premiere extension de l'axone)
                    // extension suivante portion
                    positionY++;
                    uint32_t suivN_4U_neu = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_DST_N_4);
                    ecrire_ligne_4(hConsole, portions_suin_text, suivN_4U_neu, positionX, positionY);
                    // extension suivante utilisateur
                    positionY++;
                    uint32_t suivU_4U_neu = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_DST_U_4);
                    ecrire_ligne_4(hConsole, portions_suiu_text, suivU_4U_neu, positionX, positionY);
                    // puissance potentiel axonal
                    positionY++;
                    uint8_t potAxon_U1 = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_PAXON_1);
                    ecrire_ligne_4(hConsole, portions_paxo_text, potAxon_U1, positionX, positionY);
                    // orientation des développements
                    positionY++;
                    uint8_t orient_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_N_ORIENT_1);
                    ecrire_ligne_4(hConsole, portions_ornt_text, orient_1U, positionX, positionY);
                    // N/U 8
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_nnux_text, 8, positionX, positionY);
                    break;
                case TYPE_EXTENSION_GERME:
                case TYPE_EXTENSION_PARTIEL:
                case TYPE_EXTENSION_COMPLET:
                    // type
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_typeE_text, typestev, positionX, positionY);
                    // decompte evolution
                    positionY++;
                    uint8_t decptEvo_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_TEVOE_1);
                    ecrire_ligne_4(hConsole, portions_devo_text, decptEvo_1U, positionX, positionY);
                    // N/U 2
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_nnux_text, 2, positionX, positionY);
                    // compteur activite temporelle
                    positionY++;
                    uint8_t comptTAct_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_CACTT_1);
                    ecrire_ligne_4(hConsole, portions_ctac_text, comptTAct_1U, positionX, positionY);
                    // niveau temporel d'activite (niveau TAC = duree de ligne de l'extension)
                    positionY++;
                    uint8_t niveauActTemp_1U_ext = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_NIVACTMP_1);
                    ecrire_ligne_4(hConsole, portions_ntac_text, niveauActTemp_1U_ext, positionX, positionY);
                    // activite
                    positionY++;
                    uint8_t activite_1U_ext = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_ACTIVITE_1);
                    ecrire_ligne_4(hConsole, portions_actv_text, activite_1U_ext, positionX, positionY);
                    // valeur du bloc de boutons
                    positionY++;
                    int8_t valBB_1S = S8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_BSYNV_1);
                    ecrire_ligne_4(hConsole, portions_blcv_text, valBB_1S, positionX, positionY);
                    // masse du bloc de boutons
                    positionY++;
                    uint8_t masseBB_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_BSYNM_1);
                    ecrire_ligne_4(hConsole, portions_blcp_text, masseBB_1U, positionX, positionY);
                    // destination portion
                    positionY++;
                    uint32_t destinN_4U = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_DST_N_4);
                    ecrire_ligne_4(hConsole, portions_dstn_text, destinN_4U, positionX, positionY);
                    // destination utilisateur
                    positionY++;
                    uint32_t destinU_4U = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_DST_U_4);
                    ecrire_ligne_4(hConsole, portions_dstu_text, destinU_4U, positionX, positionY);
                    // extension suivante portion (ancien affichage "antecedant", meme offset)
                    positionY++;
                    uint32_t suivN_4U = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_SUI_N_4);
                    ecrire_ligne_4(hConsole, portions_suin_text, suivN_4U, positionX, positionY);
                    // extension suivante utilisateur
                    positionY++;
                    uint32_t suivU_4U = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_SUI_U_4);
                    ecrire_ligne_4(hConsole, portions_suiu_text, suivU_4U, positionX, positionY);
                    // potentiel axonal restant
                    positionY++;
                    uint8_t potExtRest_1U = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_PREXT_1);
                    ecrire_ligne_4(hConsole, portions_pext_text, potExtRest_1U, positionX, positionY);
                    // orientation des developpements
                    positionY++;
                    uint8_t orient_1U_ext = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_E_ORIENT_1);
                    ecrire_ligne_4(hConsole, portions_ornt_text, orient_1U_ext, positionX, positionY);
                    // // N/U 7
                    // positionY++;
                    // ecrire_ligne_4(hConsole, portions_nnux_text, 7, positionX, positionY);
                    // N/U 6 (octets 26 a 31, l'octet 25 est l'orientation)
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_nnux_text, 6, positionX, positionY);
                    break;
                case TYPE_SOURCE:
                    // type
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_typeD_text, typestev, positionX, positionY);
                    // adresse
                    positionY++;
                    uint64_t adresse_U8 = U64_FROM(crvDatas, TAI_CRVPS, numPort, OCP_D_ADDRS_8);
                    ecrire_ligne_4(hConsole, portions_adrs_text, adresse_U8, positionX, positionY);
                    // nombre de segments
                    positionY++;
                    uint16_t nbrSeg_U2 = U16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_D_NBSEG_2);
                    ecrire_ligne_4(hConsole, portions_nseg_text, nbrSeg_U2, positionX, positionY);
                    // taille des segments
                    positionY++;
                    uint8_t longSeg_U1 = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_D_LGSEG_1);
                    ecrire_ligne_4(hConsole, portions_tseg_text, longSeg_U1, positionX, positionY);
                    break;
                case TYPE_LECTEUR:
                    // type
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_typeL_text, typestev, positionX, positionY);
                    // portion acces memoire
                    positionY++;
                    uint32_t portionAccMem_U4 = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_PAM_N_4);
                    ecrire_ligne_4(hConsole, portions_pamm_text, portionAccMem_U4, positionX, positionY);
                    // index de lecture
                    positionY++;
                    uint16_t indexLect_U2 = U16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_INDEX_2);
                    ecrire_ligne_4(hConsole, portions_idxl_text, indexLect_U2, positionX, positionY);
                    // numero de bit a lire
                    positionY++;
                    uint8_t numBit_U1 = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_NMBIT_1);
                    ecrire_ligne_4(hConsole, portions_bitl_text, numBit_U1, positionX, positionY);
                    // bloc de boutons
                    positionY++;
                    int8_t blocVal_S1 = S8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_BSYNV_1);
                    ecrire_ligne_4(hConsole, portions_blcv_text, blocVal_S1, positionX, positionY);
                    // persistance actuelle
                    positionY++;
                    uint8_t persistAct_U1 = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_PERSA_1);
                    ecrire_ligne_4(hConsole, portions_prsa_text, persistAct_U1, positionX, positionY);
                    // persistance de base
                    positionY++;
                    uint8_t persistBase_U1 = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_PERSB_1);
                    ecrire_ligne_4(hConsole, portions_prsb_text, persistBase_U1, positionX, positionY);
                    // destination numero portion
                    positionY++;
                    uint32_t destinN_U4 = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_DST_N_4);
                    ecrire_ligne_4(hConsole, portions_dstn_text, destinN_U4, positionX, positionY);
                    // destination utilisateur
                    positionY++;
                    uint32_t destinU_U4 = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_L_DST_U_4);
                    ecrire_ligne_4(hConsole, portions_dstu_text, destinU_U4, positionX, positionY);
                    break;
                case TYPE_PULSEUR:
                    // type
                    positionY++;
                    ecrire_ligne_4(hConsole, portions_typeP_text, typestev, positionX, positionY);
                    // etat
                    positionY++;
                    uint8_t etatInt_U1 = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_P_ETATIT_1);
                    ecrire_ligne_4(hConsole, portions_etat_text, etatInt_U1, positionX, positionY);
                    // charge actuelle
                    positionY++;
                    uint16_t chrono_U2 = U16_FROM(crvDatas, TAI_CRVPS, numPort, OCP_P_CHARGI_2);
                    ecrire_ligne_4(hConsole, portions_chro_text, chrono_U2, positionX, positionY);
                    // seuil de charge
                    positionY++;
                    uint8_t pSeuil_U1 = U8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_P_SEUIL_1);
                    ecrire_ligne_4(hConsole, portions_chrl_text, pSeuil_U1, positionX, positionY);
                    // valeur du bloc de boutons
                    positionY++;
                    int8_t surcharge_S1 = S8_FROM(crvDatas, TAI_CRVPS, numPort, OCP_P_BSYNV_1);
                    ecrire_ligne_4(hConsole, portions_blcv_text, surcharge_S1, positionX, positionY);
                    // destination numero portion
                    positionY++;
                    uint32_t P_destinN_U4 = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_P_DST_N_4);
                    ecrire_ligne_4(hConsole, portions_dstn_text, P_destinN_U4, positionX, positionY);
                    // destination utilisateur
                    positionY++;
                    uint32_t P_destinU_U4 = U32_FROM(crvDatas, TAI_CRVPS, numPort, OCP_P_DST_U_4);
                    ecrire_ligne_4(hConsole, portions_dstu_text, P_destinU_U4, positionX, positionY);
                    // fin
                    break;
                default: {
                    uint8_t valeur;
                    for (int n = 0; n < 10; n++) {
                        positionY++;
                        valeur = U8_FROM(crvDatas, TAI_CRVPS, numPort, n);
                        ecrire_ligne_4(hConsole, portions_octt_text, valeur, positionX, positionY);
                    }
                    break;
                }
            }
            break;
        }
        case 11: { // legende des couleurs du trace A (types de portions)
            positionY++;
            ecrire_ligne_4(hConsole, help_70, -1, positionX, positionY);
                positionY++;
                ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_71, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_72, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_73, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_74, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_75, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_76, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_77, -1, positionX, positionY);
            positionY++;
            ecrire_ligne_4(hConsole, help_78, -1, positionX, positionY);
            break;
        }
        default: {
            // printf("Aucune action pour affichageConsole = %d\n", affichageConsole);
            break;
        }
    }
    // Remplissage des lignes vides restantes
    while (positionY < hautDeLaTable + HAUTEUR_TABLE - 4) {
        positionY++;
        ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
    }
    // Ecriture des dernieres lignes
    positionY++;
    ecrire_ligne_4(hConsole, ligne_vide, -1, positionX, positionY);
    positionY++;
    ecrire_ligne_4(hConsole, ligne_de_cadre, -1, positionX, positionY);
    // Replacement du curseur a sa position initiale
    COORD originalCursorPosition = { positionDeRetourX, positionDeRetourY };
    SetConsoleCursorPosition(hConsole, originalCursorPosition);
}
void rafraichir_les_stats_systeme(SOCKET aSocket) {
    // void CheckUdpPacketLoss() {
    MIB_UDPSTATS stats;
    if (GetUdpStatistics(&stats) == NO_ERROR) {
        // if (stats.dwInDatagrams > 0) {
        //     udp_packet_loss_percent = (stats.dwInErrors * 100) / stats.dwInDatagrams;
        // } // compteurs cumules depuis le demarrage de Windows : ce n'etait pas la perte de la periode
        static DWORD prevInDatagrams = 0, prevInErrors = 0;
        DWORD datagrammesRecus = stats.dwInDatagrams - prevInDatagrams; // ecarts depuis l'appel precedent (DWORD : retour a 0 gere)
        DWORD datagrammesPerdus = stats.dwInErrors - prevInErrors;
        if (prevInDatagrams != 0) { // pas au premier appel (ce serait depuis le demarrage)
            DWORD datagrammesTotal = datagrammesRecus + datagrammesPerdus;
            udp_packet_loss_percent = (datagrammesTotal != 0) ? (int)((uint64_t)datagrammesPerdus * 100 / datagrammesTotal) : 0;
        }
        prevInDatagrams = stats.dwInDatagrams;
        prevInErrors = stats.dwInErrors;
    }
    // void CheckCpuUsage() {
    FILETIME idleTime, kernelTime, userTime;
    GetSystemTimes(&idleTime, &kernelTime, &userTime);
    static ULARGE_INTEGER prevTotalTime = { 0 }, prevIdleTime = { 0 };
    ULARGE_INTEGER kTime, uTime, iTime;
    kTime.LowPart = kernelTime.dwLowDateTime;
    kTime.HighPart = kernelTime.dwHighDateTime;
    uTime.LowPart = userTime.dwLowDateTime;
    uTime.HighPart = userTime.dwHighDateTime;
    iTime.LowPart = idleTime.dwLowDateTime;
    iTime.HighPart = idleTime.dwHighDateTime;
    ULONGLONG totalTime = (kTime.QuadPart + uTime.QuadPart) - prevTotalTime.QuadPart;
    ULONGLONG idleDiff = iTime.QuadPart - prevIdleTime.QuadPart;
    // cpu_usage_percent = (int)(100 * (1.0 - ((double)idleDiff / totalTime))); // division par 0 si deux appels dans le meme tick
    if (totalTime != 0 && prevTotalTime.QuadPart != 0) { // ni division par 0, ni moyenne depuis le demarrage au premier appel
        cpu_usage_percent = (int)(100 * (1.0 - ((double)idleDiff / totalTime)));
    }
    prevTotalTime.QuadPart = kTime.QuadPart + uTime.QuadPart;
    prevIdleTime = iTime;
    // void CheckSocketQueueUsage(SOCKET aSocket) {
    u_long pendingBytes = 0;
    ioctlsocket(aSocket, FIONREAD, &pendingBytes);
    socket_queue_usage_percent = (pendingBytes * 100) / (256 * 1024 * 1024); // Comparé à 256 Mo
    // void CheckMemoryUsage() {
    MEMORYSTATUSEX memInfo;
    memInfo.dwLength = sizeof(MEMORYSTATUSEX);
    GlobalMemoryStatusEx(&memInfo);
    memory_usage_percent = (int)memInfo.dwMemoryLoad;
    // void CheckNetworkUsage() {
    MIB_IFROW ifRow;
    // ifRow.dwIndex = 1; // Adapter selon la carte réseau -> 1 est en general l'interface de bouclage (loopback)
    ifRow.dwIndex = my_if_index; // carte trouvee par find_first_active_ipv4
    static DWORD prevInOctets = 0;
    static ULONGLONG prevTick = 0;
    if (my_if_index != 0 && GetIfEntry(&ifRow) == NO_ERROR) {
        // network_usage_percent = (ifRow.dwInOctets * 100) / (100L * 1024 * 1024); // Comparé à 100 Mbps -> compteur cumule, pas un debit
        ULONGLONG tick = GetTickCount64();
        ULONGLONG dureeMs = tick - prevTick;
        if (prevTick != 0 && dureeMs != 0 && ifRow.dwSpeed != 0) {
            uint64_t bitsParSeconde = (uint64_t)(DWORD)(ifRow.dwInOctets - prevInOctets) * 8 * 1000 / dureeMs; // debit entrant de la periode
            network_usage_percent = (int)(bitsParSeconde * 100 / ifRow.dwSpeed); // compare a la vitesse de la carte (bits/s)
        }
        prevInOctets = ifRow.dwInOctets;
        prevTick = tick;
    }
}
// outils fenetre graphique
int enregistrer_classe_de_fenetre(HINSTANCE hInstance) {
    WNDCLASSEXA windowClass = { 0 };
    windowClass.cbSize = sizeof(WNDCLASSEXA);
    windowClass.style = CS_HREDRAW | CS_VREDRAW;
    windowClass.lpfnWndProc = WindowProc;
    windowClass.hInstance = hInstance;
    windowClass.hCursor = LoadCursor(NULL, IDC_ARROW);
    windowClass.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    windowClass.lpszClassName = windowClassName;
    if (!RegisterClassExA(&windowClass)) {
        return 0;
    }
    return 1;
}
int creer_fenetre_graphique(HINSTANCE hInstance) {
    // préparation pour fenetre à la bonne dimension
    RECT rect = { 0, 0, LARGEUR_GRAPHIQUE, HAUTEUR_GRAPHIQUE }; // dimensions souhaitées de la zone client
    AdjustWindowRect(&rect, WS_OVERLAPPEDWINDOW, FALSE);
    int width = rect.right - rect.left;
    int height = rect.bottom - rect.top;
    // création fenetre
    gWindowHandle = CreateWindowExA(
        0,                                   // Extended window style
        "GraphicWindowClass",                // Window class name
        "Graphical cervelet window",         // Window name
        WS_OVERLAPPED | WS_CAPTION | WS_SYSMENU | WS_THICKFRAME | WS_MINIMIZEBOX | WS_MAXIMIZEBOX | WS_VISIBLE, // Window style
        POSITION_FENETRE_X, POSITION_FENETRE_Y,                           // Position (x, y)
        width, height,    // Size (width, height)
        NULL,                                // Parent window
        NULL,                                // Menu
        hInstance,                           // Instance handle
        NULL                                 // Additional application data
    );
    if (!gWindowHandle) {
        return  0;
    }
    return 1;
}
int initialiser_le_bitmap() {
    // Corps mis en commentaire : bitmapInfo et bitmapData n'etaient jamais utilises (WM_PAINT cree sa propre DIB)
    // // Set up the bitmap information header
    // bitmapInfo.bmiHeader.biSize = sizeof(BITMAPINFOHEADER);
    // bitmapInfo.bmiHeader.biWidth = LARGEUR_GRAPHIQUE;
    // bitmapInfo.bmiHeader.biHeight = -HAUTEUR_GRAPHIQUE; // Top-down bitmap
    // bitmapInfo.bmiHeader.biPlanes = 1;
    // bitmapInfo.bmiHeader.biBitCount = NOMBRE_OCTET_PAR_POINT * 8;
    // bitmapInfo.bmiHeader.biCompression = BI_RGB;
    // bitmapInfo.bmiHeader.biSizeImage = 0;
    // bitmapInfo.bmiHeader.biXPelsPerMeter = 0;
    // bitmapInfo.bmiHeader.biYPelsPerMeter = 0;
    // bitmapInfo.bmiHeader.biClrUsed = 0;
    // bitmapInfo.bmiHeader.biClrImportant = 0;
    // // Allocate memory for the bitmap data
    // size_t bitmapSize = LARGEUR_GRAPHIQUE * HAUTEUR_GRAPHIQUE * NOMBRE_OCTET_PAR_POINT;
    // bitmapData = (uint8_t*)malloc(bitmapSize);
    // if (!bitmapData) {
    //     return  0;
    // }
    // // Clear the bitmap data
    // memset(bitmapData, 0, bitmapSize);
    return 1;
}
void retracer_la_fenetre() {
    InvalidateRect(gWindowHandle, 0, 0);
    RedrawWindow(gWindowHandle, 0, 0, RDW_INTERNALPAINT);
}
#pragma endregion
#pragma region // ------------------------------------------------------------------------------- THREADS ET WINDOW PROC
DWORD WINAPI ProcessThread(LPVOID param) {
    // variables communes
    uint8_t PT_typestev8;
    // specifiques lecteur
    uint32_t PT_sourceU;
    uint32_t PT_sourceN;
    uint32_t PT_cibleU;
    uint32_t PT_cibleN;
    uint8_t PT_largSegment8;
    uint16_t PT_indexDeLecture16;
    uint8_t PT_bitALire8;
    uint64_t PT_adresseDeBase64;
    uint64_t PT_adresseALire64;
    uint64_t PT_valeurSegment64;
    uint8_t PT_valeurBit8;
    int8_t PT_surcharge8;
    uint8_t PT_persistActu8;
    uint16_t PT_nombreDeSegments16;
    // specifique pulseur
    uint16_t PT_chrono16;
    uint32_t PT_chrono32;
    uint8_t PT_puissanceDeSeuil8;
    uint32_t PT_seuilChrono32;
    uint8_t PT_etapePortion8;
    // specifique segment
    uint32_t PT_suivantN;
    uint32_t PT_suivantU;
    int16_t PT_chargeAUtiliser16;
    int16_t PT_charge1stockee16;
    int16_t PT_charge2stockee16;
    int16_t PT_charge3stockee16;
    // specifique neurone
    int16_t PT_chargeD16;
    int32_t PT_seuilCharge32;
    uint8_t PT_decompteRefractaire8;
    uint8_t PT_baseRefractaire8;
    uint32_t PT_autrextN;
    uint32_t PT_autrextU;
    // specifique extension
    uint8_t PT_activite8;
    uint32_t PT_antecedantU;
    uint32_t PT_antecedantN;
    uint32_t PT_destinationU;
    uint32_t PT_destinationN;
    uint8_t PT_activiteAntecedant8;
    uint8_t PT_compteurDActivite8;
    uint8_t PT_compteurAct8;
    uint32_t PT_activiteDestination32;
    uint8_t PT_niveauDActiviteDestination8;
    // boucle principale
    while (1) {
        // Attente du déclenchement pour traitement des portions
        WaitForSingleObject(startProcessEventHandle, INFINITE);
        if (!ResetEvent(startProcessEventHandle)) {
            printf("Probleme de reset de l'evenement startProcessEventHandle");
        }
        // Traitement portions (création des notes locales/toSend)
        /*
        run_test();
        Sleep(20); // 1 ms entre chaque appel
        */
        /*
        if (net_Client) {
            ajouter_note(uid_mine, 0, SYS_LOOP, (int32_t)PT_surcharge8, 0, 0);
        }
        */
        for (uint32_t portion = 0; portion < DIMENSION_Z * DIMENSION_Y * DIMENSION_X; portion++) {
            PT_typestev8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1);
            switch (PT_typestev8) {
                case TYPE_LECTEUR: {
                    // ==============================================
                    // utilisateur source
                    PT_sourceU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_PAM_U_4);
                    if (PT_sourceU != 0) {
                        printf("Data-source and reader must be in same cervelet");
                        break;
                    }
                    else {
                        // portion source
                        PT_sourceN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_PAM_N_4);
                        if (PT_sourceN != 0) {
                            // parametres de lecture
                            PT_largSegment8 = U8_FROM(crvDatas, TAI_CRVPS, PT_sourceN, OCP_D_LGSEG_1);
                            PT_indexDeLecture16 = U16_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_INDEX_2);
                            PT_bitALire8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_NMBIT_1);
                            // adresse de lecture
                            PT_adresseDeBase64 = U64_FROM(crvDatas, TAI_CRVPS, PT_sourceN, OCP_D_ADDRS_8);
                            PT_adresseALire64 = PT_adresseDeBase64 + PT_indexDeLecture16 * PT_largSegment8;
                            // lecture du bit
                            memcpy(&PT_valeurSegment64, (void*)(uintptr_t)PT_adresseALire64, sizeof(uint64_t));
                            PT_valeurBit8 = (PT_valeurSegment64 >> PT_bitALire8) & 1;
                            // application si bit = 1
                            if (PT_valeurBit8) {
                                // destination
                                PT_cibleN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_DST_N_4);
                                if (PT_cibleN != 0) {
                                    // surcharge
                                    PT_surcharge8 = S8_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_BSYNV_1);
                                    PT_cibleU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_DST_U_4);
                                    ajouter_note(uid_mine, portion, MSG_LEC_1, (int32_t)PT_surcharge8, PT_cibleU, PT_cibleN);
                                }
                            }
                            // lire la persistance actuelle
                            PT_persistActu8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_PERSA_1);
                            if (PT_persistActu8 == 0) {
                                // remplacer la persistance actuelle par la base
                                PT_persistActu8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_L_PERSB_1);
                                // lire l'index de lecture actuel et l'augmenter
                                PT_indexDeLecture16 += 1;
                                // nombre de segments
                                PT_nombreDeSegments16 = U16_FROM(crvDatas, TAI_CRVPS, PT_sourceN, OCP_D_NBSEG_2);
                                // s'il depasse le nombre de segments, le remettre a 0
                                PT_indexDeLecture16 = (PT_indexDeLecture16 < PT_nombreDeSegments16 ? PT_indexDeLecture16 : 0);
                                // enregistrer l'index modifié
                                FOR_U16_TO(crvDatas, TAI_CRVPS, portion, OCP_L_INDEX_2) = PT_indexDeLecture16;
                            }
                            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_L_PERSA_1) = PT_persistActu8 - 1;
                        }
                    }
                    break;
                }
                case TYPE_PULSEUR: {
                    // ==============================================
                    // état
                    PT_etapePortion8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_ETATIT_1);
                    // chrono = charge actuelle
                    PT_chrono16 = U16_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_CHARGI_2);
                    // surcharge
                    PT_chrono32 = (uint32_t)PT_chrono16 + INCREMENT_PULSEURS;
                    // limitation word
                    PT_chrono32 = (PT_chrono32 < CHRONO_MAXI) ? PT_chrono32 : CHRONO_MAXI;
                    // puissance de seuil
                    PT_puissanceDeSeuil8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_SEUIL_1);
                    // seuil de 1->1 à 16->65535
                    PT_seuilChrono32 = (1 << PT_puissanceDeSeuil8) - 1;
                    // si pas de déclenchement
                    if (PT_chrono32 < PT_seuilChrono32) {
                        // simple enregistrement du nouveau chrono
                        FOR_U16_TO(crvDatas, TAI_CRVPS, portion, OCP_P_CHARGI_2) = (uint16_t)PT_chrono32;
                        // évolution état
                        if (PT_etapePortion8 != 0) { // déclenché ou en activité
                            PT_etapePortion8++;
                        }
                    }
                    // si déclenchement
                    else {
                        // reinitialisation chrono + enregistrement
                        FOR_U16_TO(crvDatas, TAI_CRVPS, portion, OCP_P_CHARGI_2) = CHRONO_INITIAL;
                        // si déjà déclenché
                        if (PT_etapePortion8 == 1) {
                            PT_etapePortion8 = 2;
                        }
                        // si non déclenché ou en activité
                        else {
                            PT_etapePortion8 = 1;
                        }
                    }
                    // enregistrement etape
                    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_P_ETATIT_1) = PT_etapePortion8;
                    // portion destinataire
                    PT_cibleN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_DST_N_4);
                    if (PT_cibleN != 0) {
                        // user destinataire
                        PT_cibleU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_DST_U_4);
                        // surcharge signee de base
                        PT_surcharge8 = S8_FROM(crvDatas, TAI_CRVPS, portion, OCP_P_BSYNV_1);
                        // fonction
                        PT_surcharge8 = surchargeCalculee(PT_surcharge8, PT_etapePortion8);
                        // surcharge destination
                        // if (PT_surcharge8 != 0) {
                            ajouter_note(uid_mine, portion, MSG_PUL_1, (int32_t)PT_surcharge8, PT_cibleU, PT_cibleN);
                        // }
                    }
                    // sortie
                    break;
                }
                case TYPE_EXTENSION_GERME:
                case TYPE_EXTENSION_PARTIEL:
                case TYPE_EXTENSION_COMPLET: {
                    // ==============================================
                    // activité de soi-même injectée par l'antécédent
                    PT_activite8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_ACTIVITE_1);
                    // si on est actif : déclenchement de tout
                    // la refractarité garantit qu'on n'est pas déjà dans une attente de retroaction
                    if (PT_activite8 != 0) {
                        // auto-desactivation : une seule surcharge par activation recue
                        FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_ACTIVITE_1) = 0;
                        // activation de l'extension suivante (chaine axonale), meme sans destination
                        PT_autrextN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_N_4);
                        if (PT_autrextN != 0) {
                            PT_autrextU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_U_4);
                            ajouter_note(uid_mine, portion, MSG_EXT_1A, 0, PT_autrextU, PT_autrextN);
                        }
                        else if (PT_typestev8 == TYPE_EXTENSION_PARTIEL) {
                            // etat 01 (recherche de fille) : creation d'une extension fille (PREXT - 1), puis passage en 10
                            if (sub_pousser_extension(portion, U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_ORIENT_1), U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_PREXT_1))) {
                                FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_TYPESTEV_1) = TYPE_EXTENSION_COMPLET;
                            }
                        }
                        // présence d'une destination
                        PT_destinationN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_N_4);
                        if (PT_destinationN != 0) {
                            // destinataire
                            PT_destinationU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_U_4);
                            // activer le compteur
                            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_CACTT_1) = 1;
                            // surcharge de la destination
                            PT_surcharge8 = S8_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_BSYNV_1);
                            // demande de surcharge simple
                            ajouter_note(uid_mine, portion, MSG_EXT_1B, (int32_t)PT_surcharge8, PT_destinationU, PT_destinationN);
                            break;
                        }
                        else {
                            // générer une pousse ?
                            // pas de destination : recherche d'un segment proche (un essai par activation)
                            sub_chercher_destination(portion);
                            break;
                        }
                        break;
                    }
                    // si on n'est pas actif : on se contente de faire évoluer le compteur
                    // et on vérifier le retour de retro-action (impossible si on vient de déclencher)
                    else {
                        // évolution du compteur d'activite s'il est actif
                        PT_compteurAct8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_CACTT_1);
                        if (PT_compteurAct8 != 0) {
                            // duree enregistree de la ligne (aller-retour extension -> neurone -> extension), 0 = non mesuree
                            uint8_t PT_dureeLigne8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_NIVACTMP_1);
                            if (PT_dureeLigne8 == 0) {
                                // duree pas encore connue : pas d'apprentissage, arret du compteur
                                FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_CACTT_1) = 0;
                                // demande du niveau TAC de la destination (la reponse MSG_EXT_2B mettra la duree a jour)
                                PT_destinationU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_U_4);
                                PT_destinationN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_N_4);
                                if (PT_destinationU == 0 && PT_destinationN != 0) {
                                    ajouter_note(uid_mine, portion, MSG_EXT_2A, NOT_USED, PT_destinationU, PT_destinationN);
                                }
                                break;
                            }
                            PT_compteurAct8++;
                            // enregistrement du compteur d'activite incremente
                            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_CACTT_1) = PT_compteurAct8;
                            // une seule demande de retroaction, quand la duree enregistree est atteinte
                            if (PT_compteurAct8 == PT_dureeLigne8) {
                                // destination locale
                                PT_destinationU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_U_4);
                                if (PT_destinationU == 0) {
                                    // presence d'une destination
                                    PT_destinationN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_N_4);
                                    if (PT_destinationN != 0) {
                                        // demande d'activite de la destination
                                        ajouter_note(uid_mine, portion, MSG_EXT_2A, NOT_USED, PT_destinationU, PT_destinationN);
                                        break;
                                    }
                                }
                            }
                        }
                        // ancien : une demande MSG_EXT_2A a chaque cycle tant que le compteur etait actif
                        // if (PT_compteurAct8 != 0) {
                        //     PT_compteurAct8++;
                        //     // enregistrement du compteur d'activité incrémenté
                        //     FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_E_CACTT_1) = PT_compteurAct8;
                        //     // rétroaction
                        //     // destination locale
                        //     PT_destinationU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_U_4);
                        //     if (PT_destinationU == 0) {
                        //         // présence d'une destination
                        //         PT_destinationN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_DST_N_4);
                        //         if (PT_destinationN != 0) {
                        //             // demande d'activité de la destination
                        //             ajouter_note(uid_mine, portion, MSG_EXT_2A, NOT_USED, PT_destinationU, PT_destinationN);
                        //             break;
                        //         }
                        //     }
                        // }
                        // sortie
                        break;
                    }
                    break;
                }
                // case TYPE_SEGMENT_GERME:
                // case TYPE_SEGMENT_PARTIEL:
                // case TYPE_SEGMENT_COMPLET: {
                case TYPE_SEGMENT_PARTIEL:
                    // etat 01 (en developpement) : tentative de pousse d'un segment amont (tirage POURCENTAGE_POUSSE_DENDRITES),
                    // passage en 10 quand tout est consomme, puis fonctionnement normal (enchainement sur le case suivant)
                    sub_pousser_dendrite(portion, TYPE_SEGMENT_PARTIEL);
                case TYPE_SEGMENT_GERME:
                case TYPE_SEGMENT_COMPLET: {
                    // ==============================================
                    // // mise a 0 de l'activite
                    // FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_ACTIVITE_1) = 0;
                    // -> effacait la retroactivite (recue de l'aval par MSG_SEG_1A) avant que l'amont ne la lise.
                    //    Inutile : la reponse MSG_SEG_1A reecrit ACTIVITE (1 ou 0) a chaque cycle.
                    // extraction de la charge 0 + mise a 0
                    PT_chargeAUtiliser16 = S16_FROM(crvDatas, TAI_CRVPS, portion, OCP_CHARG0_2);
                    FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_CHARG0_2) = 0;
                    // extraction de la charge 1 et sortie si invalide
                    PT_charge1stockee16 = S16_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG1_2);
                    if (PT_charge1stockee16 != CHARGE_INVALIDE) {
                        // transfert charge 0 vers position 1 + charge a utiliser
                        FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG1_2) = PT_chargeAUtiliser16;
                        PT_chargeAUtiliser16 = PT_charge1stockee16;
                        // extraction de la charge 2 et sortie si invalide
                        PT_charge2stockee16 = S16_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG2_2);
                        if (PT_charge2stockee16 != CHARGE_INVALIDE) {
                            // transfert charge 1 vers position 2 + charge a utiliser
                            FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG2_2) = PT_chargeAUtiliser16;
                            PT_chargeAUtiliser16 = PT_charge2stockee16;
                            // extraction de la charge 3 et sortie si invalide
                            PT_charge3stockee16 = S16_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG3_2);
                            if (PT_charge3stockee16 != CHARGE_INVALIDE) {
                                // transfert charge 2 vers position 3 + charge a utiliser
                                FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_S_CHARG3_2) = PT_chargeAUtiliser16;
                                PT_chargeAUtiliser16 = PT_charge3stockee16;
                            }
                        }
                    }
                    PT_suivantN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_N_4);
                    if (PT_suivantN != 0) {
                        PT_suivantU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_S_SVT_U_4);
                        ajouter_note(uid_mine, portion, MSG_SEG_1, (int32_t)PT_chargeAUtiliser16, PT_suivantU, PT_suivantN);
                    }
                    else {
                        // destination invalide donc passer en mode germe ?
                        // pas d'aval donc pas de reponse MSG_SEG_1A : pas de retroactivite
                        FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_ACTIVITE_1) = 0;
                        // ni de neurone au bout : niveau TAC 0
                        FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_NIVACTMP_1) = 0;
                    }
                    break;
                }
                case TYPE_SEGMENT_MORT: {
                    // ==============================================
                    // segment mort (etat 11) : rien a faire, il reste mort indefiniment
                    // (il ne repond que MSG_MORT a son amont, dans doApplicate)
                    // ancien : compte a rebours de l'etat 11 (offset 4), puis remise a 0 des 32 octets
                    // PT_compteurAct8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_NIVACTMP_1);
                    // if (PT_compteurAct8 > 1) {
                    //     FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_NIVACTMP_1) = (uint8_t)(PT_compteurAct8 - 1);
                    // }
                    // else {
                    //     memset((uint8_t*)crvDatas + (size_t)portion * TAI_CRVPS, 0, TAI_CRVPS);
                    // }
                    break;
                }
                // case TYPE_NEURONE_GERME:
                // case TYPE_NEURONE_PARTIEL:
                // case TYPE_NEURONE_COMPLET: {
                case TYPE_NEURONE_PARTIEL:
                    // etat 01 (en developpement) : tentative de pousse d'un segment amont (tirage POURCENTAGE_POUSSE_DENDRITES),
                    // passage en 10 quand tout est consomme, puis fonctionnement normal (enchainement sur le case suivant)
                    sub_pousser_dendrite(portion, TYPE_NEURONE_PARTIEL);
                case TYPE_NEURONE_GERME:
                case TYPE_NEURONE_COMPLET: {
                    // ==============================================
                    // auto-désactivation
                    FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_ACTIVITE_1) = 0;
                    // décompte réfractaire
                    PT_decompteRefractaire8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_CREFR_1);
                    // si le neurone n'est plus refractaire
                    if (PT_decompteRefractaire8 == 0) {
                        // charge actuelle 16 bits signée
                        PT_chargeD16 = S16_FROM(crvDatas, TAI_CRVPS, portion, OCP_CHARG0_2);
                        // puissance de seuil
                        PT_puissanceDeSeuil8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_SEUIL_1);
                        // seuil de 1->1 à 15->32767
                        PT_seuilCharge32 = (1 << PT_puissanceDeSeuil8) - 1;
                        // si déclenchement
                        if (PT_chargeD16 >= PT_seuilCharge32) {
                            // auto-activation
                            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_ACTIVITE_1) = 1;
                            // message d'activation du suivant
                            PT_autrextN = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_N_4);
                            if (PT_autrextN != 0) {
                                PT_autrextU = U32_FROM(crvDatas, TAI_CRVPS, portion, OCP_E_SUI_U_4);
                                ajouter_note(uid_mine, portion, MSG_ACT_1, 0, PT_autrextU, PT_autrextN);
                            }
                            else {
                                // autre extension invalide donc passer en mode germe ?
                                // pas d'extension : creation de la premiere (potentiel PAXON - 1), un essai par declenchement
                                sub_pousser_extension(portion, U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_ORIENT_1), U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_PAXON_1));
                            }
                            // base réfractaire pour réinitialisation
                            PT_baseRefractaire8 = U8_FROM(crvDatas, TAI_CRVPS, portion, OCP_N_BREFR_1);
                            // lancement compteur refractaire
                            FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_CREFR_1) = PT_baseRefractaire8;
                        }
                        // si le seuil n'est pas encore atteint
                        else {
                            // lente décharge
                            PT_chargeD16 -= VITESSE_DECHARGE;
                            PT_chargeD16 = (PT_chargeD16 < 0 ? 0 : PT_chargeD16);
                            FOR_S16_TO(crvDatas, TAI_CRVPS, portion, OCP_CHARG0_2) = PT_chargeD16;
                        }
                    }
                    // si le neurone est encore refractaire
                    else {
                        // décompte réfractaire
                        PT_decompteRefractaire8 -= 1;
                        FOR_U8_TO(crvDatas, TAI_CRVPS, portion, OCP_N_CREFR_1) = PT_decompteRefractaire8;
                        if (PT_decompteRefractaire8 == 0) {
                            // réinitialisation de la charge
                            FOR_U16_TO(crvDatas, TAI_CRVPS, portion, OCP_CHARG0_2) = 0;
                        }
                    }
                    break;
                }
            }
        }
        cumulNotesATraiter += toSendStackIndex[toSendStackToFill];
        // Signalement de fin de traitement des portions
        if (!SetEvent(processEndedEventHandle)) {
            printf("Erreur lors de l'activation de l'evenement de fin de process. Code : %lu\n", GetLastError());
            return 1;
        }
    }
}
DWORD WINAPI DirectThread(LPVOID param) {
    // en entrée :
    // nombre total de notes à traiter en local = localStackIndex[localStackToFill]
    // nombre de notes par destinataire dans localDests[localStackToRead]
    // toutes lotes à traiter en local dans localNotesStack[localStackToFill]
    int localStackToRead;
    uint32_t nombreDePaquetsATraiter;
    uint32_t pointeurDUnite; // position de depart dans localMessagesPacks (utilisé deux fois)
    uint32_t portDest;
    uint32_t nombreDeNotesLocal;  // maxi 2^^32-1 car ne peut pas dépasser le nombre de portions ?
    uint64_t note;
    uint32_t portionDestinataire;
    uint32_t emplacementLocMsg;
    uint32_t longueurPaquetsToApply;
    uint32_t emetteur;
    uint32_t demande;
    uint32_t parametres;
    // boucle principale
    while (1) {
        // Attente du déclenchement pour traitement des portions
        WaitForSingleObject(startDirectEventHandle, INFINITE);
        if (!ResetEvent(startDirectEventHandle)) {
            printf("Probleme de reset de l'evenement startProcessEventHandle");
        }
        // Changement de buffer
        localStackToFill = 1 - localStackToFill;
        localStackIndex[localStackToFill] = 0;
        localStackToRead = 1 - localStackToFill;
        // Initialisation des paquets de localPacks (par portion de destination)
        nombreDePaquetsATraiter = 0;
        pointeurDUnite = 0;
        // A_FAIRE : prendre en compte la place prise par les entetes => > uint32_t !!!! mais peu probable car source locale
        for (portDest = 0; portDest < NBR_CRVPS; portDest++) {
            nombreDeNotesLocal = U32_FROM(localDests[localStackToRead], TAI_LOC_DST, portDest, OLD_NMSGS_4); // Nombre de notes pour ce paquet
            if (nombreDeNotesLocal != 0) {
                // remplissage de l'en-tete
                FOR_U32_TO(localMessagesPacks, TAI_LOC_MSG, pointeurDUnite, OLM_P_DEST_4) = portDest; // portion destinataire
                FOR_U32_TO(localMessagesPacks, TAI_LOC_MSG, pointeurDUnite, OLM_P_TAIP_4) = nombreDeNotesLocal; // Nombre de notes pour ce paquet
                pointeurDUnite++; // Position pour la premiere note de ce paquet
                FOR_U32_TO(localDests[localStackToRead], TAI_LOC_DST, portDest, OLD_POSIT_4) = pointeurDUnite; // Position ou ecrire la premiere note
                pointeurDUnite += nombreDeNotesLocal; // Position du debut du prochain paquet
                FOR_U32_TO(localDests[localStackToRead], TAI_LOC_DST, portDest, OLD_NMSGS_4) = 0; // mise a zero du nombre de notes (pour la fois suivante)
                nombreDePaquetsATraiter++;
            }
        }
        // Pour suivi
        remplissagePacksLocaux = (remplissagePacksLocaux > pointeurDUnite) ? remplissagePacksLocaux : pointeurDUnite;
        // Dépilage des messages vers les paquets de localMessagesPacks
        // en faire une fonction depilage(...)
        if (nombreDePaquetsATraiter != 0) {
            for (note = 0; note < localStackIndex[localStackToRead]; note++) {
                portionDestinataire = U32_FROM(localNotesStack[localStackToRead], TAI_LOC_NOT, note, OLN_DST_4);
                // numero de message en cours pour cet utilisateur
                emplacementLocMsg = U32_FROM(localDests[localStackToRead], TAI_LOC_DST, portionDestinataire, OLD_POSIT_4);
                // enregistrement du message
                FOR_U32_TO(localMessagesPacks, TAI_LOC_MSG, emplacementLocMsg, OLM_M_EMM_4) = U32_FROM(localNotesStack[localStackToRead], TAI_LOC_NOT, note, OLN_EMM_4);
                FOR_U32_TO(localMessagesPacks, TAI_LOC_MSG, emplacementLocMsg, OLM_M_DEMC_4) = U32_FROM(localNotesStack[localStackToRead], TAI_LOC_NOT, note, OLN_DEMC_4);
                FOR_U32_TO(localMessagesPacks, TAI_LOC_MSG, emplacementLocMsg, OLM_M_DEMP_4) = U32_FROM(localNotesStack[localStackToRead], TAI_LOC_NOT, note, OLN_DEMP_4);
                // calage sur suivant pour cet utilisateur
                FOR_U32_TO(localDests[localStackToRead], TAI_LOC_DST, portionDestinataire, OLD_POSIT_4) = emplacementLocMsg + 1;
            }
        }
        // --------------------- réinitialisation de la pile de messages ?



        // --------------------- application des packs de localPacks (par portions de destination)
        // application a une partie des portions
        // parcourir localMessagesPacks et appliquer par portion destinataire
        // dans un second temps, le faire par paquets de X portions
        pointeurDUnite = 0;
        for (int pack = 0; pack < nombreDePaquetsATraiter; pack++) {
            portionDestinataire = U32_FROM(localMessagesPacks, TAI_LOC_MSG, pointeurDUnite, OLM_P_DEST_4);
            longueurPaquetsToApply = U32_FROM(localMessagesPacks, TAI_LOC_MSG, pointeurDUnite, OLM_P_TAIP_4);
            pointeurDUnite++;
            for (int i = 0; i < longueurPaquetsToApply; i++) {
                emetteur = U32_FROM(localMessagesPacks, TAI_LOC_MSG, pointeurDUnite, OLM_M_EMM_4);
                demande = U32_FROM(localMessagesPacks, TAI_LOC_MSG, pointeurDUnite, OLM_M_DEMC_4);
                parametres = U32_FROM(localMessagesPacks, TAI_LOC_MSG, pointeurDUnite, OLM_M_DEMP_4);
                // traitement du messages
                doApplicate(0, emetteur, demande, parametres, portionDestinataire);
                pointeurDUnite++;
            }
        }
        // Signalement de fin de traitement des portions
        if (!SetEvent(directEndedEventHandle)) {
            printf("Erreur lors de l'activation de l'evenement localEndedEventHandle. Code : %lu\n", GetLastError());
            return 1;
        }
    }
}
DWORD WINAPI SendThread(LPVOID param) {
    int toSendStackToRead;
    uint32_t nombreDePaquetsAEmettre; // maxi 2^^32-1 car ne peut pas dépasser le nombre de messages
    uint64_t pointeurDUniteToSend; // position de depart dans toSendMessagesPacks
    uint64_t nombreDeNotesToSend; // maxi 2^^32-1 car ne peut pas dépasser le nombre de portions
    uint16_t utilisateurDestinataire;
    uint8_t nombreDeNotesDuPaquet;
    uint32_t destinataireNote;
    uint64_t emplacementMessage;
    uint16_t comptagePartiel;
    uint32_t longueurPaquetsToSend;
    int note;
    uint32_t paquet;
    // boucle principale
    while (1) {
        // --------------------- Attente
        WaitForSingleObject(sendStartEventHandle, INFINITE);
        if (!ResetEvent(sendStartEventHandle)) {
            printf("Probleme de reset de l'evenement d'envoi des messages");
        }
        // ajouter_note_toSend(); ?
        // Changement de buffer
        toSendStackToFill = 1 - toSendStackToFill;
        toSendStackIndex[toSendStackToFill] = 0;
        toSendStackToRead = 1 - toSendStackToFill;
        // --------------------- Initialisation des paquets
        nombreDePaquetsAEmettre = 0;
        pointeurDUniteToSend = 0;
        for (utilisateurDestinataire = 0; utilisateurDestinataire < nombreDUtilisateurs; utilisateurDestinataire++) {
            // Initialisation du compte partiel
            FOR_U16_TO(toSendUsers[toSendStackToRead], TAI_SND_USR, utilisateurDestinataire, OSU_DECM_2) = 0;
            // Nombre de notes pour ce destinataire
            nombreDeNotesToSend = U64_FROM(toSendUsers[toSendStackToRead], TAI_SND_USR, utilisateurDestinataire, OSU_NMES_8);
            // Position ou ecrire la premiere note des paquets pour ce destinataire
            FOR_U64_TO(toSendUsers[toSendStackToRead], TAI_SND_USR, utilisateurDestinataire, OSU_ADRP_8) = pointeurDUniteToSend + 1;
            // initialisation des paquets pour cet utilisateur
            while (nombreDeNotesToSend != 0) {
                nombreDeNotesDuPaquet = (nombreDeNotesToSend < MAX_MSGS_PER_UDP_PAQUET) ? nombreDeNotesToSend : MAX_MSGS_PER_UDP_PAQUET;
                // remplissage de l'en-tete
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_IPAD_4) = U32_FROM(netUsers, TAI_USR_NET, utilisateurDestinataire, OUN_IPAD_4);
                FOR_U16_TO(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_PORT_2) = U16_FROM(netUsers, TAI_USR_NET, utilisateurDestinataire, OUN_PORT_2);
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_DEST_4) = 0;
                FOR_U64_TO(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_TAIP_1) = nombreDeNotesDuPaquet;
                FOR_U64_TO(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_LOOP_8) = main_loop_id;
                // printf(".n=%d.", (int)nombreDeNotesDuPaquet);
                // Position du debut du prochain paquet
                pointeurDUniteToSend += (1 + nombreDeNotesDuPaquet);
                // décomptes
                nombreDePaquetsAEmettre++;
                nombreDeNotesToSend -= nombreDeNotesDuPaquet;
            }
            // mise a zero du nombre de notes (pour la fois suivante)
            FOR_U64_TO(toSendUsers[toSendStackToRead], TAI_SND_USR, utilisateurDestinataire, OSU_NMES_8) = 0;
        }
        // pour suivi
        remplissagePacksToSend = (remplissagePacksToSend > pointeurDUniteToSend) ? remplissagePacksToSend : pointeurDUniteToSend;
        // --------------------- Transfert des messages
        if (nombreDePaquetsAEmettre != 0) {
            for (note = 0; note < toSendStackIndex[toSendStackToRead]; note++) {
                destinataireNote = U32_FROM(toSendNotesStack[toSendStackToRead], TAI_SND_NOT, note, OSN_DESU_4);
                // numero de message en cours pour cet utilisateur
                emplacementMessage = U64_FROM(toSendUsers[toSendStackToRead], TAI_SND_USR, destinataireNote, OSU_ADRP_8);
                // enregistrement du message
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, emplacementMessage, OSM_M_EMMP_4) = U32_FROM(toSendNotesStack[toSendStackToRead], TAI_SND_NOT, note, OSN_EMMP_4);
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, emplacementMessage, OSM_M_EMMU_4) = U32_FROM(toSendNotesStack[toSendStackToRead], TAI_SND_NOT, note, OSN_EMMU_4);
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, emplacementMessage, OSM_M_DESP_4) = U32_FROM(toSendNotesStack[toSendStackToRead], TAI_SND_NOT, note, OSN_DESP_4);
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, emplacementMessage, OSM_M_DESU_4) = U32_FROM(toSendNotesStack[toSendStackToRead], TAI_SND_NOT, note, OSN_DESU_4);
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, emplacementMessage, OSM_M_DEMC_4) = U32_FROM(toSendNotesStack[toSendStackToRead], TAI_SND_NOT, note, OSN_DEMC_4);
                FOR_U32_TO(toSendMessagesPacks, TAI_SND_MSG, emplacementMessage, OSM_M_DEMP_4) = U32_FROM(toSendNotesStack[toSendStackToRead], TAI_SND_NOT, note, OSN_DEMP_4);
                // printf("-sent%u", U32_FROM(toSendMessagesPacks, TAI_SND_MSG, emplacementMessage, OSM_M_DEMP_4));
                // calage et sur-calage sur suivant pour changement de paquet pour cet utilisateur
                comptagePartiel = U16_FROM(toSendUsers[toSendStackToRead], TAI_SND_USR, destinataireNote, OSU_DECM_2) + 1;
                if (comptagePartiel < MAX_MSGS_PER_UDP_PAQUET) {
                    FOR_U16_TO(toSendUsers[toSendStackToRead], TAI_SND_USR, destinataireNote, OSU_DECM_2) = comptagePartiel;
                    FOR_U64_TO(toSendUsers[toSendStackToRead], TAI_SND_USR, destinataireNote, OSU_ADRP_8) = emplacementMessage + 1;
                }
                else {
                    FOR_U16_TO(toSendUsers[toSendStackToRead], TAI_SND_USR, destinataireNote, OSU_DECM_2) = 0;
                    FOR_U64_TO(toSendUsers[toSendStackToRead], TAI_SND_USR, destinataireNote, OSU_ADRP_8) = emplacementMessage + 2;
                }
            }
        }
        // --------------------- Envoi des messages
        pointeurDUniteToSend = 0;
        // printf("#%d#", nombreDePaquetsAEmettre);
        for (paquet = 0; paquet < nombreDePaquetsAEmettre; paquet++) {
            // paramètres d'envoi
            toDestSockAddr.sin_family = AF_INET;
            toDestSockAddr.sin_addr.s_addr = U32_FROM(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_IPAD_4);
            toDestSockAddr.sin_port = U16_FROM(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_PORT_2);
            // Longueur du paquet en unites (en-tête inclus)
            longueurPaquetsToSend = 1 + (uint32_t)U64_FROM(toSendMessagesPacks, TAI_SND_MSG, pointeurDUniteToSend, OSM_P_TAIP_1);
            // décalage pour ne pas envoyer l'en-tête
            // pointeurDUniteToSend++;
            // expédition
            int result = sendto(
                sendSocketHandle,
                &((uint8_t*)toSendMessagesPacks)[pointeurDUniteToSend * TAI_SND_MSG],
                longueurPaquetsToSend * TAI_SND_MSG,
                0,
                (struct sockaddr*)&toDestSockAddr,
                SOCKET_ADDRESS_LEN);
            if (result == SOCKET_ERROR) {
                printf("Probleme d'envoi de paquet. Code : %lu\n", WSAGetLastError());
                // printf(".%d.", longueurPaquetsToSend * TAI_SND_MSG);
            }
            // decalage sur paquet suivant (éventuel)
            pointeurDUniteToSend += longueurPaquetsToSend;
            // printf(".");
        }
        // Signalement de fin d'envoi
        if (!SetEvent(sendEndedEventHandle)) {
            printf("Erreur lors de l'activation de l'evenement sendEndedEventHandle. Code : %lu\n", GetLastError());
            return 1;
        }
    }
    return 0;
}
static inline __forceinline void HandleUdpPacketContent(IOCP_UDP_PACKET* packet, DWORD bytesTransferred) {
    // appele en parallele par les FillingThread : variables locales + compteurs atomiques
    InterlockedAdd64((volatile LONG64*)&cumulFluxIOCPEntrant, (LONG64)bytesTransferred);
    BOOL accepte = FALSE;
    // longueur multiple d'une unite + taille suffisante pour en-tete et 1 message
    if (bytesTransferred % TAI_RCV_NOT == 0 && bytesTransferred > TAI_RCV_NOT) {
        DWORD nbOctets = bytesTransferred - TAI_RCV_NOT;
        uint64_t loopId = U64_FROM(packet->incomeBuffer, TAI_RCV_MSG, 0, OSM_P_LOOP_8);
        // meme cycle de traitement (groupe de DIRECT_APPLICATIONS_FREQUENCY boucles), a un cycle pres ?
        int64_t ecartDeCycles = (int64_t)(main_loop_id / DIRECT_APPLICATIONS_FREQUENCY) - (int64_t)(loopId / DIRECT_APPLICATIONS_FREQUENCY);
        if (ecartDeCycles >= -1 && ecartDeCycles <= 1) {
            // valider l'émetteur / numéro d'émetteur
            // le code de vérification en mode !trust ?
            // controle de place et copie dans la meme section critique
            EnterCriticalSection(&incomeCriticalSection);
                int pile = receiveStackToFill;
                if (receiveStackIndex[pile] * TAI_RCV_NOT + nbOctets <= sizeof(receiveNotesStack[0])) {
                    memcpy(
                        receiveNotesStack[pile][receiveStackIndex[pile]],
                        packet->incomeBuffer + TAI_RCV_MSG,
                        nbOctets
                    );
                    receiveStackIndex[pile] += nbOctets / TAI_RCV_NOT;
                    accepte = TRUE;
                }
            LeaveCriticalSection(&incomeCriticalSection);
        }
        // esclave decale par rapport au maitre : retenir le numero de boucle du maitre (applique par le thread principal)
        else if (net_Client && packet->incomeClientAddress.sin_addr.s_addr == masterIpAddr) {
            InterlockedExchange64(&recalageLoopId, (LONG64)loopId);
        }
    }
    // refus : longueur invalide, paquet trop petit, numero de boucle different ou pile pleine
    if (!accepte) {
        InterlockedIncrement64((volatile LONG64*)&refusedUdp);
    }
    PostIncomeRecv(packet);
}
void InitIncomeIocp() {
    // Création du port IOCP à vide
    incomeIocpHandle = CreateIoCompletionPort(INVALID_HANDLE_VALUE, NULL, 0, 0);
    if (!incomeIocpHandle) {
        printf("Erreur de la creation IOCP\n");
        exit(EXIT_FAILURE);
    }
    // Associer le socket au Completion Port
    if (CreateIoCompletionPort((HANDLE)incomeSocketHandle, incomeIocpHandle, (ULONG_PTR)incomeSocketHandle, 0) == NULL) {
        printf("Erreur lors de l'association du socket au port IOCP: %d\n", GetLastError());
        exit(EXIT_FAILURE);
    }
    // Fixe le mode asynchrone
    u_long mode = 1;  // mode asynchrone
    if (ioctlsocket(incomeSocketHandle, FIONBIO, &mode) != 0) {
        printf("Erreur lors du réglage du mode non-bloquant\n");
        exit(EXIT_FAILURE);
    }
}
void PostIncomeRecv(IOCP_UDP_PACKET* packet) {
    DWORD incomeFlags = 0;
    // remise a zero de la structure OVERLAPPED avant chaque reutilisation
    memset(&packet->incomeOverlapped, 0, sizeof(packet->incomeOverlapped));
    packet->incomeAddressLen = sizeof(packet->incomeClientAddress);
    packet->incomeWsaBuffer.buf = packet->incomeBuffer;
    packet->incomeWsaBuffer.len = sizeof(packet->incomeBuffer);
    // arme avant l'appel : la completion peut arriver sur un FillingThread avant le retour de WSARecvFrom
    packet->arme = 1;
    int resultat = WSARecvFrom(
        incomeSocketHandle,
        &packet->incomeWsaBuffer,
        1,
        NULL,
        &incomeFlags,
        (struct sockaddr*)&packet->incomeClientAddress,
        &packet->incomeAddressLen,
        &packet->incomeOverlapped,
        NULL);
    if (resultat == SOCKET_ERROR) {
        int err = WSAGetLastError();
        if (err != WSA_IO_PENDING) {
            // echec immediat : aucune completion ne sera envoyee a l'IOCP, le tampon n'est pas arme
            packet->arme = 0;
            printf("Erreur WSARecvFrom: %d\n", err);
        }
        else {
            // printf("WSARecvFrom en attente IOCP\n");
        }
    }
    // resultat == 0 : reception terminee immediatement, mais l'IOCP est quand meme notifie
    // -> le paquet sera traite par un FillingThread : ne rien faire ici (sinon double traitement)
}
DWORD WINAPI FillingThread(LPVOID param) {
    BOOL success;
    DWORD bytesTransferred;
    ULONG_PTR key;
    IOCP_UDP_PACKET* packet;
    DWORD dwError;
    // boucle principale
    while (1) {
        success = GetQueuedCompletionStatus(incomeIocpHandle, &bytesTransferred, &key, (LPOVERLAPPED*)&packet, INFINITE);
        // tampon rendu par l'IOCP (succes ou echec) : il n'est plus en attente
        if (packet != NULL) {
            packet->arme = 0;
        }
        if (!success) {
            dwError = GetLastError();
            if (packet != NULL) {
                // echec de la reception sur ce tampon (ex. datagramme > 2048 octets) : compter et rearmer
                InterlockedIncrement64((volatile LONG64*)&refusedUdp);
                PostIncomeRecv(packet);
                continue;
            }
            if (dwError == ERROR_IO_PENDING) {
                // L'opération est en cours, ne rien faire
                // Continuer à attendre : retour au début de la boucle
                continue;
            }
            else {
                printf("Erreur GetQueuedCompletionStatus, code d'erreur : %lu\n", dwError);
                // Gérer l'erreur si nécessaire
                // Recommencer à attendre : retour au début de la boucle
                continue;
            }
        }
        // printf("Pointeur : %lu\n", receiveStackIndex[receiveStackToFill]);
        // printf("Recus : %lu\n", bytesTransferred);
        // printf("Taille : %lu\n", sizeof(receiveNotesStack[0]));
        // Vérification de la recevabilité du paquet udp
        HandleUdpPacketContent(packet, bytesTransferred);
    }
    //
    printf("SORTIE DU WORKER THREAD");
    return 0;
}
DWORD WINAPI ReceiveThread(LPVOID param) {
    // pour decompte
    int receiveStackToRead;
    int nombreDeMessagesALire;
    int nombreDeNotesValides;
    int numeroDeMessage;
    uint32_t portionDestinataire;
    uint32_t nombreDeMessages;
    // pour dépilage
    uint32_t pointeurDUnite;
    uint32_t nombreDeDestsATraiter;
    uint32_t nombreDeNotesPourLocal;
    // pour traitement
    int numeroDePaquet;
    uint32_t portionEmettrice;
    uint32_t utilisateurEmetteur;
    uint32_t commande;
    uint32_t parametres;
    int16_t chargeD16;
    int32_t chargeD32;
    // boucle principale
    while (1) {
        // attendre la demande de traitement du thread principal
        WaitForSingleObject(receiveStartEventHandle, INFINITE);
        if (!ResetEvent(receiveStartEventHandle)) {
            printf("Probleme de reset de l'evenement receiveStartEventHandle");
        }
        // Changer de buffer de réception IOCP
        EnterCriticalSection(&incomeCriticalSection);
        receiveStackToFill = 1 - receiveStackToFill;
        receiveStackIndex[receiveStackToFill] = 0;
        LeaveCriticalSection(&incomeCriticalSection);
        receiveStackToRead = 1 - receiveStackToFill;
        // Décompte des messages par destinataire (dans receiveNotesStack[receiveStackToRead])
        nombreDeMessagesALire = receiveStackIndex[receiveStackToRead];
        nombreDeNotesValides = 0;
        for (numeroDeMessage = 0; numeroDeMessage < nombreDeMessagesALire; numeroDeMessage++) {
            portionDestinataire = U32_FROM(receiveNotesStack[receiveStackToRead], TAI_SND_MSG, numeroDeMessage, OSM_M_DESP_4);
            // controle des numeros recus : une note hors limites est marquee (destinataire = NBR_CRVPS) et ignoree ensuite
            if (portionDestinataire >= NBR_CRVPS || U32_FROM(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_EMMU_4) >= nombreDUtilisateurs) {
                FOR_U32_TO(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_DSTP_4) = NBR_CRVPS;
                notesRecuesIgnorees++;
                continue;
            }
            nombreDeNotesValides++;
            nombreDeMessages = U32_FROM(receiveDests, TAI_RCV_DST, portionDestinataire, ORD_NMSGS_4);
            FOR_U32_TO(receiveDests, TAI_RCV_DST, portionDestinataire, ORD_NMSGS_4) = nombreDeMessages + 1;
        }
        // Initialisation des paquets de receiveMessagesPacks (par portion de destination)
        pointeurDUnite = 0;
        nombreDeDestsATraiter = 0;
        for (portionDestinataire = 0; portionDestinataire < NBR_CRVPS; portionDestinataire++) {
            nombreDeNotesPourLocal = U32_FROM(receiveDests, TAI_RCV_DST, portionDestinataire, ORD_NMSGS_4);
            if (nombreDeNotesPourLocal != 0) {
                // Position ou ecrire la premiere note
                FOR_U32_TO(receiveDests, TAI_RCV_DST, portionDestinataire, ORD_POSIT_4) = pointeurDUnite;
                // Position du debut du prochain paquet
                pointeurDUnite += nombreDeNotesPourLocal;
                // mise a zero du nombre de notes (pour la fois suivante)
                FOR_U32_TO(receiveDests, TAI_RCV_DST, portionDestinataire, ORD_NMSGS_4) = 0;
                nombreDeDestsATraiter++;
            }
        }
        // nombreDeNotesPourLocal = pointeurDUnite; // Si on doit supprimer des messages ?
        // Pour suivi du taux de remplissage
        remplissagePacksReceived = (remplissagePacksReceived > pointeurDUnite) ? remplissagePacksReceived : pointeurDUnite;
        // Dépilage des messages de receiveNotesStack[ receiveStackToRead ] vers receiveMessagesPacks
        if (nombreDeDestsATraiter != 0) {
            // printf("\n");
            for (numeroDeMessage = 0; numeroDeMessage < nombreDeMessagesALire; numeroDeMessage++) {
                portionDestinataire = U32_FROM(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_DSTP_4);
                if (portionDestinataire >= NBR_CRVPS) continue; // note marquee invalide
                // numero de message en cours pour cet utilisateur
                pointeurDUnite = U32_FROM(receiveDests, TAI_RCV_DST, portionDestinataire, ORD_POSIT_4);
                // enregistrement du message
                FOR_U32_TO(receiveMessagesPacks, TAI_RCV_MSG, pointeurDUnite, ORM_M_DSTP_4) = portionDestinataire;
                FOR_U32_TO(receiveMessagesPacks, TAI_RCV_MSG, pointeurDUnite, ORM_M_EMMP_4) = U32_FROM(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_EMMP_4);
                FOR_U32_TO(receiveMessagesPacks, TAI_RCV_MSG, pointeurDUnite, ORM_M_EMMU_4) = U32_FROM(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_EMMU_4);
                FOR_U32_TO(receiveMessagesPacks, TAI_RCV_MSG, pointeurDUnite, ORM_M_DEMC_4) = U32_FROM(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_DEMC_4);
                FOR_U32_TO(receiveMessagesPacks, TAI_RCV_MSG, pointeurDUnite, ORM_M_DEMP_4) = U32_FROM(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_DEMP_4);
                // calage sur suivant pour cet utilisateur
                FOR_U32_TO(receiveDests, TAI_RCV_DST, portionDestinataire, ORD_POSIT_4) = pointeurDUnite + 1;
                // printf("-recv%u", U32_FROM(receiveNotesStack[receiveStackToRead], TAI_RCV_NOT, numeroDeMessage, ORN_EMMP_4));
            }
            // printf("\n");
        }
        // Appliquer les messages (seules les notes valides ont ete rangees dans receiveMessagesPacks)
        for (numeroDeMessage = 0; numeroDeMessage < nombreDeNotesValides; numeroDeMessage++) {
            portionDestinataire = U32_FROM(receiveMessagesPacks, TAI_RCV_MSG, numeroDeMessage, ORM_M_DSTP_4);
            portionEmettrice = U32_FROM(receiveMessagesPacks, TAI_RCV_MSG, numeroDeMessage, ORM_M_EMMP_4);
            utilisateurEmetteur = U32_FROM(receiveMessagesPacks, TAI_RCV_MSG, numeroDeMessage, ORM_M_EMMU_4);
            commande = U32_FROM(receiveMessagesPacks, TAI_RCV_MSG, numeroDeMessage, ORM_M_DEMC_4);
            parametres = U32_FROM(receiveMessagesPacks, TAI_RCV_MSG, numeroDeMessage, ORM_M_DEMP_4);
            // traitement du message
            doApplicate(utilisateurEmetteur, portionEmettrice, commande, parametres, portionDestinataire);
        }
        // printf("\n");
        // Dire qu'on a fini
        if (!SetEvent(receiveFinishedEventHandle)) {
            printf("Erreur lors de l'activation de receiveFinishedEventHandle. Code : %lu\n", GetLastError());
            return 1;
        }
    }
    return 0;
}
LRESULT CALLBACK WindowProc(HWND windowHandle, UINT uMsg, WPARAM wParam, LPARAM lParam) {
    switch (uMsg) {
    case WM_KEYDOWN: {
        // affichage fenetre + nom de fenetre
        if (wParam == 'A' || wParam == 'a') { // Types de portions
            modeTracage = 0;
            SetWindowText(windowHandle, nom_fenetre_a0);
            return 0;
        }
        if (wParam == 'Z' || wParam == 'z') { // Valeurs des blocs de boutons
            modeTracage = 1;
            SetWindowText(windowHandle, nom_fenetre_z1);
            return 0;
        }
        if (wParam == 'E' || wParam == 'e') { // Charges et chronos
            modeTracage = 2;
            SetWindowText(windowHandle, nom_fenetre_e2);
            return 0;
        }
        if (wParam == 'R' || wParam == 'r') { // Activites et retro-activités
            modeTracage = 3;
            SetWindowText(windowHandle, nom_fenetre_r3);
            return 0;
        }
        // zoom graphique (pave numerique)
        if (wParam == VK_ADD) { // zoom avant
            // zoomGraphique = (zoomGraphique < 8) ? zoomGraphique * 2 : 8;
            zoomGraphique = (zoomGraphique < 16) ? zoomGraphique * 2 : 16;
            return 0;
        }
        if (wParam == VK_SUBTRACT) { // zoom arriere
            zoomGraphique = (zoomGraphique > 1) ? zoomGraphique / 2 : 1;
            return 0;
        }
        // position visualisation
        if (wParam == 'X' || wParam == 'x') { // x-1
            visualize_x = (visualize_x > 0) ? visualize_x - 1 : DIMENSION_X - 1;
            return 0;
        }
        if (wParam == 'V' || wParam == 'v') { // x+1
            visualize_x = (visualize_x < (DIMENSION_X - 1)) ? visualize_x + 1 : 0;
            return 0;
        }
        if (wParam == 'C' || wParam == 'c') { // y-1
            visualize_y = (visualize_y < (DIMENSION_Y - 1)) ? visualize_y + 1 : 0;
            return 0;
        }
        if (wParam == 'D' || wParam == 'd' || wParam == 'f' || wParam == 'F') { // y+1
            visualize_y = (visualize_y > 0) ? visualize_y - 1 : DIMENSION_Y - 1;
            return 0;
        }
        if (wParam == 'W' || wParam == 'w') { // z-1
            visualize_z = (visualize_z > 0) ? visualize_z - 1 : DIMENSION_Z - 1;
            return 0;
        }
        if (wParam == 'Q' || wParam == 'q' || wParam == 's' || wParam == 'S') { // z+1
            visualize_z = (visualize_z < (DIMENSION_Z - 1)) ? visualize_z + 1 : 0;
            return 0;
        }
        // Fonctionnalités directes
        if (wParam == 'K' || wParam == 'k') {
            do_direct = 1 - do_direct;
        }
        // Fonctionnalités d'envoi
        if (wParam == 'L' || wParam == 'l') {
            if (!net_Okay) {
                do_send = FALSE;
            }
            else {
                do_send = 1 - do_send;
            }
            return 0;
        }
        // Fonctionnalités de réception
        if (wParam == 'M' || wParam == 'm') {
            if (!net_Okay) {
                do_recv = FALSE;
            }
            else {
                do_recv = 1 - do_recv;
            }
            return 0;
        }
        // Mode pas a pas (toggle)
        if (wParam == 'B' || wParam == 'b') {
            mode_pas_a_pas = (mode_pas_a_pas == 0 ? 1 : 0);
            return 0;
        }
        // Avancer d'un pas (en mode pas a pas)
        if (wParam == 'N' || wParam == 'n') {
            if (mode_pas_a_pas == 1) {
                mode_pas_a_pas = 2;
            }
            return 0;
        }
        // Affichage console
        if (wParam == 'G' || wParam == 'g') {
            affichageConsole = (affichageConsole + NOMBRE_DE_PAGES - 1) % NOMBRE_DE_PAGES;
            return 0;
        }
        if (wParam == 'H' || wParam == 'h') {
            affichageConsole = (affichageConsole + 1) % NOMBRE_DE_PAGES;
            return 0;
        }
        // Load / save (en mode pas a pas seulement)
        if (wParam == 'I' || wParam == 'i') {
            if (mode_pas_a_pas == 1) {
                load_cervelet();
            }
            return 0;
        }
        if (wParam == 'O' || wParam == 'o') {
            if (mode_pas_a_pas == 1) {
                save_cervelet();
            }
            return 0;
        }
        if (wParam == 'P' || wParam == 'p') {
            printf("Key P pressed, exiting...\n");
            PostQuitMessage(0);
            return 0;
        }
        return 0;
    }
    case WM_SIZE: {
        return 0;
    }
    case WM_PAINT: {
        PAINTSTRUCT paintStructure;
        HDC DrawingCtxHandle = BeginPaint(windowHandle, &paintStructure);
        //
        HDC DrawingCtxHandle2 = CreateCompatibleDC(DrawingCtxHandle);
        //
        BITMAPINFO bitMapInfos;
        ZeroMemory(&bitMapInfos, sizeof(BITMAPINFO)); // biSizeImage, biXPelsPerMeter, biYPelsPerMeter, biClrUsed, biClrImportant
        bitMapInfos.bmiHeader.biSize = sizeof(BITMAPINFOHEADER);
        bitMapInfos.bmiHeader.biWidth = LARGEUR_GRAPHIQUE;
        bitMapInfos.bmiHeader.biHeight = -HAUTEUR_GRAPHIQUE;
        bitMapInfos.bmiHeader.biPlanes = 1;
        bitMapInfos.bmiHeader.biBitCount = NOMBRE_OCTET_PAR_POINT * 8;
        bitMapInfos.bmiHeader.biCompression = BI_RGB;
        void* pBitDataAdress = NULL;
        HBITMAP pBitDataHandle = CreateDIBSection(DrawingCtxHandle2, &bitMapInfos, DIB_RGB_COLORS, &pBitDataAdress, NULL, 0);
        if ((pBitDataHandle == 0) || (pBitDataAdress == 0)) {
            if (pBitDataHandle) DeleteObject(pBitDataHandle); // liberation avant le saut (sinon fuite)
            DeleteDC(DrawingCtxHandle2); // liberation avant le saut (sinon fuite)
            goto cWP_no_dibs;
        }
        HGDIOBJ OldBitmapHandle2 = SelectObject(DrawingCtxHandle2, pBitDataHandle);
        GdiFlush();
        unsigned char* pixelData = (unsigned char*)pBitDataAdress;
        for (uint16_t lig = 0; lig < HAUTEUR_GRAPHIQUE; lig++) {
            for (uint16_t col = 0; col < LARGEUR_GRAPHIQUE; col++) {
                uint8_t* px = pixelData + lig * OCTETS_PAR_LIGNE + col * NOMBRE_OCTET_PAR_POINT; // adresse du pixel, calculee une fois
                switch (modeTracage) {
                    // ------------------------------------------------------- Types de portions A0
                    case 0: {
                        switch (crvDatas[visualize_z][lig][col][OCP_TYPESTEV_1]) {
                            case TYPE_SEGMENT_MORT: { // segment mort (etat 11) : gris fonce
                                px[ROUG] = 63;
                                px[VERT] = 63;
                                px[BLEU] = 63;
                                break;
                            }
                            case TYPE_PULSEUR:
                            case TYPE_LECTEUR:
                            case TYPE_EXTENSION_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_EXTENSION_PARTIEL:
                            case TYPE_EXTENSION_COMPLET: {
                                px[ROUG] = 255;
                                break;
                            }
                            case TYPE_SEGMENT_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_SEGMENT_PARTIEL:
                            case TYPE_SEGMENT_COMPLET: {
                                // px[VERT] = 255; // remplace : l'intensite du vert distingue maintenant le type de dendrite (octet 7, bits 7-6)
                                px[VERT] = intensiteVertDendrite[crvDatas[visualize_z][lig][col][OCP_S_TDEND_1] >> DECALAGE_S_TDEND];
                                break;
                            }
                            case TYPE_NEURONE_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_NEURONE_PARTIEL:
                            case TYPE_NEURONE_COMPLET: {
                                px[ROUG] = 63;
                                px[VERT] = 127;
                                px[BLEU] = 255;
                                break;
                            }
                        }
                        break;
                    }
                    // ------------------------------------------------------- Blocs synaptiques Z1
                    case 1: {
                        switch (crvDatas[visualize_z][lig][col][OCP_TYPESTEV_1]) {
                            case TYPE_SEGMENT_MORT: { // segment mort (etat 11) : gris fonce
                                px[ROUG] = 63;
                                px[VERT] = 63;
                                px[BLEU] = 63;
                                break;
                            }
                            case TYPE_PULSEUR: {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_P_BSYNV_1];
                                int8_t valeur8 = *(int8_t*)baseAddress;
                                if (valeur8 >= 0) {
                                    uint8_t intensite = transTab_u7_log_to_u8[valeur8];
                                    px[VERT] = intensite;
                                }
                                else if (valeur8 >= -127) {
                                    uint8_t intensite = transTab_u7_log_to_u8[-valeur8];
                                    px[ROUG] = intensite;
                                }
                                else {
                                    px[BLEU] = 255;
                                }
                                break;
                            }
                            case TYPE_LECTEUR: {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_L_BSYNV_1];
                                int8_t valeur8 = *(int8_t*)baseAddress;
                                if (valeur8 >= 0) {
                                    uint8_t intensite = transTab_u7_log_to_u8[valeur8];
                                    px[VERT] = intensite;
                                }
                                else if (valeur8 >= -127) {
                                    uint8_t intensite = transTab_u7_log_to_u8[-valeur8];
                                    px[ROUG] = intensite;
                                }
                                else {
                                    px[BLEU] = 255;
                                }
                                break;
                            }
                            case TYPE_EXTENSION_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_EXTENSION_PARTIEL:
                            case TYPE_EXTENSION_COMPLET: {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_E_BSYNV_1];
                                int8_t valeur8 = *(int8_t*)baseAddress;
                                if (valeur8 >= 0) {
                                    uint8_t intensite = transTab_u7_log_to_u8[valeur8];
                                    px[VERT] = intensite;
                                }
                                else if (valeur8 >= -127) {
                                    uint8_t intensite = transTab_u7_log_to_u8[-valeur8];
                                    px[ROUG] = intensite;
                                }
                                else {
                                    px[ROUG] = 127;
                                    px[VERT] = 127;
                                    px[BLEU] = 127;
                                }
                                break;
                            }
                        }
                        break;
                    }
                    // ------------------------------------------------------- Traçage des charges E2
                    case 2: {
                        switch (crvDatas[visualize_z][lig][col][OCP_TYPESTEV_1]) {
                            case TYPE_SEGMENT_MORT: { // segment mort (etat 11) : gris fonce
                                px[ROUG] = 63;
                                px[VERT] = 63;
                                px[BLEU] = 63;
                                break;
                            }
                            case TYPE_PULSEUR: {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_P_CHARGI_2];
                                uint16_t chargeU16 = *(uint16_t*)baseAddress;
                                uint8_t puissanceU8 = crvDatas[visualize_z][lig][col][OCP_P_SEUIL_1];
                                uint16_t seuilU16 = (1 << puissanceU8) - 1;
                                // charge > seuil possible juste avant le tir : index borne a 65535 (et seuil nul evite)
                                uint32_t indexCharge = (seuilU16 != 0) ? 65535u * chargeU16 / seuilU16 : 65535;
                                uint8_t intensite = transTab_u16_log_to_u8[indexCharge > 65535 ? 65535 : indexCharge];
                                px[VERT] = intensite;
                                break;
                            }
                            case TYPE_SEGMENT_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_SEGMENT_PARTIEL:
                            case TYPE_SEGMENT_COMPLET: {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_S_CHARG3_2];
                                int16_t chargeS16 = *(int16_t*)baseAddress;
                                if (chargeS16 == CHARGE_INVALIDE) {
                                    baseAddress = &crvDatas[visualize_z][lig][col][OCP_S_CHARG2_2];
                                    chargeS16 = *(int16_t*)baseAddress;
                                    if (chargeS16 == CHARGE_INVALIDE) {
                                        baseAddress = &crvDatas[visualize_z][lig][col][OCP_S_CHARG1_2];
                                        chargeS16 = *(int16_t*)baseAddress;
                                        if (chargeS16 == CHARGE_INVALIDE) {
                                            baseAddress = &crvDatas[visualize_z][lig][col][OCP_CHARG0_2];
                                            chargeS16 = *(int16_t*)baseAddress;
                                        }
                                    }
                                }
                                if (chargeS16 >= 0) {
                                    uint8_t intensite = transTab_u15_log_to_u8[(uint16_t)chargeS16];
                                    px[VERT] = intensite;
                                }
                                else if (chargeS16 >= -32767) {
                                    uint8_t intensite = transTab_u15_log_to_u8[(uint16_t)(-chargeS16)];
                                    px[ROUG] = intensite;
                                }
                                else {
                                    px[ROUG] = 127;
                                    px[VERT] = 127;
                                    px[BLEU] = 127;
                                }
                                break;
                            }
                            case TYPE_NEURONE_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_NEURONE_PARTIEL:
                            case TYPE_NEURONE_COMPLET: { // afficher comme pour les pulseurs
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_CHARG0_2];
                                int16_t chargeS16 = *(int16_t*)baseAddress;
                                uint8_t refractaireU8 = crvDatas[visualize_z][lig][col][OCP_N_CREFR_1];
                                if (refractaireU8 != 0) {
                                    // periode refractaire : bleu, de 255 (tir) vers 0 (fin de periode)
                                    uint8_t baseRefractaireU8 = crvDatas[visualize_z][lig][col][OCP_N_BREFR_1];
                                    uint8_t intensite = (baseRefractaireU8 != 0) ? (uint8_t)(255 * refractaireU8 / baseRefractaireU8) : 255;
                                    px[BLEU] = intensite;
                                }
                                else if (chargeS16 >= 0) {
                                    uint8_t puissanceU8 = crvDatas[visualize_z][lig][col][OCP_N_SEUIL_1];
                                    uint16_t seuilU16 = (1 << puissanceU8) - 1;
                                    // charge > seuil possible avant le traitement du tir : index borne a 65535 (et seuil nul evite)
                                    uint32_t indexCharge = (seuilU16 != 0) ? 65535u * (uint32_t)chargeS16 / seuilU16 : 65535;
                                    uint8_t intensite = transTab_u16_log_to_u8[indexCharge > 65535 ? 65535 : indexCharge];
                                    px[VERT] = intensite;
                                }
                                else {
                                    uint8_t intensite = transTab_u16_log_to_u8[- 65535 * chargeS16 / 32768];
                                    px[ROUG] = intensite;
                                }
                                break;
                            }
                        }
                        break;
                    }
                    // ------------------------------------------------------- Traçage des activités R3
                    case 3: {
                        switch (crvDatas[visualize_z][lig][col][OCP_TYPESTEV_1]) {
                            case TYPE_SEGMENT_MORT: { // segment mort (etat 11) : gris fonce
                                px[ROUG] = 63;
                                px[VERT] = 63;
                                px[BLEU] = 63;
                                break;
                            }
                            case TYPE_SEGMENT_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_SEGMENT_PARTIEL:
                            case TYPE_SEGMENT_COMPLET : {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_ACTIVITE_1];
                                uint8_t activite8 = *(uint8_t*)baseAddress;
                                uint8_t intensite = (activite8 > 0) ? 255 : 0;
                                px[VERT] = intensite;
                                break;
                            }
                            case TYPE_NEURONE_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_NEURONE_PARTIEL:
                            case TYPE_NEURONE_COMPLET: {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_ACTIVITE_1];
                                uint8_t activite8 = *(uint8_t*)baseAddress;
                                uint8_t intensite = (activite8 > 0) ? 255 : 0;
                                px[ROUG] = intensite / 4;
                                px[VERT] = intensite / 2;
                                px[BLEU] = intensite;
                                break;
                            }
                            case TYPE_EXTENSION_GERME: // l'etat d'evolution n'influe pas sur l'affichage
                            case TYPE_EXTENSION_PARTIEL:
                            case TYPE_EXTENSION_COMPLET: {
                                uint8_t* baseAddress = &crvDatas[visualize_z][lig][col][OCP_ACTIVITE_1];
                                uint8_t activite8 = *(uint8_t*)baseAddress;
                                uint8_t intensite = (activite8 > 0) ? 255 : 0;
                                px[ROUG] = intensite;
                                break;
                            }
                        }
                        break;
                    }
                }
            }
            // Le complement de ligne DWORD n'est pas la car il est integre au calcul d'adresse (OCTETS_PAR_LIGNE)
        }
        // Faire ici le tracage d'un point simple
        pixelData[visualize_y * OCTETS_PAR_LIGNE + visualize_x * NOMBRE_OCTET_PAR_POINT + ROUG] = 255;
        pixelData[visualize_y * OCTETS_PAR_LIGNE + visualize_x * NOMBRE_OCTET_PAR_POINT + VERT] = 255;
        pixelData[visualize_y * OCTETS_PAR_LIGNE + visualize_x * NOMBRE_OCTET_PAR_POINT + BLEU] = 255;
        // copie de ce qui a ete trace vers le contexte de la fenetre
        // BitBlt(DrawingCtxHandle, 0, 0, LARGEUR_GRAPHIQUE, HAUTEUR_GRAPHIQUE, DrawingCtxHandle2, 0, 0, MERGECOPY); // devrait etre SRCCOPY
        // BitBlt(DrawingCtxHandle, 0, 0, LARGEUR_GRAPHIQUE, HAUTEUR_GRAPHIQUE, DrawingCtxHandle2, 0, 0, SRCCOPY); // MERGECOPY = image ET pinceau (blanc par defaut) : meme resultat par chance
        // -> remplace par StretchBlt pour le zoom (a x1, meme resultat que le BitBlt)
        {
            // tuile (quart de zone a chaque niveau) contenant le point de lecture (bitmap top-down : ligne = y)
            int largeurSource = LARGEUR_GRAPHIQUE / zoomGraphique;
            int hauteurSource = HAUTEUR_GRAPHIQUE / zoomGraphique;
            // ancien : morceau centre sur le point de lecture, bloque aux bords du cerveau
            // int xSource = (int)visualize_x - largeurSource / 2;
            // int ySource = (int)visualize_y - hauteurSource / 2;
            // xSource = (xSource < 0) ? 0 : ((xSource > LARGEUR_GRAPHIQUE - largeurSource) ? LARGEUR_GRAPHIQUE - largeurSource : xSource);
            // ySource = (ySource < 0) ? 0 : ((ySource > HAUTEUR_GRAPHIQUE - hauteurSource) ? HAUTEUR_GRAPHIQUE - hauteurSource : ySource);
            int xSource = ((int)visualize_x / largeurSource) * largeurSource;
            int ySource = ((int)visualize_y / hauteurSource) * hauteurSource;
            // gros pixels nets, sans lissage
            SetStretchBltMode(DrawingCtxHandle, COLORONCOLOR);
            StretchBlt(DrawingCtxHandle, 0, 0, LARGEUR_GRAPHIQUE, HAUTEUR_GRAPHIQUE, DrawingCtxHandle2, xSource, ySource, largeurSource, hauteurSource, SRCCOPY);
        }
        // recuperation de l'ancien objet bitmap 2
        SelectObject(DrawingCtxHandle2, OldBitmapHandle2);
        // destruction de l'objet bitmap 2
        DeleteObject(pBitDataHandle);
        // destruction du DIB ?
        DeleteDC(DrawingCtxHandle2);
        // cloture du tracage
    cWP_no_dibs:
        EndPaint(windowHandle, &paintStructure);
        return 0;
    }
    case WM_DESTROY:
        PostQuitMessage(0);
        return 0;
    default:
        return DefWindowProcA(windowHandle, uMsg, wParam, lParam);
    }
}
#pragma endregion