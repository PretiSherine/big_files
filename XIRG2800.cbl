000100***************************************************************** 00010000
000200*         I D E N T I F I C A T I O N   D I V I S I O N         * 00020000
000300***************************************************************** 00030000
000400*                                                                 00040000
000500 IDENTIFICATION DIVISION.                                         00050000
000600 PROGRAM-ID.    XIRG2800.                                         00060000
000700 AUTHOR.        REGIONAL INVOICE BILLING.                         00070000
000800 DATE-WRITTEN.  JUNE 1995.                                        00080000
000900 DATE-COMPILED.                                                   00090000
001000 SECURITY.                                                        00100000
001100 COPY PROP0AA0.                                                   00110000
001200                                                                  00120000
001300     EJECT                                                        00130000
001400***************************************************************** 00140000
001500*           D E S C R I P T I O N  O F  P R O G R A M           * 00150000
001600*                                                               * 00160000
001700* PROGRAM ID:      XIRG2800                                     * 00170000
001800*                                                               * 00180000
001900* PROGRAM NAME:    "INITIAL INVOICE GUIDING AND GENERATE INVOICE* 00190000
002000*                   CONFIRMATION FILES"                         * 00200000
002100*                                                               * 00210000
002200* FUNCTIONAL AREA: REGIONAL ENTRY                               * 00220000
002300*                                                               * 00230000
002400* PURPOSE:         THIS PROGRAM WILL PERFORM GUIDING, CREATE THE* 00240000
002500*                  REVISED FINAL FILE,THE EMI FILE AND THE GDF  * 00250000
002600*                  CONFIRMATION FILE(ID0300, ID0400, 015121,    * 00260000
002700*                  495101). EACH OF THESE FUNCTIONS MAY OR MAY  * 00270000
002800*                  NOT BE PERFORMED (BASED ON THE DATA CENTER   * 00280000
002900*                  THAT IT IS EXECUTING IN AND THE SUPPLIER     * 00290000
003000*                  BEING PROCESSED).                            * 00300000
003100*                                                               * 00310000
003200* NOTE: THIS PROGRAM WAS WRITTEN TO HANDLE MULTIPLE SUPPLIERS   * 00320000
003300*       HOWEVER THE OUTPUT FILES REQUIRE UNIQUE DATA PER SUPPLIER 00330000
003400*       SO UNTIL 1) THE OUTPUT FILES CAN CONTAIN MULTIPLE       * 00340000
003500*       SUPPLIER INFORMATION OR 2) THE PROGRAM/JCL IS CHANGED   * 00350000
003600*       THE PROGRAM SHOULD NOT BE RUN FOR MULTIPLE SUPPLIERS.   * 00360000
003700*       ALSO THE C4000 TABLE IS MOVED TO THE C4000LK1 BEFORE THE* 00370000
003800*       FIRST CALL TO XIRV1010 AND AFTER THE LAST CALL THE      * 00380000
003900*       C4000LK1(RESULTS) IS MOVED TO THE C4000 TABLE.          * 00390000
004000*                                                               * 00400000
004100* DESCRIPTION:                                                  * 00410000
004200*   THIS MODULE WILL DETERMINE IF INITIAL INVOICE GUIDING IS TO * 00420000
004300*   BE PERFORMED FOR THE CARRIER'S INVOICE DATA, IN THE USWEST  * 00430000
004400*   DATA CENTER THAT IT IS CURRENTLY EXECUTING IN. IF IT IS, IT * 00440000
004500*   WILL PERFORM THIS FUNCTION.  IF A REVISED FINAL FILE IS     * 00450000
004600*   REQUIRED FOR THE CRIS ORGANIZATION IN THE DATA CENTER THAT  * 00460000
004700*   THAT THIS PROGRAM IS PROCESSING IN, THE PROGRAM WILL CREATE * 00470000
004800*   THAT FILE.                                                  * 00480000
004900*                                                               * 00490000
005000*   IF A GDF INVOICE FILE IS NEEDED FOR THE CARRIER THAT THIS   * 00500000
005100*   PROGRAM IS EXECUTING FOR, THIS MODULE WILL GATHER THE       * 00510000
005200*   INFORMATION USED IN THE CREATION OF THESE RECORDS (ID0300,  * 00520000
005300*   ID0400, 495101, AND UNGUIDED MISSED BILL RECORDS(015121)).  * 00530000
005400*                                                               * 00540000
005500*   THIS MODULE WILL INTERFACE WITH THE XIRC7000 MODULE TO      * 00550000
005600*   INSURE THAT ALL GUIDES HAVE BEEN LOADED BEFORE ANY EXECUTION* 00560000
005700*   IS ATTEMPTED. IT WILL ACCESS THE XIRV1010 MODULE TO PERFORM * 00570000
005800*   THE ACCOUNT ASSOCIATION FUNCTIONS, AND FOR THOSE ACCOUNTS   * 00580000
005900*   THAT GUIDE, IT WILL CALL THE XIRZ1010 MODULE TO IDENTIFY THE* 00590000
006000*   INVOICES NEXT EXPECTED BILL DATE. IT WILL HAVE TO ACCESS THE* 00600000
006100*   XIRZ4000 MODULE TO IDENTIFY IF THE INVOICE 015121 RECORD    * 00610000
006200*   PROCESSED WAS A MISSED BILL RECORD THAT GUIDED TO A FINAL   * 00620000
006300*   ACCOUNT. IF THE 015121 RECORD IS ABLE TO GUIDE, AND IT IS   * 00630000
006400*   NOT A MISSED BILL RECORD GUIDING TO A FINAL ACCOUNT, THE    * 00640000
006500*   XIRZ3000 MODULE WILL BE ACCESSED TO MARK THE IDB ACCOUNTS   * 00650000
006600*   TABLE. THIS MODULE ALSO INTERFACES WITH THE CONTROLS        * 00660000
006700*   SUBSYSTEM FOR SUPPLIER DEPENDANCIES INFORMATION, THE ERRORS * 00670000
006800*   SUBSYSEMT FOR ALL ERROR CONDITIONS AND THE ABEND MODULE     * 00680000
006900*   XIRZ9000 FOR ALL ABEND CONDITIONS.                          * 00690000
007000*                                                               * 00700000
007100*   THIS MODULE HAS AN INTERNAL RESTART AND IS COMMITTED AT     * 00710000
007200*   THE PACK LEVEL.                                             * 00720000
007300*                                                               * 00730000
007400* FREQUENCY:       THIS PROGRAM WILL RUN AFTER THE INVOICE ENTRY* 00740000
007500*                  PROGRAM XIRI1000, HAS COMPLETED PROCESSING   * 00750000
007600*                  THE MOST RECENT INVOICE TRANSMISSION FOR A   * 00760000
007700*                  CARRIER.                                     * 00770000
007800*                                                               * 00780000
007900* INPUT/OUTPUT:                                                 * 00790000
008000*                                                               * 00800000
008100*   PARAMETER                               POSSIBLE            * 00810000
008200*      CARD           DESCRIPTION            VALUES    REQUIRED * 00820000
008300*   ---------   -------------------------   ---------  -------- * 00830000
008400*   NONE                                                   N    * 00840000
008500*                                                               * 00850000
008600*     TABLE    TABLE                                    ACCESS  * 00860000
008700*     VIEW       #            TABLE NAME                 TYPE   * 00870000
008800*   ---------  ------  -----------------------------   -------- * 00880000
008900*   XIRG022Y   20.09   XY4DSC3T SPLR FIL RUL           SELECT   * 00890000
009000*   XIRG025Y   18.20   XX4DRA3T RUN STATUS             SELECT   * 00900000
009100*                      XX4DRA2T RUN CONTROL            SELECT   * 00910000
009200*   XIRG026Y   ??.??   XZ4AUA4T TRANSMISSION INITIAL   FETCH/   * 00920000
009300*                               ASSOCIATION STATUS     UPDATE   * 00930000
009400*   XIRG027Y   01.10   XZ8USA1T SPLR USAGE DATA        FETCH    * 00940000
009500*                                                      UPDATE   * 00950000
009600*   XIRG028Y   01.30   XZ8USA3T SPLR USAGE MESSAGES    SELECT   * 00960000
009700*   XIRG029Y   20.15   XY4DSC1T SPLR                   SELECT   * 00970000
009800*   XIRG041Y   01.20   XZ8USA2T SPLR USAGE DETAIL DATA SELECT   * 00980000
009900*   XIRG042Y   20.11   XY4DSB4T REGION                 SELECT   * 00990000
010000*   XIRG044Y   20.25   XY4DSR1T SPLR REGION FUNCTION   SELECT   * 01000000
010100*                               RULES                           * 01010000
010200*   XIRG045Y   ??.??   XZ4AUA7T TRANSMISSION PURCHASE  SELECT   * 01020000
010300*                               STATISTICS             UPDATE   * 01030000
010400*                                                      INSERT   * 01040000
010500*   XIRG046Y   07.10   XY4DSA2T ERROR REPOSITORY       DELETE   * 01050000
010600*   XIRG047Y   19.10   XZ4AUA1T TRANSMISSION PURCHASE  FETCH    * 01060000
010700*                      XZ4AUA2T PACK STATUS                     * 01070000
010800*   XIRG057Y   07.10   XY4DSA2T ERROR REPOSITORY       SELECT   * 01080000
010900*                      XY4DSC6T XREF TO ERRORS                  * 01090000
011000*   XIRG064Y   19.10   XZ4AUA1T TRANSMISSION PURCHASE  FETCH    * 01100000
011100*   XIRG083Y   ??.??   XY4CAA5T REVISED FINALS         INSERT   * 01110000
011200*   DISTRIBUTED        XZ4AUA2T PACK STATUS                     * 01120000
011300*                                                               * 01130000
011400*                                                   SORT        * 01140000
011500*   FILE ID            RECORD NAME              SPECIFICATION   * 01150000
011600*   --------   -----------------------------   ---------------- * 01160000
011700*   G280001O   REVISED FINAL FILE              ????             * 01170000
011800*   G280002O   INVOICE CONFIRMATION FILE       ????             * 01180000
011900*   G280003O   SPRINT EMI FILE                 ????             * 01190000
012000*                                                               * 01200000
012100* ASSOCIATED PROGRAMS:                                          * 01210000
012200*                                                               * 01220000
012300*             PROGRAM ID   PROGRAM NAME                         * 01230000
012400*             ----------   ----------------------------------   * 01240000
012500*  CALLED BY: SYSTEM                                            * 01250000
012600*  CALLS:     XIRC1000     DETERMINE SUPPLIER                   * 01260000
012700*             XIRC2000     VALIDATE DEPENDENCES                 * 01270000
012800*             XIRC4000     END OF SUPPLIER                      * 01280000
012900*             XIRC5000     END OF JOB                           * 01290000
013000*             XIRC7000     CHECK GUIDE COUNTS MODULE            * 01300000
013100*             XIRE1000     ERROR PROCESSING                     * 01310000
013200*             XIRV1010     ASSOCIATE MODULE FOR RESOLD ACCOUNT  * 01320000
013300*             XIRZ1000     PROGRAM START TIME                   * 01330000
013400*             XIRZ1010     NEXT EXPECTED BILL DATE              * 01340000
013500*             XIRZ3000     MARK IDB ACCOUNTS MOCULE             * 01350000
013600*             XIRZ4000     IDENTIFY IF MISSED BILL RECORD GUIDES* 01360000
013700*                          TO BINAL ACCOUNT                     * 01370000
013800*             XIRZ5058     UNIVERSITY BLOCK PROCESSING          * 01380000
013900*             XIRZ7000     TRAIT TABLES                         * 01390000
014000*             XIRG2810     RETURN CODE 35 PROCESSING            * 01400000
014100*             XIRZ9000     ABEND PROCESSING                     * 01410000
014200*                                                               * 01420000
014300***************************************************************** 01430000
014400     EJECT                                                        01440000
014500***************************************************************** 01450000
014600***                                                           *** 01460000
014700***            P R O G R A M     H I S T O R Y                *** 01470000
014800***                                                           *** 01480000
014900***************************************************************** 01490000
015000*              M O D I F I C A T I O N   L O G                  * 01500000
015100***************************************************************** 01510000
015200* RELEASE  TR/MCR                                               * 01520000
015300*    #        #    AUTHOR   DATE    MODIFICATION DESCRIPTION    * 01530000
015400***************************************************************** 01540000
015500*  950914  941222-71GAF   06/16/95  INITIAL RELEASE             * 01550000
015600*  950914  151712   GAF   09/21/95  CHANGE WAS TO PERFORM A     * 01560000
015700*                         SELECT ON AUA2 FOR THE INVOICE ADVICE * 01570000
015800*                         RECORD(495101) AND THE UNGUIDABLE ERROR 01580000
015900*                         RECORD(ID0300) TO GET THE SUM21-BLG-NO* 01590000
016000*                         THIS REPRESENTS THE BILLING NUMBER    * 01600000
016100*                         BEFORE THE X-BOARDER CHANGE           * 01610000
016200*  EMER    152287   GAF   09/29/95  CHANGE WAS TO PRODUCE 015121* 01620000
016300*                         RECORDS FOR MBR'S THAT GUIDE.         * 01630000
016400*  EMER    152287   SJEN  10/23/95  CHANGE WAS TO PROCESS ALL   * 01640000
016500*                         ENTRIES ON THE XZ4AUA4T THROUGH VIEW  * 01650000
016600*                         XIRG026Y WHERE THE ASSB-COMPLN-TMSTMP * 01660000
016700*                         IS EQUAL TO THE DEFAULT VALUE '1900-  * 01670000
016800*                         01-01-00.00.00.000000' AND TO ADD IN  * 01680000
016900*                         THE NUMBER OF 81 RECORDS(TOT-MSG-NO)  * 01690000
017000*                         WITH THE NUMBER OF 27 RECORDS (TOT-SUM* 01700000
017100*                         RCD-NO) TO OBTAIN THE ADVS-TOT-RCDS,  * 01710000
017200*                         AND TO POPULATE MSG_PSTD_NO AND MSG_  * 01720000
017300*                         UNGID_NO ON THE XZ4AUA7T TABLE USING  * 01730000
017400*                         THE TOT-MSG-NO RATHER THAN THE TOT-   * 01740000
017500*                         SUM-RCD-NO.                           * 01750000
017600*  R960215 950801 JSANCHE 11/10/95  CIC EXPANSION CHANGED COPY  * 01760000
017700*                                   NAMES: E495101M, & E015121M.* 01770000
017800*                                                               * 01780000
017900*  950203-70      M. LAW  11/25/95  ADDED GUIDING AND EMI LOGIC * 01790000
018000*                                   FOR SPRINT                  * 01800000
018100*                                                               * 01810000
018200* 960509 TR#159427  CSR   01/31/96  CHANGED 1400- TO DO ERROR   * 01820000
018300*                                   HANDLING CHORES IF RTRN-CD  * 01830000
018400*                                   OF C7000LK1 > ZEROES.       * 01840000
018500*                                                               * 01850000
018600* 960613 TR#166383  CSR   05/06/96  CHANGED THE WAY DUPLICATE   * 01860000
018700*                                   ERRORED INVOICES ARE        * 01870000
018800*                                   HANDLED. THEY NEEDED TO BE  * 01880000
018900*                                   WRITTEN TO EITHER THE GDF   * 01890000
019000*                                   FILE OR EMI FILE DEPENDING  * 01900000
019100*                                   ON CREATION TYPE.           * 01910000
019200* 960613 TR#159427 JMILLER05/31/96  IN PARA A500 ADDED CONDITION* 01920000
019300*                                   TO BE SURE WS-TOT-REC-CT IS * 01930000
019400*                                   > 0 WHEN A TRAILER IS BEING * 01940000
019500*                                   CREATED. THIS WILL ENSURE   * 01950000
019600*                                   THAT A TRAILER WILL NOT BE  * 01960000
019700*                                   CREATED WHEN ALL INVOICES   * 01970000
019800*                                   GUIDE. ALSO, MOVED ZEROES   * 01980000
019900*                                   TO WS-TOT-REC-CT AND        * 01990000
020000*                                   WS-TOT-REV WHEN CREATE-EMI  * 02000000
020100*                                   FILE IN PARA 2600, TO       * 02010000
020200*                                   CORRECT 2 TRAILERS FROM     * 02020000
020300*                                   BEING WRITTEN TWO           * 02030000
020400*                                   TRANSMISSIONS ARE BEING     * 02040000
020500*                                   PROCESSED.                  * 02050000
020600* 961114 951221-71 JMILLER 08/16/96 ADDED EMI FILE TO PARAGRAPH * 02060000
020700*                                   2320-INTERNAL-CONTROL-CHECK.* 02070000
020800*                                   ALSO MOF 2300- TO PERFORM   * 02080000
020900*                                   2320-INTERNAL-CONTROL-CHECK * 02090000
021000*                                   WHETHER GUIDING IS REQUIRED * 02100000
021100*                                   OR NOT.                     * 02110000
021200* 970515 190313    JMILLER 03/18/97 ADDED DISTRIBUTED VIEW      * 02120000
021300*                                   XIRG064V. THIS VIEW IS THE  * 02130000
021400*                                   SAME AS XIRG047V.  IF A ROW * 02140000
021500*                                   IS NOT RETURNED FROM XIRG047* 02150000
021600*                                   THEN XIRG064V WILL BE USED  * 02160000
021700*                                   TO OBTAIN INFORMATION FROM  * 02170000
021800*                                   XZ4AUA2T.                   * 02180000
021900* 970515 TR#195572 JMILLER 04/18/97 ADDED - MOVE SPLR-LOCN-ID OF* 02190000
022000*                                   XIRG047Y TO WS-SPLR-LOCN-ID * 02200000
022100*                                   IN PARAGRAPH 2670-.        *  02210000
022200* 971211 960923-70  MILLER 11/06/97 POPULATED POSITION 209      * 02220000
022300*                                   ON E202207 AND E202208 WITH * 02230000
022400*                                   THE VALUE OF '1'.           * 02240000
022500* 981008 980310-70 JMILLER 07/28/98 RETURN CODE 50 AND BUNDLE   * 02250000
022600*        970929-73                  BILL INVOICE, CK 2 NEW ASSOC* 02260000
022700*                                   CODES WHEN RETURNING FROM   * 02270000
022800*                                   XIRV1010.                   * 02280000
022900* 990617 PMR(UNK)  DBLAIR 06/01/99  ADDED LOGIC TO PLACE LD     * 02290000
023000*                                   UNGUIDABLES ON THE ERROR    * 02300000
023100*                                   RESPOSITOY                    02310000
023200*990819  980211-70 SEARLY 05/04/99  RETURN CODE 35 MODIFICATION * 02320000
023300*                                   ADD CALL TO XIRZ7000 FOR    * 02330000
023400*                                   TRAIT.  IF TRAIT POST EDIT  * 02340000
023500*                                   RESTRICTED ACCT CHECK THEN  * 02350000
023600*                                   CALL NEW MODULE XIRG2810    * 02360000
023700*                                                               * 02370000
023800* R991021          SXJONE4  07/06/99 RIB 4P - ADDED APPLCN-BLG- * 02380000
023900*                                    GR-ID WHICH WILL DETERMINE * 02390000
024000*                                    IF CUSTOMER WILL BE BILLED * 02400000
024100*                                    BY LEGACY OR 4TH PLATFORM. * 02410000
024200* R000803          JPOLAN   04/12/00 RIB 4P - CHANGES TO WRITE  * 02420000
024300*                                    TO A NEW DATABASE XIRG083Y * 02430000
024400*                                                               * 02440000
024500* R010315 C000919-07 WXDJUNA 01/25/01 RIB STABILIZATION, CHANGE * 02450000
024600*                                    XIRG25S0 WORKS, IT WILL NOW* 02460000
024700*                                    LOOK AT APPLICATION        * 02470000
024800*                                    LOCATION TO FIND LAST RUN. * 02480000
024900*                                                               * 02490000
025000* R011213  X010627-62 YZHAO 09/12/01 RECOMPILE FOR OS390 & VM   * 02500000
025100*                                    COMPILER                   * 02510000
025200*                                                               * 02520000
025300* R051006  B0504PR840 SXKUM25 08/15/05 RECOMPILE FOR E015121M   * 02530000
025400*                                      COPYBOOK CHANGE          * 02540000
025500*                                                               * 02550000
025600* R040604             PXREDD4 01/11/06 RECOMPILE FOR E015121M   * 02560000
025700*                                      COPYBOOK CHANGE          * 02570000
025800*                                                               * 02580000
025900* R061207             PXREDD4 10/06/06 RECOMPILE FOR E015121M   * 02590000
026000*                                      COPYBOOK CHANGE          * 02600000
026100*                                                               * 02610000
026200* R071108             SPANDIA 08/29/07 RECOMPILE FOR E015121M   * 02620000
026300* B0611BI088                           COPYBOOK CHANGE          * 02630000
026400*                                                               * 02640000
026500* EMER B4583822     MXHUSSA 07/11/08  CHANGED CODE TO CALL      * 02650000
026600* NEO#  17320              (MM/DD/YY) XIRZ7200, XIRDA007 PGMS   * 02660000
026700*                                     TO DO A REMOTE ACCESS ON  * 02670000
026800*                                     XIRG064Y.                 * 02680000
026900*                                                               * 02690000
027000* R080717            SBANERJ 07/17/08 RECOMPILE FOR CHANGES     * 02700000
027100* NEO#008159                (MM/DD/YY)IN XIRZ5057.              * 02710000
027200*                                                               * 02720000
027300* R080925    MXHUSSA     09/25/08      RECOMPILE THE CODE FOR   * 02730000
027400* NEO 0009407          (MM/DD/YY)      E015121M COPYBOOK CHANGE * 02740000
027500* RCBS:B4736102                                                 * 02750000
027600* VERIZON WIRELESS                                              * 02760000
027700*                                                               * 02770000
027800* R080925            SBANERJ 09/25/08  CHAGE THE CODE TO CALL   * 02780000
027900* NEO 0009407                          XIRZ5058 MODULE TO       * 02790000
028000* RCBS:B4736102                        TO CHECK UNIVERSITY      * 02800000
028100* VERIZON WIRELESS                     BLOCK.ERROR CODE - 1097  * 02810000
028200*                                      CHECK PREVIOUS BALANCE   * 02820000
028300*                                      ERROR CODE - 0070        * 02830000
028400*                                      FOR VERIZON INVOICE.     * 02840000
028500*                                      ADD COPYBOOK E015127.    * 02850000
028600*                                                               * 02860000
028700* E090124            SBANERJ 01/24/09  CHAGE THE CODE NOT TO    * 02870000
028800* NEO 0010868                          ERROR OUT RESOLD ACCOUNT * 02880000
028900* RCBS:B4779202                                                 * 02890000
029000* VERIZON BOBO                                                  * 02900000
029100*                                                               * 02910000
029200* R090416            SXSUB13 03/31/09  ADDED CODE TO HANDLE 8002* 02920000
029300*                                     ,8003,0001 ASSOCIATION    * 02930000
029400* RCBS:B4799021/CRIS10MO               CODES RETURNED FROM V1010* 02940000
029500* VERIZON BOBO                        IN 2631-ATTEMPT-TO-GUIDE  * 02950000
029600*                                     PARA.                     * 02960000
029700* R090529  MIPS     RXSUBR5 04/24/09 FOR MIPS CHANGES,CODE WAS  * 02970000
029800* EMER-NEO # 12495                   MODIFIED TO PASS PGM-ID TO * 02980000
029900*                                    XIRC7000 VIA C7000LK1.     * 02990000
030000*                                                               * 03000000
030100* R100318     UCHANDR  03/18/10  RECOMPILE FOR XIRG2810         * 03010000
030200* HD# 4340873                                                   * 03020000
030300* RCBS CRIS10M0                                                 * 03030000
030400*                                                               * 03040000
030500* R110804     PKCHAND  06/20/11  CHANGES WITH MERGER REBRANDING * 03050000
030600* NEO 0024079                    - IT APPS P2                   * 03060000
030700* RCBS B5272134                                                 * 03070000
030800*                                                               * 03080000
030900* R110915  RCBS CD  UCHANDR 11/09/15  CHANGES TO MOVE THE       * 03090000
031000*    NEO#  0024546         (YY/MM/DD) APPLCN-BLG-GR-ID TO       * 03100000
031100*                                     C7000LK1 LINKAGE.         * 03110000
031200*                                                               * 03120000
031300* R111208    UCHANDR     12/08/11     CHANGES TO MOVE           * 03130000
031400* NEO 0025220                         APPLCN-BLG-GR-ID FROM     * 03140000
031500* RCBS B5339801                       C1000LK1 TO C2000LK1      * 03150000
031600*                                                               * 03160000
031700* R121115 B5414521   DCOWAN  09/20/12 RECOMPILED FOR Z72000LK1  * 03170000
031800* NEO #   0026192                     CHANGE TO COLLN-ID        * 03180000
031900* WBS # I.954145.E.59                                           * 03190000
032000*                                                               * 03200000
032100* R130815            UCHANDR 01/02/13 CHANGES TO SKIP REVISED   * 03210000
032200* NEO #                               FINAL PROCESSING FOR      * 03220000
032300* WBS # I.001134.E10                  DTV (0572 AND 9930)       * 03230000
032400* R131114    UCHANDR     13/11/14     RECOMPILED FOR E015121M   * 03240000
032500* NEO # 28368                         COPYBOOK CHANGES FOR      * 03250000
032600*                                     REDEFINING                * 03260000
032700*                                     SUM21-BLG-INVNTRY-NO AS   * 03270000
032800*                                     QBSI-SBSCRBR-SPAN AND TO  * 03280000
032900*                                     INCLUDE SPAN IND          * 03290000
033000*                                                               * 03300000
033100* R140213            UCHANDR 14/02/13 CHANGES TO PROCESS        * 03310000
033200* NEO # 29898                         REVISED FINAL FILE FOR    * 03320000
033300* WBS # I.002619.C27                  ICE (9998).               * 03330000
033400*                                                               * 03340000
033500* R140515            AKMOHA2 14/05/15 CHANGES TO CALL NEW MODULE* 03350000
033600* NEO # 0029762                       XIRG2820 FOR ENSEMBLE BILL* 03360000
033700* WBS # I.002930.C.39                 CYCLE ALIENMENT PROCESS.  * 03370000
033800*                                     AND MOVE APPLCN-BLG-GR-ID * 03380000
033900*                                     TO V1010LK1 COPY IN       * 03390000
034000*                                     2631-ATTEMPT-TO-GUIDE PARA* 03400000
034100*                                     AND 263W-ATTEMPT-TO-GUIDE * 03410000
034200*                                     PARA                      * 03420000
034210*                                                               * 03421000
034220* R140605    PCLINGA     05/28/14     RECOMPILED DUE TO THE     * 03422000
034230*                                     CHANGES IN COPYBOOKS      * 03423000
034240*                                     E202207M & E202208M       * 03424000
034250*                                                               * 03425000
034260* PR0002414  UCHANDR     15/05/14     RECOMPILED FOR E015121M   * 03426000
034270* CR# 5327                            AND E015127M COPYBOOK     * 03427000
034280*                                     CHANGES FOR REDEFINING    * 03428000
034290*                                     SUM21-IX-CARR-RTRN-CD-3 TO* 03429000
034291*                                     SUM21-ICE-ENA-NULL-INV    * 03429100
034292*                                                               * 03429200
034293* R150820    UCHANDR     08/20/15      R150820 PR0003863 -      * 03429300
034294*                       (MM/DD/YY)     COBOL V5.1               * 03429400
034295*                                                               * 03429500
034296* R170209    UCHANDR   07/02/17  RECOMPILES FOR E015121M CPYBOOK* 03429600
034297* PR0007390                      CHANGES TO ADD                 * 03429700
034298*                                SUM21-VZW-MIXED-BILL-INDR      * 03429800
034299*                                                               * 03429900
034300* R170209    AKMOHA2   07/02/17  CHANGES TO IDENTIFY MIXED ACCO-* 03430000
034301* PR0007390                      UNTS AND SWITCH APPCL-BLG-GRP- * 03430100
034302*                                ID FROM LEGACY TO MIXED BEFORE * 03430200
034303*                                XIRV1010 CALL.                 * 03430300
034304*                                                               * 03430400
034305* DUEDATE1   UCHANDR   05/08/18  CHANGES TO PREVENT THE PROGRAM * 03430500
034306* PR0007390                      FROM ABENDING WHEN THE NEXT    * 03430600
034307*                                BILL DAY IS FEB 29TH FOR A NON * 03430700
034308*                                LEAP YEAR.                     * 03430800
034309*                                                               * 03430900
034310***************************************************************** 03431000
034400     EJECT                                                        03440000
034500***************************************************************** 03450000
034600*           E N V I R O N M E N T   D I V I S I O N             * 03460000
034700***************************************************************** 03470000
034800*                                                                 03480000
034900 ENVIRONMENT DIVISION.                                            03490000
035000 CONFIGURATION SECTION.                                           03500000
035100 SOURCE-COMPUTER. IBM-3090.                                       03510000
035200 OBJECT-COMPUTER. IBM-3090.                                       03520000
035300 INPUT-OUTPUT SECTION.                                            03530000
035400 FILE-CONTROL.                                                    03540000
035500                                                                  03550000
035600     SELECT FD-G280001O                                           03560000
035700            ASSIGN TO G280001O                                    03570000
035800            ORGANIZATION IS SEQUENTIAL                            03580000
035900            ACCESS MODE IS SEQUENTIAL.                            03590000
036000                                                                  03600000
036100     SELECT FD-G280002O                                           03610000
036200            ASSIGN TO G280002O                                    03620000
036300            ORGANIZATION IS SEQUENTIAL                            03630000
036400            ACCESS MODE IS SEQUENTIAL.                            03640000
036500                                                                  03650000
036600     SELECT FD-G280003O                                           03660000
036700            ASSIGN TO G280003O                                    03670000
036800            ORGANIZATION IS SEQUENTIAL                            03680000
036900            ACCESS MODE IS SEQUENTIAL.                            03690000
037000                                                                  03700000
037100***************************************************************** 03710000
037200* D A T A    D I V I S I O N                                    * 03720000
037300***************************************************************** 03730000
037400*                                                                 03740000
037500 DATA DIVISION.                                                   03750000
037600 FILE SECTION.                                                    03760000
037700                                                                  03770000
037800 FD  FD-G280001O                                                  03780000
037900     BLOCK CONTAINS 0 RECORDS                                     03790000
038000     RECORDING MODE IS V                                          03800000
038100     LABEL RECORDS ARE STANDARD                                   03810000
038200     DATA RECORD IS G280001O-OUT.                                 03820000
038300                                                                  03830000
038400 01  G280001O-OUT                PIC X(220).                      03840000
038500                                                                  03850000
038600                                                                  03860000
038700 FD  FD-G280002O                                                  03870000
038800     BLOCK CONTAINS 0 RECORDS                                     03880000
038900     RECORDING MODE IS V                                          03890000
039000     LABEL RECORDS ARE STANDARD                                   03900000
039100     DATA RECORD IS G280002O-OUT.                                 03910000
039200                                                                  03920000
039300 01  G280002O-OUT                PIC X(2044).                     03930000
039400                                                                  03940000
039500                                                                  03950000
039600 FD  FD-G280003O                                                  03960000
039700     BLOCK CONTAINS 0 RECORDS                                     03970000
039800     RECORDING MODE IS F                                          03980000
039900     LABEL RECORDS ARE STANDARD                                   03990000
040000     DATA RECORD IS G280003O-OUT.                                 04000000
040100                                                                  04010000
040200 01  G280003O-OUT                PIC X(220).                      04020000
040300                                                                  04030000
040400     EJECT                                                        04040000
040500***************************************************************** 04050000
040600* W O R K I N G - S T O R A G E    S E C T I O N                * 04060000
040700***************************************************************** 04070000
040800*                                                                 04080000
040900 WORKING-STORAGE SECTION.                                         04090000
041000                                                                  04100000
041100 COPY NDVRWKST.                                                   04110000
041200                                                                  04120000
041300***************************************************************** 04130000
041400*                                                               * 04140000
041500*   XIRG2800 MODULE SPECIFIC WORKING STORAGE                    * 04150000
041600*                                                               * 04160000
041700***************************************************************** 04170000
041800 01  XIRG2800-WORKING-STORAGE.                                    04180000
041900******************************************************************04190000
042000*    P R O G R A M  L I T E R A L S                              *04200000
042100******************************************************************04210000
042200     05  XIRG2800-LITERALS.                                       04220000
042300         10  FILLER                        PIC X(14) VALUE        04230000
042400             '******MODULE '.                                     04240000
042500         10  WS-PROGRAM-NAME-LIT           PIC X(08)              04250000
042501                                           VALUE 'XIRG2800'.      04250100
042510         10  DATETIME                      PIC X(08)              04251000
042600                                           VALUE 'DATETIME'.      04260000
042700         10  FILLER                        PIC X(18) VALUE        04270000
042800             'STARTS HERE!******'.                                04280000
042900******************************************************************04290000
043000         10  WS-LT-1                      PIC 9(1)  VALUE 1.      04300000
043100         10  WS-LT-7                      PIC 9(1)  VALUE 7.      04310000
043200         10  LT-999                       PIC X(03) VALUE '999'.  04320000
043300         10  WS-MAX-TBLX                  PIC S9(4) VALUE +0100.  04330000
043400         10  WS-SEQ-NO-100                PIC S9(4) VALUE +0100.  04340000
043500         10  WS-SEQ-NO-1                  PIC S9(4) VALUE +0001.  04350000
043600         10  WS-EIGHT                     PIC 9(1) VALUE 8.       04360000
043700         10  WS-RCD-015121-LIT            PIC 9(6)  VALUE         04370000
043800             015121.                                              04380000
043900         10  WS-RCD-015127-LIT            PIC X(6)  VALUE         04390000
044000             '015127'.                                            04400000
044100         10  WS-RCD-202207-LIT            PIC 9(6)  VALUE         04410000
044200             202207.                                              04420000
044300         10  WS-RCD-202208-LIT            PIC 9(6)  VALUE         04430000
044400             202208.                                              04440000
044500         10  WS-GUID-CD-LIT               PIC X(1)  VALUE         04450000
044600             'G'.                                                 04460000
044700         10  WS-FINAL-LIT                 PIC X(1)  VALUE         04470000
044800             'F'.                                                 04480000
044900         10  WS-GDF-FUNCTION              PIC X(8)  VALUE         04490000
045000             'GDF     '.                                          04500000
045100         10  WS-EMI-FUNCTION              PIC X(8)  VALUE         04510000
045200             'EMI     '.                                          04520000
045300         10  WS-UNGUIDES-LIT              PIC X(8)  VALUE         04530000
045400             'UNGUIDES'.                                          04540000
045500         10  WS-G280001O-LIT              PIC X(8)  VALUE         04550000
045600             'G280001O'.                                          04560000
045700         10  WS-G280002O-LIT              PIC X(8)  VALUE         04570000
045800             'G280002O'.                                          04580000
045900         10  WS-G280003O-LIT               PIC X(8)  VALUE        04590000
046000             'G280003O'.                                          04600000
046100         10  WS-PERFORM-LIT                PIC X(7)  VALUE        04610000
046200             'PERFORM'.                                           04620000
046300         10  WS-INVOICE-LIT                PIC X(10) VALUE        04630000
046400             'INVOICE   '.                                        04640000
046500         10  WS-BT-LIT                     PIC X(2) VALUE         04650000
046600             'BT'.                                                04660000
046700         10  WS-N-LIT                      PIC X(1) VALUE         04670000
046800             'N'.                                                 04680000
046900         10  WS-0-LIT                      PIC X(1) VALUE         04690000
047000             '0'.                                                 04700000
047010         10  WS-01-LIT                     PIC X(02) VALUE        04701000
047020             '01'.                                                04702000
047021         10  WS-02-LIT                     PIC X(02) VALUE        04702100
047022             '02'.                                                04702200
047023         10  WS-03-LIT                     PIC X(02) VALUE        04702300
047024             '03'.                                                04702400
047030         10  WS-29-LIT                     PIC X(02) VALUE        04703000
047040             '29'.                                                04704000
047100         10  WS-BPL-LIT                    PIC X(3) VALUE         04710000
047200             'BPL'.                                               04720000
047300         10  WS-8003-LIT                   PIC 9(4)  VALUE        04730000
047400             8003.                                                04740000
047500         10  WS-8006-LIT                   PIC 9(4)  VALUE        04750000
047600             8006.                                                04760000
047700         10  WS-8007-LIT                   PIC 9(4)  VALUE        04770000
047800             8007.                                                04780000
047900         10  WS-8008-LIT                   PIC 9(4)  VALUE        04790000
048000             8008.                                                04800000
048100         10  WS-8009-LIT                   PIC 9(4)  VALUE        04810000
048200             8009.                                                04820000
048300         10  WS-DEFAULT-TMSTMP             PIC X(26) VALUE        04830000
048400             '1900-01-01-00.00.00.000000'.                        04840000
048500         10  WS-DEFAULT-DAT                PIC X(10) VALUE        04850000
048600             '1900-01-01'.                                        04860000
048700         10  WS-RC35-TRAIT-ARG             PIC X(20) VALUE        04870000
048800             'PERF-RC35-PROCESS'.                                 04880000
048900         10  WS-UNVRSTY-BLK-TRAIT-ARG      PIC X(20) VALUE        04890000
049000             'PERF-UNVRSTY-BLK'.                                  04900000
049100         10  WS-RESOLD-CHK-TRAIT-ARG      PIC X(20) VALUE         04910000
049200             'PERF-RESOLD-CHK'.                                   04920000
049300         10  WS-UNGUID-CHK-TRAIT-ARG      PIC X(20) VALUE         04930000
049400             'PERF-UNGUIDE-CHK'.                                  04940000
049500         10  WS-PREVIOUS-BALANCE-ARG       PIC X(20) VALUE        04950000
049600             'PREVIOUS-BALANCE-CHK'.                              04960000
049700         10  WS-PERF-RVSD-FNL-ARG          PIC X(20) VALUE        04970000
049800             'PERF-RVSD-FNL-CHK'.                                 04980000
049900*AKMOHA2 START                                                    04990000
050000         10  WS-BIL-CYC-ALGNMNT-TRAIT-ARG  PIC X(20) VALUE        05000000
050100             'PERF-BIL-CYC-ALGNMNT'.                              05010000
050200*AKMOHA2 STOP                                                     05020000
050300         10  WS-TRAIT-SPLR-LEN             PIC X(20) VALUE        05030000
050400                                       'WS-TRAIT-SPLR-LEN'.       05040000
050500         10  WS-RETURNED-TRAIT             PIC X(08) VALUE SPACES.05050000
050600              88 WS-USE-3DIGIT-SPLR-TRAIT   VALUE 'SPLR-3'.       05060000
050700              88 WS-USE-4DIGIT-SPLR-TRAIT   VALUE 'SPLR-4'.       05070000
050800         10  WS-LEGACY                     PIC X(12)              05080000
050900                                           VALUE 'LEGACY'.        05090000
050910         10  WS-MIXED                      PIC X(12)              05091000
050920                                           VALUE 'MIXED'.         05092000
051000         10  WS-ICE                        PIC X(12)              05100000
051100                                           VALUE 'ICE'.           05110000
051110         10  WS-CTX                        PIC X(03) VALUE 'CTX'. 05111000
051200         10  DFLT-SPLR-PROD-STAT-CD        PIC X(01) VALUE 'R'.   05120000
051300         10  DFLT-PROD-DISC-DAT            PIC X(10)              05130000
051400                                            VALUE '9999-12-31'.   05140000
051500******************************************************************05150000
051600*    V I E W S   U S E D                                         *05160000
051700******************************************************************05170000
051800         10  WS-XIRC014Y-VIEW              PIC X(8)  VALUE        05180000
051900             'XIRC014Y'.                                          05190000
052000         10  WS-XIRG022Y-VIEW              PIC X(8)  VALUE        05200000
052100             'XIRG022Y'.                                          05210000
052200         10  WS-XIRG025Y-VIEW              PIC X(8)  VALUE        05220000
052300             'XIRG025Y'.                                          05230000
052400         10  WS-XIRG026Y-VIEW              PIC X(8)  VALUE        05240000
052500             'XIRG026Y'.                                          05250000
052600         10  WS-XIRG027Y-VIEW              PIC X(8)  VALUE        05260000
052700             'XIRG027Y'.                                          05270000
052800         10  WS-XIRG028Y-VIEW              PIC X(8)  VALUE        05280000
052900             'XIRG028Y'.                                          05290000
053000         10  WS-XIRG029Y-VIEW              PIC X(8)  VALUE        05300000
053100             'XIRG029Y'.                                          05310000
053200         10  WS-XIRG041Y-VIEW              PIC X(8)  VALUE        05320000
053300             'XIRG041Y'.                                          05330000
053400         10  WS-XIRG042Y-VIEW              PIC X(8)  VALUE        05340000
053500             'XIRG042Y'.                                          05350000
053600         10  WS-XIRG044Y-VIEW              PIC X(8)  VALUE        05360000
053700             'XIRG044Y'.                                          05370000
053800         10  WS-XIRG045Y-VIEW              PIC X(8)  VALUE        05380000
053900             'XIRG045Y'.                                          05390000
054000         10  WS-XIRG046Y-VIEW              PIC X(8)  VALUE        05400000
054100             'XIRG046Y'.                                          05410000
054200         10  WS-XIRG047Y-VIEW              PIC X(8)  VALUE        05420000
054300             'XIRG047Y'.                                          05430000
054400         10  WS-XIRG057Y-VIEW              PIC X(8)  VALUE        05440000
054500             'XIRG057Y'.                                          05450000
054600         10  WS-XIRG064Y-VIEW              PIC X(8)  VALUE        05460000
054700             'XIRG064Y'.                                          05470000
054800         10  WS-XIRG083Y-VIEW              PIC X(8)  VALUE        05480000
054900             'XIRG083Y'.                                          05490000
055000******************************************************************05500000
055100*    C A L L E D  M O D U L E  L I T E R A L S                   *05510000
055200******************************************************************05520000
055300         10  PGM-XIRC1000                  PIC X(8) VALUE         05530000
055400             'XIRC1000'.                                          05540000
055500         10  PGM-XIRC2000                  PIC X(8) VALUE         05550000
055600             'XIRC2000'.                                          05560000
055700         10  PGM-XIRC4000                  PIC X(8) VALUE         05570000
055800             'XIRC4000'.                                          05580000
055900         10  PGM-XIRC5000                  PIC X(8) VALUE         05590000
056000             'XIRC5000'.                                          05600000
056100         10  PGM-XIRC7000                  PIC X(8) VALUE         05610000
056200             'XIRC7000'.                                          05620000
056300         10  PGM-XIRE1000                  PIC X(8) VALUE         05630000
056400             'XIRE1000'.                                          05640000
056500         10  PGM-XIRV1010                  PIC X(8) VALUE         05650000
056600             'XIRV1010'.                                          05660000
056700         10  PGM-XIRZ1000                  PIC X(8) VALUE         05670000
056800             'XIRZ1000'.                                          05680000
056900         10  PGM-XIRZ1010                  PIC X(8) VALUE         05690000
057000             'XIRZ1010'.                                          05700000
057100         10  PGM-XIRZ3000                  PIC X(8) VALUE         05710000
057200             'XIRZ3000'.                                          05720000
057300         10  PGM-XIRZ4000                  PIC X(8) VALUE         05730000
057400             'XIRZ4000'.                                          05740000
057500         10  PGM-XIRG2810                  PIC X(8) VALUE         05750000
057600             'XIRG2810'.                                          05760000
057700         10  PGM-XIRZ5058                  PIC X(8) VALUE         05770000
057800             'XIRZ5058'.                                          05780000
057900         10  PGM-XIRZ7000                  PIC X(8) VALUE         05790000
058000             'XIRZ7000'.                                          05800000
058100         10  PGM-XIRZ9000                  PIC X(8) VALUE         05810000
058200             'XIRZ9000'.                                          05820000
058300         10  PGM-XIRDA007                  PIC X(8) VALUE         05830000
058400             'XIRDA007'.                                          05840000
058500         10  PGM-XIRZ7200                  PIC X(8) VALUE         05850000
058600             'XIRZ7200'.                                          05860000
058700                                                                  05870000
058800     EJECT                                                        05880000
058900***************************************************************** 05890000
059000*          PARAGRAPH NUMBERS                                    * 05900000
059100***************************************************************** 05910000
059200         10  WS-1300             PIC X(4) VALUE '1300'.           05920000
059300         10  WS-1310             PIC X(4) VALUE '1310'.           05930000
059400         10  WS-1320             PIC X(4) VALUE '1320'.           05940000
059500         10  WS-1340             PIC X(4) VALUE '1340'.           05950000
059600         10  WS-1345             PIC X(4) VALUE '1345'.           05960000
059700         10  WS-1400             PIC X(4) VALUE '1400'.           05970000
059800         10  WS-1500             PIC X(4) VALUE '1500'.           05980000
059900         10  WS-1510             PIC X(4) VALUE '1510'.           05990000
060000         10  WS-1520             PIC X(4) VALUE '1520'.           06000000
060100         10  WS-1530             PIC X(4) VALUE '1530'.           06010000
060200         10  WS-2100             PIC X(4) VALUE '2100'.           06020000
060300         10  WS-2210             PIC X(4) VALUE '2210'.           06030000
060400         10  WS-2211             PIC X(4) VALUE '2211'.           06040000
060500         10  WS-2220             PIC X(4) VALUE '2220'.           06050000
060600         10  WS-2221             PIC X(4) VALUE '2221'.           06060000
060700         10  WS-2230             PIC X(4) VALUE '2230'.           06070000
060800         10  WS-2310             PIC X(4) VALUE '2310'.           06080000
060900         10  WS-2311             PIC X(4) VALUE '2311'.           06090000
061000         10  WS-2320             PIC X(4) VALUE '2320'.           06100000
061100         10  WS-2400             PIC X(4) VALUE '2400'.           06110000
061200         10  WS-2410             PIC X(4) VALUE '2410'.           06120000
061300         10  WS-2500             PIC X(4) VALUE '2500'.           06130000
061400         10  WS-2510             PIC X(4) VALUE '2510'.           06140000
061500         10  WS-2610             PIC X(4) VALUE '2610'.           06150000
061600         10  WS-2611             PIC X(4) VALUE '2611'.           06160000
061700         10  WS-2620             PIC X(4) VALUE '2620'.           06170000
061800         10  WS-2621             PIC X(4) VALUE '2621'.           06180000
061900         10  WS-2623             PIC X(4) VALUE '2623'.           06190000
062000         10  WS-2631             PIC X(4) VALUE '2631'.           06200000
062100         10  WS-2632             PIC X(4) VALUE '2632'.           06210000
062200         10  WS-2633             PIC X(4) VALUE '2633'.           06220000
062300         10  WS-2634             PIC X(4) VALUE '2634'.           06230000
062400         10  WS-2635             PIC X(4) VALUE '2635'.           06240000
062500         10  WS-2636             PIC X(4) VALUE '2636'.           06250000
062600         10  WS-2637             PIC X(4) VALUE '2637'.           06260000
062700         10  WS-263A             PIC X(4) VALUE '263A'.           06270000
062800         10  WS-263B             PIC X(4) VALUE '263B'.           06280000
062900         10  WS-263E             PIC X(4) VALUE '263E'.           06290000
063000         10  WS-263F             PIC X(4) VALUE '263F'.           06300000
063100         10  WS-263G             PIC X(4) VALUE '263G'.           06310000
063200         10  WS-263H             PIC X(4) VALUE '263H'.           06320000
063300         10  WS-263I             PIC X(4) VALUE '263I'.           06330000
063400         10  WS-263M             PIC X(4) VALUE '263M'.           06340000
063500*AKMOHA2 START                                                    06350000
063600         10  WS-263W             PIC X(4) VALUE '263W'.           06360000
063700         10  WS-263X             PIC X(4) VALUE '263X'.           06370000
063800         10  WS-263Y             PIC X(4) VALUE '263Y'.           06380000
063900         10  WS-263Z             PIC X(4) VALUE '263Z'.           06390000
064000*AKMOHA2 STOP                                                     06400000
064100         10  WS-26AA             PIC X(4) VALUE '26AA'.           06410000
064200         10  WS-2640             PIC X(4) VALUE '2640'.           06420000
064300         10  WS-2650             PIC X(4) VALUE '2650'.           06430000
064400         10  WS-2651             PIC X(4) VALUE '2651'.           06440000
064500         10  WS-2660             PIC X(4) VALUE '2660'.           06450000
064600         10  WS-2661             PIC X(4) VALUE '2661'.           06460000
064700         10  WS-2685             PIC X(4) VALUE '2685'.           06470000
064800         10  WS-2690             PIC X(4) VALUE '2690'.           06480000
064900         10  WS-2691             PIC X(4) VALUE '2691'.           06490000
065000         10  WS-2700             PIC X(4) VALUE '2700'.           06500000
065100         10  WS-2800             PIC X(4) VALUE '2800'.           06510000
065200         10  WS-3000             PIC X(4) VALUE '3000'.           06520000
065300         10  WS-A000             PIC X(4) VALUE 'A000'.           06530000
065400         10  WS-A200             PIC X(4) VALUE 'A200'.           06540000
065500         10  WS-A500             PIC X(4) VALUE 'A500'.           06550000
065600         10  WS-A600             PIC X(4) VALUE 'A600'.           06560000
065700         10  WS-B000             PIC X(4) VALUE 'B000'.           06570000
065800         10  WS-B010             PIC X(4) VALUE 'B010'.           06580000
065900         10  WS-B100             PIC X(4) VALUE 'B100'.           06590000
066000         10  WS-B110             PIC X(4) VALUE 'B110'.           06600000
066100         10  WS-B200             PIC X(4) VALUE 'B200'.           06610000
066200         10  WS-B210             PIC X(4) VALUE 'B210'.           06620000
066300         10  WS-B300             PIC X(4) VALUE 'B300'.           06630000
066400         10  WS-B400             PIC X(4) VALUE 'B400'.           06640000
066500         10  WS-B410             PIC X(4) VALUE 'B410'.           06650000
066600         10  WS-B500             PIC X(4) VALUE 'B500'.           06660000
066700         10  WS-B510             PIC X(4) VALUE 'B510'.           06670000
066800         10  WS-B600             PIC X(4) VALUE 'B600'.           06680000
066900         10  WS-B610             PIC X(4) VALUE 'B610'.           06690000
067000         10  WS-B700             PIC X(4) VALUE 'B700'.           06700000
067100         10  WS-B710             PIC X(4) VALUE 'B710'.           06710000
067200         10  WS-B800             PIC X(4) VALUE 'B800'.           06720000
067300         10  WS-B810             PIC X(4) VALUE 'B810'.           06730000
067400         10  WS-B820             PIC X(4) VALUE 'B820'.           06740000
067500         10  WS-B821             PIC X(4) VALUE 'B821'.           06750000
067600         10  WS-B830             PIC X(4) VALUE 'B830'.           06760000
067700         10  WS-B831             PIC X(4) VALUE 'B831'.           06770000
067800         10  WS-B840             PIC X(4) VALUE 'B840'.           06780000
067900         10  WS-B841             PIC X(4) VALUE 'B841'.           06790000
068000         10  WS-B900             PIC X(4) VALUE 'B900'.           06800000
068100         10  WS-B910             PIC X(4) VALUE 'B910'.           06810000
068200         10  WS-B920             PIC X(4) VALUE 'B920'.           06820000
068300         10  WS-B921             PIC X(4) VALUE 'B921'.           06830000
068400         10  WS-B930             PIC X(4) VALUE 'B930'.           06840000
068500         10  WS-B931             PIC X(4) VALUE 'B931'.           06850000
068600         10  WS-D000             PIC X(4) VALUE 'D000'.           06860000
068700         10  WS-D100             PIC X(4) VALUE 'D100'.           06870000
068800         10  WS-D200             PIC X(4) VALUE 'D200'.           06880000
068900         10  WS-D210             PIC X(4) VALUE 'D210'.           06890000
069000         10  WS-D300             PIC X(4) VALUE 'D300'.           06900000
069100         10  WS-D310             PIC X(4) VALUE 'D310'.           06910000
069200         10  WS-D400             PIC X(4) VALUE 'D400'.           06920000
069300         10  WS-D410             PIC X(4) VALUE 'D410'.           06930000
069400         10  WS-D500             PIC X(4) VALUE 'D500'.           06940000
069500         10  WS-D510             PIC X(4) VALUE 'D510'.           06950000
069600         10  WS-D600             PIC X(4) VALUE 'D600'.           06960000
069700         10  WS-D610             PIC X(4) VALUE 'D610'.           06970000
069800                                                                  06980000
069900     EJECT                                                        06990000
070000******************************************************************07000000
070100*    P R O G R A M  S W I T C H E S  &  F L A G S                *07010000
070200******************************************************************07020000
070300     05  XIRG2800-SWITCHES-AND-FLAGS.                             07030000
070400         10  WS-RESOURCE-SWITCH           PIC X(01).              07040000
070500             88  RESOURCE-AVAILABLE        VALUE 'Y'.             07050000
070600             88  RESOURCE-NOT-AVAILABLE    VALUE 'N'.             07060000
070700         10  WS-REVISED-FINAL-SWITCH      PIC X(01).              07070000
070800             88  CREATE-REVISED-FINAL      VALUE 'Y'.             07080000
070900             88  DO-NOT-CREATE-REVISED     VALUE 'N'.             07090000
071000         10  WS-FILE-SWITCH               PIC X(04).              07100000
071100             88  CREATE-EMI-FILE           VALUE 'EMI'.           07110000
071200             88  CREATE-GDF-FILE           VALUE 'GDF'.           07120000
071300             88  CREATE-RECS-FILE          VALUE 'RECS'.          07130000
071400             88  CREATE-NULL-FILE          VALUE 'NULL'.          07140000
071500             88  MCI-NONE                  VALUE 'NONE'.          07150000
071600         10  WS-GUIDING-SWITCH            PIC X(01).              07160000
071700             88  GUIDING-REQUIRED          VALUE 'Y'.             07170000
071800             88  DO-NOT-GUIDE              VALUE 'N'.             07180000
071900         10  WS-XIRG026Y-SWITCH           PIC X(01).              07190000
072000             88  MORE-XIRG026Y-ROWS        VALUE 'Y'.             07200000
072100             88  NO-MORE-XIRG026Y-ROWS     VALUE 'N'.             07210000
072200         10  WS-XIRG026Y-FETCH            PIC X(01).              07220000
072300             88  XIRG026Y-FIRST-FETCH-OFF  VALUE 'Y'.             07230000
072400             88  XIRG026Y-FIRST-FETCH-ON   VALUE 'N'.             07240000
072500         10  WS-XIRG027Y-SWITCH           PIC X(01).              07250000
072600             88  MORE-XIRG027Y-ROWS        VALUE 'Y'.             07260000
072700             88  NO-MORE-XIRG027Y-ROWS     VALUE 'N'.             07270000
072800         10  WS-XIRG041Y-SWITCH           PIC X(01).              07280000
072900             88  MORE-XIRG041Y-ROWS        VALUE 'Y'.             07290000
073000             88  NO-MORE-XIRG041Y-ROWS     VALUE 'N'.             07300000
073100         10  WS-XIRG041Y-SWITCH2          PIC X(01).              07310000
073200             88  MORE-XIRG041Y-ROW-2       VALUE 'Y'.             07320000
073300             88  NO-MORE-XIRG041Y-ROW-2    VALUE 'N'.             07330000
073400         10  WS-XIRG047Y-SWITCH           PIC X(01).              07340000
073500             88  MORE-XIRG047Y-ROWS        VALUE 'Y'.             07350000
073600             88  NO-MORE-XIRG047Y-ROWS     VALUE 'N'.             07360000
073700         10  WS-XIRG064Y-SWITCH           PIC X(01).              07370000
073800             88  MORE-XIRG064Y-ROWS        VALUE 'Y'.             07380000
073900             88  NO-MORE-XIRG064Y-ROWS     VALUE 'N'.             07390000
074000         10  WS-AUA7-ROW-SWITCH           PIC X(01).              07400000
074100             88  AUA7-ROW-FOUND            VALUE 'Y'.             07410000
074200             88  AUA7-ROW-NOT-FOUND        VALUE 'N'.             07420000
074300         10  WS-TABLE-TRANS-SWITCH        PIC X(01).              07430000
074400             88  MORE-TRANSMISSIONS        VALUE 'Y'.             07440000
074500             88  NO-MORE-TRANSMISSIONS     VALUE 'N'.             07450000
074600         10  WS-DUPLICATE-SWITCH          PIC X(01).              07460000
074700             88  DUPLICATE-INVOICE         VALUE 'Y'.             07470000
074800             88  NO-DUPLICATES             VALUE 'N'.             07480000
074900         10  WS-HDR-SWITCH                PIC X(01).              07490000
075000             88  CREATE-HDR                VALUE 'Y'.             07500000
075100             88  DO-NOT-CREATE-HDR         VALUE 'N'.             07510000
075200         10  WS-TRLR-SWITCH               PIC X(01).              07520000
075300             88  CREATE-TRLR               VALUE 'Y'.             07530000
075400             88  DO-NOT-CREATE-TRLR        VALUE 'N'.             07540000
075500         10  WS-G2820-DFLTS-SWITCH        PIC X(01).              07550000
075600             88  USE-G2820-DFLTS           VALUE 'Y'.             07560000
075700             88  DONT-USE-G2820-DFLTS      VALUE 'N'.             07570000
075800                                                                  07580000
075900 COPY IRRWKSWT.                                                   07590000
076000     EJECT                                                        07600000
076100******************************************************************07610000
076200*    A B E N D  C O D E S  A N D  M E S S A G E S                *07620000
076300******************************************************************07630000
076400     05  XIRG2800-ABEND-CODES.                                    07640000
076500         10  WS-3870                       PIC S9(04) COMP        07650000
076600                                           VALUE 3870.            07660000
076700         10  WS-3901                       PIC S9(04) COMP        07670000
076800                                           VALUE 3901.            07680000
076900         10  WS-3903                       PIC S9(04) COMP        07690000
077000                                           VALUE 3903.            07700000
077100         10  WS-3920                       PIC S9(04) COMP        07710000
077200                                           VALUE 3920.            07720000
077300         10  WS-3921                       PIC S9(04) COMP        07730000
077400                                           VALUE 3921.            07740000
077500         10  WS-3922                       PIC S9(04) COMP        07750000
077600                                           VALUE 3922.            07760000
077700         10  WS-3923                       PIC S9(04) COMP        07770000
077800                                           VALUE 3923.            07780000
077900         10  WS-3924                       PIC S9(04) COMP        07790000
078000                                           VALUE 3924.            07800000
078100         10  WS-3925                       PIC S9(04) COMP        07810000
078200                                           VALUE 3925.            07820000
078300         10  WS-3999                       PIC S9(04) COMP        07830000
078400                                           VALUE 3999.            07840000
078500         10  WS-UNIV-BLOCK                 PIC  X(04)             07850000
078600                                           VALUE '1097'.          07860000
078700         10  WS-PREVIOUS-BALANCE           PIC  X(04)             07870000
078800                                           VALUE '0070'.          07880000
078810         10  WS-DATETIME-ERR               PIC  X(04)             07881000
078820                                           VALUE '3845'.          07882000
078900                                                                  07890000
079000 05  XIRG2800-ABEND-MSGS.                                         07900000
079100     10  WS-C1000-BAD-RTN     PIC X(50) VALUE                     07910000
079200             'BAD RETURN CODE FROM XIRC1000.'.                    07920000
079300     10  WS-C2000-BAD-RTN     PIC X(50) VALUE                     07930000
079400             'BAD RETURN CODE FROM XIRC2000.'.                    07940000
079500     10  WS-C4000-BAD-RTN     PIC X(50) VALUE                     07950000
079600             'BAD RETURN CODE FROM XIRC4000.'.                    07960000
079700     10  WS-C5000-BAD-RTN     PIC X(50) VALUE                     07970000
079800             'BAD RETURN CODE FROM XIRC5000.'.                    07980000
079900     10  WS-C7000-BAD-RTN     PIC X(50) VALUE                     07990000
080000             'BAD RETURN CODE FROM XIRC7000.'.                    08000000
080100     10  WS-V1010-BAD-RTN     PIC X(50) VALUE                     08010000
080200             'BAD RETURN CODE FROM XIRV1010.'.                    08020000
080300     10  WS-Z1000-BAD-RTN     PIC X(50) VALUE                     08030000
080400             'BAD RETURN CODE FROM XIRZ1000.'.                    08040000
080500     10  WS-Z1010-BAD-RTN     PIC X(50) VALUE                     08050000
080600             'BAD RETURN CODE FROM XIRZ1010.'.                    08060000
080700     10  WS-Z3000-BAD-RTN     PIC X(50) VALUE                     08070000
080800             'BAD RETURN CODE FROM XIRZ3000.'.                    08080000
080900     10  WS-Z4000-BAD-RTN     PIC X(50) VALUE                     08090000
081000             'BAD RETURN CODE FROM XIRZ4000.'.                    08100000
081100     10  WS-BAD-RTN-Z7000          PIC X(50) VALUE                08110000
081200             'BAD RETURN FROM CALL TO XIRZ7000'.                  08120000
081300     10  WS-G2810-BAD-RTN          PIC X(50) VALUE                08130000
081400             'BAD RETURN FROM CALL TO XIRG2810'.                  08140000
081500*AKMOHA2 START                                                    08150000
081600     10  WS-G2820-BAD-RTN          PIC X(50) VALUE                08160000
081700             'BAD RETURN FROM CALL TO XIRG2820'.                  08170000
081800*AKMOHA2 STOP                                                     08180000
081900     10  WS-RESOURCE-MSG      PIC X(50) VALUE                     08190000
082000        'RESOURCE UNAVAILABLE - MAX. RETRY EXCEEDED'.             08200000
082100     10  WS-DB2-BAD-RTN       PIC X(50) VALUE                     08210000
082200        'BAD RETURN CODE FROM DB2'.                               08220000
082300     10  WS-NO-ENTRY-AUA4     PIC X(50) VALUE                     08230000
082400        'NO ENTRIES ON THE AUA4 TABLE.'.                          08240000
082500     10  WS-XIRG022Y-MSG      PIC X(50) VALUE                     08250000
082600        'XIRG022Y IS A VIEW OF XY4DSC3T.'.                        08260000
082700     10  WS-XIRG025Y-MSG      PIC X(50) VALUE                     08270000
082800        'XIRG025Y IS A VIEW OF XX4DRA3T.'.                        08280000
082900     10  WS-XIRG026Y-MSG      PIC X(50) VALUE                     08290000
083000        'XIRG026Y IS A VIEW OF XZ4AUA4T.'.                        08300000
083100     10  WS-XIRG026Y-MSG2     PIC X(50) VALUE                     08310000
083200        'XZ4AUA4T HAS NO DEFAULT ASSN-COMPLN-TMSTMPS.'.           08320000
083300     10  WS-XIRG027Y-MSG      PIC X(50) VALUE                     08330000
083400        'XIRG027Y IS A VIEW OF XZ8USA1T.'.                        08340000
083500     10  WS-XIRG028Y-MSG      PIC X(50) VALUE                     08350000
083600        'XIRG028Y IS A VIEW OF XZ8USA3T.'.                        08360000
083700     10  WS-XIRG029Y-MSG      PIC X(50) VALUE                     08370000
083800        'XIRG029Y IS A VIEW OF XY4DSC1T.'.                        08380000
083900     10  WS-XIRG041Y-MSG      PIC X(50) VALUE                     08390000
084000        'XIRG041Y IS A VIEW OF XZ8USA2T.'.                        08400000
084100     10  WS-XIRG042Y-MSG      PIC X(50) VALUE                     08410000
084200        'XIRG042Y IS A VIEW OF XY4DSB4T.'.                        08420000
084300     10  WS-XIRG044Y-MSG      PIC X(50) VALUE                     08430000
084400        'XIRG044Y IS A VIEW OF XY4DSR1T.'.                        08440000
084500     10  WS-XIRG045Y-MSG      PIC X(50) VALUE                     08450000
084600        'XIRG045Y IS A VIEW OF XZ4AUA7T.'.                        08460000
084700     10  WS-XIRG046Y-MSG      PIC X(50) VALUE                     08470000
084800        'XIRG046Y IS A VIEW OF XY4DSA2T.'.                        08480000
084900     10  WS-XIRG047Y-MSG      PIC X(50) VALUE                     08490000
085000        'XIRG047Y IS A VIEW OF XZ4AUA1T AND XZ4AUA2T.'.           08500000
085100     10  WS-XIRG057Y-MSG      PIC X(50) VALUE                     08510000
085200        'XIRG057Y IS A JOIN VIEW OF XY4DSA2T AND XY4DSC6T.'.      08520000
085300     10  WS-XIRG064Y-MSG      PIC X(50) VALUE                     08530000
085400        'XIRG064Y IS A VIEW OF XZ4AUA1T AND XZ4AUA2T.'.           08540000
085500     10  WS-XIRG083Y-MSG      PIC X(50) VALUE                     08550000
085600        'XIRG083Y IS A VIEW OF XY4CAA5T.'.                        08560000
085700     10  WS-NO-AUA2-MSG       PIC X(50) VALUE                     08570000
085800        'NO AUA2 ROW FOR TRANSMISSION.'.                          08580000
085900     10  WS-OPEN-CSR-V064-ERRR    PIC X(50) VALUE                 08590000
086000        'UNSUCCESSFUL OPEN OF XIRZ064Y CURSOR'.                   08600000
086100     10  WS-FETCH-CSR-V064-ERRR   PIC X(50) VALUE                 08610000
086200        'UNSUCCESSFUL FETCH OF XIRZ064Y CURSOR'.                  08620000
086300     10  WS-CLOSE-CSR-V064-ERRR   PIC X(50) VALUE                 08630000
086400        'UNSUCCESSFUL CLOSE OF XIRZ064Y CURSOR'.                  08640000
086500     10  WS-DISTRIBUTED-VIEW-MSG  PIC X(50) VALUE                 08650000
086600        'XIRG064Y IS A DISTRIBUTED VIEW.'.                        08660000
086700     10  WS-OPEN-CSR-V047-ERRR    PIC X(50) VALUE                 08670000
086800        'UNSUCCESSFUL OPEN OF XIRZ047Y CURSOR'.                   08680000
086900     10  WS-FETCH-CSR-V047-ERRR   PIC X(50) VALUE                 08690000
087000        'UNSUCCESSFUL FETCH OF XIRZ047Y CURSOR'.                  08700000
087100     10  WS-CLOSE-CSR-V047-ERRR   PIC X(50) VALUE                 08710000
087200        'UNSUCCESSFUL CLOSE OF XIRZ047Y CURSOR'.                  08720000
087300     10  WS-I-O-MSG               PIC X(50) VALUE                 08730000
087400         'ERROR OCCURED IN I/O PARAGRAPH'.                        08740000
087500     10  WS-OPEN-G280001O         PIC X(50) VALUE                 08750000
087600         'ERROR OCCURED OPENING G280001O'.                        08760000
087700     10  WS-OPEN-G280002O         PIC X(50) VALUE                 08770000
087800         'ERROR OCCURED OPENING G280002O'.                        08780000
087900     10  WS-OPEN-G280003O         PIC X(50) VALUE                 08790000
088000         'ERROR OCCURED OPENING G280003O'.                        08800000
088100     10  WS-WRITE-G280001O        PIC X(50) VALUE                 08810000
088200         'ERROR OCCURED WRITING TO G280001O'.                     08820000
088300     10  WS-WRITE-G280002O        PIC X(50) VALUE                 08830000
088400         'ERROR OCCURED WRITING TO G280002O'.                     08840000
088500     10  WS-WRITE-G280003O        PIC X(50) VALUE                 08850000
088600         'ERROR OCCURED WRITING TO G280003O'.                     08860000
088700     10  WS-BAD-RTRN-Z5058LK1     PIC X(50) VALUE                 08870000
088800         'BAD RETURN FROM XIRZ5058 MODULE  '.                     08880000
088900     10  WS-SEARCH-ERRR1.                                         08890000
089000         15  FILLER               PIC X(50) VALUE                 08900000
089100         'SUPPLIER NOT FOUND SEARCHING PREREQ TABLE'.             08910000
089200     10  WS-SEARCH-ERRR2.                                         08920000
089300         15  FILLER               PIC X(10) VALUE                 08930000
089400         'SPLR ID = '.                                            08940000
089500         15  WS-SEARCH-SPLR       PIC X(6).                       08950000
089600     10  WS-E000-MSG              PIC X(50) VALUE                 08960000
089700         'BAD RETURN CODE FROM ERROR TRACKER RTRN-CD = '.         08970000
089800     10  WS-ERRR-MSG.                                             08980000
089900         15  WS-ERRR-MSG-PART1    PIC X(25).                      08990000
090000         15  WS-ERRR-MSG-PART2    PIC X(25).                      09000000
090100     10  WS-USG-MSG.                                              09010000
090200         15  FILLER               PIC X(10) VALUE                 09020000
090300         'USG-ID = '.                                             09030000
090400         15  WS-USG-MSG-USG-ID    PIC X(26).                      09040000
090500     10  WS-TRAN-TS.                                              09050000
090600         15  FILLER               PIC X(24) VALUE                 09060000
090700         'TRANSMISSION TIMESTAMP='.                               09070000
090800         15  WS-TRAN-TS-TTS       PIC X(26).                      09080000
090900     EJECT                                                        09090000
091000******************************************************************09100000
091100*    P R O G R A M  S A V E  A R E A S                           *09110000
091200******************************************************************09120000
091300     05  XIRG2800-SAVE-AREAS.                                     09130000
091400         10 WS-CURR-SPLR.                                         09140000
091500           15 WS-SPLR-NUM        PIC X(04).                       09150000
091600           15 FILLER             PIC X(02) VALUE SPACES.          09160000
091700         10  WS-SPLR-CT                    PIC S9(5) COMP-3.      09170000
091800         10  WS-TOT-REC-CT                 PIC S9(7).             09180000
091900         10  WS-TOT-REV                    PIC S9(8)V99.          09190000
092000         10  WS-INV-NO                     PIC 9(2).              09200000
092100         10  WS-CO-NO                      PIC X(2).              09210000
092200         10  WS-FR-RAO                     PIC X(3).              09220000
092300         10  WS-DA-CTR                     PIC 9(2).              09230000
092400         10  WS-FIL-HDR-SEQ-NO             PIC S9(4).             09240000
092500         10 WS-TIME-4.                                            09250000
092600           15 WS-TIME-4-HH                 PIC X(02).             09260000
092700           15 WS-TIME-4-MM                 PIC X(02).             09270000
092800         10  WS-CURR-TMSTMP.                                      09280000
092900           15  WS-CURR-DAT.                                       09290000
093000             20  WS-CURR-CCYY              PIC 9(4).              09300000
093100             20  FILLER                    PIC X(1).              09310000
093200             20  WS-CURR-MM                PIC 9(2).              09320000
093300             20  FILLER                    PIC X(1).              09330000
093400             20  WS-CURR-DD                PIC 9(2).              09340000
093500           15  FILLER                      PIC X(1).              09350000
093600           15  WS-CURR-TM.                                        09360000
093700             20  WS-CURR-HH                PIC 9(2).              09370000
093800             20  FILLER                    PIC X(1).              09380000
093900             20  WS-CURR-MIN               PIC 9(2).              09390000
094000             20  FILLER                    PIC X(1).              09400000
094100             20  WS-CURR-SEC               PIC 9(2).              09410000
094200             20  FILLER                    PIC X(1).              09420000
094300             20  WS-CURR-THT               PIC 9(6).              09430000
094400         10  WS-DB2-DAT.                                          09440000
094500             15  WS-DB2-CC                 PIC 9(02).             09450000
094600             15  WS-DB2-YY                 PIC 9(02).             09460000
094700             15  FILLER                    PIC X.                 09470000
094800             15  WS-DB2-MM                 PIC 9(02).             09480000
094900             15  FILLER                    PIC X.                 09490000
095000             15  WS-DB2-DD                 PIC 9(02).             09500000
095100         10  WS-DAT.                                              09510000
095200             15  WS-YY                     PIC 9(02).             09520000
095300             15  WS-MM                     PIC 9(02).             09530000
095400             15  WS-DD                     PIC 9(02).             09540000
095500         10  WS-PREREQ-DATA OCCURS 5 TIMES                        09550000
095600                            INDEXED BY WS-SUP-IDX.                09560000
095700           15 WS-SPLR-ID                   PIC X(06).             09570000
095800           15 WS-PROG-CMMT-FREQ-NO         PIC S9(4).             09580000
095900           15 WS-PROG-RETRY-NO             PIC S9(4).             09590000
096000           15 WS-CURR-PRCSS-CY-DAT         PIC X(10).             09600000
096100           15 WS-BILL-PER-CD1              PIC X(3).              09610000
096200         10  WS-STORE-TRANS-DATA OCCURS 100 TIMES                 09620000
096300                                 INDEXED BY TBLX.                 09630000
096400           15 WS-TBL-TMSTMP                PIC X(26).             09640000
096500           15 WS-TBL-SEQ-NO                PIC S9(4) COMP-3.      09650000
096600         10  WS-RETRY-CT                   PIC S9(04) COMP-3.     09660000
096700         10  WS-CMMT-FREQ-CT               PIC S9(04) COMP-3.     09670000
096800         10  WS-XIRG026Y-SELECT-CT         PIC S9(13) COMP-3.     09680000
096900         10  WS-XIRG026Y-UPDATE-CT         PIC S9(13) COMP-3.     09690000
097000         10  WS-XIRG027Y-SELECT-CT         PIC S9(13) COMP-3.     09700000
097100         10  WS-XIRG027Y-UPDATE-CT         PIC S9(13) COMP-3.     09710000
097200         10  WS-XIRG041Y-SELECT-CT         PIC S9(13) COMP-3.     09720000
097300         10  WS-XIRG045Y-UPDATE-CT         PIC S9(13) COMP-3.     09730000
097400         10  WS-XIRG045Y-INSERT-CT         PIC S9(13) COMP-3.     09740000
097500         10  WS-XIRG046Y-DELETE-CT         PIC S9(13) COMP-3.     09750000
097600         10  WS-XIRG057Y-SELECT-CT         PIC S9(13) COMP-3.     09760000
097700         10  WS-XIRG083Y-INSERT-CT         PIC S9(13) COMP-3.     09770000
097800         10  WS-UNGUIDES-CT                PIC S9(13) COMP-3.     09780000
097900         10  WS-G280001O-CT                PIC S9(13) COMP-3.     09790000
098000         10  WS-G280002O-CT                PIC S9(13) COMP-3.     09800000
098100         10  WS-G280003O-CT                PIC S9(13) COMP-3.     09810000
098200         10  WS-TOT-SUM-RCD-TOT-MSG-NO     PIC S9(13)V COMP-3.    09820000
098300         10  WS-TRANS-LEVEL-AREAS.                                09830000
098400             15  WS-SPLR-ID-WORK.                                 09840000
098500                 20 WS-SPLR-ID-1-4         PIC X(4).              09850000
098600                 20 FILLER                 PIC X(2).              09860000
098700             15  WS-SPLR-LOCN-ID PIC X(2).                        09870000
098800             15  WS-EXCH-MSG-OBLGTN-ID     PIC X(8).              09880000
098900             15  WS-BILL-ACCTG-OFC-CD      PIC X(3).              09890000
099000             15  WS-AUA2.                                         09900000
099100                 20  WS-REV-RCVD-AMT       PIC S9(11)V9(2) COMP-3.09910000
099200                 20  WS-REV-REJD-AMT       PIC S9(11)V9(2) COMP-3.09920000
099300             15  WS-AUA4.                                         09930000
099400                 20  WS-INV-PSTD-AMT       PIC S9(11)V9(2) COMP-3.09940000
099500                 20  WS-INV-UNGID-AMT      PIC S9(11)V9(2) COMP-3.09950000
099600             15  WS-AUA7.                                         09960000
099700                 20  WS-INV-PSTD-NO        PIC S9(13)V COMP-3.    09970000
099800                 20  WS-INV-PSTD-AMT       PIC S9(11)V9(2) COMP-3.09980000
099900                 20  WS-MSG-PSTD-NO        PIC S9(13)V COMP-3.    09990000
100000                 20  WS-INV-UNGID-NO       PIC S9(13)V COMP-3.    10000000
100100                 20  WS-INV-UNGID-AMT      PIC S9(11)V9(2) COMP-3.10010000
100200                 20  WS-MSG-UNGID-NO       PIC S9(13)V COMP-3.    10020000
100300             15  WS-XIRG028Y-COUNT         PIC S9(13)V COMP-3.    10030000
100400         10  WS-TRAIT-STUFF.                                      10040000
100500             15  WS-TRAIT-RETURN-CD-35     PIC X(08).             10050000
100600                 88 WS-DO-RC35             VALUE 'DO-RC35'.       10060000
100700                 88 WS-NO-RC35             VALUE 'NO-RC35'.       10070000
100800             15  WS-TRAIT-UNVRSTY-BLK      PIC X(08).             10080000
100900                 88 WS-UNVRSTY-BLK-YES     VALUE 'YES    '.       10090000
101000                 88 WS-UNVRSTY-BLK-NO      VALUE 'NO     '.       10100000
101100             15  WS-TRAIT-RESOLD-CHK       PIC X(08).             10110000
101200                 88 WS-RESOLD-CHK-YES      VALUE 'YES    '.       10120000
101300                 88 WS-RESOLD-CHK-NO       VALUE 'NO     '.       10130000
101400             15  WS-TRAIT-UNGUIDE-CHK      PIC X(08).             10140000
101500                 88 WS-UNGUIDE-CHK-YES      VALUE 'YES    '.      10150000
101600                 88 WS-UNGUIDE-CHK-NO       VALUE 'NO     '.      10160000
101700             15  WS-PREVIOUS-BALANCE-CHK   PIC X(08).             10170000
101800                 88 WS-PREVIOUS-BAL-YES    VALUE 'YES    '.       10180000
101900                 88 WS-PREVIOUS-BAL-NO     VALUE 'NO     '.       10190000
102000*                                                                 10200000
102100             15  WS-EMD-GRTR-DISC-DAT-CHK  PIC X(08).             10210000
102200                 88 WS-GRTR-DISC-DAT-YES   VALUE 'YES    '.       10220000
102300                 88 WS-GRTR-DISC-DAT-NO    VALUE 'NO     '.       10230000
102400             15  WS-EMD-LESS-CNNCT-DAT-CHK  PIC X(08).            10240000
102500                 88 WS-LESS-CNNCT-DAT-YES   VALUE 'YES    '.      10250000
102600                 88 WS-LESS-CNNCT-DAT-NO    VALUE 'NO     '.      10260000
102700             15  WS-PAL-ACCOUNT-CHK         PIC X(08).            10270000
102800                 88 WS-PAL-ACCOUNT-YES      VALUE 'YES    '.      10280000
102900                 88 WS-PAL-ACCOUNT-NO       VALUE 'NO     '.      10290000
103000             15  WS-PERF-RVSD-FNL-CHK       PIC X(08).            10300000
103100                 88 WS-PERF-RVSD-FNL-CHK-YES VALUE 'YES    '.     10310000
103200                 88 WS-PERF-RVSD-FNL-CHK-NO  VALUE 'NO     '.     10320000
103300*AKMOHA2 START                                                    10330000
103400             15  WS-TRAIT-BIL-CYC-ALGNMNT   PIC X(08).            10340000
103500                 88 WS-DO-BILL-CYCL-ALGNMNT  VALUE 'DO-BCA '.     10350000
103600                 88 WS-NO-BILL-CYCL-ALGNMNT  VALUE 'NO-BCA '.     10360000
103700*AKMOHA2 STOP                                                     10370000
103800*                                                                 10380000
103900     EJECT                                                        10390000
104000***************************************************************** 10400000
104100*          PROGRAM WORKING STORAGE COPY AREAS                   * 10410000
104200***************************************************************** 10420000
104300*                                                                 10430000
104400* SQL RETURN CODES                                                10440000
104500 01 SQLCODES.                                                     10450000
104600 COPY SQLCODES.                                                   10460000
104700      15  SQL-MULTIPLE-ROW        PIC S9(9) VALUE -811.           10470000
104800     EJECT                                                        10480000
104900***************************************************************** 10490000
105000*              F I L E  O U T P U T  L A Y O U T                * 10500000
105100***************************************************************** 10510000
105200*                                                                 10520000
105300* ID0300 COPY BOOK                                                10530000
105400 01 ID0300.                                                       10540000
105500 COPY GDFSRT01.                                                   10550000
105600 COPY ID0300.                                                     10560000
105700                                                                  10570000
105800* ID0400 COPY BOOK                                                10580000
105900 01 ID0400.                                                       10590000
106000 COPY GDFSRT01.                                                   10600000
106100 COPY ID0400.                                                     10610000
106200                                                                  10620000
106300* E495101 COPY BOOK                                               10630000
106400 01 E495101.                                                      10640000
106500 COPY GDFSRT01.                                                   10650000
106600 COPY E495101M.                                                   10660000
106700                                                                  10670000
106800* E015121 COPY BOOK                                               10680000
106900 01 E015121.                                                      10690000
107000 COPY GDFSRT01.                                                   10700000
107100     02 E015121-LAYOUT.                                           10710000
107200 COPY E015121M.                                                   10720000
107300                                                                  10730000
107400* E015127 COPY BOOK                                               10740000
107500 01 E015127-LAYOUT.                                               10750000
107600 COPY E015127M.                                                   10760000
107700                                                                  10770000
107800* PACK HEADER RECORD                                        *     10780000
107900 01  E202207.                                                     10790000
108000 COPY E202207M.                                                   10800000
108100                                                                  10810000
108200  EJECT                                                           10820000
108300* PACK TRAILER RECORD                                       *     10830000
108400 01  E202208.                                                     10840000
108500 COPY E202208M.                                                   10850000
108600                                                                  10860000
108700  EJECT                                                           10870000
108800* REVISED FINAL FILE HEADER RECORD                                10880000
108900 01 IRZ0001I.                                                     10890000
109000 COPY IRZ0001I.                                                   10900000
109100                                                                  10910000
109200* REVISED FINAL FILE DETAIL RECORD                                10920000
109300 01 IRU0003I.                                                     10930000
109400 COPY IRU0003I.                                                   10940000
109500                                                                  10950000
109600* REVISED FINAL FILE TRAILER RECORD                               10960000
109700 01 IRZ9999I.                                                     10970000
109800 COPY IRZ9999I.                                                   10980000
109900                                                                  10990000
110000     EJECT                                                        11000000
110100***************************************************************** 11010000
110200*   C O N T R O L S   I N T E R F A C E   R E C  L A Y O U T    * 11020000
110300*                       SELECT SUPPLIER                         * 11030000
110400***************************************************************** 11040000
110500*                                                                 11050000
110600 01  C1000LK1.                                                    11060000
110700     COPY C1000LK1.                                               11070000
110800     EJECT                                                        11080000
110900***************************************************************** 11090000
111000*   C O N T R O L S   I N T E R F A C E   R E C  L A Y O U T    * 11100000
111100*                    DEPENDENCY CHECKING VALIDATION             * 11110000
111200***************************************************************** 11120000
111300*                                                                 11130000
111400 01  C2000LK1.                                                    11140000
111500     COPY C2000LK1.                                               11150000
111600     EJECT                                                        11160000
111700***************************************************************** 11170000
111800*   C O N T R O L S   I N T E R F A C E   R E C  L A Y O U T    * 11180000
111900*                    END OF SUPPLIER LINKAGE                    * 11190000
112000***************************************************************** 11200000
112100*                                                                 11210000
112200 01  C4000LK1.                                                    11220000
112300     COPY C4000LK1.                                               11230000
112400     EJECT                                                        11240000
112500***************************************************************** 11250000
112600*   C O N T R O L S   I N T E R F A C E   R E C  L A Y O U T    * 11260000
112700*                    SUPPLIER INTERNAL TABLE                    * 11270000
112800***************************************************************** 11280000
112900*                                                                 11290000
113000 01  C4000TBL.                                                    11300000
113100     COPY C4000TBL.                                               11310000
113200     EJECT                                                        11320000
113300***************************************************************** 11330000
113400*   C O N T R O L S   I N T E R F A C E   R E C  L A Y O U T    * 11340000
113500*                    END OF JOB LINKAGE                         * 11350000
113600***************************************************************** 11360000
113700*                                                                 11370000
113800 01  C5000LK1.                                                    11380000
113900     COPY C5000LK1.                                               11390000
114000     EJECT                                                        11400000
114100***************************************************************** 11410000
114200*   G U I D I N G  I N T E R F A C E   R E C  L A Y O U T       * 11420000
114300***************************************************************** 11430000
114400*                                                                 11440000
114500 01  C7000LK1.                                                    11450000
114600     COPY C7000LK1.                                               11460000
114700     EJECT                                                        11470000
114800***************************************************************** 11480000
114900*   E R R O R   I N T E R F A C E   R E C  L A Y O U T          * 11490000
115000***************************************************************** 11500000
115100*                                                                 11510000
115200 01  E1000LK1.                                                    11520000
115300     COPY E1000LK1.                                               11530000
115400     EJECT                                                        11540000
115500***************************************************************** 11550000
115600*   A S S O C I A T E   M O D U L E                             * 11560000
115700***************************************************************** 11570000
115800*                                                                 11580000
115900 01  V1010LK1.                                                    11590000
116000 COPY V1010LK1.                                                   11600000
116100     EJECT                                                        11610000
116200***************************************************************** 11620000
116300*   P R O G R A M   S T A R T   T I M E                         * 11630000
116400***************************************************************** 11640000
116500*                                                                 11650000
116600 01  Z1000LK1.                                                    11660000
116700 COPY Z1000LK1.                                                   11670000
116800     EJECT                                                        11680000
116900***************************************************************** 11690000
117000*   N E X T  E X P E C T E D  B I L L  D A T E                  * 11700000
117100***************************************************************** 11710000
117200*                                                                 11720000
117300 01  Z1010LK1.                                                    11730000
117400 COPY Z1010LK1.                                                   11740000
117500     EJECT                                                        11750000
117510***************************************************************** 11751000
117520*   D A T E  V A L I D A T I O N                                * 11752000
117530***************************************************************** 11753000
117540*                                                                 11754000
117560 COPY DTCALC.                                                     11756000
117570                                                                  11757000
117580 COPY DTATTR.                                                     11758000
117590     EJECT                                                        11759000
117600***************************************************************** 11760000
117700*   M A R K  I D B  A C C O U N T S                             * 11770000
117800***************************************************************** 11780000
117900*                                                                 11790000
118000 01  Z3000LK1.                                                    11800000
118100 COPY Z3000LK1.                                                   11810000
118200     EJECT                                                        11820000
118300***************************************************************** 11830000
118400*   M I S S E D  B I L L  R E C O R D   E D I T S               * 11840000
118500***************************************************************** 11850000
118600*                                                                 11860000
118700 01  Z4000LK1.                                                    11870000
118800 COPY Z4000LK1.                                                   11880000
118900     EJECT                                                        11890000
119000***************************************************************** 11900000
119100*   U N I V E R S I T Y  B L O C K  C H E C K                   * 11910000
119200***************************************************************** 11920000
119300*                                                                 11930000
119400 01  Z5058LK1.                                                    11940000
119500 COPY Z5058LK1.                                                   11950000
119600     EJECT                                                        11960000
119700***************************************************************** 11970000
119800*   T R A I T   I N T E R F A C E   R E C  L A Y O U T          * 11980000
119900***************************************************************** 11990000
120000*                                                                 12000000
120100 01  Z7000LK1.                                                    12010000
120200 COPY Z7000LK1.                                                   12020000
120300     EJECT                                                        12030000
120400***************************************************************** 12040000
120500*   R C  35     I N T E R F A C E   R E C  L A Y O U T          * 12050000
120600***************************************************************** 12060000
120700*                                                                 12070000
120800 01  G2810LK1.                                                    12080000
120900 COPY G2810LK1.                                                   12090000
121000     EJECT                                                        12100000
121100*AKMOHA2 START                                                    12110000
121200***************************************************************** 12120000
121300*               I N T E R F A C E   R E C  L A Y O U T          * 12130000
121400***************************************************************** 12140000
121500*                                                                 12150000
121600 01  G2820LK1.                                                    12160000
121700 COPY G2820LK1.                                                   12170000
121800     EJECT                                                        12180000
121900*AKMOHA2 STOP                                                     12190000
122000***************************************************************** 12200000
122100*   A B E N D   I N T E R F A C E   R E C  L A Y O U T          * 12210000
122200***************************************************************** 12220000
122300*                                                                 12230000
122400 01  Z9000LK1.                                                    12240000
122500 COPY Z9000LK1.                                                   12250000
122600     EJECT                                                        12260000
122700**************************************************************    12270000
122800* A U A 2  T A B L E   I N T E R F A C E                     *    12280000
122900**************************************************************    12290000
123000                                                                  12300000
123100 01  DA007LK1.                                                    12310000
123200 COPY DA007LK1.                                                   12320000
123300     EJECT                                                        12330000
123400**************************************************************    12340000
123500* X I R Z 7 2 0 0  REMOTE CONNECT MODULE                     *    12350000
123600**************************************************************    12360000
123700 01  Z7200LK1.                                                    12370000
123800 COPY Z7200LK1.                                                   12380000
123900     EJECT                                                        12390000
124000***************************************************************** 12400000
124100*   COMMON SQL AREA                                             * 12410000
124200***************************************************************** 12420000
124300*                                                                 12430000
124400     EXEC SQL                                                     12440000
124500       INCLUDE SQLCA                                              12450000
124600     END-EXEC.                                                    12460000
124700     EJECT                                                        12470000
124800***************************************************************** 12480000
124900*   XIRG022Y - SUPPLIER FILE RULE (XY4DSC3T)                    * 12490000
125000***************************************************************** 12500000
125100*                                                                 12510000
125200     EXEC SQL                                                     12520000
125300          INCLUDE XIRG022Y                                        12530000
125400     END-EXEC.                                                    12540000
125500     EJECT                                                        12550000
125600***************************************************************** 12560000
125700*   XIRG025Y - RUN STATUS(XX4DRA3T) AND RUN CONTROL(XX4DRA2T)   * 12570000
125800***************************************************************** 12580000
125900*                                                                 12590000
126000     EXEC SQL                                                     12600000
126100          INCLUDE XIRG025Y                                        12610000
126200     END-EXEC.                                                    12620000
126300     EJECT                                                        12630000
126400***************************************************************** 12640000
126500*   XIRG026Y - TRANSMISSION INITIAL ASSOCIATION STATUS (XZ4AUA4T) 12650000
126600***************************************************************** 12660000
126700*                                                                 12670000
126800     EXEC SQL                                                     12680000
126900          INCLUDE XIRG026Y                                        12690000
127000     END-EXEC.                                                    12700000
127100     EJECT                                                        12710000
127200***************************************************************** 12720000
127300*   XIRG027Y - SUPPLIER USAGE DATA (XZ8USA1T)                   * 12730000
127400***************************************************************** 12740000
127500*                                                                 12750000
127600     EXEC SQL                                                     12760000
127700          INCLUDE XIRG027Y                                        12770000
127800     END-EXEC.                                                    12780000
127900     EJECT                                                        12790000
128000***************************************************************** 12800000
128100*   XIRG041Y - SUPPLIER USAGE DETAIL DATA (XZ8USA2T)            * 12810000
128200***************************************************************** 12820000
128300*                                                                 12830000
128400     EXEC SQL                                                     12840000
128500          INCLUDE XIRG041Y                                        12850000
128600     END-EXEC.                                                    12860000
128700     EJECT                                                        12870000
128800***************************************************************** 12880000
128900*   XIRG028Y - SUPPLIER USAGE MESSAGES TABLE (XZ8USA3T)         * 12890000
129000***************************************************************** 12900000
129100*                                                                 12910000
129200     EXEC SQL                                                     12920000
129300          INCLUDE XIRG028Y                                        12930000
129400     END-EXEC.                                                    12940000
129500     EJECT                                                        12950000
129600***************************************************************** 12960000
129700*   XIRG029Y - SUPPLIER TABLE (XYDSC1T)                         * 12970000
129800***************************************************************** 12980000
129900*                                                                 12990000
130000     EXEC SQL                                                     13000000
130100          INCLUDE XIRG029Y                                        13010000
130200     END-EXEC.                                                    13020000
130300     EJECT                                                        13030000
130400***************************************************************** 13040000
130500*   XIRG042Y - REGION TABLE (XY4DSB4T)                          * 13050000
130600***************************************************************** 13060000
130700*                                                                 13070000
130800     EXEC SQL                                                     13080000
130900          INCLUDE XIRG042Y                                        13090000
131000     END-EXEC.                                                    13100000
131100     EJECT                                                        13110000
131200***************************************************************** 13120000
131300*   XIRG044Y - SUPPLIER REGION FUNCTION RULES (XY4DSR1T)        * 13130000
131400***************************************************************** 13140000
131500*                                                                 13150000
131600     EXEC SQL                                                     13160000
131700          INCLUDE XIRG044Y                                        13170000
131800     END-EXEC.                                                    13180000
131900     EJECT                                                        13190000
132000***************************************************************** 13200000
132100*   XIRG045Y - TRANSMISSION PURCHASE STATISTICS TABLE (XZ4AUA7T)* 13210000
132200***************************************************************** 13220000
132300*                                                                 13230000
132400     EXEC SQL                                                     13240000
132500          INCLUDE XIRG045Y                                        13250000
132600     END-EXEC.                                                    13260000
132700     EJECT                                                        13270000
132800***************************************************************** 13280000
132900*   XIRG046Y - ERROR REPOSITORY (XY4DSA2T)                      * 13290000
133000***************************************************************** 13300000
133100*                                                                 13310000
133200     EXEC SQL                                                     13320000
133300          INCLUDE XIRG046Y                                        13330000
133400     END-EXEC.                                                    13340000
133500     EJECT                                                        13350000
133600***************************************************************** 13360000
133700*   XIRG047Y - TRANSMISSION STATUS TABLE (XZ4AUA1T)             * 13370000
133800*              PACK STATUS (XZ4AUA2T)                           * 13380000
133900*              LOCAL VIEW (SAME VIEW AS XIRG064Y)               * 13390000
134000***************************************************************** 13400000
134100*                                                                 13410000
134200     EXEC SQL                                                     13420000
134300          INCLUDE XIRG047Y                                        13430000
134400     END-EXEC.                                                    13440000
134500     EJECT                                                        13450000
134600***************************************************************** 13460000
134700*   XIRG057Y - JOINED VIEW                                      * 13470000
134800*    ERROR REPOSITORY (XY4DSA2T) AND XREF TO ERRORS (XY4DSC6T)  * 13480000
134900***************************************************************** 13490000
135000*                                                                 13500000
135100     EXEC SQL                                                     13510000
135200          INCLUDE XIRG057Y                                        13520000
135300     END-EXEC.                                                    13530000
135400     EJECT                                                        13540000
135500***************************************************************** 13550000
135600*   XIRG083Y - REVISED FINAL TABLE  (XY4CAA5T)                    13560000
135700***************************************************************** 13570000
135800*                                                                 13580000
135900     EXEC SQL                                                     13590000
136000          INCLUDE XIRG083Y                                        13600000
136100     END-EXEC.                                                    13610000
136200     EJECT                                                        13620000
136300***************************************************************** 13630000
136400*             P R O C E D U R E    D I V I S I O N              * 13640000
136500***************************************************************** 13650000
136600*                                                                 13660000
136700 PROCEDURE DIVISION.                                              13670000
136800*                                                                 13680000
136900***************************************************************** 13690000
137000*                 0000 MAINLINE                                 * 13700000
137100*                                                               * 13710000
137200*    THIS IS THE MAIN PARAGRAPH IN THE MODULE.                  * 13720000
137300*                                                               * 13730000
137400*    PARAGRAPHS CALLED: 1000 INITIALIZATION                     * 13740000
137500*                       2000 MAIN PROCESSING                    * 13750000
137600*                       3000 TERMINATION                        * 13760000
137700*                                                               * 13770000
137800***************************************************************** 13780000
137900                                                                  13790000
138000 0000-MAINLINE.                                                   13800000
138100                                                                  13810000
138200     PERFORM 1000-INITIALIZATION.                                 13820000
138300                                                                  13830000
138400     PERFORM 2000-MAIN-PROCESSING                                 13840000
138500       VARYING SUP-IDX FROM 1 BY 1                                13850000
138600       UNTIL SUP-IDX > WS-SPLR-CT.                                13860000
138700                                                                  13870000
138800     PERFORM 3000-TERMINATION.                                    13880000
138900                                                                  13890000
139000     GOBACK.                                                      13900000
139100                                                                  13910000
139200     EJECT                                                        13920000
139300***************************************************************** 13930000
139400*                1000 INITIALIZATION                            * 13940000
139500*                                                               * 13950000
139600*    THIS PARAGRAPH CONTROLS THE WORKING STORAGE INITIALIZATION,* 13960000
139700*    OPENING OF NEEDED FILES AND DETERMINES IF THIS IS A RESTART* 13970000
139800*    OR NOT AND ACCEPTS THE CURRENT DATE.                       * 13980000
139900*                                                               * 13990000
140000*    PARAGRAPHS CALLED: 1100 INIT VARS                          * 14000000
140100*                       1200 CURR RUNTIME                       * 14010000
140200*                       1300 LOAD SPLR TABLE                    * 14020000
140300*                       1400 CONFIRM GUIDES                     * 14030000
140400*                       1500 DETERMINE REVISED FINAL            * 14040000
140500*                                                               * 14050000
140600***************************************************************** 14060000
140700                                                                  14070000
140800 1000-INITIALIZATION.                                             14080000
140900                                                                  14090000
141000     PERFORM 1100-INIT-VARS.                                      14100000
141100                                                                  14110000
141200     PERFORM 1200-CURR-RUNTIME.                                   14120000
141300                                                                  14130000
141400     PERFORM 1300-LOAD-SPLR-TABLE.                                14140000
141500                                                                  14150000
141600******************************************************************14160000
141700     PERFORM 1400-CONFIRM-GUIDES.                                 14170000
141800                                                                  14180000
141900     PERFORM 1500-DETERMINE-REVISED-FINAL.                        14190000
142000                                                                  14200000
142100     EJECT                                                        14210000
142200***************************************************************** 14220000
142300*                       1100 INIT VARS                          * 14230000
142400*                                                               * 14240000
142500*    THIS PARAGRAPH INITIALIZE THE WORKING STORAGE.             * 14250000
142600*                                                               * 14260000
142700*    PARAGRAPHS CALLED: NONE                                    * 14270000
142800*                                                               * 14280000
142900***************************************************************** 14290000
143000                                                                  14300000
143100 1100-INIT-VARS.                                                  14310000
143200                                                                  14320000
143300     COPY NDVRAUDT.                                               14330000
143400                                                                  14340000
143500     INITIALIZE XIRG2800-SAVE-AREAS                               14350000
143600                ID0300                                            14360000
143700                ID0400                                            14370000
143800                E495101                                           14380000
143900                IRZ0001I                                          14390000
144000                IRU0003I                                          14400000
144100                IRZ9999I                                          14410000
144200                C1000LK1                                          14420000
144300                C2000LK1                                          14430000
144400                C4000LK1                                          14440000
144500                C4000TBL                                          14450000
144600                C5000LK1                                          14460000
144700                C7000LK1                                          14470000
144800                E1000LK1                                          14480000
144900                V1010LK1                                          14490000
145000                Z1000LK1                                          14500000
145100                Z1010LK1                                          14510000
145200                Z3000LK1                                          14520000
145300                Z4000LK1                                          14530000
145400                Z7000LK1                                          14540000
145500                Z9000LK1                                          14550000
145600                XIRG025Y                                          14560000
145700                XIRG026Y                                          14570000
145800                XIRG027Y                                          14580000
145900                XIRG041Y                                          14590000
146000                XIRG028Y                                          14600000
146100                XIRG029Y                                          14610000
146200                XIRG042Y                                          14620000
146300                XIRG044Y                                          14630000
146400                XIRG045Y                                          14640000
146500                XIRG046Y                                          14650000
146600                XIRG047Y                                          14660000
146700                XIRG057Y                                          14670000
146800                XIRG083Y.                                         14680000
146900                                                                  14690000
147000     EJECT                                                        14700000
147100***************************************************************** 14710000
147200*                1200 CURR RUNTIME                              * 14720000
147300*                                                               * 14730000
147400*    THIS PARAGRAPH:                                            * 14740000
147500*     1) RETRIEVES THE CURRENT SYSTEM TIMESTAMP                 * 14750000
147600*                                                               * 14760000
147700*    PARAGRAPHS CALLED: A000 TIMESTAMP                          * 14770000
147800*                                                               * 14780000
147900***************************************************************** 14790000
148000                                                                  14800000
148100 1200-CURR-RUNTIME.                                               14810000
148200                                                                  14820000
148300     PERFORM A000-TIMESTAMP.                                      14830000
148400                                                                  14840000
148500     MOVE   DB2-FMAT-DAT-TMSTMP OF Z1000LK1                       14850000
148600                                 TO WS-CURR-TMSTMP.               14860000
148700                                                                  14870000
148800     EJECT                                                        14880000
148900***************************************************************** 14890000
149000*                1300 BUILD SPLR TBL                            * 14900000
149100*                                                               * 14910000
149200*    THIS PARAGRAPH CONTROLS SUPPLIER LOOP, IT GETS THE SPLR ID * 14920000
149300*    (XIRC1000), PERFORMS PREREQUISITES (XIRC2000) AND          * 14930000
149400*    INITIALIZES THE RUN CONTROLS TABLES FOR EACH SUPPLIER      * 14940000
149500*    RETURNED.                                                  * 14950000
149600*                                                               * 14960000
149700*    PARAGRAPHS CALLED: 1310 SELECT SPLR                        * 14970000
149800*                       1320 PREREQUISITES                      * 14980000
149900*                       1330 BUILD RUN CNTL TABLE               * 14990000
150000*                       E000 CALL ERRORS                        * 15000000
150100*                                                               * 15010000
150200***************************************************************** 15020000
150300                                                                  15030000
150400 1300-LOAD-SPLR-TABLE.                                            15040000
150500                                                                  15050000
150600     SET SUP-IDX    TO 1.                                         15060000
150700     SET WS-SUP-IDX TO 1.                                         15070000
150800                                                                  15080000
150900     PERFORM 1310-SELECT-SPLR.                                    15090000
151000                                                                  15100000
151100     PERFORM UNTIL RTRN-CD OF C1000LK1 IS NOT = ZEROS             15110000
151200                                                                  15120000
151300         PERFORM 1320-PREREQUISITES                               15130000
151400                                                                  15140000
151500         PERFORM 1330-BUILD-RUN-CNTL-TABLE                        15150000
151600                                                                  15160000
151700         PERFORM 1310-SELECT-SPLR                                 15170000
151800                                                                  15180000
151900         PERFORM 1340-GET-TRAITS                                  15190000
152000                                                                  15200000
152100     END-PERFORM.                                                 15210000
152200                                                                  15220000
152300     EVALUATE TRUE                                                15230000
152400         WHEN RTRN-CD OF C1000LK1 = SQL-ALL-ROWS-ACCESSED         15240000
152500             CONTINUE                                             15250000
152600         WHEN OTHER                                               15260000
152700            MOVE WS-1300          TO PROG-PAR-NO                  15270000
152800                                  OF Z9000LK1                     15280000
152900            SET ERRR-IDX          TO 1                            15290000
153000            MOVE WS-C1000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    15300000
153100            MOVE RTRN-CD          OF C1000LK1                     15310000
153200              TO ERRR-CD          OF E1000LK1                     15320000
153300            MOVE CMMN-SQLCA       OF C1000LK1                     15330000
153400              TO CMMN-SQLCA       OF Z9000LK1                     15340000
153500            PERFORM E000-CALL-ERRORS                              15350000
153600     END-EVALUATE.                                                15360000
153700                                                                  15370000
153800     SET SUP-IDX    TO 1.                                         15380000
153900                                                                  15390000
154000     MOVE SPLR-TBL (SUP-IDX) TO C4000LK1.                         15400000
154100                                                                  15410000
154200     EJECT                                                        15420000
154300***************************************************************** 15430000
154400*                 1310 SELECT SPLR                              * 15440000
154500*                                                               * 15450000
154600*    THIS PARAGRAPH WILL CALL THE SELECT SUPPLIER MODULE        * 15460000
154700*    (XIRC1000) TO OBTAIN THE SUPPLIER ID.                      * 15470000
154800*                                                               * 15480000
154900*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 15490000
155000*                                                               * 15500000
155100***************************************************************** 15510000
155200                                                                  15520000
155300 1310-SELECT-SPLR.                                                15530000
155400                                                                  15540000
155500     CALL PGM-XIRC1000 USING C1000LK1.                            15550000
155600                                                                  15560000
155700     EVALUATE TRUE                                                15570000
155800       WHEN RTRN-CD OF C1000LK1 = ZEROS                           15580000
155900         COMPUTE WS-SPLR-CT = WS-SPLR-CT + 1                      15590000
156000                                                                  15600000
156100       WHEN RTRN-CD OF C1000LK1 = SQL-ALL-ROWS-ACCESSED           15610000
156200         CONTINUE                                                 15620000
156300                                                                  15630000
156400       WHEN OTHER                                                 15640000
156500            MOVE WS-1310          TO PROG-PAR-NO                  15650000
156600                                  OF Z9000LK1                     15660000
156700            SET ERRR-IDX          TO 1                            15670000
156800            MOVE WS-C1000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    15680000
156900            MOVE RTRN-CD          OF C1000LK1                     15690000
157000              TO ERRR-CD          OF E1000LK1                     15700000
157100            MOVE CMMN-SQLCA       OF C1000LK1                     15710000
157200              TO CMMN-SQLCA       OF Z9000LK1                     15720000
157300            PERFORM E000-CALL-ERRORS                              15730000
157400     END-EVALUATE.                                                15740000
157500                                                                  15750000
157600     EJECT                                                        15760000
157700***************************************************************** 15770000
157800*                 1320 PREREQUISITES                            * 15780000
157900*                                                               * 15790000
158000*    THIS PARAGRAPH WILL CALL THE PREREQUISITES CHECK MODULE    * 15800000
158100*    (XIRC2000) TO ENSURE ALL PREREQUISITES HAVE BEEN MET.      * 15810000
158200*                                                               * 15820000
158300*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 15830000
158400*                       A100 COMMIT DATABASE                    * 15840000
158500*                                                               * 15850000
158600***************************************************************** 15860000
158700                                                                  15870000
158800 1320-PREREQUISITES.                                              15880000
158900                                                                  15890000
159000     MOVE SPLR-ID             OF C1000LK1                         15900000
159100       TO SPLR-ID             OF C2000LK1.                        15910000
159200     MOVE WS-GDF-FUNCTION     TO FUNC-ID          OF C2000LK1.    15920000
159300     MOVE WS-CURR-TMSTMP      TO PROG-STRT-TMSTMP OF C2000LK1.    15930000
159400     MOVE APPLCN-BLG-GR-ID    OF C1000LK1                         15940000
159500       TO APPLCN-BLG-GR-ID    OF C2000LK1.                        15950000
159600                                                                  15960000
159700     CALL PGM-XIRC2000 USING C2000LK1.                            15970000
159800                                                                  15980000
159900     EVALUATE TRUE                                                15990000
160000       WHEN RTRN-CD OF C2000LK1 = ZEROS                           16000000
160100         PERFORM A100-COMMIT-DATABASE                             16010000
160200       WHEN OTHER                                                 16020000
160300            MOVE WS-1320          TO PROG-PAR-NO                  16030000
160400                                  OF Z9000LK1                     16040000
160500            SET ERRR-IDX          TO 1                            16050000
160600            MOVE WS-C2000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    16060000
160700            MOVE RTRN-CD          OF C2000LK1                     16070000
160800              TO ERRR-CD          OF E1000LK1                     16080000
160900            MOVE CMMN-SQLCA       OF C2000LK1                     16090000
161000              TO CMMN-SQLCA       OF Z9000LK1                     16100000
161100            PERFORM E000-CALL-ERRORS                              16110000
161200     END-EVALUATE.                                                16120000
161300                                                                  16130000
161400     EJECT                                                        16140000
161500***************************************************************** 16150000
161600*                1330 BUILD RUN CNTL TABLE                      * 16160000
161700*                                                               * 16170000
161800*    THIS PARAGRAPH POPULATES THE C4000TBL FOR THE SPLR         * 16180000
161900*    PROCESSED IN THIS RUN.                                     * 16190000
162000*                                                               * 16200000
162100*    PARAGRAPHS CALLED: NONE.                                   * 16210000
162200*                                                               * 16220000
162300***************************************************************** 16230000
162400                                                                  16240000
162500 1330-BUILD-RUN-CNTL-TABLE.                                       16250000
162600                                                                  16260000
162700     MOVE SPLR-ID                   OF C2000LK1                   16270000
162800       TO SPLR-ID                   OF SPLR-TBL(SUP-IDX)          16280000
162900          WS-SPLR-ID                OF WS-PREREQ-DATA(WS-SUP-IDX).16290000
163000     MOVE APPLCN-RGN-ID             OF C2000LK1                   16300000
163100       TO APPLCN-RGN-ID             OF SPLR-TBL(SUP-IDX).         16310000
163200     MOVE APPLCN-LOCN-ID            OF C2000LK1                   16320000
163300       TO APPLCN-LOCN-ID            OF SPLR-TBL(SUP-IDX).         16330000
163400     MOVE APPLCN-BLG-GR-ID          OF C2000LK1                   16340000
163500       TO APPLCN-BLG-GR-ID          OF SPLR-TBL(SUP-IDX).         16350000
163600     MOVE FUNC-ID                   OF C2000LK1                   16360000
163700       TO FUNC-ID                   OF SPLR-TBL(SUP-IDX).         16370000
163800     MOVE PROG-ID                   OF C2000LK1                   16380000
163900       TO PROG-ID                   OF SPLR-TBL(SUP-IDX).         16390000
164000     MOVE CURR-PRCSS-CY-NO          OF C2000LK1                   16400000
164100       TO PRCSS-CY-NO               OF SPLR-TBL(SUP-IDX).         16410000
164200     MOVE PROG-STRT-TMSTMP          OF C2000LK1                   16420000
164300       TO PROG-STRT-TMSTMP          OF SPLR-TBL(SUP-IDX).         16430000
164400     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16440000
164500                                    OF SPLR-TBL(SUP-IDX, 1).      16450000
164600     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16460000
164700                                    OF SPLR-TBL(SUP-IDX, 1).      16470000
164800     MOVE WS-XIRG026Y-VIEW          TO INPT-OP-DA-NM              16480000
164900                                    OF SPLR-TBL(SUP-IDX, 1).      16490000
165000     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16500000
165100                                    OF SPLR-TBL(SUP-IDX, 2).      16510000
165200     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16520000
165300                                    OF SPLR-TBL(SUP-IDX, 2).      16530000
165400     MOVE WS-XIRG027Y-VIEW          TO INPT-OP-DA-NM              16540000
165500                                    OF SPLR-TBL(SUP-IDX, 2).      16550000
165600     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16560000
165700                                    OF SPLR-TBL(SUP-IDX, 3).      16570000
165800     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16580000
165900                                    OF SPLR-TBL(SUP-IDX, 3).      16590000
166000     MOVE WS-XIRG045Y-VIEW          TO INPT-OP-DA-NM              16600000
166100                                    OF SPLR-TBL(SUP-IDX, 3).      16610000
166200     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16620000
166300                                    OF SPLR-TBL(SUP-IDX, 4).      16630000
166400     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16640000
166500                                    OF SPLR-TBL(SUP-IDX, 4).      16650000
166600     MOVE WS-UNGUIDES-LIT           TO INPT-OP-DA-NM              16660000
166700                                    OF SPLR-TBL(SUP-IDX, 4).      16670000
166800     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16680000
166900                                    OF SPLR-TBL(SUP-IDX, 5).      16690000
167000     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16700000
167100                                    OF SPLR-TBL(SUP-IDX, 5).      16710000
167200     MOVE WS-G280001O-LIT           TO INPT-OP-DA-NM              16720000
167300                                    OF SPLR-TBL(SUP-IDX, 5).      16730000
167400     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16740000
167500                                    OF SPLR-TBL(SUP-IDX, 6).      16750000
167600     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16760000
167700                                    OF SPLR-TBL(SUP-IDX, 6).      16770000
167800     MOVE WS-G280002O-LIT           TO INPT-OP-DA-NM              16780000
167900                                    OF SPLR-TBL(SUP-IDX, 6).      16790000
168000     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16800000
168100                                    OF SPLR-TBL(SUP-IDX, 7).      16810000
168200     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16820000
168300                                    OF SPLR-TBL(SUP-IDX, 7).      16830000
168400     MOVE WS-G280003O-LIT           TO INPT-OP-DA-NM              16840000
168500                                    OF SPLR-TBL(SUP-IDX, 7).      16850000
168600     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16860000
168700                                    OF SPLR-TBL(SUP-IDX, 8).      16870000
168800     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16880000
168900                                    OF SPLR-TBL(SUP-IDX, 8).      16890000
169000     MOVE WS-XIRG041Y-VIEW          TO INPT-OP-DA-NM              16900000
169100                                    OF SPLR-TBL(SUP-IDX, 8).      16910000
169200     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16920000
169300                                    OF SPLR-TBL(SUP-IDX, 9).      16930000
169400     MOVE WS-CURR-TM                TO FIL-HDR-TM                 16940000
169500                                    OF SPLR-TBL(SUP-IDX, 9).      16950000
169600     MOVE WS-XIRG046Y-VIEW          TO INPT-OP-DA-NM              16960000
169700                                    OF SPLR-TBL(SUP-IDX, 9).      16970000
169800     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                16980000
169900                                    OF SPLR-TBL(SUP-IDX, 10).     16990000
170000     MOVE WS-CURR-TM                TO FIL-HDR-TM                 17000000
170100                                    OF SPLR-TBL(SUP-IDX, 10).     17010000
170200     MOVE WS-XIRG057Y-VIEW          TO INPT-OP-DA-NM              17020000
170300                                    OF SPLR-TBL(SUP-IDX, 10).     17030000
170400     MOVE WS-CURR-DAT               TO FIL-HDR-DAT                17040000
170500                                    OF SPLR-TBL(SUP-IDX, 11).     17050000
170600     MOVE WS-CURR-TM                TO FIL-HDR-TM                 17060000
170700                                    OF SPLR-TBL(SUP-IDX, 11).     17070000
170800     MOVE WS-XIRG083Y-VIEW          TO INPT-OP-DA-NM              17080000
170900                                    OF SPLR-TBL(SUP-IDX, 11).     17090000
171000     MOVE PROG-CMMT-FREQ-NO         OF C2000LK1                   17100000
171100       TO WS-PROG-CMMT-FREQ-NO      OF WS-PREREQ-DATA(WS-SUP-IDX).17110000
171200     MOVE PROG-RETRY-NO             OF C2000LK1                   17120000
171300       TO WS-PROG-RETRY-NO          OF WS-PREREQ-DATA(WS-SUP-IDX).17130000
171400     MOVE CURR-PRCSS-CY-DAT         OF C2000LK1                   17140000
171500       TO WS-CURR-PRCSS-CY-DAT      OF WS-PREREQ-DATA(WS-SUP-IDX).17150000
171600     MOVE BILL-PER-CD1              OF C2000LK1                   17160000
171700       TO WS-BILL-PER-CD1           OF WS-PREREQ-DATA(WS-SUP-IDX).17170000
171800                                                                  17180000
171900     SET SUP-IDX    UP BY 1.                                      17190000
172000     SET WS-SUP-IDX UP BY 1.                                      17200000
172100                                                                  17210000
172200     EJECT                                                        17220000
172300***************************************************************** 17230000
172400*                1340 GET TRAITS                                * 17240000
172500*                                                               * 17250000
172600*    THIS PARAGRAPH CALLS XIRZ7000 TO GET TRAITS USED IN PGM    * 17260000
172700*                                                               * 17270000
172800*     TRAIT AGRUMENT   VALUE              TRAIT ACTIVATION VALUE* 17280000
172900*       PERF-RC35-PROCESS                     DO-RC35           * 17290000
173000*                                                               * 17300000
173100*    PARAGRAPHS CALLED: 1345 CALL XIRZ7000                      * 17310000
173200*                                                               * 17320000
173300*                                                               * 17330000
173400***************************************************************** 17340000
173500 1340-GET-TRAITS.                                                 17350000
173600                                                                  17360000
173700     INITIALIZE Z7000LK1.                                         17370000
173800     MOVE WS-TRAIT-SPLR-LEN         TO TRAIT-ID OF Z7000LK1.      17380000
173900     PERFORM 1345-CALL-XIRZ7000     THRU 1345-EXIT.               17390000
174000                                                                  17400000
174100     INITIALIZE Z7000LK1.                                         17410000
174200     MOVE WS-RC35-TRAIT-ARG          TO TRAIT-ID OF Z7000LK1.     17420000
174300     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17430000
174400     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17440000
174500                                     TO WS-TRAIT-RETURN-CD-35     17450000
174600                                                                  17460000
174700     INITIALIZE Z7000LK1.                                         17470000
174800     MOVE WS-UNVRSTY-BLK-TRAIT-ARG   TO TRAIT-ID OF Z7000LK1.     17480000
174900     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17490000
175000     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17500000
175100                                     TO WS-TRAIT-UNVRSTY-BLK.     17510000
175200     INITIALIZE Z7000LK1.                                         17520000
175300     MOVE WS-PREVIOUS-BALANCE-ARG    TO TRAIT-ID OF Z7000LK1.     17530000
175400     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17540000
175500     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17550000
175600                                     TO WS-PREVIOUS-BALANCE-CHK.  17560000
175700                                                                  17570000
175800     INITIALIZE Z7000LK1.                                         17580000
175900     MOVE WS-RESOLD-CHK-TRAIT-ARG   TO TRAIT-ID OF Z7000LK1.      17590000
176000     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17600000
176100     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17610000
176200                                     TO WS-TRAIT-RESOLD-CHK.      17620000
176300                                                                  17630000
176400     INITIALIZE Z7000LK1.                                         17640000
176500     MOVE WS-UNGUID-CHK-TRAIT-ARG   TO TRAIT-ID OF Z7000LK1.      17650000
176600     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17660000
176700     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17670000
176800                                     TO WS-TRAIT-UNGUIDE-CHK.     17680000
176900*                                                                 17690000
177000     INITIALIZE Z7000LK1.                                         17700000
177100     MOVE WS-UNGUID-CHK-TRAIT-ARG   TO TRAIT-ID OF Z7000LK1.      17710000
177200     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17720000
177300     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17730000
177400                                     TO WS-EMD-GRTR-DISC-DAT-CHK. 17740000
177500                                                                  17750000
177600     INITIALIZE Z7000LK1.                                         17760000
177700     MOVE WS-UNGUID-CHK-TRAIT-ARG   TO TRAIT-ID OF Z7000LK1.      17770000
177800     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17780000
177900     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17790000
178000                                   TO WS-EMD-LESS-CNNCT-DAT-CHK.  17800000
178100     INITIALIZE Z7000LK1.                                         17810000
178200     MOVE WS-UNGUID-CHK-TRAIT-ARG   TO TRAIT-ID OF Z7000LK1.      17820000
178300     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17830000
178400     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17840000
178500                                   TO WS-PAL-ACCOUNT-CHK.         17850000
178600     INITIALIZE Z7000LK1.                                         17860000
178700     MOVE WS-PERF-RVSD-FNL-ARG      TO TRAIT-ID OF Z7000LK1.      17870000
178800     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17880000
178900     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17890000
179000                                   TO WS-PERF-RVSD-FNL-CHK.       17900000
179100*AKMOHA2 START                                                    17910000
179200     INITIALIZE Z7000LK1.                                         17920000
179300     MOVE WS-BIL-CYC-ALGNMNT-TRAIT-ARG TO TRAIT-ID OF Z7000LK1.   17930000
179400     PERFORM 1345-CALL-XIRZ7000      THRU 1345-EXIT.              17940000
179500     MOVE TRAIT-ACTN-VAL             OF Z7000LK1                  17950000
179600                                   TO WS-TRAIT-BIL-CYC-ALGNMNT.   17960000
179700*AKMOHA2 STOP                                                     17970000
179800*                                                                 17980000
179900     INITIALIZE Z7000LK1.                                         17990000
180000                                                                  18000000
180100      EJECT                                                       18010000
180200***************************************************************** 18020000
180300*                1345-CALL-XIRZ7000                               18030000
180400*                                                                 18040000
180500*   PRIMARY FUNCTIONS                                             18050000
180600*     - CALLS XIRZ7000 TRAIT TABLE                                18060000
180700*     - RETRIEVES TRAIT VALUE FROM TRAIT TABLE.                   18070000
180800*                                                                 18080000
180900*    PARAGRAPHS CALLED:  E000-CALL-ERRORS                         18090000
181000*                                                                 18100000
181100***************************************************************** 18110000
181200 1345-CALL-XIRZ7000.                                              18120000
181300                                                                  18130000
181400     MOVE WS-PROGRAM-NAME-LIT        TO PROG-ID  OF Z7000LK1.     18140000
181500     MOVE SPLR-ID OF C2000LK1        TO SPLR-ID  OF Z7000LK1.     18150000
181600                                                                  18160000
181700     CALL PGM-XIRZ7000 USING Z7000LK1.                            18170000
181800                                                                  18180000
181900     EVALUATE RTRN-CD OF Z7000LK1                                 18190000
182000       WHEN ZEROS                                                 18200000
182100            IF  WS-TRAIT-SPLR-LEN = TRAIT-ID OF Z7000LK1          18210000
182200                SET WS-USE-3DIGIT-SPLR-TRAIT TO TRUE              18220000
182300            ELSE                                                  18230000
182400              CONTINUE                                            18240000
182500            END-IF                                                18250000
182600*                                                                 18260000
182700       WHEN OTHER                                                 18270000
182800            IF  WS-TRAIT-SPLR-LEN = TRAIT-ID OF Z7000LK1          18280000
182900                SET WS-USE-4DIGIT-SPLR-TRAIT TO TRUE              18290000
183000            ELSE                                                  18300000
183100              MOVE WS-1345 TO PROG-PAR-NO OF Z9000LK1             18310000
183200              MOVE RTRN-CD  OF Z7000LK1                           18320000
183300                   TO ERRR-CD OF E1000LK1                         18330000
183400              MOVE VW-NM    OF Z7000LK1                           18340000
183500                   TO VW-NM OF Z9000LK1                           18350000
183600              SET  ERRR-IDX            TO 1                       18360000
183700              MOVE WS-BAD-RTN-Z7000    TO                         18370000
183800                   ERRR-DISPL-FLDS(ERRR-IDX)                      18380000
183900              MOVE SQLCA-AR OF Z7000LK1                           18390000
184000                TO SQLCA-AR OF Z9000LK1                           18400000
184100              PERFORM E000-CALL-ERRORS                            18410000
184200            END-IF                                                18420000
184300      END-EVALUATE.                                               18430000
184400                                                                  18440000
184500 1345-EXIT.                                                       18450000
184600      EXIT.                                                       18460000
184700***************************************************************** 18470000
184800*                1400 CONFIRM GUIDES                            * 18480000
184900*                                                               * 18490000
185000*    THIS PARAGRAPH CALLS XIRC7000 TO CONVIRM THE GUID FILES    * 18500000
185100*                                                               * 18510000
185200*                                                               * 18520000
185300*    PARAGRAPHS CALLED: E100 CALL ERRORS                        * 18530000
185400*                                                               * 18540000
185500*                                                               * 18550000
185600***************************************************************** 18560000
185700 1400-CONFIRM-GUIDES.                                             18570000
185800                                                                  18580000
185900     MOVE SPLR-ID                     OF SPLR-TBL(SUP-IDX)        18590000
186000       TO SPLR-ID                     OF C7000LK1.                18600000
186100     MOVE WS-CURR-TMSTMP              TO PROG-STRT-TMSTMP         18610000
186200                                      OF C7000LK1.                18620000
186300     MOVE APPLCN-BLG-GR-ID            OF C2000LK1                 18630000
186400       TO APPLCN-BLG-GR-ID            OF C7000LK1.                18640000
186500*MIPS CHANGES - START                                             18650000
186600     MOVE WS-PROGRAM-NAME-LIT         TO PROG-ID                  18660000
186700                                      OF C7000LK1.                18670000
186800*MIPS CHANGES - END                                               18680000
186900                                                                  18690000
187000     CALL PGM-XIRC7000 USING C7000LK1.                            18700000
187100                                                                  18710000
187200     EVALUATE TRUE                                                18720000
187300       WHEN RTRN-CD OF C7000LK1 = ZEROS                           18730000
187400         CONTINUE                                                 18740000
187500       WHEN OTHER                                                 18750000
187600            MOVE WS-1400          TO PROG-PAR-NO                  18760000
187700                                  OF Z9000LK1                     18770000
187800            MOVE WS-XIRC014Y-VIEW TO VW-NM                        18780000
187900                                  OF Z9000LK1                     18790000
188000            MOVE CMMN-SQL         OF C7000LK1                     18800000
188100              TO ERRR-SQLCA       OF Z9000LK1                     18810000
188200            MOVE RTRN-CD          OF C7000LK1                     18820000
188300              TO ERRR-CD          OF E1000LK1                     18830000
188400            PERFORM E000-CALL-ERRORS                              18840000
188500     END-EVALUATE.                                                18850000
188600                                                                  18860000
188700     EJECT                                                        18870000
188800***************************************************************** 18880000
188900*                1500 DETERMINE REVISED FINAL                   * 18890000
189000*                                                               * 18900000
189100*    THIS PARAGRAPH WILL DETERMINE IF THE REVISED FINAL FILE    * 18910000
189200*    SHOULD BE CREATED  AND IF SO OPENS THE FILE AND CREATES    * 18920000
189300*    THE HEADER RECORD                                          * 18930000
189400*                                                               * 18940000
189500*                                                               * 18950000
189600*    PARAGRAPHS CALLED: 1510 SELECT XIRG042Y                    * 18960000
189700*                       1520 OPEN G280001O                      * 18970000
189800*                       1530 CREATE G280001O HEADER             * 18980000
189900*                       E100 CALL ERRORS                        * 18990000
190000*                                                               * 19000000
190100***************************************************************** 19010000
190200 1500-DETERMINE-REVISED-FINAL.                                    19020000
190300                                                                  19030000
190400     MOVE APPLCN-RGN-ID          OF C2000LK1                      19040000
190500     TO   APPLCN-RGN-ID          OF XIRG042Y.                     19050000
190600                                                                  19060000
190700     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         19070000
190800     MOVE ZERO                   TO WS-RETRY-CT.                  19080000
190900                                                                  19090000
191000     PERFORM 1510-SELECT-XIRG042Y                                 19100000
191100          UNTIL RESOURCE-AVAILABLE                                19110000
191200                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               19120000
191300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  19130000
191400                                                                  19140000
191500     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            19150000
191600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  19160000
191700            MOVE WS-1500          TO PROG-PAR-NO                  19170000
191800                                  OF Z9000LK1                     19180000
191900            MOVE WS-3999          TO ERRR-CD                      19190000
192000                                  OF E1000LK1                     19200000
192100            SET ERRR-IDX          TO 1                            19210000
192200            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    19220000
192300            SET ERRR-IDX          UP BY 1                         19230000
192400            MOVE WS-XIRG042Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    19240000
192500            MOVE SQLCA            TO SQLCA-AR                     19250000
192600                                  OF Z9000LK1                     19260000
192700            MOVE WS-XIRG042Y-VIEW TO VW-NM                        19270000
192800                                  OF Z9000LK1                     19280000
192900            PERFORM E000-CALL-ERRORS                              19290000
193000     END-IF.                                                      19300000
193100                                                                  19310000
193200     IF RVSD-FNL-FIL-INDR           OF XIRG042Y                   19320000
193300     = 'Y' AND WS-PERF-RVSD-FNL-CHK-YES                           19330000
193400         SET CREATE-REVISED-FINAL   TO TRUE                       19340000
193500         PERFORM 1520-OPEN-G280001O                               19350000
193600         PERFORM 1530-CREATE-G280001O-HEADER                      19360000
193700     ELSE                                                         19370000
193800         SET DO-NOT-CREATE-REVISED  TO TRUE                       19380000
193900     END-IF.                                                      19390000
194000                                                                  19400000
194100     EJECT                                                        19410000
194200***************************************************************** 19420000
194300*                   1510 SELECT XIRG042Y                        * 19430000
194400*                                                               * 19440000
194500*    THIS PARAGRAPH PERFORMS SELECTS FROM Y4DSB4 TO DETERMINE   * 19450000
194600*    IF A REVISED FINAL FILE IS TO BE GENERATED.                * 19460000
194700*                                                               * 19470000
194800*    PARAGRAPHS CALLED: E100 CALL ERRORS                        * 19480000
194900*                                                               * 19490000
195000***************************************************************** 19500000
195100 1510-SELECT-XIRG042Y.                                            19510000
195200                                                                  19520000
195300     EXEC SQL                                                     19530000
195400        INCLUDE XIRG42S0                                          19540000
195500     END-EXEC.                                                    19550000
195600                                                                  19560000
195700     EVALUATE SQLCODE OF SQLCA                                    19570000
195800       WHEN SQL-CALL-SUCCESSFUL                                   19580000
195900          SET RESOURCE-AVAILABLE TO TRUE                          19590000
196000       WHEN SQL-SYSTEM-ERROR                                      19600000
196100       WHEN SQL-DEADLOCK                                          19610000
196200          ADD 1 TO WS-RETRY-CT                                    19620000
196300       WHEN OTHER                                                 19630000
196400            MOVE WS-1510          TO PROG-PAR-NO                  19640000
196500                                  OF Z9000LK1                     19650000
196600            MOVE WS-3999          TO ERRR-CD                      19660000
196700                                  OF E1000LK1                     19670000
196800            SET ERRR-IDX          TO 1                            19680000
196900            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    19690000
197000            SET ERRR-IDX          UP BY 1                         19700000
197100            MOVE WS-XIRG042Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    19710000
197200            MOVE SQLCA            TO SQLCA-AR                     19720000
197300                                  OF Z9000LK1                     19730000
197400            MOVE WS-XIRG042Y-VIEW TO VW-NM                        19740000
197500                                  OF Z9000LK1                     19750000
197600            PERFORM E000-CALL-ERRORS                              19760000
197700     END-EVALUATE.                                                19770000
197800                                                                  19780000
197900     EJECT                                                        19790000
198000***************************************************************** 19800000
198100*                1520 OPEN G280001O                             * 19810000
198200*                                                               * 19820000
198300*    THIS PARAGRAPH OPENS THE REVISED FINAL FILE                * 19830000
198400*                                                               * 19840000
198500*    PARAGRAPHS CALLED: C000 WRITE G280001O FILE                * 19850000
198600*                       E000 CALL ERRORS                        * 19860000
198700*                                                               * 19870000
198800***************************************************************** 19880000
198900 1520-OPEN-G280001O.                                              19890000
199000                                                                  19900000
199100     SET OPEN-FILE TO TRUE.                                       19910000
199200     PERFORM C000-WRITE-G280001O-FILE.                            19920000
199300     IF STOP-PROCESS                                              19930000
199400         MOVE WS-1520            TO PROG-PAR-NO                   19940000
199500                                 OF Z9000LK1                      19950000
199600         SET ERRR-IDX            TO 1                             19960000
199700         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     19970000
199800         SET ERRR-IDX            UP BY 1                          19980000
199900         MOVE WS-OPEN-G280001O   TO ERRR-DISPL-FLDS(ERRR-IDX)     19990000
200000         PERFORM E000-CALL-ERRORS                                 20000000
200100     END-IF.                                                      20010000
200200                                                                  20020000
200300     EJECT                                                        20030000
200400***************************************************************** 20040000
200500*                1530 CREATE G280001O HEADER                    * 20050000
200600*                                                               * 20060000
200700*    THIS PARAGRAPH CREATES THE HEADER RECORD FOR THE REVISED   * 20070000
200800*    FINAL                                                      * 20080000
200900*                                                               * 20090000
201000*    PARAGRAPHS CALLED: C000 WRITE G280001O FILE                * 20100000
201100*                       E000 CALL ERRORS                        * 20110000
201200*                                                               * 20120000
201300***************************************************************** 20130000
201400 1530-CREATE-G280001O-HEADER.                                     20140000
201500                                                                  20150000
201600     MOVE SPACES                TO IRZ0001I.                      20160000
201700     SET RCD-ID-TYP OF IRZ0001I TO TRUE.                          20170000
201800     MOVE CURR-SYS-DAT          OF C2000LK1                       20180000
201900     TO   CURR-SYS-DAT          OF IRZ0001I.                      20190000
202000     MOVE CURR-SYS-TM           OF C2000LK1                       20200000
202100     TO   CURR-SYS-TM           OF IRZ0001I.                      20210000
202200     MOVE ZEROS                 TO SEQ-CNTRL-NO                   20220000
202300                                OF IRZ0001I.                      20230000
202400     MOVE PROG-ID               OF C2000LK1                       20240000
202500     TO   ORIG-PROG-ID          OF IRZ0001I.                      20250000
202600     MOVE CURR-PRCSS-CY-NO      OF C2000LK1                       20260000
202700     TO   CURR-PRCSS-CY-NO      OF IRZ0001I.                      20270000
202800     MOVE CURR-PRCSS-CY-DAT     OF C2000LK1                       20280000
202900     TO   CURR-PRCSS-CY-DAT     OF IRZ0001I.                      20290000
203000     MOVE APPLCN-LOCN-ID        OF C2000LK1                       20300000
203100     TO   APPLCN-LOCN-ID        OF IRZ0001I.                      20310000
203200     MOVE IRZ0001I              TO G280001O-OUT.                  20320000
203300                                                                  20330000
203400     SET WRITE-FILE TO TRUE.                                      20340000
203500     PERFORM C000-WRITE-G280001O-FILE.                            20350000
203600                                                                  20360000
203700     IF STOP-PROCESS                                              20370000
203800         MOVE WS-1530            TO PROG-PAR-NO                   20380000
203900                                 OF Z9000LK1                      20390000
204000         SET ERRR-IDX            TO 1                             20400000
204100         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     20410000
204200         SET ERRR-IDX            UP BY 1                          20420000
204300         MOVE WS-WRITE-G280001O  TO ERRR-DISPL-FLDS(ERRR-IDX)     20430000
204400         PERFORM E000-CALL-ERRORS                                 20440000
204500     END-IF.                                                      20450000
204600                                                                  20460000
204700     EJECT                                                        20470000
204800***************************************************************** 20480000
204900*                2000 MAIN PROCESSING                           * 20490000
205000*                                                               * 20500000
205100*    THIS PARAGRAPH PERFORMS THE FOLLOWING FUNCTIONS:           * 20510000
205200*      A) FINDS THE CURRENT SUPPLIER PREREQUISITE INFO          * 20520000
205300*      B) PREPARES THE GDF PROCESSING                           * 20530000
205400*      C) PREPARES THE GUIDING PROCESS                          * 20540000
205500*      D) DETERMINES THE LAST RUN TIME FOR THE PROGRAM/SUPPLIER * 20550000
205600*      E) DELETES THE GUIDE ERRORS IF GUIDING IS NEEDED         * 20560000
205700*      F) PROCESSES ALL TRANSMISSION ROWS FROM THE LAST EXEC    * 20570000
205800*      G) CREATE THE REVISED FINAL FILE IF NEEDED               * 20580000
205900*      H) PROCESS THE END SUPPLIER ROUTINE                      * 20590000
206000*                                                               * 20600000
206100*                                                               * 20610000
206200*    PARAGRAPHS CALLED: 2100 FIND SPLR PREREQ DATA              * 20620000
206300*                       2200 PREP GDF                           * 20630000
206400*                       2300 PREP GUIDING                       * 20640000
206500*                       2400 DETERMINE LAST RUNTIME             * 20650000
206600*                       2500 DELETE RESTART ERROR ROWS          * 20660000
206700*                       2600 PROCESS TRANSMISSION ROWS          * 20670000
206800*                       2700 CREATE REVISED FINAL REC           * 20680000
206900*                       2800 END-SUPPLIER                       * 20690000
207000*                                                               * 20700000
207100*                                                               * 20710000
207200***************************************************************** 20720000
207300                                                                  20730000
207400 2000-MAIN-PROCESSING.                                            20740000
207500                                                                  20750000
207600     PERFORM 2100-FIND-SPLR-PREREQ-DATA.                          20760000
207700                                                                  20770000
207800     PERFORM 2200-PREP-OUTPUT-FILE.                               20780000
207900                                                                  20790000
208000     PERFORM 2300-PREP-GUIDING.                                   20800000
208100                                                                  20810000
208200     PERFORM 2400-DETERMINE-LAST-RUNTIME.                         20820000
208300                                                                  20830000
208400     PERFORM 2500-DELETE-RESTART-ERROR-ROWS.                      20840000
208500                                                                  20850000
208600     PERFORM 2600-PROCESS-TRANSMISSION-ROWS.                      20860000
208700                                                                  20870000
208800     IF CREATE-REVISED-FINAL                                      20880000
208900             PERFORM 2700-CREATE-REVISED-FINAL-REC                20890000
209000     END-IF.                                                      20900000
209100                                                                  20910000
209200     PERFORM 2800-END-SUPPLIER.                                   20920000
209300                                                                  20930000
209400     EJECT                                                        20940000
209500***************************************************************** 20950000
209600*                     2100 FIND SPLR PREREQ DATA                * 20960000
209700*                                                               * 20970000
209800*    THIS PARAGRAPH WILL FIND THE PREREQUISIT INFORMATION FOR   * 20980000
209900*    THIS SUPPLIER                                              * 20990000
210000*                                                               * 21000000
210100*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 21010000
210200*                                                               * 21020000
210300*                                                               * 21030000
210400***************************************************************** 21040000
210500 2100-FIND-SPLR-PREREQ-DATA.                                      21050000
210600                                                                  21060000
210700     SET WS-SUP-IDX TO 1.                                         21070000
210800                                                                  21080000
210900     SEARCH  WS-PREREQ-DATA                                       21090000
211000         AT END                                                   21100000
211100            MOVE WS-2100           TO PROG-PAR-NO                 21110000
211200                                   OF Z9000LK1                    21120000
211300            MOVE WS-3920           TO ERRR-CD                     21130000
211400                                   OF E1000LK1                    21140000
211500            SET ERRR-IDX           TO 1                           21150000
211600            MOVE SPLR-ID           OF SPLR-TBL (SUP-IDX)          21160000
211700              TO WS-SEARCH-SPLR                                   21170000
211800            MOVE WS-SEARCH-ERRR1   TO ERRR-DISPL-FLDS(ERRR-IDX)   21180000
211900            SET ERRR-IDX           UP BY 1                        21190000
212000            MOVE WS-SEARCH-ERRR2   TO ERRR-DISPL-FLDS(ERRR-IDX)   21200000
212100            PERFORM E000-CALL-ERRORS                              21210000
212200         WHEN WS-SPLR-ID           OF WS-PREREQ-DATA (WS-SUP-IDX) 21220000
212300         =       SPLR-ID           OF SPLR-TBL (SUP-IDX)          21230000
212400             CONTINUE                                             21240000
212500     END-SEARCH.                                                  21250000
212600                                                                  21260000
212700     EJECT                                                        21270000
212800***************************************************************** 21280000
212900*                     2200 PREP OUTPUT FILE                     * 21290000
213000*                                                               * 21300000
213100*    THIS PARAGRAPH WILL DETERMINE IF THE GDF IS TO BE CREATED  * 21310000
213200*    AND IF SO, GET THE DEFALT MARKET MESSAGE AND OPEN THE      * 21320000
213300*    GDF FILE OR EMI FILE                                       * 21330000
213400*                                                               * 21340000
213500*                                                               * 21350000
213600*    PARAGRAPHS CALLED: 2210 DETERMINE CREATE GDF               * 21360000
213700*                       2220 IDENTIFY DEFALT MKT MSG            * 21370000
213800*                       2230 OPEN G280002O                      * 21380000
213900*                                                               * 21390000
214000***************************************************************** 21400000
214100 2200-PREP-OUTPUT-FILE.                                           21410000
214200                                                                  21420000
214300     PERFORM 2220-IDENTIFY-DEFALT-MKT-MSG.                        21430000
214400     PERFORM 2230-OPEN-OUTPUT-FILE.                               21440000
214500                                                                  21450000
214600     EJECT                                                        21460000
214700***************************************************************** 21470000
214800*                     2220 IDENTIFY DEFALT MKT MSG              * 21480000
214900*                                                               * 21490000
215000*    THIS PARAGRAPH WILL IDENTIFY THE MARKET MESSAGE            * 21500000
215100*                                                               * 21510000
215200*                                                               * 21520000
215300*    PARAGRAPHS CALLED: 2221 SELECT XIRG029Y                    * 21530000
215400*                       E000 CALL ERRORS                        * 21540000
215500*                                                               * 21550000
215600***************************************************************** 21560000
215700 2220-IDENTIFY-DEFALT-MKT-MSG.                                    21570000
215800                                                                  21580000
215900     MOVE SPLR-ID                   OF SPLR-TBL (SUP-IDX)         21590000
216000       TO SPLR-ID                   OF XIRG029Y.                  21600000
216100     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         21610000
216200     MOVE ZERO                   TO WS-RETRY-CT.                  21620000
216300                                                                  21630000
216400     PERFORM 2221-SELECT-XIRG029Y                                 21640000
216500          UNTIL RESOURCE-AVAILABLE                                21650000
216600                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               21660000
216700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  21670000
216800                                                                  21680000
216900     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            21690000
217000                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  21700000
217100            MOVE WS-2220          TO PROG-PAR-NO                  21710000
217200                                  OF Z9000LK1                     21720000
217300            MOVE WS-3999          TO ERRR-CD                      21730000
217400                                  OF E1000LK1                     21740000
217500            SET ERRR-IDX          TO 1                            21750000
217600            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    21760000
217700            SET ERRR-IDX          UP BY 1                         21770000
217800            MOVE WS-XIRG029Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    21780000
217900            MOVE SQLCA            TO SQLCA-AR                     21790000
218000                                  OF Z9000LK1                     21800000
218100            MOVE WS-XIRG029Y-VIEW TO VW-NM                        21810000
218200                                  OF Z9000LK1                     21820000
218300            PERFORM E000-CALL-ERRORS                              21830000
218400     END-IF.                                                      21840000
218500                                                                  21850000
218600     EJECT                                                        21860000
218700***************************************************************** 21870000
218800*                   2221 SELECT XIRG029Y                        * 21880000
218900*                                                               * 21890000
219000*    THIS PARAGRAPH PERFORMS SELECTS FROM Y4DSC1 TO RETRIEVE    * 21900000
219100*    THE DEFAULT MARKET MESSAGE.                                * 21910000
219200*                                                               * 21920000
219300*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 21930000
219400*                                                               * 21940000
219500***************************************************************** 21950000
219600 2221-SELECT-XIRG029Y.                                            21960000
219700                                                                  21970000
219800     EXEC SQL                                                     21980000
219900        INCLUDE XIRG29S0                                          21990000
220000     END-EXEC.                                                    22000000
220100                                                                  22010000
220200     EVALUATE SQLCODE OF SQLCA                                    22020000
220300       WHEN SQL-CALL-SUCCESSFUL                                   22030000
220400          SET RESOURCE-AVAILABLE TO TRUE                          22040000
220500          MOVE RCD-RTRN-CD OF XIRG029Y TO WS-FILE-SWITCH          22050000
220600       WHEN SQL-SYSTEM-ERROR                                      22060000
220700       WHEN SQL-DEADLOCK                                          22070000
220800          ADD 1 TO WS-RETRY-CT                                    22080000
220900       WHEN OTHER                                                 22090000
221000            MOVE WS-2221          TO PROG-PAR-NO                  22100000
221100                                  OF Z9000LK1                     22110000
221200            MOVE WS-3999          TO ERRR-CD                      22120000
221300                                  OF E1000LK1                     22130000
221400            SET ERRR-IDX          TO 1                            22140000
221500            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    22150000
221600            SET ERRR-IDX          UP BY 1                         22160000
221700            MOVE WS-XIRG029Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    22170000
221800            MOVE SQLCA            TO SQLCA-AR                     22180000
221900                                  OF Z9000LK1                     22190000
222000            MOVE WS-XIRG029Y-VIEW TO VW-NM                        22200000
222100                                  OF Z9000LK1                     22210000
222200            PERFORM E000-CALL-ERRORS                              22220000
222300     END-EVALUATE.                                                22230000
222400                                                                  22240000
222500     EJECT                                                        22250000
222600***************************************************************** 22260000
222700*                2230 OPEN OUTPUT FILE                          * 22270000
222800*                                                               * 22280000
222900*    THIS PARAGRAPH OPENS THE GDF CONFIRMATION FILE OR EMI FILE * 22290000
223000*                                                               * 22300000
223100*    PARAGRAPHS CALLED: C100 WRITE G280002O FILE                * 22310000
223200*                       E000 CALL ERRORS                        * 22320000
223300*                                                               * 22330000
223400***************************************************************** 22340000
223500 2230-OPEN-OUTPUT-FILE.                                           22350000
223600                                                                  22360000
223700     IF CREATE-GDF-FILE                                           22370000
223800      OR CREATE-EMI-FILE                                          22380000
223900        SET OPEN-FILE TO TRUE                                     22390000
224000        IF CREATE-GDF-FILE                                        22400000
224100           PERFORM C100-WRITE-G280002O-FILE                       22410000
224200           IF STOP-PROCESS                                        22420000
224300               MOVE WS-2230      TO PROG-PAR-NO                   22430000
224400                                       OF Z9000LK1                22440000
224500               SET ERRR-IDX      TO 1                             22450000
224600               MOVE WS-I-O-MSG   TO ERRR-DISPL-FLDS(ERRR-IDX)     22460000
224700               SET ERRR-IDX      UP BY 1                          22470000
224800               MOVE WS-OPEN-G280002O TO ERRR-DISPL-FLDS(ERRR-IDX) 22480000
224900               PERFORM E000-CALL-ERRORS                           22490000
225000           END-IF                                                 22500000
225100        ELSE                                                      22510000
225200           PERFORM C200-WRITE-G280003O-FILE                       22520000
225300           IF STOP-PROCESS                                        22530000
225400               MOVE WS-2230      TO PROG-PAR-NO                   22540000
225500                                       OF Z9000LK1                22550000
225600               SET ERRR-IDX      TO 1                             22560000
225700               MOVE WS-I-O-MSG   TO ERRR-DISPL-FLDS(ERRR-IDX)     22570000
225800               SET ERRR-IDX      UP BY 1                          22580000
225900               MOVE WS-OPEN-G280003O TO ERRR-DISPL-FLDS(ERRR-IDX) 22590000
226000               PERFORM E000-CALL-ERRORS                           22600000
226100           END-IF                                                 22610000
226200        END-IF                                                    22620000
226300     END-IF.                                                      22630000
226400                                                                  22640000
226500     EJECT                                                        22650000
226600***************************************************************** 22660000
226700*                     2300 PREP GUIDING                         * 22670000
226800*                                                               * 22680000
226900*    THIS PARAGRAPH DETERMINES IF GUIDING IS TO TAKE PLACE      * 22690000
227000*                                                               * 22700000
227100*    PARAGRAPHS CALLED: 2310 DETERMINE GUIDING                  * 22710000
227200*                       2320 INTERNAL CONTROL CHECK             * 22720000
227300*                                                               * 22730000
227400***************************************************************** 22740000
227500 2300-PREP-GUIDING.                                               22750000
227600                                                                  22760000
227700     PERFORM 2310-DETERMINE-GUIDING.                              22770000
227800                                                                  22780000
227900     IF GID-FUNC-CD OF XIRG044Y     = WS-PERFORM-LIT              22790000
228000         SET GUIDING-REQUIRED       TO TRUE                       22800000
228100     ELSE                                                         22810000
228200         SET DO-NOT-GUIDE           TO TRUE                       22820000
228300     END-IF.                                                      22830000
228400                                                                  22840000
228500     PERFORM 2320-INTERNAL-CONTROL-CHECK.                         22850000
228600                                                                  22860000
228700     EJECT                                                        22870000
228800***************************************************************** 22880000
228900*                     2310 DETERMINE GUIDING                    * 22890000
229000*                                                               * 22900000
229100*    THIS PARAGRAPH WILL DETERMINE IF GUIDING IS TO BE PERFORMED* 22910000
229200*                                                               * 22920000
229300*                                                               * 22930000
229400*    PARAGRAPHS CALLED: 2311 SELECT XIRG044Y                    * 22940000
229500*                       E000 CALL ERRORS                        * 22950000
229600*                                                               * 22960000
229700***************************************************************** 22970000
229800 2310-DETERMINE-GUIDING.                                          22980000
229900                                                                  22990000
230000     MOVE SPLR-ID                   OF SPLR-TBL (SUP-IDX)         23000000
230100       TO SPLR-ID                   OF XIRG044Y.                  23010000
230200     MOVE APPLCN-RGN-ID             OF SPLR-TBL (SUP-IDX)         23020000
230300       TO APPLCN-RGN-ID             OF XIRG044Y.                  23030000
230400     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         23040000
230500     MOVE ZERO                   TO WS-RETRY-CT.                  23050000
230600                                                                  23060000
230700     PERFORM 2311-SELECT-XIRG044Y                                 23070000
230800          UNTIL RESOURCE-AVAILABLE                                23080000
230900                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               23090000
231000                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  23100000
231100                                                                  23110000
231200     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            23120000
231300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  23130000
231400            MOVE WS-2310          TO PROG-PAR-NO                  23140000
231500                                  OF Z9000LK1                     23150000
231600            MOVE WS-3999          TO ERRR-CD                      23160000
231700                                  OF E1000LK1                     23170000
231800            SET ERRR-IDX          TO 1                            23180000
231900            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    23190000
232000            SET ERRR-IDX          UP BY 1                         23200000
232100            MOVE WS-XIRG044Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    23210000
232200            MOVE SQLCA            TO SQLCA-AR                     23220000
232300                                  OF Z9000LK1                     23230000
232400            MOVE WS-XIRG044Y-VIEW TO VW-NM                        23240000
232500                                  OF Z9000LK1                     23250000
232600            PERFORM E000-CALL-ERRORS                              23260000
232700     END-IF.                                                      23270000
232800                                                                  23280000
232900     EJECT                                                        23290000
233000***************************************************************** 23300000
233100*                   2311 SELECT XIRG044Y                        * 23310000
233200*                                                               * 23320000
233300*    THIS PARAGRAPH PERFORMS SELECTS FROM Y4DSR1 TO DETERMINE   * 23330000
233400*    IF GUIDING IS TO BE PERFORMED FOR THIS SPLR/APPLCN-RGN     * 23340000
233500*                                                               * 23350000
233600*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 23360000
233700*                                                               * 23370000
233800***************************************************************** 23380000
233900 2311-SELECT-XIRG044Y.                                            23390000
234000                                                                  23400000
234100     EXEC SQL                                                     23410000
234200        INCLUDE XIRG44S0                                          23420000
234300     END-EXEC.                                                    23430000
234400                                                                  23440000
234500     EVALUATE SQLCODE OF SQLCA                                    23450000
234600       WHEN SQL-CALL-SUCCESSFUL                                   23460000
234700          SET RESOURCE-AVAILABLE TO TRUE                          23470000
234800       WHEN SQL-SYSTEM-ERROR                                      23480000
234900       WHEN SQL-DEADLOCK                                          23490000
235000          ADD 1 TO WS-RETRY-CT                                    23500000
235100       WHEN OTHER                                                 23510000
235200            MOVE WS-2311          TO PROG-PAR-NO                  23520000
235300                                  OF Z9000LK1                     23530000
235400            MOVE WS-3999          TO ERRR-CD                      23540000
235500                                  OF E1000LK1                     23550000
235600            SET ERRR-IDX          TO 1                            23560000
235700            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    23570000
235800            SET ERRR-IDX          UP BY 1                         23580000
235900            MOVE WS-XIRG044Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    23590000
236000            MOVE SQLCA            TO SQLCA-AR                     23600000
236100                                  OF Z9000LK1                     23610000
236200            MOVE WS-XIRG044Y-VIEW TO VW-NM                        23620000
236300                                  OF Z9000LK1                     23630000
236400            PERFORM E000-CALL-ERRORS                              23640000
236500     END-EVALUATE.                                                23650000
236600                                                                  23660000
236700     EJECT                                                        23670000
236800***************************************************************** 23680000
236900*                     2320 INTERNAL CONTROL CHECK               * 23690000
237000*                                                               * 23700000
237100*    THIS PARAGRAPH WILL DO A LOGIC CHECK TO ENSURE THE FOLLOWING 23710000
237200*      A) IF WE ARE TO CREATE REVISED FINAL OUTPUT              * 23720000
237300*      B) OR WE ARE TO CREATE THE GDF OUTPUT FILE               * 23730000
237400*      C) OR WE ARE TO CREATE THE EMI OUTPUT FILE               * 23740000
237500*      D) WE NEED TO PERFORM GUIDING                            * 23750000
237600*      E) IF WE ARE NOT GUIDING THERE IS AN ERROR               * 23760000
237700*                                                               * 23770000
237800*                                                               * 23780000
237900*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 23790000
238000*                                                               * 23800000
238100*                                                               * 23810000
238200***************************************************************** 23820000
238300 2320-INTERNAL-CONTROL-CHECK.                                     23830000
238400                                                                  23840000
238500     IF CREATE-REVISED-FINAL                                      23850000
238600     OR CREATE-GDF-FILE                                           23860000
238700     OR CREATE-EMI-FILE                                           23870000
238800         IF GUIDING-REQUIRED                                      23880000
238900             CONTINUE                                             23890000
239000         ELSE                                                     23900000
239100             MOVE WS-2320           TO PROG-PAR-NO                23910000
239200                                    OF Z9000LK1                   23920000
239300             MOVE WS-3921           TO ERRR-CD                    23930000
239400                                    OF E1000LK1                   23940000
239500             PERFORM E000-CALL-ERRORS                             23950000
239600         END-IF                                                   23960000
239700     END-IF.                                                      23970000
239800                                                                  23980000
239900     EJECT                                                        23990000
240000***************************************************************** 24000000
240100*                     2400 DETERMINE LAST RUNTIME               * 24010000
240200*                                                               * 24020000
240300*    THIS PARAGRAPH DETERMINE THE LAST RUN TIME OF THE PROGRAM  * 24030000
240400*                                                               * 24040000
240500*    PARAGRAPHS CALLED: 2410 SELECT XIRG025Y                    * 24050000
240600*                       E000 CALL ERRORS                        * 24060000
240700*                                                               * 24070000
240800***************************************************************** 24080000
240900 2400-DETERMINE-LAST-RUNTIME.                                     24090000
241000                                                                  24100000
241100     MOVE SPLR-ID                   OF SPLR-TBL (SUP-IDX)         24110000
241200       TO SPLR-ID                   OF XIRG025Y.                  24120000
241300     MOVE WS-PROGRAM-NAME-LIT       TO PROG-ID                    24130000
241400                                    OF XIRG025Y.                  24140000
241500     MOVE WS-GDF-FUNCTION           TO FUNC-ID                    24150000
241600                                    OF XIRG025Y.                  24160000
241700     MOVE APPLCN-LOCN-ID            OF C2000LK1                   24170000
241800       TO APPLCN-LOCN-ID            OF XIRG025Y.                  24180000
241900     IF CREATE-EMI-FILE                                           24190000
242000        MOVE WS-G280003O-LIT TO     INPT-OP-DA-NM                 24200000
242100                                    OF XIRG025Y                   24210000
242200     ELSE                                                         24220000
242300        MOVE WS-G280002O-LIT TO     INPT-OP-DA-NM                 24230000
242400                                    OF XIRG025Y.                  24240000
242500                                                                  24250000
242600     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         24260000
242700     MOVE ZERO                   TO WS-RETRY-CT.                  24270000
242800                                                                  24280000
242900     PERFORM 2410-SELECT-XIRG025Y                                 24290000
243000          UNTIL RESOURCE-AVAILABLE                                24300000
243100                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               24310000
243200                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  24320000
243300                                                                  24330000
243400     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            24340000
243500                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  24350000
243600            MOVE WS-2400          TO PROG-PAR-NO                  24360000
243700                                  OF Z9000LK1                     24370000
243800            MOVE WS-3999          TO ERRR-CD                      24380000
243900                                  OF E1000LK1                     24390000
244000            SET ERRR-IDX          TO 1                            24400000
244100            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    24410000
244200            SET ERRR-IDX          UP BY 1                         24420000
244300            MOVE WS-XIRG025Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    24430000
244400            MOVE SQLCA            TO SQLCA-AR                     24440000
244500                                  OF Z9000LK1                     24450000
244600            MOVE WS-XIRG025Y-VIEW TO VW-NM                        24460000
244700                                  OF Z9000LK1                     24470000
244800            PERFORM E000-CALL-ERRORS                              24480000
244900     END-IF.                                                      24490000
245000                                                                  24500000
245100     EJECT                                                        24510000
245200***************************************************************** 24520000
245300*                   2410 SELECT XIRG025Y                        * 24530000
245400*                                                               * 24540000
245500*    THIS PARAGRAPH PERFORMS SELECTS FROM X4DRA3 TO DETERMINE   * 24550000
245600*    THE LAST SUCCESSFUL EXECUTION OF THIS PROGRAM              * 24560000
245700*                                                               * 24570000
245800*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 24580000
245900*                                                               * 24590000
246000***************************************************************** 24600000
246100 2410-SELECT-XIRG025Y.                                            24610000
246200                                                                  24620000
246300     EXEC SQL                                                     24630000
246400        INCLUDE XIRG25S0                                          24640000
246500     END-EXEC.                                                    24650000
246600                                                                  24660000
246700     EVALUATE SQLCODE OF SQLCA                                    24670000
246800       WHEN SQL-CALL-SUCCESSFUL                                   24680000
246900          SET RESOURCE-AVAILABLE TO TRUE                          24690000
247000          MOVE FIL-HDR-SEQ-NO OF XIRG025Y TO WS-FIL-HDR-SEQ-NO    24700000
247100       WHEN SQL-SYSTEM-ERROR                                      24710000
247200       WHEN SQL-DEADLOCK                                          24720000
247300          ADD 1 TO WS-RETRY-CT                                    24730000
247400       WHEN OTHER                                                 24740000
247500            MOVE WS-2410          TO PROG-PAR-NO                  24750000
247600                                  OF Z9000LK1                     24760000
247700            MOVE WS-3999          TO ERRR-CD                      24770000
247800                                  OF E1000LK1                     24780000
247900            SET ERRR-IDX          TO 1                            24790000
248000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    24800000
248100            SET ERRR-IDX          UP BY 1                         24810000
248200            MOVE WS-XIRG025Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    24820000
248300            MOVE SQLCA            TO SQLCA-AR                     24830000
248400                                  OF Z9000LK1                     24840000
248500            MOVE WS-XIRG025Y-VIEW TO VW-NM                        24850000
248600                                  OF Z9000LK1                     24860000
248700            PERFORM E000-CALL-ERRORS                              24870000
248800     END-EVALUATE.                                                24880000
248900                                                                  24890000
249000     EJECT                                                        24900000
249100***************************************************************** 24910000
249200*                     2500 DELETE RESTART ERROR ROWS            * 24920000
249300*                                                               * 24930000
249400*    THIS PARAGRAPH WILL DELETE THE ERROR ROWS ON A RERUN       * 24940000
249500*                                                               * 24950000
249600*                                                               * 24960000
249700*    PARAGRAPHS CALLED: 2510 DELETE XIRG046Y                    * 24970000
249800*                       E000 CALL ERRORS                        * 24980000
249900*                                                               * 24990000
250000***************************************************************** 25000000
250100 2500-DELETE-RESTART-ERROR-ROWS.                                  25010000
250200                                                                  25020000
250300     MOVE SPLR-ID                   OF SPLR-TBL (SUP-IDX)         25030000
250400       TO SPLR-ID                   OF XIRG046Y.                  25040000
250500     MOVE WS-PROGRAM-NAME-LIT       TO PROG-ID                    25050000
250600                                    OF XIRG046Y.                  25060000
250700     MOVE WS-GDF-FUNCTION           TO FUNC-ID                    25070000
250800                                    OF XIRG046Y.                  25080000
250900     MOVE PROG-END-TMSTMP           OF XIRG025Y                   25090000
251000       TO DAT-TMSTMP                OF XIRG046Y.                  25100000
251100     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         25110000
251200     MOVE ZERO                   TO WS-RETRY-CT.                  25120000
251300                                                                  25130000
251400     PERFORM 2510-DELETE-XIRG046Y                                 25140000
251500          UNTIL RESOURCE-AVAILABLE                                25150000
251600                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               25160000
251700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  25170000
251800                                                                  25180000
251900     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            25190000
252000                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  25200000
252100            MOVE WS-2500          TO PROG-PAR-NO                  25210000
252200                                  OF Z9000LK1                     25220000
252300            MOVE WS-3999          TO ERRR-CD                      25230000
252400                                  OF E1000LK1                     25240000
252500            SET ERRR-IDX          TO 1                            25250000
252600            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    25260000
252700            SET ERRR-IDX          UP BY 1                         25270000
252800            MOVE WS-XIRG046Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    25280000
252900            MOVE SQLCA            TO SQLCA-AR                     25290000
253000                                  OF Z9000LK1                     25300000
253100            MOVE WS-XIRG046Y-VIEW TO VW-NM                        25310000
253200                                  OF Z9000LK1                     25320000
253300            PERFORM E000-CALL-ERRORS                              25330000
253400     END-IF.                                                      25340000
253500                                                                  25350000
253600     EJECT                                                        25360000
253700***************************************************************** 25370000
253800*                   2510 DELETE XIRG046Y                        * 25380000
253900*                                                               * 25390000
254000*    THIS PARAGRAPH PERFORMS A DELETE OF ALL ROWS ON THE ERROR  * 25400000
254100*    REPOSITORY THAT ARE GREATER THAN THE LAST SUCCESSFUL RUN   * 25410000
254200*    OF XIRG2800.                                               * 25420000
254300*                                                               * 25430000
254400*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 25440000
254500*                       A100 COMMIT DATABASE                    * 25450000
254600*                                                               * 25460000
254700***************************************************************** 25470000
254800 2510-DELETE-XIRG046Y.                                            25480000
254900                                                                  25490000
255000     EXEC SQL                                                     25500000
255100        INCLUDE XIRG46D0                                          25510000
255200     END-EXEC.                                                    25520000
255300                                                                  25530000
255400     EVALUATE SQLCODE OF SQLCA                                    25540000
255500       WHEN SQL-CALL-SUCCESSFUL                                   25550000
255600          ADD SQLERRD (3)       TO WS-XIRG046Y-DELETE-CT          25560000
255700          SET RESOURCE-AVAILABLE TO TRUE                          25570000
255800          PERFORM A100-COMMIT-DATABASE                            25580000
255900       WHEN SQL-ROW-NOT-FOUND                                     25590000
256000          SET RESOURCE-AVAILABLE TO TRUE                          25600000
256100       WHEN SQL-SYSTEM-ERROR                                      25610000
256200       WHEN SQL-DEADLOCK                                          25620000
256300          ADD 1 TO WS-RETRY-CT                                    25630000
256400       WHEN OTHER                                                 25640000
256500            MOVE WS-2510          TO PROG-PAR-NO                  25650000
256600                                  OF Z9000LK1                     25660000
256700            MOVE WS-3999          TO ERRR-CD                      25670000
256800                                  OF E1000LK1                     25680000
256900            SET ERRR-IDX          TO 1                            25690000
257000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    25700000
257100            SET ERRR-IDX          UP BY 1                         25710000
257200            MOVE WS-XIRG046Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    25720000
257300            MOVE SQLCA            TO SQLCA-AR                     25730000
257400                                  OF Z9000LK1                     25740000
257500            MOVE WS-XIRG046Y-VIEW TO VW-NM                        25750000
257600                                  OF Z9000LK1                     25760000
257700            PERFORM E000-CALL-ERRORS                              25770000
257800     END-EVALUATE.                                                25780000
257900                                                                  25790000
258000     EJECT                                                        25800000
258100***************************************************************** 25810000
258200*                     2600 PROCESS TRANSMISSION ROWS            * 25820000
258300*                                                               * 25830000
258400*    THIS PARAGRAPH CONTROLS THE PROCESSING OF THE TRANSMISSIONS* 25840000
258500*                                                               * 25850000
258600*                                                               * 25860000
258700*    PARAGRAPHS CALLED: 2610 DECLARE OPEN XIRG026Y              * 25870000
258800*                       2620 FETCH XIRG026Y                     * 25880000
258900*                       B000 DECLARE OPEN XIRG027Y              * 25890000
259000*                       B100 FETCH XIRG027Y                     * 25900000
259100*                       2630 PROCESS INVOICES                   * 25910000
259200*                       B200 CLOSE XIRG027Y                     * 25920000
259300*                       D000 PROCESS XIRG045Y                   * 25930000
259400*                       2640 CREATE ID0400                      * 25940000
259500*                       2650 UPDATE XIRG026Y                    * 25950000
259600*                       2660 CLOSE XIRG026Y                     * 25960000
259700*                                                               * 25970000
259800*                                                               * 25980000
259900***************************************************************** 25990000
260000 2600-PROCESS-TRANSMISSION-ROWS.                                  26000000
260100                                                                  26010000
260200     INITIALIZE WS-TRANS-LEVEL-AREAS                              26020000
260300                                                                  26030000
260400     SET TBLX TO 1.                                               26040000
260500     SET XIRG026Y-FIRST-FETCH-ON TO TRUE.                         26050000
260600                                                                  26060000
260700     PERFORM 2610-DECLARE-OPEN-XIRG026Y.                          26070000
260800                                                                  26080000
260900     PERFORM 2620-FETCH-XIRG026Y.                                 26090000
261000                                                                  26100000
261100     PERFORM UNTIL NO-MORE-XIRG026Y-ROWS                          26110000
261200         PERFORM B700-SELECT-XIRG022Y                             26120000
261300         PERFORM B000-DECLARE-OPEN-XIRG027Y                       26130000
261400         PERFORM B100-FETCH-XIRG027Y                              26140000
261500         IF NO-MORE-XIRG027Y-ROWS                                 26150000
261600             PERFORM 2680-PROCESS-AUA2-NULL-ROWS                  26160000
261700         ELSE                                                     26170000
261800             PERFORM UNTIL NO-MORE-XIRG027Y-ROWS                  26180000
261900                 PERFORM 2630-PROCESS-INVOICES                    26190000
262000             END-PERFORM                                          26200000
262100                                                                  26210000
262200             IF CREATE-GDF-FILE                                   26220000
262300                 PERFORM 2670-RETRIEVE-AUA2-INFO                  26230000
262400             END-IF                                               26240000
262500                                                                  26250000
262600             IF CREATE-EMI-FILE                                   26260000
262700              AND WS-TOT-REC-CT > 0                               26270000
262800                PERFORM A400-PACK-TRLR                            26280000
262900                MOVE ZEROS TO WS-TOT-REV                          26290000
263000                              WS-TOT-REC-CT                       26300000
263100             END-IF                                               26310000
263200                                                                  26320000
263300         END-IF                                                   26330000
263400                                                                  26340000
263500         PERFORM B200-CLOSE-XIRG027Y                              26350000
263600         PERFORM D000-PROCESS-XIRG045Y                            26360000
263700         IF CREATE-GDF-FILE                                       26370000
263800             PERFORM 2640-CREATE-ID0400                           26380000
263900         END-IF                                                   26390000
264000         PERFORM 2620-FETCH-XIRG026Y                              26400000
264100         INITIALIZE WS-TRANS-LEVEL-AREAS                          26410000
264200     END-PERFORM.                                                 26420000
264300                                                                  26430000
264400     PERFORM 2660-CLOSE-XIRG026Y.                                 26440000
264500                                                                  26450000
264600     PERFORM A000-TIMESTAMP.                                      26460000
264700                                                                  26470000
264800********                                                          26480000
264900**** 950302-70   MIKE LAW   11/22/95                              26490000
265000***       NOW BRING BACK EACH TABLED TRNMSN-TMSTMP AND SEQ-NO     26500000
265100**        AND UPDATE THE AUA4 TABLE                               26510000
265200*                                                                 26520000
265300                                                                  26530000
265400     SET TBLX TO 1.                                               26540000
265500     SET MORE-TRANSMISSIONS TO TRUE.                              26550000
265600                                                                  26560000
265700     PERFORM 2650-UPDATE-XIRG026Y                                 26570000
265800         UNTIL NO-MORE-TRANSMISSIONS.                             26580000
265900                                                                  26590000
266000     EJECT                                                        26600000
266100***************************************************************** 26610000
266200*                     2610 DECLARE OPEN XIRG026Y                * 26620000
266300*                                                               * 26630000
266400*    THIS PARAGRAPH WILL DECLARE AND OPEN THE Z4AUA4 CURSOR     * 26640000
266500*                                                               * 26650000
266600*                                                               * 26660000
266700*    PARAGRAPHS CALLED: 2611 OPEN XIRG026Y                      * 26670000
266800*                       E000 CALL ERRORS                        * 26680000
266900*                                                               * 26690000
267000***************************************************************** 26700000
267100 2610-DECLARE-OPEN-XIRG026Y.                                      26710000
267200                                                                  26720000
267300     MOVE SPLR-ID                 OF SPLR-TBL (SUP-IDX)           26730000
267400       TO SPLR-ID                 OF XIRG026Y.                    26740000
267500                                                                  26750000
267600     MOVE WS-DEFAULT-TMSTMP       TO ASSN-COMPLN-TMSTMP           26760000
267700                                  OF XIRG026Y.                    26770000
267800     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        26780000
267900     MOVE ZERO                    TO WS-RETRY-CT.                 26790000
268000                                                                  26800000
268100     PERFORM 2611-OPEN-XIRG026Y                                   26810000
268200          UNTIL RESOURCE-AVAILABLE                                26820000
268300                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                26830000
268400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  26840000
268500                                                                  26850000
268600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            26860000
268700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  26870000
268800            MOVE WS-2610          TO PROG-PAR-NO                  26880000
268900                                  OF Z9000LK1                     26890000
269000            MOVE WS-3999          TO ERRR-CD                      26900000
269100                                  OF E1000LK1                     26910000
269200            SET ERRR-IDX          TO 1                            26920000
269300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    26930000
269400            SET ERRR-IDX          UP BY 1                         26940000
269500            MOVE WS-XIRG026Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    26950000
269600            MOVE SQLCA            TO SQLCA-AR                     26960000
269700                                  OF Z9000LK1                     26970000
269800            MOVE WS-XIRG026Y-VIEW TO VW-NM                        26980000
269900                                  OF Z9000LK1                     26990000
270000            PERFORM E000-CALL-ERRORS                              27000000
270100     END-IF.                                                      27010000
270200                                                                  27020000
270300     EJECT                                                        27030000
270400***************************************************************** 27040000
270500*                     2611 OPEN XIRG026Y                        * 27050000
270600*                                                               * 27060000
270700*    THIS PARAGRAPH DECLARES AND OPENS THE CURSOR FOR Z4AUA4    * 27070000
270800*                                                               * 27080000
270900*                                                               * 27090000
271000*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 27100000
271100*                                                               * 27110000
271200*                                                               * 27120000
271300***************************************************************** 27130000
271400 2611-OPEN-XIRG026Y.                                              27140000
271500                                                                  27150000
271600     EXEC SQL                                                     27160000
271700          INCLUDE XIRG26C0                                        27170000
271800     END-EXEC.                                                    27180000
271900                                                                  27190000
272000     EXEC SQL                                                     27200000
272100          INCLUDE XIRG26O0                                        27210000
272200     END-EXEC.                                                    27220000
272300                                                                  27230000
272400     EVALUATE SQLCODE OF SQLCA                                    27240000
272500       WHEN SQL-CALL-SUCCESSFUL                                   27250000
272600          SET RESOURCE-AVAILABLE TO TRUE                          27260000
272700       WHEN SQL-SYSTEM-ERROR                                      27270000
272800       WHEN SQL-DEADLOCK                                          27280000
272900          ADD 1 TO WS-RETRY-CT                                    27290000
273000       WHEN OTHER                                                 27300000
273100            MOVE WS-2611          TO PROG-PAR-NO                  27310000
273200                                  OF Z9000LK1                     27320000
273300            MOVE WS-3999          TO ERRR-CD                      27330000
273400                                  OF E1000LK1                     27340000
273500            SET ERRR-IDX          TO 1                            27350000
273600            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    27360000
273700            SET ERRR-IDX          UP BY 1                         27370000
273800            MOVE WS-XIRG026Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    27380000
273900            MOVE SQLCA            TO SQLCA-AR                     27390000
274000                                  OF Z9000LK1                     27400000
274100            MOVE WS-XIRG026Y-VIEW TO VW-NM                        27410000
274200                                  OF Z9000LK1                     27420000
274300            PERFORM E000-CALL-ERRORS                              27430000
274400      END-EVALUATE.                                               27440000
274500     EJECT                                                        27450000
274600***************************************************************** 27460000
274700*                     2620 FETCH XIRG026Y                       * 27470000
274800*                                                               * 27480000
274900*    THIS PARAGRAPH WILL FETCH THE ROWS FROM Z4AUA4             * 27490000
275000*                                                               * 27500000
275100*                                                               * 27510000
275200*    PARAGRAPHS CALLED: 2621 FETCH XIRG026Y ENTRY               * 27520000
275300*                       E000 CALL ERRORS                        * 27530000
275400*                                                               * 27540000
275500***************************************************************** 27550000
275600 2620-FETCH-XIRG026Y.                                             27560000
275700                                                                  27570000
275800     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        27580000
275900     MOVE ZERO                    TO WS-RETRY-CT.                 27590000
276000                                                                  27600000
276100     PERFORM 2621-FETCH-XIRG026Y-ENTRY                            27610000
276200          UNTIL RESOURCE-AVAILABLE                                27620000
276300                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                27630000
276400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  27640000
276500                                                                  27650000
276600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            27660000
276700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  27670000
276800            MOVE WS-2620          TO PROG-PAR-NO                  27680000
276900                                  OF Z9000LK1                     27690000
277000            MOVE WS-3999          TO ERRR-CD                      27700000
277100                                  OF E1000LK1                     27710000
277200            SET ERRR-IDX          TO 1                            27720000
277300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    27730000
277400            SET ERRR-IDX          UP BY 1                         27740000
277500            MOVE WS-XIRG026Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    27750000
277600            MOVE SQLCA            TO SQLCA-AR                     27760000
277700                                  OF Z9000LK1                     27770000
277800            MOVE WS-XIRG026Y-VIEW TO VW-NM                        27780000
277900                                  OF Z9000LK1                     27790000
278000            PERFORM E000-CALL-ERRORS                              27800000
278100     END-IF.                                                      27810000
278200                                                                  27820000
278300     EJECT                                                        27830000
278400***************************************************************** 27840000
278500*                     2621 FETCH XIRG026Y ENTRY                 * 27850000
278600*                                                               * 27860000
278700*    THIS PARAGRAPH WILL FETCH THE ENTRY FROM THE AUA4 TABLE    * 27870000
278800*                                                               * 27880000
278900*                                                               * 27890000
279000*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 27900000
279100*                                                               * 27910000
279200*                                                               * 27920000
279300***************************************************************** 27930000
279400 2621-FETCH-XIRG026Y-ENTRY.                                       27940000
279500                                                                  27950000
279600     EXEC SQL                                                     27960000
279700          INCLUDE XIRG26F0                                        27970000
279800     END-EXEC.                                                    27980000
279900                                                                  27990000
280000     EVALUATE SQLCODE                                             28000000
280100       WHEN SQL-CALL-SUCCESSFUL                                   28010000
280200          SET RESOURCE-AVAILABLE TO TRUE                          28020000
280300          SET MORE-XIRG026Y-ROWS TO TRUE                          28030000
280400          SET XIRG026Y-FIRST-FETCH-OFF TO TRUE                    28040000
280500          ADD +1                 TO WS-XIRG026Y-SELECT-CT         28050000
280600**********                                                        28060000
280700***** 950203-70  MIKE LAW  11/22/95                               28070000
280800***              STORE THE TMSTMP AND SEQ-NO IN WORKING STORAGE   28080000
280900**               FROM XIRG026Y AND DELETE EVERY ENTRY ON THE AUA7 28090000
281000**               TABLE THAT = STORED XIRG026Y ENTRIES             28100000
281100*                                                                 28110000
281200          MOVE TRMSN-TMSTMP OF XIRG026Y TO WS-TBL-TMSTMP(TBLX)    28120000
281300          MOVE TRMSN-SEQ-NO OF XIRG026Y TO WS-TBL-SEQ-NO(TBLX)    28130000
281400          SET TBLX UP BY 1                                        28140000
281500          IF TBLX > WS-MAX-TBLX                                   28150000
281600             MOVE WS-3870        TO ERRR-CD OF E1000LK1           28160000
281700             DISPLAY 'OVERFLOW OF TRANSMISSION INTERNAL TABLE'    28170000
281800             PERFORM E000-CALL-ERRORS                             28180000
281900          END-IF                                                  28190000
282000                                                                  28200000
282100          PERFORM 2622-DELETE-AUA7                                28210000
282200                                                                  28220000
282300       WHEN SQL-SYSTEM-ERROR                                      28230000
282400       WHEN SQL-DEADLOCK                                          28240000
282500          ADD 1 TO WS-RETRY-CT                                    28250000
282600                                                                  28260000
282700       WHEN SQL-ROW-NOT-FOUND                                     28270000
282800          SET RESOURCE-AVAILABLE TO TRUE                          28280000
282900          SET NO-MORE-XIRG026Y-ROWS TO TRUE                       28290000
283000                                                                  28300000
283100          IF XIRG026Y-FIRST-FETCH-ON                              28310000
283200             MOVE WS-2621        TO PROG-PAR-NO                   28320000
283300                                   OF Z9000LK1                    28330000
283400             MOVE WS-3924        TO ERRR-CD                       28340000
283500                                   OF E1000LK1                    28350000
283600             SET ERRR-IDX        TO 1                             28360000
283700             MOVE WS-NO-ENTRY-AUA4 TO ERRR-DISPL-FLDS(ERRR-IDX)   28370000
283800             SET ERRR-IDX        UP BY 1                          28380000
283900             MOVE WS-XIRG026Y-MSG TO ERRR-DISPL-FLDS(ERRR-IDX)    28390000
284000             MOVE SQLCA          TO SQLCA-AR                      28400000
284100                                   OF Z9000LK1                    28410000
284200             MOVE WS-XIRG026Y-VIEW TO VW-NM                       28420000
284300                                   OF Z9000LK1                    28430000
284400             PERFORM E000-CALL-ERRORS                             28440000
284500          END-IF                                                  28450000
284600                                                                  28460000
284700       WHEN OTHER                                                 28470000
284800            MOVE WS-2621          TO PROG-PAR-NO                  28480000
284900                                  OF Z9000LK1                     28490000
285000            MOVE WS-3999          TO ERRR-CD                      28500000
285100                                  OF E1000LK1                     28510000
285200            SET ERRR-IDX          TO 1                            28520000
285300            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    28530000
285400            SET ERRR-IDX          UP BY 1                         28540000
285500            MOVE WS-XIRG026Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    28550000
285600            MOVE SQLCA            TO SQLCA-AR                     28560000
285700                                  OF Z9000LK1                     28570000
285800            MOVE WS-XIRG026Y-VIEW TO VW-NM                        28580000
285900                                  OF Z9000LK1                     28590000
286000            PERFORM E000-CALL-ERRORS                              28600000
286100      END-EVALUATE.                                               28610000
286200     EJECT                                                        28620000
286300                                                                  28630000
286400***************************************************************** 28640000
286500*                   2622 DELETE AUA7                            * 28650000
286600*                                                               * 28660000
286700*    THIS PARAGRAPH PERFORMS A DELETE OF ALL ROWS ON THE AUA7   * 28670000
286800*    TABLE THAT ARE = SPLR-ID, TRNMSN-TMSTMP, TRNMSN-SEQ-NO     * 28680000
286900*    OF XIRG026Y.                                               * 28690000
287000*                                                               * 28700000
287100*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 28710000
287200*                       A100 COMMIT DATABASE                    * 28720000
287300*                                                               * 28730000
287400***************************************************************** 28740000
287500 2622-DELETE-AUA7.                                                28750000
287600                                                                  28760000
287700     MOVE SPLR-ID OF SPLR-TBL (SUP-IDX)                           28770000
287800             TO SPLR-ID OF XIRG045Y.                              28780000
287900     MOVE TRMSN-TMSTMP OF XIRG026Y                                28790000
288000             TO TRMSN-TMSTMP OF XIRG045Y.                         28800000
288100     MOVE TRMSN-SEQ-NO OF XIRG026Y                                28810000
288200             TO TRMSN-SEQ-NO OF XIRG045Y.                         28820000
288300                                                                  28830000
288400     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         28840000
288500     MOVE ZERO                   TO WS-RETRY-CT.                  28850000
288600                                                                  28860000
288700     PERFORM 2623-DELETE-XIRG045Y                                 28870000
288800          UNTIL RESOURCE-AVAILABLE                                28880000
288900                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               28890000
289000                                  OF WS-PREREQ-DATA (WS-SUP-IDX). 28900000
289100                                                                  28910000
289200     EJECT                                                        28920000
289300                                                                  28930000
289400***************************************************************** 28940000
289500*                   2623 DELETE XIRG045Y                        * 28950000
289600*                                                               * 28960000
289700*    THIS PARAGRAPH PERFORMS A DELETE OF ALL ROWS ON THE AUA7   * 28970000
289800*    TABLE THAT ARE = SPLR-ID, TRNMSN-TMSTMP, TRNMSN-SEQ-NO     * 28980000
289900*    OF XIRG026Y.                                               * 28990000
290000*                                                               * 29000000
290100*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 29010000
290200*                       A100 COMMIT DATABASE                    * 29020000
290300*                                                               * 29030000
290400***************************************************************** 29040000
290500 2623-DELETE-XIRG045Y.                                            29050000
290600                                                                  29060000
290700     EXEC SQL                                                     29070000
290800        INCLUDE XIRG45D0                                          29080000
290900     END-EXEC.                                                    29090000
291000                                                                  29100000
291100     EVALUATE SQLCODE OF SQLCA                                    29110000
291200       WHEN SQL-CALL-SUCCESSFUL                                   29120000
291300          SET RESOURCE-AVAILABLE TO TRUE                          29130000
291400          PERFORM A100-COMMIT-DATABASE                            29140000
291500       WHEN SQL-ROW-NOT-FOUND                                     29150000
291600          SET RESOURCE-AVAILABLE TO TRUE                          29160000
291700       WHEN SQL-SYSTEM-ERROR                                      29170000
291800       WHEN SQL-DEADLOCK                                          29180000
291900          ADD 1 TO WS-RETRY-CT                                    29190000
292000       WHEN OTHER                                                 29200000
292100            MOVE WS-2623          TO PROG-PAR-NO                  29210000
292200                                  OF Z9000LK1                     29220000
292300            MOVE WS-3999          TO ERRR-CD                      29230000
292400                                  OF E1000LK1                     29240000
292500            SET ERRR-IDX          TO 1                            29250000
292600            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    29260000
292700            SET ERRR-IDX          UP BY 1                         29270000
292800            MOVE WS-XIRG045Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    29280000
292900            MOVE SQLCA            TO SQLCA-AR                     29290000
293000                                  OF Z9000LK1                     29300000
293100            MOVE WS-XIRG045Y-VIEW TO VW-NM                        29310000
293200                                  OF Z9000LK1                     29320000
293300            PERFORM E000-CALL-ERRORS                              29330000
293400     END-EVALUATE.                                                29340000
293500                                                                  29350000
293600     EJECT                                                        29360000
293700***************************************************************** 29370000
293800*                     2630 PROCESS INVOICES                     * 29380000
293900*                                                               * 29390000
294000*    THIS PARAGRAPH PROCESS THE INVOICES ASSOCIATED WITH THE    * 29400000
294100*    TRANSMISSION                                               * 29410000
294200*      A) CHECKS FOR AN OB-ID CHANGE                            * 29420000
294300*      B) ATTEMPTS TO GUIDE THE ACCOUNT                         * 29430000
294400*      C) CREATES THE REVISED FINAL FOR ASSOCIATED ACCOUNTS     * 29440000
294500*      D) CREATES THE GDF                                       * 29450000
294600*      E) ACCUMULATES THE AUA7 FIGURES                          * 29460000
294700*      F) CHECKS THE COMMIT FREQUENCY                           * 29470000
294800*      G) GETS THE NEXT Z8USA INVOICE                           * 29480000
294900*    NOTE: WITH 998019 RELEASE CODE WAS PUT IN TO CALL          * 29490000
295000*          XIRG2810 AND UPON RETURN THE ERROR CODE IS           * 29500000
295100*          EVALUATED FOR RC0035 AND IF TRUE THEN THE            * 29510000
295200*          ASSOC-CD IS RESET TO UNGUIDED SINCE RESTRICTED       * 29520000
295300*          ACCOUNTS ARE USUALLY CONNECTED ACCOUNTS, BUT         * 29530000
295400*          RESTRICTED ACCOUNTS NEED TO ACT LIKE UNGUIDED        * 29540000
295500*          ACCOUNTS TO GET DATA TO THE ERROR-TABLE.             * 29550000
295600*                                                               * 29560000
295700*    PARAGRAPHS CALLED: D000 PROCESS XIRG045Y                   * 29570000
295800*                       2631 ATTEMPT TO GUIDE                   * 29580000
295900*                       2632 CREATE REVISED FINAL REC           * 29590000
296000*                       2633 NEXT EXPECTED BILL DAT             * 29600000
296100*                       2634 PROCESS GUIDED ACCOUNT             * 29610000
296200*                       2635 CREATE 495101                      * 29620000
296300*                       2636 CHECK FOR IDB ACCOUNT              * 29630000
296400*                       2637 PROCESS UNGUIDED ACCOUNT           * 29640000
296500*                       A200 CREATE ID0300                      * 29650000
296600*                       2639 ACCUMULATE UNPURCHASED             * 29660000
296700*                       2638 ACCUMULATE PURCHASED               * 29670000
296800*                       A100 COMMIT DATABASE                    * 29680000
296900*                       B100 FETCH XIRG027Y                     * 29690000
297000*                       263W ATTEMPT TO GUIDE                   * 29700000
297100*                       263X SET EXPECTED BILL DAT XIRG036Y     * 29710000
297200*                       263Y NEXT EXPECTED BILL DAT             * 29720000
297300*                       263Z PROCESS ICE ACCOUNT                * 29730000
297400*                                                               * 29740000
297500***************************************************************** 29750000
297600 2630-PROCESS-INVOICES.                                           29760000
297700                                                                  29770000
297800*        CHECK FOR AN OBID/RAO CHANGE                             29780000
297900                                                                  29790000
298000     IF EXCH-MSG-OBLGTN-ID        OF XIRG027Y =                   29800000
298100        WS-EXCH-MSG-OBLGTN-ID                                     29810000
298200     AND                                                          29820000
298300        BILL-ACCTG-OFC-CD         OF XIRG027Y =                   29830000
298400        WS-BILL-ACCTG-OFC-CD                                      29840000
298500            CONTINUE                                              29850000
298600        ELSE                                                      29860000
298700            IF WS-EXCH-MSG-OBLGTN-ID = SPACES                     29870000
298800            AND WS-BILL-ACCTG-OFC-CD = SPACES                     29880000
298900                MOVE EXCH-MSG-OBLGTN-ID OF XIRG027Y               29890000
299000                  TO WS-EXCH-MSG-OBLGTN-ID                        29900000
299100                MOVE BILL-ACCTG-OFC-CD  OF XIRG027Y               29910000
299200                  TO WS-BILL-ACCTG-OFC-CD                         29920000
299300                IF CREATE-EMI-FILE                                29930000
299400                   SET CREATE-HDR TO TRUE                         29940000
299500                END-IF                                            29950000
299600            ELSE                                                  29960000
299700                IF CREATE-EMI-FILE                                29970000
299800                AND BILL-ACCTG-OFC-CD OF XIRG027Y NOT =           29980000
299900                                 WS-BILL-ACCTG-OFC-CD             29990000
300000                   SET CREATE-TRLR TO TRUE                        30000000
300100                END-IF                                            30010000
300200                                                                  30020000
300300                PERFORM D000-PROCESS-XIRG045Y                     30030000
300400                MOVE EXCH-MSG-OBLGTN-ID OF XIRG027Y               30040000
300500                  TO WS-EXCH-MSG-OBLGTN-ID                        30050000
300600                MOVE BILL-ACCTG-OFC-CD  OF XIRG027Y               30060000
300700                  TO WS-BILL-ACCTG-OFC-CD                         30070000
300800                                                                  30080000
300900            END-IF                                                30090000
301000     END-IF.                                                      30100000
301100                                                                  30110000
301200*        DETERMINE IF DUPLICATE                                   30120000
301300                                                                  30130000
301400     PERFORM 263G-CHECK-FOR-DUPLICATES.                           30140000
301500                                                                  30150000
301600*        ATTEMPT TO GUIDE THE ACCOUNT                             30160000
301700                                                                  30170000
301800     SET NO-GUIDE-FOUND TO TRUE.                                  30180000
301900     IF GUIDING-REQUIRED                                          30190000
302000      AND NO-DUPLICATES                                           30200000
302100         PERFORM 2631-ATTEMPT-TO-GUIDE                            30210000
302200     END-IF.                                                      30220000
302300                                                                  30230000
302400*        PERFORM RETURN CODE 35 PROCESSING FOR SELECTED SUPPLIERS 30240000
302500     IF WS-DO-RC35                                                30250000
302600        INITIALIZE G2810LK1                                       30260000
302700        IF ASSOCIATED                                             30270000
302800           IF INV-BLG-TYP-CD OF XIRG027Y NOT = WS-EIGHT           30280000
302900              IF TOT-REV-AMT OF XIRG027Y <= 0                     30290000
303000                 CONTINUE                                         30300000
303100              ELSE                                                30310000
303200                 PERFORM 263I-RESTRICTED-ACCOUNT-CHECK            30320000
303300              END-IF                                              30330000
303400           END-IF                                                 30340000
303500        END-IF                                                    30350000
303600     END-IF                                                       30360000
303700                                                                  30370000
303800*        PERFORM RETURN UNIVERSITY BLOCK PROCESSING               30380000
303900     IF WS-UNVRSTY-BLK-YES AND                                    30390000
303910        BILL-ACCTG-OFC-CD OF XIRG027Y NOT EQUAL TO WS-CTX         30391000
304000       IF ASSOCIATED                                              30400000
304100        PERFORM 263M-UNVRSTY-BLK-ACCT-CHECK                       30410000
304200       END-IF                                                     30420000
304300     END-IF                                                       30430000
304400                                                                  30440000
304500*        PERFORM PREVIOUS BALANCE CHECKING                        30450000
304600     IF WS-PREVIOUS-BAL-YES                                       30460000
304700       IF ASSOCIATED                                              30470000
304800          IF TOT-REV-AMT OF XIRG027Y <= 0                         30480000
304900             CONTINUE                                             30490000
305000          ELSE                                                    30500000
305100             PERFORM 263N-PREVIOUS-BALANCE-CHECK                  30510000
305200          END-IF                                                  30520000
305300       END-IF                                                     30530000
305400     END-IF                                                       30540000
305500                                                                  30550000
305600*        CREATE THE REVISED FINAL FOR ASSOCIATED ACCOUNTS         30560000
305700                                                                  30570000
305800                                                                  30580000
305900     IF CREATE-REVISED-FINAL                                      30590000
306000         IF ASSOCIATED                                            30600000
306100             IF SPLR-PROD-STAT-CD OF V1010LK1 = WS-FINAL-LIT      30610000
306200                  IF APPLCN-BLG-GR-ID OF V1010LK1 = WS-LEGACY     30620000
306300                  OR WS-ICE                                       30630000
306400                     PERFORM 2632-CREATE-REVISED-FINAL-REC        30640000
306500                  END-IF                                          30650000
306600                     PERFORM 2690-REVISED-FINAL-INSERT            30660000
306700             END-IF                                               30670000
306800         END-IF                                                   30680000
306900     END-IF.                                                      30690000
307000*                                                                 30700000
307100* AKMOHA2 START R140515                                           30710000
307200* PERFORM NEW BILL CYCLE ALIGNMENT PROCESS FOR ICE ACCOUNTS       30720000
307300                                                                  30730000
307400     IF WS-DO-BILL-CYCL-ALGNMNT                                   30740000
307500        PERFORM 263W-ATTEMPT-TO-GUIDE                             30750000
307600        PERFORM 263X-SET-EXPECTED-BILL-DAT                        30760000
307700        IF BILL-CY-ALGN-DAT OF G2820LK1 = WS-DEFAULT-DAT          30770000
307800          PERFORM 263Z-PROCESS-ICE-ACCOUNT                        30780000
307900        ELSE                                                      30790000
308000          PERFORM 263Y-NEXT-EXPECTED-BILL-DAT                     30800000
308100          PERFORM 263Z-PROCESS-ICE-ACCOUNT                        30810000
308200        END-IF                                                    30820000
308300     END-IF.                                                      30830000
308400                                                                  30840000
308500* AKMOHA2 STOP                                                    30850000
308600                                                                  30860000
308700*        CREATE THE GDF FILE AND UPDATE THE APPROPRIATE ACCOUNTS  30870000
308800                                                                  30880000
308900     IF CREATE-GDF-FILE                                           30890000
309000       IF ASSOCIATED                                              30900000
309100           PERFORM 2633-NEXT-EXPECTED-BILL-DAT                    30910000
309200           PERFORM 2634-PROCESS-GUIDED-ACCOUNT                    30920000
309300           PERFORM 2636-CHECK-FOR-IDB-ACCOUNT                     30930000
309400           IF RTRN-CD OF Z4000LK1 = ZEROS                         30940000
309500               PERFORM 2635-CREATE-495101                         30950000
309600           ELSE                                                   30960000
309700               PERFORM 263E-SELECT-XIRG046Y                       30970000
309800               PERFORM A600-CREATE-GDF-015121                     30980000
309900           END-IF                                                 30990000
310000       ELSE                                                       31000000
310100           PERFORM 2637-PROCESS-UNGUIDED-ACCOUNT                  31010000
310200       END-IF                                                     31020000
310300     END-IF.                                                      31030000
310400                                                                  31040000
310500*        CREATE THE EMI FILE AND UPDATE THE APPROPRIATE ACCOUNTS  31050000
310600                                                                  31060000
310700     IF CREATE-EMI-FILE                                           31070000
310800       IF ASSOCIATED                                              31080000
310900           PERFORM 2633-NEXT-EXPECTED-BILL-DAT                    31090000
311000           PERFORM 2634-PROCESS-GUIDED-ACCOUNT                    31100000
311100       ELSE                                                       31110000
311200           PERFORM 2637-PROCESS-UNGUIDED-ACCOUNT                  31120000
311300       END-IF                                                     31130000
311400     END-IF.                                                      31140000
311500                                                                  31150000
311600     IF CREATE-RECS-FILE                                          31160000
311700        IF ASSOCIATED                                             31170000
311800           PERFORM 2633-NEXT-EXPECTED-BILL-DAT                    31180000
311900           PERFORM 2634-PROCESS-GUIDED-ACCOUNT                    31190000
312000        ELSE                                                      31200000
312100           PERFORM 2637-PROCESS-UNGUIDED-ACCOUNT                  31210000
312200        END-IF                                                    31220000
312300     END-IF.                                                      31230000
312400                                                                  31240000
312500     IF CREATE-NULL-FILE                                          31250000
312600        IF ASSOCIATED                                             31260000
312700           PERFORM 2633-NEXT-EXPECTED-BILL-DAT                    31270000
312800           PERFORM 2634-PROCESS-GUIDED-ACCOUNT                    31280000
312900        ELSE                                                      31290000
313000           PERFORM 2637-PROCESS-UNGUIDED-ACCOUNT                  31300000
313100        END-IF                                                    31310000
313200     END-IF.                                                      31320000
313300*        ACCUMULATE THE AUA7 FIGURES                              31330000
313400                                                                  31340000
313500     IF GUIDING-REQUIRED                                          31350000
313600      AND (CREATE-GDF-FILE OR CREATE-EMI-FILE OR CREATE-NULL-FILE)31360000
313700       AND NOT-ASSOCIATED                                         31370000
313800         PERFORM 2639-ACCUMULATE-UNPURCHASED                      31380000
313900     ELSE                                                         31390000
314000         PERFORM 2638-ACCUMULATE-PURCHASED                        31400000
314100     END-IF.                                                      31410000
314200                                                                  31420000
314300*        CHECK THE COMMIT FREQUENCY                               31430000
314400                                                                  31440000
314500     ADD 1                        TO WS-CMMT-FREQ-CT              31450000
314600     IF WS-CMMT-FREQ-CT >= WS-PROG-CMMT-FREQ-NO                   31460000
314700                           OF WS-PREREQ-DATA (WS-SUP-IDX)         31470000
314800         PERFORM A100-COMMIT-DATABASE                             31480000
314900         MOVE ZEROS TO WS-CMMT-FREQ-CT                            31490000
315000     END-IF.                                                      31500000
315100*        GET THE NEXT Z8USA1 INVOICE                              31510000
315200     PERFORM B100-FETCH-XIRG027Y.                                 31520000
315300                                                                  31530000
315400     EJECT                                                        31540000
315500***************************************************************** 31550000
315600*                     263G CHECK FOR DUPLICATES                 * 31560000
315700*                                                               * 31570000
315800*    THIS SELECTS OFF OF THE JOIN VIEW XIRG057Y                 * 31580000
315900*    ERROR REPOSITORY (XY4DSA2T) AND XREF TO ERRORS (XY4DSC6T)  * 31590000
316000*    TO DETERMINE IF THERE ARE ANY DUPLICATE INVOICES           * 31600000
316100*                                                               * 31610000
316200*                                                               * 31620000
316300*    PARAGRAPHS CALLED:                                         * 31630000
316400*                                                               * 31640000
316500***************************************************************** 31650000
316600 263G-CHECK-FOR-DUPLICATES.                                       31660000
316700                                                                  31670000
316800      MOVE SPLR-ID OF SPLR-TBL (SUP-IDX)                          31680000
316900              TO SPLR-ID OF XIRG057Y.                             31690000
317000                                                                  31700000
317100      MOVE WS-PROGRAM-NAME-LIT                                    31710000
317200              TO PROG-ID OF XIRG057Y.                             31720000
317300                                                                  31730000
317400      MOVE USG-ID OF XIRG027Y                                     31740000
317500              TO TRNSCTN-ID OF XIRG057Y.                          31750000
317600                                                                  31760000
317700     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         31770000
317800     MOVE ZERO                   TO WS-RETRY-CT.                  31780000
317900                                                                  31790000
318000     PERFORM 263H-SELECT-XIRG057Y                                 31800000
318100          UNTIL RESOURCE-AVAILABLE                                31810000
318200                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               31820000
318300                                OF WS-PREREQ-DATA (WS-SUP-IDX).   31830000
318400                                                                  31840000
318500     EJECT                                                        31850000
318600***************************************************************** 31860000
318700*                     263H SELCET XIRG057Y                      * 31870000
318800*                                                               * 31880000
318900*    THIS SELECTS OFF OF THE JOIN VIEW XIRG057Y                 * 31890000
319000*                                                               * 31900000
319100***************************************************************** 31910000
319200 263H-SELECT-XIRG057Y.                                            31920000
319300     EXEC SQL                                                     31930000
319400        INCLUDE XIRG57S0                                          31940000
319500     END-EXEC.                                                    31950000
319600                                                                  31960000
319700     EVALUATE SQLCODE OF SQLCA                                    31970000
319800       WHEN SQL-CALL-SUCCESSFUL                                   31980000
319900          SET RESOURCE-AVAILABLE TO TRUE                          31990000
320000          SET DUPLICATE-INVOICE TO TRUE                           32000000
320100          ADD +1 TO WS-XIRG057Y-SELECT-CT                         32010000
320200       WHEN SQL-ROW-NOT-FOUND                                     32020000
320300          SET RESOURCE-AVAILABLE TO TRUE                          32030000
320400          SET NO-DUPLICATES TO TRUE                               32040000
320500       WHEN SQL-SYSTEM-ERROR                                      32050000
320600       WHEN SQL-DEADLOCK                                          32060000
320700          ADD 1 TO WS-RETRY-CT                                    32070000
320800       WHEN OTHER                                                 32080000
320900            MOVE WS-263H          TO PROG-PAR-NO                  32090000
321000                                  OF Z9000LK1                     32100000
321100            MOVE WS-3999          TO ERRR-CD                      32110000
321200                                  OF E1000LK1                     32120000
321300            SET ERRR-IDX          TO 1                            32130000
321400            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    32140000
321500            SET ERRR-IDX          UP BY 1                         32150000
321600            MOVE WS-XIRG057Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    32160000
321700            MOVE SQLCA            TO SQLCA-AR                     32170000
321800                                  OF Z9000LK1                     32180000
321900            MOVE WS-XIRG057Y-VIEW TO VW-NM                        32190000
322000                                  OF Z9000LK1                     32200000
322100            PERFORM E000-CALL-ERRORS                              32210000
322200     END-EVALUATE.                                                32220000
322300     EJECT                                                        32230000
322400***************************************************************** 32240000
322500*      263I RESTRICTED ACCOUNT CHECK                            * 32250000
322600*                                                               * 32260000
322700*                                                               * 32270000
322800*                                                               * 32280000
322900***************************************************************** 32290000
323000 263I-RESTRICTED-ACCOUNT-CHECK.                                   32300000
323100                                                                  32310000
323200     MOVE PROG-RETRY-NO OF C2000LK1 TO                            32320000
323300          PROG-RETRY-NO OF G2810LK1                               32330000
323400     MOVE EXCH-MSG-BLG-NO OF V1010LK1 TO                          32340000
323500          EXCH-MSG-BLG-NO OF G2810LK1                             32350000
323600     MOVE TOT-REV-AMT OF XIRG027Y TO                              32360000
323700          TOT-REV-AMT OF G2810LK1                                 32370000
323800     MOVE TOT-MSG-NO OF XIRG027Y TO                               32380000
323900          TOT-MSG-NO OF G2810LK1                                  32390000
324000     MOVE EXCH-MSG-ERLY-DAT OF XIRG027Y TO                        32400000
324100          EXCH-MSG-ERLY-DAT OF G2810LK1                           32410000
324200     MOVE SPLR-ID OF XIRG027Y TO                                  32420000
324300          SPLR-ID OF G2810LK1                                     32430000
324400     MOVE USG-ID OF XIRG027Y TO                                   32440000
324500          USG-ID OF G2810LK1                                      32450000
324600     MOVE APPLCN-LOCN-ID OF C2000LK1 TO                           32460000
324700          APPLCN-LOCN-ID OF G2810LK1                              32470000
324800                                                                  32480000
324900     CALL 'XIRG2810' USING G2810LK1                               32490000
325000                                                                  32500000
325100                                                                  32510000
325200     EVALUATE TRUE                                                32520000
325300         WHEN RTRN-CD OF G2810LK1 = ZEROES                        32530000
325400           IF RESTRICTED-ACCOUNT                                  32540000
325500              MOVE EXCH-MSG-BLG-NO  OF G2810LK1                   32550000
325600                TO ERRR-DA          OF E1000LK1                   32560000
325700              MOVE USG-ID           OF XIRG027Y                   32570000
325800                TO TRNSCTN-ID       OF E1000LK1                   32580000
325900              MOVE USG-SEQ-NO       OF XIRG027Y                   32590000
326000                TO TRNSCTN-SEQ-NO   OF E1000LK1                   32600000
326100              MOVE ERRR-CD          OF G2810LK1                   32610000
326200                TO ERRR-CD          OF E1000LK1                   32620000
326300              PERFORM E000-CALL-ERRORS                            32630000
326400           END-IF                                                 32640000
326500         WHEN OTHER                                               32650000
326600            MOVE WS-263I TO PROG-PAR-NO OF Z9000LK1               32660000
326700            SET ERRR-IDX TO 1                                     32670000
326800            MOVE ERRR-DA OF G2810LK1 TO ERRR-DISPL-FLDS(ERRR-IDX) 32680000
326900            MOVE RTRN-CD OF G2810LK1 TO ERRR-CD OF E1000LK1       32690000
327000            MOVE CMMN-SQLCA OF G2810LK1 TO                        32700000
327100                 CMMN-SQLCA OF Z9000LK1                           32710000
327200            PERFORM E000-CALL-ERRORS                              32720000
327300         END-EVALUATE.                                            32730000
327400         IF RESTRICTED-ACCOUNT                                    32740000
327500            SET NOT-ASSOCIATED TO TRUE.                           32750000
327600                                                                  32760000
327700     EJECT                                                        32770000
327800***************************************************************** 32780000
327900*                     2631 ATTEMPT TO GUIDE                     * 32790000
328000*                                                               * 32800000
328100*    THIS PARAGRAPH WILL CALL XIRV1010 TO ATTEMPT TO GUIDE      * 32810000
328200*    THIS INVOICE                                               * 32820000
328300*                                                               * 32830000
328400* AFTER GUIDING CHECK FOR RESOLD ACCT FOR CARRIERS THAT DO NOT    32840000
328500* CREATE A GDF OR EMI FILE, CREATE ERROR ON DSA2, THIS RECORD     32850000
328600* IS NOW CONSIDERED "UN-ASSOCIATED".                              32860000
328700*                                                                 32870000
328800* AFTER GUIDING CHECK FOR NAM-ADDR-NOT-FND FOR ALL CARRIERS.      32880000
328900* THIS RECORD NEEDS TO BE PUT ON DSA2. THIS RECORD IS CONSIDERED  32890000
329000* "ASSOCIATED".                                                   32900000
329100*                                                               * 32910000
329200*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 32920000
329300*                                                               * 32930000
329400***************************************************************** 32940000
329500 2631-ATTEMPT-TO-GUIDE.                                           32950000
329600                                                                  32960000
329700     MOVE SPACES TO V1010LK1.                                     32970000
329800     MOVE EXCH-MSG-BLG-NO OF XIRG027Y                             32980000
329900       TO EXCH-MSG-BLG-NO OF V1010LK1.                            32990000
330000     MOVE EXCH-MSG-CUST-CD OF XIRG027Y                            33000000
330100       TO EXCH-MSG-CUST-CD OF V1010LK1.                           33010000
330200     MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                          33020000
330300       TO MSG-GID-AUTO-NO-ID OF V1010LK1.                         33030000
330400     MOVE EXCH-MSG-ERLY-DAT OF XIRG027Y                           33040000
330500       TO DAT-OF-RCD        OF V1010LK1.                          33050000
330600     MOVE INV-BLG-TYP-CD OF XIRG027Y                              33060000
330700       TO ASSN-PRCSS-TYP OF V1010LK1.                             33070000
330800     MOVE WS-PROG-RETRY-NO OF WS-PREREQ-DATA(WS-SUP-IDX)          33080000
330900       TO PROG-RETRY-NO OF V1010LK1.                              33090000
330901                                                                  33090100
330902***************************************************************** 33090200
330903* CHANGES TO IDENTIFY MIXED ACCOUNTS AND SWITCH APPLCN-BLG-GR-ID* 33090300
330904* FROM LEGACY TO MIXED BEFORE CALL TO XIRV1010, SO TO POINT     * 33090400
330905* TO MIXED GUIDES.                                              * 33090500
330906***************************************************************** 33090600
330907                                                                  33090700
330910     IF BILL-ACCTG-OFC-CD OF XIRG027Y EQUAL TO WS-CTX             33091000
330911        MOVE WS-MIXED                                             33091100
330912          TO APPLCN-BLG-GR-ID    OF V1010LK1                      33091200
330913             APPLCN-BLG-GR-ID    OF C4000LK1                      33091300
330920     ELSE                                                         33092000
331000        MOVE APPLCN-BLG-GR-ID    OF C2000LK1                      33100000
331100          TO APPLCN-BLG-GR-ID    OF V1010LK1                      33110000
331110     END-IF.                                                      33111000
331200                                                                  33120000
331300     CALL PGM-XIRV1010 USING V1010LK1,                            33130000
331400                             C4000LK1.                            33140000
331500                                                                  33150000
331600       IF NXT-BILL-DAT OF V1010LK1 = SPACES                       33160000
331700           MOVE WS-DEFAULT-DAT                                    33170000
331800             TO NXT-BILL-DAT OF V1010LK1                          33180000
331900       END-IF.                                                    33190000
331901                                                                  33190100
331902***************************************************************** 33190200
331903* AFTER CALL TO XIRV1010 IDENTIFY MIXED ACCOUNTS AND SWITCH BACK* 33190300
331904* APPLCN-BLG-GR-ID FROM MIXED TO LEGACY, XIRG2800 STILL RUNS    * 33190400
331905* UNDER APPLCN-BLG-GR-ID = LEGACY AND RUN CONTROLS WILL BE UPDA-* 33190500
331906* TED APPLCN-BLG-GR-ID = LEGACY                                 * 33190600
331907***************************************************************** 33190700
331910       IF BILL-ACCTG-OFC-CD OF XIRG027Y EQUAL TO WS-CTX           33191000
331920          MOVE APPLCN-BLG-GR-ID    OF C2000LK1                    33192000
331930            TO APPLCN-BLG-GR-ID    OF C4000LK1                    33193000
331940       END-IF.                                                    33194000
332000                                                                  33200000
332100     EVALUATE TRUE                                                33210000
332200       WHEN RTRN-CD OF V1010LK1 = ZEROES                          33220000
332300         CONTINUE                                                 33230000
332400       WHEN OTHER                                                 33240000
332500            MOVE WS-2631          TO PROG-PAR-NO                  33250000
332600                                  OF Z9000LK1                     33260000
332700            SET ERRR-IDX          TO 1                            33270000
332800            MOVE WS-V1010-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    33280000
332900            MOVE RTRN-CD          OF V1010LK1                     33290000
333000              TO ERRR-CD          OF E1000LK1                     33300000
333100            MOVE CMMN-SQLCA       OF V1010LK1                     33310000
333200              TO CMMN-SQLCA       OF Z9000LK1                     33320000
333300            PERFORM E000-CALL-ERRORS                              33330000
333400     END-EVALUATE.                                                33340000
333500                                                                  33350000
333600*                                                                 33360000
333700* WHEN NAME-ADD-NOT-FND:                                          33370000
333800* THIS IS THE NUMBER USED TO DO A LOOK UP ON                      33380000
333900* THE BILLING NAME & ADDRESS TABLE                                33390000
334000* THIS IS WHAT 0718 USES FOR GUIDING INVOICES.                    33400000
334100* R981008 IS BEING IMPLEMENTED FOR ONLY 0718                      33410000
334200* THESE  ARE RECORD ERRORS                                        33420000
334300     EVALUATE TRUE                                                33430000
334400                                                                  33440000
334500       WHEN NAME-ADDR-NOT-FND                                     33450000
334600            MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                   33460000
334700              TO ERRR-DA          OF E1000LK1                     33470000
334800            MOVE USG-ID           OF XIRG027Y                     33480000
334900              TO TRNSCTN-ID       OF E1000LK1                     33490000
335000            MOVE USG-SEQ-NO       OF XIRG027Y                     33500000
335100              TO TRNSCTN-SEQ-NO   OF E1000LK1                     33510000
335200            MOVE ASSOC-CD         OF V1010LK1                     33520000
335300              TO ERRR-CD          OF E1000LK1                     33530000
335400            PERFORM E000-CALL-ERRORS                              33540000
335500       WHEN RESOLD-ACCOUNT                                        33550000
335600            IF WS-RESOLD-CHK-YES AND                              33560000
335610               BILL-ACCTG-OFC-CD OF XIRG027Y NOT EQUAL TO WS-CTX  33561000
335700              MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                 33570000
335800                TO ERRR-DA          OF E1000LK1                   33580000
335900              MOVE USG-ID           OF XIRG027Y                   33590000
336000                TO TRNSCTN-ID       OF E1000LK1                   33600000
336100              MOVE USG-SEQ-NO       OF XIRG027Y                   33610000
336200                TO TRNSCTN-SEQ-NO   OF E1000LK1                   33620000
336300              MOVE ASSOC-CD         OF V1010LK1                   33630000
336400                TO ERRR-CD          OF E1000LK1                   33640000
336500              PERFORM E000-CALL-ERRORS                            33650000
336600            END-IF                                                33660000
336700       WHEN NO-GUIDE-FOUND                                        33670000
336800            IF WS-UNGUIDE-CHK-YES                                 33680000
336900              MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                 33690000
337000                TO ERRR-DA          OF E1000LK1                   33700000
337100              MOVE USG-ID           OF XIRG027Y                   33710000
337200                TO TRNSCTN-ID       OF E1000LK1                   33720000
337300              MOVE USG-SEQ-NO       OF XIRG027Y                   33730000
337400                TO TRNSCTN-SEQ-NO   OF E1000LK1                   33740000
337500              MOVE ASSOC-CD         OF V1010LK1                   33750000
337600                TO ERRR-CD          OF E1000LK1                   33760000
337700              PERFORM E000-CALL-ERRORS                            33770000
337800            END-IF                                                33780000
337900       WHEN EMD-GRTR-DISC-DAT                                     33790000
338000            IF WS-GRTR-DISC-DAT-YES                               33800000
338100            MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                   33810000
338200                TO ERRR-DA          OF E1000LK1                   33820000
338300              MOVE USG-ID           OF XIRG027Y                   33830000
338400                TO TRNSCTN-ID       OF E1000LK1                   33840000
338500              MOVE USG-SEQ-NO       OF XIRG027Y                   33850000
338600               TO TRNSCTN-SEQ-NO   OF E1000LK1                    33860000
338700              MOVE ASSOC-CD         OF V1010LK1                   33870000
338800                TO ERRR-CD          OF E1000LK1                   33880000
338900              PERFORM E000-CALL-ERRORS                            33890000
339000           END-IF                                                 33900000
339100       WHEN EMD-LESS-CNNCT-DAT                                    33910000
339200            IF WS-LESS-CNNCT-DAT-YES                              33920000
339300              MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                 33930000
339400                TO ERRR-DA          OF E1000LK1                   33940000
339500              MOVE USG-ID           OF XIRG027Y                   33950000
339600                TO TRNSCTN-ID       OF E1000LK1                   33960000
339700              MOVE USG-SEQ-NO       OF XIRG027Y                   33970000
339800                TO TRNSCTN-SEQ-NO   OF E1000LK1                   33980000
339900              MOVE ASSOC-CD         OF V1010LK1                   33990000
340000                TO ERRR-CD          OF E1000LK1                   34000000
340100              PERFORM E000-CALL-ERRORS                            34010000
340200            END-IF                                                34020000
340300       WHEN PAL-ACCOUNT                                           34030000
340400            IF WS-PAL-ACCOUNT-YES AND                             34040000
340410               BILL-ACCTG-OFC-CD OF XIRG027Y NOT EQUAL TO WS-CTX  34041000
340500              MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                 34050000
340600                TO ERRR-DA          OF E1000LK1                   34060000
340700              MOVE USG-ID           OF XIRG027Y                   34070000
340800                TO TRNSCTN-ID       OF E1000LK1                   34080000
340900              MOVE USG-SEQ-NO       OF XIRG027Y                   34090000
341000                TO TRNSCTN-SEQ-NO   OF E1000LK1                   34100000
341100              MOVE ASSOC-CD         OF V1010LK1                   34110000
341200                TO ERRR-CD          OF E1000LK1                   34120000
341300              PERFORM E000-CALL-ERRORS                            34130000
341400            END-IF                                                34140000
341500     END-EVALUATE.                                                34150000
341600                                                                  34160000
341700     IF CREATE-NULL-FILE                                          34170000
341800         EVALUATE TRUE                                            34180000
341900*          WHEN RESOLD-ACCOUNT, EMD-GRTR-DISC-DAT                 34190000
342000*               EMD-LESS-CNNCT-DAT, PAL-ACCOUNT                   34200000
342100           WHEN NO-GUIDE-FOUND                                    34210000
342200           WHEN EMD-GRTR-DISC-DAT                                 34220000
342300           WHEN EMD-LESS-CNNCT-DAT                                34230000
342400           WHEN PAL-ACCOUNT                                       34240000
342500                SET NOT-ASSOCIATED TO TRUE                        34250000
342600           WHEN OTHER                                             34260000
342700                SET ASSOCIATED TO TRUE                            34270000
342800         END-EVALUATE                                             34280000
342900     END-IF.                                                      34290000
343000     EJECT                                                        34300000
343100***************************************************************** 34310000
343200*                     2632 CREATE REVISED FINAL REC             * 34320000
343300*                                                               * 34330000
343400*    THIS PARAGRAPH WILL CREATE THE REVISED FINAL DETAIL RECORD * 34340000
343500*                                                               * 34350000
343600*    PARAGRAPHS CALLED: C000 WRITE G280001O FILE                * 34360000
343700*                       E000 CALL ERRORS                        * 34370000
343800*                                                               * 34380000
343900***************************************************************** 34390000
344000 2632-CREATE-REVISED-FINAL-REC.                                   34400000
344100     MOVE SPACES TO IRU0003I.                                     34410000
344200     MOVE 'IRU003' TO IRU0003I.                                   34420000
344300     MOVE CUST-BLG-ACCT-ID        OF V1010LK1                     34430000
344400       TO CUST-BLG-ACCT-ID        OF IRU0003I.                    34440000
344500     MOVE APPLCN-BLG-GR-ID        OF V1010LK1                     34450000
344600       TO APPLCN-BLG-GR-ID        OF IRU0003I.                    34460000
344700     MOVE SPLR-INTRNL-SER-ID      OF V1010LK1                     34470000
344800       TO SPLR-INTRNL-SER-ID      OF IRU0003I.                    34480000
344900     MOVE SPLR-PROD-STAT-CD       OF V1010LK1                     34490000
345000       TO SPLR-PROD-STAT-CD       OF IRU0003I.                    34500000
345100     MOVE SPLR-PROD-TYP-CD        OF V1010LK1                     34510000
345200       TO SPLR-PROD-TYP-CD        OF IRU0003I.                    34520000
345300     MOVE PROD-CNNCT-DAT          OF V1010LK1                     34530000
345400       TO SPLR-PROD-CNNCT-DAT     OF IRU0003I.                    34540000
345500     MOVE PROD-DISC-DAT           OF V1010LK1                     34550000
345600       TO SPLR-PROD-DISC-DAT      OF IRU0003I.                    34560000
345700     MOVE IRU0003I                TO G280001O-OUT.                34570000
345800     SET WRITE-FILE               TO TRUE.                        34580000
345900     PERFORM C000-WRITE-G280001O-FILE.                            34590000
346000     IF STOP-PROCESS                                              34600000
346100         MOVE WS-2632            TO PROG-PAR-NO                   34610000
346200                                 OF Z9000LK1                      34620000
346300         SET ERRR-IDX            TO 1                             34630000
346400         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     34640000
346500         SET ERRR-IDX            UP BY 1                          34650000
346600         MOVE WS-WRITE-G280001O  TO ERRR-DISPL-FLDS(ERRR-IDX)     34660000
346700         PERFORM E000-CALL-ERRORS                                 34670000
346800     END-IF.                                                      34680000
346900                                                                  34690000
347000     EJECT                                                        34700000
347100***************************************************************** 34710000
347200*                     2633 NEXT EXPECTED BILL DAT               * 34720000
347300*                                                               * 34730000
347400*    THIS PARAGRAPH WILL CALL XIRZ1010 TO CALCULATE THE NEXT    * 34740000
347500*    EXPECTED BILL DATE                                         * 34750000
347600*                                                               * 34760000
347700*                                                               * 34770000
347800*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 34780000
347900*                                                               * 34790000
348000*                                                               * 34800000
348100***************************************************************** 34810000
348200 2633-NEXT-EXPECTED-BILL-DAT.                                     34820000
348300     MOVE SPACES                  TO Z1010LK1.                    34830000
348400     MOVE SPLR-PROD-STAT-CD       OF V1010LK1                     34840000
348500       TO SPLR-PROD-STAT-CD       OF Z1010LK1.                    34850000
348600     MOVE PROD-DISC-DAT           OF V1010LK1                     34860000
348700       TO PROD-DISC-DAT           OF Z1010LK1.                    34870000
348800     MOVE NXT-BILL-DAT            OF V1010LK1                     34880000
348900       TO V1010-NXT-BILL-DAT      OF Z1010LK1.                    34890000
349000     MOVE BILL-PER-CD             OF V1010LK1                     34900000
349100       TO BILL-PER-CD             OF Z1010LK1.                    34910000
349200     MOVE EXCH-MSG-BLLD-DAT       OF XIRG027Y                     34920000
349300       TO SUM21-BLG-DAT           OF Z1010LK1.                    34930000
349400     MOVE WS-PROG-RETRY-NO        OF WS-PREREQ-DATA(WS-SUP-IDX)   34940000
349500       TO PROG-RETRY-NO           OF Z1010LK1.                    34950000
349600     MOVE WS-CURR-PRCSS-CY-DAT    OF WS-PREREQ-DATA(WS-SUP-IDX)   34960000
349700       TO RCPT-DAT                OF Z1010LK1.                    34970000
349800     MOVE WS-BILL-PER-CD1         OF WS-PREREQ-DATA(WS-SUP-IDX)   34980000
349900       TO BILL-PER-CD1            OF Z1010LK1.                    34990000
350000                                                                  35000000
350100                                                                  35010000
350200     CALL PGM-XIRZ1010 USING Z1010LK1,                            35020000
350300                             C4000LK1.                            35030000
350400     EVALUATE TRUE                                                35040000
350500       WHEN RTRN-CD OF Z1010LK1 = ZEROES                          35050000
350600         CONTINUE                                                 35060000
350700       WHEN OTHER                                                 35070000
350800            MOVE WS-2633          TO PROG-PAR-NO                  35080000
350900                                  OF Z9000LK1                     35090000
351000            SET ERRR-IDX          TO 1                            35100000
351100            MOVE WS-Z1010-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    35110000
351200            MOVE RTRN-CD          OF Z1010LK1                     35120000
351300              TO ERRR-CD          OF E1000LK1                     35130000
351400            MOVE SQLCA-AR         OF Z1010LK1                     35140000
351500              TO CMMN-SQLCA       OF Z9000LK1                     35150000
351600            PERFORM E000-CALL-ERRORS                              35160000
351700     END-EVALUATE.                                                35170000
351800     EJECT                                                        35180000
351900***************************************************************** 35190000
352000*                     2634 PROCESS GUIDED ACCOUNT               * 35200000
352100*                                                               * 35210000
352200*    THIS PARAGRAPH WILL UPDATE THE INITIAL ASSOCIATION TIME    * 35220000
352300*    STAMP AND THE EXPECTED BILL DATE ON THE INVOICE Z8USA1     * 35230000
352400*                                                               * 35240000
352500*    PARAGRAPHS CALLED: B300 UPDATE XIRG027Y                    * 35250000
352600*                       E000 CALL ERRORS                        * 35260000
352700*                                                               * 35270000
352800***************************************************************** 35280000
352900 2634-PROCESS-GUIDED-ACCOUNT.                                     35290000
353000                                                                  35300000
353100     PERFORM A000-TIMESTAMP.                                      35310000
353200                                                                  35320000
353300     MOVE DB2-FMAT-DAT-TMSTMP                                     35330000
353400       TO INIT-ASSN-TMSTMP        OF XIRG027Y.                    35340000
353500     MOVE Z1010-NXT-BILL-DAT      OF Z1010LK1                     35350000
353600       TO GID-EXPTD-BILL-DAT      OF XIRG027Y.                    35360000
353700                                                                  35370000
353710     IF GID-EXPTD-BILL-DAT OF XIRG027Y(6:2) = WS-02-LIT           35371000
353720        AND GID-EXPTD-BILL-DAT OF XIRG027Y(9:2) = WS-29-LIT       35372000
353730        PERFORM V100-VLDT-DATE-NON-LEAP-YR                        35373000
353740     END-IF                                                       35374000
353750                                                                  35375000
353800     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        35380000
353900     MOVE ZERO                    TO WS-RETRY-CT.                 35390000
354000                                                                  35400000
354100     PERFORM B300-UPDATE-XIRG027Y                                 35410000
354200          UNTIL RESOURCE-AVAILABLE                                35420000
354300                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               35430000
354400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  35440000
354500                                                                  35450000
354600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            35460000
354700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  35470000
354800            MOVE WS-2634          TO PROG-PAR-NO                  35480000
354900                                  OF Z9000LK1                     35490000
355000            MOVE WS-3999          TO ERRR-CD                      35500000
355100                                  OF E1000LK1                     35510000
355200            SET ERRR-IDX          TO 1                            35520000
355300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    35530000
355400            SET ERRR-IDX          UP BY 1                         35540000
355500            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    35550000
355600            MOVE SQLCA            TO SQLCA-AR                     35560000
355700                                  OF Z9000LK1                     35570000
355800            MOVE WS-XIRG027Y-VIEW TO VW-NM                        35580000
355900                                  OF Z9000LK1                     35590000
356000            PERFORM E000-CALL-ERRORS                              35600000
356100     END-IF.                                                      35610000
356200                                                                  35620000
356300     EJECT                                                        35630000
356400***************************************************************** 35640000
356500*                     2635 CREATE 495101                        * 35650000
356600*                                                               * 35660000
356700*    THIS PARAGRAPH WILL CREATE THE INVOICE ADVICE RECORD       * 35670000
356800*                                                               * 35680000
356900*                                                               * 35690000
357000*    PARAGRAPHS CALLED: 263A DETERMINE MKTG MSG                 * 35700000
357100*                       B800 SELECT XIRG041Y                    * 35710000
357200*                       C100 WRITE G280002O FILE                * 35720000
357300*                       E000 CALL ERRORS                        * 35730000
357400*                                                               * 35740000
357500***************************************************************** 35750000
357600 2635-CREATE-495101.                                              35760000
357700                                                                  35770000
357800     PERFORM 263A-DETERMINE-MKTG-MSG.                             35780000
357900                                                                  35790000
358000     PERFORM B800-SELECT-XIRG041Y.                                35800000
358100     MOVE EXCH-MSG-INTFC-DA       OF XIRG041Y                     35810000
358200       TO E015121-LAYOUT.                                         35820000
358300                                                                  35830000
358400     MOVE SPACES                  TO E495101.                     35840000
358500     MOVE '495101'                TO SRT-RCD-TYP                  35850000
358600                                  OF E495101.                     35860000
358700     MOVE SND-ACCTG-OFC-CD        OF XIRG027Y                     35870000
358800     TO   SRT-SEND-RAO            OF E495101.                     35880000
358900     MOVE BILL-ACCTG-OFC-CD       OF XIRG027Y                     35890000
359000     TO   SRT-BILL-RAO            OF E495101.                     35900000
359100     MOVE EXCH-MSG-INV-NO         OF XIRG027Y                     35910000
359200     TO   SRT-INVOICE-NUM         OF E495101.                     35920000
359300     MOVE FIL-TYP                 OF XIRG022Y                     35930000
359400     TO   SRT-USG-FILE-TYP        OF E495101.                     35940000
359500     MOVE ZERO                                                    35950000
359600     TO   SRT-USG-NULL-IND        OF E495101.                     35960000
359700     MOVE SPACES                                                  35970000
359800     TO   SRT-PK-ID               OF E495101.                     35980000
359900     MOVE ZEROS                                                   35990000
360000     TO   SRT-PK-SEQ-NO           OF E495101.                     36000000
360100     MOVE '495101'                TO ADVS-RECORD-ID               36010000
360200                                  OF E495101.                     36020000
360300     MOVE CUST-BLG-ACCT-ID        OF V1010LK1                     36030000
360400       TO ADVS-MA-BLG-NO          OF E495101.                     36040000
360500     MOVE BLG-ACCT-CUST-CD        OF V1010LK1                     36050000
360600       TO ADVS-CUST-CD            OF E495101.                     36060000
360700     MOVE EXCH-MSG-ACCT-NO        OF XIRG027Y                     36070000
360800       TO ADVS-ACCT-NO            OF E495101.                     36080000
360900     MOVE EXCH-MSG-DIV-ID         OF XIRG027Y                     36090000
361000       TO ADVS-DIV-ID             OF E495101.                     36100000
361100     MOVE SUM21-CUST-TYP          OF E015121-LAYOUT               36110000
361200       TO ADVS-IC-CUST-TYP        OF E495101.                     36120000
361300     IF SPLR-PROD-TYP-CD          OF V1010LK1 = 'R'               36130000
361400         MOVE '1'                 TO ADVS-EC-CUST-TYP             36140000
361500                                  OF E495101                      36150000
361600     ELSE                                                         36160000
361700         MOVE '2'                 TO ADVS-EC-CUST-TYP             36170000
361800                                  OF E495101                      36180000
361900     END-IF.                                                      36190000
362000     MOVE EXCH-MSG-BLLD-DAT       OF XIRG027Y                     36200000
362100       TO WS-DB2-DAT                                              36210000
362200     MOVE WS-DB2-YY               TO WS-YY.                       36220000
362300     MOVE WS-DB2-MM               TO WS-MM.                       36230000
362400     MOVE WS-DB2-DD               TO WS-DD.                       36240000
362500     MOVE WS-DAT                                                  36250000
362600       TO ADVS-XPT-BLG-DAT        OF E495101.                     36260000
362700     MOVE Z1010-NXT-BILL-DAT      OF Z1010LK1                     36270000
362800       TO WS-DB2-DAT                                              36280000
362900     MOVE WS-DB2-YY               TO WS-YY.                       36290000
363000     MOVE WS-DB2-MM               TO WS-MM.                       36300000
363100     MOVE WS-DB2-DD               TO WS-DD.                       36310000
363200     MOVE WS-DAT                                                  36320000
363300       TO ADVS-BLG-DAT            OF E495101.                     36330000
363400     MOVE EXCH-MSG-CRTE-DAT       OF XIRG027Y                     36340000
363500       TO WS-DB2-DAT                                              36350000
363600     MOVE WS-DB2-YY               TO WS-YY.                       36360000
363700     MOVE WS-DB2-MM               TO WS-MM.                       36370000
363800     MOVE WS-DB2-DD               TO WS-DD.                       36380000
363900     MOVE WS-DAT                                                  36390000
364000       TO ADVS-EXTC-DAT           OF E495101.                     36400000
364100     MOVE EXCH-MSG-OBLGTN-ID      OF XIRG027Y                     36410000
364200       TO ADVS-OBLIG-ID           OF E495101.                     36420000
364300     MOVE EXCH-MSG-INV-NO         OF XIRG027Y                     36430000
364400       TO ADVS-INV-NO             OF E495101.                     36440000
364500     MOVE CO-NO                   OF XIRG042Y                     36450000
364600       TO ADVS-CO-NO              OF E495101.                     36460000
364700     MOVE BILL-ACCTG-OFC-CD       OF XIRG027Y                     36470000
364800       TO ADVS-BLG-RAO            OF E495101.                     36480000
364900     MOVE SND-ACCTG-OFC-CD        OF XIRG027Y                     36490000
365000       TO ADVS-SENT-TO-RAO        OF E495101.                     36500000
365100     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            36510000
365200       TO WS-SPLR-ID-WORK.                                        36520000
365300     MOVE WS-SPLR-ID-1-4                                          36530000
365400       TO ADVS-CARR-ID            OF E495101.                     36540000
365500     MOVE SUM21-BLG-NO            OF E015121-LAYOUT               36550000
365600       TO ADVS-BLG-NO             OF E495101.                     36560000
365700     MOVE TOT-REV-AMT             OF XIRG027Y                     36570000
365800       TO ADVS-GRND-TOT-REV       OF E495101.                     36580000
365900     MOVE ZERO                                                    36590000
366000       TO WS-TOT-SUM-RCD-TOT-MSG-NO.                              36600000
366100     ADD TOT-SUM-RCD-NO          OF XIRG027Y                      36610000
366200       TO WS-TOT-SUM-RCD-TOT-MSG-NO.                              36620000
366300     ADD TOT-MSG-NO               OF XIRG027Y                     36630000
366400       TO WS-TOT-SUM-RCD-TOT-MSG-NO.                              36640000
366500     MOVE WS-TOT-SUM-RCD-TOT-MSG-NO                               36650000
366600       TO ADVS-TOT-RCDS           OF E495101.                     36660000
366700     MOVE FED-TX-AMT              OF XIRG027Y                     36670000
366800       TO ADVS-FED-TAX-AMT        OF E495101.                     36680000
366900     MOVE LOC-ST-TX-AMT           OF XIRG027Y                     36690000
367000       TO ADVS-ST-LOC-TAX-AMT     OF E495101.                     36700000
367100     MOVE MSG-SURCHG-AMT          OF XIRG027Y                     36710000
367200       TO ADVS-ST-LOC-SUR-AMT     OF E495101.                     36720000
367300                                                                  36730000
367400     IF WS-XIRG028Y-COUNT > ZERO                                  36740000
367500         MOVE '1'                                                 36750000
367600           TO ADVS-MKTG-MSG-DFLT-IND OF E495101                   36760000
367700     ELSE                                                         36770000
367800         MOVE ZEROS                                               36780000
367900           TO ADVS-MKTG-MSG-DFLT-IND OF E495101                   36790000
368000     END-IF.                                                      36800000
368100                                                                  36810000
368200     MOVE SPACES                                                  36820000
368300       TO ADVS-PROMO-MSG-DFLT-IND OF E495101.                     36830000
368400                                                                  36840000
368500     MOVE E495101                 TO G280002O-OUT.                36850000
368600     SET WRITE-FILE               TO TRUE.                        36860000
368700     PERFORM C100-WRITE-G280002O-FILE.                            36870000
368800     IF STOP-PROCESS                                              36880000
368900         MOVE WS-2635            TO PROG-PAR-NO                   36890000
369000                                 OF Z9000LK1                      36900000
369100         SET ERRR-IDX            TO 1                             36910000
369200         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     36920000
369300         SET ERRR-IDX            UP BY 1                          36930000
369400         MOVE WS-WRITE-G280002O  TO ERRR-DISPL-FLDS(ERRR-IDX)     36940000
369500         PERFORM E000-CALL-ERRORS                                 36950000
369600     END-IF.                                                      36960000
369700                                                                  36970000
369800     EJECT                                                        36980000
369900***************************************************************** 36990000
370000*                   263A DETERMINE MKTG MSG                     * 37000000
370100*                                                               * 37010000
370200*    THIS PARAGRAPH DETERMINES IF THE INVOICE IS TO USE THE     * 37020000
370300*    DEFAULT MARKET MESSAGE OR NOT                              * 37030000
370400*                                                               * 37040000
370500*    PARAGRAPHS CALLED: 26AA SELECT XIRG028Y                    * 37050000
370600*                       E000 CALL ERRORS                        * 37060000
370700*                                                               * 37070000
370800***************************************************************** 37080000
370900 263A-DETERMINE-MKTG-MSG.                                         37090000
371000     MOVE SPLR-ID                OF SPLR-TBL (SUP-IDX)            37100000
371100       TO SPLR-ID                OF XIRG028Y.                     37110000
371200     MOVE USG-ID                 OF XIRG027Y                      37120000
371300       TO USG-ID                 OF XIRG028Y.                     37130000
371400     MOVE DFLT-MKT-MSG-CD        OF XIRG029Y                      37140000
371500       TO MKT-MSG-CD             OF XIRG028Y.                     37150000
371600                                                                  37160000
371700     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         37170000
371800     MOVE ZERO                   TO WS-RETRY-CT.                  37180000
371900                                                                  37190000
372000     PERFORM 26AA-SELECT-XIRG028Y                                 37200000
372100          UNTIL RESOURCE-AVAILABLE                                37210000
372200                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               37220000
372300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  37230000
372400                                                                  37240000
372500     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            37250000
372600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  37260000
372700            MOVE WS-263A          TO PROG-PAR-NO                  37270000
372800                                  OF Z9000LK1                     37280000
372900            MOVE WS-3999          TO ERRR-CD                      37290000
373000                                  OF E1000LK1                     37300000
373100            SET ERRR-IDX          TO 1                            37310000
373200            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    37320000
373300            SET ERRR-IDX          UP BY 1                         37330000
373400            MOVE WS-XIRG028Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    37340000
373500            MOVE SQLCA            TO SQLCA-AR                     37350000
373600                                  OF Z9000LK1                     37360000
373700            MOVE WS-XIRG028Y-VIEW TO VW-NM                        37370000
373800                                  OF Z9000LK1                     37380000
373900            PERFORM E000-CALL-ERRORS                              37390000
374000     END-IF.                                                      37400000
374100                                                                  37410000
374200     EJECT                                                        37420000
374300***************************************************************** 37430000
374400*                     26AA SELECT XIRG028Y                      * 37440000
374500*                                                               * 37450000
374600*    THIS PARAGRAPH WILL DO A SELECT COUNT ON THE Z8USA3 TABLE  * 37460000
374700*    TO DETERMINE IF THERE IS A MARKET MESSAGE                  * 37470000
374800*                                                               * 37480000
374900*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 37490000
375000*                                                               * 37500000
375100***************************************************************** 37510000
375200 26AA-SELECT-XIRG028Y.                                            37520000
375300                                                                  37530000
375400     EXEC SQL                                                     37540000
375500        INCLUDE XIRG28S0                                          37550000
375600     END-EXEC.                                                    37560000
375700                                                                  37570000
375800     EVALUATE SQLCODE OF SQLCA                                    37580000
375900       WHEN SQL-CALL-SUCCESSFUL                                   37590000
376000          SET RESOURCE-AVAILABLE TO TRUE                          37600000
376100       WHEN SQL-SYSTEM-ERROR                                      37610000
376200       WHEN SQL-DEADLOCK                                          37620000
376300          ADD 1 TO WS-RETRY-CT                                    37630000
376400       WHEN OTHER                                                 37640000
376500            MOVE WS-26AA          TO PROG-PAR-NO                  37650000
376600                                  OF Z9000LK1                     37660000
376700            MOVE WS-3999          TO ERRR-CD                      37670000
376800                                  OF E1000LK1                     37680000
376900            SET ERRR-IDX          TO 1                            37690000
377000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    37700000
377100            SET ERRR-IDX          UP BY 1                         37710000
377200            MOVE WS-XIRG028Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    37720000
377300            MOVE SQLCA            TO SQLCA-AR                     37730000
377400                                  OF Z9000LK1                     37740000
377500            MOVE WS-XIRG028Y-VIEW TO VW-NM                        37750000
377600                                  OF Z9000LK1                     37760000
377700            PERFORM E000-CALL-ERRORS                              37770000
377800     END-EVALUATE.                                                37780000
377900                                                                  37790000
378000     EJECT                                                        37800000
378100***************************************************************** 37810000
378200*                     2636 CHECK FOR IDB ACCOUNT                * 37820000
378300*                                                               * 37830000
378400*    THIS PARAGRAPH WILL CALL XIRZ4000 TO DETERMINE IF THIS     * 37840000
378500*    ACCOUNT IS AN IDB ACCOUNT                                  * 37850000
378600*                                                               * 37860000
378700*    PARAGRAPHS CALLED: 263B MARK IDB ACCOUNT                   * 37870000
378800*                       E000 CALL ERRORS                        * 37880000
378900*                                                               * 37890000
379000***************************************************************** 37900000
379100 2636-CHECK-FOR-IDB-ACCOUNT.                                      37910000
379200     MOVE PROG-ID                 OF SPLR-TBL(SUP-IDX)            37920000
379300       TO PROG-ID                 OF Z4000LK1.                    37930000
379400     MOVE INV-BLG-TYP-CD          OF XIRG027Y                     37940000
379500       TO INV-BLG-TYP-CD          OF Z4000LK1.                    37950000
379600     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            37960000
379700       TO SPLR-ID                 OF Z4000LK1.                    37970000
379800     MOVE SPLR-PROD-STAT-CD       OF V1010LK1                     37980000
379900       TO SPLR-PROD-STAT-CD       OF Z4000LK1.                    37990000
380000                                                                  38000000
380100     IF MBR-TYP                                                   38010000
380200        CALL PGM-XIRZ4000 USING Z4000LK1                          38020000
380300     ELSE                                                         38030000
380400        MOVE ZEROS TO RTRN-CD OF Z4000LK1                         38040000
380500     END-IF                                                       38050000
380600                                                                  38060000
380700     EVALUATE TRUE                                                38070000
380800       WHEN RTRN-CD OF Z4000LK1 = ZEROS                           38080000
380900           PERFORM 263B-MARK-IDB-ACCOUNT                          38090000
381000       WHEN OTHER                                                 38100000
381100            MOVE WS-2636          TO PROG-PAR-NO                  38110000
381200                                  OF Z9000LK1                     38120000
381300            MOVE SPACES           TO ERRR-DA                      38130000
381400                                  OF E1000LK1                     38140000
381500            MOVE USG-ID           OF XIRG027Y                     38150000
381600              TO TRNSCTN-ID       OF E1000LK1                     38160000
381700            MOVE USG-SEQ-NO       OF XIRG027Y                     38170000
381800              TO TRNSCTN-SEQ-NO   OF E1000LK1                     38180000
381900            SET ERRR-IDX          TO 1                            38190000
382000            MOVE WS-Z4000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    38200000
382100            MOVE RTRN-CD          OF Z4000LK1                     38210000
382200              TO ERRR-CD          OF E1000LK1                     38220000
382300            PERFORM E000-CALL-ERRORS                              38230000
382400     END-EVALUATE.                                                38240000
382500     EJECT                                                        38250000
382600***************************************************************** 38260000
382700*                 263B MARK-IDB-ACCOUNT                         * 38270000
382800*                                                               * 38280000
382900*    THIS PARAGRAPH WILL CALL ZIRZ3000 TO MARK THE ACCOUNT      * 38290000
383000*                                                               * 38300000
383100*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 38310000
383200*                                                               * 38320000
383300***************************************************************** 38330000
383400 263B-MARK-IDB-ACCOUNT.                                           38340000
383500                                                                  38350000
383600     MOVE PROG-ID           OF SPLR-TBL(SUP-IDX)                  38360000
383700       TO PROG-ID           OF Z3000LK1.                          38370000
383800     MOVE CUST-BLG-ACCT-ID  OF V1010LK1                           38380000
383900       TO CUST-BLG-ACCT-ID  OF Z3000LK1.                          38390000
384000     MOVE SPLR-ID           OF SPLR-TBL(SUP-IDX)                  38400000
384100       TO SPLR-ID           OF Z3000LK1.                          38410000
384200                                                                  38420000
384300     CALL PGM-XIRZ3000 USING Z3000LK1.                            38430000
384400                                                                  38440000
384500     EVALUATE TRUE                                                38450000
384600       WHEN RTRN-CD OF Z3000LK1 = ZEROS                           38460000
384700           CONTINUE                                               38470000
384800       WHEN OTHER                                                 38480000
384900            MOVE WS-263B          TO PROG-PAR-NO                  38490000
385000                                  OF Z9000LK1                     38500000
385100            SET ERRR-IDX          TO 1                            38510000
385200            MOVE WS-Z3000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    38520000
385300            MOVE RTRN-CD          OF Z3000LK1                     38530000
385400              TO ERRR-CD          OF E1000LK1                     38540000
385500            MOVE CMMN-SQLCA       OF Z3000LK1                     38550000
385600              TO CMMN-SQLCA       OF Z9000LK1                     38560000
385700            PERFORM E000-CALL-ERRORS                              38570000
385800       END-EVALUATE.                                              38580000
385900                                                                  38590000
386000     EJECT                                                        38600000
386100***************************************************************** 38610000
386200*                     2637 PROCESS UNGUIDED ACCOUNT             * 38620000
386300*                                                               * 38630000
386400*    THIS PARAGRAPH WILL UPDATE THE INVOICES THAT DID NOT       * 38640000
386500*    GUIDE AND CREATE THE 015121 OR ID0300 RECORDS IT WILL      * 38650000
386600*    ALSO PUT AN ENTRY ON THE ERROR REPOSITORY BY CALLING       * 38660000
386700*    E1000 AND THEN IT WILL READ THE ENTRY PUT OUT BY E1000 TO  * 38670000
386800*    GET THE CONVERED ERROR CODE.                               * 38680000
386900*                                                               * 38690000
387000*                                                               * 38700000
387100*    PARAGRAPHS CALLED: B300 UPDATE XIRG027Y                    * 38710000
387200*                       E000 CALL ERRORS                        * 38720000
387300*                                                               * 38730000
387400*                                                               * 38740000
387500*                                                               * 38750000
387600*                                                               * 38760000
387700***************************************************************** 38770000
387800 2637-PROCESS-UNGUIDED-ACCOUNT.                                   38780000
387900                                                                  38790000
388000     MOVE WS-DEFAULT-TMSTMP       TO INIT-ASSN-TMSTMP             38800000
388100                                  OF XIRG027Y.                    38810000
388200     MOVE WS-DEFAULT-DAT          TO GID-EXPTD-BILL-DAT           38820000
388300                                  OF XIRG027Y.                    38830000
388301                                                                  38830100
388330     IF GID-EXPTD-BILL-DAT OF XIRG027Y(6:2) = WS-02-LIT           38833000
388340        AND GID-EXPTD-BILL-DAT OF XIRG027Y(9:2) = WS-29-LIT       38834000
388350        PERFORM V100-VLDT-DATE-NON-LEAP-YR                        38835000
388360     END-IF                                                       38836000
388370                                                                  38837000
388400                                                                  38840000
388500     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        38850000
388600     MOVE ZERO                    TO WS-RETRY-CT.                 38860000
388700                                                                  38870000
388800     PERFORM B300-UPDATE-XIRG027Y                                 38880000
388900          UNTIL RESOURCE-AVAILABLE                                38890000
389000                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               38900000
389100                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  38910000
389200                                                                  38920000
389300     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            38930000
389400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  38940000
389500            MOVE WS-2637          TO PROG-PAR-NO                  38950000
389600                                  OF Z9000LK1                     38960000
389700            MOVE WS-3999          TO ERRR-CD                      38970000
389800                                  OF E1000LK1                     38980000
389900            SET ERRR-IDX          TO 1                            38990000
390000            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    39000000
390100            SET ERRR-IDX          UP BY 1                         39010000
390200            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    39020000
390300            MOVE SQLCA            TO SQLCA-AR                     39030000
390400                                  OF Z9000LK1                     39040000
390500            MOVE WS-XIRG027Y-VIEW TO VW-NM                        39050000
390600                                  OF Z9000LK1                     39060000
390700            PERFORM E000-CALL-ERRORS                              39070000
390800     END-IF.                                                      39080000
390900                                                                  39090000
391000     MOVE SPACES                  TO ERRR-DA                      39100000
391100                                  OF E1000LK1.                    39110000
391200     MOVE USG-ID                  OF XIRG027Y                     39120000
391300       TO TRNSCTN-ID              OF E1000LK1.                    39130000
391400     MOVE USG-SEQ-NO              OF XIRG027Y                     39140000
391500       TO TRNSCTN-SEQ-NO          OF E1000LK1.                    39150000
391600     MOVE INV-BLG-TYP-CD          OF XIRG027Y                     39160000
391700       TO ASSN-PRCSS-TYP          OF V1010LK1.                    39170000
391800                                                                  39180000
391900     IF NO-DUPLICATES                                             39190000
392000        IF CREATE-GDF-FILE                                        39200000
392100           PERFORM 263I-PROCESS-DETAIL-GDF                        39210000
392200        ELSE                                                      39220000
392300           IF CREATE-EMI-FILE                                     39230000
392400               PERFORM 263J-PROCESS-DETAIL-EMI                    39240000
392500           ELSE                                                   39250000
392600             IF CREATE-RECS-FILE                                  39260000
392700                PERFORM 263L-PROCESS-DETAIL-RECS                  39270000
392800             END-IF                                               39280000
392900           END-IF                                                 39290000
393000        END-IF                                                    39300000
393100     ELSE                                                         39310000
393200        IF CREATE-GDF-FILE                                        39320000
393300           PERFORM 263K-CREATE-GDF-DUP-RECORD                     39330000
393400        ELSE                                                      39340000
393500           IF CREATE-EMI-FILE                                     39350000
393600           PERFORM A500-CREATE-EMI-015121                         39360000
393700           ELSE                                                   39370000
393800             IF CREATE-RECS-FILE                                  39380000
393900                PERFORM 263L-PROCESS-DETAIL-RECS                  39390000
394000             END-IF                                               39400000
394100        END-IF                                                    39410000
394200     END-IF.                                                      39420000
394300                                                                  39430000
394400     ADD +1                       TO WS-UNGUIDES-CT.              39440000
394500                                                                  39450000
394600     EJECT                                                        39460000
394700***************************************************************** 39470000
394800*                     263I PROCESS DETAIL GDF                   * 39480000
394900*                                                               * 39490000
395000*    THIS PARAGRAPH READS THE V1010LK1 LINKAGE TO DETERMINE     * 39500000
395100*    THE TYPE OF UNGUIDABLE ERROR.                              * 39510000
395200*                                                               * 39520000
395300*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 39530000
395400*                       A600 CREATE GDF 015121                  * 39540000
395500*                       A200 CREATE ID0300                      * 39550000
395600***************************************************************** 39560000
395700 263I-PROCESS-DETAIL-GDF.                                         39570000
395800                                                                  39580000
395900     IF MBR-TYP                                                   39590000
396000         MOVE WS-8009-LIT         TO ERRR-CD                      39600000
396100                                  OF E1000LK1                     39610000
396200         PERFORM E000-CALL-ERRORS                                 39620000
396300         PERFORM 263E-SELECT-XIRG046Y                             39630000
396400         PERFORM A600-CREATE-GDF-015121                           39640000
396500     ELSE                                                         39650000
396600         IF RESTRICTED-ACCOUNT                                    39660000
396700            MOVE EXCH-MSG-BLG-NO OF G2810LK1 TO                   39670000
396800                 ERRR-DA OF E1000LK1                              39680000
396900            MOVE ERRR-CD OF G2810LK1 TO                           39690000
397000                 ERRR-CD OF E1000LK1                              39700000
397100         ELSE                                                     39710000
397200            MOVE ASSOC-CD TO ERRR-CD OF E1000LK1                  39720000
397300* WHEN RESOLD-ACCOUNT:                                            39730000
397400* THIS IS THE NUMBER THAT V1010 GUIDED TO                         39740000
397500* AND WAS USED TO DO A LOOK UP ON THE RESOLD TBL                  39750000
397600         IF RESOLD-ACCOUNT                                        39760000
397700         OR NO-GUIDE-FOUND                                        39770000
397800         OR ACCT-WRTN-OFF-ERRR                                    39780000
397900             IF RESOLD-ACCOUNT                                    39790000
398000                MOVE CUST-BLG-ACCT-ID OF V1010LK1 (1:10)          39800000
398100                  TO ERRR-DA          OF E1000LK1                 39810000
398200             ELSE                                                 39820000
398300                MOVE EXCH-MSG-BLG-NO  OF V1010LK1                 39830000
398400                  TO ERRR-DA          OF E1000LK1                 39840000
398500             END-IF                                               39850000
398600         ELSE                                                     39860000
398700           IF EMD-LESS-CNNCT-DAT                                  39870000
398800              MOVE PROD-CNNCT-DAT OF V1010LK1                     39880000
398900                TO ERRR-DA OF E1000LK1                            39890000
399000           ELSE                                                   39900000
399100            MOVE PROD-DISC-DAT OF V1010LK1                        39910000
399200              TO ERRR-DA OF E1000LK1                              39920000
399300           END-IF                                                 39930000
399400         END-IF                                                   39940000
399500      END-IF                                                      39950000
399600         PERFORM E000-CALL-ERRORS                                 39960000
399700         PERFORM 263E-SELECT-XIRG046Y                             39970000
399800         PERFORM A200-CREATE-ID0300                               39980000
399900     END-IF.                                                      39990000
400000                                                                  40000000
400100     EJECT                                                        40010000
400200***************************************************************** 40020000
400300*                     263J PROCESS DETAIL EMI                   * 40030000
400400*                                                               * 40040000
400500*    THIS PARAGRAPH READS THE V1010LK1 LINKAGE TO DETERMINE     * 40050000
400600*    THE TYPE OF UNGUIDABLE ERROR.                              * 40060000
400700*                                                               * 40070000
400800***************************************************************** 40080000
400900 263J-PROCESS-DETAIL-EMI.                                         40090000
401000                                                                  40100000
401100* WHEN RESOLD-ACCOUNT:                                            40110000
401200* THIS IS THE NUMBER THAT V1010 GUIDED TO                         40120000
401300* AND WAS USED TO DO A LOOK UP ON THE RESOLD TBL                  40130000
401400     IF RESTRICTED-ACCOUNT                                        40140000
401500        MOVE EXCH-MSG-BLG-NO OF G2810LK1 TO                       40150000
401600             ERRR-DA OF E1000LK1                                  40160000
401700        MOVE ERRR-CD OF G2810LK1 TO                               40170000
401800             ERRR-CD OF E1000LK1                                  40180000
401900     ELSE                                                         40190000
402000         MOVE ASSOC-CD TO ERRR-CD OF E1000LK1                     40200000
402100         IF RESOLD-ACCOUNT                                        40210000
402200            MOVE CUST-BLG-ACCT-ID OF V1010LK1 (1:10)              40220000
402300              TO ERRR-DA          OF E1000LK1                     40230000
402400         END-IF                                                   40240000
402500         IF NO-GUIDE-FOUND                                        40250000
402600         OR ACCT-WRTN-OFF-ERRR                                    40260000
402700            MOVE EXCH-MSG-BLG-NO  OF V1010LK1                     40270000
402800              TO ERRR-DA          OF E1000LK1                     40280000
402900         END-IF                                                   40290000
403000     END-IF.                                                      40300000
403100                                                                  40310000
403200                                                                  40320000
403300     PERFORM E000-CALL-ERRORS.                                    40330000
403400     PERFORM 263E-SELECT-XIRG046Y.                                40340000
403500     PERFORM A500-CREATE-EMI-015121.                              40350000
403600                                                                  40360000
403700     EJECT                                                        40370000
403800***************************************************************** 40380000
403900*                     263K CREATE GDF DUP RECORDS               * 40390000
404000*                                                               * 40400000
404100*    THIS PARAGRAPH READS THE V1010LK1 LINKAGE TO DETERMINE     * 40410000
404200*    THE TYPE OF UNGUIDABLE ERROR.                              * 40420000
404300*                                                               * 40430000
404400***************************************************************** 40440000
404500 263K-CREATE-GDF-DUP-RECORD.                                      40450000
404600                                                                  40460000
404700     IF MBR-TYP                                                   40470000
404800        PERFORM A600-CREATE-GDF-015121                            40480000
404900     ELSE                                                         40490000
405000        PERFORM A200-CREATE-ID0300                                40500000
405100     END-IF.                                                      40510000
405200                                                                  40520000
405300     EJECT                                                        40530000
405400***************************************************************** 40540000
405500*                               263L PROCESS DETAIL RECS FILE   * 40550000
405600*      THIS PARAGRAPH WILL CALL THE ERROR TRACKER (XIRE1000)      40560000
405700*      FOR UNGUIDED LD(0718) RECORDS.                             40570000
405800*                                                                 40580000
405900*     PARAGRAPHS CALLED:  E000 CALL ERRORS                        40590000
406000***************************************************************** 40600000
406100 263L-PROCESS-DETAIL-RECS.                                        40610000
406200* WHEN RESOLD-ACCOUNT:                                            40620000
406300* THIS IS THE NUMBER THAT V1010 GUIDED TO AND WAS USED TO         40630000
406400* DO A LOOK UP FOR RESOLD ACCOUNTS HELD ON THE APA3 TABLE         40640000
406500                                                                  40650000
406600      IF RESOLD-ACCOUNT                                           40660000
406700      OR NO-GUIDE-FOUND                                           40670000
406800      OR ACCT-WRTN-OFF-ERRR                                       40680000
406900          IF RESOLD-ACCOUNT                                       40690000
407000             MOVE CUST-BLG-ACCT-ID OF V1010LK1 (1:10)             40700000
407100                  TO ERRR-DA               OF E1000LK1            40710000
407200          ELSE                                                    40720000
407300             MOVE EXCH-MSG-BLG-NO  OF V1010LK1                    40730000
407400                  TO ERRR-DA               OF E1000LK1            40740000
407500          END-IF                                                  40750000
407600         MOVE ASSOC-CD TO ERRR-CD OF E1000LK1                     40760000
407700         PERFORM E000-CALL-ERRORS                                 40770000
407800      ELSE                                                        40780000
407900         IF RESTRICTED-ACCOUNT                                    40790000
408000            MOVE EXCH-MSG-BLG-NO OF G2810LK1 TO                   40800000
408100                 ERRR-DA OF E1000LK1                              40810000
408200            MOVE ERRR-CD OF G2810LK1 TO                           40820000
408300                 ERRR-CD OF E1000LK1                              40830000
408400            PERFORM E000-CALL-ERRORS                              40840000
408500*           PERFORM 263E-SELECT-XIRG046Y                          40850000
408600*           PERFORM A500-CREATE-EMI-015121                        40860000
408700         ELSE                                                     40870000
408800            MOVE ASSOC-CD TO ERRR-CD OF E1000LK1                  40880000
408900            PERFORM E000-CALL-ERRORS                              40890000
409000        END-IF                                                    40900000
409100      END-IF.                                                     40910000
409200                                                                  40920000
409300                                                                  40930000
409400                                                                  40940000
409500      EJECT                                                       40950000
409600***************************************************************** 40960000
409700*          263M-UNVRSTY-BLK-ACCT-CHECK                          * 40970000
409800*                                                               * 40980000
409900*      THIS PARAGRAPH WILL CALL THE UNIVERSITY BLOCK CHECK      * 40990000
410000*      MODULE XIRZ5058.                                         * 41000000
410100*                                                               * 41010000
410200*     PARAGRAPHS CALLED:  E000 CALL ERRORS                      * 41020000
410300***************************************************************** 41030000
410400 263M-UNVRSTY-BLK-ACCT-CHECK.                                     41040000
410500                                                                  41050000
410600      INITIALIZE Z5058LK1.                                        41060000
410700      MOVE ZEROS TO EDIT-KEY.                                     41070000
410800                                                                  41080000
410900      MOVE SPLR-ID       OF C1000LK1                              41090000
411000        TO SPLR-ID       OF Z5058LK1.                             41100000
411100      SET INV-FIL OF Z5058LK1 TO TRUE.                            41110000
411200      MOVE WS-BT-LIT                                              41120000
411300        TO VLDTN-TYP-CD  OF Z5058LK1.                             41130000
411400                                                                  41140000
411500       MOVE EXCH-MSG-BLG-NO  OF XIRG027Y                          41150000
411600                  TO ACCT-NO OF Z5058LK1.                         41160000
411700       MOVE EXCH-MSG-CUST-CD OF XIRG027Y                          41170000
411800                  TO CUST-CD OF Z5058LK1.                         41180000
411900                                                                  41190000
412000      CALL  PGM-XIRZ5058 USING Z5058LK1.                          41200000
412100                                                                  41210000
412200      IF RTRN-CD OF Z5058LK1 = ZEROES                             41220000
412300         IF ERRR-CD OF Z5058LK1 NOT = ZEROES                      41230000
412400            MOVE USG-ID     OF XIRG027Y                           41240000
412500                            TO TRNSCTN-ID     OF E1000LK1         41250000
412600            MOVE USG-SEQ-NO OF XIRG027Y                           41260000
412700                            TO TRNSCTN-SEQ-NO OF E1000LK1         41270000
412800            MOVE WS-UNIV-BLOCK                                    41280000
412900                            TO ERRR-CD        OF E1000LK1         41290000
413000            MOVE EDIT-KEY   OF Z5058LK1                           41300000
413100                            TO ERRR-DA  OF E1000LK1               41310000
413200            PERFORM E000-CALL-ERRORS                              41320000
413300                                                                  41330000
413400            SET NOT-ASSOCIATED TO TRUE                            41340000
413500                                                                  41350000
413600         END-IF                                                   41360000
413700      ELSE                                                        41370000
413800         MOVE WS-263M          TO PROG-PAR-NO                     41380000
413900                               OF Z9000LK1                        41390000
414000         SET ERRR-IDX          TO 1                               41400000
414100         MOVE WS-BAD-RTRN-Z5058LK1                                41410000
414200                               TO ERRR-DISPL-FLDS(ERRR-IDX)       41420000
414300         MOVE CMMN-SQLCA       OF C1000LK1                        41430000
414400           TO CMMN-SQLCA       OF Z9000LK1                        41440000
414500         MOVE EDIT-KEY  OF Z5058LK1 TO                            41450000
414600              ERRR-DA OF E1000LK1                                 41460000
414700         MOVE ERRR-CD OF Z5058LK1 TO                              41470000
414800              ERRR-CD OF E1000LK1                                 41480000
414900         PERFORM E000-CALL-ERRORS                                 41490000
415000      END-IF.                                                     41500000
415100                                                                  41510000
415200      EJECT                                                       41520000
415300***************************************************************** 41530000
415400*          263N-PREVIOUS-BALANCE-CHECK                          * 41540000
415500*                                                               * 41550000
415600*      THIS PARAGRAPH WILL CALL THE PREVIOUS BALANCE IN VERIZON * 41560000
415700*      IS VALID OR NOT.                                         * 41570000
415800*                                                               * 41580000
415900*     PARAGRAPHS CALLED:  E000 CALL ERRORS                      * 41590000
416000***************************************************************** 41600000
416100 263N-PREVIOUS-BALANCE-CHECK.                                     41610000
416200                                                                  41620000
416300      PERFORM B900-DECLARE-OPEN-XIRG041Y.                         41630000
416400      PERFORM B920-FETCH-XIRG041Y.                                41640000
416500                                                                  41650000
416600      PERFORM UNTIL NO-MORE-XIRG041Y-ROW-2                        41660000
416700                                                                  41670000
416800        MOVE EXCH-MSG-INTFC-DA OF XIRG041Y                        41680000
416900             TO E015127-LAYOUT                                    41690000
417000                                                                  41700000
417100        IF FST-TM-INV-INDR OF XIRG027Y = WS-N-LIT                 41710000
417200           IF BILL-SUB-CAT-ID  = WS-BPL-LIT  AND                  41720000
417300              BLBL-LN-IND      = WS-0-LIT                         41730000
417400                                                                  41740000
417500              MOVE USG-ID     OF XIRG027Y                         41750000
417600                              TO TRNSCTN-ID     OF E1000LK1       41760000
417700              MOVE USG-SEQ-NO OF XIRG027Y                         41770000
417800                              TO TRNSCTN-SEQ-NO OF E1000LK1       41780000
417900              MOVE WS-PREVIOUS-BALANCE                            41790000
418000                              TO ERRR-CD        OF E1000LK1       41800000
418100              MOVE EXCH-MSG-BLG-NO                                41810000
418200                              OF XIRG027Y                         41820000
418300                              TO ERRR-DA        OF E1000LK1       41830000
418400              PERFORM E000-CALL-ERRORS                            41840000
418500              SET NOT-ASSOCIATED TO TRUE                          41850000
418600           END-IF                                                 41860000
418700        END-IF                                                    41870000
418800        PERFORM B920-FETCH-XIRG041Y                               41880000
418900      END-PERFORM.                                                41890000
419000                                                                  41900000
419100      PERFORM B930-CLOSE-XIRG041Y.                                41910000
419200                                                                  41920000
419300      EJECT                                                       41930000
419400***************************************************************** 41940000
419500*                     263E SELECT XIRG046Y                      * 41950000
419600*                                                               * 41960000
419700*    THIS PARAGRAPH WILL SELECT THE ERROR RECORD AFTER THE      * 41970000
419800*    ERROR TRACKER (XIRE1000) HAS CONVERTED THE INTERNAL ERROR  * 41980000
419900*    CODE TO THE ERROR CODE FOR THE DAS1 TABLE AND THE SUPPLIER * 41990000
420000*                                                               * 42000000
420100*    N O T E  THIS PARAGRAPH POPULATES THE ERRR-CD OF E1000LK1  * 42010000
420200*             FOR LATER USE.                                    * 42020000
420300*                                                               * 42030000
420400*    PARAGRAPHS CALLED: 263F SELECT XIRG046Y ENTRY              * 42040000
420500*                                                               * 42050000
420600***************************************************************** 42060000
420700 263E-SELECT-XIRG046Y.                                            42070000
420800                                                                  42080000
420900     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            42090000
421000       TO SPLR-ID                 OF XIRG046Y.                    42100000
421100     MOVE USG-ID                  OF XIRG027Y                     42110000
421200       TO TRNSCTN-ID              OF XIRG046Y.                    42120000
421300     MOVE USG-SEQ-NO              OF XIRG027Y                     42130000
421400       TO TRNSCTN-SEQ-NO          OF XIRG046Y.                    42140000
421500     MOVE WS-PROGRAM-NAME-LIT     TO PROG-ID                      42150000
421600                                  OF XIRG046Y.                    42160000
421700     MOVE WS-GDF-FUNCTION         TO FUNC-ID                      42170000
421800                                  OF XIRG046Y.                    42180000
421900                                                                  42190000
422000     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        42200000
422100     MOVE ZERO                    TO WS-RETRY-CT.                 42210000
422200                                                                  42220000
422300     PERFORM 263F-SELECT-XIRG046Y-ENTRY                           42230000
422400             UNTIL RESOURCE-AVAILABLE                             42240000
422500                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               42250000
422600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  42260000
422700                                                                  42270000
422800     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            42280000
422900                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  42290000
423000            MOVE WS-263E          TO PROG-PAR-NO                  42300000
423100                                  OF Z9000LK1                     42310000
423200            MOVE WS-3999          TO ERRR-CD                      42320000
423300                                  OF E1000LK1                     42330000
423400            SET ERRR-IDX          TO 1                            42340000
423500            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    42350000
423600            SET ERRR-IDX          UP BY 1                         42360000
423700            MOVE WS-XIRG046Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    42370000
423800            MOVE SQLCA            TO SQLCA-AR                     42380000
423900                                  OF Z9000LK1                     42390000
424000            MOVE WS-XIRG046Y-VIEW TO VW-NM                        42400000
424100                                  OF Z9000LK1                     42410000
424200            PERFORM E000-CALL-ERRORS                              42420000
424300     END-IF.                                                      42430000
424400                                                                  42440000
424500     MOVE ERRR-CD                 OF XIRG046Y                     42450000
424600       TO ERRR-CD                 OF E1000LK1.                    42460000
424700                                                                  42470000
424800     EJECT                                                        42480000
424900***************************************************************** 42490000
425000*                     263F SELECT XIRG046Y ENTRY                * 42500000
425100*                                                               * 42510000
425200*    THIS PARAGRAPH WILL SELECT THE ERROR ROW JUST WRITTEN TO   * 42520000
425300*    GET THE CONVERTED ERROR CODE                               * 42530000
425400*                                                               * 42540000
425500*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 42550000
425600*                                                               * 42560000
425700***************************************************************** 42570000
425800 263F-SELECT-XIRG046Y-ENTRY.                                      42580000
425900                                                                  42590000
426000     EXEC SQL                                                     42600000
426100        INCLUDE XIRG46S0                                          42610000
426200     END-EXEC.                                                    42620000
426300                                                                  42630000
426400     EVALUATE SQLCODE OF SQLCA                                    42640000
426500       WHEN SQL-CALL-SUCCESSFUL                                   42650000
426600          SET RESOURCE-AVAILABLE TO TRUE                          42660000
426700       WHEN SQL-SYSTEM-ERROR                                      42670000
426800       WHEN SQL-DEADLOCK                                          42680000
426900          ADD 1 TO WS-RETRY-CT                                    42690000
427000       WHEN OTHER                                                 42700000
427100            MOVE WS-263F          TO PROG-PAR-NO                  42710000
427200                                  OF Z9000LK1                     42720000
427300            MOVE WS-3999          TO ERRR-CD                      42730000
427400                                  OF E1000LK1                     42740000
427500            SET ERRR-IDX          TO 1                            42750000
427600            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    42760000
427700            SET ERRR-IDX          UP BY 1                         42770000
427800            MOVE WS-XIRG046Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    42780000
427900            MOVE SQLCA            TO SQLCA-AR                     42790000
428000                                  OF Z9000LK1                     42800000
428100            MOVE WS-XIRG046Y-VIEW TO VW-NM                        42810000
428200                                  OF Z9000LK1                     42820000
428300            PERFORM E000-CALL-ERRORS                              42830000
428400     END-EVALUATE.                                                42840000
428500                                                                  42850000
428600     EJECT                                                        42860000
428700***************************************************************** 42870000
428800*                     2638 ACCUMULATE PURCHASED                 * 42880000
428900*                                                               * 42890000
429000*    THIS PARAGRAPH WILL ACCUMULATE THE PURCHASED AMOUNTS       * 42900000
429100*                                                               * 42910000
429200*    PARAGRAPHS CALLED: NONE                                    * 42920000
429300*                                                               * 42930000
429400***************************************************************** 42940000
429500 2638-ACCUMULATE-PURCHASED.                                       42950000
429600     ADD 1                                                        42960000
429700      TO WS-INV-PSTD-NO           OF WS-AUA7.                     42970000
429800     ADD TOT-REV-AMT              OF XIRG027Y                     42980000
429900      TO WS-INV-PSTD-AMT          OF WS-AUA7                      42990000
430000         WS-INV-PSTD-AMT          OF WS-AUA4.                     43000000
430100     ADD TOT-MSG-NO               OF XIRG027Y                     43010000
430200      TO WS-MSG-PSTD-NO           OF WS-AUA7.                     43020000
430300     EJECT                                                        43030000
430400***************************************************************** 43040000
430500*                     2639 ACCUMULATE UNPURCHASED               * 43050000
430600*                                                               * 43060000
430700*    THIS PARAGRAPH WILL ACCUNULATE THE UNPURCHASED AMOUNTS     * 43070000
430800*                                                               * 43080000
430900*    PARAGRAPHS CALLED: NONE                                    * 43090000
431000*                                                               * 43100000
431100***************************************************************** 43110000
431200 2639-ACCUMULATE-UNPURCHASED.                                     43120000
431300     ADD 1                                                        43130000
431400      TO WS-INV-UNGID-NO          OF WS-AUA7.                     43140000
431500     ADD TOT-REV-AMT              OF XIRG027Y                     43150000
431600      TO WS-INV-UNGID-AMT         OF WS-AUA7                      43160000
431700         WS-INV-UNGID-AMT         OF WS-AUA4.                     43170000
431800     ADD TOT-MSG-NO               OF XIRG027Y                     43180000
431900      TO WS-MSG-UNGID-NO          OF WS-AUA7.                     43190000
432000     EJECT                                                        43200000
432100***************************************************************** 43210000
432200*             263W ATTEMPT TO GUIDE                             * 43220000
432300*                                                               * 43230000
432400*    THIS PARAGRAPH WILL CALL XIRV1010 TO RETRIEVE THE CUSTOMER * 43240000
432500*    BILL PERIOD FOR USE IN THE CALL TO XIRG2820 TO RETRIEVE    * 43250000
432600*    THE BILL CYCLE ALIGNMENT DAY AND BCA BILL PERIOD.          * 43260000
432700*                                                               * 43270000
432800*    IF XIRV1010 CANNOT DETERMINE THE CUSTOMER BILL PERIOD,     * 43280000
432900*    AN INDICATOR WILL BE SET SO THAT IN THE CALL TO XIRG2820   * 43290000
433000*    A DEFAULT BILL PERIOD VALUE OF '999' WILL BE USED INSTEAD. * 43300000
433100*                                                               * 43310000
433200*    PARAGRAPHS CALLED: NONE                                    * 43320000
433300*                                                               * 43330000
433400***************************************************************** 43340000
433500 263W-ATTEMPT-TO-GUIDE.                                           43350000
433600                                                                  43360000
433700     INITIALIZE V1010LK1                                          43370000
433800     INITIALIZE WS-G2820-DFLTS-SWITCH                             43380000
433900                                                                  43390000
434000     MOVE EXCH-MSG-BLG-NO OF XIRG027Y                             43400000
434100       TO EXCH-MSG-BLG-NO OF V1010LK1                             43410000
434200                                                                  43420000
434300     MOVE EXCH-MSG-CUST-CD OF XIRG027Y                            43430000
434400       TO EXCH-MSG-CUST-CD OF V1010LK1                            43440000
434500                                                                  43450000
434600     MOVE MSG-GID-AUTO-NO-ID OF XIRG027Y                          43460000
434700       TO MSG-GID-AUTO-NO-ID OF V1010LK1                          43470000
434800                                                                  43480000
434900     MOVE EXCH-MSG-ERLY-DAT OF XIRG027Y                           43490000
435000       TO DAT-OF-RCD        OF V1010LK1                           43500000
435100                                                                  43510000
435200     MOVE INV-BLG-TYP-CD OF XIRG027Y                              43520000
435300       TO ASSN-PRCSS-TYP OF V1010LK1                              43530000
435400                                                                  43540000
435500     MOVE WS-PROG-RETRY-NO OF WS-PREREQ-DATA(WS-SUP-IDX)          43550000
435600       TO PROG-RETRY-NO OF V1010LK1                               43560000
435700                                                                  43570000
435710     IF BILL-ACCTG-OFC-CD OF XIRG027Y EQUAL TO WS-CTX             43571000
435711        MOVE WS-MIXED                                             43571100
435712          TO APPLCN-BLG-GR-ID    OF V1010LK1                      43571200
435713             APPLCN-BLG-GR-ID    OF C4000LK1                      43571300
435720     ELSE                                                         43572000
435800        MOVE APPLCN-BLG-GR-ID    OF C2000LK1                      43580000
435900          TO APPLCN-BLG-GR-ID    OF V1010LK1                      43590000
435910     END-IF                                                       43591000
436000                                                                  43600000
436100     CALL PGM-XIRV1010 USING V1010LK1,                            43610000
436200                             C4000LK1                             43620000
436300                                                                  43630000
436310     IF BILL-ACCTG-OFC-CD OF XIRG027Y EQUAL TO WS-CTX             43631000
436320        MOVE APPLCN-BLG-GR-ID    OF C2000LK1                      43632000
436330          TO APPLCN-BLG-GR-ID    OF C4000LK1                      43633000
436340     END-IF                                                       43634000
436350                                                                  43635000
436400     EVALUATE TRUE                                                43640000
436500       WHEN RTRN-CD OF V1010LK1 = ZEROES                          43650000
436600         IF ASSOCIATED                                            43660000
436700           CONTINUE                                               43670000
436800         ELSE                                                     43680000
436900           SET USE-G2820-DFLTS TO TRUE                            43690000
437000         END-IF                                                   43700000
437100       WHEN OTHER                                                 43710000
437200         MOVE WS-263W TO PROG-PAR-NO OF Z9000LK1                  43720000
437300         SET ERRR-IDX TO 1                                        43730000
437400         MOVE WS-V1010-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)       43740000
437500         MOVE RTRN-CD OF V1010LK1 TO ERRR-CD OF E1000LK1          43750000
437600         MOVE CMMN-SQLCA OF V1010LK1 TO CMMN-SQLCA OF Z9000LK1    43760000
437700         PERFORM E000-CALL-ERRORS                                 43770000
437800     END-EVALUATE.                                                43780000
437900                                                                  43790000
438000     EJECT                                                        43800000
438100*AKMOHA2 START                                                    43810000
438200***************************************************************** 43820000
438300*             263X-SET-EXPECTED-BILL-DAT                        * 43830000
438400*                                                               * 43840000
438500*    THIS PARAGRAPH WILL PERFORM BILL CYCLE ALIGNMENT PROCESS.  * 43850000
438600*    DATA IS PASSED TO XIRG2820 WHICH WILL RETRIEVE THE BILL    * 43860000
438700*    CYCLE ALIGNMENT DAY VALUE AND THE BCA-CK BILL PERIOD.      * 43870000
438800*                                                               * 43880000
438900*    IF THE CALL TO XIRV1010 RESULTED IN USE-G2820-DFLTS VALUE  * 43890000
439000*    SET TO TRUE, THE DEFAULT VALUE OF '999' WILL BE SENT TO    * 43900000
439100*    XIRG2820.                                                  * 43910000
439200*                                                               * 43920000
439300*    IF XIRG2820 RETURNS A DEFAULT DATE OF '1900-01-01' IN THE  * 43930000
439400*    BILL CYCLE ALIGNMENT DATE AND NO VALUE IN THE BCA-CK BILL  * 43940000
439500*    PERIOD, IT MEANS THERE WAS NO MATCHING DATA ON XY4APACT    * 43950000
439600*    IN ORDER TO RETRIEVE THE 2 VALUES.                         * 43960000
439700*                                                               * 43970000
439800*    IF NECESSARY, XIRG2820 WILL RETURN AS MUCH INFORMATION AS  * 43980000
439900*    POSSIBLE IF ANY KIND OF DB2 PROBLEM OCURRED.  THIS WILL BE * 43990000
440000*    USED IN THE ABEND DISPLAY INFORMATION.                     * 44000000
440100*                                                               * 44010000
440200*    PARAGRAPHS CALLED: E000-CALL-ERRORS                        * 44020000
440300*                                                               * 44030000
440400***************************************************************** 44040000
440500 263X-SET-EXPECTED-BILL-DAT.                                      44050000
440600                                                                  44060000
440700     MOVE SPLR-ID OF SPLR-TBL (SUP-IDX)                           44070000
440800       TO SPLR-ID OF G2820LK1                                     44080000
440900                                                                  44090000
441000     MOVE USG-ID OF XIRG027Y                                      44100000
441100       TO USG-ID OF G2820LK1                                      44110000
441200                                                                  44120000
441300     MOVE EXCH-MSG-BLLD-DAT OF XIRG027Y                           44130000
441400       TO EXCH-MSG-BLLD-DAT OF G2820LK1                           44140000
441500                                                                  44150000
441600     MOVE APPLCN-RGN-ID OF C2000LK1                               44160000
441700       TO APPLCN-RGN-ID OF G2820LK1                               44170000
441800                                                                  44180000
441900     MOVE APPLCN-LOCN-ID OF C2000LK1                              44190000
442000       TO APPLCN-LOCN-ID OF G2820LK1                              44200000
442100                                                                  44210000
442200     MOVE APPLCN-BLG-GR-ID OF C2000LK1                            44220000
442300       TO APPLCN-BLG-GR-ID OF G2820LK1                            44230000
442400                                                                  44240000
442500     IF USE-G2820-DFLTS                                           44250000
442600       MOVE LT-999 TO BILL-PER-CD OF G2820LK1                     44260000
442700     ELSE                                                         44270000
442800       MOVE BILL-PER-CD OF V1010LK1                               44280000
442900         TO BILL-PER-CD OF G2820LK1                               44290000
443000     END-IF                                                       44300000
443100                                                                  44310000
443200     MOVE PROG-RETRY-NO OF C2000LK1 TO                            44320000
443300          PROG-RETRY-NO OF G2820LK1                               44330000
443400                                                                  44340000
443500     CALL 'XIRG2820' USING G2820LK1                               44350000
443600                                                                  44360000
443700     EVALUATE TRUE                                                44370000
443800       WHEN RTRN-CD OF G2820LK1 = ZEROES                          44380000
443900         CONTINUE                                                 44390000
444000       WHEN OTHER                                                 44400000
444100         MOVE WS-263X TO PROG-PAR-NO OF Z9000LK1                  44410000
444200         MOVE VIEW-NM OF G2820LK1 TO VW-NM OF Z9000LK1            44420000
444300         SET ERRR-IDX TO 1                                        44430000
444400         MOVE ERRR-DA OF G2820LK1                                 44440000
444500           TO ERRR-DISPL-FLDS(ERRR-IDX)                           44450000
444600         MOVE RTRN-CD OF G2820LK1                                 44460000
444700           TO ERRR-CD OF E1000LK1                                 44470000
444800         MOVE CMMN-SQLCA OF G2820LK1                              44480000
444900           TO CMMN-SQLCA OF Z9000LK1                              44490000
445000         SET ERRR-IDX UP BY 1                                     44500000
445100         MOVE WS-G2820-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)       44510000
445200         SET G2820-ERRR-IDX TO 1                                  44520000
445300         PERFORM VARYING ERRR-IDX FROM ERRR-IDX BY +1             44530000
445400           UNTIL ERRR-IDX > +10                                   44540000
445500              OR G2820-ERRR-DISPL-FLDS(G2820-ERRR-IDX) = SPACES   44550000
445600           MOVE G2820-ERRR-DISPL-FLDS(G2820-ERRR-IDX)             44560000
445700             TO ERRR-DISPL-FLDS(ERRR-IDX)                         44570000
445800           SET G2820-ERRR-IDX UP BY 1                             44580000
445900         END-PERFORM                                              44590000
446000                                                                  44600000
446100         PERFORM E000-CALL-ERRORS                                 44610000
446200                                                                  44620000
446300     END-EVALUATE.                                                44630000
446400* AKMOHA2 STOP                                                    44640000
446500                                                                  44650000
446600     EJECT                                                        44660000
446700***************************************************************** 44670000
446800*             263Y NEXT EXPECTED BILL DAT                       * 44680000
446900*                                                               * 44690000
447000*    THIS PARAGRAPH WILL CALL XIRZ1010 TO CALCULATE THE NEXT    * 44700000
447100*    EXPECTED BILL DATE USING THE BILL-CY-ALGN-DAT RETURNED     * 44710000
447200*    FROM XIRG2820.                                             * 44720000
447300*                                                               * 44730000
447400*    PARAGRAPHS CALLED: NONE                                    * 44740000
447500*                                                               * 44750000
447600***************************************************************** 44760000
447700 263Y-NEXT-EXPECTED-BILL-DAT.                                     44770000
447800                                                                  44780000
447900     INITIALIZE Z1010LK1                                          44790000
448000                                                                  44800000
448100     IF USE-G2820-DFLTS                                           44810000
448200       MOVE DFLT-SPLR-PROD-STAT-CD                                44820000
448300         TO SPLR-PROD-STAT-CD OF Z1010LK1                         44830000
448400                                                                  44840000
448500       MOVE DFLT-PROD-DISC-DAT                                    44850000
448600         TO PROD-DISC-DAT OF Z1010LK1                             44860000
448700     ELSE                                                         44870000
448800       MOVE SPLR-PROD-STAT-CD OF V1010LK1                         44880000
448900         TO SPLR-PROD-STAT-CD OF Z1010LK1                         44890000
449000                                                                  44900000
449100       MOVE PROD-DISC-DAT OF V1010LK1                             44910000
449200         TO PROD-DISC-DAT OF Z1010LK1                             44920000
449300     END-IF                                                       44930000
449400                                                                  44940000
449500     MOVE BILL-CY-ALGN-DAT OF G2820LK1                            44950000
449600       TO V1010-NXT-BILL-DAT OF Z1010LK1                          44960000
449700                                                                  44970000
449800     MOVE BCA-CK-BILL-PER-CD OF G2820LK1                          44980000
449900       TO BILL-PER-CD OF Z1010LK1                                 44990000
450000                                                                  45000000
450100     MOVE EXCH-MSG-BLLD-DAT OF G2820LK1                           45010000
450200       TO SUM21-BLG-DAT OF Z1010LK1                               45020000
450300                                                                  45030000
450400     MOVE PROG-RETRY-NO OF G2820LK1                               45040000
450500       TO PROG-RETRY-NO OF Z1010LK1                               45050000
450600                                                                  45060000
450700     MOVE WS-CURR-PRCSS-CY-DAT OF WS-PREREQ-DATA(WS-SUP-IDX)      45070000
450800       TO RCPT-DAT OF Z1010LK1                                    45080000
450900                                                                  45090000
451000     MOVE WS-BILL-PER-CD1 OF WS-PREREQ-DATA(WS-SUP-IDX)           45100000
451100       TO BILL-PER-CD1 OF Z1010LK1.                               45110000
451200                                                                  45120000
451300     CALL PGM-XIRZ1010 USING Z1010LK1,                            45130000
451400                             C4000LK1                             45140000
451500     EVALUATE TRUE                                                45150000
451600       WHEN RTRN-CD OF Z1010LK1 = ZEROES                          45160005
451700         CONTINUE                                                 45170000
451800       WHEN OTHER                                                 45180000
451900         MOVE WS-2633 TO PROG-PAR-NO OF Z9000LK1                  45190000
452000         SET ERRR-IDX TO 1                                        45200000
452100         MOVE WS-Z1010-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)       45210000
452200         MOVE RTRN-CD OF Z1010LK1                                 45220000
452300           TO ERRR-CD OF E1000LK1                                 45230000
452400         MOVE SQLCA-AR OF Z1010LK1                                45240000
452500           TO CMMN-SQLCA OF Z9000LK1                              45250000
452600         PERFORM E000-CALL-ERRORS                                 45260000
452700     END-EVALUATE.                                                45270000
452800                                                                  45280000
452900     EJECT                                                        45290000
453000***************************************************************** 45300000
453100*                     263Z PROCESS ICE ACCOUNT                  * 45310000
453200*                                                               * 45320000
453300*    THIS PARAGRAPH WILL UPDATE THE INITIAL ASSOCIATION TIME    * 45330000
453400*    STAMP AND THE EXPECTED BILL DATE ON XZ8USA1T WITH THE ICE  * 45340000
453500*    EXPECTED BILL DATE DETERMINED FROM XIRG2820.               * 45350000
453600*                                                               * 45360000
453700*    PARAGRAPHS CALLED: B300 UPDATE XIRG027Y                    * 45370000
453800*                       E000 CALL ERRORS                        * 45380000
453900*                                                               * 45390000
454000***************************************************************** 45400000
454100 263Z-PROCESS-ICE-ACCOUNT.                                        45410000
454200                                                                  45420000
454300     PERFORM A000-TIMESTAMP                                       45430000
454400                                                                  45440000
454500     MOVE DB2-FMAT-DAT-TMSTMP                                     45450000
454600       TO INIT-ASSN-TMSTMP OF XIRG027Y                            45460000
454700                                                                  45470000
454800     IF BILL-CY-ALGN-DAT OF G2820LK1 = WS-DEFAULT-DAT             45480000
454900       MOVE BILL-CY-ALGN-DAT OF G2820LK1                          45490000
455000         TO GID-EXPTD-BILL-DAT OF XIRG027Y                        45500000
455100     ELSE                                                         45510000
455200       MOVE Z1010-NXT-BILL-DAT OF Z1010LK1                        45520000
455300         TO GID-EXPTD-BILL-DAT OF XIRG027Y                        45530000
455400     END-IF                                                       45540000
455500                                                                  45550000
455530     IF GID-EXPTD-BILL-DAT OF XIRG027Y(6:2) = WS-02-LIT           45553000
455540        AND GID-EXPTD-BILL-DAT OF XIRG027Y(9:2) = WS-29-LIT       45554000
455550        PERFORM V100-VLDT-DATE-NON-LEAP-YR                        45555000
455560     END-IF                                                       45556000
455570                                                                  45557000
455600     SET RESOURCE-NOT-AVAILABLE TO TRUE                           45560000
455700     MOVE ZERO TO WS-RETRY-CT                                     45570000
455800                                                                  45580000
455900     PERFORM B300-UPDATE-XIRG027Y                                 45590000
456000       UNTIL RESOURCE-AVAILABLE                                   45600000
456100          OR WS-RETRY-CT > WS-PROG-RETRY-NO                       45610000
456200                           OF WS-PREREQ-DATA (WS-SUP-IDX)         45620000
456300                                                                  45630000
456400     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            45640000
456500                      OF WS-PREREQ-DATA (WS-SUP-IDX)              45650000
456600       MOVE WS-2634 TO PROG-PAR-NO OF Z9000LK1                    45660000
456700       MOVE WS-3999 TO ERRR-CD OF E1000LK1                        45670000
456800                                                                  45680000
456900       SET ERRR-IDX TO 1                                          45690000
457000       MOVE WS-RESOURCE-MSG TO ERRR-DISPL-FLDS(ERRR-IDX)          45700000
457100       SET ERRR-IDX UP BY 1                                       45710000
457200       MOVE WS-XIRG027Y-MSG TO ERRR-DISPL-FLDS(ERRR-IDX)          45720000
457300       MOVE SQLCA TO SQLCA-AR OF Z9000LK1                         45730000
457400       MOVE WS-XIRG027Y-VIEW TO VW-NM OF Z9000LK1                 45740000
457500                                                                  45750000
457600       PERFORM E000-CALL-ERRORS                                   45760000
457700     END-IF.                                                      45770000
457800                                                                  45780000
457900     EJECT                                                        45790000
458000***************************************************************** 45800000
458100*                     2640 CREATE ID0400                        * 45810000
458200*                                                               * 45820000
458300*    THIS PARAGRAPH WILL CREATE THE ID0400 RECORDS              * 45830000
458400*                                                               * 45840000
458500*    PARAGRAPHS CALLED: C100 WRITE G280002O FILE                * 45850000
458600*                       E000 CALL ERRORS                        * 45860000
458700*                                                               * 45870000
458800***************************************************************** 45880000
458900 2640-CREATE-ID0400.                                              45890000
459000                                                                  45900000
459100     MOVE SPACES                  TO ID0400.                      45910000
459200     MOVE 'ID0400'                TO SRT-RCD-TYP                  45920000
459300                                  OF ID0400.                      45930000
459400     MOVE SND-ACCTG-OFC-CD        OF XIRG027Y                     45940000
459500     TO   SRT-SEND-RAO            OF ID0400.                      45950000
459600     MOVE BILL-ACCTG-OFC-CD       OF XIRG027Y                     45960000
459700     TO   SRT-BILL-RAO            OF ID0400.                      45970000
459800     MOVE EXCH-MSG-INV-NO         OF XIRG027Y                     45980000
459900     TO   SRT-INVOICE-NUM         OF ID0400.                      45990000
460000     MOVE ZEROS                                                   46000000
460100       TO SRT-RLTV-RCD-SEQ-NO     OF ID0400.                      46010000
460200     MOVE FIL-TYP                 OF XIRG022Y                     46020000
460300     TO   SRT-USG-FILE-TYP        OF ID0400.                      46030000
460400     MOVE ZERO                                                    46040000
460500     TO   SRT-USG-NULL-IND        OF ID0400.                      46050000
460600     MOVE TRMSN-TMSTMP            OF XIRG026Y                     46060000
460700     TO   SRT-PK-ID               OF ID0400.                      46070000
460800     MOVE TRMSN-SEQ-NO            OF XIRG026Y                     46080000
460900     TO   SRT-PK-SEQ-NO           OF ID0400.                      46090000
461000     MOVE 'ID0400'                TO RCD-ID                       46100000
461100                                  OF ID0400.                      46110000
461200     MOVE WS-EXCH-MSG-OBLGTN-ID                                   46120000
461300       TO OBLIGATION-ID           OF ID0400.                      46130000
461400     MOVE WS-SPLR-LOCN-ID                                         46140000
461500       TO IC-DATA-CENTER          OF ID0400.                      46150000
461600     MOVE PROG-STRT-TMSTMP        OF C2000LK1                     46160000
461700       TO WS-DB2-DAT                                              46170000
461800     MOVE WS-DB2-YY               TO WS-YY.                       46180000
461900     MOVE WS-DB2-MM               TO WS-MM.                       46190000
462000     MOVE WS-DB2-DD               TO WS-DD.                       46200000
462100     MOVE WS-DAT                                                  46210000
462200       TO CREATE-DATE             OF ID0400.                      46220000
462300     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            46230000
462400       TO WS-SPLR-ID-WORK.                                        46240000
462500*    DISPLAY 'WS-RETURNED-TRAIT ' WS-RETURNED-TRAIT               46250000
462600*    DISPLAY 'WS-SPLR-ID-1-4 (2:3) ' WS-SPLR-ID-1-4 (2:3)         46260000
462700     IF WS-USE-3DIGIT-SPLR-TRAIT                                  46270000
462800         MOVE WS-SPLR-ID-1-4 (2:3) TO ID0400 (104:3)              46280000
462900     ELSE                                                         46290000
463000         MOVE WS-SPLR-ID-1-4                                      46300000
463100           TO SPLR-ID                 OF ID0400                   46310000
463200     END-IF                                                       46320000
463300     MOVE CO-NO                   OF XIRG042Y                     46330000
463400       TO BELL-COMP-ID-NUM        OF ID0400.                      46340000
463500     MOVE ZEROS                   TO INDP-EC-IDENT-NUM            46350000
463600                                  OF ID0400.                      46360000
463700     MOVE WS-REV-RCVD-AMT         OF WS-AUA2                      46370000
463800       TO TOT-AMT-FIL-REV         OF ID0400.                      46380000
463900     ADD WS-INV-UNGID-AMT         OF WS-AUA4                      46390000
464000       TO WS-REV-REJD-AMT         OF WS-AUA2                      46400000
464100         GIVING TOT-AMT-REJ-REV   OF ID0400.                      46410000
464200     MOVE WS-INV-PSTD-AMT         OF WS-AUA4                      46420000
464300       TO TOT-AMT-PST-REV         OF ID0400.                      46430000
464400                                                                  46440000
464500     MOVE ID0400                  TO G280002O-OUT.                46450000
464600     SET WRITE-FILE               TO TRUE.                        46460000
464700     PERFORM C100-WRITE-G280002O-FILE.                            46470000
464800     IF STOP-PROCESS                                              46480000
464900         MOVE WS-2640            TO PROG-PAR-NO                   46490000
465000                                 OF Z9000LK1                      46500000
465100         SET ERRR-IDX            TO 1                             46510000
465200         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     46520000
465300         SET ERRR-IDX            UP BY 1                          46530000
465400         MOVE WS-WRITE-G280002O  TO ERRR-DISPL-FLDS(ERRR-IDX)     46540000
465500         PERFORM E000-CALL-ERRORS                                 46550000
465600     END-IF.                                                      46560000
465700                                                                  46570000
465800     EJECT                                                        46580000
465900***************************************************************** 46590000
466000*                     2650 UPDATE XIRG026Y                      * 46600000
466100*                                                               * 46610000
466200*    THIS PARAGRAPH WILL UPDATE THE Z4AUA4 TABLE                * 46620000
466300*                                                               * 46630000
466400*                                                               * 46640000
466500*    PARAGRAPHS CALLED: 2651 UPDATE XIRG026Y ENTRY              * 46650000
466600*                       E000 CALL ERRORS                        * 46660000
466700*                                                               * 46670000
466800***************************************************************** 46680000
466900 2650-UPDATE-XIRG026Y.                                            46690000
467000                                                                  46700000
467100     IF WS-TBL-TMSTMP(TBLX) <= SPACES                             46710000
467200      OR TBLX > WS-MAX-TBLX                                       46720000
467300        SET NO-MORE-TRANSMISSIONS TO TRUE                         46730000
467400     ELSE                                                         46740000
467500        MOVE DB2-FMAT-DAT-TMSTMP  OF Z1000LK1                     46750000
467600          TO ASSN-COMPLN-TMSTMP   OF XIRG026Y                     46760000
467700                                                                  46770000
467800        MOVE WS-TBL-TMSTMP(TBLX)                                  46780000
467900          TO TRMSN-TMSTMP         OF XIRG026Y                     46790000
468000                                                                  46800000
468100        MOVE WS-TBL-SEQ-NO(TBLX)                                  46810000
468200          TO TRMSN-SEQ-NO         OF XIRG026Y                     46820000
468300                                                                  46830000
468400        SET TBLX UP BY 1                                          46840000
468500                                                                  46850000
468600        SET RESOURCE-NOT-AVAILABLE TO TRUE                        46860000
468700        MOVE ZERO                 TO WS-RETRY-CT                  46870000
468800                                                                  46880000
468900        PERFORM 2651-UPDATE-XIRG026Y-ENTRY                        46890000
469000             UNTIL RESOURCE-AVAILABLE                             46900000
469100                     OR WS-RETRY-CT > WS-PROG-RETRY-NO            46910000
469200                                    OF WS-PREREQ-DATA (WS-SUP-IDX)46920000
469300                                                                  46930000
469400        IF WS-RETRY-CT > WS-PROG-RETRY-NO                         46940000
469500                              OF WS-PREREQ-DATA (WS-SUP-IDX)      46950000
469600            MOVE WS-2650          TO PROG-PAR-NO                  46960000
469700                                  OF Z9000LK1                     46970000
469800            MOVE WS-3999          TO ERRR-CD                      46980000
469900                                  OF E1000LK1                     46990000
470000            SET ERRR-IDX          TO 1                            47000000
470100            MOVE WS-RESOURCE-MSG TO ERRR-DISPL-FLDS(ERRR-IDX)     47010000
470200            SET ERRR-IDX          UP BY 1                         47020000
470300            MOVE WS-XIRG026Y-MSG TO ERRR-DISPL-FLDS(ERRR-IDX)     47030000
470400            MOVE SQLCA            TO SQLCA-AR                     47040000
470500                                  OF Z9000LK1                     47050000
470600            MOVE WS-XIRG026Y-VIEW TO VW-NM                        47060000
470700                                  OF Z9000LK1                     47070000
470800            PERFORM E000-CALL-ERRORS                              47080000
470900        END-IF                                                    47090000
471000     END-IF.                                                      47100000
471100                                                                  47110000
471200     EJECT                                                        47120000
471300***************************************************************** 47130000
471400*                     2651 UPDATE XIRG026Y ENTRY                * 47140000
471500*                                                               * 47150000
471600*    THIS PARAGRAPH UPDATE THE Z4AUA4 ENTRY                     * 47160000
471700*                                                               * 47170000
471800*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 47180000
471900*                                                               * 47190000
472000*                                                               * 47200000
472100***************************************************************** 47210000
472200 2651-UPDATE-XIRG026Y-ENTRY.                                      47220000
472300                                                                  47230000
472400     EXEC SQL                                                     47240000
472500        INCLUDE XIRG26U0                                          47250000
472600     END-EXEC.                                                    47260000
472700                                                                  47270000
472800     EVALUATE SQLCODE OF SQLCA                                    47280000
472900       WHEN SQL-CALL-SUCCESSFUL                                   47290000
473000          SET RESOURCE-AVAILABLE TO TRUE                          47300000
473100          ADD +1                 TO WS-XIRG026Y-UPDATE-CT         47310000
473200       WHEN SQL-SYSTEM-ERROR                                      47320000
473300       WHEN SQL-DEADLOCK                                          47330000
473400          ADD 1 TO WS-RETRY-CT                                    47340000
473500       WHEN OTHER                                                 47350000
473600            MOVE WS-2651          TO PROG-PAR-NO                  47360000
473700                                  OF Z9000LK1                     47370000
473800            MOVE WS-3999          TO ERRR-CD                      47380000
473900                                  OF E1000LK1                     47390000
474000            SET ERRR-IDX          TO 1                            47400000
474100            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    47410000
474200            SET ERRR-IDX          UP BY 1                         47420000
474300            MOVE WS-XIRG026Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    47430000
474400            SET ERRR-IDX          UP BY 1                         47440000
474500            MOVE TRMSN-TMSTMP     OF XIRG026Y                     47450000
474600              TO WS-TRAN-TS-TTS                                   47460000
474700            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    47470000
474800            MOVE SQLCA            TO SQLCA-AR                     47480000
474900                                  OF Z9000LK1                     47490000
475000            MOVE WS-XIRG026Y-VIEW TO VW-NM                        47500000
475100                                  OF Z9000LK1                     47510000
475200            PERFORM E000-CALL-ERRORS                              47520000
475300     END-EVALUATE.                                                47530000
475400                                                                  47540000
475500     EJECT                                                        47550000
475600***************************************************************** 47560000
475700*                     2660 CLOSE XIRG026Y                       * 47570000
475800*                                                               * 47580000
475900*    THIS PARAGRAPH WILL CLOSE THE Z4AUA4 CURSOR                * 47590000
476000*                                                               * 47600000
476100*    PARAGRAPHS CALLED: 2661 CLOSE XIRG026Y CURSOR              * 47610000
476200*                       E000 CALL ERRORS                        * 47620000
476300*                                                               * 47630000
476400***************************************************************** 47640000
476500 2660-CLOSE-XIRG026Y.                                             47650000
476600                                                                  47660000
476700     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        47670000
476800     MOVE ZERO                    TO WS-RETRY-CT.                 47680000
476900                                                                  47690000
477000     PERFORM 2661-CLOSE-XIRG026Y-CURSOR                           47700000
477100          UNTIL RESOURCE-AVAILABLE                                47710000
477200                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                47720000
477300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  47730000
477400                                                                  47740000
477500     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            47750000
477600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  47760000
477700            MOVE WS-2660          TO PROG-PAR-NO                  47770000
477800                                  OF Z9000LK1                     47780000
477900            MOVE WS-3999          TO ERRR-CD                      47790000
478000                                  OF E1000LK1                     47800000
478100            SET ERRR-IDX          TO 1                            47810000
478200            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    47820000
478300            SET ERRR-IDX          UP BY 1                         47830000
478400            MOVE WS-XIRG026Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    47840000
478500            MOVE SQLCA            TO SQLCA-AR                     47850000
478600                                  OF Z9000LK1                     47860000
478700            MOVE WS-XIRG026Y-VIEW TO VW-NM                        47870000
478800                                  OF Z9000LK1                     47880000
478900            PERFORM E000-CALL-ERRORS                              47890000
479000     END-IF.                                                      47900000
479100                                                                  47910000
479200     EJECT                                                        47920000
479300***************************************************************** 47930000
479400*                   2661 CLOSE XIRG026Y CURSOR                  * 47940000
479500*                                                               * 47950000
479600*    THIS PARAGRAPH CLOSES THE XIRG026Y CURSOR                  * 47960000
479700*                                                               * 47970000
479800*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 47980000
479900*                                                               * 47990000
480000***************************************************************** 48000000
480100 2661-CLOSE-XIRG026Y-CURSOR.                                      48010000
480200                                                                  48020000
480300     EXEC SQL                                                     48030000
480400          INCLUDE XIRG26K0                                        48040000
480500     END-EXEC.                                                    48050000
480600                                                                  48060000
480700     EVALUATE SQLCODE                                             48070000
480800       WHEN SQL-CALL-SUCCESSFUL                                   48080000
480900          SET RESOURCE-AVAILABLE TO TRUE                          48090000
481000       WHEN SQL-SYSTEM-ERROR                                      48100000
481100       WHEN SQL-DEADLOCK                                          48110000
481200          ADD 1 TO WS-RETRY-CT                                    48120000
481300       WHEN OTHER                                                 48130000
481400            MOVE WS-2661          TO PROG-PAR-NO                  48140000
481500                                  OF Z9000LK1                     48150000
481600            MOVE WS-3999          TO ERRR-CD                      48160000
481700                                  OF E1000LK1                     48170000
481800            SET ERRR-IDX          TO 1                            48180000
481900            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    48190000
482000            SET ERRR-IDX          UP BY 1                         48200000
482100            MOVE WS-XIRG026Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    48210000
482200            MOVE SQLCA            TO SQLCA-AR                     48220000
482300                                  OF Z9000LK1                     48230000
482400            MOVE WS-XIRG026Y-VIEW TO VW-NM                        48240000
482500                                  OF Z9000LK1                     48250000
482600            PERFORM E000-CALL-ERRORS                              48260000
482700      END-EVALUATE.                                               48270000
482800                                                                  48280000
482900     EJECT                                                        48290000
483000***************************************************************** 48300000
483100*                     2670 RETRIEVE AUA2 INFO                   * 48310000
483200*                                                               * 48320000
483300*    THIS PARAGRAPH WILL                                        * 48330000
483400*                                                               * 48340000
483500*    PARAGRAPHS CALLED:                                         * 48350000
483600*                                                               * 48360000
483700*                                                               * 48370000
483800***************************************************************** 48380000
483900 2670-RETRIEVE-AUA2-INFO.                                         48390000
484000                                                                  48400000
484100     PERFORM B400-DECLARE-OPEN-XIRG047Y.                          48410000
484200                                                                  48420000
484300     PERFORM B500-FETCH-XIRG047Y.                                 48430000
484400                                                                  48440000
484500     PERFORM UNTIL NO-MORE-XIRG047Y-ROWS                          48450000
484600         ADD REV-RCVD-AMT         OF XIRG047Y                     48460000
484700          TO WS-REV-RCVD-AMT      OF WS-AUA2                      48470000
484800         ADD REV-REJD-AMT         OF XIRG047Y                     48480000
484900          TO WS-REV-REJD-AMT      OF WS-AUA2                      48490000
485000         PERFORM B500-FETCH-XIRG047Y                              48500000
485100     END-PERFORM.                                                 48510000
485200     MOVE SPLR-LOCN-ID OF XIRG047Y                                48520000
485300       TO WS-SPLR-LOCN-ID.                                        48530000
485400                                                                  48540000
485500     PERFORM B600-CLOSE-XIRG047Y.                                 48550000
485600                                                                  48560000
485700     EJECT                                                        48570000
485800***************************************************************** 48580000
485900*                     2680 PROCESS AUA2 NULL ROWS               * 48590000
486000*                                                               * 48600000
486100*    THIS PARAGRAPH WILL PROCESS THE AUA2 ENTRIES FOR A NULL    * 48610000
486200*    FILE. FIRST AN ATTEMPT WILL BE MADE TO RETREIVE ROW(S)     * 48620000
486300*    FROM AUA2 ON THE MACHINE XIRG2800 IS RUNNING USING         * 48630000
486400*    XIRG047Y.  IF NO ROWS ARE FOUND XIRG064Y, WHICH IS A       * 48640000
486500*    DISTRIBUTED VIEW, LOCATED ON COACCT WILL BE USED.          * 48650000
486600*                                                               * 48660000
486700*    PARAGRAPHS CALLED: B400 DECLARE OPEN XIRG047Y              * 48670000
486800*                       B500 FETCH XIRG047Y                     * 48680000
486900*                       D000 PROCESS XIRG045Y                   * 48690000
487000*                       2685 PROCESS AUA2 DIST VIEW             * 48700000
487100*                       B600 CLOSE XIRG047Y                     * 48710000
487200*                                                               * 48720000
487300***************************************************************** 48730000
487400 2680-PROCESS-AUA2-NULL-ROWS.                                     48740000
487500                                                                  48750000
487600     PERFORM B400-DECLARE-OPEN-XIRG047Y.                          48760000
487700                                                                  48770000
487800     PERFORM B500-FETCH-XIRG047Y.                                 48780000
487900                                                                  48790000
488000     IF MORE-XIRG047Y-ROWS                                        48800000
488100                                                                  48810000
488200        PERFORM UNTIL NO-MORE-XIRG047Y-ROWS                       48820000
488300            IF  WS-EXCH-MSG-OBLGTN-ID    = SPACES                 48830000
488400            AND WS-BILL-ACCTG-OFC-CD     = SPACES                 48840000
488500                MOVE PK-OBLGTN-ID        OF XIRG047Y              48850000
488600                  TO WS-EXCH-MSG-OBLGTN-ID                        48860000
488700                MOVE BILL-ACCTG-OFC-CD   OF XIRG047Y              48870000
488800                  TO WS-BILL-ACCTG-OFC-CD                         48880000
488900            ELSE                                                  48890000
489000                PERFORM D000-PROCESS-XIRG045Y                     48900000
489100                MOVE PK-OBLGTN-ID        OF XIRG047Y              48910000
489200                  TO WS-EXCH-MSG-OBLGTN-ID                        48920000
489300                MOVE BILL-ACCTG-OFC-CD   OF XIRG047Y              48930000
489400               TO WS-BILL-ACCTG-OFC-CD                            48940000
489500            END-IF                                                48950000
489600            ADD REV-RCVD-AMT         OF XIRG047Y                  48960000
489700             TO WS-REV-RCVD-AMT      OF WS-AUA2                   48970000
489800            ADD REV-REJD-AMT         OF XIRG047Y                  48980000
489900             TO WS-REV-REJD-AMT      OF WS-AUA2                   48990000
490000            PERFORM B500-FETCH-XIRG047Y                           49000000
490100        END-PERFORM                                               49010000
490200        MOVE SPLR-LOCN-ID OF XIRG047Y                             49020000
490300          TO WS-SPLR-LOCN-ID                                      49030000
490400                                                                  49040000
490500     ELSE                                                         49050000
490600                                                                  49060000
490700        PERFORM 2685-PROCESS-AUA2-DIST-VIEW                       49070000
490800                                                                  49080000
490900     END-IF.                                                      49090000
491000                                                                  49100000
491100     PERFORM B600-CLOSE-XIRG047Y.                                 49110000
491200                                                                  49120000
491300     EJECT                                                        49130000
491400***************************************************************** 49140000
491500*                     2685 PROCESS AUA2 DIST VIEW               * 49150000
491600*                                                               * 49160000
491700*    THIS PARAGRAPH WILL RETREIVE THE AUA2 ENTRIES FROM THE     * 49170000
491800*    THE DISTRIBUTED VIEW, XIRG064Y.                            * 49180000
491900*                                                               * 49190000
492000*    PARAGRAPHS CALLED: A101-CALL-XIRZ7200                      * 49200000
492100*                       E000-CALL-ERRORS                        * 49210000
492200*                                                               * 49220000
492300***************************************************************** 49230000
492400 2685-PROCESS-AUA2-DIST-VIEW.                                     49240000
492500                                                                  49250000
492600                                                                  49260000
492700     MOVE SPLR-ID                 OF SPLR-TBL (SUP-IDX)           49270000
492800       TO SPLR-ID                 OF DA007LK1.                    49280000
492900     MOVE TRMSN-TMSTMP            OF XIRG026Y                     49290000
493000       TO TRMSN-TMSTMP            OF DA007LK1.                    49300000
493100     MOVE TRMSN-SEQ-NO            OF XIRG026Y                     49310000
493200       TO TRMSN-SEQ-NO            OF DA007LK1.                    49320000
493300     MOVE WS-PROG-RETRY-NO        OF WS-PREREQ-DATA(WS-SUP-IDX)   49330000
493400                                  TO PROG-RETRY-NO OF DA007LK1.   49340000
493500                                                                  49350000
493600*     CONNECT **********                                          49360000
493700      MOVE SPACES TO Z7200LK1.                                    49370000
493800      SET FUNC-CONNECT OF Z7200LK1 TO TRUE.                       49380000
493900      PERFORM A101-CALL-XIRZ7200 THRU A101-EXIT.                  49390000
494000*                                                                 49400000
494100      CALL PGM-XIRDA007 USING DA007LK1.                           49410000
494200                                                                  49420000
494300*     RESET  ***********                                          49430000
494400      SET FUNC-RESET   OF Z7200LK1 TO TRUE                        49440000
494500      PERFORM A101-CALL-XIRZ7200 THRU A101-EXIT                   49450000
494600*                                                                 49460000
494700     EVALUATE RTRN-CD OF DA007LK1                                 49470000
494800        WHEN ZEROS                                                49480000
494900            CONTINUE                                              49490000
495000        WHEN OTHER                                                49500000
495100            MOVE WS-2685             TO PROG-PAR-NO               49510000
495200                                     OF Z9000LK1                  49520000
495300            MOVE RTRN-CD OF DA007LK1 TO ERRR-CD OF E1000LK1       49530000
495400            SET  ERRR-IDX            TO 1                         49540000
495500            MOVE TRMSN-TMSTMP        OF DA007LK1                  49550000
495600              TO WS-TRAN-TS-TTS                                   49560000
495700            MOVE WS-TRAN-TS          TO ERRR-DISPL-FLDS(ERRR-IDX) 49570000
495800            MOVE WS-XIRG064Y-VIEW    TO VW-NM                     49580000
495900                                     OF Z9000LK1                  49590000
496000            PERFORM E000-CALL-ERRORS                              49600000
496100     END-EVALUATE.                                                49610000
496200                                                                  49620000
496300     PERFORM VARYING TABL-IDX FROM 1 BY 1                         49630000
496400             UNTIL TABL-IDX > WS-CNT-REC                          49640000
496500         IF  WS-EXCH-MSG-OBLGTN-ID    = SPACES                    49650000
496600         AND WS-BILL-ACCTG-OFC-CD     = SPACES                    49660000
496700             MOVE LT-PK-OBLGTN-ID (TABL-IDX)                      49670000
496800               TO WS-EXCH-MSG-OBLGTN-ID                           49680000
496900             MOVE LT-BILL-ACCTG-OFC-CD (TABL-IDX)                 49690000
497000               TO WS-BILL-ACCTG-OFC-CD                            49700000
497100         ELSE                                                     49710000
497200             PERFORM D000-PROCESS-XIRG045Y                        49720000
497300             MOVE LT-PK-OBLGTN-ID (TABL-IDX)                      49730000
497400               TO WS-EXCH-MSG-OBLGTN-ID                           49740000
497500             MOVE LT-BILL-ACCTG-OFC-CD (TABL-IDX)                 49750000
497600             TO WS-BILL-ACCTG-OFC-CD                              49760000
497700         END-IF                                                   49770000
497800         ADD LT-REV-RCVD-AMT (TABL-IDX)                           49780000
497900          TO WS-REV-RCVD-AMT      OF WS-AUA2                      49790000
498000         ADD LT-REV-REJD-AMT (TABL-IDX)                           49800000
498100          TO WS-REV-REJD-AMT      OF WS-AUA2                      49810000
498200     END-PERFORM.                                                 49820000
498300     SET TABL-IDX DOWN BY 1                                       49830000
498400     MOVE LT-SPLR-LOCN-ID (TABL-IDX)                              49840000
498500       TO WS-SPLR-LOCN-ID.                                        49850000
498600                                                                  49860000
498700     EJECT                                                        49870000
498800***************************************************************** 49880000
498900*                     2690 REVISED FINAL INSERT                   49890000
499000*                                                                 49900000
499100*    THIS PARAGRAPH WILL INSERT THE REVISED FINAL RECORD INTO   * 49910000
499200*    XY4CAA5T                                                     49920000
499300*    PARAGRAPHS CALLED: 2691 REVISED FINAL SQL                    49930000
499400*                       E000 CALL ERRORS                          49940000
499500*                                                                 49950000
499600***************************************************************** 49960000
499700 2690-REVISED-FINAL-INSERT.                                       49970000
499800                                                                  49980000
499900     INITIALIZE XIRG083Y.                                         49990000
500000     PERFORM A000-TIMESTAMP.                                      50000000
500100                                                                  50010000
500200     MOVE DB2-FMAT-DAT-TMSTMP     OF Z1000LK1                     50020000
500300       TO DAT-TMSTMP              OF XIRG083Y.                    50030000
500400     MOVE CUST-BLG-ACCT-ID        OF V1010LK1                     50040000
500500       TO CUST-BLG-ACCT-ID        OF XIRG083Y.                    50050000
500600     MOVE APPLCN-BLG-GR-ID        OF V1010LK1                     50060000
500700       TO APPLCN-BLG-GR-ID        OF XIRG083Y.                    50070000
500800     MOVE APPLCN-LOCN-ID          OF C2000LK1                     50080000
500900       TO APPLCN-LOCN-ID          OF XIRG083Y.                    50090000
501000     MOVE SPLR-ID                 OF C2000LK1                     50100000
501100       TO SPLR-ID                 OF XIRG083Y.                    50110000
501200     MOVE CURR-PRCSS-CY-DAT       OF C2000LK1                     50120000
501300       TO CURR-PRCSS-CY-DAT       OF XIRG083Y.                    50130000
501400     MOVE SPLR-INTRNL-SER-ID      OF V1010LK1                     50140000
501500       TO SPLR-INTRNL-SER-ID      OF XIRG083Y.                    50150000
501600     MOVE SPLR-PROD-STAT-CD       OF V1010LK1                     50160000
501700       TO SPLR-PROD-STAT-CD       OF XIRG083Y.                    50170000
501800     MOVE SPLR-PROD-TYP-CD        OF V1010LK1                     50180000
501900       TO SPLR-PROD-TYP-CD        OF XIRG083Y.                    50190000
502000     MOVE PROD-CNNCT-DAT          OF V1010LK1                     50200000
502100       TO PROD-CNNCT-DAT          OF XIRG083Y.                    50210000
502200     MOVE PROD-DISC-DAT           OF V1010LK1                     50220000
502300       TO PROD-DISC-DAT           OF XIRG083Y.                    50230000
502400     MOVE WS-DEFAULT-TMSTMP                                       50240000
502500       TO RVSD-FNL-TMSTMP         OF XIRG083Y.                    50250000
502600                                                                  50260000
502700                                                                  50270000
502800     SET RESOURCE-NOT-AVAILABLE TO TRUE.                          50280000
502900     MOVE ZERO                  TO WS-RETRY-CT.                   50290000
503000                                                                  50300000
503100     PERFORM 2691-INSERT-XIRG083Y-ENTRY                           50310000
503200             UNTIL RESOURCE-AVAILABLE                             50320000
503300             OR WS-RETRY-CT > WS-PROG-RETRY-NO                    50330000
503400                            OF WS-PREREQ-DATA (WS-SUP-IDX)        50340000
503500                                                                  50350000
503600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            50360000
503700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  50370000
503800            MOVE WS-2690          TO PROG-PAR-NO                  50380000
503900                                  OF Z9000LK1                     50390000
504000            MOVE WS-3999          TO ERRR-CD                      50400000
504100                                  OF E1000LK1                     50410000
504200            SET ERRR-IDX          TO 1                            50420000
504300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    50430000
504400            SET ERRR-IDX          UP BY 1                         50440000
504500            MOVE WS-XIRG083Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    50450000
504600            MOVE SQLCA            TO SQLCA-AR                     50460000
504700                                  OF Z9000LK1                     50470000
504800            MOVE WS-XIRG083Y-VIEW TO VW-NM                        50480000
504900                                  OF Z9000LK1                     50490000
505000            PERFORM E000-CALL-ERRORS                              50500000
505100     END-IF.                                                      50510000
505200     EJECT                                                        50520000
505300***************************************************************** 50530000
505400*                     2691 INSERT XIRG0083 ENTRY                  50540000
505500*                                                                 50550000
505600*    THIS PARAGRAPH WILL INSERT ENTRIES INTO THE XY4CAA5T TABLE * 50560000
505700*                                                                 50570000
505800*    PARAGRAPHS CALLED: E000 CALL ERRORS                          50580000
505900*                                                                 50590000
506000***************************************************************** 50600000
506100 2691-INSERT-XIRG083Y-ENTRY.                                      50610000
506200     EXEC SQL                                                     50620000
506300        INCLUDE XIRG083I                                          50630000
506400     END-EXEC.                                                    50640000
506500                                                                  50650000
506600     EVALUATE SQLCODE OF SQLCA                                    50660000
506700       WHEN SQL-CALL-SUCCESSFUL                                   50670000
506800          SET RESOURCE-AVAILABLE TO TRUE                          50680000
506900          ADD +1                 TO WS-XIRG083Y-INSERT-CT         50690000
507000       WHEN SQL-SYSTEM-ERROR                                      50700000
507100       WHEN SQL-DEADLOCK                                          50710000
507200          ADD 1 TO WS-RETRY-CT                                    50720000
507300       WHEN OTHER                                                 50730000
507400            MOVE WS-2691          TO PROG-PAR-NO                  50740000
507500                                  OF Z9000LK1                     50750000
507600            MOVE WS-3999          TO ERRR-CD                      50760000
507700                                  OF E1000LK1                     50770000
507800            SET ERRR-IDX          TO 1                            50780000
507900            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    50790000
508000            SET ERRR-IDX          UP BY 1                         50800000
508100            MOVE WS-XIRG083Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    50810000
508200            SET ERRR-IDX          UP BY 1                         50820000
508300            MOVE DAT-TMSTMP       OF XIRG083Y                     50830000
508400                                  TO ERRR-DISPL-FLDS(ERRR-IDX)    50840000
508500            MOVE SQLCA            TO SQLCA-AR                     50850000
508600                                  OF Z9000LK1                     50860000
508700            MOVE WS-XIRG083Y-VIEW TO VW-NM                        50870000
508800                                  OF Z9000LK1                     50880000
508900            PERFORM E000-CALL-ERRORS                              50890000
509000     END-EVALUATE.                                                50900000
509100     EJECT                                                        50910000
509200***************************************************************** 50920000
509300*                     2700 CREATE REVISED FINAL REC             * 50930000
509400*                                                               * 50940000
509500*    THIS PARAGRAPH WILL CREATE THE REVISED FINAL RECORD        * 50950000
509600*                                                               * 50960000
509700*    PARAGRAPHS CALLED: C000 WRITE G280001O FILE                * 50970000
509800*                       E000 CALL ERRORS                        * 50980000
509900*                                                               * 50990000
510000***************************************************************** 51000000
510100 2700-CREATE-REVISED-FINAL-REC.                                   51010000
510200     MOVE SPACES                TO IRZ9999I.                      51020000
510300     SET RCD-ID-TYP OF IRZ9999I TO TRUE.                          51030000
510400     MOVE CURR-SYS-DAT          OF C2000LK1                       51040000
510500     TO   CURR-SYS-DAT          OF IRZ9999I.                      51050000
510600     MOVE CURR-SYS-TM           OF C2000LK1                       51060000
510700     TO   CURR-SYS-TM           OF IRZ9999I.                      51070000
510800     MOVE ZEROS                 TO SEQ-CNTRL-NO                   51080000
510900                                OF IRZ9999I.                      51090000
511000     MOVE PROG-ID               OF C2000LK1                       51100000
511100     TO   ORIG-PROG-ID          OF IRZ9999I.                      51110000
511200     MOVE CURR-PRCSS-CY-NO      OF C2000LK1                       51120000
511300     TO   CURR-PRCSS-CY-NO      OF IRZ9999I.                      51130000
511400     MOVE CURR-PRCSS-CY-DAT     OF C2000LK1                       51140000
511500     TO   CURR-PRCSS-CY-DAT     OF IRZ9999I.                      51150000
511600     MOVE APPLCN-LOCN-ID        OF C2000LK1                       51160000
511700     TO   APPLCN-LOCN-ID        OF IRZ9999I.                      51170000
511800     MOVE WS-G280001O-CT        TO TRMTD-NO                       51180000
511900                                OF IRZ9999I.                      51190000
512000     ADD +1                     TO TRMTD-NO                       51200000
512100                                OF IRZ9999I.                      51210000
512200     MOVE IRZ9999I              TO G280001O-OUT.                  51220000
512300                                                                  51230000
512400     SET WRITE-FILE TO TRUE.                                      51240000
512500     PERFORM C000-WRITE-G280001O-FILE.                            51250000
512600                                                                  51260000
512700     IF STOP-PROCESS                                              51270000
512800         MOVE WS-2700            TO PROG-PAR-NO                   51280000
512900                                 OF Z9000LK1                      51290000
513000         SET ERRR-IDX            TO 1                             51300000
513100         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     51310000
513200         SET ERRR-IDX            UP BY 1                          51320000
513300         MOVE WS-WRITE-G280001O  TO ERRR-DISPL-FLDS(ERRR-IDX)     51330000
513400         PERFORM E000-CALL-ERRORS                                 51340000
513500     END-IF.                                                      51350000
513600                                                                  51360000
513700     EJECT                                                        51370000
513800***************************************************************** 51380000
513900*                     2800 END SUPPLIER                         * 51390000
514000*                                                               * 51400000
514100*    THIS PARAGRAPH WILL CALL XIRC4000 FOR THE END OF SUPPLIER  * 51410000
514200*    PROCESSING                                                 * 51420000
514300*                                                               * 51430000
514400*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 51440000
514500*                                                               * 51450000
514600*                                                               * 51460000
514700***************************************************************** 51470000
514800 2800-END-SUPPLIER.                                               51480000
514900                                                                  51490000
515000     IF SUP-IDX = 1                                               51500000
515100         MOVE C4000LK1      TO SPLR-TBL                           51510000
515200                            OF C4000TBL (SUP-IDX)                 51520000
515300     END-IF.                                                      51530000
515400                                                                  51540000
515500     PERFORM 2810-MOVE-COUNTS.                                    51550000
515600                                                                  51560000
515700     MOVE SPLR-TBL(SUP-IDX) TO C4000LK1.                          51570000
515800                                                                  51580000
515900     CALL PGM-XIRC4000 USING C4000LK1.                            51590000
516000                                                                  51600000
516100     EVALUATE TRUE                                                51610000
516200         WHEN RTRN-CD OF C4000LK1 = ZEROS                         51620000
516300           CONTINUE                                               51630000
516400         WHEN OTHER                                               51640000
516500            MOVE WS-2800          TO PROG-PAR-NO                  51650000
516600                                  OF Z9000LK1                     51660000
516700            SET ERRR-IDX          TO 1                            51670000
516800            MOVE WS-C4000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    51680000
516900            MOVE RTRN-CD          OF C4000LK1                     51690000
517000              TO ERRR-CD          OF E1000LK1                     51700000
517100            MOVE CMMN-SQLCA       OF C4000LK1                     51710000
517200              TO CMMN-SQLCA       OF Z9000LK1                     51720000
517300            PERFORM E000-CALL-ERRORS                              51730000
517400     END-EVALUATE.                                                51740000
517500                                                                  51750000
517600     EJECT                                                        51760000
517700***************************************************************** 51770000
517800*                     2810 MOVE COUNTS                          * 51780000
517900*                                                               * 51790000
518000*    THIS PARAGRAPH WILL MOVE THE ACCUMULATED COUNTS TO THE     * 51800000
518100*    C4000TBL                                                   * 51810000
518200*                                                               * 51820000
518300*    PARAGRAPHS CALLED: NONE                                    * 51830000
518400*                                                               * 51840000
518500***************************************************************** 51850000
518600 2810-MOVE-COUNTS.                                                51860000
518700                                                                  51870000
518800     MOVE WS-XIRG026Y-SELECT-CT   TO RCDS-SELD-NO                 51880000
518900                                  OF C4000TBL (SUP-IDX, 1).       51890000
519000     MOVE WS-XIRG026Y-UPDATE-CT   TO RCDS-UPDTD-NO                51900000
519100                                  OF C4000TBL (SUP-IDX, 1).       51910000
519200     MOVE WS-XIRG027Y-SELECT-CT   TO RCDS-SELD-NO                 51920000
519300                                  OF C4000TBL (SUP-IDX, 2).       51930000
519400     MOVE WS-XIRG027Y-UPDATE-CT   TO RCDS-UPDTD-NO                51940000
519500                                  OF C4000TBL (SUP-IDX, 2).       51950000
519600     MOVE WS-XIRG045Y-UPDATE-CT   TO RCDS-UPDTD-NO                51960000
519700                                  OF C4000TBL (SUP-IDX, 3).       51970000
519800     MOVE WS-XIRG045Y-INSERT-CT   TO RCDS-INSRTD-NO               51980000
519900                                  OF C4000TBL (SUP-IDX, 3).       51990000
520000     MOVE WS-UNGUIDES-CT          TO RCDS-WRTTN-NO                52000000
520100                                  OF C4000TBL (SUP-IDX, 4).       52010000
520200     MOVE WS-G280001O-CT          TO RCDS-WRTTN-NO                52020000
520300                                  OF C4000TBL (SUP-IDX, 5).       52030000
520400     MOVE WS-G280002O-CT          TO RCDS-WRTTN-NO                52040000
520500                                  OF C4000TBL (SUP-IDX, 6).       52050000
520600     MOVE WS-G280003O-CT          TO RCDS-WRTTN-NO                52060000
520700                                  OF C4000TBL (SUP-IDX, 7).       52070000
520800     MOVE WS-FIL-HDR-SEQ-NO       TO FIL-HDR-SEQ-NO               52080000
520900                                  OF C4000TBL (SUP-IDX, 7).       52090000
521000     MOVE WS-XIRG041Y-SELECT-CT   TO RCDS-SELD-NO                 52100000
521100                                  OF C4000TBL (SUP-IDX, 8).       52110000
521200     MOVE WS-XIRG046Y-DELETE-CT   TO RCDS-DLTD-NO                 52120000
521300                                  OF C4000TBL (SUP-IDX, 9).       52130000
521400     MOVE WS-XIRG057Y-SELECT-CT   TO RCDS-SELD-NO                 52140000
521500                                  OF C4000TBL (SUP-IDX, 10).      52150000
521600     MOVE WS-XIRG083Y-INSERT-CT   TO RCDS-INSRTD-NO               52160000
521700                                  OF C4000TBL (SUP-IDX, 11).      52170000
521800     EJECT                                                        52180000
521900***************************************************************** 52190000
522000*                     3000 TERMINATION                          * 52200000
522100*                                                               * 52210000
522200*    THIS PARAGRAPH CALL XIRC5000 FOR END OF PROGRAM PROCESSING * 52220000
522300*                                                               * 52230000
522400*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 52240000
522500*                                                               * 52250000
522600***************************************************************** 52260000
522700                                                                  52270000
522800 3000-TERMINATION.                                                52280000
522900                                                                  52290000
523000     INITIALIZE C5000LK1.                                         52300000
523100                                                                  52310000
523200     MOVE APPLCN-RGN-ID        OF C2000LK1                        52320000
523300       TO APPLCN-RGN-ID        OF C5000LK1.                       52330000
523400     MOVE APPLCN-LOCN-ID       OF C2000LK1                        52340000
523500       TO APPLCN-LOCN-ID       OF C5000LK1.                       52350000
523600     MOVE APPLCN-BLG-GR-ID     OF C2000LK1                        52360000
523700       TO APPLCN-BLG-GR-ID     OF C5000LK1.                       52370000
523800     MOVE FUNC-ID              OF C2000LK1                        52380000
523900       TO FUNC-ID              OF C5000LK1.                       52390000
524000     MOVE PROG-ID              OF C2000LK1                        52400000
524100       TO PROG-ID              OF C5000LK1.                       52410000
524200     MOVE CURR-PRCSS-CY-NO     OF C2000LK1                        52420000
524300       TO PRCSS-CY-NO          OF C5000LK1.                       52430000
524400     MOVE PROG-STRT-TMSTMP     OF C2000LK1                        52440000
524500       TO PROG-STRT-TMSTMP     OF C5000LK1.                       52450000
524600                                                                  52460000
524700     CALL PGM-XIRC5000 USING C5000LK1.                            52470000
524800                                                                  52480000
524900     EVALUATE TRUE                                                52490000
525000       WHEN RTRN-CD OF C5000LK1 = ZEROS                           52500000
525100         CONTINUE                                                 52510000
525200       WHEN OTHER                                                 52520000
525300            MOVE WS-3000          TO PROG-PAR-NO                  52530000
525400                                  OF Z9000LK1                     52540000
525500            SET ERRR-IDX          TO 1                            52550000
525600            MOVE WS-C5000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    52560000
525700            MOVE RTRN-CD          OF C5000LK1                     52570000
525800              TO ERRR-CD          OF E1000LK1                     52580000
525900            MOVE CMMN-SQLCA       OF C5000LK1                     52590000
526000              TO CMMN-SQLCA       OF Z9000LK1                     52600000
526100            PERFORM E000-CALL-ERRORS                              52610000
526200     END-EVALUATE.                                                52620000
526300                                                                  52630000
526400                                                                  52640000
526500     EJECT                                                        52650000
526600***************************************************************** 52660000
526700*                   A000 TIMESTAMP                              * 52670000
526800*                                                               * 52680000
526900*  THIS PARAGRAPH WILL CALL XIRZ1000 TO RETRIEVE THE CURRENT    * 52690000
527000*  TIMESTAMP.                                                   * 52700000
527100*                                                               * 52710000
527200*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 52720000
527300*                                                               * 52730000
527400***************************************************************** 52740000
527500 A000-TIMESTAMP.                                                  52750000
527600                                                                  52760000
527700     CALL PGM-XIRZ1000 USING Z1000LK1.                            52770000
527800                                                                  52780000
527900     EVALUATE TRUE                                                52790000
528000       WHEN RTRN-CD OF Z1000LK1 = ZEROS                           52800000
528100         CONTINUE                                                 52810000
528200       WHEN OTHER                                                 52820000
528300            MOVE WS-A000          TO PROG-PAR-NO                  52830000
528400                                  OF Z9000LK1                     52840000
528500            SET ERRR-IDX          TO 1                            52850000
528600            MOVE WS-Z1000-BAD-RTN TO ERRR-DISPL-FLDS(ERRR-IDX)    52860000
528700            MOVE RTRN-CD          OF Z1000LK1                     52870000
528800              TO ERRR-CD          OF E1000LK1                     52880000
528900            PERFORM E000-CALL-ERRORS                              52890000
529000     END-EVALUATE.                                                52900000
529100                                                                  52910000
529200                                                                  52920000
529300     EJECT                                                        52930000
529400***************************************************************** 52940000
529500*                 A100 COMMIT DATABASE                          * 52950000
529600*                                                               * 52960000
529700*    THIS PARAGRAPH WILL COMMIT THE DATABASE                    * 52970000
529800*                                                               * 52980000
529900*    PARAGRAPHS CALLED: NONE                                    * 52990000
530000*                                                               * 53000000
530100***************************************************************** 53010000
530200 A100-COMMIT-DATABASE.                                            53020000
530300     EXEC SQL                                                     53030000
530400        INCLUDE XIRRCOMM                                          53040000
530500     END-EXEC.                                                    53050000
530600     EJECT                                                        53060000
530700***************************************************************** 53070000
530800*                    A101-CALL-XIRZ7200                         * 53080000
530900*                                                               * 53090000
531000*  THIS PARAGRAPH PERFORMS THE FOLLOWING FUNCTIONS:             * 53100000
531100*                                                               * 53110000
531200*  1.  GET ALIAS REFERENCE AND SET THE DRDA CONNECTION OR CLOSE * 53120000
531300*      IT.                                                      * 53130000
531400*                                                               * 53140000
531500*    PARAGRAPHS CALLED: NONE.                                   * 53150000
531600*                                                               * 53160000
531700***************************************************************** 53170000
531800 A101-CALL-XIRZ7200.                                              53180000
531900                                                                  53190000
532000     MOVE WS-PROGRAM-NAME-LIT TO PROG-ID OF Z7200LK1.             53200000
532100     MOVE WS-XIRG064Y-VIEW    TO VW-NM   OF Z7200LK1.             53210000
532200                                                                  53220000
532300     CALL PGM-XIRZ7200    USING Z7200LK1.                         53230000
532400                                                                  53240000
532500     EVALUATE RTRN-CD OF Z7200LK1                                 53250000
532600     WHEN ZEROS                                                   53260000
532700         CONTINUE                                                 53270000
532800     WHEN OTHER                                                   53280000
532900         DISPLAY 'BAD REMOTE CONNECTION - XIRG2800'               53290000
533000         DISPLAY 'RETURN CODE FROM XIRZ7200' RTRN-CD OF Z7200LK1  53300000
533100         MOVE WS-3999      TO ERRR-CD OF E1000LK1                 53310000
533200         MOVE SQLCA-AR     OF Z7200LK1                            53320000
533300                           TO SQLCA-AR OF Z9000LK1                53330000
533400         PERFORM E000-CALL-ERRORS                                 53340000
533500     END-EVALUATE.                                                53350000
533600                                                                  53360000
533700 A101-EXIT.                                                       53370000
533800     EXIT.                                                        53380000
533900***************************************************************** 53390000
534000*                     A200 CREATE ID0300                        * 53400000
534100*                                                               * 53410000
534200*    THIS PARAGRAPH WILL CREATE THE ID0300 RECORDS              * 53420000
534300*                                                               * 53430000
534400*    PARAGRAPHS CALLED: C100 WRITE G280002O FILE                * 53440000
534500*                       E000 CALL ERRORS                        * 53450000
534600*                                                               * 53460000
534700***************************************************************** 53470000
534800 A200-CREATE-ID0300.                                              53480000
534900                                                                  53490000
535000     PERFORM B800-SELECT-XIRG041Y.                                53500000
535100     MOVE EXCH-MSG-INTFC-DA       OF XIRG041Y                     53510000
535200       TO E015121-LAYOUT.                                         53520000
535300                                                                  53530000
535400     MOVE SPACES                  TO ID0300.                      53540000
535500     MOVE 'ID0300'                TO SRT-RCD-TYP                  53550000
535600                                  OF ID0300.                      53560000
535700     MOVE SND-ACCTG-OFC-CD        OF XIRG027Y                     53570000
535800     TO   SRT-SEND-RAO            OF ID0300.                      53580000
535900     MOVE BILL-ACCTG-OFC-CD       OF XIRG027Y                     53590000
536000     TO   SRT-BILL-RAO            OF ID0300.                      53600000
536100     MOVE EXCH-MSG-INV-NO         OF XIRG027Y                     53610000
536200     TO   SRT-INVOICE-NUM         OF ID0300.                      53620000
536300     MOVE FIL-TYP                 OF XIRG022Y                     53630000
536400     TO   SRT-USG-FILE-TYP        OF ID0300.                      53640000
536500     MOVE ZERO                                                    53650000
536600     TO   SRT-USG-NULL-IND        OF ID0300.                      53660000
536700     MOVE TRMSN-TMSTMP            OF XIRG026Y                     53670000
536800     TO   SRT-PK-ID               OF ID0300.                      53680000
536900     MOVE TRMSN-SEQ-NO            OF XIRG026Y                     53690000
537000     TO   SRT-PK-SEQ-NO           OF ID0300.                      53700000
537100     MOVE 'ID0300'                TO RCD-ID                       53710000
537200                                  OF ID0300.                      53720000
537300     MOVE EXCH-MSG-OBLGTN-ID      OF XIRG027Y                     53730000
537400       TO OBLIGATION-ID           OF ID0300.                      53740000
537500     MOVE EXCH-MSG-INV-NO         OF XIRG027Y                     53750000
537600       TO INVOICE-NUM             OF ID0300.                      53760000
537700     MOVE EXCH-MSG-ACCT-NO        OF XIRG027Y                     53770000
537800       TO IC-ACCT-NUM             OF ID0300.                      53780000
537900     MOVE EXCH-MSG-DIV-ID         OF XIRG027Y                     53790000
538000       TO IC-DIVISION-ID          OF ID0300.                      53800000
538100     MOVE EXCH-MSG-CRTE-DAT       OF XIRG027Y                     53810000
538200       TO WS-DB2-DAT                                              53820000
538300     MOVE WS-DB2-YY               TO WS-YY.                       53830000
538400     MOVE WS-DB2-MM               TO WS-MM.                       53840000
538500     MOVE WS-DB2-DD               TO WS-DD.                       53850000
538600     MOVE WS-DAT                                                  53860000
538700       TO IC-EXTRACT-DATE         OF ID0300.                      53870000
538800     MOVE SND-ACCTG-OFC-CD        OF XIRG027Y                     53880000
538900       TO SEND-RAO                OF ID0300.                      53890000
539000     MOVE BILL-ACCTG-OFC-CD       OF XIRG027Y                     53900000
539100       TO BILL-RAO                OF ID0300.                      53910000
539200     MOVE TOT-REV-AMT             OF XIRG027Y                     53920000
539300       TO RECEIVED-REV-AMT        OF ID0300.                      53930000
539400     IF NO-DUPLICATES                                             53940000
539500        MOVE ERRR-CD                 OF E1000LK1                  53950000
539600          TO UNGUIDABLE-ERROR-COD    OF ID0300                    53960000
539700     ELSE                                                         53970000
539800        MOVE ERRR-CD                 OF XIRG057Y                  53980000
539900          TO UNGUIDABLE-ERROR-COD    OF ID0300                    53990000
540000     END-IF.                                                      54000000
540100     MOVE SUM21-BLG-NO            OF E015121-LAYOUT               54010000
540200       TO MASTER-BILL-NUM         OF ID0300.                      54020000
540300                                                                  54030000
540400     MOVE ID0300                  TO G280002O-OUT.                54040000
540500     SET WRITE-FILE               TO TRUE.                        54050000
540600     PERFORM C100-WRITE-G280002O-FILE.                            54060000
540700     IF STOP-PROCESS                                              54070000
540800         MOVE WS-A200            TO PROG-PAR-NO                   54080000
540900                                 OF Z9000LK1                      54090000
541000         SET ERRR-IDX            TO 1                             54100000
541100         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     54110000
541200         SET ERRR-IDX            UP BY 1                          54120000
541300         MOVE WS-WRITE-G280002O  TO ERRR-DISPL-FLDS(ERRR-IDX)     54130000
541400         PERFORM E000-CALL-ERRORS                                 54140000
541500     END-IF.                                                      54150000
541600                                                                  54160000
541700     EJECT                                                        54170000
541800***************************************************************** 54180000
541900*               A300 PACK HDR                                   * 54190000
542000*                                                               * 54200000
542100*    THIS PARAGRAPH PERFORMS THE FOLLOWING FUNCTIONS:           * 54210000
542200*    A) FORMATS THE E202207 LAYOUT.                             * 54220000
542300*                                                               * 54230000
542400***************************************************************** 54240000
542500 A300-PACK-HDR.                                                   54250000
542600     MOVE ZEROS                     TO E202207.                   54260000
542700     MOVE WS-RCD-202207-LIT         TO RCD-ID       OF E202207.   54270000
542800     MOVE WS-CURR-DAT               TO WS-DB2-DAT.                54280000
542900     MOVE WS-DB2-YY                 TO WS-YY.                     54290000
543000     MOVE WS-DB2-MM                 TO WS-MM.                     54300000
543100     MOVE WS-DB2-DD                 TO WS-DD.                     54310000
543200     MOVE WS-DAT                    TO DAT-CRTD     OF E202207.   54320000
543300                                                                  54330000
543400     ADD +1                         TO WS-FIL-HDR-SEQ-NO.         54340000
543500                                                                  54350000
543600     IF WS-FIL-HDR-SEQ-NO = WS-SEQ-NO-100                         54360000
543700        MOVE WS-SEQ-NO-1            TO WS-FIL-HDR-SEQ-NO          54370000
543800     END-IF.                                                      54380000
543900                                                                  54390000
544000     MOVE WS-FIL-HDR-SEQ-NO         TO INV-NO       OF E202207    54400000
544100                                       WS-INV-NO.                 54410000
544200     MOVE SUM21-CO-NO               TO CO-NO        OF E202207    54420000
544300                                       WS-CO-NO.                  54430000
544400     MOVE SUM21-BLG-RAO             TO FR-RAO       OF E202207    54440000
544500                                       WS-FR-RAO.                 54450000
544600     MOVE ZEROS                     TO SND-TO-RAO   OF E202207.   54460000
544700     MOVE SUM21-DIV-ID              TO IC-DA-CTR    OF E202207    54470000
544800                                       WS-DA-CTR.                 54480000
544900     MOVE WS-LT-7                   TO INDR-14      OF E202207.   54490000
545000     MOVE SPLR-ID OF SPLR-TBL(SUP-IDX)                            54500000
545100                                    TO WS-CURR-SPLR.              54510000
545200     MOVE WS-SPLR-NUM               TO CARR-ID      OF E202207.   54520000
545300     MOVE WS-LT-1                   TO INV-BILL-PK-TYP-IND        54530000
545400                                                    OF E202207    54540000
545500     MOVE WS-LT-1                   TO FIL-TYP      OF E202207.   54550000
545600     MOVE ZEROS                     TO GRND-TOT-RVN OF E202207.   54560000
545700     MOVE ZEROS                  TO GRND-TOT-RCD-CT OF E202207.   54570000
545800     MOVE WS-CURR-HH                TO WS-TIME-4-HH.              54580000
545900     MOVE WS-CURR-MIN               TO WS-TIME-4-MM.              54590000
546000     MOVE WS-TIME-4                 TO TM-CRTD      OF E202207.   54600000
546100     MOVE E202207                   TO G280003O-OUT.              54610000
546200     SET WRITE-FILE                 TO TRUE.                      54620000
546300     PERFORM C200-WRITE-G280003O-FILE.                            54630000
546400                                                                  54640000
546500     EJECT                                                        54650000
546600***************************************************************** 54660000
546700*                A400 PACK TRLR                                 * 54670000
546800*                                                               * 54680000
546900*    THIS PARAGRAPH PERFORMS THE FOLLOWING FUNCTIONS:           * 54690000
547000*    A) FORMATS THE E202208 LAYOUT.                             * 54700000
547100*                                                               * 54710000
547200***************************************************************** 54720000
547300 A400-PACK-TRLR.                                                  54730000
547400                                                                  54740000
547500     MOVE E202207                   TO E202208.                   54750000
547600     MOVE WS-RCD-202208-LIT         TO RCD-ID       OF E202208.   54760000
547700     MOVE WS-TOT-REV                TO GRND-TOT-RVN OF E202208.   54770000
547800     MOVE WS-TOT-REC-CT          TO GRND-TOT-RCD-CT OF E202208.   54780000
547900     MOVE E202208                   TO G280003O-OUT.              54790000
548000     MOVE WS-LT-1                   TO G280003O-OUT(209:1).       54800000
548100     SET WRITE-FILE                 TO TRUE.                      54810000
548200     PERFORM C200-WRITE-G280003O-FILE.                            54820000
548300                                                                  54830000
548400     EJECT                                                        54840000
548500***************************************************************** 54850000
548600*                     A500 CREATE EMI 015121                    * 54860000
548700*                                                               * 54870000
548800*    THIS PARAGRAPH WILL CREATE THE 015121 EMI RECORDS          * 54880000
548900*                                                               * 54890000
549000*    PARAGRAPHS CALLED: B800 SELECT XIRG041Y                    * 54900000
549100*                       C100 WRITE G280002O FILE                * 54910000
549200*                       E000 CALL ERRORS                        * 54920000
549300*                                                               * 54930000
549400***************************************************************** 54940000
549500 A500-CREATE-EMI-015121.                                          54950000
549600                                                                  54960000
549700     PERFORM B820-DECLARE-OPEN-XIRG041Y.                          54970000
549800     PERFORM B830-FETCH-XIRG041Y.                                 54980000
549900                                                                  54990000
550000     PERFORM UNTIL NO-MORE-XIRG041Y-ROWS                          55000000
550100                                                                  55010000
550200        IF USG-SEQ-NO OF XIRG041Y = WS-SEQ-NO-1                   55020000
550300           MOVE EXCH-MSG-INTFC-DA OF XIRG041Y                     55030000
550400                TO E015121-LAYOUT                                 55040000
550500                                                                  55050000
550600           IF CREATE-HDR                                          55060000
550700              SET DO-NOT-CREATE-HDR TO TRUE                       55070000
550800              MOVE ZEROS TO WS-TOT-REV                            55080000
550900                            WS-TOT-REC-CT                         55090000
551000              PERFORM A300-PACK-HDR                               55100000
551100           END-IF                                                 55110000
551200                                                                  55120000
551300           IF CREATE-TRLR                                         55130000
551400              AND WS-TOT-REC-CT > 0                               55140000
551500              SET DO-NOT-CREATE-TRLR TO TRUE                      55150000
551600              PERFORM A400-PACK-TRLR                              55160000
551700              PERFORM A300-PACK-HDR                               55170000
551800              MOVE ZEROS TO WS-TOT-REV                            55180000
551900                            WS-TOT-REC-CT                         55190000
552000           END-IF                                                 55200000
552100                                                                  55210000
552200           ADD SUM21-TOT-REV TO WS-TOT-REV                        55220000
552300                                                                  55230000
552400           IF NO-DUPLICATES                                       55240000
552500              MOVE ERRR-CD        OF XIRG046Y                     55250000
552600                TO SUM21-RTRN-CD  OF E015121-LAYOUT               55260000
552700           ELSE                                                   55270000
552800              MOVE ERRR-CD        OF XIRG057Y                     55280000
552900                TO SUM21-RTRN-CD  OF E015121-LAYOUT               55290000
553000           END-IF                                                 55300000
553100           MOVE E015121-LAYOUT       TO G280003O-OUT              55310000
553200        ELSE                                                      55320000
553300           MOVE EXCH-MSG-INTFC-DA OF XIRG041Y                     55330000
553400                                  TO G280003O-OUT                 55340000
553500        END-IF                                                    55350000
553600                                                                  55360000
553700        ADD +1                    TO WS-TOT-REC-CT                55370000
553800        SET WRITE-FILE            TO TRUE                         55380000
553900        PERFORM C200-WRITE-G280003O-FILE                          55390000
554000        IF STOP-PROCESS                                           55400000
554100            MOVE WS-A500         TO PROG-PAR-NO                   55410000
554200                                    OF Z9000LK1                   55420000
554300            SET ERRR-IDX         TO 1                             55430000
554400            MOVE WS-I-O-MSG      TO ERRR-DISPL-FLDS(ERRR-IDX)     55440000
554500            SET ERRR-IDX         UP BY 1                          55450000
554600            MOVE WS-WRITE-G280003O TO ERRR-DISPL-FLDS(ERRR-IDX)   55460000
554700            PERFORM E000-CALL-ERRORS                              55470000
554800        END-IF                                                    55480000
554900        PERFORM B830-FETCH-XIRG041Y                               55490000
555000     END-PERFORM.                                                 55500000
555100                                                                  55510000
555200     PERFORM B840-CLOSE-XIRG041Y.                                 55520000
555300                                                                  55530000
555400     EJECT                                                        55540000
555500***************************************************************** 55550000
555600*                     A600 CREATE GDF 015121                    * 55560000
555700*                                                               * 55570000
555800*    THIS PARAGRAPH WILL CREATE THE 015121 MBR RETURN RECORDS   * 55580000
555900*                                                               * 55590000
556000*    PARAGRAPHS CALLED: B800 SELECT XIRG041Y                    * 55600000
556100*                       C100 WRITE G280002O FILE                * 55610000
556200*                       E000 CALL ERRORS                        * 55620000
556300*                                                               * 55630000
556400***************************************************************** 55640000
556500 A600-CREATE-GDF-015121.                                          55650000
556600                                                                  55660000
556700     PERFORM B800-SELECT-XIRG041Y.                                55670000
556800                                                                  55680000
556900     MOVE SPACES                  TO E015121.                     55690000
557000                                                                  55700000
557100     MOVE EXCH-MSG-INTFC-DA       OF XIRG041Y                     55710000
557200       TO E015121-LAYOUT.                                         55720000
557300     IF NO-DUPLICATES                                             55730000
557400        MOVE ERRR-CD                 OF E1000LK1                  55740000
557500          TO SUM21-RTRN-CD           OF E015121-LAYOUT            55750000
557600     ELSE                                                         55760000
557700        MOVE ERRR-CD                 OF XIRG057Y                  55770000
557800          TO SUM21-RTRN-CD           OF E015121-LAYOUT            55780000
557900     END-IF.                                                      55790000
558000     MOVE '015121'                TO SRT-RCD-TYP                  55800000
558100                                  OF E015121.                     55810000
558200     MOVE SND-ACCTG-OFC-CD        OF XIRG027Y                     55820000
558300     TO   SRT-SEND-RAO            OF E015121.                     55830000
558400     MOVE BILL-ACCTG-OFC-CD       OF XIRG027Y                     55840000
558500     TO   SRT-BILL-RAO            OF E015121.                     55850000
558600     MOVE EXCH-MSG-INV-NO         OF XIRG027Y                     55860000
558700     TO   SRT-INVOICE-NUM         OF E015121.                     55870000
558800     MOVE FIL-TYP                 OF XIRG022Y                     55880000
558900     TO   SRT-USG-FILE-TYP        OF E015121.                     55890000
559000     MOVE ZERO                                                    55900000
559100     TO   SRT-USG-NULL-IND        OF E015121.                     55910000
559200     MOVE SPACES                                                  55920000
559300     TO   SRT-PK-ID               OF E015121.                     55930000
559400     MOVE ZEROS                                                   55940000
559500     TO   SRT-PK-SEQ-NO           OF E015121.                     55950000
559600                                                                  55960000
559700     MOVE E015121                 TO G280002O-OUT.                55970000
559800     SET WRITE-FILE               TO TRUE.                        55980000
559900     PERFORM C100-WRITE-G280002O-FILE.                            55990000
560000     IF STOP-PROCESS                                              56000000
560100         MOVE WS-A600            TO PROG-PAR-NO                   56010000
560200                                 OF Z9000LK1                      56020000
560300         SET ERRR-IDX            TO 1                             56030000
560400         MOVE WS-I-O-MSG         TO ERRR-DISPL-FLDS(ERRR-IDX)     56040000
560500         SET ERRR-IDX            UP BY 1                          56050000
560600         MOVE WS-WRITE-G280002O  TO ERRR-DISPL-FLDS(ERRR-IDX)     56060000
560700         PERFORM E000-CALL-ERRORS                                 56070000
560800     END-IF.                                                      56080000
560900                                                                  56090000
561000     EJECT                                                        56100000
561100***************************************************************** 56110000
561200*                   B000 DECLARE OPEN XIRG027Y                  * 56120000
561300*                                                               * 56130000
561400*    THIS PARAGRAPH WILL DECLARE AND OPEN THE VIEW XIRG027Y     * 56140000
561500*    INVOICE Z8USA1                                             * 56150000
561600*                                                               * 56160000
561700*    PARAGRAPHS CALLED: B001 OPEN XIRG027Y                      * 56170000
561800*                       E000 CALL ERRORS                        * 56180000
561900*                                                               * 56190000
562000***************************************************************** 56200000
562100 B000-DECLARE-OPEN-XIRG027Y.                                      56210000
562200                                                                  56220000
562300     MOVE SPLR-ID                 OF SPLR-TBL (SUP-IDX)           56230000
562400       TO SPLR-ID                 OF XIRG027Y.                    56240000
562500     MOVE TRMSN-TMSTMP            OF XIRG026Y                     56250000
562600       TO TRMSN-TMSTMP            OF XIRG027Y.                    56260000
562700     MOVE TRMSN-SEQ-NO            OF XIRG026Y                     56270000
562800       TO TRMSN-SEQ-NO            OF XIRG027Y.                    56280000
562900                                                                  56290000
563000     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        56300000
563100     MOVE ZERO                    TO WS-RETRY-CT.                 56310000
563200                                                                  56320000
563300     PERFORM B010-OPEN-XIRG027Y                                   56330000
563400          UNTIL RESOURCE-AVAILABLE                                56340000
563500                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                56350000
563600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  56360000
563700                                                                  56370000
563800     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            56380000
563900                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  56390000
564000            MOVE WS-B000          TO PROG-PAR-NO                  56400000
564100                                  OF Z9000LK1                     56410000
564200            MOVE WS-3999          TO ERRR-CD                      56420000
564300                                  OF E1000LK1                     56430000
564400            SET ERRR-IDX          TO 1                            56440000
564500            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    56450000
564600            SET ERRR-IDX          UP BY 1                         56460000
564700            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    56470000
564800            SET ERRR-IDX          UP BY 1                         56480000
564900            MOVE TRMSN-TMSTMP     OF XIRG026Y                     56490000
565000              TO WS-TRAN-TS-TTS                                   56500000
565100            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    56510000
565200            MOVE SQLCA            TO SQLCA-AR                     56520000
565300                                  OF Z9000LK1                     56530000
565400            MOVE WS-XIRG027Y-VIEW TO VW-NM                        56540000
565500                                  OF Z9000LK1                     56550000
565600            PERFORM E000-CALL-ERRORS                              56560000
565700     END-IF.                                                      56570000
565800                                                                  56580000
565900     EJECT                                                        56590000
566000***************************************************************** 56600000
566100*                   B010 OPEN XIRG027Y                          * 56610000
566200*                                                               * 56620000
566300*    THIS PARAGRAPH DECLARES AND OPENS XIRG027Y CURSOR          * 56630000
566400*                                                               * 56640000
566500*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 56650000
566600*                                                               * 56660000
566700***************************************************************** 56670000
566800 B010-OPEN-XIRG027Y.                                              56680000
566900                                                                  56690000
567000     EXEC SQL                                                     56700000
567100          INCLUDE XIRG27C0                                        56710000
567200     END-EXEC.                                                    56720000
567300                                                                  56730000
567400     EXEC SQL                                                     56740000
567500          INCLUDE XIRG27O0                                        56750000
567600     END-EXEC.                                                    56760000
567700                                                                  56770000
567800     EVALUATE SQLCODE OF SQLCA                                    56780000
567900       WHEN SQL-CALL-SUCCESSFUL                                   56790000
568000          SET RESOURCE-AVAILABLE TO TRUE                          56800000
568100       WHEN SQL-SYSTEM-ERROR                                      56810000
568200       WHEN SQL-DEADLOCK                                          56820000
568300          ADD 1 TO WS-RETRY-CT                                    56830000
568400       WHEN OTHER                                                 56840000
568500            MOVE WS-B010          TO PROG-PAR-NO                  56850000
568600                                  OF Z9000LK1                     56860000
568700            MOVE WS-3999          TO ERRR-CD                      56870000
568800                                  OF E1000LK1                     56880000
568900            SET ERRR-IDX          TO 1                            56890000
569000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    56900000
569100            SET ERRR-IDX          UP BY 1                         56910000
569200            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    56920000
569300            SET ERRR-IDX          UP BY 1                         56930000
569400            MOVE USG-ID           OF XIRG027Y                     56940000
569500              TO WS-USG-MSG-USG-ID                                56950000
569600            MOVE WS-USG-MSG       TO ERRR-DISPL-FLDS(ERRR-IDX)    56960000
569700            SET ERRR-IDX          UP BY 1                         56970000
569800            MOVE TRMSN-TMSTMP     OF XIRG026Y                     56980000
569900              TO WS-TRAN-TS-TTS                                   56990000
570000            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    57000000
570100            MOVE SQLCA            TO SQLCA-AR                     57010000
570200                                  OF Z9000LK1                     57020000
570300            MOVE WS-XIRG027Y-VIEW TO VW-NM                        57030000
570400                                  OF Z9000LK1                     57040000
570500            PERFORM E000-CALL-ERRORS                              57050000
570600      END-EVALUATE.                                               57060000
570700     EJECT                                                        57070000
570800***************************************************************** 57080000
570900*                   B100 FETCH XIRG027Y                         * 57090000
571000*                                                               * 57100000
571100*    THIS PARAGRAPH FETCHES THE NEXT INVOICE                    * 57110000
571200*                                                               * 57120000
571300*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 57130000
571400*                                                               * 57140000
571500***************************************************************** 57150000
571600 B100-FETCH-XIRG027Y.                                             57160000
571700                                                                  57170000
571800     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        57180000
571900     MOVE ZERO                    TO WS-RETRY-CT.                 57190000
572000                                                                  57200000
572100     PERFORM B110-FETCH-XIRG027Y-ENTRY                            57210000
572200          UNTIL RESOURCE-AVAILABLE                                57220000
572300                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                57230000
572400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  57240000
572500                                                                  57250000
572600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            57260000
572700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  57270000
572800            MOVE WS-B100          TO PROG-PAR-NO                  57280000
572900                                  OF Z9000LK1                     57290000
573000            MOVE WS-3999          TO ERRR-CD                      57300000
573100                                  OF E1000LK1                     57310000
573200            SET ERRR-IDX          TO 1                            57320000
573300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    57330000
573400            SET ERRR-IDX          UP BY 1                         57340000
573500            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    57350000
573600            SET ERRR-IDX          UP BY 1                         57360000
573700            MOVE TRMSN-TMSTMP     OF XIRG026Y                     57370000
573800              TO WS-TRAN-TS-TTS                                   57380000
573900            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    57390000
574000            MOVE SQLCA            TO SQLCA-AR                     57400000
574100                                  OF Z9000LK1                     57410000
574200            MOVE WS-XIRG027Y-VIEW TO VW-NM                        57420000
574300                                  OF Z9000LK1                     57430000
574400            PERFORM E000-CALL-ERRORS                              57440000
574500     END-IF.                                                      57450000
574600                                                                  57460000
574700     EJECT                                                        57470000
574800***************************************************************** 57480000
574900*                     B110 FETCH XIRG027Y ENTRY                 * 57490000
575000*                                                               * 57500000
575100*    THIS PARAGRAPH WILL FETCH THE NEXT INVOICE                 * 57510000
575200*                                                               * 57520000
575300*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 57530000
575400*                                                               * 57540000
575500*                                                               * 57550000
575600***************************************************************** 57560000
575700 B110-FETCH-XIRG027Y-ENTRY.                                       57570000
575800                                                                  57580000
575900     EXEC SQL                                                     57590000
576000          INCLUDE XIRG27F0                                        57600000
576100     END-EXEC.                                                    57610000
576200                                                                  57620000
576300     EVALUATE SQLCODE                                             57630000
576400       WHEN SQL-CALL-SUCCESSFUL                                   57640000
576500          SET RESOURCE-AVAILABLE TO TRUE                          57650000
576600          SET MORE-XIRG027Y-ROWS TO TRUE                          57660000
576700          ADD +1                 TO WS-XIRG027Y-SELECT-CT         57670000
576800       WHEN SQL-SYSTEM-ERROR                                      57680000
576900       WHEN SQL-DEADLOCK                                          57690000
577000          ADD 1 TO WS-RETRY-CT                                    57700000
577100       WHEN SQL-ROW-NOT-FOUND                                     57710000
577200          SET RESOURCE-AVAILABLE TO TRUE                          57720000
577300          SET NO-MORE-XIRG027Y-ROWS TO TRUE                       57730000
577400       WHEN OTHER                                                 57740000
577500            MOVE WS-B110          TO PROG-PAR-NO                  57750000
577600                                  OF Z9000LK1                     57760000
577700            MOVE WS-3999          TO ERRR-CD                      57770000
577800                                  OF E1000LK1                     57780000
577900            SET ERRR-IDX          TO 1                            57790000
578000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    57800000
578100            SET ERRR-IDX          UP BY 1                         57810000
578200            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    57820000
578300            SET ERRR-IDX          UP BY 1                         57830000
578400            MOVE TRMSN-TMSTMP     OF XIRG026Y                     57840000
578500              TO WS-TRAN-TS-TTS                                   57850000
578600            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    57860000
578700            MOVE SQLCA            TO SQLCA-AR                     57870000
578800                                  OF Z9000LK1                     57880000
578900            MOVE WS-XIRG027Y-VIEW TO VW-NM                        57890000
579000                                  OF Z9000LK1                     57900000
579100            PERFORM E000-CALL-ERRORS                              57910000
579200      END-EVALUATE.                                               57920000
579300                                                                  57930000
579400     EJECT                                                        57940000
579500***************************************************************** 57950000
579600*                   B200 CLOSE XIRG027Y                         * 57960000
579700*                                                               * 57970000
579800*    THIS PARAGRAPH WILL CLOSE THE INVOICE CURSOR               * 57980000
579900*                                                               * 57990000
580000*    PARAGRAPHS CALLED: B210 CLOSE XIRG027Y CURSOR              * 58000000
580100*                       E000 CALL ERRORS                        * 58010000
580200*                                                               * 58020000
580300***************************************************************** 58030000
580400 B200-CLOSE-XIRG027Y.                                             58040000
580500                                                                  58050000
580600     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        58060000
580700     MOVE ZERO                    TO WS-RETRY-CT.                 58070000
580800                                                                  58080000
580900     PERFORM B210-CLOSE-XIRG027Y-CURSOR                           58090000
581000          UNTIL RESOURCE-AVAILABLE                                58100000
581100                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                58110000
581200                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  58120000
581300                                                                  58130000
581400     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            58140000
581500                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  58150000
581600            MOVE WS-B200          TO PROG-PAR-NO                  58160000
581700                                  OF Z9000LK1                     58170000
581800            MOVE WS-3999          TO ERRR-CD                      58180000
581900                                  OF E1000LK1                     58190000
582000            SET ERRR-IDX          TO 1                            58200000
582100            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    58210000
582200            SET ERRR-IDX          UP BY 1                         58220000
582300            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    58230000
582400            SET ERRR-IDX          UP BY 1                         58240000
582500            MOVE TRMSN-TMSTMP     OF XIRG026Y                     58250000
582600              TO WS-TRAN-TS-TTS                                   58260000
582700            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    58270000
582800            MOVE SQLCA            TO SQLCA-AR                     58280000
582900                                  OF Z9000LK1                     58290000
583000            MOVE WS-XIRG027Y-VIEW TO VW-NM                        58300000
583100                                  OF Z9000LK1                     58310000
583200            PERFORM E000-CALL-ERRORS                              58320000
583300     END-IF.                                                      58330000
583400                                                                  58340000
583500     EJECT                                                        58350000
583600***************************************************************** 58360000
583700*                   B210 CLOSE XIRG027Y CURSOR                  * 58370000
583800*                                                               * 58380000
583900*    THIS PARAGRAPH CLOSES THE XIRG027Y CURSOR                  * 58390000
584000*                                                               * 58400000
584100*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 58410000
584200*                                                               * 58420000
584300***************************************************************** 58430000
584400 B210-CLOSE-XIRG027Y-CURSOR.                                      58440000
584500                                                                  58450000
584600     EXEC SQL                                                     58460000
584700          INCLUDE XIRG27K0                                        58470000
584800     END-EXEC.                                                    58480000
584900                                                                  58490000
585000     EVALUATE SQLCODE                                             58500000
585100       WHEN SQL-CALL-SUCCESSFUL                                   58510000
585200          SET RESOURCE-AVAILABLE TO TRUE                          58520000
585300       WHEN SQL-SYSTEM-ERROR                                      58530000
585400       WHEN SQL-DEADLOCK                                          58540000
585500          ADD 1 TO WS-RETRY-CT                                    58550000
585600       WHEN OTHER                                                 58560000
585700            MOVE WS-B210          TO PROG-PAR-NO                  58570000
585800                                  OF Z9000LK1                     58580000
585900            MOVE WS-3999          TO ERRR-CD                      58590000
586000                                  OF E1000LK1                     58600000
586100            SET ERRR-IDX          TO 1                            58610000
586200            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    58620000
586300            SET ERRR-IDX          UP BY 1                         58630000
586400            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    58640000
586500            SET ERRR-IDX          UP BY 1                         58650000
586600            MOVE TRMSN-TMSTMP     OF XIRG026Y                     58660000
586700              TO WS-TRAN-TS-TTS                                   58670000
586800            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    58680000
586900            MOVE SQLCA            TO SQLCA-AR                     58690000
587000                                  OF Z9000LK1                     58700000
587100            MOVE WS-XIRG027Y-VIEW TO VW-NM                        58710000
587200                                  OF Z9000LK1                     58720000
587300            PERFORM E000-CALL-ERRORS                              58730000
587400      END-EVALUATE.                                               58740000
587500                                                                  58750000
587600     EJECT                                                        58760000
587700***************************************************************** 58770000
587800*                   B300 UPDATE XIRG027Y                        * 58780000
587900*                                                               * 58790000
588000*    THIS PARAGRAPH WILL UPDATE THE INVOICE INIT-ASSN-TMSTMP AND* 58800000
588100*    THE GID-EXPTD-BILL-DAT                                     * 58810000
588200*                                                               * 58820000
588300*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 58830000
588400*                                                               * 58840000
588500***************************************************************** 58850000
588600 B300-UPDATE-XIRG027Y.                                            58860000
588700                                                                  58870000
588800     EXEC SQL                                                     58880000
588900        INCLUDE XIRG27U0                                          58890000
589000     END-EXEC.                                                    58900000
589100                                                                  58910000
589200     EVALUATE SQLCODE OF SQLCA                                    58920000
589300       WHEN SQL-CALL-SUCCESSFUL                                   58930000
589400          SET RESOURCE-AVAILABLE TO TRUE                          58940000
589500          ADD +1                 TO WS-XIRG027Y-UPDATE-CT         58950000
589600       WHEN SQL-SYSTEM-ERROR                                      58960000
589700       WHEN SQL-DEADLOCK                                          58970000
589800          ADD 1 TO WS-RETRY-CT                                    58980000
589900       WHEN OTHER                                                 58990000
590000            MOVE WS-B300          TO PROG-PAR-NO                  59000000
590100                                  OF Z9000LK1                     59010000
590200            MOVE WS-3999          TO ERRR-CD                      59020000
590300                                  OF E1000LK1                     59030000
590400            SET ERRR-IDX          TO 1                            59040000
590500            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    59050000
590600            SET ERRR-IDX          UP BY 1                         59060000
590700            MOVE WS-XIRG027Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    59070000
590800            SET ERRR-IDX          UP BY 1                         59080000
590900            MOVE TRMSN-TMSTMP     OF XIRG026Y                     59090000
591000              TO WS-TRAN-TS-TTS                                   59100000
591100            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    59110000
591200            MOVE SQLCA            TO SQLCA-AR                     59120000
591300                                  OF Z9000LK1                     59130000
591400            MOVE WS-XIRG027Y-VIEW TO VW-NM                        59140000
591500                                  OF Z9000LK1                     59150000
591600            PERFORM E000-CALL-ERRORS                              59160000
591700     END-EVALUATE.                                                59170000
591800                                                                  59180000
591900     EJECT                                                        59190000
592000***************************************************************** 59200000
592100*                   B400 DECLARE OPEN XIRG047Y                  * 59210000
592200*                                                               * 59220000
592300*    THIS PARAGRAPH WILL DECLARE AND OPEN THE VIEW XIRG047Y     * 59230000
592400*    TRANSMISSION STATUS (AUA1) AND PACK STATUS (AUA2)          * 59240000
592500*                                                               * 59250000
592600*    PARAGRAPHS CALLED: B410 OPEN XIRG047Y                      * 59260000
592700*                       E000 CALL ERRORS                        * 59270000
592800*                                                               * 59280000
592900***************************************************************** 59290000
593000 B400-DECLARE-OPEN-XIRG047Y.                                      59300000
593100                                                                  59310000
593200     MOVE SPLR-ID                 OF SPLR-TBL (SUP-IDX)           59320000
593300       TO SPLR-ID                 OF XIRG047Y.                    59330000
593400     MOVE TRMSN-TMSTMP            OF XIRG026Y                     59340000
593500       TO TRMSN-TMSTMP            OF XIRG047Y.                    59350000
593600     MOVE TRMSN-SEQ-NO            OF XIRG026Y                     59360000
593700       TO TRMSN-SEQ-NO            OF XIRG047Y.                    59370000
593800                                                                  59380000
593900     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        59390000
594000     MOVE ZERO                    TO WS-RETRY-CT.                 59400000
594100                                                                  59410000
594200     PERFORM B410-OPEN-XIRG047Y                                   59420000
594300          UNTIL RESOURCE-AVAILABLE                                59430000
594400                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                59440000
594500                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  59450000
594600                                                                  59460000
594700     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            59470000
594800                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  59480000
594900            MOVE WS-B400          TO PROG-PAR-NO                  59490000
595000                                  OF Z9000LK1                     59500000
595100            MOVE WS-3999          TO ERRR-CD                      59510000
595200                                  OF E1000LK1                     59520000
595300            SET ERRR-IDX          TO 1                            59530000
595400            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    59540000
595500            SET ERRR-IDX          UP BY 1                         59550000
595600            MOVE WS-XIRG047Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    59560000
595700            SET ERRR-IDX          UP BY 1                         59570000
595800            MOVE WS-OPEN-CSR-V047-ERRR                            59580000
595900              TO ERRR-DISPL-FLDS(ERRR-IDX)                        59590000
596000            SET ERRR-IDX          UP BY 1                         59600000
596100            MOVE TRMSN-TMSTMP     OF XIRG047Y                     59610000
596200              TO WS-TRAN-TS-TTS                                   59620000
596300            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    59630000
596400            MOVE SQLCA            TO SQLCA-AR                     59640000
596500                                  OF Z9000LK1                     59650000
596600            MOVE WS-XIRG047Y-VIEW TO VW-NM                        59660000
596700                                  OF Z9000LK1                     59670000
596800            PERFORM E000-CALL-ERRORS                              59680000
596900     END-IF.                                                      59690000
597000                                                                  59700000
597100     EJECT                                                        59710000
597200***************************************************************** 59720000
597300*                   B410 OPEN XIRG047Y                          * 59730000
597400*                                                               * 59740000
597500*    THIS PARAGRAPH DECLARES AND OPENS XIRG047Y CURSOR          * 59750000
597600*                                                               * 59760000
597700*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 59770000
597800*                                                               * 59780000
597900***************************************************************** 59790000
598000 B410-OPEN-XIRG047Y.                                              59800000
598100                                                                  59810000
598200     EXEC SQL                                                     59820000
598300          INCLUDE XIRG47C0                                        59830000
598400     END-EXEC.                                                    59840000
598500                                                                  59850000
598600     EXEC SQL                                                     59860000
598700          INCLUDE XIRG47O0                                        59870000
598800     END-EXEC.                                                    59880000
598900                                                                  59890000
599000     EVALUATE SQLCODE OF SQLCA                                    59900000
599100       WHEN SQL-CALL-SUCCESSFUL                                   59910000
599200          SET RESOURCE-AVAILABLE TO TRUE                          59920000
599300       WHEN SQL-SYSTEM-ERROR                                      59930000
599400       WHEN SQL-DEADLOCK                                          59940000
599500          ADD 1 TO WS-RETRY-CT                                    59950000
599600       WHEN OTHER                                                 59960000
599700            MOVE WS-B410          TO PROG-PAR-NO                  59970000
599800                                  OF Z9000LK1                     59980000
599900            MOVE WS-3999          TO ERRR-CD                      59990000
600000                                  OF E1000LK1                     60000000
600100            SET ERRR-IDX          TO 1                            60010000
600200            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    60020000
600300            SET ERRR-IDX          UP BY 1                         60030000
600400            MOVE WS-XIRG047Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    60040000
600500            SET ERRR-IDX          UP BY 1                         60050000
600600            MOVE WS-OPEN-CSR-V047-ERRR                            60060000
600700              TO ERRR-DISPL-FLDS(ERRR-IDX)                        60070000
600800            SET ERRR-IDX          UP BY 1                         60080000
600900            MOVE TRMSN-TMSTMP     OF XIRG047Y                     60090000
601000              TO WS-TRAN-TS-TTS                                   60100000
601100            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    60110000
601200            MOVE SQLCA            TO SQLCA-AR                     60120000
601300                                  OF Z9000LK1                     60130000
601400            MOVE WS-XIRG047Y-VIEW TO VW-NM                        60140000
601500                                  OF Z9000LK1                     60150000
601600            PERFORM E000-CALL-ERRORS                              60160000
601700      END-EVALUATE.                                               60170000
601800     EJECT                                                        60180000
601900***************************************************************** 60190000
602000*                   B500 FETCH XIRG047Y                         * 60200000
602100*                                                               * 60210000
602200*    THIS PARAGRAPH FETCHES THE NEXT TRANSMISSION PACK          * 60220000
602300*                                                               * 60230000
602400*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 60240000
602500*                                                               * 60250000
602600***************************************************************** 60260000
602700 B500-FETCH-XIRG047Y.                                             60270000
602800                                                                  60280000
602900     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        60290000
603000     MOVE ZERO                    TO WS-RETRY-CT.                 60300000
603100                                                                  60310000
603200     PERFORM B510-FETCH-XIRG047Y-ENTRY                            60320000
603300          UNTIL RESOURCE-AVAILABLE                                60330000
603400                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                60340000
603500                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  60350000
603600                                                                  60360000
603700     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            60370000
603800                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  60380000
603900            MOVE WS-B500          TO PROG-PAR-NO                  60390000
604000                                  OF Z9000LK1                     60400000
604100            MOVE WS-3999          TO ERRR-CD                      60410000
604200                                  OF E1000LK1                     60420000
604300            SET ERRR-IDX          TO 1                            60430000
604400            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    60440000
604500            SET ERRR-IDX          UP BY 1                         60450000
604600            MOVE WS-XIRG047Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    60460000
604700            SET ERRR-IDX          UP BY 1                         60470000
604800            MOVE WS-FETCH-CSR-V047-ERRR                           60480000
604900              TO ERRR-DISPL-FLDS(ERRR-IDX)                        60490000
605000            SET ERRR-IDX          UP BY 1                         60500000
605100            MOVE TRMSN-TMSTMP     OF XIRG047Y                     60510000
605200              TO WS-TRAN-TS-TTS                                   60520000
605300            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    60530000
605400            MOVE SQLCA            TO SQLCA-AR                     60540000
605500                                  OF Z9000LK1                     60550000
605600            MOVE WS-XIRG047Y-VIEW TO VW-NM                        60560000
605700                                  OF Z9000LK1                     60570000
605800            PERFORM E000-CALL-ERRORS                              60580000
605900     END-IF.                                                      60590000
606000                                                                  60600000
606100     EJECT                                                        60610000
606200***************************************************************** 60620000
606300*                     B510 FETCH XIRG047Y ENTRY                 * 60630000
606400*                                                               * 60640000
606500*    THIS PARAGRAPH WILL FETCH THE NEXT INVOICE                 * 60650000
606600*                                                               * 60660000
606700*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 60670000
606800*                                                               * 60680000
606900*                                                               * 60690000
607000***************************************************************** 60700000
607100 B510-FETCH-XIRG047Y-ENTRY.                                       60710000
607200                                                                  60720000
607300     EXEC SQL                                                     60730000
607400          INCLUDE XIRG47F0                                        60740000
607500     END-EXEC.                                                    60750000
607600                                                                  60760000
607700     EVALUATE SQLCODE                                             60770000
607800       WHEN SQL-CALL-SUCCESSFUL                                   60780000
607900          SET RESOURCE-AVAILABLE TO TRUE                          60790000
608000          SET MORE-XIRG047Y-ROWS TO TRUE                          60800000
608100       WHEN SQL-SYSTEM-ERROR                                      60810000
608200       WHEN SQL-DEADLOCK                                          60820000
608300          ADD 1 TO WS-RETRY-CT                                    60830000
608400       WHEN SQL-ROW-NOT-FOUND                                     60840000
608500          SET RESOURCE-AVAILABLE TO TRUE                          60850000
608600          SET NO-MORE-XIRG047Y-ROWS TO TRUE                       60860000
608700       WHEN OTHER                                                 60870000
608800            MOVE WS-B510          TO PROG-PAR-NO                  60880000
608900                                  OF Z9000LK1                     60890000
609000            MOVE WS-3999          TO ERRR-CD                      60900000
609100                                  OF E1000LK1                     60910000
609200            SET ERRR-IDX          TO 1                            60920000
609300            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    60930000
609400            SET ERRR-IDX          UP BY 1                         60940000
609500            MOVE WS-XIRG047Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    60950000
609600            SET ERRR-IDX          UP BY 1                         60960000
609700            MOVE WS-FETCH-CSR-V047-ERRR                           60970000
609800              TO ERRR-DISPL-FLDS(ERRR-IDX)                        60980000
609900            SET ERRR-IDX          UP BY 1                         60990000
610000            MOVE TRMSN-TMSTMP     OF XIRG047Y                     61000000
610100              TO WS-TRAN-TS-TTS                                   61010000
610200            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    61020000
610300            MOVE SQLCA            TO SQLCA-AR                     61030000
610400                                  OF Z9000LK1                     61040000
610500            MOVE WS-XIRG047Y-VIEW TO VW-NM                        61050000
610600                                  OF Z9000LK1                     61060000
610700            PERFORM E000-CALL-ERRORS                              61070000
610800      END-EVALUATE.                                               61080000
610900                                                                  61090000
611000     EJECT                                                        61100000
611100***************************************************************** 61110000
611200*                   B600 CLOSE XIRG047Y                         * 61120000
611300*                                                               * 61130000
611400*    THIS PARAGRAPH WILL CLOSE THE TRANSMISSION PACK            * 61140000
611500*                                                               * 61150000
611600*    PARAGRAPHS CALLED: B610 CLOSE XIRG047Y CURSOR              * 61160000
611700*                       E000 CALL ERRORS                        * 61170000
611800*                                                               * 61180000
611900***************************************************************** 61190000
612000 B600-CLOSE-XIRG047Y.                                             61200000
612100                                                                  61210000
612200     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        61220000
612300     MOVE ZERO                    TO WS-RETRY-CT.                 61230000
612400                                                                  61240000
612500     PERFORM B610-CLOSE-XIRG047Y-CURSOR                           61250000
612600          UNTIL RESOURCE-AVAILABLE                                61260000
612700                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                61270000
612800                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  61280000
612900                                                                  61290000
613000     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            61300000
613100                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  61310000
613200            MOVE WS-B600          TO PROG-PAR-NO                  61320000
613300                                  OF Z9000LK1                     61330000
613400            MOVE WS-3999          TO ERRR-CD                      61340000
613500                                  OF E1000LK1                     61350000
613600            SET ERRR-IDX          TO 1                            61360000
613700            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    61370000
613800            SET ERRR-IDX          UP BY 1                         61380000
613900            MOVE WS-XIRG047Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    61390000
614000            SET ERRR-IDX          UP BY 1                         61400000
614100            MOVE WS-CLOSE-CSR-V047-ERRR                           61410000
614200              TO ERRR-DISPL-FLDS(ERRR-IDX)                        61420000
614300            SET ERRR-IDX          UP BY 1                         61430000
614400            MOVE TRMSN-TMSTMP     OF XIRG047Y                     61440000
614500              TO WS-TRAN-TS-TTS                                   61450000
614600            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    61460000
614700            MOVE SQLCA            TO SQLCA-AR                     61470000
614800                                  OF Z9000LK1                     61480000
614900            MOVE WS-XIRG047Y-VIEW TO VW-NM                        61490000
615000                                  OF Z9000LK1                     61500000
615100            PERFORM E000-CALL-ERRORS                              61510000
615200     END-IF.                                                      61520000
615300                                                                  61530000
615400     EJECT                                                        61540000
615500***************************************************************** 61550000
615600*                   B610 CLOSE XIRG047Y CURSOR                  * 61560000
615700*                                                               * 61570000
615800*    THIS PARAGRAPH CLOSES THE XIRG047Y CURSOR                  * 61580000
615900*                                                               * 61590000
616000*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 61600000
616100*                                                               * 61610000
616200***************************************************************** 61620000
616300 B610-CLOSE-XIRG047Y-CURSOR.                                      61630000
616400                                                                  61640000
616500     EXEC SQL                                                     61650000
616600          INCLUDE XIRG47K0                                        61660000
616700     END-EXEC.                                                    61670000
616800                                                                  61680000
616900     EVALUATE SQLCODE                                             61690000
617000       WHEN SQL-CALL-SUCCESSFUL                                   61700000
617100          SET RESOURCE-AVAILABLE TO TRUE                          61710000
617200       WHEN SQL-SYSTEM-ERROR                                      61720000
617300       WHEN SQL-DEADLOCK                                          61730000
617400          ADD 1 TO WS-RETRY-CT                                    61740000
617500       WHEN OTHER                                                 61750000
617600            MOVE WS-B610          TO PROG-PAR-NO                  61760000
617700                                  OF Z9000LK1                     61770000
617800            MOVE WS-3999          TO ERRR-CD                      61780000
617900                                  OF E1000LK1                     61790000
618000            SET ERRR-IDX          TO 1                            61800000
618100            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    61810000
618200            SET ERRR-IDX          UP BY 1                         61820000
618300            MOVE WS-XIRG047Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    61830000
618400            SET ERRR-IDX          UP BY 1                         61840000
618500            MOVE WS-CLOSE-CSR-V047-ERRR                           61850000
618600              TO ERRR-DISPL-FLDS(ERRR-IDX)                        61860000
618700            SET ERRR-IDX          UP BY 1                         61870000
618800            MOVE TRMSN-TMSTMP     OF XIRG047Y                     61880000
618900              TO WS-TRAN-TS-TTS                                   61890000
619000            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    61900000
619100            MOVE SQLCA            TO SQLCA-AR                     61910000
619200                                  OF Z9000LK1                     61920000
619300            MOVE WS-XIRG047Y-VIEW TO VW-NM                        61930000
619400                                  OF Z9000LK1                     61940000
619500            PERFORM E000-CALL-ERRORS                              61950000
619600      END-EVALUATE.                                               61960000
619700                                                                  61970000
619800     EJECT                                                        61980000
619900***************************************************************** 61990000
620000*                   B700 SELECT XIRG022Y                        * 62000000
620100*                                                               * 62010000
620200*    THIS PARAGRAPH CALLS THE SQL PARAGRAPH THAT RETRIEVES THE  * 62020000
620300*    FIL TYP FROM THE VIEW XIRG022Y (XY4DSC3T - SPLR FIL RULES) * 62030000
620400*    USING SPLR ID AND FIL TYP NM.                              * 62040000
620500*                                                               * 62050000
620600*    PARAGRAPHS CALLED: B710 SELECT XIRG022Y ENTRY              * 62060000
620700*                       E000 CALL ERRORS.                       * 62070000
620800*                                                               * 62080000
620900***************************************************************** 62090000
621000                                                                  62100000
621100 B700-SELECT-XIRG022Y.                                            62110000
621200                                                                  62120000
621300     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            62130000
621400       TO SPLR-ID                 OF XIRG022Y.                    62140000
621500     MOVE WS-INVOICE-LIT                                          62150000
621600       TO FIL-TYP-NM              OF XIRG022Y.                    62160000
621700                                                                  62170000
621800     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         62180000
621900     MOVE ZERO                   TO WS-RETRY-CT.                  62190000
622000                                                                  62200000
622100     PERFORM B710-SELECT-XIRG022Y-ENTRY                           62210000
622200          UNTIL RESOURCE-AVAILABLE                                62220000
622300                   OR WS-RETRY-CT > WS-PROG-RETRY-NO              62230000
622400                                    OF WS-PREREQ-DATA (WS-SUP-IDX)62240000
622500                                                                  62250000
622600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            62260000
622700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  62270000
622800            MOVE WS-B700          TO PROG-PAR-NO                  62280000
622900                                  OF Z9000LK1                     62290000
623000            MOVE WS-3999          TO ERRR-CD                      62300000
623100                                  OF E1000LK1                     62310000
623200            SET ERRR-IDX          TO 1                            62320000
623300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    62330000
623400            SET ERRR-IDX          UP BY 1                         62340000
623500            MOVE WS-XIRG022Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    62350000
623600            MOVE SQLCA            TO SQLCA-AR                     62360000
623700                                  OF Z9000LK1                     62370000
623800            MOVE WS-XIRG022Y-VIEW TO VW-NM                        62380000
623900                                  OF Z9000LK1                     62390000
624000            PERFORM E000-CALL-ERRORS                              62400000
624100     END-IF.                                                      62410000
624200                                                                  62420000
624300     EJECT                                                        62430000
624400                                                                  62440000
624500***************************************************************** 62450000
624600*                     B710 SELECT XIRG022Y ENTRY                * 62460000
624700*                                                               * 62470000
624800*    THIS PARAGRAPH PERFORMS A SELECT ON THE SPLR FIL RULES     * 62480000
624900*    TABLE (XY4DSC3T) USING SPLR ID AND FIL TYP NM TO RETRIEVE  * 62490000
625000*    THE FIL TYP.                                               * 62500000
625100*                                                               * 62510000
625200*    PARAGRAPHS CALLED: E000 CALL ERRORS.                       * 62520000
625300*                                                               * 62530000
625400***************************************************************** 62540000
625500 B710-SELECT-XIRG022Y-ENTRY.                                      62550000
625600                                                                  62560000
625700     EXEC SQL                                                     62570000
625800          INCLUDE XIRG22S0                                        62580000
625900     END-EXEC.                                                    62590000
626000                                                                  62600000
626100     EVALUATE SQLCODE OF SQLCA                                    62610000
626200       WHEN SQL-CALL-SUCCESSFUL                                   62620000
626300          SET RESOURCE-AVAILABLE TO TRUE                          62630000
626400       WHEN SQL-SYSTEM-ERROR                                      62640000
626500       WHEN SQL-DEADLOCK                                          62650000
626600          ADD 1 TO WS-RETRY-CT                                    62660000
626700       WHEN OTHER                                                 62670000
626800            MOVE WS-B710          TO PROG-PAR-NO                  62680000
626900                                  OF Z9000LK1                     62690000
627000            MOVE WS-3999          TO ERRR-CD                      62700000
627100                                  OF E1000LK1                     62710000
627200            SET ERRR-IDX          TO 1                            62720000
627300            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    62730000
627400            SET ERRR-IDX          UP BY 1                         62740000
627500            MOVE WS-XIRG022Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    62750000
627600            MOVE SQLCA            TO SQLCA-AR                     62760000
627700                                  OF Z9000LK1                     62770000
627800            MOVE WS-XIRG022Y-VIEW TO VW-NM                        62780000
627900                                  OF Z9000LK1                     62790000
628000            PERFORM E000-CALL-ERRORS                              62800000
628100     END-EVALUATE.                                                62810000
628200                                                                  62820000
628300     EJECT                                                        62830000
628400                                                                  62840000
628500***************************************************************** 62850000
628600*                     B800 SELECT XIRG041Y                      * 62860000
628700*                                                               * 62870000
628800*    THIS PARAGRAPH PERFORMS A SELECT ON THE SPLR USG DET DA    * 62880000
628900*    TABLE (XZ8USA2T) USING SPLR ID AND USG ID TO RETRIEVE THE  * 62890000
629000*    DETAIL DATA.                                               * 62900000
629100*                                                               * 62910000
629200*    PARAGRAPHS CALLED: B810 SELECT XIRG041 ENTRY               * 62920000
629300*                       E000 CALL ERRORS.                       * 62930000
629400*                                                               * 62940000
629500***************************************************************** 62950000
629600                                                                  62960000
629700 B800-SELECT-XIRG041Y.                                            62970000
629800                                                                  62980000
629900     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            62990000
630000       TO SPLR-ID                 OF XIRG041Y.                    63000000
630100     MOVE USG-ID                  OF XIRG027Y                     63010000
630200       TO USG-ID                  OF XIRG041Y.                    63020000
630300                                                                  63030000
630400     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        63040000
630500     MOVE ZERO                    TO WS-RETRY-CT.                 63050000
630600                                                                  63060000
630700     PERFORM B810-SELECT-XIRG041Y-ENTRY                           63070000
630800          UNTIL RESOURCE-AVAILABLE                                63080000
630900                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               63090000
631000                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  63100000
631100                                                                  63110000
631200     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            63120000
631300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  63130000
631400            MOVE WS-B800          TO PROG-PAR-NO                  63140000
631500                                  OF Z9000LK1                     63150000
631600            MOVE WS-3999          TO ERRR-CD                      63160000
631700                                  OF E1000LK1                     63170000
631800            SET ERRR-IDX          TO 1                            63180000
631900            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    63190000
632000            SET ERRR-IDX          UP BY 1                         63200000
632100            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    63210000
632200            MOVE SQLCA            TO SQLCA-AR                     63220000
632300                                  OF Z9000LK1                     63230000
632400            MOVE WS-XIRG041Y-VIEW TO VW-NM                        63240000
632500                                  OF Z9000LK1                     63250000
632600            PERFORM E000-CALL-ERRORS                              63260000
632700     END-IF.                                                      63270000
632800                                                                  63280000
632900     EJECT                                                        63290000
633000                                                                  63300000
633100***************************************************************** 63310000
633200*                     B810 SELECT XIRG041Y ENTRY                * 63320000
633300*                                                               * 63330000
633400*    THIS PARAGRAPH WILL SELECT THE XZ8USA2 ENTRY               * 63340000
633500*                                                               * 63350000
633600*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 63360000
633700*                                                               * 63370000
633800***************************************************************** 63380000
633900 B810-SELECT-XIRG041Y-ENTRY.                                      63390000
634000                                                                  63400000
634100     EXEC SQL                                                     63410000
634200        INCLUDE XIRG41S0                                          63420000
634300     END-EXEC.                                                    63430000
634400                                                                  63440000
634500     EVALUATE SQLCODE OF SQLCA                                    63450000
634600       WHEN SQL-CALL-SUCCESSFUL                                   63460000
634700          SET RESOURCE-AVAILABLE TO TRUE                          63470000
634800          ADD +1                 TO WS-XIRG041Y-SELECT-CT         63480000
634900       WHEN SQL-SYSTEM-ERROR                                      63490000
635000       WHEN SQL-DEADLOCK                                          63500000
635100          ADD 1 TO WS-RETRY-CT                                    63510000
635200       WHEN OTHER                                                 63520000
635300            MOVE WS-B810          TO PROG-PAR-NO                  63530000
635400                                  OF Z9000LK1                     63540000
635500            MOVE WS-3999          TO ERRR-CD                      63550000
635600                                  OF E1000LK1                     63560000
635700            SET ERRR-IDX          TO 1                            63570000
635800            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    63580000
635900            SET ERRR-IDX          UP BY 1                         63590000
636000            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    63600000
636100            MOVE SQLCA            TO SQLCA-AR                     63610000
636200                                  OF Z9000LK1                     63620000
636300            MOVE WS-XIRG041Y-VIEW TO VW-NM                        63630000
636400                                  OF Z9000LK1                     63640000
636500            PERFORM E000-CALL-ERRORS                              63650000
636600     END-EVALUATE.                                                63660000
636700                                                                  63670000
636800     EJECT                                                        63680000
636900***************************************************************** 63690000
637000*                     B820 DECLARE OPEN XIRG041Y                * 63700000
637100*                                                               * 63710000
637200*    THIS PARAGRAPH PERFORMS A DECLARE AND OPEN ON THE XZ8USA2  * 63720000
637300*    TABLE USING SPLR ID AND USG ID TO RETRIEVE THE DETAIL DATA * 63730000
637400*                                                               * 63740000
637500*    PARAGRAPHS CALLED: B821 OPEN XIRG041 ENTRY                 * 63750000
637600*                       E000 CALL ERRORS.                       * 63760000
637700*                                                               * 63770000
637800***************************************************************** 63780000
637900                                                                  63790000
638000 B820-DECLARE-OPEN-XIRG041Y.                                      63800000
638100                                                                  63810000
638200     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            63820000
638300       TO SPLR-ID                 OF XIRG041Y.                    63830000
638400     MOVE USG-ID                  OF XIRG027Y                     63840000
638500       TO USG-ID                  OF XIRG041Y.                    63850000
638600                                                                  63860000
638700     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        63870000
638800     MOVE ZERO                    TO WS-RETRY-CT.                 63880000
638900                                                                  63890000
639000     PERFORM B821-OPEN-XIRG041Y                                   63900000
639100          UNTIL RESOURCE-AVAILABLE                                63910000
639200                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               63920000
639300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  63930000
639400                                                                  63940000
639500     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            63950000
639600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  63960000
639700            MOVE WS-B820          TO PROG-PAR-NO                  63970000
639800                                  OF Z9000LK1                     63980000
639900            MOVE WS-3999          TO ERRR-CD                      63990000
640000                                  OF E1000LK1                     64000000
640100            SET ERRR-IDX          TO 1                            64010000
640200            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    64020000
640300            SET ERRR-IDX          UP BY 1                         64030000
640400            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    64040000
640500            MOVE SQLCA            TO SQLCA-AR                     64050000
640600                                  OF Z9000LK1                     64060000
640700            MOVE WS-XIRG041Y-VIEW TO VW-NM                        64070000
640800                                  OF Z9000LK1                     64080000
640900            PERFORM E000-CALL-ERRORS                              64090000
641000     END-IF.                                                      64100000
641100                                                                  64110000
641200     EJECT                                                        64120000
641300                                                                  64130000
641400***************************************************************** 64140000
641500*                     B821 OPEN XIRG041Y                        * 64150000
641600*                                                               * 64160000
641700*    THIS PARAGRAPH DECLARES AND OPENS THE CURSOR FOR Z4USA2    * 64170000
641800*                                                               * 64180000
641900*                                                               * 64190000
642000*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 64200000
642100*                                                               * 64210000
642200*                                                               * 64220000
642300***************************************************************** 64230000
642400 B821-OPEN-XIRG041Y.                                              64240000
642500                                                                  64250000
642600     EXEC SQL                                                     64260000
642700          INCLUDE XIRG41C0                                        64270000
642800     END-EXEC.                                                    64280000
642900                                                                  64290000
643000     EXEC SQL                                                     64300000
643100          INCLUDE XIRG41O0                                        64310000
643200     END-EXEC.                                                    64320000
643300                                                                  64330000
643400     EVALUATE SQLCODE OF SQLCA                                    64340000
643500       WHEN SQL-CALL-SUCCESSFUL                                   64350000
643600          SET RESOURCE-AVAILABLE TO TRUE                          64360000
643700       WHEN SQL-SYSTEM-ERROR                                      64370000
643800       WHEN SQL-DEADLOCK                                          64380000
643900          ADD 1 TO WS-RETRY-CT                                    64390000
644000       WHEN OTHER                                                 64400000
644100            MOVE WS-B821          TO PROG-PAR-NO                  64410000
644200                                  OF Z9000LK1                     64420000
644300            MOVE WS-3999          TO ERRR-CD                      64430000
644400                                  OF E1000LK1                     64440000
644500            SET ERRR-IDX          TO 1                            64450000
644600            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    64460000
644700            SET ERRR-IDX          UP BY 1                         64470000
644800            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    64480000
644900            MOVE SQLCA            TO SQLCA-AR                     64490000
645000                                  OF Z9000LK1                     64500000
645100            MOVE WS-XIRG041Y-VIEW TO VW-NM                        64510000
645200                                  OF Z9000LK1                     64520000
645300            PERFORM E000-CALL-ERRORS                              64530000
645400      END-EVALUATE.                                               64540000
645500     EJECT                                                        64550000
645600***************************************************************** 64560000
645700*                     B830 FETCH XIRG041Y                       * 64570000
645800*                                                               * 64580000
645900*    THIS PARAGRAPH WILL FETCH THE ROWS FROM Z4USA2             * 64590000
646000*                                                               * 64600000
646100*                                                               * 64610000
646200*    PARAGRAPHS CALLED: B831 FETCH XIRG041Y ENTRY               * 64620000
646300*                       E000 CALL ERRORS                        * 64630000
646400*                                                               * 64640000
646500***************************************************************** 64650000
646600 B830-FETCH-XIRG041Y.                                             64660000
646700                                                                  64670000
646800     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        64680000
646900     MOVE ZERO                    TO WS-RETRY-CT.                 64690000
647000                                                                  64700000
647100     PERFORM B831-FETCH-XIRG041Y-ENTRY                            64710000
647200          UNTIL RESOURCE-AVAILABLE                                64720000
647300                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                64730000
647400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  64740000
647500                                                                  64750000
647600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            64760000
647700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  64770000
647800            MOVE WS-B830          TO PROG-PAR-NO                  64780000
647900                                  OF Z9000LK1                     64790000
648000            MOVE WS-3999          TO ERRR-CD                      64800000
648100                                  OF E1000LK1                     64810000
648200            SET ERRR-IDX          TO 1                            64820000
648300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    64830000
648400            SET ERRR-IDX          UP BY 1                         64840000
648500            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    64850000
648600            MOVE SQLCA            TO SQLCA-AR                     64860000
648700                                  OF Z9000LK1                     64870000
648800            MOVE WS-XIRG041Y-VIEW TO VW-NM                        64880000
648900                                  OF Z9000LK1                     64890000
649000            PERFORM E000-CALL-ERRORS                              64900000
649100     END-IF.                                                      64910000
649200                                                                  64920000
649300     EJECT                                                        64930000
649400***************************************************************** 64940000
649500*                     B831 FETCH XIRG041Y ENTRY                 * 64950000
649600*                                                               * 64960000
649700*    THIS PARAGRAPH WILL FETCH THE ENTRY FROM THE USA2 TABLE    * 64970000
649800*                                                               * 64980000
649900*                                                               * 64990000
650000*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 65000000
650100*                                                               * 65010000
650200*                                                               * 65020000
650300***************************************************************** 65030000
650400 B831-FETCH-XIRG041Y-ENTRY.                                       65040000
650500                                                                  65050000
650600     EXEC SQL                                                     65060000
650700          INCLUDE XIRG41F0                                        65070000
650800     END-EXEC.                                                    65080000
650900                                                                  65090000
651000     EVALUATE SQLCODE                                             65100000
651100       WHEN SQL-CALL-SUCCESSFUL                                   65110000
651200          SET RESOURCE-AVAILABLE TO TRUE                          65120000
651300          SET MORE-XIRG041Y-ROWS TO TRUE                          65130000
651400          ADD +1                 TO WS-XIRG041Y-SELECT-CT         65140000
651500                                                                  65150000
651600       WHEN SQL-SYSTEM-ERROR                                      65160000
651700       WHEN SQL-DEADLOCK                                          65170000
651800          ADD 1 TO WS-RETRY-CT                                    65180000
651900                                                                  65190000
652000       WHEN SQL-ROW-NOT-FOUND                                     65200000
652100          SET RESOURCE-AVAILABLE TO TRUE                          65210000
652200          SET NO-MORE-XIRG041Y-ROWS TO TRUE                       65220000
652300                                                                  65230000
652400       WHEN OTHER                                                 65240000
652500            MOVE WS-B831          TO PROG-PAR-NO                  65250000
652600                                  OF Z9000LK1                     65260000
652700            MOVE WS-3999          TO ERRR-CD                      65270000
652800                                  OF E1000LK1                     65280000
652900            SET ERRR-IDX          TO 1                            65290000
653000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    65300000
653100            SET ERRR-IDX          UP BY 1                         65310000
653200            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    65320000
653300            MOVE SQLCA            TO SQLCA-AR                     65330000
653400                                  OF Z9000LK1                     65340000
653500            MOVE WS-XIRG041Y-VIEW TO VW-NM                        65350000
653600                                  OF Z9000LK1                     65360000
653700            PERFORM E000-CALL-ERRORS                              65370000
653800      END-EVALUATE.                                               65380000
653900     EJECT                                                        65390000
654000                                                                  65400000
654100***************************************************************** 65410000
654200*                     B840 CLOSE XIRG041Y                       * 65420000
654300*                                                               * 65430000
654400*    THIS PARAGRAPH WILL CLOSE THE Z4USA2 CURSOR                * 65440000
654500*                                                               * 65450000
654600*    PARAGRAPHS CALLED: B841 CLOSE XIRG041Y CURSOR              * 65460000
654700*                       E000 CALL ERRORS                        * 65470000
654800*                                                               * 65480000
654900***************************************************************** 65490000
655000 B840-CLOSE-XIRG041Y.                                             65500000
655100                                                                  65510000
655200     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        65520000
655300     MOVE ZERO                    TO WS-RETRY-CT.                 65530000
655400                                                                  65540000
655500     PERFORM B841-CLOSE-XIRG041Y-CURSOR                           65550000
655600          UNTIL RESOURCE-AVAILABLE                                65560000
655700                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                65570000
655800                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  65580000
655900                                                                  65590000
656000     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            65600000
656100                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  65610000
656200            MOVE WS-B840          TO PROG-PAR-NO                  65620000
656300                                  OF Z9000LK1                     65630000
656400            MOVE WS-3999          TO ERRR-CD                      65640000
656500                                  OF E1000LK1                     65650000
656600            SET ERRR-IDX          TO 1                            65660000
656700            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    65670000
656800            SET ERRR-IDX          UP BY 1                         65680000
656900            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    65690000
657000            MOVE SQLCA            TO SQLCA-AR                     65700000
657100                                  OF Z9000LK1                     65710000
657200            MOVE WS-XIRG041Y-VIEW TO VW-NM                        65720000
657300                                  OF Z9000LK1                     65730000
657400            PERFORM E000-CALL-ERRORS                              65740000
657500     END-IF.                                                      65750000
657600                                                                  65760000
657700     EJECT                                                        65770000
657800***************************************************************** 65780000
657900*                   B841 CLOSE XIRG041Y CURSOR                  * 65790000
658000*                                                               * 65800000
658100*    THIS PARAGRAPH CLOSES THE XIRG041Y CURSOR                  * 65810000
658200*                                                               * 65820000
658300*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 65830000
658400*                                                               * 65840000
658500***************************************************************** 65850000
658600 B841-CLOSE-XIRG041Y-CURSOR.                                      65860000
658700                                                                  65870000
658800     EXEC SQL                                                     65880000
658900          INCLUDE XIRG41K0                                        65890000
659000     END-EXEC.                                                    65900000
659100                                                                  65910000
659200     EVALUATE SQLCODE                                             65920000
659300       WHEN SQL-CALL-SUCCESSFUL                                   65930000
659400          SET RESOURCE-AVAILABLE TO TRUE                          65940000
659500       WHEN SQL-SYSTEM-ERROR                                      65950000
659600       WHEN SQL-DEADLOCK                                          65960000
659700          ADD 1 TO WS-RETRY-CT                                    65970000
659800       WHEN OTHER                                                 65980000
659900            MOVE WS-B841          TO PROG-PAR-NO                  65990000
660000                                  OF Z9000LK1                     66000000
660100            MOVE WS-3999          TO ERRR-CD                      66010000
660200                                  OF E1000LK1                     66020000
660300            SET ERRR-IDX          TO 1                            66030000
660400            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    66040000
660500            SET ERRR-IDX          UP BY 1                         66050000
660600            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    66060000
660700            MOVE SQLCA            TO SQLCA-AR                     66070000
660800                                  OF Z9000LK1                     66080000
660900            MOVE WS-XIRG041Y-VIEW TO VW-NM                        66090000
661000                                  OF Z9000LK1                     66100000
661100            PERFORM E000-CALL-ERRORS                              66110000
661200      END-EVALUATE.                                               66120000
661300                                                                  66130000
661400     EJECT                                                        66140000
661500***************************************************************** 66150000
661600*                     B900 DECLARE OPEN XIRG041Y                * 66160000
661700*                                                               * 66170000
661800*    THIS PARAGRAPH PERFORMS A DECLARE AND OPEN ON THE XZ8USA2  * 66180000
661900*    TABLE USING SPLR ID AND USG ID TO RETRIEVE THE DETAIL DATA * 66190000
662000*    THIS IS TO FETCH ONLY 015127 TYPE DATA.                    * 66200000
662100*                                                               * 66210000
662200*    PARAGRAPHS CALLED: B910 OPEN XIRG041 ENTRY                 * 66220000
662300*                       E000 CALL ERRORS.                       * 66230000
662400*                                                               * 66240000
662500***************************************************************** 66250000
662600                                                                  66260000
662700 B900-DECLARE-OPEN-XIRG041Y.                                      66270000
662800                                                                  66280000
662900     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            66290000
663000       TO SPLR-ID                 OF XIRG041Y.                    66300000
663100     MOVE USG-ID                  OF XIRG027Y                     66310000
663200       TO USG-ID                  OF XIRG041Y.                    66320000
663300                                                                  66330000
663400     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        66340000
663500     MOVE ZERO                    TO WS-RETRY-CT.                 66350000
663600                                                                  66360000
663700     PERFORM B910-OPEN-XIRG041Y                                   66370000
663800          UNTIL RESOURCE-AVAILABLE                                66380000
663900                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               66390000
664000                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  66400000
664100                                                                  66410000
664200     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            66420000
664300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  66430000
664400            MOVE WS-B910          TO PROG-PAR-NO                  66440000
664500                                  OF Z9000LK1                     66450000
664600            MOVE WS-3999          TO ERRR-CD                      66460000
664700                                  OF E1000LK1                     66470000
664800            SET ERRR-IDX          TO 1                            66480000
664900            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    66490000
665000            SET ERRR-IDX          UP BY 1                         66500000
665100            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    66510000
665200            MOVE SQLCA            TO SQLCA-AR                     66520000
665300                                  OF Z9000LK1                     66530000
665400            MOVE WS-XIRG041Y-VIEW TO VW-NM                        66540000
665500                                  OF Z9000LK1                     66550000
665600            PERFORM E000-CALL-ERRORS                              66560000
665700     END-IF.                                                      66570000
665800                                                                  66580000
665900     EJECT                                                        66590000
666000                                                                  66600000
666100***************************************************************** 66610000
666200*                     B910 OPEN XIRG041Y                        * 66620000
666300*                                                               * 66630000
666400*    THIS PARAGRAPH DECLARES AND OPENS THE CURSOR FOR Z4USA2    * 66640000
666500*                                                               * 66650000
666600*                                                               * 66660000
666700*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 66670000
666800*                                                               * 66680000
666900*                                                               * 66690000
667000***************************************************************** 66700000
667100 B910-OPEN-XIRG041Y.                                              66710000
667200                                                                  66720000
667300     EXEC SQL                                                     66730000
667400          INCLUDE XIRG41C1                                        66740000
667500     END-EXEC.                                                    66750000
667600                                                                  66760000
667700     EXEC SQL                                                     66770000
667800          INCLUDE XIRG41O1                                        66780000
667900     END-EXEC.                                                    66790000
668000                                                                  66800000
668100     EVALUATE SQLCODE OF SQLCA                                    66810000
668200       WHEN SQL-CALL-SUCCESSFUL                                   66820000
668300          SET RESOURCE-AVAILABLE TO TRUE                          66830000
668400       WHEN SQL-SYSTEM-ERROR                                      66840000
668500       WHEN SQL-DEADLOCK                                          66850000
668600          ADD 1 TO WS-RETRY-CT                                    66860000
668700       WHEN OTHER                                                 66870000
668800            MOVE WS-B910          TO PROG-PAR-NO                  66880000
668900                                  OF Z9000LK1                     66890000
669000            MOVE WS-3999          TO ERRR-CD                      66900000
669100                                  OF E1000LK1                     66910000
669200            SET ERRR-IDX          TO 1                            66920000
669300            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    66930000
669400            SET ERRR-IDX          UP BY 1                         66940000
669500            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    66950000
669600            MOVE SQLCA            TO SQLCA-AR                     66960000
669700                                  OF Z9000LK1                     66970000
669800            MOVE WS-XIRG041Y-VIEW TO VW-NM                        66980000
669900                                  OF Z9000LK1                     66990000
670000            PERFORM E000-CALL-ERRORS                              67000000
670100      END-EVALUATE.                                               67010000
670200     EJECT                                                        67020000
670300***************************************************************** 67030000
670400*                     B920 FETCH XIRG041Y                       * 67040000
670500*                                                               * 67050000
670600*    THIS PARAGRAPH WILL FETCH THE ROWS FROM Z4USA2             * 67060000
670700*    FOR 015127 TYPE RECORDS.                                   * 67070000
670800*                                                               * 67080000
670900*    PARAGRAPHS CALLED: B921 FETCH XIRG041Y ENTRY               * 67090000
671000*                       E000 CALL ERRORS                        * 67100000
671100*                                                               * 67110000
671200***************************************************************** 67120000
671300 B920-FETCH-XIRG041Y.                                             67130000
671400                                                                  67140000
671500     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        67150000
671600     MOVE ZERO                    TO WS-RETRY-CT.                 67160000
671700                                                                  67170000
671800     PERFORM B921-FETCH-XIRG041Y-ENTRY                            67180000
671900          UNTIL RESOURCE-AVAILABLE                                67190000
672000                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                67200000
672100                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  67210000
672200                                                                  67220000
672300     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            67230000
672400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  67240000
672500            MOVE WS-B921          TO PROG-PAR-NO                  67250000
672600                                  OF Z9000LK1                     67260000
672700            MOVE WS-3999          TO ERRR-CD                      67270000
672800                                  OF E1000LK1                     67280000
672900            SET ERRR-IDX          TO 1                            67290000
673000            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    67300000
673100            SET ERRR-IDX          UP BY 1                         67310000
673200            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    67320000
673300            MOVE SQLCA            TO SQLCA-AR                     67330000
673400                                  OF Z9000LK1                     67340000
673500            MOVE WS-XIRG041Y-VIEW TO VW-NM                        67350000
673600                                  OF Z9000LK1                     67360000
673700            PERFORM E000-CALL-ERRORS                              67370000
673800     END-IF.                                                      67380000
673900                                                                  67390000
674000     EJECT                                                        67400000
674100***************************************************************** 67410000
674200*                     B921 FETCH XIRG041Y ENTRY                 * 67420000
674300*                                                               * 67430000
674400*    THIS PARAGRAPH WILL FETCH THE ENTRY FROM THE USA2 TABLE    * 67440000
674500*                                                               * 67450000
674600*                                                               * 67460000
674700*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 67470000
674800*                                                               * 67480000
674900*                                                               * 67490000
675000***************************************************************** 67500000
675100 B921-FETCH-XIRG041Y-ENTRY.                                       67510000
675200                                                                  67520000
675300     EXEC SQL                                                     67530000
675400          INCLUDE XIRG41F1                                        67540000
675500     END-EXEC.                                                    67550000
675600                                                                  67560000
675700     EVALUATE SQLCODE                                             67570000
675800       WHEN SQL-CALL-SUCCESSFUL                                   67580000
675900          SET RESOURCE-AVAILABLE TO TRUE                          67590000
676000          SET MORE-XIRG041Y-ROW-2 TO TRUE                         67600000
676100                                                                  67610000
676200       WHEN SQL-SYSTEM-ERROR                                      67620000
676300       WHEN SQL-DEADLOCK                                          67630000
676400          ADD 1 TO WS-RETRY-CT                                    67640000
676500                                                                  67650000
676600       WHEN SQL-ROW-NOT-FOUND                                     67660000
676700          SET RESOURCE-AVAILABLE TO TRUE                          67670000
676800          SET NO-MORE-XIRG041Y-ROW-2 TO TRUE                      67680000
676900                                                                  67690000
677000       WHEN OTHER                                                 67700000
677100            MOVE WS-B921          TO PROG-PAR-NO                  67710000
677200                                  OF Z9000LK1                     67720000
677300            MOVE WS-3999          TO ERRR-CD                      67730000
677400                                  OF E1000LK1                     67740000
677500            SET ERRR-IDX          TO 1                            67750000
677600            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    67760000
677700            SET ERRR-IDX          UP BY 1                         67770000
677800            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    67780000
677900            MOVE SQLCA            TO SQLCA-AR                     67790000
678000                                  OF Z9000LK1                     67800000
678100            MOVE WS-XIRG041Y-VIEW TO VW-NM                        67810000
678200                                  OF Z9000LK1                     67820000
678300            PERFORM E000-CALL-ERRORS                              67830000
678400      END-EVALUATE.                                               67840000
678500     EJECT                                                        67850000
678600                                                                  67860000
678700***************************************************************** 67870000
678800*                     B930 CLOSE XIRG041Y                       * 67880000
678900*                                                               * 67890000
679000*    THIS PARAGRAPH WILL CLOSE THE Z4USA2 CURSOR                * 67900000
679100*                                                               * 67910000
679200*    PARAGRAPHS CALLED: B931 CLOSE XIRG041Y CURSOR              * 67920000
679300*                       E000 CALL ERRORS                        * 67930000
679400*                                                               * 67940000
679500***************************************************************** 67950000
679600 B930-CLOSE-XIRG041Y.                                             67960000
679700                                                                  67970000
679800     SET RESOURCE-NOT-AVAILABLE   TO TRUE.                        67980000
679900     MOVE ZERO                    TO WS-RETRY-CT.                 67990000
680000                                                                  68000000
680100     PERFORM B931-CLOSE-XIRG041Y-CURSOR                           68010000
680200          UNTIL RESOURCE-AVAILABLE                                68020000
680300                 OR WS-RETRY-CT > WS-PROG-RETRY-NO                68030000
680400                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  68040000
680500                                                                  68050000
680600     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            68060000
680700                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  68070000
680800            MOVE WS-B930          TO PROG-PAR-NO                  68080000
680900                                  OF Z9000LK1                     68090000
681000            MOVE WS-3999          TO ERRR-CD                      68100000
681100                                  OF E1000LK1                     68110000
681200            SET ERRR-IDX          TO 1                            68120000
681300            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    68130000
681400            SET ERRR-IDX          UP BY 1                         68140000
681500            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    68150000
681600            MOVE SQLCA            TO SQLCA-AR                     68160000
681700                                  OF Z9000LK1                     68170000
681800            MOVE WS-XIRG041Y-VIEW TO VW-NM                        68180000
681900                                  OF Z9000LK1                     68190000
682000            PERFORM E000-CALL-ERRORS                              68200000
682100     END-IF.                                                      68210000
682200                                                                  68220000
682300     EJECT                                                        68230000
682400***************************************************************** 68240000
682500*                   B931 CLOSE XIRG041Y CURSOR                  * 68250000
682600*                                                               * 68260000
682700*    THIS PARAGRAPH CLOSES THE XIRG041Y CURSOR                  * 68270000
682800*                                                               * 68280000
682900*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 68290000
683000*                                                               * 68300000
683100***************************************************************** 68310000
683200 B931-CLOSE-XIRG041Y-CURSOR.                                      68320000
683300                                                                  68330000
683400     EXEC SQL                                                     68340000
683500          INCLUDE XIRG41K1                                        68350000
683600     END-EXEC.                                                    68360000
683700                                                                  68370000
683800     EVALUATE SQLCODE                                             68380000
683900       WHEN SQL-CALL-SUCCESSFUL                                   68390000
684000          SET RESOURCE-AVAILABLE TO TRUE                          68400000
684100       WHEN SQL-SYSTEM-ERROR                                      68410000
684200       WHEN SQL-DEADLOCK                                          68420000
684300          ADD 1 TO WS-RETRY-CT                                    68430000
684400       WHEN OTHER                                                 68440000
684500            MOVE WS-B931          TO PROG-PAR-NO                  68450000
684600                                  OF Z9000LK1                     68460000
684700            MOVE WS-3999          TO ERRR-CD                      68470000
684800                                  OF E1000LK1                     68480000
684900            SET ERRR-IDX          TO 1                            68490000
685000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    68500000
685100            SET ERRR-IDX          UP BY 1                         68510000
685200            MOVE WS-XIRG041Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    68520000
685300            MOVE SQLCA            TO SQLCA-AR                     68530000
685400                                  OF Z9000LK1                     68540000
685500            MOVE WS-XIRG041Y-VIEW TO VW-NM                        68550000
685600                                  OF Z9000LK1                     68560000
685700            PERFORM E000-CALL-ERRORS                              68570000
685800      END-EVALUATE.                                               68580000
685900                                                                  68590000
686000     EJECT                                                        68600000
686100***************************************************************** 68610000
686200*                   C000 WRITE G280001O FILE                    * 68620000
686300*                                                               * 68630000
686400*    THIS PARAGRAPH PERFORMS THE I/O FOR THE REVISED FINAL      * 68640000
686500*                                                               * 68650000
686600*    PARAGRAPHS CALLED: NONE.                                   * 68660000
686700*                                                               * 68670000
686800***************************************************************** 68680000
686900 C000-WRITE-G280001O-FILE.                                        68690000
687000                                                                  68700000
687100     EVALUATE TRUE                                                68710000
687200       WHEN OPEN-FILE                                             68720000
687300         OPEN OUTPUT FD-G280001O                                  68730000
687400                                                                  68740000
687500       WHEN WRITE-FILE                                            68750000
687600         WRITE G280001O-OUT                                       68760000
687700         ADD +1                   TO WS-G280001O-CT               68770000
687800                                                                  68780000
687900       WHEN CLOSE-FILE                                            68790000
688000         CLOSE FD-G280001O                                        68800000
688100                                                                  68810000
688200       WHEN OTHER                                                 68820000
688300         MOVE WS-3922      TO ERRR-CD OF E1000LK1                 68830000
688400         SET ERRR-IDX TO 3                                        68840000
688500         MOVE 'REVISED FINAL FILE' TO ERRR-DISPL-FLDS(ERRR-IDX)   68850000
688600         SET ERRR-IDX UP BY 1                                     68860000
688700         MOVE 'REQUESTED FUNCTION = ' TO WS-ERRR-MSG-PART1        68870000
688800         MOVE WS-FILE-I-O-REQUEST     TO WS-ERRR-MSG-PART2        68880000
688900         MOVE WS-ERRR-MSG     TO ERRR-DISPL-FLDS(ERRR-IDX)        68890000
689000         SET STOP-PROCESS TO TRUE                                 68900000
689100     END-EVALUATE.                                                68910000
689200                                                                  68920000
689300     EJECT                                                        68930000
689400***************************************************************** 68940000
689500*                   C100 WRITE G280002O FILE                    * 68950000
689600*                                                               * 68960000
689700*    THIS PARAGRAPH PERFORMS THE I/O FOR THE GDF CONFIRMATION   * 68970000
689800*                                                               * 68980000
689900*    PARAGRAPHS CALLED: NONE.                                   * 68990000
690000*                                                               * 69000000
690100***************************************************************** 69010000
690200 C100-WRITE-G280002O-FILE.                                        69020000
690300                                                                  69030000
690400     EVALUATE TRUE                                                69040000
690500       WHEN OPEN-FILE                                             69050000
690600         OPEN OUTPUT FD-G280002O                                  69060000
690700                                                                  69070000
690800       WHEN WRITE-FILE                                            69080000
690900         WRITE G280002O-OUT                                       69090000
691000         ADD +1                   TO WS-G280002O-CT               69100000
691100                                                                  69110000
691200       WHEN CLOSE-FILE                                            69120000
691300         CLOSE FD-G280002O                                        69130000
691400                                                                  69140000
691500       WHEN OTHER                                                 69150000
691600         MOVE WS-3923      TO ERRR-CD OF E1000LK1                 69160000
691700         SET ERRR-IDX TO 3                                        69170000
691800         MOVE 'GDF CONFIRMATION FILE' TO ERRR-DISPL-FLDS(ERRR-IDX)69180000
691900         SET ERRR-IDX UP BY 1                                     69190000
692000         MOVE 'REQUESTED FUNCTION = ' TO WS-ERRR-MSG-PART1        69200000
692100         MOVE WS-FILE-I-O-REQUEST     TO WS-ERRR-MSG-PART2        69210000
692200         MOVE WS-ERRR-MSG     TO ERRR-DISPL-FLDS(ERRR-IDX)        69220000
692300         SET STOP-PROCESS TO TRUE                                 69230000
692400     END-EVALUATE.                                                69240000
692500                                                                  69250000
692600     EJECT                                                        69260000
692700***************************************************************** 69270000
692800*                   C200 WRITE G280003O FILE                    * 69280000
692900*                                                               * 69290000
693000*    THIS PARAGRAPH PERFORMS THE I/O FOR THE EMI FILE           * 69300000
693100*                                                               * 69310000
693200*    PARAGRAPHS CALLED: NONE.                                   * 69320000
693300*                                                               * 69330000
693400***************************************************************** 69340000
693500 C200-WRITE-G280003O-FILE.                                        69350000
693600                                                                  69360000
693700     EVALUATE TRUE                                                69370000
693800       WHEN OPEN-FILE                                             69380000
693900         OPEN OUTPUT FD-G280003O                                  69390000
694000                                                                  69400000
694100       WHEN WRITE-FILE                                            69410000
694200         WRITE G280003O-OUT                                       69420000
694300         ADD +1                   TO WS-G280003O-CT               69430000
694400                                                                  69440000
694500       WHEN CLOSE-FILE                                            69450000
694600         CLOSE FD-G280003O                                        69460000
694700                                                                  69470000
694800       WHEN OTHER                                                 69480000
694900         MOVE WS-3923      TO ERRR-CD OF E1000LK1                 69490000
695000         SET ERRR-IDX TO 3                                        69500000
695100         MOVE 'EMI FILE' TO ERRR-DISPL-FLDS(ERRR-IDX)             69510000
695200         SET ERRR-IDX UP BY 1                                     69520000
695300         MOVE 'REQUESTED FUNCTION = ' TO WS-ERRR-MSG-PART1        69530000
695400         MOVE WS-FILE-I-O-REQUEST     TO WS-ERRR-MSG-PART2        69540000
695500         MOVE WS-ERRR-MSG     TO ERRR-DISPL-FLDS(ERRR-IDX)        69550000
695600         SET STOP-PROCESS TO TRUE                                 69560000
695700     END-EVALUATE.                                                69570000
695800                                                                  69580000
695900     EJECT                                                        69590000
696000***************************************************************** 69600000
696100*                   D000 PROCESS XIRG045Y                       * 69610000
696200*                                                               * 69620000
696300*    THIS PARAGRAPH WILL UPDATE/INSERT THE PACK PURCHASE STAT   * 69630000
696400*                                                               * 69640000
696500*    PARAGRAPHS CALLED: D100 FIND XIRG045Y                      * 69650000
696600*                       D200 UPDATE XIRG045Y ENTRY              * 69660000
696700*                       D300 INSERT XIRG045Y ENTRY              * 69670000
696800*                                                               * 69680000
696900***************************************************************** 69690000
697000 D000-PROCESS-XIRG045Y.                                           69700000
697100                                                                  69710000
697200     PERFORM D100-FIND-XIRG045Y.                                  69720000
697300                                                                  69730000
697400     MOVE SPLR-ID                 OF SPLR-TBL (SUP-IDX)           69740000
697500       TO SPLR-ID                 OF XIRG045Y.                    69750000
697600     MOVE WS-CURR-TMSTMP                                          69760000
697700       TO DAT-TMSTMP              OF XIRG045Y.                    69770000
697800     MOVE TRMSN-TMSTMP            OF XIRG026Y                     69780000
697900       TO TRMSN-TMSTMP            OF XIRG045Y.                    69790000
698000     MOVE TRMSN-SEQ-NO            OF XIRG026Y                     69800000
698100       TO TRMSN-SEQ-NO            OF XIRG045Y.                    69810000
698200     MOVE WS-EXCH-MSG-OBLGTN-ID                                   69820000
698300       TO PK-OBLGTN-ID            OF XIRG045Y.                    69830000
698400     MOVE WS-BILL-ACCTG-OFC-CD                                    69840000
698500       TO BILL-ACCTG-OFC-CD       OF XIRG045Y.                    69850000
698600     MOVE WS-INV-PSTD-NO          OF WS-AUA7                      69860000
698700       TO INV-PSTD-NO             OF XIRG045Y.                    69870000
698800     MOVE WS-INV-PSTD-AMT         OF WS-AUA7                      69880000
698900       TO INV-PSTD-AMT            OF XIRG045Y.                    69890000
699000     MOVE WS-MSG-PSTD-NO          OF WS-AUA7                      69900000
699100       TO MSG-PSTD-NO             OF XIRG045Y.                    69910000
699200     MOVE WS-INV-UNGID-NO         OF WS-AUA7                      69920000
699300       TO INV-UNGID-NO            OF XIRG045Y.                    69930000
699400     MOVE WS-INV-UNGID-AMT        OF WS-AUA7                      69940000
699500       TO INV-UNGID-AMT           OF XIRG045Y.                    69950000
699600     MOVE WS-MSG-UNGID-NO         OF WS-AUA7                      69960000
699700       TO MSG-UNGID-NO            OF XIRG045Y.                    69970000
699800                                                                  69980000
699900     IF AUA7-ROW-FOUND                                            69990000
700000         PERFORM D200-UPDATE-XIRG045Y                             70000000
700100     ELSE                                                         70010000
700200         PERFORM D300-INSERT-XIRG045Y                             70020000
700300     END-IF.                                                      70030000
700400                                                                  70040000
700500     INITIALIZE WS-AUA7.                                          70050000
700600                                                                  70060000
700700     EJECT                                                        70070000
700800***************************************************************** 70080000
700900*                   D100 FIND XIRG045Y                          * 70090000
701000*                                                               * 70100000
701100*    THIS PARAGRAPH PERFORMS SELECTS FROM Z4AUA7 TABLE          * 70110000
701200*                                                               * 70120000
701300*    PARAGRAPHS CALLED: D110 SELECT XIRG045Y                    * 70130000
701400*                       E000 CALL ERRORS                        * 70140000
701500*                                                               * 70150000
701600***************************************************************** 70160000
701700 D100-FIND-XIRG045Y.                                              70170000
701800     MOVE SPLR-ID                OF SPLR-TBL (SUP-IDX)            70180000
701900       TO SPLR-ID                OF XIRG045Y.                     70190000
702000     MOVE TRMSN-TMSTMP           OF XIRG026Y                      70200000
702100       TO TRMSN-TMSTMP           OF XIRG045Y.                     70210000
702200     MOVE TRMSN-SEQ-NO           OF XIRG026Y                      70220000
702300       TO TRMSN-SEQ-NO           OF XIRG045Y.                     70230000
702400     MOVE WS-EXCH-MSG-OBLGTN-ID                                   70240000
702500       TO PK-OBLGTN-ID           OF XIRG045Y.                     70250000
702600     MOVE WS-BILL-ACCTG-OFC-CD                                    70260000
702700       TO BILL-ACCTG-OFC-CD      OF XIRG045Y.                     70270000
702800                                                                  70280000
702900     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         70290000
703000     MOVE ZERO                   TO WS-RETRY-CT.                  70300000
703100                                                                  70310000
703200     PERFORM D110-SELECT-XIRG045Y                                 70320000
703300          UNTIL RESOURCE-AVAILABLE                                70330000
703400                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               70340000
703500                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  70350000
703600                                                                  70360000
703700     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            70370000
703800                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  70380000
703900            MOVE WS-D000          TO PROG-PAR-NO                  70390000
704000                                  OF Z9000LK1                     70400000
704100            MOVE WS-3999          TO ERRR-CD                      70410000
704200                                  OF E1000LK1                     70420000
704300            SET ERRR-IDX          TO 1                            70430000
704400            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    70440000
704500            SET ERRR-IDX          UP BY 1                         70450000
704600            MOVE WS-XIRG045Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    70460000
704700            MOVE SQLCA            TO SQLCA-AR                     70470000
704800                                  OF Z9000LK1                     70480000
704900            MOVE WS-XIRG045Y-VIEW TO VW-NM                        70490000
705000                                  OF Z9000LK1                     70500000
705100            PERFORM E000-CALL-ERRORS                              70510000
705200     END-IF.                                                      70520000
705300                                                                  70530000
705400     EJECT                                                        70540000
705500***************************************************************** 70550000
705600*                   D110 SELECT XIRG045Y                        * 70560000
705700*                                                               * 70570000
705800*    THIS PARAGRAPH WILL SELECT XIRG045Y ENTRY                  * 70580000
705900*                                                               * 70590000
706000*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 70600000
706100*                                                               * 70610000
706200***************************************************************** 70620000
706300 D110-SELECT-XIRG045Y.                                            70630000
706400                                                                  70640000
706500     EXEC SQL                                                     70650000
706600        INCLUDE XIRG45S0                                          70660000
706700     END-EXEC.                                                    70670000
706800                                                                  70680000
706900     EVALUATE SQLCODE OF SQLCA                                    70690000
707000       WHEN SQL-CALL-SUCCESSFUL                                   70700000
707100          SET RESOURCE-AVAILABLE TO TRUE                          70710000
707200          SET AUA7-ROW-FOUND     TO TRUE                          70720000
707300       WHEN SQL-ROW-NOT-FOUND                                     70730000
707400          SET RESOURCE-AVAILABLE TO TRUE                          70740000
707500          SET AUA7-ROW-NOT-FOUND TO TRUE                          70750000
707600       WHEN SQL-SYSTEM-ERROR                                      70760000
707700       WHEN SQL-DEADLOCK                                          70770000
707800          ADD 1 TO WS-RETRY-CT                                    70780000
707900       WHEN OTHER                                                 70790000
708000            MOVE WS-D100          TO PROG-PAR-NO                  70800000
708100                                  OF Z9000LK1                     70810000
708200            MOVE WS-3999          TO ERRR-CD                      70820000
708300                                  OF E1000LK1                     70830000
708400            SET ERRR-IDX          TO 1                            70840000
708500            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    70850000
708600            SET ERRR-IDX          UP BY 1                         70860000
708700            MOVE WS-XIRG045Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    70870000
708800            MOVE SQLCA            TO SQLCA-AR                     70880000
708900                                  OF Z9000LK1                     70890000
709000            MOVE WS-XIRG045Y-VIEW TO VW-NM                        70900000
709100                                  OF Z9000LK1                     70910000
709200            PERFORM E000-CALL-ERRORS                              70920000
709300     END-EVALUATE.                                                70930000
709400                                                                  70940000
709500     EJECT                                                        70950000
709600***************************************************************** 70960000
709700*                      D200 UPDATE XIRG045Y                     * 70970000
709800*                                                               * 70980000
709900*    THIS PARAGRAPH WILL UPDATE THE Z4AUA7 TABLE                * 70990000
710000*                                                               * 71000000
710100*    PARAGRAPHS CALLED: D210 UPDATE XIRG045Y                    * 71010000
710200*                       E000 CALL ERRORS                        * 71020000
710300*                                                               * 71030000
710400***************************************************************** 71040000
710500 D200-UPDATE-XIRG045Y.                                            71050000
710600                                                                  71060000
710700     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         71070000
710800     MOVE ZERO                   TO WS-RETRY-CT.                  71080000
710900                                                                  71090000
711000     PERFORM D210-UPDATE-XIRG045Y-ENTRY                           71100000
711100          UNTIL RESOURCE-AVAILABLE                                71110000
711200                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               71120000
711300                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  71130000
711400                                                                  71140000
711500     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            71150000
711600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  71160000
711700            MOVE WS-D200          TO PROG-PAR-NO                  71170000
711800                                  OF Z9000LK1                     71180000
711900            MOVE WS-3999          TO ERRR-CD                      71190000
712000                                  OF E1000LK1                     71200000
712100            SET ERRR-IDX          TO 1                            71210000
712200            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    71220000
712300            SET ERRR-IDX          UP BY 1                         71230000
712400            MOVE WS-XIRG045Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    71240000
712500            MOVE SQLCA            TO SQLCA-AR                     71250000
712600                                  OF Z9000LK1                     71260000
712700            MOVE WS-XIRG045Y-VIEW TO VW-NM                        71270000
712800                                  OF Z9000LK1                     71280000
712900            PERFORM E000-CALL-ERRORS                              71290000
713000     END-IF.                                                      71300000
713100                                                                  71310000
713200     EJECT                                                        71320000
713300***************************************************************** 71330000
713400*                   D210 UPDATE XIRG045Y                        * 71340000
713500*                                                               * 71350000
713600*    THIS PARAGRAPH WILL UPDATE THE XIRG045Y ENTRY              * 71360000
713700*                                                               * 71370000
713800*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 71380000
713900*                                                               * 71390000
714000***************************************************************** 71400000
714100 D210-UPDATE-XIRG045Y-ENTRY.                                      71410000
714200                                                                  71420000
714300     EXEC SQL                                                     71430000
714400        INCLUDE XIRG45U0                                          71440000
714500     END-EXEC.                                                    71450000
714600                                                                  71460000
714700     EVALUATE SQLCODE OF SQLCA                                    71470000
714800       WHEN SQL-CALL-SUCCESSFUL                                   71480000
714900          SET RESOURCE-AVAILABLE TO TRUE                          71490000
715000          ADD +1                 TO WS-XIRG045Y-UPDATE-CT         71500000
715100       WHEN SQL-SYSTEM-ERROR                                      71510000
715200       WHEN SQL-DEADLOCK                                          71520000
715300          ADD 1 TO WS-RETRY-CT                                    71530000
715400       WHEN OTHER                                                 71540000
715500            MOVE WS-D210          TO PROG-PAR-NO                  71550000
715600                                  OF Z9000LK1                     71560000
715700            MOVE WS-3999          TO ERRR-CD                      71570000
715800                                  OF E1000LK1                     71580000
715900            SET ERRR-IDX          TO 1                            71590000
716000            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    71600000
716100            SET ERRR-IDX          UP BY 1                         71610000
716200            MOVE WS-XIRG045Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    71620000
716300            SET ERRR-IDX          UP BY 1                         71630000
716400            MOVE TRMSN-TMSTMP     OF XIRG045Y                     71640000
716500              TO WS-TRAN-TS-TTS                                   71650000
716600            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    71660000
716700            MOVE SQLCA            TO SQLCA-AR                     71670000
716800                                  OF Z9000LK1                     71680000
716900            MOVE WS-XIRG045Y-VIEW TO VW-NM                        71690000
717000                                  OF Z9000LK1                     71700000
717100            PERFORM E000-CALL-ERRORS                              71710000
717200     END-EVALUATE.                                                71720000
717300                                                                  71730000
717400     EJECT                                                        71740000
717500                                                                  71750000
717600***************************************************************** 71760000
717700*                      D300 INSERT XIRG045Y                     * 71770000
717800*                                                               * 71780000
717900*    THIS PARAGRAPH WILL INSERT AN ENTRY TO Z4AUA7 TABLE        * 71790000
718000*                                                               * 71800000
718100*    PARAGRAPHS CALLED: D310 INSERT XIRG045Y ENTRY              * 71810000
718200*                       E000 CALL ERRRORS                       * 71820000
718300*                                                               * 71830000
718400***************************************************************** 71840000
718500 D300-INSERT-XIRG045Y.                                            71850000
718600                                                                  71860000
718700     MOVE ZEROS                   TO INV-UNBLBL-NO                71870000
718800                                  OF XIRG045Y                     71880000
718900                                     INV-UNBLBL-AMT               71890000
719000                                  OF XIRG045Y                     71900000
719100                                     MSG-UNBLBL-NO                71910000
719200                                  OF XIRG045Y                     71920000
719300                                     INV-BLLD-NO                  71930000
719400                                  OF XIRG045Y                     71940000
719500                                     INV-BLLD-AMT                 71950000
719600                                  OF XIRG045Y                     71960000
719700                                     MSG-BLLD-NO                  71970000
719800                                  OF XIRG045Y.                    71980000
719900                                                                  71990000
720000     SET RESOURCE-NOT-AVAILABLE  TO TRUE.                         72000000
720100     MOVE ZERO                   TO WS-RETRY-CT.                  72010000
720200                                                                  72020000
720300     PERFORM D310-INSERT-XIRG045Y-ENTRY                           72030000
720400          UNTIL RESOURCE-AVAILABLE                                72040000
720500                  OR WS-RETRY-CT > WS-PROG-RETRY-NO               72050000
720600                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  72060000
720700                                                                  72070000
720800     IF WS-RETRY-CT > WS-PROG-RETRY-NO                            72080000
720900                                  OF WS-PREREQ-DATA (WS-SUP-IDX)  72090000
721000            MOVE WS-D300          TO PROG-PAR-NO                  72100000
721100                                  OF Z9000LK1                     72110000
721200            MOVE WS-3999          TO ERRR-CD                      72120000
721300                                  OF E1000LK1                     72130000
721400            SET ERRR-IDX          TO 1                            72140000
721500            MOVE WS-RESOURCE-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    72150000
721600            SET ERRR-IDX          UP BY 1                         72160000
721700            MOVE WS-XIRG045Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    72170000
721800            MOVE SQLCA            TO SQLCA-AR                     72180000
721900                                  OF Z9000LK1                     72190000
722000            MOVE WS-XIRG045Y-VIEW TO VW-NM                        72200000
722100                                  OF Z9000LK1                     72210000
722200            PERFORM E000-CALL-ERRORS                              72220000
722300     END-IF.                                                      72230000
722400                                                                  72240000
722500     EJECT                                                        72250000
722600***************************************************************** 72260000
722700*                   D310 INSERT XIRG045Y ENTRY                  * 72270000
722800*                                                               * 72280000
722900*    THIS PARAGRAPH WILL INSERT XIRG045Y ENTRY                  * 72290000
723000*                                                               * 72300000
723100*    PARAGRAPHS CALLED: E000 CALL ERRORS                        * 72310000
723200*                                                               * 72320000
723300***************************************************************** 72330000
723400 D310-INSERT-XIRG045Y-ENTRY.                                      72340000
723500                                                                  72350000
723600     EXEC SQL                                                     72360000
723700        INCLUDE XIRG45I0                                          72370000
723800     END-EXEC.                                                    72380000
723900                                                                  72390000
724000     EVALUATE SQLCODE OF SQLCA                                    72400000
724100       WHEN SQL-CALL-SUCCESSFUL                                   72410000
724200          SET RESOURCE-AVAILABLE TO TRUE                          72420000
724300          ADD +1                 TO WS-XIRG045Y-INSERT-CT         72430000
724400       WHEN SQL-SYSTEM-ERROR                                      72440000
724500       WHEN SQL-DEADLOCK                                          72450000
724600          ADD 1 TO WS-RETRY-CT                                    72460000
724700       WHEN OTHER                                                 72470000
724800            MOVE WS-D310          TO PROG-PAR-NO                  72480000
724900                                  OF Z9000LK1                     72490000
725000            MOVE WS-3999          TO ERRR-CD                      72500000
725100                                  OF E1000LK1                     72510000
725200            SET ERRR-IDX          TO 1                            72520000
725300            MOVE WS-DB2-BAD-RTN   TO ERRR-DISPL-FLDS(ERRR-IDX)    72530000
725400            SET ERRR-IDX          UP BY 1                         72540000
725500            MOVE WS-XIRG045Y-MSG  TO ERRR-DISPL-FLDS(ERRR-IDX)    72550000
725600            SET ERRR-IDX          UP BY 1                         72560000
725700            MOVE TRMSN-TMSTMP     OF XIRG045Y                     72570000
725800              TO WS-TRAN-TS-TTS                                   72580000
725900            MOVE WS-TRAN-TS       TO ERRR-DISPL-FLDS(ERRR-IDX)    72590000
726000            MOVE SQLCA            TO SQLCA-AR                     72600000
726100                                  OF Z9000LK1                     72610000
726200            MOVE WS-XIRG045Y-VIEW TO VW-NM                        72620000
726300                                  OF Z9000LK1                     72630000
726400            PERFORM E000-CALL-ERRORS                              72640000
726500     END-EVALUATE.                                                72650000
726600     EJECT                                                        72660000
726610******************************************************************72661000
726620*  V100-VLDT-DATE-NON-LEAP-YR                                    *72662000
726630*                                                                *72663000
726640*  THIS PARA CHECKS FOR THE VALID DATE VALUE AND IF IT IS        *72664000
726650*  NOT A VALID DATE CONVERT IT TO NEXT DATE FOR WESTERN          *72665000
726660*                                                                *72666000
726670******************************************************************72667000
726680 V100-VLDT-DATE-NON-LEAP-YR.                                      72668000
726690                                                                  72669000
726698     MOVE SPACES TO INPUT-OUTPUT-AREA OF DTATTR                   72669800
726699     SET UPPER-CASE     OF DTATTR     TO TRUE                     72669900
726700     SET USER-SPECIFIED OF DTATTR     TO TRUE                     72670000
726702                                                                  72670200
726703     MOVE GID-EXPTD-BILL-DAT OF XIRG027Y(1:4) TO                  72670300
726704          DF-YYYYMMDD OF DTATTR(1:4)                              72670400
726705     MOVE WS-01-LIT   TO DF-YYYYMMDD OF DTATTR(5:2)               72670500
726706     MOVE WS-01-LIT   TO DF-YYYYMMDD OF DTATTR(7:2)               72670600
726707                                                                  72670700
726710     CALL DATETIME USING DTATTR                                   72671000
726711                                                                  72671100
726712     IF FB-CODE OF DTATTR = 0                                     72671200
726713        CONTINUE                                                  72671300
726714     ELSE                                                         72671400
726718        MOVE WS-DATETIME-ERR     TO ERRR-CD OF E1000LK1           72671800
726719        DISPLAY '******DATETIME ERROR****** '                     72671900
726720        MOVE DF-YYYYMMDD OF DTATTR TO                             72672000
726721              ERRR-DISPL-FLDS OF Z9000LK1 (1)                     72672100
726722        PERFORM E000-CALL-ERRORS                                  72672200
726726     END-IF.                                                      72672600
726727                                                                  72672700
726728     IF DA-LEAP-YEAR-YES                                          72672800
726729        CONTINUE                                                  72672900
726730     ELSE                                                         72673000
726731        DISPLAY 'NOT LEAP YEAR'                                   72673106
726732        MOVE WS-03-LIT  TO GID-EXPTD-BILL-DAT OF XIRG027Y(6:2)    72673200
726733        MOVE WS-01-LIT  TO GID-EXPTD-BILL-DAT OF XIRG027Y(9:2)    72673300
726734     END-IF.                                                      72673400
726735                                                                  72673500
726737     EJECT                                                        72673700
726738                                                                  72673800
726740***************************************************************** 72674000
726800*                      E100 CALL ERRORS                         * 72680000
726900*                                                               * 72690000
727000*    THIS PARAGRAPH WILL CALL THE ERRORS PROCESS.               * 72700000
727100*                                                               * 72710000
727200*    PARAGRAPHS CALLED: Z100 CALL ABEND                         * 72720000
727300*                                                               * 72730000
727400***************************************************************** 72740000
727500 E000-CALL-ERRORS.                                                72750000
727600                                                                  72760000
727700     MOVE SPLR-ID             OF SPLR-TBL(SUP-IDX)                72770000
727800       TO SPLR-ID             OF E1000LK1.                        72780000
727900     MOVE WS-PROGRAM-NAME-LIT TO PROG-ID                          72790000
728000                              OF E1000LK1.                        72800000
728100     MOVE WS-GDF-FUNCTION                                         72810000
728200       TO FUNC-ID             OF E1000LK1                         72820000
728300     MOVE WS-CURR-PRCSS-CY-DAT(WS-SUP-IDX)                        72830000
728400       TO CURR-PRCSS-CY-DAT   OF E1000LK1.                        72840000
728500                                                                  72850000
728600     CALL PGM-XIRE1000 USING E1000LK1.                            72860000
728700                                                                  72870000
728800     EVALUATE TRUE                                                72880000
728900       WHEN RTRN-CD           OF E1000LK1 = ZEROS                 72890000
729000         IF FATAL                                                 72900000
729100             PERFORM Z100-CALL-ABEND                              72910000
729200         END-IF                                                   72920000
729300       WHEN OTHER                                                 72930000
729400         SET ERRR-IDX         TO 1                                72940000
729500         MOVE WS-E000-MSG     TO ERRR-DISPL-FLDS(ERRR-IDX)        72950000
729600         SET ERRR-IDX         UP BY 1                             72960000
729700         MOVE ERRR-CD         OF E1000LK1                         72970000
729800                              TO ERRR-DISPL-FLDS(ERRR-IDX)        72980000
729900         MOVE ERRR-SQLCA      OF E1000LK1                         72990000
730000           TO ERRR-SQLCA      OF Z9000LK1                         73000000
730100         PERFORM Z100-CALL-ABEND                                  73010000
730200     END-EVALUATE.                                                73020000
730300                                                                  73030000
730400     EJECT                                                        73040000
730500***************************************************************** 73050000
730600*                Z100 CALL ABEND                                * 73060000
730700*                                                               * 73070000
730800*    THIS PARAGRAPH CALLS THE ABEND SUBMODULE.                  * 73080000
730900*                                                               * 73090000
731000*    PARAGRAPHS CALLED: NONE                                    * 73100000
731100*                                                               * 73110000
731200***************************************************************** 73120000
731300                                                                  73130000
731400 Z100-CALL-ABEND.                                                 73140000
731500                                                                  73150000
731600     SET ABND-LITL-CD OF Z9000LK1 TO TRUE.                        73160000
731700     SET DUMP-ACTN-CD OF Z9000LK1 TO TRUE.                        73170000
731800     MOVE WS-CURR-TMSTMP          TO PROG-STRT-TMSTMP             73180000
731900                                  OF Z9000LK1.                    73190000
732000     MOVE WS-PROGRAM-NAME-LIT     TO MDLE-ID                      73200000
732100                                  OF Z9000LK1.                    73210000
732200     MOVE ERRR-MSG-TEXT           OF E1000LK1                     73220000
732300       TO ERRR-MSG-TEXT           OF Z9000LK1.                    73230000
732400     MOVE TRNSCTN-ID              OF E1000LK1                     73240000
732500       TO TRNSCTN-ID              OF Z9000LK1.                    73250000
732600     MOVE TRNSCTN-SEQ-NO          OF E1000LK1                     73260000
732700       TO TRNSCTN-SEQ-NO          OF Z9000LK1.                    73270000
732800     MOVE SPLR-ID                 OF SPLR-TBL(SUP-IDX)            73280000
732900       TO SPLR-ID                 OF Z9000LK1.                    73290000
733000     MOVE WS-GDF-FUNCTION                                         73300000
733100       TO FUNC-ID                 OF Z9000LK1.                    73310000
733200     MOVE WS-PROGRAM-NAME-LIT     TO PROG-ID                      73320000
733300                                  OF Z9000LK1.                    73330000
733400     IF RTRN-CD                   OF E1000LK1                     73340000
733500      = ZEROS                                                     73350000
733600         MOVE ERRR-CD             OF E1000LK1                     73360000
733700           TO ERRR-CD             OF Z9000LK1                     73370000
733800     ELSE                                                         73380000
733900         MOVE RTRN-CD             OF E1000LK1                     73390000
734000           TO ERRR-CD             OF Z9000LK1                     73400000
734100     END-IF.                                                      73410000
734200     MOVE ERRR-DA                 OF E1000LK1                     73420000
734300       TO ERRR-DA                 OF Z9000LK1.                    73430000
734400                                                                  73440000
734500     CALL PGM-XIRZ9000 USING Z9000LK1.                            73450000
734600     EJECT                                                        73460000
