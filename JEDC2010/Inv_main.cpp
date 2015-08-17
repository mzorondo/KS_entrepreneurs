void initialize0(void)
 {
	 num=100;
	 contQI=0;
	 contalfasup=0;
	 contQtot1=0;
	 contINN=0;
	 contIMM=0;
	 contfront=0;
	 contfront2=0;
	 contA1entry=0;
	 contA1front=0;
	 contFE=0;
	 DebonGDPm1=0;
	 DebonGDPm2=0;
	 contSI=0;
	 contMONOP=0;
	 contcpi1=0;
	 contppi1=0;
	 contCC=0;
	 contIMMnaz=0;
	 contIMMfor=0;
	 umin=0;
	 
	 INITIALIZE();				// Fare check seed!
 }
			
void t_step(int tLSD)
		{
			 if ( tLSD != ( t + 1 ) )	// wrong timing?
			 {
				 plog("\n ERROR: Invalid update time");
				 return;
			 }
			 t = tLSD;					// synchro time
			 
			 if ( t > 1 )				// postpone the update to allow consistency
			 {							// in LSD when retrieving lagged variables
				 UPDATE();		// aggiorna variabili del'ultimo periodo
				 OVERBOOST();
			 }
			 
			 MACH();

		 	 BROCHURE();

		 	 INVEST();		// calcolo investimenti

		 	 PRODMACH();

		 	 COMPET2();		// calcolo competitivita, market share 

		 	 PROFIT();		// calcolo domanda di lavoro, profitti e ricchezza netta imprese

		 	 MACRO();		// calcolo variabili aggregate

		 	 ENTRYEXIT();	// Entry & Exit

			 if (flagTCGEN==1)
				 TECHANGEX();	// Technical change exogenous
			 else
				 if (flagTCGEN==2)
					 TECHANGEND();  // Technical change endogenous
				 else
					 plog("\n ERRORE: flagTCGEN!");
			 
			 if (t==1) 
			 {
			 	 Y0=Y;
			 	 Am0=Am(1);
				 LD0=LD;
				 Pi20=Pitot2;
				 Pi10=Pitot1;
			 }	
			 if (parbertot > parbermax)
			 {
				 parbermax=parbertot;
				 tbermax=t;
			 }
			 if (parbertot1 > parbermax1)
			 {
				 parbermax1=parbertot1;
				 tbermax1=t;
			 }
			 
		} 
