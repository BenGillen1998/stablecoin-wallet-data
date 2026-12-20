from pathlib import Path
here=Path(__file__).resolve().parent
text=(here/'joint.R').read_text()
replacements={
"supplemental=paste0(M,'/transaction_fifo_20261123/supplemental/prepared/supplemental.rds')":"supplemental=paste0(M,'/corrected_update_20261107/p5/point/point_fits.rds')",
"6d76fc1be2d8925902ac38063482567f":"513b087b64c4b6b06baf313180543efb",
"for(rule in c('FIFO_BASE','OLDER_TX'))":"for(rule in 'FIFO_BASE')",
"for(r in 0:500)":"for(r in 0L)",
"if(rule=='OLDER_TX')for(fam":"if(rule=='FIFO_BASE')for(fam",
"ff<-Q$point$fits[[fam]]":"ff<-Q$fits[[fam]]",
"'All baseline lognormal 500 draws share certified original multiplicities; families are point-only.'":"'FIFO_BASE family predictions are point-only; the separate accepted joint export retains paired lognormal bootstrap inference.'",
}
for old,new in replacements.items():
    if text.count(old)!=1:raise RuntimeError('Replacement not unique: '+old)
    text=text.replace(old,new)
needle="gate(identical(Z$roles,P$S$roles)&&identical(Z$tokens,P$S$tokens)&&identical(Z$sp4,P$S$sp4),'identical frozen designs')"
text=text.replace(needle,needle+"\ngate(identical(Q$design$roles,Z$roles)&&identical(Q$design$tokens,Z$tokens)&&identical(Q$design$sp4,Z$sp4),'FIFO family design matches zero reference')")
(here/'joint_fifo_families.R').write_text(text,encoding='utf-8',newline='\n')
