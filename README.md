Repository associated to the clubs analysis 

1. Prepare data 10_prepare_data
   
   A) Load
   - Idealista (private data) (13_get_idealista)
   - Adrh ✓ -> from INE with ineAtlas (pablo guzman) package (11_get_public_data)
   - Catastro (12_get_catastro)
   
   B) Merge it

2. Run clubs 20_clubs

   21_do_clubs : run les clubs au niveau aire métropolitaine et au niveau district, puor les prix de vente et de loyer, en niveau et en log (2x2x2 = 8 fois). Les paramètres sont inscrits dans config.yaml 

   A) Metropolitan level (ML) club
     - Sale prices
     - Rent prices 
   
   B) District level (DL) club
    - Sale prices
    - Rent prices
  
3. Descriptives of ML / DL clubs for sales and rent

4. Modelisation

   A) Logit

   B) Probit (proba of being in same club)

5. Spatial analysis 
