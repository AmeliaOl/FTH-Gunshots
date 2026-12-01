# README

The ***data_treatment.R*** script is the only file of interest here. Its main purpose is defining potential gunshots based on fire timing and fire site through the following steps:

- correct date and time variables type
- correct errors in fire timing
- based on fire timing, define an interval where it is probable to hear the gunshot (up to 30s before and 59s after the gunshot fire time)
- for each 4-second sequence where the algorithm detected a gunshot, define if it is probable based on those intervals (potential_gunshot variable)
- add the corresponding gunshot_id to sequences that probably contains one of our gunshot
- add the true_positive variable (if we truly hear a gunshot in the audio file) and the detected_sound variable (precision on the sound when not a gunshot)