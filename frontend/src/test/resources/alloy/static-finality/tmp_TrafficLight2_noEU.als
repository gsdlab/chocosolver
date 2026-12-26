// Remove block
fact { all self_ : feature_model | always (self_ in alive_feature_model implies (all  feature_model_1 : (self_ & alive_feature_model) | after (feature_model_1 in (alive_feature_model)))) }
fact { all self_ : feature_model | always (self_ in alive_feature_model implies (all  feature_model_1 : (self_ & alive_feature_model) | (not before not (!(some root))) || (before (feature_model_1 in (alive_feature_model))))) }
// Remove block

fact { all self_ : EU | always (self_ in alive_EU implies (all  EU_1 : (self_ & alive_EU) | after (not some self_.(@p_EU :> alive_feature_model) or (EU_1 in ((self_.(@p_EU :> alive_feature_model)).@r_EU))))) }
fact { all self_ : EU | always (self_ in alive_EU implies (all  EU_1 : (self_ & alive_EU) | (not before (some self_.(@p_EU :> alive_feature_model) and not (!(some self_.(@p_EU :> alive_feature_model))))) || (before (some self_.(@p_EU :> alive_feature_model) and (EU_1 in ((self_.(@p_EU :> alive_feature_model)).@r_EU)))))) }
