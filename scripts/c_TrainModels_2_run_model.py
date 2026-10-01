#%% select model and load settings/data
import numpy as np
import pandas as pd
import pastas as ps
import os

#%% run full cross validation on specified models
well_id = ['rl02']
model_name = ['flex_nopump', 'flex_nopump_river',
              'flex_lump2', 'flex_lump2_river',
              'flex_lump4', 'flex_lump4_river',
              'flex_ind2', 'flex_ind2_river',
              'flex_ind4', 'flex_ind4_river']
for w in range(len(well_id)):
    well = well_id[w]
    for m in range(len(model_name)):
        name = model_name[m]
        model_dir = 'data/models/'+well+'/'+name+'/'
        input_dir = model_dir+'in/'
        output_dir = model_dir+'out/'
        
        input_settings = pd.read_csv(model_dir+'input_settings.csv')
        
        eval_method = input_settings.loc[input_settings['setting'] == 'eval_method', 'value'].squeeze()
        eval_settings = pd.read_csv(model_dir+'eval_settings.csv')
        
        warmup = input_settings.loc[input_settings['setting'] == 'warmup', 'value'].squeeze()
        
        rch_model = input_settings.loc[input_settings['setting'] == 'rch_model', 'value'].squeeze()
        rch_function = input_settings.loc[input_settings['setting'] == 'rch_function', 'value'].squeeze()
        runoff_mode = input_settings.loc[input_settings['setting'] == 'runoff', 'value'].squeeze()
        
        gwl = pd.read_csv(input_dir+'gwl.csv', parse_dates = True, index_col='date')['gwl']
        precip = pd.read_csv(input_dir+'precip.csv', parse_dates = True, index_col='date')['precip']
        et = pd.read_csv(input_dir+'et.csv', parse_dates = True, index_col='date')['et']
        pump = pd.read_csv(input_dir+'pump.csv', parse_dates = True, index_col='date')['pump']
        
        pumping_source = input_settings.loc[input_settings['setting'] == 'pumping_source', 'value'].squeeze()
        pumping_ag = input_settings.loc[input_settings['setting'] == 'pumping_ag', 'value'].squeeze()
        
        river_gage = input_settings.loc[input_settings['setting'] == 'river_gage', 'value'].squeeze()
        if not pd.isna(river_gage):
            stage = pd.read_csv(input_dir+'stage.csv', parse_dates = True, index_col='date').squeeze()
            stage = stage.asfreq('d')
            # ps.plots.series(head = gwl, stresses = [precip, et, pump, stage], hist = False)
        # else:
            # ps.plots.series(head = gwl, stresses = [precip, et, pump], hist = False)
            
        period_correction = input_settings.loc[input_settings['setting'] == 'period_correction', 'value'].squeeze()
        
        projections = input_settings.loc[input_settings['setting'] == 'projections', 'value'].squeeze()
            
        # train model and save outputs for each evaluation set
        
        #loop through evaluation sets 
        for i in range(1,len(eval_settings)+1):
            if i < len(eval_settings):
                set_name = 'cv'+str(i)
            if i == len(eval_settings):
                set_name = 'full_cal'
                
            #get input data and dates for each train/test split
            if eval_method == 'sliding_window':
                train_start = eval_settings.loc[i-1, 'start_date']
                train_end = eval_settings.loc[i-1, 'split_date']
                test_start = eval_settings.loc[i-1, 'split_date']
                test_end = eval_settings.loc[i-1, 'end_date']
                
                ml = ps.Model(gwl, name = 'head')
                
            if eval_method == 'blocked_cv':
                train_start = gwl.index[0]
                train_end = gwl.index[-1]
                test_start = eval_settings.loc[i-1, 'holdout_start']
                test_end = eval_settings.loc[i-1, 'holdout_end']
                
                gwl_in = gwl[np.logical_not(np.logical_and(gwl.index >= test_start, gwl.index <= test_end))]
                ml = ps.Model(gwl_in, name = 'head')
                
            if eval_method == 'growing_window':
                train_start = gwl.index[0]
                train_end = eval_settings.loc[i-1, 'split_date']
                test_start = eval_settings.loc[i-1, 'split_date']
                test_end = eval_settings.loc[i-1, 'end_date']
                
                ml = ps.Model(gwl, name = 'head')
                
            if eval_method == 'none':
                train_start = gwl.index[0]
                train_end = gwl.index[-1]
                
                ml = ps.Model(gwl, name = 'head')
        
            #add other model elements
            #recharge
            
            #get transfer function shape
            if rch_function == 'exponential':
                rf = ps.Exponential()
            if rch_function == 'gamma':
                rf = ps.Gamma()
            if rch_function == 'fourparam':
                rf = ps.FourParam()
                
            #nonlinear recharge
            if rch_model == 'flex':
                rch_stress = ps.RechargeModel(prec = precip, evap = et, 
                                              recharge=ps.rch.FlexModel(interception=False), 
                                              rfunc=rf, 
                                              name = 'recharge')
                ml.add_stressmodel(rch_stress)
                ml.set_parameter('recharge_lp', initial=1e-5, vary = False)
                ml.set_parameter('recharge_kv', initial=1.0, vary = False)
                ml.set_parameter('recharge_srmax', initial=250, vary = False)
            if rch_model == 'pet':
                rch_stress = ps.RechargeModel(prec = precip, evap = et, 
                                              recharge=ps.rch.Peterson(), 
                                              rfunc=rf, 
                                              name = 'recharge')
                ml.add_stressmodel(rch_stress)
                ml.set_parameter('recharge_gamma', initial=0, vary = False)
                ml.set_parameter('recharge_alpha', initial=0, vary = False)
            if rch_model == 'twos':
                rch_stress = ps.RechargeModel(prec = precip, evap = et, 
                                              recharge=ps.rch.TwoS(), 
                                              rfunc=rf, 
                                              name = 'recharge')
                ml.add_stressmodel(rch_stress)
                ml.set_parameter('recharge_gammad', initial = 0, vary = False)
                ml.set_parameter('recharge_alpha', initial = 0, vary = False)
                ml.set_parameter('recharge_srmax', initial = 200, vary = False)
            if rch_model == 'flex_alpha':
                rch_stress = ps.RechargeModel(prec = precip, evap = et, 
                                              recharge=ps.rch.Flex_alpha(interception = False), 
                                              rfunc=rf, 
                                              name = 'recharge')
                ml.add_stressmodel(rch_stress)
                ml.set_parameter('recharge_lp', initial=1e-5, vary = False)
                ml.set_parameter('recharge_kv', initial=1.0, vary = False)
                ml.set_parameter('recharge_srmax', initial=250, vary = False)
                if pd.isna(runoff_mode):
                    ml.set_parameter('recharge_alpha', initial=0, vary = False)
                elif runoff_mode == 'linear':
                    ml.set_parameter('recharge_alpha', initial=1, vary = False)
                elif runoff_mode == 'nonlinear':
                    ml.set_parameter('recharge_alpha', initial=0, vary = True)
        
            #linear recharge
            if rch_model == 'linear':
                rch_stress = ps.RechargeModel(prec = precip, evap = et, 
                                              recharge=ps.rch.Linear(), 
                                              rfunc=rf, 
                                              name = 'recharge')
                ml.add_stressmodel(rch_stress)
                ml.set_parameter('recharge_f', initial = -1, vary = False)
            
            #pumping
            if not pd.isna(pumping_source):
                if pumping_ag == 'ind':
                    ind_pump = pd.read_csv(input_dir+'pump_ts.csv', parse_dates = True, index_col='date')
                    ind_pump = ind_pump.astype(float)
                    ind_pump_list = list()
                    for c in range(ind_pump.shape[1]):
                        col_sel = ind_pump.iloc[:,c]
                        ind_pump_list.append(col_sel)
                    ind_dist = pd.read_csv(input_dir+'pump_dist.csv', index_col = 'pdiv_id').squeeze()
                    pump_stress = ps.WellModel(stress = ind_pump_list, name = 'irr', 
                                                   distances = ind_dist.values)
                else:    
                    pump_stress = ps.StressModel(stress = pump, rfunc = ps.Hantush(), name = 'irr', up = False, settings = 'well')
                ml.add_stressmodel(pump_stress)
            
            #river stage
            if not pd.isna(river_gage):
                stage_stress = ps.StressModel(stress = stage, rfunc = ps.Gamma(), name = 'stage', settings = 'waterlevel')
                ml.add_stressmodel(stage_stress)
            
            #step
            if period_correction == 'step':
                step = ps.StepModel("2016-10-01", rfunc=ps.One(), name="step")
                ml.add_stressmodel(step)
                
            #noise
            ml.add_noisemodel(ps.noisemodels.ArNoiseModel())
            ml.set_parameter('noise_alpha', initial = 2, vary = True) #sometimes the noise model doesn't calibrate when the initial value is 1, idk why
            
            #solve
            if(warmup == 'TRUE'):
                warmup_end = max(train_start, pd.to_datetime('1984-01-01'))
            else:
                warmup_end = train_start
            ml.solve(tmin = warmup_end, tmax = train_end, freq_obs='30D', report = False)
            
            #save fit metrics
            metrics = {'metric': ['R2', 'RMSE', 'KGE', 'AICc'],
                       'value': [ml.stats.rsq(), ml.stats.rmse(), ml.stats.kge(), ml.stats.aicc()],
                       'well': well,
                       'model_name': name,
                       'train_set': set_name}
            pd.DataFrame(metrics).to_csv(output_dir+'metrics/'+set_name+'.csv', index = False)
            
            #save parameters
            params = ml.parameters
            params['well'] = well
            params['model_name'] = name
            params['train_set'] = set_name
            params.to_csv(output_dir+'params/'+set_name+'.csv')
            
            #save training series
            train_series = ml.get_output_series()
            #filter out the dates in the test period
            train_series = train_series[np.logical_not(np.logical_and(train_series.index >= test_start, train_series.index <= test_end))]
            train_series['well'] = well
            train_series['model_name'] = name
            train_series['train_set'] = set_name
            train_series.to_csv(output_dir+'train_series/'+set_name+'.csv')
            
            #simulate test period and save
            test_series =  pd.DataFrame(ml.simulate(tmin = test_start, tmax = test_end))
            test_series['well'] = well
            test_series['model_name'] = name
            test_series['train_set'] = set_name
            test_series.to_csv(output_dir+'test_series/'+set_name+'.csv')
            
            #save noise diagnostics
            noise = ml.get_output_series()['Noise']
            noise = noise.dropna()
            acf = ps.stats.acf(noise, full_output=True, alpha = 0.05, bin_method = 'gaussian', min_obs = 30)
            acf['well'] = well
            acf['model_name'] = name
            acf['train_set'] = set_name
            acf.to_csv(output_dir+'noise_acf/'+set_name+'.csv')
            
            #save transfer functions
            rch_pulse = pd.DataFrame(ml.get_block_response('recharge'))
            rch_pulse['well'] = well
            rch_pulse['model_name'] = name
            rch_pulse['train_set'] = set_name
            rch_pulse.to_csv(output_dir+'transfer_functions/'+set_name+'_rch_pulse.csv')
            
            rch_integral = pd.DataFrame(ml.get_step_response('recharge'))
            rch_integral['well'] = well
            rch_integral['model_name'] = name
            rch_integral['train_set'] = set_name
            rch_integral.to_csv(output_dir+'transfer_functions/'+set_name+'_rch_integral.csv')
            
            if not pd.isna(pumping_source):
                irr_pulse = pd.DataFrame(ml.get_block_response('irr'))
                irr_pulse['well'] = well
                irr_pulse['model_name'] = name
                irr_pulse['train_set'] = set_name
                irr_pulse.to_csv(output_dir+'transfer_functions/'+set_name+'_irr_pulse.csv')
                
                irr_integral = pd.DataFrame(ml.get_step_response('irr'))
                irr_integral['well'] = well
                irr_integral['model_name'] = name
                irr_integral['train_set'] = set_name
                irr_integral.to_csv(output_dir+'transfer_functions/'+set_name+'_irr_integral.csv')
            
            if not pd.isna(river_gage):
                stage_pulse = pd.DataFrame(ml.get_block_response('stage'))
                stage_pulse['well'] = well
                stage_pulse['model_name'] = name
                stage_pulse['train_set'] = set_name
                stage_pulse.to_csv(output_dir+'transfer_functions/'+set_name+'_stage_pulse.csv')
                
                stage_integral = pd.DataFrame(ml.get_step_response('stage'))
                stage_integral['well'] = well
                stage_integral['model_name'] = name
                stage_integral['train_set'] = set_name
                stage_integral.to_csv(output_dir+'transfer_functions/'+set_name+'_stage_integral.csv')
                
            print('set '+str(i)+'/'+str(len(eval_settings))+ ' done!!')
        # ml.plots.diagnostics()
        # ml.plots.results()
        # print(metrics)
        
        #run projections
        if projections == 'TRUE':
            proj_input_dirs = os.listdir(input_dir+'projections/')
            proj_output_dir = model_dir+'out/projections/'
            for gcm in range(1, len(proj_input_dirs)+1):
                climate_scenario = proj_input_dirs[gcm-1]
                proj_input_dir = input_dir+'projections/'+climate_scenario+'/'
                
                proj_precip = pd.read_csv(proj_input_dir+'precip.csv', parse_dates = True, index_col='date')['precip']
                proj_et = pd.read_csv(proj_input_dir+'et.csv', parse_dates = True, index_col='date')['et']
                proj_pump = pd.read_csv(proj_input_dir+'pump.csv', parse_dates = True, index_col='date')['pump']
                
                pml = ps.Model(gwl, name = 'head')
                
                if rch_model == 'flex':
                    rch_stress = ps.RechargeModel(prec = proj_precip, evap = proj_et, 
                                                  recharge=ps.rch.FlexModel(interception=False), 
                                                  rfunc=rf, 
                                                  name = 'recharge')
                    pml.add_stressmodel(rch_stress)
                if rch_model == 'linear':
                    rch_stress = ps.RechargeModel(prec = proj_precip, evap = proj_et, 
                                                  recharge=ps.rch.Linear(), 
                                                  rfunc=rf, 
                                                  name = 'recharge')
                    pml.add_stressmodel(rch_stress)
                    
                if not pd.isna(pumping_source):
                    pump_stress = ps.StressModel(stress = proj_pump, rfunc = ps.Hantush(), name = 'irr', up = False, settings = 'well')
                    pml.add_stressmodel(pump_stress)
                
                if period_correction == 'step':
                    step = ps.StepModel("2016-10-01", rfunc=ps.One(), name="step")
                    pml.add_stressmodel(step)
                
                pml.add_noisemodel(ps.noisemodels.ArNoiseModel())
                pml.set_parameter('noise_alpha', initial = 2, vary = True) #sometimes the noise model doesn't calibrate when the initial value is 1, idk why
                
                for i in range(1, len(ml.parameters)+1):
                    param_sel = ml.parameters.index[i-1]
                    param_val = ml.parameters['optimal'][i-1]
                    pml.set_parameter(param_sel, initial = param_val, vary = False)
                
                proj_output = pml.get_output_series(tmin = train_start, tmax = '2099-12-31')
                proj_output['well'] = well
                proj_output['model_name'] = name
                proj_output['scenario'] = climate_scenario
                proj_output.to_csv(proj_output_dir+climate_scenario+'.csv', index_label = 'date')
        print('model '+str(m+1)+'/'+str(len(model_name))+ ' done!!')
    print('well '+str(w+1)+'/'+str(len(well_id))+ ' done!!')
#%% run just the full-series calibration on a single model - load data
well = 'rl02'
name = 'flex_ind4'

model_dir = 'data/models/'+well+'/'+name+'/'
input_dir = model_dir+'in/'

input_settings = pd.read_csv(model_dir+'input_settings.csv')

rch_model = input_settings.loc[input_settings['setting'] == 'rch_model', 'value'].squeeze()
rch_function = input_settings.loc[input_settings['setting'] == 'rch_function', 'value'].squeeze()

gwl = pd.read_csv(input_dir+'gwl.csv', parse_dates = True, index_col='date')['gwl']
precip = pd.read_csv(input_dir+'precip.csv', parse_dates = True, index_col='date')['precip']
et = pd.read_csv(input_dir+'et.csv', parse_dates = True, index_col='date')['et']
pump = pd.read_csv(input_dir+'pump.csv', parse_dates = True, index_col='date')['pump']

pumping_ag = input_settings.loc[input_settings['setting'] == 'pumping_ag', 'value'].squeeze()

river_gage = input_settings.loc[input_settings['setting'] == 'river_gage', 'value'].squeeze()
if not pd.isna(river_gage):
    stage = pd.read_csv(input_dir+'stage.csv', parse_dates = True, index_col='date').squeeze()
    stage = stage.asfreq('d')
    ps.plots.series(head = gwl, stresses = [precip, et, pump, stage], hist = False)
else:
    ps.plots.series(head = gwl, stresses = [precip, et, pump], hist = False)

#%% run it
ml = ps.Model(gwl, name = 'head')

#recharge
rch_lin = ps.RechargeModel(prec = precip, evap = et, recharge=ps.rch.Linear(), rfunc=ps.Gamma(), name = 'recharge')
rch_flex = ps.RechargeModel(prec = precip, evap = et, recharge=ps.rch.FlexModel(interception=False), rfunc=ps.Exponential(), name = 'recharge')
rch_flex_alpha = ps.RechargeModel(prec = precip, evap = et, recharge=ps.rch.Flex_alpha(interception=False), rfunc=ps.Exponential(), name = 'recharge')
rch_pet = ps.RechargeModel(prec = precip, evap = et, recharge=ps.rch.Peterson(), rfunc=ps.Exponential(), name = 'recharge')

ml.add_stressmodel(rch_flex)
ml.set_parameter('recharge_lp', initial=1e-5, vary = False)
ml.set_parameter('recharge_kv', initial=1.0, vary = False)
ml.set_parameter('recharge_srmax', initial=250, vary = False)
# ml.set_parameter('recharge_alpha', initial=0, vary = False)
# ml.add_stressmodel(rch_pet)
# ml.set_parameter('recharge_gamma', initial=0, vary = False)
# ml.set_parameter('recharge_alpha', initial=0, vary = False)
# ml.set_parameter('recharge_scap', initial=2.39, vary = True)
# ml.add_stressmodel(rch_lin)
# ml.set_parameter('recharge_f', initial = -1, vary = False)
# ml.set_parameter('constant_d', initial = 0, vary = False)
# ml.set_parameter('recharge_A', pmax = 0.4)
# ml.add_stressmodel(rch_twos)
# ml.set_parameter('recharge_gammad', initial = 0, vary = False)
# ml.set_parameter('recharge_alpha', initial = 0, vary = False)
# ml.set_parameter('recharge_srmax', initial = 200, vary = False)

#pumping
if pumping_ag == 'ind':
    ind_pump = pd.read_csv(input_dir+'pump_ts.csv', parse_dates = True, index_col='date')
    ind_pump = ind_pump.astype(float)
    pump_list = list()
    for i in range(ind_pump.shape[1]):
        col_sel = ind_pump.iloc[:,i]
        pump_list.append(col_sel)
    ind_dist = pd.read_csv(input_dir+'pump_dist.csv', index_col = 'pdiv_id').squeeze()
    pump_stress = ps.WellModel(stress = pump_list, name = 'pump', distances = ind_dist.values)
else:
    pump_stress = ps.StressModel(stress = pump, rfunc = ps.Hantush(), name = 'irr', up = False, settings = 'well')
ml.add_stressmodel(pump_stress)

#river
if not pd.isna(river_gage):
    stage_stress = ps.StressModel(stress = stage, rfunc = ps.Gamma(), name = 'stage', settings = 'waterlevel')
    ml.add_stressmodel(stage_stress)

step = ps.StepModel("2016-10-01", rfunc=ps.One(), name="step")
ml.add_stressmodel(step)

ml.add_noisemodel(ps.noisemodels.ArNoiseModel())
ml.set_parameter('noise_alpha', initial = 2, vary = True)

ml.solve(tmin = max(gwl.index[0], pd.to_datetime('1984-01-01')), tmax = '2024-12-31', report='full', freq_obs='30D', freq = '1D')
metrics = {'metric': ['R2', 'RMSE', 'KGE', 'AICc'],
           'value': [ml.stats.rsq(), ml.stats.rmse(), ml.stats.kge(), ml.stats.aicc()]}
print(metrics)
ml.plots.results()
ml.plots.diagnostics()
ml.stats.diagnostics()

# noise = ml.get_output_series()['Noise']
# noise = noise.dropna()
# ps.stats.acf(noise, full_output=True, alpha = 0.05, bin_method = 'gaussian', min_obs = 30)
# ps.plots.acf(noise, acf_options = {'min_obs': 30})