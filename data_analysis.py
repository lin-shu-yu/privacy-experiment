# data analysis for space privacy experiment
# author: Mich Lin (shuyulin)
# date created: MAY 25 2026
# date last modified: MAY 25 2026

##### housekeeping #####
import pandas as pd
import matplotlib.pyplot as plt
import os
import numpy as np
from datetime import datetime
import seaborn as sns

# call cleaned data
from data_cleaning import (data, data_PID, IPIP, demographics, 
                           NFP_beh, NFP_int, partition_survey)

# colorblind friendly palette
cb_palette = ["#999999", "#E69F00", "#56B4E9", "#009E73",
              "#F0E442", "#0072B2", "#D55E00", "#CC79A7"]

# set working directory
os.chdir("/Users/michellelin/MIT Dropbox/Mich Lin/Research/space_architecture/tech_dev/experiment/data")

##### initial data visualizations #####
# plot level of invasion vs. task type as box plots
plt.figure()
sns.catplot(data = data, y = 'task', x = 'invasiveness', kind = 'box', 
            height = 5, aspect = 0.8, color = "0.8",
            order = ["LEGO","component sorting","fastener assembly","timed origami","PVT", "med kit",
                     "demographics","NFP introspective","NFP behavioral","IPIP",
                     "cheek swab","talk PI","nose swab","floss","talk relationship","change clothes"])
plt.title('Perceived invasiveness by task'); plt.xlabel('perceived invasivness')

# plot privacy loss vs. task type as box plots
plt.figure()
sns.catplot(data = data, y = 'task', x = 'privacy_loss', kind = 'box', 
            height = 5, aspect = 0.8, color = "0.8",
            order = ["LEGO","component sorting","fastener assembly","timed origami","PVT", "med kit",
                     "demographics","NFP introspective","NFP behavioral","IPIP",
                     "cheek swab","talk PI","nose swab","floss","talk relationship","change clothes"])
plt.title('Perceived privacy loss by task'); plt.xlabel('privacy loss')

# count plot of partition chosen for tasks
plt.figure(figsize=(10,6))
active_part_count = sns.countplot(data = data[(data['task'].isin(['floss','cheek swab',
                                            'nose swab','talk PI',
                                            'talk relationship',
                                            'change clothes'])) & 
                                            (data['condition']=='active')], 
             x = 'task', hue = 'partition', width=0.8)
active_part_count.set_yticks([0, 2, 4, 6, 8, 10])
active_part_count.legend(labels=['none','open', 'medium', 'full'])
active_part_count.set(title = 'Participant choice of partition for tasks')

# plot rating of partitions
plt.figure()
part_ratings = sns.catplot(data = pd.melt(partition_survey[['PID','privacy_none','privacy_open',
                                             'privacy_med','privacy_full']], id_vars=['PID']), 
                                             y = 'variable', x = 'value', kind = 'box', 
            height = 5, aspect = 0.8, color = "0.8",
            order = ["privacy_none", "privacy_open","privacy_med","privacy_full"])
part_ratings.set_yticklabels(['none', 'open', 'medium', 'full'])
plt.title('Rating of privacy of each covering'); plt.xlabel('privacy'); plt.ylabel('covering')

# plot rating of role of control
plt.figure()
control_ratings = sns.catplot(data = pd.melt(partition_survey[['PID', 'choice_privacy','choice_experience']], 
                                          id_vars=['PID']), 
                                             y = 'variable', x = 'value', kind = 'box', 
            height = 5, aspect = 0.8, color = "0.8",
            order = ['choice_privacy','choice_experience'])
control_ratings.set_yticklabels(['privacy','overall experience'])
plt.title('Rating of the importance of control on...'); plt.xlabel('importance'); plt.ylabel('')

# correlation matrix
plt.figure()
corr_mat = data.drop(columns=['PID','condition','task','task_num','time','ppl_count','partition']).corr()
sns.heatmap(corr_mat, annot=True, cmap='coolwarm')
plt.title('Correlation heatmap for privacy components')

plt.show()