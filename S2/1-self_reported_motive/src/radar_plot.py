import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from math import pi

df = pd.read_csv("S2/1-self_reported_motive/data/df_self_report.csv")
df.rename(columns={"contra_hedonic": "contra-hedonic"}, inplace=True)
df_melt = df.melt(
    id_vars=["id"],
    value_vars=["hedonic", "contra-hedonic", "reputational", "behavioral"],
    var_name="motive",
    value_name="presence"
).drop(columns="id").groupby("motive").mean().reset_index()

df_melt["order"] = [4,3,1,2]
df_melt = df_melt.sort_values("order").reset_index(drop=True).drop(columns="order")

# If drawing the self condition, add the value to column names
self_prevalence = df_melt.presence.to_numpy(dtype=float).round(4)
self_prevalence = [f"{x * 100:.2f}%" for x in self_prevalence]
conds = df_melt.motive.str.capitalize().to_list()
col_labels = []
for cond, val in zip(conds, self_prevalence):
    col_labels.append(f"{cond}\n({val})")

# Set data
 
# ------- PART 1: Create background
 
# number of variable
N = len(conds)
 
# Angle of each axis in the plot 
angles = [n / float(N) * 2 * pi for n in range(N)]
angles += angles[:1]
 
# Initialise the spider plot
try: 
    ax = plt.subplot(111, polar=True)
except:
    ax = plt.subplot(111, polar=True) # If fails, try again (it sometimes fails for unknown reasons)
 
# If you want the first axis to be on top:
ax.set_theta_offset(pi / 2)
ax.set_theta_direction(-1)
 
# Draw one axe per variable + add labels
# Set the labels and positions
ax.set_xticks(angles[:-1])

# Adjust label positions
## Remove original labels
ax.set_xticklabels([])    
r = 1.2

x_shifts = [.035, .375, -3.175, -0.38]
y_shifts = [-.05, 1.35, -.05, 1.30]

# Place each label manually
for i, (angle, label) in enumerate(zip(angles[:-1], col_labels)):
    if i == 0: 
        angle_cartesian = np.pi / 2 - angle  # reverse direction and offset
    else:
        angle_cartesian = angle - np.pi / 2  # undo theta offset

    x = r * np.cos(angle_cartesian) + x_shifts[i]
    y = r * np.sin(angle_cartesian) + y_shifts[i]

    ax.text(x, y, label, ha='center', va='center', fontsize=14)

# Draw ylabels (ticks)
ax.set_rlabel_position(0)
plt.yticks([0,.2, .4, .6, .8], ["0","0.2", "0.4", "0.6", "0.8"], color="grey", size=10)
plt.ylim(0,1)
 

# ------- PART 2: Add plots
 
custom_colors = ["#e41a1c", "#377eb8", "#4daf4a"]

# Cond: Self 
values= df_melt.presence.to_list()
values += values[:1]
ax.plot(angles, values, linewidth = .8, color = custom_colors[0], label="Self")
ax.fill(angles, values, custom_colors[0], alpha=0.1)

# Save
plt.savefig("S2/1-self_reported_motive/fig/radar_plot_self.pdf", format='pdf', bbox_inches='tight')

# Show the graph
# plt.show()

# Save the data used for the plot
df_melt.to_csv("S2/1-self_reported_motive/out/df_self_reported_motive.csv", index=False)