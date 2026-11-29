import xarray as xr
import numpy as np
import matplotlib.pyplot as plt

#very bare bones simple plot (probably doesnt work idk how to test it yet)

ds = xr.open_dataset("run_data.nc")

print(ds)
print(ds.keys)

rho = ds['rho'].to_numpy()
phi = ds['phi'].to_numpy()
Ex = ds['Ex'].to_numpy()
Ey = ds['Ey'].to_numpy()
pos_x = ds['xx'].to_numpy()
pos_y = ds['xy'].to_numpy()
v_x = ds['vx'].to_numpy()
v_y = ds['vy'].to_numpy()
a_x = ds['ax'].to_numpy()
a_y = ds['ay'].to_numpy()
t = ds['t'].to_numpy()

model_attributes = ds.attrs.items()
nx = int(ds.attrs["nx"])
ny = int(ds.attrs["ny"])
model = ds.attrs["model_name"]
problem = ds.attrs["problem"]
ds.close()

x = np.linspace(-1.0, 1.0, nx + 1)
y = np.linspace(-1.0, 1.0, ny + 1)

# print(pos_x, pos_y)

plt.pcolormesh(x,y,Ex)
plt.colorbar(label="Ex")
plt.xlabel('x')
plt.ylabel('y')
plt.suptitle(f"Pseudocolour plot of Ex")
plt.title(f"Initial parameters: (model: {model}, nx: {nx}, ny: {ny}, problem: {problem})")
plt.show()

plt.scatter(pos_x, pos_y)
plt.xlabel('x position')
plt.ylabel('y position')
plt.suptitle(f"Scatter plot of x and y positions")
plt.title(f"Initial parameters: (model: {model}, nx: {nx}, ny: {ny}, problem: {problem})")
plt.xlim([-1, 1])
plt.ylim([-1, 1])
plt.show()