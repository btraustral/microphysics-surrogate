# Namelists oficiales KiD-A

Esta carpeta contiene copias limpias de los namelists del repositorio oficial:

https://github.com/Adehill/KiD-A

Commit usado:

dcaf19a592942e7858c6f47fdba3591590e2c532

Se crearon para separar tres cosas:

- `namelists/*.nml`: archivos locales de trabajo, algunos ya modificados.
- `namelists/*_wdm6_dataset.nml`: variantes preparadas para extraer datasets WDM6.
- `namelists/oficial_kida/*.nml`: referencia oficial/pristina para comparar con la documentacion de KiD-A.

Nota importante: los namelists oficiales no estan adaptados a WDM6 en general. Muchos casos usan:

```fortran
mphys_scheme='thompson09'
```

Por tanto, si se quieren reproducir los plots de la documentacion oficial, lo correcto es usar estos namelists oficiales. Si se quiere generar dataset para el surrogate WDM6, lo correcto es usar las variantes `*_wdm6_dataset.nml`.

Casos principales incluidos:

- 1D warm: `warm1.nml`, `warm2.nml`, `warm3.nml`, `warm5.nml`, `warm6.nml`, `warm7.nml`
- 1D mixed: `mixed1.nml`, `mixed3.nml`
- 1D deep: `deep1.nml`, `deep2.nml`, `deep_ss.nml`
- 2D: `CU_2D.nml`, `SC_2D.nml`, `SQUALL_2D.nml`, `ISDAC_2D.nml`, `WMO_CASE1.nml`
