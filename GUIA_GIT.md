# Guía rápida de Git y GitHub

- **Git**: programa en tu computadora que guarda versiones del proyecto (cada *commit* es una foto con fecha y autor).
- **GitHub**: sitio web donde se publica ese repositorio para compartirlo, trabajar en grupo y que el docente lo revise.

## Empezar (con GitHub Desktop, sin comandos)
1. Crear cuenta en github.com e instalar Git y GitHub Desktop.
2. Aceptar la invitación al repositorio `shanda2511/Informalida_Cusco`.
3. GitHub Desktop > File > Clone repository > elegir `Informalida_Cusco`.

## Cada vez que cambies algo
1. **Fetch / Pull origin**, para traer los cambios del grupo.
2. **Current branch > New branch**: cada integrante trabaja en su propia rama.
3. Editar, escribir un resumen > **Commit** > **Push origin**.
4. **Create Pull Request** hacia `main`, pedir revisión a una compañera y unir (**Merge**).

La gráfica *Contributors* solo cuenta los commits que ya están en `main`.

## Con comandos (alternativa)
    git config --global user.name "Tu Nombre"
    git config --global user.email "tu-correo"
    git clone https://github.com/shanda2511/Informalida_Cusco.git   # solo una vez
    git checkout -b mi-rama
    git add .
    git commit -m "Describe el cambio"
    git push -u origin mi-rama
