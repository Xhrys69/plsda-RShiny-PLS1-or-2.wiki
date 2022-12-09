**Thanks to our RShiny App, you can:**

- download a csv.file
- preview the dataset
- choose X axis et Y axis 
- visualise miscellaneous graphs : 

     - a screeplot on which we can see the importance of each component (eigen values) ;
     - a screeplot on which we can see the importance of each explanatory variable (square root of their eigenvalues X their loadings (Xloadings)) ;
     - the map of the individuals
     - the map of variables

To launch the app : 
![image](https://user-images.githubusercontent.com/114347666/205454682-8ff3cfaf-a898-486e-95f7-246ae383f360.png)

**(1)Download on R Studio the server and ui functions from our package**. This icon "Run App" appears, click on it:
![image](https://user-images.githubusercontent.com/114347666/205455184-f08d47f9-d0c9-4f70-be94-2bb61fb81391.png)

**(2)Click on Browse to download the trainsample.csv.** 
We strongly recommend to download **directly** the train sample obtained thanks to our function plsda.split.sample( ).Without a train sample and a test sample, you will be unable to predict anything.
![image](https://user-images.githubusercontent.com/114347666/205455750-38fb7528-368e-4ccc-a3c9-6491b7d34ca3.png)

**(3)Train sample format**
   - Choose the appropriate Separator (could be a comma if registered in UTF-8, otherwise a semicolon)
   - Tell if there is a header or not = do the columns in your training data sample have been named ?
   - Precise if there are some quotes

**(4) Replicate the same actions for downloading the test sample **
![image](https://user-images.githubusercontent.com/114347666/205456237-d6e165f4-7de3-44fa-88f9-823eac2b2609.png)

**(5) Click now on "Fit the Model"** : you can visualise the PLSDA outputs such as Xscores, Xloadings, ...
![image](https://user-images.githubusercontent.com/114347666/205456380-5dabfb47-4f89-4873-9cad-e3be3f9018ea.png)


**(6) Click now on "Predict"** : you can visualise the confusion matrix and the accuracy score...
![image](https://user-images.githubusercontent.com/114347666/205456397-dc6984b9-e72c-4419-be02-481b3a0dac89.png)


**(7) Now, you shall view the graphs by clicking on "Graphiques"** : 
![image](https://user-images.githubusercontent.com/114347666/205456302-64e30e97-47a0-4e91-8f6e-48cfe85dbada.png)
