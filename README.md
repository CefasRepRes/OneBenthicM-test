# OneBenthic M-test Tool

## About the M-test Tool

The **OneBenthic M-test** tool assesses whether the sediment composition of a sample remains within the range of conditions associated with a specified benthic assemblage. Using Mahalanobis distance, the tool compares the particle-size composition of a sample with the sediment envelope derived from reference samples assigned to that assemblage in OneBenthic.

The method was developed to help distinguish sediment change that is unlikely to affect recovery potential from change that may be ecologically significant. It forms part of the Regional Seabed Monitoring Programme (RSMP) decision-support framework and is based on the approach described by [Cooper and Barry (2017)] (https://doi.org/10.1038/s41598-017-11377-9).

Guidance on interpreting M-test results is provided in the [RSMP storyboard](https://rconnect.cefas.co.uk/RSMPstoryboardnew/RSMP_story_v17.html).

## How the assessment works

The M-test:

1. identifies the benthic assemblage associated with the station baseline;
2. obtains the OneBenthic reference samples assigned to that assemblage;
3. defines the multivariate sediment envelope of the reference samples from their particle-size composition;
4. calculates the Mahalanobis distance between the sample and the reference group; and
5. assesses whether the sample falls within the range of sediment conditions associated with the assemblage.

The analysis uses seven sediment fractions:

- coarse gravel;
- medium gravel;
- fine gravel;
- coarse sand;
- medium sand;
- fine sand; and
- silt/clay.

Before the Mahalanobis distance is calculated, sample and reference values are rescaled to sum to exactly 100%. The silt/clay fraction is then omitted because, for compositional data summing to 100%, it is fully determined by the other six fractions.

Results should be interpreted as an assessment of sediment compatibility with the reference assemblage conditions. The M-test does not directly predict the biological community present in a sample, and results should be considered alongside the wider ecological and environmental evidence.

## Method updates

### October 2026

To prevent rounding of the input values from affecting results, samples and reference data are now rescaled to sum to exactly 100%. One fraction, silt/clay, is omitted from the calculation because it is fully determined by the other six fractions.

This update may change the outcome for samples that were close to the **p = 0.05** threshold in earlier versions of the tool.

### December 2026

A station's baseline `phyfaunalcluster` is now taken from its oldest sample that has a cluster association. Samples recorded as `none_none` are skipped when establishing the baseline. Consequently, stations that were previously not assessed because their oldest sample had `none_none` may now be tested using the oldest sample with a valid cluster association.

Stations with no cluster association for any sample continue to be listed as **not assessed**.

## Relationship with OneBenthic

OneBenthic brings together marine benthic data, associated environmental information, derived spatial products and analytical tools. The M-test uses reference sediment data and benthic assemblage assignments held within OneBenthic.

Data formatted for use with the M-test can be accessed programmatically through the OneBenthic API and the [`OneBenthicR`](https://github.com/CefasRepRes/OneBenthicR) R package. Interactive access to OneBenthic data, products and tools is available through the [OneBenthic Portal](https://rconnect.cefas.co.uk/onebenthic_portal/).

## Repository

This repository contains the source code for the OneBenthic M-test application.

Clone the repository with:

```bash
git clone https://github.com/CefasRepRes/OneBenthicM-test.git
```

Open the project in R or RStudio and install any required package dependencies that are not already available in the deployment environment.

Configuration files containing database credentials, authentication details or other secrets must not be committed to the repository.

## Interpretation and limitations

The M-test addresses the following question:

> Does the sediment composition of a sample remain within the range of conditions associated with the specified benthic assemblage?

A sample within the reference sediment envelope is considered compatible with the sediment conditions associated with that assemblage. A sample outside the envelope indicates that sediment composition differs from the reference conditions and that the change may be ecologically significant.

The result is a decision-support output rather than a standalone ecological conclusion. Sediment composition is an important influence on benthic assemblages, but recovery and community composition may also be affected by factors not included in the calculation. Users should therefore follow the interpretation guidance in the [RSMP storyboard](https://rconnect.cefas.co.uk/RSMPstoryboardnew/RSMP_story_v17.html).

## Reference

Cooper, K.M. & Barry, J. (2017). A big data approach to macrofaunal baseline assessment, monitoring and sustainable exploitation of the seabed. *Scientific Reports*, **7**, 12431. [https://doi.org/10.1038/s41598-017-11377-9](https://doi.org/10.1038/s41598-017-11377-9)

## Licence

The OneBenthic M-test Tool software is © Crown copyright 2026 and is licensed under the Open Government Licence v3.0.10.1038/s41598-017-11377-9

### Data licensing

Data accessed or used by the OneBenthic M-test are not necessarily covered by the software licence. Individual datasets may be subject to separate licensing and attribution requirements, including the Open Government Licence, Creative Commons licences or other terms specified by the original data provider. Users should consult the licensing information associated with each dataset.

## Issues

Please report problems or suggestions through the repository's [GitHub Issues](https://github.com/CefasRepRes/OneBenthicM-test/issues) page.
