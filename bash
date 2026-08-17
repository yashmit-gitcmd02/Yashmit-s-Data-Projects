#!/bin/bash

fastqc 1.fastq.gz 2.fastq.gz 

trimmomatic PE 1.fastq.gz 2.fastq.gz 1_paired.fastq 1_unpaired.fastq 2_paired.fastqc 2_unpaired.fastqc SLIDINGWINDOW:4:20 MINLEN:25  ILLUMINACLIP:NexteraPE-PE.fa:2:40:1

bwa index ref.fna 

bwa mem ref.fna 1_paired.fastq 2_paired.fastq -o SRR-aligned.sam

samtools sort aligned.sam -o aligned.sorted.sam

samtools view -S -b aligned.sorted.sam -o aligned.sorted.bam 

samtools index aligned.sorted.bam 

bcftools mpileup -o b -f ref.fna aligned.sorted.bam -o aligned.bcf

bcftools call --ploidy 1 -m -v aligned.bcf -o aligned.vcf

